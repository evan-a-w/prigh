open! Core
open Prigh

let home () = Option.value (Sys.getenv "HOME") ~default:"."

let auth_file_path_flag =
  let%map_open.Command auth_file =
    flag
      "-auth-file"
      (optional string)
      ~doc:"PATH credential file (default: ~/.config/prigh/auth.json)"
  in
  Option.value_or_thunk auth_file ~default:Auth_store.default_path
;;

let auth_file_flag =
  let%map.Command path = auth_file_path_flag in
  Auth_store.create ~path
;;

(* A built-in provider or a custom one from config.json. *)
let provider_of_arg models s =
  match Provider_id.of_builtin_string s with
  | Some p -> p
  | None ->
    (match Model_registry.find_provider models s with
     | Some p -> Custom_provider.provider_id p
     | None ->
       eprintf
         "unknown provider %s; one of: %s (or custom, to add an \
          OpenAI-compatible endpoint)\n"
         s
         (String.concat
            ~sep:", "
            (List.map Provider_id.builtins ~f:Provider_id.to_string
             @ List.map (Model_registry.providers models) ~f:(fun p -> p.name)));
       exit 2)
;;

let provider_configured ~getenv ~models ?member store (provider : Provider_id.t)
  =
  match provider with
  | Google_antigravity -> false
  | Custom name -> Option.is_some (Model_registry.find_provider models name)
  | Anthropic | Openai_codex | Openai | Deepseek ->
    let has_account =
      match Login_choice.list ?member store provider with
      | Ok (_ :: _) -> true
      | Ok [] | Error _ -> false
    in
    has_account
    || List.exists (Provider_auth.env_vars provider) ~f:(fun var ->
      match getenv var with
      | Some v -> not (String.is_empty v)
      | None -> false)
;;

(* With no explicit or configured default model, prefer a provider the user is
   logged in to (including shared accounts), then the first custom provider's
   first known model. *)
let default_model ~getenv ~models ?member store =
  let custom () =
    List.find (Model_registry.models models) ~f:(fun m ->
      Provider_id.is_custom m.provider)
  in
  List.find_map
    [ Provider_id.Anthropic; Openai_codex; Openai; Deepseek ]
    ~f:(fun provider ->
      if provider_configured ~getenv ~models ?member store provider
      then Model.default_for provider
      else None)
  |> function
  | Some m -> m
  | None -> Option.value (custom ()) ~default:Model.default
;;

module Setup = struct
  type t =
    { session : Session.t option (** [-session], if given *)
    ; cwd : string
    ; new_agent : ?session:Session.t -> cwd:string -> unit -> Agent.t
    ; questions : Session_questions.t
    ; search : Tool_sessions.Search.t ref
      (** the [sessions] tool's: the server's index, once there is one *)
    ; world : Namespace.World.t
    ; models : Model_registry.t
    ; forges : Forges.t (** the world's git-host sign-ins *)
    ; memory : Memory.t (** the world's *)
    ; user_info : User_info.t (** the world's *)
    ; custom_instructions : Custom_instructions.t (** the world's *)
    ; mcp_settings : Mcp_settings.t (** the world's *)
    ; mcp_auth : Mcp_auth.t (** the world's MCP sign-ins *)
    }
end

let common_params =
  let%map_open.Command model =
    flag
      "-model"
      (optional string)
      ~doc:
        "ID model id or provider/id (default: the session's, else the one \
         saved by /change_default, else the first logged-in provider's)"
  and thinking =
    flag
      "-thinking"
      (optional string)
      ~doc:"LEVEL off|default|minimal|low|medium|high|xhigh|max (the model's)"
  and session =
    flag
      "-session"
      (optional string)
      ~doc:
        "ID|PATH continue a saved session: its id (or a unique prefix of it), \
         as prigh sessions list shows, or its file"
  and cwd =
    flag
      "-cwd"
      (optional string)
      ~doc:"DIR new session directory (default: default_cwd, else current)"
  and no_tools = flag "-no-tools" no_arg ~doc:" disable all tools"
  and max_budget_usd =
    flag
      "-max-budget-usd"
      (optional float)
      ~doc:
        "DOLLARS stop starting turns once a session has cost this much \
         (default: the config's max_budget_usd; /budget changes a session's)"
  and faux =
    flag
      "-faux"
      no_arg
      ~doc:" use a scripted provider that echoes prompts (for testing)"
  and faux_script =
    flag
      "-faux-script"
      (optional string)
      ~doc:
        "PATH JSON array of scripted provider replies (implies -faux; loops \
         when exhausted)"
  and auth_file = auth_file_path_flag in
  fun ~env
    ~sw
    ?(backend_host = true)
    ?world
    ?member
    ?(artifact_tools = [])
    () ->
    let world =
      match world with
      | Some world -> world
      | None -> Namespace.World.legacy ~home:(home ()) ~auth_file
    in
    let { Namespace.World.home; sessions_dir; store; getenv } = world in
    Option.iter max_budget_usd ~f:(fun usd ->
      if not (Float.is_finite usd && Float.(usd > 0.))
      then (
        eprintf
          "-max-budget-usd %g: must be a finite positive number of dollars\n"
          usd;
        exit 2));
    let cwd_given = Option.is_some cwd in
    Option.iter cwd ~f:(fun dir ->
      if backend_host && not (Sys_unix.is_directory_exn dir)
      then (
        eprintf "-cwd %s: no such directory (mkdir -p it first)\n" dir;
        exit 2));
    let cwd = Option.value cwd ~default:(Core_unix.getcwd ()) in
    let models = Model_registry.create ~env ~sw ~home ~store ~getenv () in
    let model =
      Option.map model ~f:(fun id ->
        match Model_registry.resolve models id with
        | Ok m -> m
        | Error e ->
          eprintf
            "-model: %s\nprigh models lists them all\n"
            (Error.to_string_hum e);
          exit 2)
    in
    let thinking =
      Option.map thinking ~f:(fun s ->
        match Rpc_json.thinking_of_string s with
        | Ok t -> t
        | Error e ->
          eprintf "-thinking %s: %s\n" s (Error.to_string_hum e);
          exit 2)
    in
    let provider =
      match faux_script with
      | Some path ->
        let replies =
          match Faux_provider.of_script_file path with
          | Ok replies -> replies
          | Error e ->
            eprintf "cannot load faux script: %s\n" (Error.to_string_hum e);
            exit 2
        in
        Faux_provider.create
          ~loop:true
          ~delay_between_events:(fun () ->
            Eio.Time.sleep (Eio.Stdenv.clock env) 0.02)
          replies
      | None ->
        if faux
        then
          Faux_provider.create
            (List.init 1000 ~f:(fun _ -> Faux_provider.Reply.text "faux reply"))
        else
          Provider_router.create
            ~env
            ~getenv
            ~models
            ?member
            ~ledger:(Account_ledger.create ~home)
            ~store
            ()
    in
    let session =
      Option.map session ~f:(fun key ->
        let path =
          if Sys_unix.file_exists_exn key
          then Ok key
          else if String.mem key '/'
          then Or_error.error_string "no such file"
          else
            Session.find_summary (Session.list ~dir:sessions_dir) key
            |> Or_error.map ~f:(fun (s : Session.Summary.t) -> s.path)
        in
        match Or_error.bind path ~f:Session.load with
        | Ok s -> s
        | Error e ->
          eprintf
            "-session %s: %s\n\
             prigh sessions list shows the saved sessions (in %s)\n"
            key
            (Error.to_string_hum e)
            sessions_dir;
          exit 2)
    in
    let mcp = if no_tools then None else Some (Mcp_hub.create ~env ~sw ()) in
    let forges =
      Forges.create
        ~http:(Forge_http.real ~env)
        ~sleep:(Eio.Time.sleep (Eio.Stdenv.clock env))
        ~listen:(Forge_login.Listen.real ~env)
        ~getenv
        ~home
        ~store
        ()
    in
    let memory = Memory.create ~home in
    let user_info = User_info.create ~home in
    let custom_instructions = Custom_instructions.create ~home in
    let mcp_settings = Mcp_settings.create ~home in
    let mcp_auth =
      Mcp_auth.create ~env ~sw ~store ~listen:(Mcp_callback.listen ~env) ()
    in
    let questions = Session_questions.create () in
    let search =
      ref (Tool_sessions.local_search ~dir:(fun () -> sessions_dir))
    in
    (* One agent per session; the subagent tool follows its own agent's
       model and thinking level. *)
    let new_agent ?session ~cwd () =
      let agent_ref = ref None in
      let worktrees_dir () =
        match !agent_ref with
        | Some agent -> (Agent.config agent).worktrees_dir
        | None -> Config.default.worktrees_dir
      in
      let memory_max_text () =
        Option.bind !agent_ref ~f:(fun agent ->
          (Agent.config agent).memory_note_max_bytes)
      in
      let memory_max_notes () =
        Option.bind !agent_ref ~f:(fun agent ->
          (Agent.config agent).memory_max_notes)
      in
      let current_party () =
        Option.map !agent_ref ~f:(fun agent ->
          let session = Agent.session agent in
          { Session_questions.Party.id = Session.id session
          ; name = Session.name session
          })
      in
      let current_session () =
        Option.map (current_party ()) ~f:(fun party -> party.id)
      in
      let auto_describe = Option.is_none faux_script && not faux in
      let tool_hosts () =
        Option.value_map !agent_ref ~default:[] ~f:Agent.tool_hosts
      in
      let delegation =
        Tool_subagent.for_sessions
          ~current:(fun () -> !agent_ref)
          ~questions
          ~models
          ~sessions_dir
          ~worktrees_dir
      in
      let agent =
        Agent.create
          ~env
          ~sw
          ~provider
          ~accounts:(fun provider ->
            Login_choice.list ?member store provider
            |> Result.ok
            |> Option.value ~default:[])
          ~provider_configured:
            (provider_configured ~getenv ~models ?member store)
          ~tools:
            (if no_tools
             then []
             else
               Tools.all
               @ delegation
               @ [ Tool_worktree.create
                     ~worktrees_dir
                     ~hosts:tool_hosts
                     ~session:(fun () -> Option.map !agent_ref ~f:Agent.session)
                     ()
                 ; Tool_pull_request.create ~forges ~worktrees_dir ()
                 ; Tool_issue.create ~forges ()
                 ; Tool_repo.create ~forges ()
                 ; Tool_sessions.create
                     ~search:(fun ~query ~limit -> !search ~query ~limit)
                     ~sessions_dir:(fun () -> sessions_dir)
                     ~current:current_session
                     ()
                 ; Tool_ask_session.create
                     ~sessions_dir:(fun () -> sessions_dir)
                     ~current:current_party
                     ~questions
                     ()
                 ; Tool_answer_session.create
                     ~current:current_party
                     ~questions
                     ()
                 ; Tool_memory.create
                     ~max_text:memory_max_text
                     ~max_notes:memory_max_notes
                     ~memory
                     ()
                 ; Tool_custom_instructions.create ~custom_instructions ()
                 ; Tool_on_host.create ~hosts:tool_hosts ()
                 ]
               @ artifact_tools
               @ Tool_jobs.tools
               @ Tools.interaction)
          ~sessions_dir
          ~home
          ?session
          ?model
          ?thinking
          ~fallback_model:(default_model ~getenv ~models ?member store)
          ~models
          ~auto_describe
          ~backend_host
          ?mcp
          ~use_default_cwd:(not cwd_given)
          ?max_budget_usd
          ~questions
          ~offered:(fun tool ->
            match Tool.name tool with
            | name when String.equal name Tool_memory.name ->
              Memory.enabled memory
            | name when String.equal name Tool_custom_instructions.name ->
              Custom_instructions.enabled custom_instructions
            | _ -> true)
          ~mcp_settings
          ~mcp_auth
          ~user_info
          ~custom_instructions
          ~cwd
          ()
      in
      agent_ref := Some agent;
      agent
    in
    { Setup.session
    ; cwd
    ; new_agent
    ; world
    ; models
    ; forges
    ; memory
    ; user_info
    ; custom_instructions
    ; mcp_settings
    ; mcp_auth
    ; questions
    ; search
    }
;;

(* Errors from the agent name the slash command; on the command line the
   subcommand does the same. *)
let cli_hints message =
  String.substr_replace_all message ~pattern:"/login " ~with_:"prigh login "
;;

let run_command =
  Command.basic
    ~summary:"Run a single prompt headlessly, streaming the reply to stdout"
    (let%map_open.Command make_agent = common_params
     and prompt = anon ("PROMPT" %: string)
     and show_thinking =
       flag "-show-thinking" no_arg ~doc:" print thinking to stderr"
     and quiet =
       flag "-quiet" no_arg ~doc:" do not print tool activity to stderr"
     in
     fun () ->
       Eio_main.run
       @@ fun env ->
       Eio.Switch.run
       @@ fun sw ->
       let { Setup.session; cwd; new_agent; models; world; questions; _ } =
         make_agent ~env ~sw ()
       in
       Model_registry.subscribe models ~f:(fun p ->
         eprintf "%s\n%!" (cli_hints p));
       List.iter (Model_registry.problems models) ~f:(fun p ->
         eprintf "%s\n%!" (cli_hints p));
       let agent = new_agent ?session ~cwd () in
       let login =
         Login_manager.create
           ~env
           ~sw
           ~getenv:world.getenv
           ~models
           ~store:world.store
           ()
       in
       let server =
         Rpc_server.create
           ~env
           ~sw
           ~login
           ~default_agent:agent
           ~sessions_dir:world.sessions_dir
           ~cwd
           ~new_agent
           ()
       in
       Rpc_server.serve_questions server questions;
       let flush_out () = Out_channel.flush stdout in
       let note fmt =
         ksprintf (fun s -> if not quiet then eprintf "%s\n%!" s) fmt
       in
       let failed = ref None in
       let rec handle ~in_subagent (event : Agent.Event.t) =
         match event with
         | Loop (Subagent { event = inner; _ }) ->
           handle ~in_subagent:true (Loop inner)
         | Loop (Subagent_start { agent_id; task; tools; _ }) ->
           note
             "[subagent %s] %s (tools: %s)"
             agent_id
             (String.prefix (String.strip task) 100)
             (String.concat ~sep:", " tools)
         | Loop
             (Subagent_end
                { call_id = _; agent_id; usage; turns; cost_usd; result }) ->
           note
             "[subagent %s] %d turns, in=%d out=%d cost=$%.4f%s"
             agent_id
             turns
             usage.input
             usage.output
             cost_usd
             (if result.is_error then " (error)" else "")
         | Loop (Message_update { delta = Text_delta s; _ }) ->
           if in_subagent
           then eprintf "%s%!" s
           else (
             Out_channel.output_string stdout s;
             flush_out ())
         | Loop (Message_update { delta = Thinking_delta s; _ }) ->
           if show_thinking then eprintf "%s%!" s
         | Loop (Tool_start call) ->
           note "[tool] %s %s" call.name (String.prefix call.arguments 200)
         | Loop (Tool_output { chunk; _ }) -> eprintf "%s%!" chunk
         | Loop (Tool_end { result; _ }) ->
           note
             "[tool] %s%s"
             (if result.is_error then "error: " else "")
             (String.prefix (String.strip result.text) 200)
         | Loop (Message_end (Assistant a)) ->
           if not in_subagent
           then (
             (match a.stop_reason with
              | Error e -> failed := Some e
              | Aborted | End_turn | Tool_use | Length -> ());
             if not (String.is_empty (Message.Assistant.text a))
             then print_endline "")
         | Loop Agent_start -> if not in_subagent then failed := None
         | Loop (Compacted _) | Compacted _ ->
           note "[compacted the conversation to fit the context window]"
         | Loop (Masked { masked; tokens_saved }) ->
           note
             "[masked %d old tool outputs to save context (about %d tokens)]"
             masked
             tokens_saved
         | Notice n -> eprintf "%s\n%!" (cli_hints n)
         (* Nobody is there to answer: refuse rather than wait forever. *)
         | Loop (Tool_confirm { call_id; agent_id; name; summary; _ }) ->
           note
             "[tool] %s %s needs confirmation: denied (headless)"
             name
             summary;
           ignore
             (Agent.respond_confirm
                ?agent_id
                agent
                ~call_id
                (Deny
                   (Some
                      "prigh run is headless, so nobody can confirm it; the \
                       user can allow it with approval_mode or permissions in \
                       ~/.prigh/config.json"))
              : unit Or_error.t)
         | Loop (Ask_user { call_id; _ }) ->
           ignore
             (Agent.answer_question
                agent
                ~call_id
                (Unavailable
                   "prigh run is headless, so nobody can answer; decide \
                    yourself and say what you assumed")
              : unit Or_error.t)
         | _ -> ()
       in
       Agent.subscribe agent ~f:(handle ~in_subagent:false);
       Agent.set_unattended agent (fun () -> Some "prigh run is headless");
       Or_error.ok_exn (Agent.prompt agent prompt);
       Rpc_server.wait_idle server;
       (* A run stopped by a usage limit resumes when it resets. *)
       while Option.is_some (Agent.state agent).resume_at do
         Eio.Time.sleep (Eio.Stdenv.clock env) 1.;
         Rpc_server.wait_idle server
       done;
       Rpc_server.shutdown server;
       let state = Agent.state agent in
       note
         "[%s] tokens: in=%d (cached %d) out=%d cost=$%.4f session=%s"
         state.model.id
         state.usage.input
         state.usage.cache_read
         state.usage.output
         state.cost_usd
         state.session_path;
       match !failed with
       | Some e ->
         eprintf "error: %s\n" (cli_hints e);
         exit 1
       | None -> ())
;;

let parse_listen_addr ~flag spec =
  let usage () =
    match Int.of_string_opt spec with
    | Some port ->
      sprintf
        "%s must be HOST:PORT, got %S; did you mean 127.0.0.1:%d (this machine \
         only) or 0.0.0.0:%d (all interfaces)?"
        flag
        spec
        port
        port
    | None ->
      sprintf "%s must be HOST:PORT such as 127.0.0.1:7790, got %S" flag spec
  in
  let addr =
    match String.rsplit2 spec ~on:':' with
    | None -> Error (usage ())
    | Some (host, port) ->
      (match Int.of_string_opt port with
       | Some port when port >= 0 && port < 65536 ->
         let host = if String.is_empty host then "0.0.0.0" else host in
         (match Core_unix.Inet_addr.of_string_or_getbyname host with
          | addr -> Ok (Eio_unix.Net.Ipaddr.of_unix addr, port)
          | exception _ ->
            Error (sprintf "%s %s: cannot resolve host %S" flag spec host))
       | Some _ | None ->
         Error
           (sprintf
              "%s %s: the port must be a number from 0 to 65535"
              flag
              spec))
  in
  match addr with
  | Ok addr -> addr
  | Error message ->
    eprintf "%s\n" message;
    exit 2
;;

(* Binding fails for reasons the user can fix: say which flag, and how. *)
let listen_or_exit ~flag (addr, port) f =
  match f () with
  | result -> result
  | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
  | exception exn ->
    eprintf
      "prigh: cannot listen on %s for %s: %s\n%s\n%!"
      (Format.asprintf "%a" Eio.Net.Sockaddr.pp (`Tcp (addr, port)))
      flag
      (Net_error.to_string_hum exn)
      (match Net_error.unix_error exn with
       | Some EADDRINUSE ->
         sprintf
           "Another program (perhaps another prigh serve) has that port: stop \
            it, or pass %s another port (0 picks a free one)."
           flag
       | Some EACCES ->
         sprintf "Ports below 1024 need root: pass %s a higher port." flag
       | _ -> sprintf "Check the address given to %s." flag);
    exit 2
;;

(* A frontend's built assets: the environment variable, or a directory
   relative to this executable. *)
let find_root ~env_var ~candidates () =
  match Sys.getenv env_var with
  | Some dir -> Some dir
  | None ->
    let exe = Core_unix.readlink "/proc/self/exe" in
    List.find candidates ~f:(fun rel ->
      match
        Sys_unix.is_directory (Filename.concat (Filename.dirname exe) rel)
      with
      | `Yes -> true
      | `No | `Unknown -> false)
    |> Option.map ~f:(fun rel ->
      Filename_unix.realpath (Filename.concat (Filename.dirname exe) rel))
;;

(* prigh-web, the browser frontend (frontend/web/). *)
let find_web_root =
  find_root
    ~env_var:"PRIGH_WEB_ROOT"
    ~candidates:
      [ "../../../../frontend/_build/default/web/bin/site"
      ; "../../frontend/_build/default/web/bin/site"
      ; "../share/prigh/web"
      ]
;;

let open_in_browser url =
  let prog =
    if Sys_unix.file_exists_exn "/usr/bin/open" then "open" else "xdg-open"
  in
  match Core_unix.fork () with
  | `In_the_child ->
    (try
       Core_unix.exec ~prog ~argv:[ prog; url ] ~use_path:true ()
       |> never_returns
     with
     | _ -> exit 1)
  | `In_the_parent _ -> ()
;;

let serve_command =
  Command.basic
    ~summary:
      "Serve the JSON-lines RPC protocol on stdin/stdout, a TCP port and/or a \
       web port (the browser frontend)"
    (let%map_open.Command make_agent = common_params
     and listen =
       flag
         "-listen"
         (optional string)
         ~doc:
           "HOST:PORT accept TCP clients (multiple frontends, other machines)"
     and stdio =
       flag
         "-stdio"
         no_arg
         ~doc:
           " also serve stdin/stdout when -listen is given (the default \
            without it)"
     and token =
       flag
         "-token"
         (optional string)
         ~doc:"SECRET clients must present it in hello (default: $PRIGH_TOKEN)"
     and accounts =
       flag
         "-accounts"
         no_arg
         ~doc:
           " start with managed accounts without requiring -tokens \
            (PRIGH_ACCOUNTS=1)"
     and allow_signup =
       flag
         "-allow-signup"
         no_arg
         ~doc:
           " allow self-service signup in account mode (default: off unless \
            $PRIGH_ALLOW_SIGNUP=1)"
     and tokens =
       flag
         "-tokens"
         (optional string)
         ~doc:
           "NAME=TOKEN,... separate namespaces (sessions, logins, config, tool \
            hosts) under ~/.prigh/namespaces/NAME, chosen by the hello token \
            (users log in with NAME and TOKEN as the password); [default] uses \
            the usual paths. Provider keys are not read from the environment \
            (default: $PRIGH_TOKENS)"
     and superusers =
       flag
         "-superusers"
         (optional string)
         ~doc:
           "NAME,... -tokens users who may act as any user (as_user in hello, \
            set_user; /setusr in the UIs) (default: $PRIGH_SUPERUSERS)"
     and host_tokens =
       flag
         "-host-tokens"
         (optional string)
         ~doc:
           "NAME=TOKEN,... further tokens signing in as -tokens users, never \
            as superusers: for tool hosts, which then need not hold the user's \
            own token (default: $PRIGH_HOST_TOKENS)"
     and no_backend_host =
       flag
         "-no-backend-host"
         no_arg
         ~doc:
           " never run tools on the backend machine, only on connected tool \
            hosts (also: $PRIGH_NO_BACKEND_HOST=1)"
     and no_sharing =
       flag
         "-no-sharing"
         no_arg
         ~doc:
           " -tokens users cannot share their model logins with each other \
            (also: $PRIGH_SHARING=off)"
     and web =
       flag
         "-web"
         (optional string)
         ~doc:
           "HOST:PORT serve prigh-web (the browser frontend) and accept its \
            WebSocket clients (port 0 picks a free one)"
     and web_root =
       flag
         "-web-root"
         (optional string)
         ~doc:
           "DIR the built prigh-web site (default: $PRIGH_WEB_ROOT or the dune \
            build)"
     and open_browser =
       flag "-open" no_arg ~doc:" open the web frontend in a browser"
     and engines =
       flag
         "-engines"
         (optional string)
         ~doc:
           "ENGINE,... what runs sessions: harness (prigh's own agent loop), \
            composer (drives coding agents such as Codex and Claude Code on \
            the session's tool host), or both; the first is the default for \
            new sessions (default: $PRIGH_ENGINES, else harness)"
     and adapters =
       flag
         "-adapters"
         (optional string)
         ~doc:
           "ADAPTER,... the agents the composer drives: codex, claude, prigh, \
            antigravity, opencode, gemini, grok, goose, bridge:<adapter>, \
            acp:<command> or acp:<name>=<command> (backend: and acp:<known> \
            also work); the first is the default (default: $PRIGH_ADAPTERS, \
            else codex,claude)"
     and nix_gc_helper =
       flag
         "-nix-gc-helper"
         (optional string)
         ~doc:
           "DIR superusers' Nix garbage collection goes through the root \
            helper listening there (the container's; see DOCKER.md) instead of \
            running nix as the backend's user (default: $PRIGH_NIX_GC_HELPER)"
     in
     fun () ->
       if Option.is_some tokens && Option.is_some token
       then (
         eprintf "-tokens and -token are mutually exclusive\n";
         exit 2);
       let from_env value var =
         match value with
         | Some v -> Some v
         | None -> Option.filter (Sys.getenv var) ~f:(Fn.non String.is_empty)
       in
       let namespaces =
         Option.map (from_env tokens "PRIGH_TOKENS") ~f:(fun spec ->
           match Namespace.parse_spec spec with
           | Ok namespaces -> namespaces
           | Error e ->
             eprintf "%s\n" (Error.to_string_hum e);
             exit 2)
       in
       let engines =
         match
           Or_error.bind
             (Engines.of_flags ~engines ~adapters ~getenv:Sys.getenv)
             ~f:(fun engines ->
               Or_error.map (Engines.check_build engines) ~f:(fun () -> engines))
         with
         | Ok engines -> engines
         | Error e ->
           eprintf "%s\n" (Error.to_string_hum e);
           exit 2
       in
       let superusers =
         Option.map
           (from_env superusers "PRIGH_SUPERUSERS")
           ~f:User_access.parse_names
       in
       let host_tokens =
         Option.map (from_env host_tokens "PRIGH_HOST_TOKENS") ~f:(fun spec ->
           match Namespace.parse_spec ~flag:"-host-tokens" spec with
           | Ok host_tokens -> host_tokens
           | Error e ->
             eprintf "%s\n" (Error.to_string_hum e);
             exit 2)
       in
       let or_exit = function
         | Ok value -> value
         | Error e ->
           eprintf "%s\n" (Error.to_string_hum e);
           exit 2
       in
       let allow_signup =
         allow_signup
         || Option.equal
              String.equal
              (Sys.getenv "PRIGH_ALLOW_SIGNUP")
              (Some "1")
       in
       let accounts =
         accounts
         || Option.equal String.equal (Sys.getenv "PRIGH_ACCOUNTS") (Some "1")
       in
       let namespaces =
         if accounts && Option.is_none namespaces
         then (
           if Option.is_some (from_env token "PRIGH_TOKEN")
           then (
             eprintf "-accounts cannot be combined with -token or PRIGH_TOKEN\n";
             exit 2);
           Some [])
         else namespaces
       in
       if Option.is_none namespaces
       then (
         if allow_signup
         then (
           eprintf "-allow-signup and PRIGH_ALLOW_SIGNUP=1 require -tokens\n";
           exit 2);
         if Option.is_some superusers || Option.is_some host_tokens
         then (
           eprintf "-superusers and -host-tokens need -tokens\n";
           exit 2));
       let token =
         match token, namespaces with
         | Some t, _ -> Some t
         | None, None -> Sys.getenv "PRIGH_TOKEN"
         | None, Some _ -> None
       in
       (* Tools the backend runs inherit its environment. *)
       List.iter
         [ "PRIGH_TOKEN"
         ; "PRIGH_TOKENS"
         ; "PRIGH_HOST_TOKENS"
         ; "PRIGH_ALLOW_SIGNUP"
         ; "PRIGH_ACCOUNTS"
         ]
         ~f:Core_unix.unsetenv;
       let config = or_exit (Authentik.config_from_env ()) in
       let import = or_exit (Authentik_import.config_from_env config) in
       let backend_host =
         not
           (no_backend_host
            || Option.equal
                 String.equal
                 (Sys.getenv "PRIGH_NO_BACKEND_HOST")
                 (Some "1"))
       in
       let listen = Option.map listen ~f:(parse_listen_addr ~flag:"-listen") in
       let web = Option.map web ~f:(parse_listen_addr ~flag:"-web") in
       if open_browser && Option.is_none web
       then (
         eprintf "-open needs -web\n";
         exit 2);
       let stdio = stdio || (Option.is_none listen && Option.is_none web) in
       List.iter
         [ "-listen", listen; "-web", web ]
         ~f:(fun (flag, addr) ->
           Option.iter
             (Option.bind addr ~f:(fun (addr, _) ->
                Web_server.plaintext_warning ~flag addr))
             ~f:(eprintf "%s\n%!"));
       Eio_main.run
       @@ fun env ->
       Eio.Switch.run
       @@ fun sw ->
       let home_dir = home () in
       let access, admin =
         match namespaces with
         | None ->
           or_exit (Credentials_admin.lock_single ~sw ~home:home_dir);
           or_exit (Credentials_admin.check_single ~home:home_dir);
           None, None
         | Some namespaces ->
           or_exit (Credentials_admin.lock ~sw ~home:home_dir);
           let access =
             User_access.create_persistent
               ~home:home_dir
               ~allow_signup
               namespaces
               ~host_tokens:(Option.value host_tokens ~default:[])
               ~superusers:(Option.value superusers ~default:[])
             |> or_exit
           in
           let pull = Option.map import ~f:(Authentik_import.pull ~env) in
           let admin =
             Credentials_admin.start ~home:home_dir ~access ~pull |> or_exit
           in
           Some access, Some admin
       in
       let artifacts =
         or_exit (Artifact_http.configure ~home:home_dir access)
       in
       let nix_store =
         Nix_store.create
           ~sw
           ~now:(fun () -> Eio.Time.now (Eio.Stdenv.clock env))
           (match from_env nix_gc_helper "PRIGH_NIX_GC_HELPER" with
            | Some dir -> Nix_store_ops.helper ~env ~dir
            | None -> Nix_store_ops.local ~env)
       in
       let shares =
         Option.map access ~f:(fun _ ->
           Account_shares.create
             ~enabled:
               (not
                  (no_sharing
                   || Option.equal
                        String.equal
                        (Sys.getenv "PRIGH_SHARING")
                        (Some "off")))
             ())
       in
       let backups = ref None in
       let start_backups auth =
         let service =
           Backups.create ~home:home_dir ~auth ~now:(fun () ->
             Eio.Time.now (Eio.Stdenv.clock env))
         in
         backups := Some service;
         service
       in
       (* With no accounts yet there is no initial server to create the scheduler. *)
       Option.iter access ~f:(fun _ ->
         ignore (start_backups (Auth_store.default_path ()) : Backups.t));
       let create_server ?token ?namespace ?world () =
         let member =
           Option.map2 shares namespace ~f:(fun shares user ->
             Option.iter world ~f:(fun (world : Namespace.World.t) ->
               Account_shares.register
                 shares
                 ~user
                 ~store:world.store
                 ~home:world.home);
             { Account_shares.Member.shares; user })
         in
         let { Setup.session
             ; cwd
             ; new_agent
             ; world
             ; models
             ; forges
             ; memory
             ; user_info
             ; custom_instructions
             ; mcp_settings
             ; mcp_auth
             ; questions
             ; search
             }
           =
           let artifact_tools =
             match artifacts, namespace with
             | Some t, Some user -> Artifact_http.tools t ~user
             | _ -> []
           in
           make_agent ~env ~sw ~backend_host ?world ?member ~artifact_tools ()
         in
         let login =
           Login_manager.create
             ~env
             ~sw
             ~getenv:world.getenv
             ~models
             ~store:world.store
             ()
         in
         let default_agent =
           Option.map session ~f:(fun session ->
             if Option.is_some namespace
             then (
               eprintf "-session cannot be combined with -tokens\n";
               exit 2);
             new_agent ~session ~cwd:(Session.cwd session) ())
         in
         let backups =
           match !backups with
           | Some service -> service
           | None ->
             let auth =
               match namespace with
               | None -> Auth_store.path world.store
               | Some _ -> Auth_store.default_path ()
             in
             start_backups auth
         in
         let server =
           Rpc_server.create
             ~env
             ~sw
             ~backups
             ?token
             ?namespace
             ?member
             ~ledger:(Account_ledger.create ~home:world.home)
             ~backend_host
             ~home:world.home
             ~nix_store
             ~login
             ~forges
             ~memory
             ~user_info
             ~custom_instructions
             ~mcp_settings
             ~mcp_auth
             ~sessions_dir:world.sessions_dir
             ~cwd
             ~engines
             ~new_agent
             ?default_agent
             ()
         in
         Option.iter admin ~f:(Rpc_server.set_credentials_admin server);
         Rpc_server.serve_questions server questions;
         search := Rpc_server.search_hits server;
         Rpc_server.clean_leftovers server;
         Rpc_server.start_background server;
         server
       in
       let router =
         match access with
         | None -> Rpc_router.single (create_server ?token ())
         | Some access ->
           Rpc_router.namespaced
             access
             ~home:(home ())
             ~legacy_auth_file:(Auth_store.default_path ())
             ~create_server:(fun namespace world ->
               create_server
                 ~token:namespace.token
                 ~namespace:namespace.name
                 ~world
                 ())
       in
       Option.iter !backups ~f:(Backups.start ~sw ~env);
       Option.iter listen ~f:(fun (addr, port) ->
         let socket =
           listen_or_exit ~flag:"-listen" (addr, port) (fun () ->
             Eio.Net.listen
               ~sw
               ~backlog:16
               ~reuse_addr:true
               (Eio.Stdenv.net env)
               (`Tcp (addr, port)))
         in
         eprintf
           "prigh: listening on %s\n%!"
           (Format.asprintf
              "%a"
              Eio.Net.Sockaddr.pp
              (Eio.Net.listening_addr socket));
         Eio.Fiber.fork ~sw (fun () ->
           Guarded.accept_loop
             ~sw
             ~clock:(Eio.Stdenv.clock env)
             ~on_error:(fun exn ->
               eprintf "prigh: connection failed: %s\n%!" (Exn.to_string exn))
             socket
             (fun flow _addr ->
                Web_server.keepalive flow;
                Rpc_router.serve_connection router ~input:flow ~output:flow)));
       Option.iter web ~f:(fun (addr, port) ->
         (* Any terminal of a session is the same shell, whichever tab opens it. *)
         let terminals = Terminals.create ~env ~sw () in
         let account_route =
           Account_http.create ~env ~config ~access:(Rpc_router.access router)
         in
         Rpc_router.iter_servers router ~f:(fun server ->
           Rpc_server.on_session_deleted server ~f:(Terminals.kill terminals));
         let root =
           match web_root with
           | Some dir -> Some dir
           | None -> find_web_root ()
         in
         let port =
           listen_or_exit ~flag:"-web" (addr, port) (fun () ->
             Web_server.listen
               ~env
               ~sw
               ~addr
               ~port
               ~root
               ?isolate:(Option.map artifacts ~f:Artifact_http.isolate)
               ~routes:(fun request ->
                 match
                   List.find_map
                     [ Mcp_callback.route
                     ; account_route
                     ; Artifact_http.dispatch ~env artifacts
                     ]
                     ~f:(fun route -> route request)
                 with
                 | Some handler -> Some handler
                 | None ->
                   Cli_signin_grant.route
                     ~authenticate:(fun ~host ~token ~user ->
                       match Rpc_router.authenticate router ?user ~token () with
                       | Ok (_, Some login) when host ->
                         (match User_access.Signed_in.pair_host login with
                          | Ok pair -> Ok (Some pair)
                          | Error _ -> Error User_access.unauthorised)
                       | Ok _ -> Ok None
                       | Error _ -> Error User_access.unauthorised)
                     request)
               ~websockets:
                 [ "/ws", Web_server.serve_rpc router
                 ; "/terminal", Web_server.serve_terminal router terminals
                 ]
               ~on_lines:(Rpc_router.serve_lines router)
               ())
         in
         let host =
           match Format.asprintf "%a" Eio.Net.Ipaddr.pp addr with
           | "0.0.0.0" -> "127.0.0.1"
           | "::" -> "::1"
           | host -> host
         in
         let url = Web_server.browser_url ~host ~port in
         Mcp_auth.set_web_base url;
         eprintf "prigh: prigh-web on %s\n%!" url;
         (match root with
          | Some root -> eprintf "prigh: serving prigh-web from %s\n%!" root
          | None ->
            eprintf
              "prigh: no prigh-web site found (-web-root or $PRIGH_WEB_ROOT); \
               only WebSockets are served\n\
               %!");
         if open_browser then open_in_browser url);
       if stdio
       then (
         Rpc_router.serve_connection
           ~finish_requests:true
           router
           ~input:(Eio.Stdenv.stdin env)
           ~output:(Eio.Stdenv.stdout env);
         (* The spawning frontend went away: stop everything. *)
         Rpc_router.shutdown router;
         exit 0)
       else
         (* The web listener is a daemon fiber; keep the switch alive. *)
         Eio.Fiber.await_cancel ())
;;

(* A pasted sign-in code: with [-paste], or when the program runs over SSH
   and someone is at its terminal to paste it. *)
let terminal_paste ~env ~flag =
  Option.some_if
    (flag
     || (Browser_signin.Paste.wanted ~flag ~getenv:Sys.getenv
         && Core_unix.isatty Core_unix.stdin))
    (Browser_signin.Paste.stdin ~env)
;;

let browser_signin_command =
  Command.basic
    ~summary:
      "Sign in through the browser to the sign-in proxy (authentik, \
       oauth2-proxy...) in front of a backend's site, and save its cookie with \
       the saved connection"
    ~readme:(fun () ->
      "Opens the backend's prigh-web at a one-time sign-in link: sign in to \
       the proxy and to prigh there, and allow the sign-in. The proxy's cookie \
       is then saved with the connection (~/.prigh/tui-connection.sexp) for \
       prigh-tui, prigh tool-host -remote, prigh web and prigh desktop. They \
       also run this themselves when they meet the proxy's login page.")
    (let%map_open.Command connect =
       flag
         "-connect"
         (optional string)
         ~doc:
           "URL the backend's prigh-web URL (default: $PRIGH_CONNECT, else the \
            saved connection)"
     and program =
       flag
         "-program"
         (optional string)
         ~doc:
           "NAME who asks, as the page names it (tui, tool-host, web, desktop)"
     and json =
       flag
         "-json"
         no_arg
         ~doc:
           " print JSON lines on stdout ({\"url\", \"port\", \"paste\"}, then \
            the sign-in or {\"error\"}; {\"paste_error\"} for a pasted code \
            that does not open) and save nothing: for prigh-tui, which writes \
            a pasted code to stdin as a line"
     and no_browser =
       flag "-no-browser" no_arg ~doc:" print the URL without opening it"
     and paste =
       flag
         "-paste"
         no_arg
         ~doc:
           " also take the code the page shows after Allow, pasted on stdin \
            (the default over SSH, but not with -json; PRIGH_SIGNIN_PASTE=0 or \
            1 overrides)"
     in
     fun () ->
       let home = home () in
       let fail message =
         if json
         then
           print_endline
             (Jsonaf.to_string (`Object [ "error", `String message ]))
         else eprintf "prigh browser-signin: %s\n%!" message;
         exit 2
       in
       let program =
         match program with
         | None -> Browser_signin.Program.Tui
         | Some name ->
           (match Browser_signin.Program.of_string name with
            | Some program -> program
            | None ->
              fail
                (sprintf
                   "-program %s: one of %s"
                   name
                   (String.concat
                      ~sep:", "
                      (List.map
                         Browser_signin.Program.all
                         ~f:Browser_signin.Program.to_string))))
       in
       let remote =
         match
           Backend_choice.choose
             ~home
             ~flags:{ connect; token = None; user = None }
             ~env:(Backend_choice.env ())
         with
         | Ok { remote; _ } when not remote.lines -> remote
         | Ok { remote; _ } ->
           fail
             (sprintf
                "%s is a HOST:PORT: only a prigh-web URL (https://host/) can \
                 be behind a sign-in proxy"
                (Backend_address.to_string remote))
         | Error e ->
           fail
             (Backend_choice.Error.to_string_hum
                e
                ~no_backend:
                  "no backend: pass -connect https://host/ (its prigh-web URL)")
       in
       let open_url = if no_browser then None else Some open_in_browser in
       let result =
         Eio_main.run
         @@ fun env ->
         if json
         then (
           let paste = Option.some_if paste (Browser_signin.Paste.stdin ~env) in
           Browser_signin.run
             ~env
             ~program
             ?paste
             ~on_refused:(fun error ->
               print_endline
                 (Jsonaf.to_string (`Object [ "paste_error", `String error ])))
             remote
             ~on_url:(fun ~url ~port ->
               print_endline
                 (Jsonaf.to_string
                    (`Object
                        [ "url", `String url
                        ; "port", `Number (Int.to_string port)
                        ; ( "paste"
                          , if Option.is_some paste then `True else `False )
                        ]));
               Option.iter open_url ~f:(fun open_url -> open_url url)))
         else
           Browser_signin.run_on_terminal
             ~env
             ~program
             ~say:(eprintf "prigh browser-signin: %s\n%!")
             ?open_url
             ?paste:(terminal_paste ~env ~flag:paste)
             ~why:"signing in"
             remote
       in
       match result with
       | Error error -> fail error
       | Ok grant when json ->
         let string = Option.value_map ~default:`Null ~f:(fun s -> `String s) in
         print_endline
           (Jsonaf.to_string
              (`Object
                  [ "proxy_cookie", `String grant.proxy_cookie
                  ; "token", string grant.token
                  ; "user", string grant.user
                  ]))
       | Ok grant ->
         (match Saved_connection.load ~home with
          | Ok (Some saved)
            when String.equal saved.connect (Backend_address.to_string remote)
            -> ()
          | Ok _ | Error _ ->
            (match
               Saved_connection.save
                 ~home
                 { connect = Backend_address.to_string remote
                 ; token = None
                 ; user = None
                 ; proxy_cookie = None
                 }
             with
             | Ok () -> ()
             | Error e -> fail (Error.to_string_hum e)));
         (match Backend_choice.remember_signin ~home remote grant with
          | Ok () ->
            eprintf
              "prigh browser-signin: signed in; saved for %s in %s\n%!"
              (Backend_address.to_string remote)
              (Saved_connection.file ~home)
          | Error e -> fail (Error.to_string_hum e)))
;;

module Computer_flag = struct
  let param =
    Command.Param.flag
      "-computer"
      Command.Param.no_arg
      ~doc:
        " let sessions see and drive this machine's desktop (the computer \
         tool), through prigh-computer ($PRIGH_COMPUTER, else on PATH)"
  ;;

  (* Off, with the reason on stderr, when there is no screen to control. *)
  let enable ~env ~sw ~log on =
    if not on
    then None
    else (
      match Computer_helper.enable ~env ~sw with
      | Ok helper ->
        log
          (sprintf
             "computer use is on: %s"
             (Computer_info.to_string_hum (Computer_helper.info helper)));
        Some helper
      | Error e ->
        log (sprintf "computer use is off: %s" (Error.to_string_hum e));
        None)
  ;;
end

let tool_host_command =
  Command.basic
    ~summary:
      "Run tools and terminals on this machine for a backend: as a frontend's \
       worker (JSON lines on stdin/stdout), or with -connect or -remote as a \
       tool host connected to the backend"
    (let%map_open.Command connect =
       flag
         "-connect"
         (optional string)
         ~doc:
           "HOST:PORT|URL connect to a backend's JSON-lines port (-listen or \
            -web), or to its prigh-web URL (wss://host/ws behind a TLS proxy), \
            and serve it, reconnecting when the connection drops"
     and remote =
       flag
         "-remote"
         no_arg
         ~doc:
           " connect to $PRIGH_CONNECT, else the connection saved by prigh-tui \
            or prigh web (~/.prigh/tui-connection.sexp), as -connect does"
     and token =
       flag
         "-token"
         (optional string)
         ~doc:
           "SECRET the backend's token (default: $PRIGH_TOKEN, else the saved \
            one when connecting to the saved address)"
     and user =
       flag
         "-user"
         (optional string)
         ~doc:
           "NAME the user (namespace) name to log in as, with -token as its \
            password (default: $PRIGH_USER, else the saved one)"
     and name =
       flag
         "-name"
         (optional string)
         ~doc:
           "NAME how the host is shown (default: $PRIGH_HOST_NAME or the \
            hostname)"
     and paste =
       flag "-code" no_arg ~doc:" accept a browser sign-in code on stdin"
     and host_id =
       flag
         "-host-id"
         (optional string)
         ~doc:
           "ID what sessions know this host by, so they resume on it when it \
            reconnects or restarts (default: the machine's, kept in \
            ~/.prigh/host-id and shared with the TUI)"
     and cwd =
       flag
         "-cwd"
         (optional string)
         ~doc:"DIR the host's directory (default: the current one)"
     and computer = Computer_flag.param in
     fun () ->
       if Option.is_none connect && not remote
       then
         Eio_main.run
         @@ fun env ->
         Eio.Switch.run
         @@ fun sw ->
         Tool_host.run
           ~env
           ?computer:
             (Computer_flag.enable
                ~env
                ~sw
                ~log:(eprintf "prigh tool-host: %s\n%!")
                computer)
           ~input:(Eio.Stdenv.stdin env)
           ~output:(Eio.Stdenv.stdout env)
           ()
       else (
         let home = home () in
         let fail fmt =
           ksprintf
             (fun message ->
                eprintf "prigh tool-host: %s\n%!" message;
                exit 2)
             fmt
         in
         let choice =
           match
             Backend_choice.choose
               ~home
               ~flags:{ connect; token; user }
               ~env:(Backend_choice.env ())
           with
           | Ok choice -> choice
           | Error e ->
             fail
               "%s"
               (Backend_choice.Error.to_string_hum
                  e
                  ~no_backend:
                    "no backend to connect to: pass -connect HOST:PORT (or a \
                     prigh-web URL such as wss://host/ws) and -token SECRET, \
                     set $PRIGH_CONNECT, or save a connection first with \
                     prigh-tui -connect HOST:PORT -token SECRET (or prigh web \
                     -connect HOST:PORT -token SECRET).")
         in
         let cwd =
           match cwd with
           | None -> Core_unix.getcwd ()
           | Some dir when Sys_unix.is_directory_exn dir ->
             Filename_unix.realpath dir
           | Some dir ->
             fail "-cwd %s: no such directory (mkdir -p it first)" dir
         in
         let host_id =
           Host_id.choose ?given:host_id ~home ~warn:(eprintf "%s\n%!") ()
         in
         let name = Option.value name ~default:(Machine_name.get ()) in
         (* Not for the tools it runs. *)
         List.iter
           [ "PRIGH_TOKEN"; "PRIGH_USER"; "PRIGH_CONNECT" ]
           ~f:Core_unix.unsetenv;
         let credentials : Web_connect.Credentials.t =
           match choice.token_source with
           | Some (Saved _) when paste -> { token = None; user }
           | _ -> choice.credentials
         in
         let refused =
           Eio_main.run
           @@ fun env ->
           Eio.Switch.run
           @@ fun sw ->
           Tool_host.connect
             ~env
             ?computer:
               (Computer_flag.enable
                  ~env
                  ~sw
                  ~log:(eprintf "prigh tool-host: %s\n%!")
                  computer)
             ~signin:(fun ~why remote ->
               let result =
                 Browser_signin.run_on_terminal
                   ~env
                   ~program:Tool_host
                   ~say:(eprintf "prigh tool-host: %s\n%!")
                   ?paste:(terminal_paste ~env ~flag:paste)
                   ~why
                   remote
               in
               Result.iter result ~f:(fun grant ->
                 if not (String.is_empty grant.proxy_cookie)
                 then (
                   match Backend_choice.remember_signin ~home remote grant with
                   | Ok () -> ()
                   | Error e ->
                     eprintf
                       "prigh tool-host: could not save the sign-in: %s\n%!"
                       (Error.to_string_hum e)));
               result)
             ~backend:choice.remote
             ~token:credentials.token
             ?user:credentials.user
             ~host_id
             ~name
             ~cwd
             ()
         in
         eprintf
           "prigh tool-host: %s\n%s\n"
           (Error.to_string_hum refused)
           (Backend_choice.refused_hint choice);
         exit 1))
;;

(* What [prigh web] and [prigh desktop] share: their flags' checks. *)
module Remote_choice = struct
  let tools ~fail tools =
    match Option.map tools ~f:Web_connect.Tools.of_string with
    | None -> Web_connect.Tools.Local
    | Some (Ok tools) -> tools
    | Some (Error e) -> fail (Error.to_string_hum e)
  ;;

  let web_root ~fail web_root =
    match Option.first_some web_root (find_web_root ()) with
    | Some root when Sys_unix.is_directory_exn root -> root
    | Some root ->
      fail
        (sprintf
           "no prigh-web site in %s: build it (cd frontend && dune build \
            ./web/bin/site) or pass -web-root DIR"
           root)
    | None ->
      fail
        "no prigh-web site found: build it (cd frontend && dune build \
         ./web/bin/site), or pass -web-root DIR (or $PRIGH_WEB_ROOT)"
  ;;

  let cwd ~fail = function
    | None -> Core_unix.getcwd ()
    | Some dir when Sys_unix.is_directory_exn dir -> Filename_unix.realpath dir
    | Some dir ->
      fail (sprintf "-cwd %s: no such directory (mkdir -p it first)" dir)
  ;;

  (* Not for the tools the tool host runs. *)
  let unsetenv () =
    List.iter
      [ "PRIGH_TOKEN"; "PRIGH_USER"; "PRIGH_CONNECT" ]
      ~f:Core_unix.unsetenv
  ;;
end

let web_command =
  Command.basic
    ~summary:
      "Serve prigh-web on this machine for a backend elsewhere (no backend \
       runs here), signing the page in and running its tools here"
    (let%map_open.Command connect =
       flag
         "-connect"
         (optional string)
         ~doc:
           "HOST:PORT|URL the backend: its -web (or -listen) port, or its \
            prigh-web URL (wss://host/ws, https://host/prigh/) behind a TLS \
            proxy (default: $PRIGH_CONNECT, else the connection saved by \
            prigh-tui or an earlier prigh web; -connect is saved)"
     and (_ : bool) =
       flag
         "-remote"
         no_arg
         ~doc:
           " the saved connection (or $PRIGH_CONNECT), as without -connect \
            (what makes ./prigh -web run this)"
     and token =
       flag
         "-token"
         (optional string)
         ~doc:
           "SECRET the backend's token (default: $PRIGH_TOKEN, else the saved \
            one)"
     and user =
       flag
         "-user"
         (optional string)
         ~doc:"NAME the user to sign in as (default: $PRIGH_USER, else saved)"
     and tools =
       flag
         "-tools"
         (optional string)
         ~doc:
           "local|remote run sessions' tools on this machine (local, the \
            default: a tool host connects to the backend) or on the backend"
     and name =
       flag
         "-name"
         (optional string)
         ~doc:
           "NAME how this machine's tool host is shown (default: \
            $PRIGH_HOST_NAME or the hostname)"
     and host_id =
       flag
         "-host-id"
         (optional string)
         ~doc:"ID the tool host's id (default: the machine's, ~/.prigh/host-id)"
     and cwd =
       flag
         "-cwd"
         (optional string)
         ~doc:"DIR the tool host's directory (default: the current one)"
     and listen =
       flag
         "-listen"
         (optional string)
         ~doc:
           "HOST:PORT serve the site there (default: $PRIGH_WEB_LISTEN, else \
            127.0.0.1:7790 or the next free port)"
     and web_root =
       flag
         "-web-root"
         (optional string)
         ~doc:
           "DIR the built prigh-web site (default: $PRIGH_WEB_ROOT or the dune \
            build)"
     and open_browser = flag "-open" no_arg ~doc:" open the page in a browser"
     and computer = Computer_flag.param in
     fun () ->
       let home = home () in
       let fail ?(code = 2) fmt =
         ksprintf
           (fun message ->
              eprintf "prigh web: %s\n%!" message;
              exit code)
           fmt
       in
       let { Backend_choice.remote; credentials; source; save; _ } =
         match
           Backend_choice.choose
             ~home
             ~flags:{ connect; token; user }
             ~env:(Backend_choice.env ())
         with
         | Ok choice -> choice
         | Error e ->
           fail
             "%s"
             (Backend_choice.Error.to_string_hum
                e
                ~no_backend:
                  "no backend to connect to: pass -connect HOST:PORT (or a \
                   prigh-web URL such as wss://host/ws), which is saved for \
                   next time.\n\
                   For prigh-web with a backend on this machine, run prigh \
                   serve -web 127.0.0.1:7790 (./prigh -web without -connect or \
                   -remote).")
       in
       let fail_with message = fail "%s" message in
       let tools = Remote_choice.tools ~fail:fail_with tools in
       let root = Remote_choice.web_root ~fail:fail_with web_root in
       let getenv var =
         Option.filter (Sys.getenv var) ~f:(Fn.non String.is_empty)
       in
       let listen : Web_connect.Listen.t =
         match listen, getenv "PRIGH_WEB_LISTEN" with
         | Some spec, _ ->
           let addr, port = parse_listen_addr ~flag:"-listen" spec in
           At (addr, port)
         | None, Some spec ->
           let addr, port = parse_listen_addr ~flag:"$PRIGH_WEB_LISTEN" spec in
           At (addr, port)
         | None, None -> From (Eio.Net.Ipaddr.V4.loopback, 7790)
       in
       let cwd = Remote_choice.cwd ~fail:fail_with cwd in
       let host_id =
         Host_id.choose ?given:host_id ~home ~warn:(eprintf "%s\n%!") ()
       in
       Remote_choice.unsetenv ();
       Eio_main.run
       @@ fun env ->
       Eio.Switch.run
       @@ fun sw ->
       let check remote credentials =
         match Web_connect.Check.run ~env remote credentials with
         | Ok () -> ()
         | Error error ->
           fail
             ~code:1
             "%s"
             (Web_connect.Check.explain error remote ~source credentials)
       in
       let first = Web_connect.Check.run ~env remote credentials in
       let grant =
         match first with
         | Error (Signin_required why) ->
           (match
              Browser_signin.run_on_terminal
                ~env
                ~program:Web
                ~say:(eprintf "prigh web: %s\n%!")
                ~open_url:open_in_browser
                ?paste:(terminal_paste ~env ~flag:false)
                ~why
                remote
            with
            | Ok grant -> Some grant
            | Error error -> fail ~code:1 "not signed in: %s" error)
         | Ok () | Error _ -> None
       in
       let remote, (credentials : Web_connect.Credentials.t) =
         match grant with
         | None -> remote, credentials
         | Some grant ->
           ( Backend_address.with_proxy_cookie remote (Some grant.proxy_cookie)
           , if Option.is_some credentials.token
             then credentials
             else { token = grant.token; user = grant.user } )
       in
       (match grant, first with
        | None, Ok () -> ()
        | None, Error error ->
          fail
            ~code:1
            "%s"
            (Web_connect.Check.explain error remote ~source credentials)
        | Some _, _ -> check remote credentials);
       let report_unsaved = function
         | Ok () -> ()
         | Error e ->
           eprintf
             "prigh web: cannot save the connection: %s\n%!"
             (Error.to_string_hum e)
       in
       Option.iter save ~f:(fun connection ->
         report_unsaved (Saved_connection.save ~home connection));
       Option.iter grant ~f:(fun grant ->
         report_unsaved (Backend_choice.remember_signin ~home remote grant));
       let log line = eprintf "prigh web: %s\n%!" line in
       let listen_addr =
         match listen with
         | At (addr, port) | From (addr, port) | From_or_any (addr, port) ->
           addr, port
       in
       let started =
         listen_or_exit ~flag:"-listen" listen_addr (fun () ->
           Web_connect.start
             ~env
             ~sw
             ~log
             { remote
             ; credentials
             ; tools
             ; name = Option.value name ~default:(Machine_name.get ())
             ; host_id
             ; cwd
             ; computer = Computer_flag.enable ~env ~sw ~log computer
             ; listen
             ; root
             })
       in
       log
         (sprintf
            "prigh-web for %s on %s"
            (Backend_address.to_string remote)
            started.url);
       (match started.tool_host with
        | `Connected ->
          log
            (sprintf
               "tools run on this machine, in %s (-tools remote: on the \
                backend)"
               cwd)
        | `Connecting ->
          log
            "the tool host is still connecting: tools run on this machine once \
             it is"
        | `Refused _ -> ()
        | `Off -> log "tools run on the backend (-tools remote)");
       log "the link signs the page in once; Ctrl+C stops";
       if open_browser then open_in_browser started.url;
       Eio.Fiber.await_cancel ())
;;

let desktop_command =
  Command.basic
    ~summary:
      "The desktop app's process: runs this machine's tools for a backend \
       elsewhere (the saved connection, or one typed into the connect form it \
       serves here), prints where the window should be as JSON lines (the \
       backend's own prigh-web, or with -ui local prigh-web served here, \
       signed in) and runs until stdin closes (so give it a pipe, not \
       /dev/null), the page quits, or SIGTERM"
    (let%map_open.Command connect =
       flag
         "-connect"
         (optional string)
         ~doc:
           "HOST:PORT|URL the backend (default: $PRIGH_CONNECT, else the saved \
            connection; without one the page asks for it)"
     and token =
       flag
         "-token"
         (optional string)
         ~doc:
           "SECRET the backend's token (default: $PRIGH_TOKEN, else the saved \
            one)"
     and user =
       flag
         "-user"
         (optional string)
         ~doc:"NAME the user to sign in as (default: $PRIGH_USER, else saved)"
     and ui =
       flag
         "-ui"
         (optional string)
         ~doc:
           "remote|local the window shows the backend's own prigh-web, signed \
            in to there (remote, the default), or prigh-web served by this \
            prigh, relayed and signed in for you (local)"
     and tools =
       flag
         "-tools"
         (optional string)
         ~doc:
           "local|remote run sessions' tools on this machine (local, the \
            default) or on the backend"
     and name =
       flag
         "-name"
         (optional string)
         ~doc:
           "NAME how this machine's tool host is shown (default: \
            $PRIGH_HOST_NAME or the hostname)"
     and host_id =
       flag
         "-host-id"
         (optional string)
         ~doc:"ID the tool host's id (default: the machine's, ~/.prigh/host-id)"
     and cwd =
       flag
         "-cwd"
         (optional string)
         ~doc:"DIR the tool host's directory (default: the current one)"
     and listen =
       flag
         "-listen"
         (optional string)
         ~doc:
           "HOST:PORT serve the site there (default: 127.0.0.1:7780, else the \
            next free port, else any)"
     and web_root =
       flag
         "-web-root"
         (optional string)
         ~doc:
           "DIR the built prigh-web site (default: $PRIGH_WEB_ROOT or the dune \
            build)"
     and computer = Computer_flag.param in
     fun () ->
       let home = home () in
       let fail message =
         eprintf "prigh desktop: %s\n%!" message;
         exit 2
       in
       let tools = Remote_choice.tools ~fail tools in
       let ui : Desktop_sidecar.Ui.t =
         match Option.map ui ~f:String.lowercase with
         | None | Some "remote" -> Remote
         | Some "local" -> Local
         | Some other -> fail (sprintf "-ui %S: expected remote or local" other)
       in
       let root = Remote_choice.web_root ~fail web_root in
       let cwd = Remote_choice.cwd ~fail cwd in
       let listen : Web_connect.Listen.t =
         match listen with
         | Some spec ->
           let addr, port = parse_listen_addr ~flag:"-listen" spec in
           At (addr, port)
         | None -> From_or_any (Eio.Net.Ipaddr.V4.loopback, 7780)
       in
       let flags = { Saved_connection.Settings.connect; token; user } in
       let env = Backend_choice.env () in
       let initial : Desktop_sidecar.Initial.t =
         match Backend_choice.choose ~home ~flags ~env with
         | Ok { remote; credentials; source; save; _ } ->
           Check { remote; credentials; source; save }
         | Error e ->
           Form
             { address = Option.first_some flags.connect env.connect
             ; user = Option.first_some flags.user env.user
             ; error =
                 (match e with
                  | No_backend -> None
                  | Unreadable_saved _ ->
                    Some
                      (Backend_choice.Error.to_string_hum e ~no_backend:""
                       ^ "\nConnecting here replaces it.")
                  | Bad_address _ ->
                    Some (Backend_choice.Error.to_string_hum e ~no_backend:""))
             }
       in
       let host_id =
         Host_id.choose
           ?given:host_id
           ~home
           ~warn:(eprintf "prigh desktop: %s\n%!")
           ()
       in
       Remote_choice.unsetenv ();
       let log line = eprintf "prigh desktop: %s\n%!" line in
       let listen_addr =
         match listen with
         | At (addr, port) | From (addr, port) | From_or_any (addr, port) ->
           addr, port
       in
       (* SIGTERM or SIGHUP (the shell's fallback, a logout) quits as stdin
          closing does, stopping the tools' processes. *)
       let signalled = Atomic.make false in
       let signal = Eio.Condition.create () in
       List.iter [ Stdlib.Sys.sigterm; Stdlib.Sys.sighup ] ~f:(fun s ->
         Stdlib.Sys.set_signal
           s
           (Signal_handle
              (fun (_ : int) ->
                Atomic.set signalled true;
                Eio.Condition.broadcast signal)));
       let ended =
         Eio_main.run
         @@ fun env ->
         Eio.Switch.run
         @@ fun sw ->
         (* Probed in the background: the tool host waits for it, the page
            does not. *)
         let computer =
           let probed, set_probed = Eio.Promise.create () in
           Eio.Fiber.fork ~sw (fun () ->
             Eio.Promise.resolve
               set_probed
               (Computer_flag.enable ~env ~sw ~log computer));
           probed
         in
         listen_or_exit ~flag:"-listen" listen_addr (fun () ->
           Desktop_sidecar.run
             ~env
             ~log
             ~stopped:(fun () ->
               Eio.Condition.loop_no_mutex signal (fun () ->
                 Option.some_if (Atomic.get signalled) ()))
             ~on_page:(fun page ->
               print_endline (Desktop_sidecar.Page.to_json_line page);
               Out_channel.flush stdout)
             ~stdin:(Eio.Stdenv.stdin env)
             { initial
             ; ui
             ; tools
             ; name = Option.value name ~default:(Machine_name.get ())
             ; host_id
             ; cwd
             ; computer
             ; listen
             ; root
             ; save = Saved_connection.save ~home
             ; remember_signin = Backend_choice.remember_signin ~home
             })
       in
       log
         (match ended with
          | Quit -> "quit"
          | Stdin_closed -> "stdin closed: the window is gone"
          | Stopped -> "stopped by a signal");
       exit 0)
;;

let mcp_bridge_command =
  Command.basic
    ~summary:
      "Serve prigh's tools to a harness prigh runs on this tool host (Codex, \
       an ACP agent): a stdio MCP server relaying to the socket in \
       $PRIGH_MCP_SOCKET. The harness starts it; not for use by hand"
    (let%map_open.Command () = return () in
     fun () ->
       match
         Eio_main.run (fun env ->
           Mcp_bridge.run
             env
             ~socket:(Sys.getenv Mcp_bridge.socket_env)
             ~token:(Sys.getenv Mcp_bridge.token_env))
       with
       | Ok () -> ()
       | Error e ->
         eprintf "prigh mcp-bridge: %s\n" (Error.to_string_hum e);
         exit 1)
;;

let acp_command =
  Command.basic
    ~summary:
      "Serve the Agent Client Protocol on stdin/stdout, for editors (Zed, \
       Neovim, Emacs...): with its own backend in this process, or with \
       -connect a client of a running prigh serve"
    (let%map_open.Command make_agent = common_params
     and connect =
       flag
         "-connect"
         (optional string)
         ~doc:
           "HOST:PORT use the backend at this JSON-lines port (prigh serve \
            -listen or -web) instead of one in this process: its sessions are \
            shared with the TUI and prigh-web"
     and token =
       flag
         "-token"
         (optional string)
         ~doc:
           "SECRET with -connect: the backend's token (default: $PRIGH_TOKEN)"
     and user =
       flag
         "-user"
         (optional string)
         ~doc:
           "NAME with -connect: the user (namespace) to log in as, with -token \
            as its password (default: $PRIGH_USER)"
     and name =
       flag
         "-name"
         (optional string)
         ~doc:
           "NAME how this machine is shown as a tool host (default: \
            $PRIGH_HOST_NAME or the hostname)"
     and host_id =
       flag
         "-host-id"
         (optional string)
         ~doc:
           "ID what sessions know this machine by as a tool host (default: the \
            machine's, kept in ~/.prigh/host-id)"
     and no_tool_host =
       flag
         "-no-tool-host"
         no_arg
         ~doc:
           " with -connect: do not run tools here, leave them where the \
            backend runs them (the editor then does not see file reads and \
            writes)"
     in
     fun () ->
       let fail fmt =
         ksprintf
           (fun s ->
              eprintf "prigh acp: %s\n" s;
              exit 2)
           fmt
       in
       let connect =
         Option.map connect ~f:(fun spec ->
           match String.rsplit2 spec ~on:':' with
           | Some (host, port)
             when (not (String.is_empty host))
                  && Option.is_some (Int.of_string_opt port) ->
             host, Int.of_string port
           | _ ->
             fail
               "-connect must be HOST:PORT (the backend's -listen or -web \
                address), got %S"
               spec)
       in
       if Option.is_none connect
       then (
         if Option.is_some token || Option.is_some user
         then fail "-token and -user need -connect";
         if no_tool_host then fail "-no-tool-host needs -connect");
       let token = Option.first_some token (Sys.getenv "PRIGH_TOKEN") in
       let user = Option.first_some user (Sys.getenv "PRIGH_USER") in
       List.iter [ "PRIGH_TOKEN"; "PRIGH_USER" ] ~f:Core_unix.unsetenv;
       (* Only protocol messages go to stdout: anything else printed there
          goes to stderr. *)
       let protocol_out =
         Core_unix.out_channel_of_descr (Core_unix.dup Core_unix.stdout)
       in
       Core_unix.dup2 ~src:Core_unix.stderr ~dst:Core_unix.stdout ();
       Eio_main.run
       @@ fun env ->
       Eio.Switch.run
       @@ fun sw ->
       let cwd = Core_unix.getcwd () in
       let tool_host =
         if no_tool_host
         then None
         else
           Some
             { Acp.Tool_host_config.host_id =
                 Host_id.choose
                   ?given:host_id
                   ~home:(home ())
                   ~warn:(eprintf "prigh acp: %s\n%!")
                   ()
             ; name = Option.value name ~default:(Machine_name.get ())
             ; cwd
             }
       in
       let in_process, connector =
         match connect with
         | Some (host, port) ->
           None, Rpc_client.Connector.tcp ~env ~sw ~host ~port
         | None ->
           let { Setup.session
               ; cwd
               ; new_agent
               ; world
               ; models
               ; forges
               ; memory
               ; user_info
               ; custom_instructions
               ; mcp_settings
               ; mcp_auth
               ; questions
               ; search
               }
             =
             make_agent ~env ~sw ~backend_host:false ()
           in
           if Option.is_some session
           then
             fail
               "-session does not apply: the editor opens sessions \
                (session/load, session/list)";
           let login =
             Login_manager.create
               ~env
               ~sw
               ~getenv:world.getenv
               ~models
               ~store:world.store
               ()
           in
           let server =
             Rpc_server.create
               ~env
               ~sw
               ~backend_host:false
               ~home:world.home
               ~login
               ~forges
               ~memory
               ~user_info
               ~custom_instructions
               ~mcp_settings
               ~mcp_auth
               ~sessions_dir:world.sessions_dir
               ~cwd
               ~new_agent
               ()
           in
           Rpc_server.serve_questions server questions;
           search := Rpc_server.search_hits server;
           Some server, Rpc_client.Connector.in_process server
       in
       let stdin =
         Eio.Buf_read.of_flow (Eio.Stdenv.stdin env) ~max_size:Int.max_value
       in
       Acp.serve
         ~env
         { connector; token; user; tool_host }
         ~read_line:(fun () ->
           match Eio.Buf_read.line stdin with
           | line -> Some line
           | exception End_of_file -> None)
         ~write_line:(fun line ->
           Eio_unix.run_in_systhread (fun () ->
             Out_channel.output_string protocol_out line;
             Out_channel.output_char protocol_out '\n';
             Out_channel.flush protocol_out));
       Option.iter in_process ~f:Rpc_server.shutdown;
       exit 0)
;;

(* The CLI's view of the legacy (non-namespace) world. *)
let with_registry ~store f =
  Eio_main.run
  @@ fun env ->
  Eio.Switch.run
  @@ fun sw ->
  let models =
    Model_registry.create
      ~env
      ~sw
      ~auto_fetch:false
      ~home:(home ())
      ~store
      ~getenv:Sys.getenv
      ()
  in
  List.iter (Model_registry.problems models) ~f:(eprintf "%s\n%!");
  f ~env ~sw models
;;

let login_command =
  Command.basic
    ~summary:
      "Log in to a provider (anthropic, openai, openai-codex, deepseek, a \
       custom one), or add a custom OpenAI-compatible provider (custom)"
    (let%map_open.Command store = auth_file_flag
     and provider = anon ("PROVIDER" %: string)
     and method_ =
       flag
         "-method"
         (optional string)
         ~doc:"METHOD api_key or oauth (default: the provider's first method)"
     and no_browser =
       flag
         "-no-browser"
         no_arg
         ~doc:" print the login URL instead of opening it"
     in
     fun () ->
       with_registry ~store
       @@ fun ~env ~sw models ->
       let interaction =
         Auth_terminal.create ~env ~sw ~open_urls:(not no_browser) ()
       in
       let custom ?name () =
         match
           Custom_login.login
             ~env
             ~models
             ~store
             ~getenv:Sys.getenv
             ?name
             interaction
         with
         | Ok p ->
           eprintf
             "Saved %s (%s, %s) to %s; its models are %s/<model id> (prigh \
              models lists them)\n"
             p.name
             p.base_url
             (Custom_provider.Api.to_string p.api)
             (Config.path ~home:(home ()))
             p.name
         | Error e ->
           eprintf "login failed: %s\n" (Error.to_string_hum e);
           exit 1
       in
       match provider with
       | "custom" -> custom ()
       | provider ->
         (match provider_of_arg models provider with
          | Custom name -> custom ~name ()
          | provider ->
            let method_ =
              match method_ with
              | None -> List.hd_exn (Provider_auth.methods provider)
              | Some s ->
                (match Provider_auth.Method.of_string s with
                 | Some m -> m
                 | None ->
                   eprintf "unknown method %s (api_key or oauth)\n" s;
                   exit 2)
            in
            (match
               Provider_auth.login ~env store provider method_ interaction
             with
             | Ok (_ : Account_id.t) ->
               eprintf
                 "Logged in to %s (%s); saved to %s\n"
                 (Provider_id.display_name provider)
                 (Provider_auth.Method.label provider method_)
                 (Auth_store.path store)
             | Error e ->
               eprintf "login failed: %s\n" (Error.to_string_hum e);
               exit 1)))
;;

let logout_command =
  Command.basic
    ~summary:
      "Remove a provider's stored credential (and, for a custom one, maybe the \
       provider)"
    (let%map_open.Command store = auth_file_flag
     and provider = anon ("PROVIDER" %: string) in
     fun () ->
       with_registry ~store
       @@ fun ~env ~sw models ->
       let provider = provider_of_arg models provider in
       let result =
         match provider with
         | Custom name ->
           Or_error.map
             (Custom_login.logout
                ~models
                ~store
                name
                (Auth_terminal.create ~env ~sw ()))
             ~f:(function
               | Key_removed -> sprintf "Removed %s's API key" name
               | Provider_removed -> sprintf "Removed %s" name
               | Kept -> sprintf "Kept %s" name)
         | provider ->
           Or_error.map (Provider_auth.logout ~env store provider) ~f:(fun () ->
             sprintf "Logged out of %s" (Provider_id.display_name provider))
       in
       match result with
       | Ok message -> eprintf "%s\n" message
       | Error e ->
         eprintf "%s\n" (Error.to_string_hum e);
         exit 1)
;;

let auth_command =
  Command.basic
    ~summary:"Show which providers are configured"
    (let%map_open.Command store = auth_file_flag in
     fun () ->
       with_registry ~store
       @@ fun ~env:_ ~sw:_ models ->
       match
         Provider_auth.status ~custom:(Model_registry.providers models) store
       with
       | Error e ->
         eprintf "%s\n" (Error.to_string_hum e);
         exit 1
       | Ok statuses ->
         List.iter statuses ~f:(fun s ->
           printf
             "%-14s %-24s %s\n"
             (Provider_id.to_string s.provider)
             (match s.custom with
              | None -> Provider_id.display_name s.provider
              | Some c ->
                sprintf
                  "%s (%s)"
                  c.base_url
                  (Custom_provider.Api.to_string c.api))
             (match s.configured with
              | None ->
                sprintf
                  "not configured (login: %s)"
                  (String.concat
                     ~sep:", "
                     (List.map s.methods ~f:Provider_auth.Method.to_string))
              | Some (_, source) -> source)))
;;

let models_command =
  Command.basic
    ~summary:"List the models (custom providers' lists are fetched first)"
    (let%map_open.Command store = auth_file_flag
     and provider =
       flag
         "-provider"
         (optional string)
         ~doc:"NAME only this provider's models"
     in
     fun () ->
       with_registry ~store
       @@ fun ~env:_ ~sw:_ models ->
       Option.iter provider ~f:(fun p ->
         ignore (provider_of_arg models p : Provider_id.t));
       let before = Model_registry.problems models in
       Model_registry.refresh models ();
       List.iter (Model_registry.problems models) ~f:(fun p ->
         if not (List.mem before p ~equal:String.equal) then eprintf "%s\n%!" p);
       List.iter (Model_registry.models models) ~f:(fun (m : Model.t) ->
         if
           Option.for_all
             provider
             ~f:(String.equal (Provider_id.to_string m.provider))
         then printf "%-50s %s\n" (Model.key m) m.name))
;;

let sessions_dir () = Session.default_dir ~home:(home ())

let print_summary (s : Session.Summary.t) =
  printf
    "%s  %s  %3d msgs  %s  %s\n"
    s.created_at
    s.id
    s.message_count
    s.cwd
    (Option.value_map s.first_prompt ~default:"" ~f:(fun p ->
       String.prefix (String.strip p) 60))
;;

(* Pinned sessions come first and archived ones last, under their own
   headings, as in the frontends' pickers. Without a server, no session
   counts as active. *)
let sessions_list_command =
  Command.basic
    ~summary:
      "List saved sessions, the pinned ones first and the archived ones (by \
       hand, or idle for the config's archive_after_days) last"
    (Command.Param.return (fun () ->
       let archive_after_days =
         match Config.load ~home:(home ()) with
         | Ok config -> config.archive_after_days
         | Error e ->
           eprintf
             "%s; using the default archive_after_days\n"
             (Error.to_string_hum e);
           Config.default.archive_after_days
       in
       let now = Core_unix.gettimeofday () in
       let archived, current =
         List.partition_tf
           (Session.list ~dir:(sessions_dir ()))
           ~f:(fun s ->
             Session.Summary.is_archived
               s
               ~now
               ~archive_after_days
               ~active:false)
       in
       let pinned, current =
         List.partition_tf current ~f:(fun (s : Session.Summary.t) -> s.pinned)
       in
       if not (List.is_empty pinned)
       then (
         printf "pinned:\n";
         List.iter pinned ~f:print_summary;
         if not (List.is_empty current) then printf "sessions:\n");
       List.iter current ~f:print_summary;
       if not (List.is_empty archived)
       then (
         printf "archived:\n";
         List.iter archived ~f:print_summary)))
;;

let delete_sessions summaries =
  List.iter summaries ~f:(fun s ->
    Session.delete s;
    print_summary s);
  eprintf "Deleted %d session(s)\n" (List.length summaries)
;;

let sessions_delete_command =
  Command.basic
    ~summary:"Delete sessions by id"
    (let%map_open.Command ids = anon (sequence ("ID" %: string)) in
     fun () ->
       let all = Session.list ~dir:(sessions_dir ()) in
       let found, missing =
         List.partition_map ids ~f:(fun id ->
           match Session.find_summary all id with
           | Ok s -> First s
           | Error e -> Second (Error.to_string_hum e))
       in
       List.iter missing ~f:(eprintf "%s\n");
       if not (List.is_empty missing)
       then (
         eprintf
           "Nothing deleted; prigh sessions list shows the saved sessions\n";
         exit 1);
       delete_sessions found)
;;

let sessions_prune_command =
  Command.basic
    ~summary:
      "Delete sessions matching all given filters (no filter: empty sessions). \
       Don't prune a session a running server is using."
    (let%map_open.Command max_messages =
       flag
         "-max-messages"
         (optional int)
         ~doc:
           "N sessions with at most N messages (default 0 when no other filter)"
     and cwd =
       flag
         "-cwd"
         (optional string)
         ~doc:"DIR sessions started in this directory"
     and older_than_days =
       flag
         "-older-than"
         (optional float)
         ~doc:"DAYS sessions not updated for this many days"
     and prompt =
       flag
         "-prompt"
         (optional string)
         ~doc:"TEXT sessions whose first prompt contains TEXT"
     and dry_run =
       flag "-dry-run" no_arg ~doc:" only list what would be deleted"
     in
     fun () ->
       let max_messages =
         match max_messages, cwd, older_than_days, prompt with
         | None, None, None, None -> Some 0
         | _ -> max_messages
       in
       let filter =
         { Session.Filter.max_messages
         ; cwd = Option.map cwd ~f:Filename_unix.realpath
         ; older_than_days
         ; prompt
         }
       in
       let victims =
         List.filter
           (Session.list ~dir:(sessions_dir ()))
           ~f:(Session.Filter.matches filter ~now:(Time_float.now ()))
       in
       if dry_run
       then (
         List.iter victims ~f:print_summary;
         eprintf "Would delete %d session(s)\n" (List.length victims))
       else delete_sessions victims)
;;

let sessions_command =
  Command.group
    ~summary:"Saved sessions"
    [ "list", sessions_list_command
    ; "delete", sessions_delete_command
    ; "prune", sessions_prune_command
    ]
;;

let trace_command =
  Command.basic
    ~summary:"Where the time went in a session: its trace, summarised"
    ~readme:(fun () ->
      "Reads the session's trace (<session>.trace.jsonl next to its file) and \
       prints the main agent's wall time split into model, tools, waiting on \
       you, retries, compaction and other; time to first token by model; \
       per-tool totals; and the slowest spans with their path. SESSION is a \
       session id (or a unique prefix) from `prigh sessions list`, or the path \
       of a session or trace file. PRIGH_TRACE=detailed (or trace = \
       \"detailed\" in the config) records finer spans; PRIGH_TRACE=off none.")
    (let%map_open.Command key = anon ("SESSION" %: string)
     and perfetto =
       flag
         "perfetto"
         (optional string)
         ~doc:
           "FILE also write it in the Chrome trace event format, for \
            ui.perfetto.dev or chrome://tracing"
     and tree = flag "tree" no_arg ~doc:" print every span as an indented tree"
     and slowest =
       flag
         "slowest"
         (optional_with_default 10 int)
         ~doc:"N how many of the slowest spans to list (default 10)"
     in
     fun () ->
       let session_path =
         if Sys_unix.file_exists_exn key
         then (
           match
             List.find_map
               [ ".trace.old.jsonl"; ".trace.jsonl" ]
               ~f:(fun suffix -> String.chop_suffix key ~suffix)
           with
           | Some base -> base ^ ".jsonl"
           | None -> key)
         else (
           match
             Session.find_summary (Session.list ~dir:(sessions_dir ())) key
           with
           | Ok summary -> summary.path
           | Error e ->
             eprintf
               "%s\nprigh sessions list shows the saved sessions\n"
               (Error.to_string_hum e);
             exit 1)
       in
       let spans, bad = Trace_file.load ~session_path in
       if tree then print_string (Trace_report.outline spans);
       print_string (Trace_report.summary ~slowest ~bad spans);
       Option.iter perfetto ~f:(fun file ->
         Out_channel.write_all
           file
           ~data:(Jsonaf.to_string (Trace_report.perfetto spans));
         printf
           "\n\
            Wrote %s: open it at https://ui.perfetto.dev or chrome://tracing\n"
           file))
;;

(* What the built-in tools' specifications add to each request, as
   [Compaction_eval] counts tokens: [memory]'s and [custom_instructions]'
   while the user has them on. *)
let tools_overhead_tokens () =
  let home = home () in
  let memory =
    List.filter_opt
      [ Option.some_if (Memory.enabled (Memory.create ~home)) Tool_memory.spec
      ; Option.some_if
          (Custom_instructions.enabled (Custom_instructions.create ~home))
          Tool_custom_instructions.spec
      ]
  in
  List.sum
    (module Int)
    (List.map
       (Tools.all
        @ Tools.interaction
        @ [ Tool_on_host.create ~hosts:(fun () -> []) () ])
       ~f:(fun (t : Tool.t) -> t.spec)
     @ memory)
    ~f:(fun (spec : Tool_spec.t) ->
      (String.length spec.name
       + String.length spec.description
       + String.length (Jsonaf.to_string spec.parameters))
      / 4)
;;

(* A developer's tool, left out of the main help ([prigh compaction-eval]
   runs it): replays saved sessions under each context-management strategy
   (see [Compaction_eval]). *)
let compaction_eval_command =
  Command.basic
    ~summary:
      "Replay saved sessions under each context compaction strategy and \
       compare their cost and what they keep (offline unless -live)"
    (let%map_open.Command keys = anon (sequence ("SESSION" %: string))
     and all = flag "-all" no_arg ~doc:" every saved session"
     and min_messages =
       flag
         "-min-messages"
         (optional_with_default 1 int)
         ~doc:"N skip sessions with fewer messages (default 1)"
     and window =
       flag
         "-window"
         (optional int)
         ~doc:"TOKENS context window (default: the session's model's)"
     and threshold_tokens =
       flag
         "-threshold-tokens"
         (optional int)
         ~doc:
           "TOKENS summarise above this (default: the session's percentage or \
            80%)"
     and keep_recent_tokens =
       flag
         "-keep-recent-tokens"
         (optional_with_default
            Compaction_eval.Config.default.keep_recent_tokens
            int)
         ~doc:"TOKENS kept verbatim by a summary (default 8000)"
     and keep_turns =
       flag
         "-keep-turns"
         (optional_with_default Compaction_eval.Config.default.keep_turns int)
         ~doc:"N assistant messages never masked (default 10)"
     and mask_min_bytes =
       flag
         "-mask-min-bytes"
         (optional_with_default
            Compaction_eval.Config.default.mask_min_bytes
            int)
         ~doc:"BYTES mask tool output at least this large (default 2048)"
     and mask_at =
       flag
         "-mask-at"
         (optional_with_default Compaction_eval.Config.default.mask_at float)
         ~doc:
           "FRACTION mask once the context is over this much of the threshold \
            (0.625)"
     and mask_min_saving =
       flag
         "-mask-min-saving"
         (optional_with_default
            Compaction_eval.Config.default.mask_min_saving
            float)
         ~doc:"FRACTION of the threshold a mask batch must free (0.125)"
     and summary_tokens =
       flag
         "-summary-tokens"
         (optional_with_default
            Compaction_eval.Config.default.summary_tokens
            int)
         ~doc:"TOKENS size of the offline stub summary (default 2000)"
     and overhead_tokens =
       flag
         "-overhead-tokens"
         (optional int)
         ~doc:
           "TOKENS sent with each request besides the messages and the system \
            prompt (default: the built-in tools' specifications)"
     and strategies =
       flag
         "-strategies"
         (optional string)
         ~doc:
           "LIST comma-separated: none,mask,summarise,mask+summarise (default \
            all)"
     and live =
       flag
         "-live"
         no_arg
         ~doc:
           " summarise with a model and ask it about each final context (costs \
            money)"
     and model =
       flag
         "-model"
         (optional string)
         ~doc:
           "ID with -live, the conversation's model: it answers the probes, \
            and writes the summaries without a compaction model (default: each \
            session's)"
     and compaction_model =
       flag
         "-compaction-model"
         (optional string)
         ~doc:
           "ID|off with -live, the model that writes the summaries (default: \
            config.json's compaction_model)"
     and sexp = flag "-sexp" no_arg ~doc:" print the report as a sexp"
     and json = flag "-json" no_arg ~doc:" print the report as JSON"
     and auth_file = auth_file_path_flag in
     fun () ->
       let fail fmt =
         ksprintf
           (fun s ->
              eprintf "%s\n" s;
              exit 2)
           fmt
       in
       if mask_min_bytes < 256 then fail "-mask-min-bytes: at least 256";
       if List.is_empty keys && not all
       then
         fail
           "name sessions (ids, as prigh sessions list shows, or files), or \
            pass -all";
       let strategies =
         match strategies with
         | None -> Compaction_eval.Strategy.all
         | Some s ->
           List.map (String.split s ~on:',') ~f:(fun s ->
             match Compaction_eval.Strategy.of_string s with
             | Ok s -> s
             | Error e -> fail "-strategies: %s" (Error.to_string_hum e))
       in
       let settings =
         match Config.load ~home:(home ()) with
         | Ok settings -> settings
         | Error e ->
           eprintf
             "%s; using the default compaction_model\n"
             (Error.to_string_hum e);
           Config.default
       in
       let compaction_model =
         match compaction_model with
         | Some "off" -> None
         | Some id -> Some id
         | None -> settings.compaction_model
       in
       let config =
         { Compaction_eval.Config.window
         ; compaction = Compaction_settings.window_only
         ; threshold_tokens
         ; keep_recent_tokens
         ; keep_turns
         ; mask_min_bytes
         ; mask_at
         ; mask_min_saving
         ; summary_tokens
         ; overhead_tokens =
             Option.value_or_thunk
               overhead_tokens
               ~default:tools_overhead_tokens
         ; strategies
         }
       in
       let dir = sessions_dir () in
       let summaries = lazy (Session.list ~dir) in
       let paths =
         (if all
          then
            List.map (force summaries) ~f:(fun (s : Session.Summary.t) ->
              s.path)
          else [])
         @ List.map keys ~f:(fun key ->
           if Sys_unix.file_exists_exn key
           then key
           else (
             match Session.find_summary (force summaries) key with
             | Ok s -> s.path
             | Error e ->
               fail
                 "%s: %s\nprigh sessions list shows the saved sessions (in %s)"
                 key
                 (Error.to_string_hum e)
                 dir))
       in
       (* Loading only reads the files. *)
       let sessions =
         List.filter_map paths ~f:(fun path ->
           match Session.load path with
           | Error e ->
             eprintf "skipping %s: %s\n%!" path (Error.to_string_hum e);
             None
           | Ok s ->
             let messages =
               List.count (Session.active_path s) ~f:(fun e ->
                 match e.payload with
                 | Message _ -> true
                 | _ -> false)
             in
             Option.some_if (messages >= min_messages) s)
       in
       let evaluate ?live ?model () =
         Compaction_eval.report
           (List.map sessions ~f:(fun s ->
              Compaction_eval.session ?live ?model config s))
       in
       let report =
         if not live
         then evaluate ()
         else
           Eio_main.run
           @@ fun env ->
           Eio.Switch.run
           @@ fun sw ->
           let { Namespace.World.home; store; getenv; _ } =
             Namespace.World.legacy ~home:(home ()) ~auth_file
           in
           let models =
             Model_registry.create ~env ~sw ~home ~store ~getenv ()
           in
           let provider =
             Provider_router.create
               ~env
               ~getenv
               ~models
               ~ledger:(Account_ledger.create ~home)
               ~store
               ()
           in
           let resolve id =
             match Model_registry.resolve models id with
             | Ok m -> m
             | Error e ->
               fail
                 "-model: %s\nprigh models lists them all"
                 (Error.to_string_hum e)
           in
           let model = Option.map model ~f:resolve in
           let config =
             { config with
               compaction =
                 { config.compaction with
                   model =
                     Option.map compaction_model ~f:(fun id ->
                       match Model_registry.resolve models id with
                       | Ok m -> m
                       | Error e ->
                         fail
                           "compaction model: %s\n\
                            prigh models lists them all; -compaction-model off \
                            uses the conversation's"
                           (Error.to_string_hum e))
                 }
             }
           in
           let setup model =
             { Compaction_eval.Live.Setup.provider
             ; model
             ; cancel = Cancellation.never
             }
           in
           Compaction_eval.report
             (List.map sessions ~f:(fun s ->
                let model =
                  match model with
                  | Some m -> m
                  | None ->
                    (match Session.model s with
                     | Some (key, _) -> resolve key
                     | None -> default_model ~getenv ~models store)
                in
                Compaction_eval.session ~live:(setup model) ~model config s))
       in
       if sexp
       then
         print_endline
           (Sexp.to_string_hum (Compaction_eval.Report.sexp_of_t report))
       else if json
       then
         print_endline
           (Jsonaf.to_string (Compaction_eval.Report.jsonaf_of_t report))
       else print_string (Compaction_eval.Report.to_table report))
;;

let discord_command =
  Command.basic
    ~summary:"Run a Discord bot connected to a prigh backend"
    (let%map_open.Command token =
       flag
         "-token"
         (optional string)
         ~doc:"TOKEN Discord bot token (default: $PRIGH_DISCORD_TOKEN)"
     and connect =
       flag
         "-connect"
         (optional string)
         ~doc:
           "HOST:PORT|URL prigh backend address (default: $PRIGH_CONNECT, else \
            saved connection, else 127.0.0.1:7790)"
     and auth =
       flag
         "-auth"
         (optional string)
         ~doc:
           "SECRET prigh backend auth token (default: $PRIGH_TOKEN, else saved \
            one)"
     and allow_users =
       flag
         "-allow-users"
         (optional string)
         ~doc:
           "IDS comma-separated Discord user IDs allowed to talk to the bot \
            (default: $PRIGH_DISCORD_ALLOW_USERS)"
     and home_flag =
       flag
         "-home"
         (optional string)
         ~doc:
           "DIR home directory for saved state (default: $PRIGH_HOME or $HOME)"
     in
     fun () ->
       let non_empty opt =
         Option.bind opt ~f:(fun s ->
           let s = String.strip s in
           if String.is_empty s then None else Some s)
       in
       let discord_token =
         match
           Option.first_some
             (non_empty token)
             (non_empty (Sys.getenv "PRIGH_DISCORD_TOKEN"))
         with
         | Some t -> t
         | None ->
           eprintf
             "error: missing Discord bot token: pass -token or set \
              PRIGH_DISCORD_TOKEN\n\
              %!";
           exit 2
       in
       let home_dir =
         Option.first_some
           (non_empty home_flag)
           (non_empty (Sys.getenv "PRIGH_HOME"))
         |> Option.value_or_thunk ~default:home
       in
       let allow_users =
         Option.first_some
           (non_empty allow_users)
           (non_empty (Sys.getenv "PRIGH_DISCORD_ALLOW_USERS"))
         |> Option.map ~f:(fun s ->
           String.split s ~on:','
           |> List.filter_map ~f:(fun id ->
             let id = String.strip id in
             if String.is_empty id then None else Some id)
           |> String.Set.of_list)
       in
       let flags : Saved_connection.Settings.t =
         { connect = non_empty connect; token = non_empty auth; user = None }
       in
       let env_settings = Backend_choice.env () in
       let address, credentials =
         match
           Backend_choice.choose ~home:home_dir ~flags ~env:env_settings
         with
         | Ok chosen -> chosen.remote, chosen.credentials
         | Error No_backend ->
           let addr =
             Backend_address.parse "127.0.0.1:7790" |> Or_error.ok_exn
           in
           let creds : Web_connect.Credentials.t =
             { token = Option.first_some flags.token env_settings.token
             ; user = env_settings.user
             }
           in
           addr, creds
         | Error err ->
           eprintf
             "error: %s\n%!"
             (Backend_choice.Error.to_string_hum
                err
                ~no_backend:"pass -connect HOST:PORT|URL or set PRIGH_CONNECT");
           exit 2
       in
       let sessions_file = Discord_store.default_path ~home:home_dir in
       let log msg = eprintf "[discord] %s\n%!" msg in
       Eio_main.run
       @@ fun env ->
       Eio.Switch.run
       @@ fun sw ->
       log
         (sprintf
            "Using prigh backend %s (sessions: %s)"
            (Backend_address.to_string address)
            sessions_file);
       (match Web_connect.Check.run ~env address credentials with
        | Ok () -> log "Connected to prigh backend"
        | Error err ->
          log
            (sprintf
               "Warning: prigh backend check failed (%s); will retry on \
                messages"
               (Sexp.to_string_hum (Web_connect.Check.Error.sexp_of_t err))));
       Discord_bot.run
         ~env
         ~sw
         ~log
         { discord_token; address; credentials; allow_users; sessions_file })
;;

let () =
  Random.self_init ();
  (match Array.to_list (Sys.get_argv ()) with
   | prog :: "compaction-eval" :: args ->
     Command_unix.run
       ~argv:((prog ^ " compaction-eval") :: args)
       compaction_eval_command;
     exit 0
   | _ :: "fake-cli" :: args ->
     Fake_cli.main args;
     exit 0
   | _ -> ());
  Command_unix.run
    ~version:Version.to_string
    (Command.group
       ~summary:"prigh backend"
       [ "run", run_command
       ; "serve", serve_command
       ; "tool-host", tool_host_command
       ; "browser-signin", browser_signin_command
       ; "acp", acp_command
       ; "mcp-bridge", mcp_bridge_command
       ; "web", web_command
       ; "desktop", desktop_command
       ; "discord", discord_command
       ; "sessions", sessions_command
       ; "trace", trace_command
       ; "login", login_command
       ; "logout", logout_command
       ; "auth", auth_command
       ; "models", models_command
       ])
;;
