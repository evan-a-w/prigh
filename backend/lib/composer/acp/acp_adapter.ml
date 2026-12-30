open! Core
open! Import
module Codec = Acp_client_codec

let capabilities_of
      ?(quirks = Acp_agent.Quirks.none)
      ?(compact_command = false)
      ?(backend_hosted = false)
      (caps : Codec.Agent_capabilities.t option)
      (config : Codec.Session_config.t)
  : Capabilities.t
  =
  { fork = By_handoff
  ; rewind = Unsupported
  ; context_edit = false
  ; compact = (if compact_command then Command else Summary)
  ; steer =
      (match quirks.steer with
       | Between_turns -> Between_turns
       | Prompt | Xai_interject -> In_run)
  ; plan_mode =
      backend_hosted
      || List.exists config.modes ~f:(fun (m : Codec.Mode.t) ->
        String.Caseless.equal m.id "plan")
  ; btw = false
  ; subagents = Unsupported
  ; model_fallback = false
  ; images = Option.value_map caps ~default:false ~f:(fun c -> c.images)
  ; ask_user = true
  ; rewind_note = None
  }
;;

(* Where a turn of its compact command is. *)
module Compacting = struct
  type t =
    | No
    | Running
    | Reported (* it said itself that it compacted ([compaction_update]) *)
end

type t =
  { codec : Codec.t
  ; driver : Codec.Response.t Adapter.Driver.t
  ; sw : Switch.t
  ; mutable lines : int (* lines read, to tell a quiet replay *)
  ; mutable last_line : Time_float.t
  ; mutable last_turn_activity : Time_float.t
  ; mutable before_plan : string option (* the mode plan mode replaced *)
  ; mutable model : string option (* the model last set *)
  ; mutable agent_default : string option (* its model before we set one *)
  ; login : Antigravity_login.t option
    (* prigh's login, when the process runs on it (Antigravity's) *)
  ; mutable plan : bool option
    (* prigh's plan mode as last applied: the agent may leave plan mode
       itself (Grok, its plan approved) and is not put back *)
  ; mutable commands : Codec.Command.t list (* its slash commands *)
  ; mutable compacting : Compacting.t
  ; mutable held : Adapter_event.t option (* the next event, held back *)
  ; mutable instructions_note : string option
    (* [developer_instructions] its session could not take (no
       [systemPrompt.append]) and its thread was not told yet: they go with
       its next prompt *)
  ; mutable watching_autonomous : bool
  }

let mcp_server (name, json) : Codec.Mcp_server.t option =
  let strings key =
    match Json.member key json with
    | Some (`Array l) ->
      List.filter_map l ~f:(function
        | `String s -> Some s
        | _ -> None)
    | _ -> []
  in
  match Json.member "command" json with
  | Some (`String command) ->
    let env =
      match Json.member "env" json with
      | Some (`Object kvs) ->
        List.filter_map kvs ~f:(fun (k, v) ->
          match v with
          | `String v -> Some (k, v)
          | _ -> None)
      | _ -> []
    in
    Some (Stdio { name; command; args = strings "args"; env })
  | _ -> None
;;

let dispatch t (output : Codec.Output.t) =
  match output with
  | Event e -> Adapter.Driver.push t.driver e
  | Send line -> Adapter.Driver.write t.driver line
  | Response r -> Adapter.Driver.answer t.driver r
  | Commands commands -> t.commands <- commands
  | Title (Some title) ->
    let title = String.strip title in
    if not (String.is_empty title)
    then Adapter.Driver.push t.driver (Session_title title)
  | Title None | Config_changed _ -> ()
;;

let is_turn_activity : Codec.Output.t -> bool = function
  | Event
      ( Turn_started _
      | Text_delta _
      | Text_done _
      | Thinking_delta _
      | Thinking_done _
      | Tool_start _
      | Tool_update _
      | Tool_end _
      | Approval_request _
      | User_question _
      | Plan _
      | Turn_diff _ ) -> true
  | Event
      ( Thread_started _
      | Usage _
      | Notice _
      | Compacted _
      | Retrying _
      | Request_withdrawn _
      | Session_title _
      | Turn_end _ )
  | Send _ | Response _ | Commands _ | Title _ | Config_changed _ -> false
;;

(* The agent's own command for compacting its context. *)
module Compact_command = struct
  type t =
    { name : string (* without [/] *)
    ; takes_instructions : bool
    }
end

(* One it lists, taking instructions when it says it takes input (but not
   the one its quirks name, which does not), else the one it always has
   (Antigravity's [compact]). *)
let compact_command (quirks : Acp_agent.Quirks.t) t : Compact_command.t option =
  let always = quirks.compact_command in
  match
    List.find t.commands ~f:(fun (c : Codec.Command.t) ->
      List.mem
        [ "compact"; "compress" ]
        (String.lowercase (String.chop_prefix_if_exists c.name ~prefix:"/"))
        ~equal:String.equal)
  with
  | Some c ->
    let name = String.chop_prefix_if_exists c.name ~prefix:"/" in
    Some
      { name
      ; takes_instructions =
          Option.is_some c.input_hint
          && not (Option.equal String.equal always (Some name))
      }
  | None ->
    Option.map always ~f:(fun name ->
      { Compact_command.name; takes_instructions = false })
;;

(* The agent's [thought_level] option, as prigh's thinking levels. *)
module Thought = struct
  let level (c : Codec.Config_option.Choice.t) =
    match String.lowercase c.value with
    | "xhigh" | "extra_high" | "x-high" -> Some Thinking.Level.Xhigh
    | v -> Thinking.Level.of_string v
  ;;

  let is_off (c : Codec.Config_option.Choice.t) =
    List.mem
      [ "off"; "none"; "disabled" ]
      (String.lowercase c.value)
      ~equal:String.equal
  ;;

  let option config =
    match Codec.Session_config.option config ~category:"thought_level" with
    | Some ({ value = Select { choices; current }; _ } as o) ->
      Some (o, current, choices)
    | Some _ | None -> None
  ;;

  (* Its levels, and whether it can be off. *)
  let levels config =
    match option config with
    | None -> [], false
    | Some (_, _, choices) ->
      ( List.filter_map choices ~f:level
        |> List.dedup_and_sort ~compare:Thinking.Level.compare
      , List.exists choices ~f:is_off )
  ;;

  (* The choice for [thinking], when the agent has one ([On None] leaves it
     as it is). *)
  let choice config (thinking : Thinking.t) =
    Option.bind (option config) ~f:(fun (o, current, choices) ->
      let wanted =
        match thinking with
        | On None -> None
        | Off -> List.find choices ~f:is_off
        | On (Some l) ->
          List.find choices ~f:(fun c ->
            Option.equal Thinking.Level.equal (level c) (Some l))
      in
      Option.bind wanted ~f:(fun (c : Codec.Config_option.Choice.t) ->
        Option.some_if (not (String.equal c.value current)) (o, c.value)))
  ;;

  (* The lowest thinking setting the agent offers: off/none/disabled, else the
     smallest thinking level. *)
  let lowest config =
    Option.bind (option config) ~f:(fun (o, current, choices) ->
      let wanted =
        match List.find choices ~f:is_off with
        | Some _ as off -> off
        | None ->
          List.filter_map choices ~f:(fun c ->
            Option.map (level c) ~f:(fun l -> l, c))
          |> List.min_elt ~compare:(fun (a, _) (b, _) ->
            Thinking.Level.compare a b)
          |> Option.map ~f:snd
      in
      Option.bind wanted ~f:(fun (c : Codec.Config_option.Choice.t) ->
        Option.some_if (not (String.equal c.value current)) (o, c.value)))
  ;;

  (* The setting for a completion of [purpose]'s ({!External_complete.Purpose}):
     its lowest for [Off], as close to off as it goes. *)
  let for_completion config purpose =
    match External_complete.Purpose.thinking purpose with
    | Off -> lowest config
    | On _ as thinking -> choice config thinking
  ;;
end

let not_logged_in (agent : Acp_agent.t) methods =
  let how =
    match (methods : Codec.Auth_method.t list), agent.quirks.login with
    | _, Some login -> sprintf "run `%s` there" login
    | [], None ->
      sprintf "run `%s` there and log in" (List.hd_exn agent.command)
    | ms, None ->
      sprintf
        "log in with %s (run `%s` there)"
        (String.concat
           ~sep:" or "
           (List.map ms ~f:(fun (m : Codec.Auth_method.t) -> m.name)))
        (List.hd_exn agent.command)
  in
  sprintf "%s is not logged in on this host: %s" agent.display_name how
;;

let create
      ?(load_quiet = Time_float.Span.of_sec 2.)
      ?(load_timeout = Time_float.Span.of_sec 90.)
      ?(autonomous_quiet = Time_float.Span.of_sec 5.)
      ?(backend_hosted = false)
      (agent : Acp_agent.t)
  : Adapter.t
  =
  (module struct
    type nonrec t = t

    let id = (if backend_hosted then "backend:acp:" else "acp:") ^ agent.name
    let display_name = agent.display_name

    let capabilities =
      capabilities_of
        ~quirks:agent.quirks
        ~compact_command:(Option.is_some agent.quirks.compact_command)
        ~backend_hosted
        None
        Codec.Session_config.empty
    ;;

    let current_capabilities t =
      capabilities_of
        ~quirks:agent.quirks
        ~compact_command:(Option.is_some (compact_command agent.quirks t))
        ~backend_hosted
        (Codec.agent_capabilities t.codec)
        (Codec.session_config t.codec)
    ;;

    let native_questions = agent.quirks.xai_extensions
    let starts_early = true
    let all_tools = backend_hosted
    let on_backend = backend_hosted
    let tools_fixed_at_open = backend_hosted
    let takes_login = String.equal agent.name "antigravity"

    let of_login ~mcp ~cwd (l : Antigravity_login.Launch.t) : Adapter.Launch.t =
      { argv = l.argv
      ; env_set = l.env_set
      ; env_unset = l.env_unset
      ; cwd
      ; mcp
      ; secret = l.secret
      }
    ;;

    let launch (start : Adapter.Start.t) : Adapter.Launch.t =
      let of_login = of_login ~mcp:true ~cwd:start.cwd in
      match start.login with
      | _ when backend_hosted && takes_login ->
        of_login
          (Antigravity_login.launch_backend
             ~credential:start.login
             ~refused:start.login_refused
             ~command:agent.command)
      | Some login when takes_login ->
        of_login
          (Antigravity_login.launch
             login
             ~refused:start.login_refused
             ~command:agent.command)
      | Some _ | None ->
        { argv = agent.command
        ; env_set = []
        ; env_unset = []
        ; cwd = start.cwd
        ; mcp = true
        ; secret = None
        }
    ;;

    (* Antigravity has a lean tool-free profile for completions; other
       agents answer them in an ephemeral session of their session process. *)
    let completion (start : Adapter.Start.t) : Adapter.Completion_process.t =
      let lean =
        if takes_login
        then
          Antigravity_login.launch_complete
            ~on_backend:backend_hosted
            ~credential:start.login
            ~refused:start.login_refused
            ~command:agent.command
        else None
      in
      match lean with
      | Some lean -> Own (of_login ~mcp:false ~cwd:start.cwd lean)
      | None -> Session_process
    ;;

    let refused what (r : Codec.Response.t)
      : (unit, Adapter.Start_error.t) Result.t
      =
      match r with
      | Failed { code = -32000; _ } ->
        Error (Not_logged_in (Error.of_string (not_logged_in agent [])))
      | Failed { message; code; _ } ->
        Error
          (Failed
             (Error.createf
                "%s refused %s (%d): %s"
                agent.display_name
                what
                code
                message))
      | _ -> Ok ()
    ;;

    (* [session/load] whose answer may never come: once the replay has been
       quiet for [load_quiet], the session counts as loaded. *)
    let load t line ~session_id =
      let lines_before = t.lines in
      let answered () =
        Adapter.Driver.request
          ~timeout:load_timeout
          t.driver
          line
          ~matches:(function
          | Session_opened { kind = Load_session; _ }
          | Failed { kind = Load_session; _ } -> true
          | _ -> false)
      in
      let quiet () =
        let quiet = Time_float.Span.to_sec load_quiet in
        let min_step = Float.min 0.05 (quiet *. 0.1) in
        let rec wait delay =
          Eio_unix.sleep delay;
          let idle =
            Time_float.Span.to_sec
              (Time_float.diff (Time_float.now ()) t.last_line)
          in
          if t.lines > lines_before && Float.(idle >= quiet)
          then (
            Codec.assume_loaded t.codec ~session_id;
            Ok
              (Codec.Response.Session_opened
                 { kind = Load_session
                 ; session_id
                 ; config = Codec.session_config t.codec
                 }))
          else (
            let next =
              if t.lines > lines_before
              then Float.max min_step (quiet -. idle)
              else quiet
            in
            wait next)
        in
        wait quiet
      in
      let timeout () =
        Eio_unix.sleep (Time_float.Span.to_sec load_timeout);
        Or_error.errorf
          "%s did not load its session within %s"
          agent.display_name
          (Time_float.Span.to_string_hum load_timeout)
      in
      Fiber.any [ answered; quiet; timeout ]
    ;;

    let set_mode t mode_id =
      match Codec.set_mode t.codec ~mode_id with
      | Error _ as e -> e
      | Ok line ->
        let%bind.Or_error r =
          Turn_timings.phase "session/set_mode" (fun () ->
            Adapter.Driver.request t.driver line ~matches:(function
              | Mode_set _ | Failed { kind = Set_mode; _ } -> true
              | _ -> false))
        in
        refused "the mode" r |> Adapter.Start_error.to_or_error
    ;;

    (* Plan mode is the agent's [plan] mode; the model, its [model] option
       when it offers it. What it does not offer is left as it is. *)
    let apply t (s : Adapter.Settings.t) =
      let open Or_error.Let_syntax in
      let config = Codec.session_config t.codec in
      let plan_id =
        List.find_map config.modes ~f:(fun (m : Codec.Mode.t) ->
          Option.some_if (String.Caseless.equal m.id "plan") m.id)
      in
      let in_plan =
        match config.current_mode, plan_id with
        | Some current, Some plan -> String.equal current plan
        | _ -> false
      in
      let plan_changed = not (Option.equal Bool.equal t.plan (Some s.plan)) in
      let%bind () =
        if backend_hosted
        then Ok ()
        else (
          match plan_id with
          | _ when not plan_changed -> Ok ()
          | Some plan when s.plan && not in_plan ->
            t.before_plan <- config.current_mode;
            set_mode t plan
          | Some _ when (not s.plan) && in_plan ->
            let back =
              Option.first_some
                t.before_plan
                (List.find_map config.modes ~f:(fun (m : Codec.Mode.t) ->
                   Option.some_if (not (String.Caseless.equal m.id "plan")) m.id))
            in
            t.before_plan <- None;
            (match back with
             | Some mode -> set_mode t mode
             | None -> Ok ())
          | _ -> Ok ())
      in
      t.plan <- Some s.plan;
      let set_option ~what (option : Codec.Config_option.t) value =
        match
          Codec.set_config_option t.codec ~config_id:option.id (`Id value)
        with
        | Error _ as e -> e
        | Ok line ->
          let%bind r =
            Turn_timings.phase "session/set_config_option" (fun () ->
              Adapter.Driver.request t.driver line ~matches:(function
                | Config_set _ | Failed { kind = Set_config_option; _ } -> true
                | _ -> false))
          in
          refused what r |> Adapter.Start_error.to_or_error
      in
      (* Its default (no model chosen) is the model it started with. *)
      let%bind () =
        match
          ( Option.first_some s.model t.agent_default
          , Codec.Session_config.option config ~category:"model" )
        with
        | ( Some model
          , Some ({ value = Select { current; choices }; _ } as option) )
          when (not (String.equal current model))
               && (not (Option.equal String.equal t.model (Some model)))
               && List.exists
                    choices
                    ~f:(fun (c : Codec.Config_option.Choice.t) ->
                      String.equal c.value model) ->
          let%map () = set_option ~what:"the model" option model in
          t.model <- Some model
        | _ -> Ok ()
      in
      match Thought.choice (Codec.session_config t.codec) s.thinking with
      | Some (option, value) ->
        set_option ~what:"the thinking level" option value
      | _ -> Ok ()
    ;;

    let watch_autonomous t =
      if not t.watching_autonomous
      then (
        t.watching_autonomous <- true;
        let text_quiet = Time_float.Span.to_sec autonomous_quiet in
        let wait_quiet = Float.min 60. (text_quiet *. 12.) in
        let cancel_quiet = Float.min 0.25 text_quiet in
        let max_autonomous = Float.min 600. (text_quiet *. 120.) in
        let started_at = Time_float.now () in
        Fiber.fork_daemon ~sw:t.sw (fun () ->
          Guarded.run
            ~what:(sprintf "%s autonomous watcher" agent.display_name)
            (fun () ->
               Exn.protect
                 ~finally:(fun () -> t.watching_autonomous <- false)
                 ~f:(fun () ->
                   let poll =
                     Float.min 0.2 (Float.max 0.01 (text_quiet /. 2.))
                   in
                   let rec loop () =
                     Eio_unix.sleep poll;
                     if
                       (not (Adapter.Driver.alive t.driver))
                       || not (Codec.is_autonomous_turn t.codec)
                     then ()
                     else (
                       let now = Time_float.now () in
                       let idle =
                         Time_float.Span.to_sec
                           (Time_float.diff now t.last_turn_activity)
                       in
                       let elapsed =
                         Time_float.Span.to_sec (Time_float.diff now started_at)
                       in
                       if Codec.is_cancelled_turn t.codec
                       then
                         if Float.(idle >= cancel_quiet)
                         then
                           List.iter
                             (Codec.finish_autonomous t.codec)
                             ~f:(dispatch t)
                         else loop ()
                       else if Float.(elapsed >= max_autonomous)
                       then
                         List.iter
                           (Codec.finish_autonomous t.codec)
                           ~f:(dispatch t)
                       else if Codec.has_open_work t.codec
                       then loop ()
                       else (
                         let limit =
                           if Codec.autonomous_has_text t.codec
                           then text_quiet
                           else wait_quiet
                         in
                         if Float.(idle >= limit)
                         then
                           List.iter
                             (Codec.finish_autonomous t.codec)
                             ~f:(dispatch t)
                         else loop ()))
                   in
                   loop ()));
          `Stop_daemon))
    ;;

    let open_session
          ~sw
          ?interrupt_grace
          ?request_timeout
          transport
          (start : Adapter.Start.t)
      =
      let open Result.Let_syntax in
      let%bind login =
        match start.login with
        | Some credential when takes_login ->
          Antigravity_login.of_process
            credential
            ~token:(Line_transport.login_token transport)
          |> Result.map_error ~f:(fun e -> Adapter.Start_error.Not_logged_in e)
          |> Result.map ~f:Option.some
        | _ -> Ok None
      in
      let codec =
        Codec.create
          ~quirks:agent.quirks
          ~all_tools:backend_hosted
          ?cost_total:start.cost_total
          ()
      in
      let driver =
        Adapter.Driver.create
          ~sw
          ~name:agent.display_name
          ~logged_out:agent.quirks.logged_out
          ?interrupt_grace
          ?request_timeout
          transport
      in
      let now = Time_float.now () in
      let t =
        { codec
        ; driver
        ; sw
        ; lines = 0
        ; last_line = now
        ; last_turn_activity = now
        ; before_plan = None
        ; model = None
        ; agent_default = None
        ; plan = None
        ; login
        ; commands = []
        ; compacting = No
        ; held = None
        ; instructions_note = None
        ; watching_autonomous = false
        }
      in
      let refuse_orphan (event : Adapter_event.t) =
        match event with
        | Approval_request { request_id; _ } ->
          Option.iter
            (Codec.reply_approval t.codec ~request_id Cancel)
            ~f:(Adapter.Driver.write t.driver)
        | User_question { request_id; _ } ->
          Option.iter
            (Codec.answer t.codec ~request_id Cancelled)
            ~f:(Adapter.Driver.write t.driver)
        | _ -> ()
      in
      Adapter.Driver.on_orphan_request driver refuse_orphan;
      Adapter.Driver.run
        driver
        ~handle_line:(fun line ->
          t.lines <- t.lines + 1;
          let now = Time_float.now () in
          t.last_line <- now;
          let outputs = Codec.handle_line codec line in
          if List.exists outputs ~f:is_turn_activity
          then t.last_turn_activity <- now;
          List.iter outputs ~f:(dispatch t);
          if Codec.is_autonomous_turn codec then watch_autonomous t)
        ~on_exit:(fun exit ->
          List.iter
            (Codec.process_exited
               ~name:agent.display_name
               codec
               ~code:exit.code
               ~stderr_tail:exit.stderr_tail)
            ~f:(dispatch t));
      let starting r =
        Result.map_error r ~f:(fun e ->
          Adapter.Driver.start_failed driver e ~hint:(fun exit ->
            Acp_agent.start_hint agent ~stderr:exit.stderr_tail))
      in
      let%bind init =
        Turn_timings.phase "initialize" (fun () ->
          Adapter.Driver.request
            driver
            (Codec.initialize
               codec
               ~client_name:"prigh"
               ~client_version:Version.to_string)
            ~matches:(function
            | Initialized _ | Failed { kind = Initialize; _ } -> true
            | _ -> false))
        |> starting
      in
      let%bind auth_methods =
        match init with
        | Initialized { protocol_version = 1; auth_methods; _ } ->
          Ok auth_methods
        | Initialized { protocol_version; _ } ->
          Error
            (Adapter.Start_error.Failed
               (Error.createf
                  "%s speaks ACP version %d, and prigh speaks version 1: \
                   update prigh or %s"
                  agent.display_name
                  protocol_version
                  agent.display_name))
        | r -> refused "to start" r >>| fun () -> []
      in
      let mcp_servers = List.filter_map start.mcp_servers ~f:mcp_server in
      let caps = Codec.agent_capabilities codec in
      let can_load =
        Option.value_map caps ~default:false ~f:(fun c -> c.load_session)
      in
      let can_resume =
        Option.value_map caps ~default:false ~f:(fun c -> c.resume_session)
      in
      let takes_instructions =
        Option.value_map caps ~default:false ~f:(fun c ->
          c.system_prompt_append)
      in
      let system_prompt_append =
        if takes_instructions then start.developer_instructions else None
      in
      (* What it cannot take in its system prompt goes with the thread's
         first prompt, which a thread it continues may not have had yet (its
         process replaced before it, e.g. to see a grown tool set). *)
      let note_instructions ~new_thread =
        if (not takes_instructions) && (new_thread || not start.thread_prompted)
        then t.instructions_note <- start.developer_instructions
      in
      let fresh () =
        note_instructions ~new_thread:true;
        let%bind opened =
          Turn_timings.phase "session/new" (fun () ->
            Adapter.Driver.request
              driver
              (Codec.new_session
                 ?system_prompt_append
                 codec
                 ~cwd:start.cwd
                 ~mcp_servers)
              ~matches:(function
              | Session_opened { kind = New_session; _ }
              | Failed { kind = New_session; _ } -> true
              | _ -> false))
        in
        match opened with
        | Session_opened { kind = New_session; session_id; _ }
          when backend_hosted && can_load && not (List.is_empty mcp_servers) ->
          (* In agy 1.5.13's multi-session mode, [session/new] with a custom
             [--agent] gives the model none of its [mcpServers]' tools, while
             [session/load] applies the MCP overlay. Reloading the empty
             session attaches the tools in a single pooled process. Wait for
             the real response rather than [load]'s quiet-wait so a slow MCP
             startup after an early notification cannot send the first prompt
             before the overlay is attached. *)
          Turn_timings.phase "session/load (mcp)" (fun () ->
            Adapter.Driver.request
              ~timeout:load_timeout
              driver
              (Codec.load_session
                 ?system_prompt_append
                 codec
                 ~session_id
                 ~cwd:start.cwd
                 ~mcp_servers)
              ~matches:(function
              | Session_opened { kind = Load_session; _ }
              | Failed { kind = Load_session; _ } -> true
              | _ -> false))
        | _ -> Ok opened
      in
      let%bind opened =
        (match start.resume with
         | Some session_id when (not start.fork) && can_resume ->
           note_instructions ~new_thread:false;
           Turn_timings.phase "session/resume" (fun () ->
             Adapter.Driver.request
               driver
               (Codec.resume_session
                  ?system_prompt_append
                  codec
                  ~session_id
                  ~cwd:start.cwd
                  ~mcp_servers)
               ~matches:(function
               | Session_opened { kind = Resume_session; _ }
               | Failed { kind = Resume_session; _ } -> true
               | _ -> false))
         | Some session_id when (not start.fork) && can_load ->
           note_instructions ~new_thread:false;
           Turn_timings.phase "session/load" (fun () ->
             load
               t
               (Codec.load_session
                  ?system_prompt_append
                  codec
                  ~session_id
                  ~cwd:start.cwd
                  ~mcp_servers)
               ~session_id)
         | Some _ ->
           Adapter.Driver.push
             driver
             (Notice
                (sprintf
                   "%s can't continue its earlier session: it starts a new one"
                   agent.display_name));
           fresh ()
         | None -> fresh ())
        |> starting
      in
      let%map () =
        match opened with
        | Failed { code = -32000; _ } ->
          Error
            (Adapter.Start_error.Not_logged_in
               (Error.of_string
                  (match t.login with
                   | Some login -> Antigravity_login.refused_hint login
                   | None -> not_logged_in agent auth_methods)))
        | r -> refused "to open a session" r
      in
      t.agent_default
      <- (match
            Codec.Session_config.option
              (Codec.session_config codec)
              ~category:"model"
          with
          | Some { value = Select { current; _ }; _ } -> Some current
          | Some _ | None -> None);
      t
    ;;

    let start
          ~sw
          ?interrupt_grace
          ?request_timeout
          ?injected:_
          transport
          (start : Adapter.Start.t)
      =
      let%bind.Result t =
        open_session ~sw ?interrupt_grace ?request_timeout transport start
      in
      (* Apply initial mode/model/thinking during startup/prewarm so the first
         [session/prompt] does not pay serial config roundtrips. *)
      match apply t (Adapter.Settings.of_start start) with
      | Ok () -> Ok t
      | Error e ->
        Adapter.Driver.stop t.driver;
        Error (Adapter.Start_error.Failed e)
    ;;

    (* Whether the model its session runs is one the process listed: an
       [unknown model key] for it says the process lost its models, not
       that the model is not to be had. *)
    let model_listed t =
      match
        Codec.Session_config.option
          (Codec.session_config t.codec)
          ~category:"model"
      with
      | Some { value = Select { current; choices }; _ } ->
        List.exists choices ~f:(fun (c : Codec.Config_option.Choice.t) ->
          String.equal c.value current)
      | Some _ | None -> false
    ;;

    (* How a failed turn on prigh's login lost the use of it: refused (an
       authentication error), or lost: failed once the token expired by the
       clock, or saying its process lost it (agy's [unknown model key] for a
       model it listed, once its token expired and its models were
       refreshed on it). Its process is replaced, on a newer token, by every
       session on it. *)
    let loss t login ~(kind : Adapter_event.Error_kind.t) ~message
      : Login_token.Loss.t option
      =
      let now_ms = Credential.now_ms () in
      match kind with
      | Auth_required _ -> Some Refused
      | Usage_limit _ | Not_installed _ | Crashed _ -> None
      | Protocol | Other ->
        Option.some_if
          (Antigravity_login.expired login ~now_ms
           || Acp_agent.Quirks.lost_login agent.quirks ~message
           || (Acp_agent.Quirks.lost_models agent.quirks ~message
               && (Antigravity_login.expiring login ~now_ms || model_listed t))
          )
          Login_token.Loss.Lost
    ;;

    let next_event' t : Adapter_event.t =
      match Adapter.Driver.next_event t.driver, t.login with
      | ( (Turn_end { turn_id; stop = Failed { kind; message } } as event)
        , Some login ) ->
        (match loss t login ~kind ~message with
         | None -> event
         | Some Refused ->
           Antigravity_login.refuse login;
           Turn_end
             { turn_id
             ; stop =
                 Failed
                   { kind =
                       Auth_required
                         { hint = Antigravity_login.refused_hint login }
                   ; message
                   }
             }
         | Some Lost ->
           Antigravity_login.lose login;
           Turn_end
             { turn_id
             ; stop =
                 Failed
                   { kind = Other
                   ; message =
                       sprintf
                         "%s: %s"
                         message
                         (Antigravity_login.lost_hint login)
                   }
             })
      | event, _ -> event
    ;;

    (* A turn of its compact command that ends well compacted the context:
       said before its end, unless the agent said so itself. *)
    let next_event t : Adapter_event.t =
      match t.held with
      | Some event ->
        t.held <- None;
        event
      | None ->
        (match next_event' t, t.compacting with
         | (Compacted _ as event), Running ->
           t.compacting <- Reported;
           event
         | (Turn_end { stop = Done; _ } as event), Running ->
           t.compacting <- No;
           t.held <- Some event;
           Compacted { tokens_before = None; tokens_after = None }
         | (Turn_end _ as event), (No | Running | Reported) ->
           t.compacting <- No;
           event
         | event, (No | Running | Reported) -> event)
    ;;

    let inputs_of (input : Adapter.Input.t) =
      (if String.is_empty input.text
       then []
       else [ Codec.Input.Text input.text ])
      @ List.map input.images ~f:(fun i -> Codec.Input.Image i)
    ;;

    let send_input t settings (input : Adapter.Input.t) =
      Adapter.Driver.await_idle t.driver;
      if not (Adapter.Driver.alive t.driver)
      then Or_error.errorf "%s is not running" agent.display_name
      else if Adapter.Driver.in_turn t.driver
      then Or_error.errorf "a %s turn is already running" agent.display_name
      else
        let open Or_error.Let_syntax in
        let%bind () = apply t settings in
        if not (Adapter.Driver.alive t.driver)
        then Or_error.errorf "%s is not running" agent.display_name
        else if Adapter.Driver.in_turn t.driver
        then Or_error.errorf "a %s turn is already running" agent.display_name
        else (
          let%map outputs = Codec.prompt t.codec (inputs_of input) in
          Adapter.Driver.begin_turn t.driver;
          List.iter outputs ~f:(dispatch t))
    ;;

    let send t settings (input : Adapter.Input.t) =
      match t.instructions_note with
      | None -> send_input t settings input
      | Some instructions ->
        let%map.Or_error () =
          send_input
            t
            settings
            { input with
              text =
                sprintf
                  "[prigh's instructions for this whole session:\n%s]\n\n%s"
                  instructions
                  input.text
            }
        in
        t.instructions_note <- None
    ;;

    let limits _ = None

    (* Its models come with a session. *)
    let on_change _ _ = ()
    let on_autonomous t f = Adapter.Driver.on_autonomous t.driver f
    let on_title t f = Adapter.Driver.on_title t.driver f

    (* The choices of its [model] option, in its order, the one it started
       with first. *)
    let models_of ~agent_default config =
      match Codec.Session_config.option config ~category:"model" with
      | Some { value = Select { current; choices }; _ } ->
        let thinking_levels, can_disable_thinking = Thought.levels config in
        let model (c : Codec.Config_option.Choice.t) =
          External_model.model
            ~adapter:id
            ~name:c.name
            ~thinking_levels
            ~can_disable_thinking
            c.value
        in
        let default = Option.value agent_default ~default:current in
        let first, rest =
          List.partition_tf
            choices
            ~f:(fun (c : Codec.Config_option.Choice.t) ->
              String.equal c.value default)
        in
        List.map (first @ rest) ~f:model
      | Some _ | None -> []
    ;;

    let models t =
      models_of ~agent_default:t.agent_default (Codec.session_config t.codec)
    ;;

    (* A session opened only to read its models. *)
    let catalog ~sw ?request_timeout transport (s : Adapter.Start.t) =
      let%map.Result t =
        open_session
          ~sw
          ?request_timeout
          transport
          { s with resume = None; mcp_servers = [] }
      in
      let models = models t in
      Adapter.Driver.stop t.driver;
      { Adapter.Catalog.models
      ; limits = None
      ; account =
          Option.map t.login ~f:(fun l ->
            Cli_credential.account (Antigravity_login.credential l))
      }
    ;;

    let set_option t ~what (option : Codec.Config_option.t) value =
      match
        Codec.set_config_option t.codec ~config_id:option.id (`Id value)
      with
      | Error _ as e -> e
      | Ok line ->
        let%bind.Or_error r =
          Adapter.Driver.request t.driver line ~matches:(function
            | Config_set _ | Failed { kind = Set_config_option; _ } -> true
            | _ -> false)
        in
        refused what r |> Adapter.Start_error.to_or_error
    ;;

    let close_session t =
      if Adapter.Driver.alive t.driver
      then
        Option.iter (Codec.close_session t.codec) ~f:(fun line ->
          try
            ignore
              (Adapter.Driver.request
                 ~timeout:(Time_float.Span.of_sec 2.)
                 t.driver
                 line
                 ~matches:(function
                 | Session_closed | Failed { kind = Close_session; _ } -> true
                 | _ -> false)
               : Codec.Response.t Or_error.t)
          with
          | _ -> ())
    ;;

    let complete
          ~sw:_
          ?(timeout = External_complete.default_timeout)
          ?request_timeout
          ?on_delta
          ~cancel
          transport
          (s : Adapter.Start.t)
          (input : Adapter.Complete_input.t)
      =
      Switch.run (fun sw ->
        Exn.protect
          ~finally:(fun () -> Line_transport.stop transport)
          ~f:(fun () ->
            let open Or_error.Let_syntax in
            let%bind t =
              External_complete.with_cancel_timeout ~cancel ~timeout (fun () ->
                start
                  ~sw
                  ?request_timeout
                  transport
                  { s with
                    resume = None
                  ; fork = false
                  ; mcp_servers = []
                  ; thinking = External_complete.Purpose.thinking input.purpose
                  ; approval = Ask
                  ; plan = false
                  }
                |> Adapter.Start_error.to_or_error)
            in
            Exn.protect
              ~finally:(fun () ->
                if
                  (not (Cancellation.is_cancelled cancel))
                  && not (Adapter.Driver.in_turn t.driver)
                then close_session t;
                Adapter.Driver.stop t.driver)
              ~f:(fun () ->
                let advertised = models t in
                let chosen =
                  match input.model with
                  | Some req ->
                    let resolved =
                      External_model.resolve
                        ~adapter:id
                        ~models:(Some advertised)
                        req
                      |> Result.ok
                      |> Option.value ~default:req
                    in
                    Some resolved
                  | None ->
                    External_complete.Purpose.model input.purpose advertised
                in
                let config = Codec.session_config t.codec in
                let%bind () =
                  External_complete.with_cancel_timeout
                    ~cancel
                    ~timeout
                    (fun () ->
                       let%bind () =
                         match
                           ( chosen
                           , Codec.Session_config.option
                               config
                               ~category:"model" )
                         with
                         | ( Some model
                           , Some
                               ({ value = Select { current; choices }; _ } as
                                option) )
                           when (not (String.equal current model))
                                && List.exists
                                     choices
                                     ~f:
                                       (fun
                                         (c : Codec.Config_option.Choice.t) ->
                                       String.equal c.value model) ->
                           let%map () =
                             set_option t ~what:"the model" option model
                           in
                           t.model <- Some model
                         | _ -> Ok ()
                       in
                       let config = Codec.session_config t.codec in
                       (match Thought.for_completion config input.purpose with
                        | Some (option, value) ->
                          ignore
                            (set_option
                               t
                               ~what:"the thinking level"
                               option
                               value
                             : unit Or_error.t)
                        | None -> ());
                       Ok ())
                in
                let reported_model =
                  Option.first_some
                    t.model
                    (Option.first_some chosen t.agent_default)
                  |> Option.map ~f:(fun m ->
                    External_model.name ~adapter:id (Some m))
                in
                let text =
                  External_complete.combine_prompt
                    ~system:input.system
                    ~prompt:input.prompt
                in
                let%bind outputs = Codec.prompt t.codec [ Text text ] in
                Adapter.Driver.begin_turn t.driver;
                List.iter outputs ~f:(dispatch t);
                External_complete.drive
                  ~timeout
                  ?on_delta
                  ~cancel
                  ~next_event:(fun () -> next_event t)
                  ~interrupt:(fun () ->
                    if Adapter.Driver.in_turn t.driver
                    then List.iter (Codec.cancel t.codec) ~f:(dispatch t))
                  ~reply_approval:(fun ~request_id reply ->
                    Option.iter
                      (Codec.reply_approval t.codec ~request_id reply)
                      ~f:(Adapter.Driver.write t.driver))
                  ~answer:(fun ~request_id reply ->
                    Option.iter
                      (Codec.answer t.codec ~request_id reply)
                      ~f:(Adapter.Driver.write t.driver))
                  ~model:reported_model
                  ())))
    ;;

    (* Its compact command, as a prompt, with [instructions] when it takes
       them (Antigravity answers a message after its [/compact] as a
       prompt). *)
    let compact t settings ~instructions =
      match compact_command agent.quirks t with
      | None ->
        Or_error.errorf "%s has no command to compact its context" display_name
      | Some { name; takes_instructions } ->
        let instructions =
          Option.map instructions ~f:String.strip
          |> Option.filter ~f:(Fn.non String.is_empty)
        in
        let text =
          match instructions with
          | Some i when takes_instructions -> sprintf "/%s %s" name i
          | Some _ | None -> "/" ^ name
        in
        let%map.Or_error () = send_input t settings { text; images = [] } in
        t.compacting <- Running;
        if Option.is_some instructions && not takes_instructions
        then
          Adapter.Driver.push
            t.driver
            (Notice
               (sprintf
                  "%s's /%s does not accept focus instructions; compacting \
                   without them"
                  display_name
                  name))
    ;;

    let steer t (input : Adapter.Input.t) =
      if not (Adapter.Driver.in_turn t.driver)
      then Or_error.errorf "no %s turn is running" agent.display_name
      else
        Codec.steer t.codec (inputs_of input)
        |> Result.map ~f:(List.iter ~f:(dispatch t))
        |> Result.map_error ~f:(fun e ->
          Error.of_string
            (sprintf "%s: %s" agent.display_name (Error.to_string_hum e)))
    ;;

    let interrupt t =
      if Adapter.Driver.in_turn t.driver
      then (
        let autonomous = Codec.is_autonomous_turn t.codec in
        List.iter (Codec.cancel t.codec) ~f:(dispatch t);
        if autonomous
        then (
          t.last_turn_activity <- Time_float.now ();
          watch_autonomous t);
        Adapter.Driver.watch_interrupt t.driver)
    ;;

    let reply_approval t ~request_id reply =
      Option.iter
        (Codec.reply_approval t.codec ~request_id reply)
        ~f:(Adapter.Driver.write t.driver)
    ;;

    (* Most ACP agents ask the user through prigh's [ask_user] tool; Grok
       asks its own way. *)
    let answer t ~request_id (reply : User_question.Reply.t) =
      Option.iter
        (Codec.answer t.codec ~request_id reply)
        ~f:(Adapter.Driver.write t.driver)
    ;;

    let rollback = Adapter.Rollback.Unsupported
    let fork_native = false

    let revert _ ~before_turn_id:_ =
      Or_error.errorf "%s cannot roll its conversation back" agent.display_name
    ;;

    let mark _ = None
    let thread_id t = Codec.session_id t.codec
    let cost_total t = Codec.cost_total t.codec
    let in_turn t = Adapter.Driver.in_turn t.driver
    let has_open_work t = Codec.has_open_work t.codec
    let alive t = Adapter.Driver.alive t.driver
    let await_exit t = Adapter.Driver.await_exit t.driver
    let login t = Option.map t.login ~f:Antigravity_login.credential

    let renewal t : Adapter.Login_renewal.t option =
      match t.login with
      | None -> None
      | Some login ->
        let now_ms = Credential.now_ms () in
        let token = Antigravity_login.token login in
        (match Antigravity_login.loss login with
         | Some Refused -> Some (Refused token)
         | _ when Antigravity_login.expired login ~now_ms -> Some Expired
         | Some Lost -> Some (Lost token)
         | None ->
           Option.some_if
             (Antigravity_login.expiring login ~now_ms)
             Adapter.Login_renewal.Expiring)
    ;;

    let stop t = Adapter.Driver.stop t.driver
  end)
;;
