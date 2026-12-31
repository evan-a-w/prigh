open! Core
open! Prigh
open Tool_test_helpers
module Json = Jsonaf

(* Engines: what a backend deploys ([-engines], [-adapters]), the session
   entries recording a session's engine and its external agent's threads,
   and what [hello], [state] and [new_session] say of them. *)

let flags ?engines ?adapters ?(env = []) () =
  let getenv var = List.Assoc.find env var ~equal:String.equal in
  match Engines.of_flags ~engines ~adapters ~getenv with
  | Ok t ->
    print_s
      [%sexp
        (t : Engines.t)
      , (Engines.check_build t : unit Or_error.t)
      , (Engines.default_choice t : Engine_choice.t)]
  | Error e -> print_endline (Error.to_string_hum e)
;;

let%expect_test "-engines and -adapters" =
  flags ();
  [%expect
    {|
    (((engines (Harness)) (adapters ()) (acp_agents ())) (Ok ())
     ((engine Harness) (adapter ())))
    |}];
  flags ~engines:"harness" ();
  [%expect
    {|
    (((engines (Harness)) (adapters ()) (acp_agents ())) (Ok ())
     ((engine Harness) (adapter ())))
    |}];
  (* The composer is not built yet: startup fails with what to run. *)
  flags ~engines:"composer, harness" ();
  [%expect
    {|
    (((engines (Composer Harness)) (adapters (Codex Claude)) (acp_agents ()))
     (Ok ()) ((engine Composer) (adapter (Codex))))
    |}];
  flags ~engines:"harness,composer" ~adapters:"claude,acp:gemini,prigh" ();
  [%expect
    {|
    (((engines (Harness Composer)) (adapters (Claude (Acp gemini) Prigh))
      (acp_agents ()))
     (Ok ()) ((engine Harness) (adapter ())))
    |}];
  flags ~env:[ "PRIGH_ENGINES", "composer"; "PRIGH_ADAPTERS", "codex" ] ();
  [%expect
    {|
    (((engines (Composer)) (adapters (Codex)) (acp_agents ())) (Ok ())
     ((engine Composer) (adapter (Codex))))
    |}];
  (* Flags outrank the environment. *)
  flags ~engines:"harness" ~env:[ "PRIGH_ENGINES", "composer" ] ();
  [%expect
    {|
    (((engines (Harness)) (adapters ()) (acp_agents ())) (Ok ())
     ((engine Harness) (adapter ())))
    |}];
  flags ~engines:"harnes" ();
  [%expect {| "unknown engine \"harnes\": expected harness or composer" |}];
  flags ~engines:"composer" ~adapters:"cursor" ();
  [%expect
    {| "unknown adapter \"cursor\": expected codex, claude, prigh, opencode, gemini, antigravity, grok, goose, bridge:<adapter>, acp:<command> or acp:<name>=<command>" |}];
  flags ~adapters:"codex" ();
  [%expect
    {| adapters (codex) are for the composer engine: add -engines composer (or harness,composer) |}];
  flags ~engines:"harness" ~adapters:"codex" ();
  [%expect
    {| adapters (codex) are for the composer engine: add composer to the engines |}];
  flags ~engines:"," ();
  [%expect {| no engines: give harness, composer or both |}]
;;

let composer_deployed =
  Or_error.ok_exn
    (Engines.create
       ~engines:[ Harness; Composer ]
       ~adapters:[ Codex; Claude ]
       ())
;;

let%expect_test "choosing a new session's engine" =
  let choose ?(t = composer_deployed) ?engine ?adapter () =
    print_s
      [%sexp (Engines.choose t ~engine ~adapter : Engine_choice.t Or_error.t)]
  in
  choose ();
  [%expect {| (Ok ((engine Harness) (adapter ()))) |}];
  choose ~engine:"composer" ();
  [%expect {| (Ok ((engine Composer) (adapter (Codex)))) |}];
  choose ~adapter:"claude" ();
  [%expect {| (Ok ((engine Composer) (adapter (Claude)))) |}];
  choose ~engine:"harness" ~adapter:"claude" ();
  [%expect
    {|
    (Error
     "the harness engine takes no adapter (got claude): use engine composer")
    |}];
  choose ~adapter:"acp:gemini" ();
  [%expect
    {|
    (Error
     "this backend's composer does not drive Gemini CLI (it drives Codex, Claude Code)")
    |}];
  choose ~t:Engines.default ~engine:"composer" ();
  [%expect
    {|
    (Error
     "this backend does not run the composer engine (it runs harness): start one with prigh serve -engines composer")
    |}]
;;

let%expect_test "a session the backend cannot run" =
  let unavailable t choice =
    print_s
      [%sexp
        (Engines.unavailable ~buildable:(Fn.const true) t choice
         : string option)]
  in
  unavailable Engines.default Engine_choice.harness;
  [%expect {| () |}];
  unavailable Engines.default { engine = Composer; adapter = Some Codex };
  [%expect
    {| ("this session runs on the composer (Codex) engine, which this backend does not run (it runs harness): open it on a backend started with prigh serve -engines composer; it can still be read here") |}];
  unavailable
    composer_deployed
    { engine = Composer; adapter = Some (Acp "gemini") };
  [%expect
    {| ("this session drives Gemini CLI, which this backend's composer does not (it drives Codex, Claude Code): add it with -adapters codex,claude,acp:gemini") |}]
;;

let with_dir f = f (Filename_unix.temp_dir "prigh-engines" "")

let%expect_test "an Antigravity login follows its branch, not other adapters" =
  with_dir
  @@ fun dir ->
  let t = Session.create ~dir ~cwd:"/proj" () in
  let switch t adapter =
    ignore
      (Session.set_engine t { engine = Composer; adapter = Some adapter }
       : Session.Entry.t)
  in
  let show t =
    print_endline
      (Option.value (Session.antigravity_login t) ~default:"default")
  in
  switch t (Acp "antigravity");
  Session.set_antigravity_login t (Some "~alice/main");
  let m = Session.append_message t (Message.user "hi") in
  let t = Or_error.ok_exn (Session.load (Session.path t)) in
  show t;
  switch t Codex;
  show t;
  switch t (Backend (Acp "antigravity"));
  show t;
  let child adapter =
    let child = Session.create ~dir ~cwd:"/proj" ~parent:(Session.id t) () in
    ignore
      (Session.set_child_engine
         child
         ~parent:t
         { engine = Composer; adapter = Some adapter }
       : Session.Entry.t);
    ignore (Session.append_message child (Message.user "hi") : Session.Entry.t);
    Or_error.ok_exn (Session.load (Session.path child))
  in
  let bridge = child (Backend (Acp "antigravity")) in
  let codex = child Codex in
  switch codex (Acp "antigravity");
  let fork = Or_error.ok_exn (Session.fork t ~dir) in
  Session.set_antigravity_login t (Some "main");
  show t;
  show fork;
  show bridge;
  show codex;
  Session.set_antigravity_login t None;
  show t;
  Or_error.ok_exn (Session.rewind t ~to_:m.id);
  show t;
  [%expect
    {|
    ~alice/main
    default
    ~alice/main
    main
    ~alice/main
    ~alice/main
    default
    default
    ~alice/main
    |}]
;;

let show ?(ids = []) session =
  let mask s =
    List.fold ids ~init:s ~f:(fun s id ->
      String.substr_replace_all s ~pattern:id ~with_:"<id>")
  in
  print_endline
  @@ mask
  @@ Sexp.to_string_hum
       [%sexp
         { engine = (Session.engine session : Engine_choice.t Or_error.t)
         ; threads = (Session.threads session : Session.Thread.t list)
         ; turns =
             (Session.external_turns session : Session.External_turn.t list)
         }]
;;

let%expect_test "session entries: engine, threads, external turns, handoffs" =
  with_dir
  @@ fun dir ->
  let t = Session.create ~dir ~cwd:"/proj" () in
  show t;
  [%expect
    {| ((engine (Ok ((engine Harness) (adapter ())))) (threads ()) (turns ())) |}];
  let (_ : Session.Entry.t) =
    Session.set_engine t { engine = Composer; adapter = Some Codex }
  in
  let (_ : Session.Entry.t) =
    Session.record_thread
      t
      { adapter = "codex"
      ; host = "backend"
      ; thread_id = "thr_1"
      ; cwd = "/proj"
      ; fork_from = None
      }
  in
  let m = Session.append_message t (Message.user "hi") in
  let (_ : Session.Entry.t) =
    Session.record_external_turn
      t
      { thread_id = "thr_1"
      ; turn_id = "turn_1"
      ; through = m.id
      ; first_turn_id = None
      ; mark = None
      ; before = None
      ; after = None
      ; cost_total = None
      }
  in
  let (_ : Session.Entry.t) =
    Session.set_engine t { engine = Composer; adapter = Some Claude }
  in
  let (_ : Session.Entry.t) =
    Session.record_handoff
      t
      ~from_adapter:(Some "codex")
      ~to_adapter:"claude"
      ~text:"<handoff>…</handoff>"
  in
  let (_ : Session.Entry.t) =
    Session.record_thread
      t
      { adapter = "claude"
      ; host = "laptop"
      ; thread_id = "sess-2"
      ; cwd = "/proj"
      ; fork_from = None
      }
  in
  let loaded = Or_error.ok_exn (Session.load (Session.path t)) in
  show ~ids:[ m.id ] loaded;
  [%expect
    {|
    ((engine (Ok ((engine Composer) (adapter (Claude)))))
     (threads
      (((adapter claude) (host laptop) (thread_id sess-2) (cwd /proj)
        (fork_from ()))
       ((adapter codex) (host backend) (thread_id thr_1) (cwd /proj)
        (fork_from ()))))
     (turns
      (((thread_id thr_1) (turn_id turn_1) (through <id>)
        (first_turn_id ()) (mark ()) (before ()) (after ()) (cost_total ())))))
    |}];
  (* The entries as written. *)
  In_channel.read_lines (Session.path t)
  |> List.filter ~f:(fun line ->
    List.exists [ "Engine"; "Thread"; "External_turn"; "Handoff" ] ~f:(fun k ->
      String.is_substring line ~substring:(sprintf {|"%s"|} k)))
  |> List.iter ~f:(fun line ->
    let json = Json.of_string line in
    print_endline
      (String.substr_replace_all ~pattern:m.id ~with_:"<id>"
       @@ Json.to_string
            (match json with
             | `Array [ _; `Object fields ] ->
               `Object
                 (List.filter fields ~f:(fun (k, _) ->
                    not
                      (List.mem [ "id"; "parent"; "at" ] k ~equal:String.equal)))
             | json -> json)));
  [%expect
    {|
    {"payload":["Engine",{"engine":"composer","adapter":"codex"}]}
    {"payload":["Thread",{"adapter":"codex","host":"backend","thread_id":"thr_1","cwd":"/proj"}]}
    {"payload":["External_turn",{"thread_id":"thr_1","turn_id":"turn_1","through":"<id>"}]}
    {"payload":["Engine",{"engine":"composer","adapter":"claude"}]}
    {"payload":["Handoff",{"from_adapter":"codex","to_adapter":"claude","text":"<handoff>…</handoff>"}]}
    {"payload":["Thread",{"adapter":"claude","host":"laptop","thread_id":"sess-2","cwd":"/proj"}]}
    |}]
;;

let%expect_test "a session naming an engine this prigh does not know" =
  with_dir
  @@ fun dir ->
  let t = Session.create ~dir ~cwd:"/proj" () in
  let (_ : Session.Entry.t) =
    Session.set_engine t { engine = Composer; adapter = Some Codex }
  in
  let (_ : Session.Entry.t) = Session.append_message t (Message.user "hi") in
  let path = Session.path t in
  Out_channel.write_all
    path
    ~data:
      (String.substr_replace_all
         (In_channel.read_all path)
         ~pattern:{|"composer"|}
         ~with_:{|"turbo"|});
  show (Or_error.ok_exn (Session.load path));
  [%expect
    {|
    ((engine (Error "unknown engine \"turbo\": expected harness or composer"))
     (threads ()) (turns ()))
    |}]
;;

(* A server deploying [engines] with one client, as test_rpc's. *)
let with_server ?(engines = composer_deployed) f =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let sessions_dir = Filename.concat t.dir "sessions" in
  let provider = Faux_provider.create [] in
  let new_agent ?session ~cwd () =
    Agent.create
      ~env:t.env
      ~sw
      ~provider
      ~tools:Tools.all
      ~sessions_dir
      ~home:t.dir
      ?session
      ~backend_host:true
      ~cwd
      ()
  in
  let server =
    Rpc_server.create
      ~env:t.env
      ~sw
      ~login:
        (Login_manager.create
           ~env:t.env
           ~sw
           ~getenv:(fun _ -> None)
           ~store:(Auth_store.create ~path:(Filename.concat t.dir "auth.json"))
           ())
      ~sessions_dir
      ~cwd:t.dir
      ~engines
      ~new_agent
      ()
  in
  let client = Rpc_server.connect server ~send:(fun _ -> ()) in
  let call ?(params = "{}") meth =
    Rpc_server.handle
      server
      client
      (Json.of_string
         (sprintf {|{"id": "r", "method": "%s", "params": %s}|} meth params))
  in
  f t ~server ~client ~call ~new_agent ~sessions_dir
;;

let field json path =
  List.fold path ~init:(Some json) ~f:(fun json key ->
    match json with
    | Some (`Object fields) -> List.Assoc.find fields key ~equal:String.equal
    | _ -> None)
;;

let print_fields json paths =
  List.iter paths ~f:(fun path ->
    printf
      "%s: %s\n"
      (String.concat ~sep:"." path)
      (Option.value_map (field json path) ~default:"-" ~f:Json.to_string))
;;

let engine_paths prefix =
  List.map
    [ [ "engine" ]; [ "adapter" ]; [ "capabilities" ]; [ "unavailable" ] ]
    ~f:(fun p -> prefix @ p)
;;

let%expect_test "hello and state: nothing new from a harness-only backend" =
  with_server ~engines:Engines.default
  @@ fun _ ~server:_ ~client:_ ~call ~new_agent:_ ~sessions_dir:_ ->
  let hello = call "hello" in
  print_fields
    hello
    ([ [ "result"; "features" ]
     ; [ "result"; "engines" ]
     ; [ "result"; "adapters" ]
     ]
     @ engine_paths [ "result"; "state" ]);
  [%expect
    {|
    result.features: ["pasted_text","client_message_id"]
    result.engines: -
    result.adapters: -
    result.state.engine: -
    result.state.adapter: -
    result.state.capabilities: -
    result.state.unavailable: -
    |}];
  print_fields
    (call ~params:{|{"engine": "composer"}|} "new_session")
    [ [ "error" ] ];
  [%expect
    {| error: "this backend does not run the composer engine (it runs harness): start one with prigh serve -engines composer" |}]
;;

let%expect_test "hello, new_session and state with the composer deployed" =
  with_server
  @@ fun _ ~server:_ ~client:_ ~call ~new_agent:_ ~sessions_dir:_ ->
  let hello = call "hello" in
  print_fields
    hello
    ([ [ "result"; "features" ]
     ; [ "result"; "engines" ]
     ; [ "result"; "adapters" ]
     ]
     @ engine_paths [ "result"; "state" ]);
  [%expect
    {|
    result.features: ["pasted_text","client_message_id","engines"]
    result.engines: ["harness","composer"]
    result.adapters: ["codex","claude"]
    result.state.engine: -
    result.state.adapter: -
    result.state.capabilities: -
    result.state.unavailable: -
    |}];
  let session = call ~params:{|{"adapter": "claude"}|} "new_session" in
  print_fields session (engine_paths [ "result"; "state" ]);
  [%expect
    {|
    result.state.engine: "composer"
    result.state.adapter: "claude"
    result.state.capabilities: {"fork":"native","rewind":"native","context_edit":false,"compact":"native","steer":"between_turns","btw":false,"subagents":"observe","model_fallback":false,"images":true,"ask_user":true}
    result.state.unavailable: -
    |}];
  print_fields (call "get_state") (engine_paths [ "result" ]);
  [%expect
    {|
    result.engine: "composer"
    result.adapter: "claude"
    result.capabilities: {"fork":"native","rewind":"native","context_edit":false,"compact":"native","steer":"between_turns","btw":false,"subagents":"observe","model_fallback":false,"images":true,"ask_user":true}
    result.unavailable: -
    |}];
  List.iter
    [ {|{"adapter": "acp:gemini"}|}; {|{"engine": "warp"}|}; {|{"engine": 3}|} ]
    ~f:(fun params -> print_fields (call ~params "new_session") [ [ "error" ] ]);
  [%expect
    {|
    error: "this backend's composer does not drive Gemini CLI (it drives Codex, Claude Code)"
    error: "unknown engine \"warp\": expected harness or composer"
    error: "param \"engine\" must be a string"
    |}]
;;

let%expect_test
    "a composer session on a backend without the composer can be read, not run"
  =
  with_server ~engines:Engines.default
  @@ fun _ ~server:_ ~client:_ ~call ~new_agent:_ ~sessions_dir ->
  ignore (call "hello" : Json.t);
  let session = Session.create ~dir:sessions_dir ~cwd:"/proj" () in
  let (_ : Session.Entry.t) =
    Session.set_engine session { engine = Composer; adapter = Some Codex }
  in
  let (_ : Session.Entry.t) =
    Session.append_message session (Message.user "from codex's day")
  in
  let state =
    call
      ~params:(sprintf {|{"path": %S}|} (Session.id session))
      "switch_session"
  in
  print_fields state (engine_paths [ "result"; "state" ] @ [ [ "error" ] ]);
  [%expect
    {|
    result.state.engine: "composer"
    result.state.adapter: "codex"
    result.state.capabilities: {"fork":"unsupported","rewind":"unsupported","context_edit":false,"compact":"unsupported","steer":"between_turns","btw":false,"subagents":"observe","model_fallback":false,"images":false,"ask_user":false}
    result.state.unavailable: "this session runs on the composer (Codex) engine, which this backend does not run (it runs harness): open it on a backend started with prigh serve -engines composer; it can still be read here"
    error: -
    |}];
  print_fields (call ~params:{|{"text": "hi"}|} "prompt") [ [ "error" ] ];
  [%expect
    {| error: "this session runs on the composer (Codex) engine, which this backend does not run (it runs harness): open it on a backend started with prigh serve -engines composer; it can still be read here" |}];
  (* Nothing else runs the harness in its place either, nor edits its
     history behind its harness's back. *)
  List.iter
    [ "compact", "{}"
    ; "rewind", {|{"index": 0}|}
    ; "btw", {|{"text": "aside"}|}
    ]
    ~f:(fun (meth, params) -> print_fields (call ~params meth) [ [ "error" ] ]);
  [%expect
    {|
    error: "Codex sessions can't be compacted: start a new session (/new) for a fresh context"
    error: "Codex sessions can't rewind: start a new session (/new) to begin again"
    error: "Codex sessions have no side questions (/btw): ask in the session instead"
    |}];
  print_fields (call "get_state") [ [ "result"; "capabilities" ] ];
  [%expect
    {| result.capabilities: {"fork":"unsupported","rewind":"unsupported","context_edit":false,"compact":"unsupported","steer":"between_turns","btw":false,"subagents":"observe","model_fallback":false,"images":false,"ask_user":false} |}];
  (match field (call "get_messages") [ "result" ] with
   | Some (`Array messages) -> printf "%d message(s)\n" (List.length messages)
   | json -> print_s [%sexp (Option.map json ~f:Json.to_string : string option)]);
  [%expect {| 1 message(s) |}]
;;

let%expect_test
    "backend-hosted adapters: flags, aliases, model specs, shared login"
  =
  flags ~engines:"harness,composer" ~adapters:"backend:acp:antigravity" ();
  [%expect
    {|
    (((engines (Harness Composer)) (adapters ((Backend (Acp antigravity))))
      (acp_agents ()))
     (Ok ()) ((engine Harness) (adapter ())))
    |}];
  flags ~engines:"composer" ~adapters:"backend:codex" ();
  [%expect
    {|
    (((engines (Composer)) (adapters ((Backend Codex))) (acp_agents ()))
     (Ok ()) ((engine Composer) (adapter ((Backend Codex)))))
    |}];
  List.iter
    [ "backend:acp:antigravity"
    ; "backend:prigh"
    ; "backend:backend:acp:antigravity"
    ; "backend:"
    ]
    ~f:(fun s ->
      print_s
        [%sexp (s : string), (Adapter_id.of_string s : Adapter_id.t Or_error.t)]);
  [%expect
    {|
    (backend:acp:antigravity (Ok (Backend (Acp antigravity))))
    (backend:prigh
     (Error
      "invalid bridge adapter \"backend:prigh\": prigh's own harness already runs on the backend"))
    (backend:backend:acp:antigravity
     (Error
      "unknown adapter \"backend:acp:antigravity\": expected codex, claude, prigh, opencode, gemini, antigravity, grok, goose, bridge:<adapter>, acp:<command> or acp:<name>=<command>"))
    (backend:
     (Error
      "unknown adapter \"\": expected codex, claude, prigh, opencode, gemini, antigravity, grok, goose, bridge:<adapter>, acp:<command> or acp:<name>=<command>"))
    |}];
  let choice : Engine_choice.t =
    { engine = Composer; adapter = Some (Backend (Acp "antigravity")) }
  in
  print_s
    [%sexp
      { key = (Engine_choice.key choice : string)
      ; label = (Engine_choice.label choice : string)
      ; display_name = (Engine_choice.display_name choice : string)
      ; names = (Engine_choice.names choice : string list)
      }];
  [%expect
    {|
    ((key backend:acp:antigravity) (label "composer (Antigravity)")
     (display_name Antigravity)
     (names
      (agy-bridge agy-backend antigravity-bridge bridge:antigravity
       bridge:acp:antigravity antigravity-backend backend:antigravity
       backend:acp:antigravity Antigravity)))
    |}];
  print_s
    [%sexp
      (External_model.parse_spec "backend:acp:antigravity/gemini-2.5-pro"
       : (Adapter_id.t * string) Or_error.t option)];
  with_dir (fun home ->
    Or_error.ok_exn
      (Cli_login.save
         ~home
         ~adapter:"acp:antigravity"
         (Prigh (Or_error.ok_exn (Account_ref.of_string "work"))));
    print_s
      [%sexp
        { provider =
            (Cli_login.provider ~adapter:"backend:acp:antigravity"
             : Provider_id.t option)
        ; shared =
            (Cli_login.find ~home ~adapter:"backend:acp:antigravity"
             : Cli_login.t)
        }]);
  [%expect
    {|
    ((Ok ((Backend (Acp antigravity)) gemini-2.5-pro)))
    ((provider (Google_antigravity)) (shared (Prigh (Own work))))
    |}]
;;

let%expect_test "adapter syntax: bare known ACP, bridge:, acp:<command>, compat"
  =
  flags
    ~engines:"harness,composer"
    ~adapters:"codex,claude,antigravity,bridge:antigravity,opencode"
    ();
  [%expect
    {|
    (((engines (Harness Composer))
      (adapters
       (Codex Claude (Acp antigravity) (Backend (Acp antigravity))
        (Acp opencode)))
      (acp_agents ()))
     (Ok ()) ((engine Harness) (adapter ())))
    |}];
  print_s
    [%sexp
      (Adapter_id.equal
         (Or_error.ok_exn (Adapter_id.of_string "bridge:antigravity"))
         (Or_error.ok_exn (Adapter_id.of_string "backend:acp:antigravity"))
       : bool)
    , (Adapter_id.to_string
         (Or_error.ok_exn (Adapter_id.of_string "bridge:antigravity"))
       : string)
    , (Adapter_id.equal
         (Or_error.ok_exn (Adapter_id.of_string "antigravity"))
         (Or_error.ok_exn (Adapter_id.of_string "acp:antigravity"))
       : bool)
    , (Adapter_id.to_string
         (Or_error.ok_exn (Adapter_id.of_string "antigravity"))
       : string)];
  [%expect {| (true backend:acp:antigravity true acp:antigravity) |}];
  flags ~engines:"composer" ~adapters:"acp:my-agent --acp" ();
  [%expect
    {|
    (((engines (Composer)) (adapters ((Acp my-agent)))
      (acp_agents
       (((name my-agent) (display_name my-agent) (command (my-agent --acp))
         (quirks
          ((login ()) (login_file ()) (min_version ()) (prompt_usage Ignored)
           (steer Between_turns) (xai_extensions false)
           (logged_out ("not logged in" "authentication required"))
           (compact_command ()) (in_band_errors ()) (lost_login_errors ())
           (lost_model_errors ())))))))
     (Ok ()) ((engine Composer) (adapter ((Acp my-agent)))))
    |}];
  flags ~engines:"composer" ~adapters:"acp:/usr/local/bin/my-agent --acp" ();
  [%expect
    {|
    (((engines (Composer)) (adapters ((Acp my-agent)))
      (acp_agents
       (((name my-agent) (display_name my-agent)
         (command (/usr/local/bin/my-agent --acp))
         (quirks
          ((login ()) (login_file ()) (min_version ()) (prompt_usage Ignored)
           (steer Between_turns) (xai_extensions false)
           (logged_out ("not logged in" "authentication required"))
           (compact_command ()) (in_band_errors ()) (lost_login_errors ())
           (lost_model_errors ())))))))
     (Ok ()) ((engine Composer) (adapter ((Acp my-agent)))))
    |}];
  flags ~engines:"composer" ~adapters:"acp:mine=my-agent --acp" ();
  [%expect
    {|
    (((engines (Composer)) (adapters ((Acp mine)))
      (acp_agents
       (((name mine) (display_name mine) (command (my-agent --acp))
         (quirks
          ((login ()) (login_file ()) (min_version ()) (prompt_usage Ignored)
           (steer Between_turns) (xai_extensions false)
           (logged_out ("not logged in" "authentication required"))
           (compact_command ()) (in_band_errors ()) (lost_login_errors ())
           (lost_model_errors ())))))))
     (Ok ()) ((engine Composer) (adapter ((Acp mine)))))
    |}];
  flags ~engines:"composer" ~adapters:"acp:my-agent --acp --mode=stdio" ();
  [%expect
    {|
    (((engines (Composer)) (adapters ((Acp my-agent)))
      (acp_agents
       (((name my-agent) (display_name my-agent)
         (command (my-agent --acp --mode=stdio))
         (quirks
          ((login ()) (login_file ()) (min_version ()) (prompt_usage Ignored)
           (steer Between_turns) (xai_extensions false)
           (logged_out ("not logged in" "authentication required"))
           (compact_command ()) (in_band_errors ()) (lost_login_errors ())
           (lost_model_errors ())))))))
     (Ok ()) ((engine Composer) (adapter ((Acp my-agent)))))
    |}];
  flags
    ~engines:"composer"
    ~adapters:"acp:antigravity,backend:acp:antigravity"
    ();
  [%expect
    {|
    (((engines (Composer))
      (adapters ((Acp antigravity) (Backend (Acp antigravity)))) (acp_agents ()))
     (Ok ()) ((engine Composer) (adapter ((Acp antigravity)))))
    |}];
  flags ~engines:"composer" ~adapters:"acp:" ();
  [%expect
    {| "empty ACP adapter \"acp:\": expected acp:<command> or acp:<name>=<command>" |}];
  flags ~engines:"composer" ~adapters:"bridge:prigh" ();
  [%expect
    {| "invalid bridge adapter \"bridge:prigh\": prigh's own harness already runs on the backend" |}]
;;

let%expect_test
    "bridge:codex, bridge:claude, bridge:antigravity accepted; bare labels"
  =
  flags
    ~engines:"harness,composer"
    ~adapters:"bridge:codex,bridge:claude,bridge:antigravity"
    ();
  [%expect
    {|
    (((engines (Harness Composer))
      (adapters ((Backend Codex) (Backend Claude) (Backend (Acp antigravity))))
      (acp_agents ()))
     (Ok ()) ((engine Harness) (adapter ())))
    |}];
  flags ~engines:"composer" ~adapters:"bridge:opencode" ();
  [%expect
    {|
    (((engines (Composer)) (adapters ((Backend (Acp opencode)))) (acp_agents ()))
     (Error
      "the composer can't run OpenCode on the backend yet (only bridge:codex, bridge:claude and bridge:antigravity are supported)")
     ((engine Composer) (adapter ((Backend (Acp opencode))))))
    |}];
  List.iter
    [ Adapter_id.Backend Codex; Backend Claude; Backend (Acp "antigravity") ]
    ~f:(fun a ->
      printf "%s -> label=%s\n" (Adapter_id.to_string a) (Adapter_id.label a));
  [%expect
    {|
    backend:codex -> label=Codex
    backend:claude -> label=Claude Code
    backend:acp:antigravity -> label=Antigravity
    |}]
;;
