open! Core
open! Prigh
open Tool_test_helpers
module Json = Jsonaf

let home t = Filename.concat t.dir "home"

(* A server per namespace, as [prigh serve -tokens] makes them. *)
let make_router t ~sw spec =
  let access =
    User_access.create
      (Or_error.ok_exn (Namespace.parse_spec spec))
      ~superusers:[]
      ~host_tokens:[]
    |> Or_error.ok_exn
  in
  Rpc_router.namespaced
    access
    ~home:(home t)
    ~legacy_auth_file:(Filename.concat t.dir "legacy-auth.json")
    ~create_server:(fun namespace world ->
      let provider = Faux_provider.create [] in
      let new_agent ?session ~cwd () =
        Agent.create
          ~env:t.env
          ~sw
          ~provider
          ~tools:Tools.all
          ~sessions_dir:world.sessions_dir
          ~home:world.home
          ?session
          ~backend_host:true
          ~cwd
          ()
      in
      Rpc_server.create
        ~env:t.env
        ~sw
        ~token:namespace.token
        ~namespace:namespace.name
        ~backend_host:true
        ~home:world.home
        ~login:
          (Login_manager.create
             ~env:t.env
             ~sw
             ~getenv:world.getenv
             ~store:world.store
             ())
        ~sessions_dir:world.sessions_dir
        ~cwd:t.dir
        ~new_agent
        ())
;;

let server router name =
  List.Assoc.find_exn (Rpc_router.servers router) ~equal:String.equal name
;;

let call server client ?(params = "{}") meth =
  Rpc_server.handle
    server
    client
    (Json.of_string
       (sprintf {|{"id": "r", "method": "%s", "params": %s}|} meth params))
;;

let connect server ~token ?(fields = "") () =
  let sent = Queue.create () in
  let client = Rpc_server.connect server ~send:(Queue.enqueue sent) in
  ignore
    (call
       server
       client
       ~params:(sprintf {|{"token": "%s"%s}|} token fields)
       "hello"
     : Json.t);
  client, sent
;;

let field json name =
  match Json.member name json with
  | Some (`String s) -> s
  | Some `Null | None -> "-"
  | Some other -> Json.to_string other
;;

(* A response, the config fields new sessions take, or the error. *)
let show_config t response =
  match Json.member "result" response, Json.member "error" response with
  | Some config, _ ->
    print_endline
      (mask
         t
         (sprintf
            "default_host=%s default_cwd=%s approval_mode=%s"
            (field config "default_host")
            (field config "default_cwd")
            (field config "approval_mode")))
  | None, Some (`String e) -> print_endline (mask t ("error: " ^ e))
  | None, _ -> print_endline (Json.to_string response)
;;

let show_session t server client =
  let s = Agent.state (Rpc_server.agent_of_client server client) in
  print_endline
    (mask
       t
       (sprintf
          "on %s in %s (mode %s)"
          s.active_host
          s.cwd
          (Approval_mode.to_string s.approval_mode)))
;;

(* What reached a client since last asked: the config events only. *)
let config_events sent =
  let events = Queue.to_list sent in
  Queue.clear sent;
  List.iter events ~f:(fun json ->
    if String.equal (field json "event") "config_changed"
    then (
      let config = Option.value_exn (Json.member "config" json) in
      printf
        "config_changed: default_host=%s fallback=%s\n"
        (field config "default_host")
        (field config "fallback_models")))
;;

let%expect_test
    "default_host and default_cwd: where prigh-web's new sessions start, per \
     namespace"
  =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let router = make_router t ~sw "a=tok-a,b=tok-b" in
  let a = server router "a" in
  let b = server router "b" in
  let page, _ = connect a ~token:"tok-a" () in
  let _laptop, _ =
    connect
      a
      ~token:"tok-a"
      ~fields:
        {|, "name": "laptop", "tools": true, "host_id": "host-laptop", "cwd": "/home/me/proj", "home": "/home/me"|}
      ()
  in
  let other_page, _ = connect b ~token:"tok-b" () in
  (* Without defaults, a page's new session starts where its session is. *)
  ignore (call a page "new_session" : Json.t);
  show_session t a page;
  [%expect {| on backend in $DIR (mode auto) |}];
  (* A host is named by its name or id and kept by id; an unknown one is
     refused with the connected ones. *)
  show_config
    t
    (call
       a
       page
       ~params:{|{"config": {"default_host": "nowhere"}}|}
       "set_config");
  show_config
    t
    (call
       a
       page
       ~params:{|{"config": {"default_host": "Laptop"}}|}
       "set_config");
  [%expect
    {|
    error: default_host: no connected tool host is called "nowhere"; connected: <host> (the backend), laptop
    default_host=host-laptop default_cwd=- approval_mode=auto
    |}];
  ignore (call a page "new_session" : Json.t);
  show_session t a page;
  [%expect {| on host-laptop in /home/me/proj (mode auto) |}];
  (* The directory is the default host's: [~] is that host's home, and the
     backend does not check a directory that is not its own. *)
  show_config
    t
    (call
       a
       page
       ~params:{|{"config": {"default_cwd": "~/notes"}}|}
       "set_config");
  ignore (call a page "new_session" : Json.t);
  show_session t a page;
  [%expect
    {|
    default_host=host-laptop default_cwd=~/notes approval_mode=auto
    on host-laptop in /home/me/notes (mode auto)
    |}];
  (* Namespace b has its own file: its pages are unaffected. *)
  ignore (call b other_page "new_session" : Json.t);
  show_session t b other_page;
  [%expect {| on backend in $DIR (mode auto) |}];
  (* No default host, keeping a directory that is only the laptop's:
     accepted (it is not the directory that changed). New sessions start
     where the page's session is, as without a default. *)
  show_config
    t
    (call a page ~params:{|{"config": {"default_host": null}}|} "set_config");
  ignore (call a page "new_session" : Json.t);
  show_session t a page;
  [%expect
    {|
    default_host=- default_cwd=~/notes approval_mode=auto
    on host-laptop in /home/me/notes (mode auto)
    |}];
  (* On the backend, a new directory must be there; [off] the host, it is
     the backend's again. *)
  Core_unix.mkdir_p (t.dir ^/ "work");
  show_config
    t
    (call
       a
       page
       ~params:{|{"config": {"default_host": null, "default_cwd": "/no/such"}}|}
       "set_config");
  show_config
    t
    (call
       a
       page
       ~params:
         (sprintf
            {|{"config": {"default_host": "backend", "default_cwd": "%s/work"}}|}
            t.dir)
       "set_config");
  ignore (call a page "new_session" : Json.t);
  show_session t a page;
  [%expect
    {|
    error: default_cwd: /no/such is not a directory on the backend (<host>)
    default_host=backend default_cwd=$DIR/work approval_mode=auto
    on backend in $DIR/work (mode auto)
    |}]
;;

let%expect_test "a default host that is away: the usual place, in its cwd" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let router = make_router t ~sw "a=tok-a" in
  let a = server router "a" in
  let page, _ = connect a ~token:"tok-a" () in
  let laptop, _ =
    connect
      a
      ~token:"tok-a"
      ~fields:
        {|, "name": "laptop", "tools": true, "host_id": "host-laptop", "cwd": "/home/me/proj"|}
      ()
  in
  show_config
    t
    (call
       a
       page
       ~params:{|{"config": {"default_host": "laptop", "default_cwd": "/srv"}}|}
       "set_config");
  Rpc_server.disconnect a laptop;
  ignore (call a page "new_session" : Json.t);
  show_session t a page;
  (* A terminal (a tool host) starts its sessions on itself, where it is. *)
  let tui, _ =
    connect
      a
      ~token:"tok-a"
      ~fields:
        {|, "name": "desk", "tools": true, "host_id": "host-desk", "cwd": "/home/me/desk"|}
      ()
  in
  ignore (call a tui "new_session" : Json.t);
  show_session t a tui;
  [%expect
    {|
    default_host=host-laptop default_cwd=/srv approval_mode=auto
    on backend in $DIR (mode auto)
    on host-desk in /home/me/desk (mode auto)
    |}]
;;

(* Settings change only the defaults; every session hears of a change and a
   later [set_config] from any of them keeps it. *)
let%expect_test "set_config: defaults_only, and every session follows" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let router = make_router t ~sw "a=tok-a" in
  let a = server router "a" in
  let page, _ = connect a ~token:"tok-a" () in
  let other, other_sent = connect a ~token:"tok-a" () in
  ignore (call a other "new_session" : Json.t);
  Queue.clear other_sent;
  show_config
    t
    (call
       a
       page
       ~params:
         {|{"config": {"approval_mode": "ask", "default_host": "backend"}, "defaults_only": true}|}
       "set_config");
  show_session t a page;
  config_events other_sent;
  [%expect
    {|
    default_host=backend default_cwd=- approval_mode=ask
    on backend in $DIR (mode auto)
    config_changed: default_host=backend fallback=[]
    |}];
  show_config
    t
    (call
       a
       other
       ~params:{|{"config": {"fallback_models": ["deepseek-flash"]}}|}
       "set_config");
  config_events other_sent;
  ignore (call a page "new_session" : Json.t);
  show_session t a page;
  (* Without [defaults_only] (/confirm), the session changes too. *)
  show_config
    t
    (call
       a
       page
       ~params:{|{"config": {"approval_mode": "auto-edit"}}|}
       "set_config");
  show_session t a page;
  [%expect
    {|
    default_host=backend default_cwd=- approval_mode=ask
    config_changed: default_host=backend fallback=["deepseek/deepseek-flash"]
    on backend in $DIR (mode ask)
    default_host=backend default_cwd=- approval_mode=auto-edit
    on backend in $DIR (mode auto-edit)
    |}]
;;

let show_mode server client =
  let s = Agent.state (Rpc_server.agent_of_client server client) in
  printf
    "mode %s%s\n"
    (Approval_mode.to_string s.approval_mode)
    (if s.chat_mode then ", chat" else "")
;;

(* A session on disk, as an older backend wrote it: [chat] false is not
   written, and before modes were recorded there was no approval entry. *)
let saved_session ~dir ~approval =
  let session = Session.create ~dir ~cwd:"/old" () in
  Option.iter approval ~f:(fun mode ->
    ignore
      (Session.set_approval session ~mode ~plan:false ~chat:false
       : Session.Entry.t));
  ignore (Session.append_message session (Message.user "hi") : Session.Entry.t);
  Session.path session
;;

let%expect_test "new_session selects a profile without changing the default" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let a = server (make_router t ~sw "a=tok-a") "a" in
  let page, _ = connect a ~token:"tok-a" () in
  let request params meth = ignore (call a page ~params meth : Json.t) in
  request
    {|{"config":{"default_chat_mode":true,"approval_mode":"ask",
       "default_model":"deepseek/deepseek-flash","default_thinking":"high",
       "chat_model":"anthropic/claude-sonnet-5","chat_thinking":"low"},
       "defaults_only":true}|}
    "set_config";
  let start params =
    request params "new_session";
    show_mode a page;
    let s = Agent.state (Rpc_server.agent_of_client a page) in
    printf "%s %s\n" (Model.key s.model) (Thinking.to_string s.thinking)
  in
  start {|{"chat_mode":false}|};
  start "{}";
  request
    {|{"config":{"default_chat_mode":false},"defaults_only":true}|}
    "set_config";
  start {|{"chat_mode":true,"temporary":true}|};
  start "{}";
  print_endline
    (field (call a page ~params:{|{"chat_mode":"yes"}|} "new_session") "ok");
  [%expect
    {|
    mode ask
    deepseek/deepseek-flash high
    mode ask, chat
    anthropic/claude-sonnet-5 low
    mode ask, chat
    anthropic/claude-sonnet-5 low
    mode ask
    deepseek/deepseek-flash high
    false
    |}]
;;

let%expect_test "default_chat_mode: new sessions start in chat, over the mode" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let router = make_router t ~sw "a=tok-a" in
  let a = server router "a" in
  let page, _ = connect a ~token:"tok-a" () in
  let dir =
    Filename.dirname
      (Session.path (Agent.session (Rpc_server.agent_of_client a page)))
  in
  let config fields =
    sprintf {|{"config": {%s}, "defaults_only": true}|} fields
  in
  print_endline
    (Json.to_string
       (Option.value_exn
          (Json.member
             "default_chat_mode"
             (Option.value_exn
                (Json.member "result" (call a page "get_config"))))));
  let response =
    call
      a
      page
      ~params:(config {|"approval_mode": "ask", "default_chat_mode": true|})
      "set_config"
  in
  show_config t response;
  print_endline
    (Json.to_string
       (Option.value_exn
          (Json.member
             "default_chat_mode"
             (Option.value_exn (Json.member "result" response)))));
  (* Settings change only the default: this session stays as it was. *)
  show_mode a page;
  [%expect
    {|
    false
    default_host=- default_cwd=- approval_mode=ask
    true
    mode auto
    |}];
  (* A new session is a chat; leaving it gives the default approval mode. *)
  ignore (call a page "new_session" : Json.t);
  show_mode a page;
  ignore (call a page ~params:{|{"chat_mode": false}|} "set_mode" : Json.t);
  show_mode a page;
  ignore (call a page ~params:{|{"temporary": true}|} "new_session" : Json.t);
  show_mode a page;
  (* A page connecting now starts in a new session, a chat too. *)
  let other, _ = connect a ~token:"tok-a" () in
  show_mode a other;
  [%expect
    {|
    mode ask, chat
    mode ask
    mode ask, chat
    mode ask, chat
    |}];
  (* Sessions from disk keep their own mode, recorded or not. *)
  List.iter [ None; Some "auto-edit" ] ~f:(fun approval ->
    let path = saved_session ~dir ~approval in
    ignore
      (call a page ~params:(sprintf {|{"path": %S}|} path) "switch_session"
       : Json.t);
    show_mode a page);
  [%expect
    {|
    mode ask
    mode auto-edit
    |}];
  (* Without [defaults_only] (/confirm smart, /confirm chat), this session
     changes too: into the approval mode, out of chat; then into chat, over
     it. *)
  let confirm fields =
    show_config
      t
      (call a page ~params:(sprintf {|{"config": {%s}}|} fields) "set_config");
    show_mode a page
  in
  confirm {|"approval_mode": "smart", "default_chat_mode": false|};
  ignore (call a page "new_session" : Json.t);
  show_mode a page;
  confirm {|"default_chat_mode": true|};
  ignore (call a page ~params:{|{"chat_mode": false}|} "set_mode" : Json.t);
  show_mode a page;
  [%expect
    {|
    default_host=- default_cwd=- approval_mode=smart
    mode smart
    mode smart
    default_host=- default_cwd=- approval_mode=smart
    mode smart, chat
    mode smart
    |}]
;;
