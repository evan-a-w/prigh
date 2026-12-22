open! Core
open! Expect_test_helpers_core
open Prigh_ui
open Fixtures
module H = Test_app.H
module P = Prigh_protocol

let remote ?(user = Some "lloyd") ?(saved = Some "10.0.0.5:7777") address
  : Server_link.t
  =
  { address = Some address; user; saved }
;;

let local ?saved () : Server_link.t = { address = None; user = None; saved }
let rejection = "unauthorised: bad user name or password"

(* The terminal: the platform reports the server, then the hello reply. *)
let on ?(width = 100) ?(height = 14) (link : Server_link.t) =
  let h = Test_app.connected ~width ~height () in
  H.step h (Server_link link);
  H.step
    h
    (Hello
       { client_id = "c1"
       ; namespace = link.user
       ; user = link.user
       ; superuser = false
       ; features = []
       ; deployed = Prigh_protocol.Deployed_engines.harness_only
       });
  h
;;

let relinked h ?(generation = 1) ?(link = remote "10.0.0.5:7777") result =
  H.step h (Relinked { generation; outcome = { link; result } })
;;

let hello json = Or_error.ok_exn (P.Json.parse json)

let connection (h : H.t) =
  print_s [%sexp (h.model.connection : App.Connection.t)]
;;

let%expect_test "status line: the remote server, next to the user" =
  let h = on (remote "10.0.0.5:7777") in
  H.show h;
  [%expect
    {|
      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    ────────────────────────────────────────────────────────────────────────────────────────────────────
    > ▏
    DeepSeek V4.1 Flash  think:off  mode:auto  ctx:0.1%/1.0M  $0.01  server:10.0.0.5:7777  user:lloyd
    |}];
  (* A spawned backend has no address to show. *)
  H.step h (Server_link (local ()));
  H.show h;
  [%expect
    {|
      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    ────────────────────────────────────────────────────────────────────────────────────────────────────
    > ▏
    /work  DeepSeek V4.1 Flash  think:off  mode:auto  view:normal  ctx:0.1%/1.0M  $0.01  user:lloyd
    |}]
;;

let%expect_test
    "/connect without an address offers the addresses, or asks with the \
     current one typed in"
  =
  let h = on (remote "10.0.0.5:7777") in
  H.keys h "/connect";
  H.enter h;
  H.show h;
  [%expect
    {|
      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    ▸ 10.0.0.5:7777  the current server
      local          a backend started here, like prigh-tui -local
    ────────────────────────────────────────────────────────────────────────────────────────────────────
    > /connect ▏
    DeepSeek V4.1 Flash  think:off  mode:auto  ctx:0.1%/1.0M  Tab accepts · Enter as typed · Esc hides
    |}];
  H.enter h;
  H.show h;
  [%expect
    {|
      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    ┌─ Connect to HOST:PORT, a prigh-web URL (wss://…) or local (now: 10.0.0.5:7777) ──────────────────┐
    └──────────────────────────────────────────────────────────────────────────────────────────────────┘
    ────────────────────────────────────────────────────────────────────────────────────────────────────
    ? 10.0.0.5:7777▏
    /work  DeepSeek V4.1 Flash  think:off  mode:auto  ctx:0.1%/1.0M  $0.01  Enter submits · Esc cancels
    |}];
  (* Esc: nothing happens. *)
  H.esc h;
  H.mode h;
  [%expect {| editing |}];
  (* On a local backend, the saved address is offered; Enter takes it. *)
  H.step h (Server_link (local ~saved:"10.0.0.5:7777" ()));
  H.keys h "/connect";
  H.enter h;
  H.enter h;
  H.enter h;
  [%expect {| (Relink (generation 1) (change (Connect (10.0.0.5:7777)))) |}];
  H.show h;
  [%expect
    {|
      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    ─────────────────────────────────────────────────────────────────── connecting to 10.0.0.5:7777… ───
    > ▏
    /work  DeepSeek V4.1 Flash  think:off  mode:auto  ctx:0.1%/1.0M  $0.01  user:lloyd  connecting…
    |}];
  (* Nothing saved, nothing connected to: an empty prompt; Enter on it does
     nothing. *)
  let h = on (local ()) in
  H.keys h "/connect";
  H.enter h;
  H.enter h;
  H.show h;
  H.enter h;
  H.mode h;
  [%expect
    {|
      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    ┌─ Connect to HOST:PORT, a prigh-web URL (wss://…) or local (now: a local backend) ────────────────┐
    └──────────────────────────────────────────────────────────────────────────────────────────────────┘
    ────────────────────────────────────────────────────────────────────────────────────────────────────
    ? ▏
    /work  DeepSeek V4.1 Flash  think:off  mode:auto  ctx:0.1%/1.0M  $0.01  Enter submits · Esc cancels
    editing
    |}]
;;

let%expect_test "/connect completes local, the current and the saved address" =
  let h = on (remote ~saved:(Some "10.0.0.9:7000") "10.0.0.5:7777") in
  H.keys h "/connect ";
  H.show h;
  [%expect
    {|
      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    ▸ 10.0.0.5:7777  the current server
      10.0.0.9:7000  the saved server
      local          a backend started here, like prigh-tui -local
    ────────────────────────────────────────────────────────────────────────────────────────────────────
    > /connect ▏
    DeepSeek V4.1 Flash  think:off  mode:auto  ctx:0.1%/1.0M  Tab accepts · Enter as typed · Esc hides
    |}];
  H.keys h "lo";
  H.key h (Key.plain Tab);
  H.enter h;
  [%expect {| (Relink (generation 1) (change (Connect ()))) |}]
;;

let%expect_test "/connect: a bad address says what to type" =
  let h = on (remote "10.0.0.5:7777") in
  List.iter
    [ "/connect 10.0.0.6"; "/connect host:http"; "/connect a b:1" ]
    ~f:(fun command ->
      H.keys h command;
      H.enter h);
  H.show h;
  connection h;
  [%expect
    {|
      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    ┌─ Error ──────────────────────────────────────────────────────────────────────────────────────────┐
    │ "a b:1" is not HOST:PORT (prigh serve -listen, e.g. 127.0.0.1:7777) or a prigh-web URL (e.g.     │
    │ wss://server/ws or https://server/prigh/); or /connect local                                     │
    └────────────────────────────────────────────────────────────────────────────────── Esc dismisses ─┘
    ────────────────────────────────────────────────────────────────────────────────────────────────────
    > ▏
    DeepSeek V4.1 Flash  think:off  mode:auto  ctx:0.1%/1.0M  $0.01  server:10.0.0.5:7777  user:lloyd
    Connected
    |}]
;;

let%expect_test
    "/connect HOST:PORT: everything of the old server goes, the new one's is \
     fetched"
  =
  let h = on (remote "10.0.0.5:7777") in
  H.event
    h
    (Queue_update { steer = [ "steer on the old server" ]; follow_up = [] });
  H.keys h "/connect 10.0.0.6:7777";
  H.enter h;
  [%expect {| (Relink (generation 1) (change (Connect (10.0.0.6:7777)))) |}];
  connection h;
  (* The old connection closing is part of the switch; what the old server
     still sends waits. *)
  H.step h Backend_closed;
  H.event
    h
    (Tool_confirm
       { call_id = "c1"
       ; agent_id = None
       ; name = "bash"
       ; summary = "make"
       ; rules = []
       ; kind = Tool
       });
  (* Typing meanwhile is not sent anywhere. *)
  H.keys h "hello";
  H.enter h;
  H.show h;
  [%expect
    {|
    (Switching
      (generation 1)
      (previous   Connected)
      (notices ()))
    (Append_history hello)





      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    queued (1) · Alt+Up: edit the last · /queue: edit or remove
      steer      steer on the old server
    ────────────────────────────────────────────────────────────────────────────── not connected yet ───
    > ▏
    DeepSeek V4.1 Flash  think:off  mode:auto  ctx:0.1%/1.0M  $0.01  queued:1  to answer:1  connecting…
    |}];
  relinked
    h
    ~link:(remote ~user:None ~saved:(Some "10.0.0.6:7777") "10.0.0.6:7777")
    (Connected (hello {|{"client_id":"c2","namespace":"alice","user":"alice"}|}));
  [%expect
    {|
    (Rpc (method_ get_state) (params ()) (tag Initial_state))
    (Rpc (method_ get_messages) (params ()) (tag Initial_messages))
    (Rpc (method_ auth_status) (params ()) (tag Auth_refresh))
    (Rpc (method_ forge_status) (params ()) (tag Forge_refresh))
    (Rpc (method_ get_config) (params ()) (tag Config))
    (Rpc (method_ list_models) (params ()) (tag Models_catalog))
    (Rpc (method_ get_pending) (params ()) (tag Pending))
    (Rpc (method_ list_sessions) (params ()) (tag Sessions_cache))
    |}];
  H.show h;
  [%expect
    {|
    ──────────────────────────────────────────────────────────── connected to 10.0.0.6:7777 as alice ───
    > ▏
    connecting…
    |}];
  H.reply ~quiet:true h Initial_state (state_json ~cwd:"/srv" ());
  H.reply ~quiet:true h Initial_messages "[]";
  H.show h;
  connection h;
  print_s
    [%sexp
      { mode = (Mode.name h.model.mode : string)
      ; queued = (List.length h.model.queued_messages : int)
      ; pending = (List.length h.model.pending_confirms : int)
      ; client_id = (h.model.client_id : string option)
      }];
  [%expect
    {|
      prigh in /srv · /help · Esc aborts · Ctrl+C twice quits
    ──────────────────────────────────────────────────────────── connected to 10.0.0.6:7777 as alice ───
    > ▏
    DeepSeek V4.1 Flash  think:off  mode:auto  ctx:0.1%/1.0M  $0.01  server:10.0.0.6:7777  user:alice
    Connected
    ((mode    editing)
     (queued  0)
     (pending 0)
     (client_id (c2)))
    |}]
;;

let%expect_test
    "/connect: a notice the new server sends before its hello reply is kept"
  =
  let h = on (remote "10.0.0.5:7777") in
  H.keys h "/connect 10.0.0.6:7777";
  H.enter h;
  [%expect {| (Relink (generation 1) (change (Connect (10.0.0.6:7777)))) |}];
  H.event h (Notice "tools now run on laptop in /srv");
  relinked
    h
    ~link:(remote ~saved:(Some "10.0.0.6:7777") "10.0.0.6:7777")
    (Connected (hello {|{"client_id":"c2"}|}));
  H.reply ~quiet:true h Initial_state (state_json ~cwd:"/srv" ());
  H.reply ~quiet:true h Initial_messages "[]";
  H.show h;
  [%expect
    {|
    (Rpc (method_ get_state) (params ()) (tag Initial_state))
    (Rpc (method_ get_messages) (params ()) (tag Initial_messages))
    (Rpc (method_ auth_status) (params ()) (tag Auth_refresh))
    (Rpc (method_ forge_status) (params ()) (tag Forge_refresh))
    (Rpc (method_ get_config) (params ()) (tag Config))
    (Rpc (method_ list_models) (params ()) (tag Models_catalog))
    (Rpc (method_ get_pending) (params ()) (tag Pending))
    (Rpc (method_ list_sessions) (params ()) (tag Sessions_cache))









      tools now run on laptop in /srv
      prigh in /srv · /help · Esc aborts · Ctrl+C twice quits
    ───────────────────────────────────────────────────────────────────── connected to 10.0.0.6:7777 ───
    > ▏
    /srv  DeepSeek V4.1 Flash  think:off  mode:auto  ctx:0.1%/1.0M  $0.01  server:10.0.0.6:7777
    |}]
;;

let%expect_test
    "/connect to a server that cannot be reached: still on the old one"
  =
  let h = on (remote "10.0.0.5:7777") in
  H.keys h "/connect 10.0.0.6:1";
  H.enter h;
  (* While it tries, another switch waits. *)
  H.keys h "/connect local";
  H.enter h;
  relinked h (Unreachable "cannot reach 10.0.0.6:1: Connection refused");
  H.show h;
  connection h;
  [%expect
    {|
    (Relink (generation 1) (change (Connect (10.0.0.6:1))))



      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    ┌─ Error ──────────────────────────────────────────────────────────────────────────────────────────┐
    │ cannot reach 10.0.0.6:1: Connection refused; still on 10.0.0.5:7777 (is prigh serve -listen      │
    │ running there?)                                                                                  │
    └────────────────────────────────────────────────────────────────────────────────── Esc dismisses ─┘
    ────────────────────────────────────────────────────────────────────────────────────────────────────
    > ▏
    DeepSeek V4.1 Flash  think:off  mode:auto  ctx:0.1%/1.0M  $0.01  server:10.0.0.5:7777  user:lloyd
    Connected
    |}];
  (* An answer to an older switch is ignored. *)
  relinked h ~generation:1 (Connected (hello {|{"client_id":"x"}|}));
  [%expect {| |}];
  (* Lost while reconnecting: the retries go on. *)
  H.step ~quiet:true h Backend_closed;
  H.keys h "/connect 10.0.0.6:1";
  H.enter h;
  relinked h ~generation:3 (Unreachable "cannot reach 10.0.0.6:1: refused");
  connection h;
  [%expect
    {|
    (Relink (generation 3) (change (Connect (10.0.0.6:1))))
    (Reconnect
      (generation 4)
      (delay_ms   0)
      (session (/home/u/.prigh/sessions/1.jsonl))
      (as_user ()))
    (Reconnecting
      (attempt    1)
      (generation 4)
      (delay_ms   0)
      (session (/home/u/.prigh/sessions/1.jsonl)))
    |}]
;;

let%expect_test "/connect local" =
  let h = on (remote "10.0.0.5:7777") in
  H.keys h "/connect local";
  H.enter h;
  relinked
    h
    ~link:(local ~saved:"10.0.0.5:7777" ())
    (Connected (hello {|{"client_id":"c2"}|}));
  H.reply ~quiet:true h Initial_state (state_json ());
  H.show h;
  [%expect
    {|
    (Relink (generation 1) (change (Connect ())))
    (Rpc (method_ get_state) (params ()) (tag Initial_state))
    (Rpc (method_ get_messages) (params ()) (tag Initial_messages))
    (Rpc (method_ auth_status) (params ()) (tag Auth_refresh))
    (Rpc (method_ forge_status) (params ()) (tag Forge_refresh))
    (Rpc (method_ get_config) (params ()) (tag Config))
    (Rpc (method_ list_models) (params ()) (tag Models_catalog))
    (Rpc (method_ get_pending) (params ()) (tag Pending))
    (Rpc (method_ list_sessions) (params ()) (tag Sessions_cache))










      prigh in /work · /help · Esc aborts · Ctrl+C twice quits
    ─────────────────────────────────────────────────────────────────── connected to a local backend ───
    > ▏
    /work  DeepSeek V4.1 Flash  think:off  mode:auto  view:normal  ctx:0.1%/1.0M  $0.01
    |}];
  (* There is nothing to sign in to or out of. *)
  H.keys h "/signin";
  H.enter h;
  H.keys h "/signout";
  H.enter h;
  H.show h;
  [%expect
    {|
      prigh in /work · /help · Esc aborts · Ctrl+C twice quits
    ┌─ Notice ─────────────────────────────────────────────────────────────────────────────────────────┐
    │ prigh-tui started this backend: there is nothing to sign out of (/connect HOST:PORT for a remote │
    │ one)                                                                                             │
    └────────────────────────────────────────────────────────────────────────────────── Esc dismisses ─┘
    ────────────────────────────────────────────────────────────────────────────────────────────────────
    > ▏
    /work  DeepSeek V4.1 Flash  think:off  mode:auto  view:normal  ctx:0.1%/1.0M  $0.01
    |}]
;;

let%expect_test
    "/connect to a server that refuses the saved credentials: the sign-in \
     dialog"
  =
  let h = on (remote "10.0.0.5:7777") in
  H.keys h "/connect 10.0.0.6:7777";
  H.enter h;
  relinked h ~link:(remote ~user:None "10.0.0.6:7777") (Rejected rejection);
  H.show h;
  connection h;
  [%expect
    {|
    (Relink (generation 1) (change (Connect (10.0.0.6:7777))))





    ┌─ Sign in to 10.0.0.6:7777 ───────────────────────────────────────────────────────────────────────┐
    │ user   lloyd                                                                                     │
    │ token  ▏                                                                                         │
    │ unauthorised: bad user name or password                                                          │
    │ prigh serve -tokens: your user name and password; -token: no user                                │
    └──────────────────────────────────────────────────────────────────────────────────────────────────┘
    ────────────────────────────────────────────────────────────────────────────────────────────────────
    >
    Tab next field · Enter signs in · Esc closes
    (Disconnected (reason "unauthorised: bad user name or password"))
    |}]
;;

let%expect_test "the sign-in dialog: prefilled, masked, owns the keyboard" =
  let h = on (remote "10.0.0.5:7777") in
  H.keys h "/signin";
  H.enter h;
  H.show h;
  [%expect
    {|
      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    ┌─ Sign in to 10.0.0.5:7777 ───────────────────────────────────────────────────────────────────────┐
    │ user   lloyd                                                                                     │
    │ token  ▏                                                                                         │
    │ prigh serve -tokens: your user name and password; -token: no user                                │
    └──────────────────────────────────────────────────────────────────────────────────────────────────┘
    ────────────────────────────────────────────────────────────────────────────────────────────────────
    >
    DeepSeek V4.1 Flash  think:off  ctx:0.1%/1.0M  $0.01  Tab next field · Enter signs in · Esc closes
    |}];
  (* Enter without a token asks for one. *)
  H.enter h;
  (* Keys that mean something else outside do nothing here. *)
  H.key h (Key.ctrl 'o');
  H.keys h "s3cr";
  H.key h (Key.plain Backspace);
  H.keys h "et\n";
  H.show h;
  [%expect
    {|
      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    ┌─ Sign in to 10.0.0.5:7777 ───────────────────────────────────────────────────────────────────────┐
    │ user   lloyd                                                                                     │
    │ token  *****▏                                                                                    │
    │ type the token or password                                                                       │
    │ prigh serve -tokens: your user name and password; -token: no user                                │
    └──────────────────────────────────────────────────────────────────────────────────────────────────┘
    ────────────────────────────────────────────────────────────────────────────────────────────────────
    >
    DeepSeek V4.1 Flash  think:off  ctx:0.1%/1.0M  $0.01  Tab next field · Enter signs in · Esc closes
    |}];
  (* Tab, Up and Down move between the fields; Ctrl+U empties one. *)
  H.key h (Key.plain Tab);
  H.key h (Key.ctrl 'u');
  H.keys h "bobb";
  H.key h (Key.plain Backspace);
  H.key h (Key.plain Down);
  H.key h (Key.plain Up);
  H.show h;
  [%expect
    {|
      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    ┌─ Sign in to 10.0.0.5:7777 ───────────────────────────────────────────────────────────────────────┐
    │ user   bob▏                                                                                      │
    │ token  *****                                                                                     │
    │ type the token or password                                                                       │
    │ prigh serve -tokens: your user name and password; -token: no user                                │
    └──────────────────────────────────────────────────────────────────────────────────────────────────┘
    ────────────────────────────────────────────────────────────────────────────────────────────────────
    >
    DeepSeek V4.1 Flash  think:off  ctx:0.1%/1.0M  $0.01  Tab next field · Enter signs in · Esc closes
    |}];
  (* Esc closes it: nothing sent, still connected as before. *)
  H.esc h;
  H.mode h;
  connection h;
  [%expect
    {|
    editing
    Connected
    |}];
  (* [/signin NAME] fills in the user; Enter there goes to the token. *)
  H.keys h "/signin bob";
  H.enter h;
  H.key h (Key.plain Up);
  H.enter h;
  H.keys h "s3cret";
  (* One row above the composer: the token field owns both it and the
     cursor, even when the whole masked value won't fit. *)
  let small = Render.screen { h.model with width = 16; height = 4 } in
  print_endline (Content.Line.to_plain (List.hd_exn small.lines));
  print_s [%sexp (small.cursor : (int * int) option)];
  [%expect
    {|
    │ token  …***  │
    ((0 13))
    |}];
  H.enter h;
  [%expect
    {| (Relink (generation 1) (change (Sign_in (user (bob)) (token <opaque>)))) |}];
  H.show h;
  (* The answer is awaited. *)
  H.keys h "x";
  H.enter h;
  [%expect
    {|
      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    ┌─ Sign in to 10.0.0.5:7777 ───────────────────────────────────────────────────────────────────────┐
    │ user   bob                                                                                       │
    │ token  ******▏                                                                                   │
    │ signing in…                                                                                      │
    │ prigh serve -tokens: your user name and password; -token: no user                                │
    └──────────────────────────────────────────────────────────────────────────────────────────────────┘
    ────────────────────────────────────────────────────────────────────────────────────────────────────
    >
    DeepSeek V4.1 Flash  think:off  mode:auto  ctx:0.1%/1.0M  $0.01  server:10.0.0.5:7777  connecting…
    |}];
  (* Refused: the dialog stays, says why and asks for the token again. *)
  relinked
    h
    ~link:(remote ~user:(Some "bob") "10.0.0.5:7777")
    (Rejected rejection);
  H.show h;
  connection h;
  [%expect
    {|
    ┌─ Sign in to 10.0.0.5:7777 ───────────────────────────────────────────────────────────────────────┐
    │ user   bob                                                                                       │
    │ token  ▏                                                                                         │
    │ unauthorised: bad user name or password                                                          │
    │ prigh serve -tokens: your user name and password; -token: no user                                │
    └──────────────────────────────────────────────────────────────────────────────────────────────────┘
    ────────────────────────────────────────────────────────────────────────────────────────────────────
    >
    Tab next field · Enter signs in · Esc closes
    (Disconnected (reason "unauthorised: bad user name or password"))
    |}];
  H.keys h "right";
  H.enter h;
  relinked
    h
    ~generation:2
    ~link:(remote ~user:(Some "bob") "10.0.0.5:7777")
    (Connected (hello {|{"client_id":"c2","namespace":"bob","user":"bob"}|}));
  H.reply ~quiet:true h Initial_state (state_json ());
  H.show h;
  connection h;
  [%expect
    {|
    (Relink (generation 2) (change (Sign_in (user (bob)) (token <opaque>))))
    (Rpc (method_ get_state) (params ()) (tag Initial_state))
    (Rpc (method_ get_messages) (params ()) (tag Initial_messages))
    (Rpc (method_ auth_status) (params ()) (tag Auth_refresh))
    (Rpc (method_ forge_status) (params ()) (tag Forge_refresh))
    (Rpc (method_ get_config) (params ()) (tag Config))
    (Rpc (method_ list_models) (params ()) (tag Models_catalog))
    (Rpc (method_ get_pending) (params ()) (tag Pending))
    (Rpc (method_ list_sessions) (params ()) (tag Sessions_cache))










      prigh in /work · /help · Esc aborts · Ctrl+C twice quits
    ────────────────────────────────────────────────────────────── connected to 10.0.0.5:7777 as bob ───
    > ▏
    DeepSeek V4.1 Flash  think:off  mode:auto  ctx:0.1%/1.0M  $0.01  server:10.0.0.5:7777  user:bob
    Connected
    |}];
  H.keys h "/signin a b";
  H.enter h;
  H.mode h;
  [%expect {| editing |}]
;;

let%expect_test "a sign-in to a server gone meanwhile: said in the dialog" =
  let h = on (remote "10.0.0.5:7777") in
  H.keys h "/signin";
  H.enter h;
  H.keys h "tok";
  H.enter h;
  relinked h (Unreachable "cannot reach 10.0.0.5:7777: Connection refused");
  H.show h;
  connection h;
  [%expect
    {|
    (Relink (generation 1) (change (Sign_in (user (lloyd)) (token <opaque>))))

      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    ┌─ Sign in to 10.0.0.5:7777 ───────────────────────────────────────────────────────────────────────┐
    │ user   lloyd                                                                                     │
    │ token  ▏                                                                                         │
    │ cannot reach 10.0.0.5:7777: Connection refused                                                   │
    │ prigh serve -tokens: your user name and password; -token: no user                                │
    └──────────────────────────────────────────────────────────────────────────────────────────────────┘
    ────────────────────────────────────────────────────────────────────────────────────────────────────
    >
    DeepSeek V4.1 Flash  think:off  ctx:0.1%/1.0M  $0.01  Tab next field · Enter signs in · Esc closes
    Connected
    |}]
;;

let%expect_test
    "/signout: forgets the token, drops the server's state, asks to sign in \
     again"
  =
  let h = on (remote "10.0.0.5:7777") in
  H.keys h "/signout";
  H.enter h;
  H.show h;
  connection h;
  [%expect
    {|
    Sign_out





    ┌─ Sign in to 10.0.0.5:7777 ───────────────────────────────────────────────────────────────────────┐
    │ user   lloyd                                                                                     │
    │ token  ▏                                                                                         │
    │ signed out                                                                                       │
    │ prigh serve -tokens: your user name and password; -token: no user                                │
    └──────────────────────────────────────────────────────────────────────────────────────────────────┘
    ────────────────────────────────────── signed out of 10.0.0.5:7777; the saved token is forgotten ───
    >
    Tab next field · Enter signs in · Esc closes
    (Disconnected (reason "signed out"))
    |}];
  (* The connection closing is expected: no reconnecting. Esc leaves us
     disconnected, saying how to go on. *)
  H.step h Backend_closed;
  H.esc h;
  H.keys h "hello";
  H.enter h;
  H.keys h "/retry-backend-connection";
  H.enter h;
  H.show h;
  [%expect
    {|
    (Append_history hello)











    ───────────────────────── not connected (signed out): /signin signs in, /connect switches server ───
    > ▏
    not signed in to 10.0.0.5:7777 · /signin signs in · /connect switches server
    |}];
  (* /signin brings the dialog back, with the user. *)
  H.keys h "/signin";
  H.enter h;
  print_s
    [%sexp
      ((match h.model.mode with
        | Sign_in form -> Some (Sign_in_form.user form)
        | _ -> None)
       : string option)];
  [%expect {| (lloyd) |}];
  (* Ctrl+C quits at once: there is nothing to abort. *)
  H.esc h;
  H.key h (Key.ctrl 'c');
  [%expect {| Quit |}]
;;

let%expect_test "startup: the server refuses the saved credentials" =
  let h = H.create ~width:80 ~height:12 () in
  H.step h (Server_link (remote "10.0.0.5:7777"));
  H.step h (Rejected rejection);
  H.step h Start;
  H.show h;
  [%expect
    {|
    Load_history



    ┌─ Sign in to 10.0.0.5:7777 ───────────────────────────────────────────────────┐
    │ user   lloyd                                                                 │
    │ token  ▏                                                                     │
    │ unauthorised: bad user name or password                                      │
    │ prigh serve -tokens: your user name and password; -token: no user            │
    └──────────────────────────────────────────────────────────────────────────────┘
    ────────────────────────────────────────────────────────────────────────────────
    >
    Tab next field · Enter signs in · Esc closes
    |}];
  H.esc h;
  H.show h;
  [%expect
    {|
    ────────────────────────────────────────────────────────────────────────────────
    > ▏
    not signed in to 10.0.0.5:7777 · /signin signs in · /connect switches server
    |}];
  (* Another server instead. *)
  H.keys h "/connect 10.0.0.6:7777";
  H.enter h;
  relinked
    h
    ~link:(remote ~user:None "10.0.0.6:7777")
    (Connected (hello {|{"client_id":"c2"}|}));
  connection h;
  [%expect
    {|
    (Relink (generation 1) (change (Connect (10.0.0.6:7777))))
    (Rpc (method_ get_state) (params ()) (tag Initial_state))
    (Rpc (method_ get_messages) (params ()) (tag Initial_messages))
    (Rpc (method_ auth_status) (params ()) (tag Auth_refresh))
    (Rpc (method_ forge_status) (params ()) (tag Forge_refresh))
    (Rpc (method_ get_config) (params ()) (tag Config))
    (Rpc (method_ list_models) (params ()) (tag Models_catalog))
    (Rpc (method_ get_pending) (params ()) (tag Pending))
    (Rpc (method_ list_sessions) (params ()) (tag Sessions_cache))
    Connected
    |}]
;;

let%expect_test "a reconnect refused: the sign-in dialog, no more retries" =
  let h = on (remote "10.0.0.5:7777") in
  H.step ~quiet:true h Backend_closed;
  H.reply_error h (Reconnect 1) rejection;
  H.show h;
  connection h;
  [%expect
    {|
    ┌─ Sign in to 10.0.0.5:7777 ───────────────────────────────────────────────────────────────────────┐
    │ user   lloyd                                                                                     │
    │ token  ▏                                                                                         │
    │ unauthorised: bad user name or password                                                          │
    │ prigh serve -tokens: your user name and password; -token: no user                                │
    └──────────────────────────────────────────────────────────────────────────────────────────────────┘
    ────────────────────────────────────────────────────────────────────────────────────────────────────
    >
    Tab next field · Enter signs in · Esc closes
    (Disconnected (reason "unauthorised: bad user name or password"))
    |}];
  (* Other errors (not about the credentials) still retry. *)
  let h = on (remote "10.0.0.5:7777") in
  H.step ~quiet:true h Backend_closed;
  H.reply_error h (Reconnect 1) "unauthorised: lloyd is not a superuser";
  connection h;
  [%expect
    {|
    (Reconnect
      (generation 2)
      (delay_ms   500)
      (session (/home/u/.prigh/sessions/1.jsonl))
      (as_user ()))
    (Reconnecting
      (attempt    2)
      (generation 2)
      (delay_ms   500)
      (session (/home/u/.prigh/sessions/1.jsonl)))
    |}]
;;

let%expect_test "in the browser the platform owns the connection" =
  let h = Test_app.connected ~width:100 () in
  H.keys h "/signout";
  H.enter h;
  H.keys h "/connect 10.0.0.6:7777";
  H.enter h;
  H.keys h "/signin";
  H.enter h;
  H.show h;
  [%expect
    {|
    Sign_out


      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    ┌─ Error ──────────────────────────────────────────────────────────────────────────────────────────┐
    │ /signin is for the terminal UI (prigh-tui); here, /signout signs in again or to another backend  │
    └────────────────────────────────────────────────────────────────────────────────── Esc dismisses ─┘
    ────────────────────────────────────────────────────────────────────────────────────────────────────
    > ▏
    /work  DeepSeek V4.1 Flash  think:off  mode:auto  view:normal  ctx:0.1%/1.0M  $0.01
    |}]
;;

let%expect_test
    "/connect a prigh-web URL: normalised, shown as wss://host; completed when \
     saved"
  =
  let h = on (remote "10.0.0.5:7777") in
  H.keys h "/connect https://ai.example.com/";
  H.enter h;
  H.show h;
  [%expect
    {|
    (Relink (generation 1) (change (Connect (wss://ai.example.com/ws))))







      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    ──────────────────────────────────────────────────────────── connecting to wss://ai.example.com… ───
    > ▏
    DeepSeek V4.1 Flash  think:off  mode:auto  ctx:0.1%/1.0M  $0.01  server:10.0.0.5:7777  connecting…
    |}];
  relinked
    h
    ~link:
      (remote
         ~user:None
         ~saved:(Some "wss://ai.example.com/ws")
         "wss://ai.example.com/ws")
    (Connected (hello {|{"client_id":"c2","namespace":"alice","user":"alice"}|}));
  H.reply ~quiet:true h Initial_state (state_json ~cwd:"/srv" ());
  H.reply ~quiet:true h Initial_messages "[]";
  H.show h;
  [%expect
    {|
    (Rpc (method_ get_state) (params ()) (tag Initial_state))
    (Rpc (method_ get_messages) (params ()) (tag Initial_messages))
    (Rpc (method_ auth_status) (params ()) (tag Auth_refresh))
    (Rpc (method_ forge_status) (params ()) (tag Forge_refresh))
    (Rpc (method_ get_config) (params ()) (tag Config))
    (Rpc (method_ list_models) (params ()) (tag Models_catalog))
    (Rpc (method_ get_pending) (params ()) (tag Pending))
    (Rpc (method_ list_sessions) (params ()) (tag Sessions_cache))










      prigh in /srv · /help · Esc aborts · Ctrl+C twice quits
    ───────────────────────────────────────────────────── connected to wss://ai.example.com as alice ───
    > ▏
    /srv  DeepSeek V4.1 Flash  think:off  mode:auto  ctx:0.1%/1.0M  $0.01  server:wss://ai.example.com
    |}];
  H.keys h "/connect ";
  H.show h;
  [%expect
    {|
      prigh in /srv · /help · Esc aborts · Ctrl+C twice quits
    ▸ wss://ai.example.com/ws  the current server
      local                    a backend started here, like prigh-tui -local
    ────────────────────────────────────────────────────────────────────────────────────────────────────
    > /connect ▏
    DeepSeek V4.1 Flash  think:off  mode:auto  ctx:0.1%/1.0M  Tab accepts · Enter as typed · Esc hides
    |}];
  H.key h (Key.plain Escape);
  H.key h (Key.ctrl 'u');
  List.iter
    [ "/connect ftp://ai.example.com/"
    ; "/connect wss:///ws"
    ; "/connect wss://ai.example.com:99999/ws"
    ]
    ~f:(fun command ->
      H.keys h command;
      H.enter h;
      H.show h);
  [%expect
    {|
      prigh in /srv · /help · Esc aborts · Ctrl+C twice quits
    ┌─ Error ──────────────────────────────────────────────────────────────────────────────────────────┐
    │ "ftp://ai.example.com/": the scheme must be ws, wss, http or https; expected HOST:PORT (prigh    │
    │ serve -listen, e.g. 127.0.0.1:7777) or a prigh-web URL (e.g. wss://server/ws or                  │
    │ https://server/prigh/); or /connect local                                                        │
    └────────────────────────────────────────────────────────────────────────────────── Esc dismisses ─┘
    ────────────────────────────────────────────────────────────────────────────────────────────────────
    > ▏
    /srv  DeepSeek V4.1 Flash  think:off  mode:auto  ctx:0.1%/1.0M  $0.01  server:wss://ai.example.com






      prigh in /srv · /help · Esc aborts · Ctrl+C twice quits
    ┌─ Error ──────────────────────────────────────────────────────────────────────────────────────────┐
    │ "wss:///ws" has no host; expected HOST:PORT (prigh serve -listen, e.g. 127.0.0.1:7777) or a      │
    │ prigh-web URL (e.g. wss://server/ws or https://server/prigh/); or /connect local                 │
    └────────────────────────────────────────────────────────────────────────────────── Esc dismisses ─┘
    ────────────────────────────────────────────────────────────────────────────────────────────────────
    > ▏
    /srv  DeepSeek V4.1 Flash  think:off  mode:auto  ctx:0.1%/1.0M  $0.01  server:wss://ai.example.com





      prigh in /srv · /help · Esc aborts · Ctrl+C twice quits
    ┌─ Error ──────────────────────────────────────────────────────────────────────────────────────────┐
    │ "wss://ai.example.com:99999/ws": bad port; expected HOST:PORT (prigh serve -listen, e.g.         │
    │ 127.0.0.1:7777) or a prigh-web URL (e.g. wss://server/ws or https://server/prigh/); or /connect  │
    │ local                                                                                            │
    └────────────────────────────────────────────────────────────────────────────────── Esc dismisses ─┘
    ────────────────────────────────────────────────────────────────────────────────────────────────────
    > ▏
    /srv  DeepSeek V4.1 Flash  think:off  mode:auto  ctx:0.1%/1.0M  $0.01  server:wss://ai.example.com
    |}]
;;

let%expect_test "status line: a URL under a path, and plain ws://" =
  let h = on (remote "wss://ai.example.com/prigh/ws") in
  H.show h;
  H.step h (Server_link (remote "ws://10.0.0.5:7790/ws"));
  H.show h;
  [%expect
    {|
      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    ────────────────────────────────────────────────────────────────────────────────────────────────────
    > ▏
    DeepSeek V4.1 Flash  think:off  mode:auto  ctx:0.1%/1.0M  $0.01  server:wss://ai.example.com/prigh







      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    ────────────────────────────────────────────────────────────────────────────────────────────────────
    > ▏
    /work  DeepSeek V4.1 Flash  think:off  mode:auto  ctx:0.1%/1.0M  $0.01  server:ws://10.0.0.5:7790
    |}]
;;

let proxy_login =
  "ai.example.com answered with a login page (HTTP 302 Found to \
   https://auth.example.com/)"
;;

let%expect_test
    "startup: a sign-in proxy's login asks to sign in through the browser"
  =
  let h = H.create ~width:80 ~height:10 () in
  H.step h (Server_link (remote ~user:None "https://ai.example.com/"));
  H.step h (Signin_required proxy_login);
  H.step h Start;
  H.show h;
  connection h;
  [%expect
    {|
    Load_history
    ┌─ Warning ────────────────────────────────────────────────────────────────────┐
    │ ai.example.com answered with a login page (HTTP 302 Found to                 │
    │ https://auth.example.com/)                                                   │
    └────────────────────────────────────────────────────────────── Esc dismisses ─┘
    ┌─ Confirm ────────────────────────────────────────────────────────────────────┐
    │ A sign-in proxy guards the backend. Sign in through the browser? (y/n)       │
    └──────────────────────────────────────────────────────────────────────────────┘
    ────────────────────────────────────────────────────────────────────────────────
    ? ▏
    not signed in to wss://ai.example.com · /signin signs in · /connect switches server
    (Disconnected (
      reason
      "ai.example.com answered with a login page (HTTP 302 Found to https://auth.example.com/)"))
    |}];
  (* y: the platform signs in through the browser and connects. *)
  H.keys h "y";
  H.show h;
  [%expect
    {|
    (Relink
      (generation 1)
      (change     Browser_signin))







    ────────────────── signing in through the browser: follow the link it opens… ───
    > ▏
    connecting…
    |}];
  relinked
    h
    ~link:(remote ~user:None "https://ai.example.com/")
    (Connected (hello {|{"client_id":"c2"}|}));
  connection h;
  [%expect
    {|
    (Rpc (method_ get_state) (params ()) (tag Initial_state))
    (Rpc (method_ get_messages) (params ()) (tag Initial_messages))
    (Rpc (method_ auth_status) (params ()) (tag Auth_refresh))
    (Rpc (method_ forge_status) (params ()) (tag Forge_refresh))
    (Rpc (method_ get_config) (params ()) (tag Config))
    (Rpc (method_ list_models) (params ()) (tag Models_catalog))
    (Rpc (method_ get_pending) (params ()) (tag Pending))
    (Rpc (method_ list_sessions) (params ()) (tag Sessions_cache))
    Connected
    |}]
;;

let%expect_test "the browser sign-in declined, or failing" =
  let h = H.create ~width:80 ~height:10 () in
  H.step h (Server_link (remote ~user:None "https://ai.example.com/"));
  H.step h (Signin_required proxy_login);
  H.step h Start;
  H.esc h;
  H.show h;
  connection h;
  [%expect
    {|
    Load_history



    ┌─ Notice ─────────────────────────────────────────────────────────────────────┐
    │ not signed in: /connect tries again (it asks again), or exempt /ws and       │
    │ /terminal from the proxy (see DOCKER.md)                                     │
    └────────────────────────────────────────────────────────────── Esc dismisses ─┘
    ────────────────────────────────────────────────────────────────────────────────
    > ▏
    not signed in to wss://ai.example.com · /signin signs in · /connect switches server
    (Disconnected (
      reason
      "ai.example.com answered with a login page (HTTP 302 Found to https://auth.example.com/)"))
    |}];
  (* /connect asks again; the sign-in fails (cancelled in the browser): why,
     and the question again. *)
  H.keys h "/connect https://ai.example.com/";
  H.enter h;
  relinked
    h
    ~link:(remote ~user:None "https://ai.example.com/")
    (Signin_required proxy_login);
  H.keys h "y";
  relinked
    h
    ~generation:2
    ~link:(remote ~user:None "https://ai.example.com/")
    (Signin_required
       "not signed in through the browser: the sign-in was cancelled in the \
        browser");
  H.show h;
  connection h;
  [%expect
    {|
    (Relink (generation 1) (change (Connect (wss://ai.example.com/ws))))
    (Relink
      (generation 2)
      (change     Browser_signin))

    ┌─ Warning ────────────────────────────────────────────────────────────────────┐
    │ not signed in through the browser: the sign-in was cancelled in the browser  │
    └────────────────────────────────────────────────────────────── Esc dismisses ─┘
    ┌─ Confirm ────────────────────────────────────────────────────────────────────┐
    │ A sign-in proxy guards the backend. Sign in through the browser? (y/n)       │
    └──────────────────────────────────────────────────────────────────────────────┘
    ────────────────────────────────────────────────────────────────────────────────
    ? ▏
    not signed in to wss://ai.example.com · /signin signs in · /connect switches server
    (Disconnected (
      reason
      "not signed in through the browser: the sign-in was cancelled in the browser"))
    |}]
;;

let%expect_test "over SSH: the code the page shows, pasted into the dialog" =
  let h = H.create ~width:80 ~height:10 () in
  H.step h (Server_link (remote ~user:None "https://ai.example.com/"));
  H.step h (Signin_required proxy_login);
  H.step h Start;
  H.keys h "y";
  [%expect
    {|
    Load_history
    (Relink
      (generation 1)
      (change     Browser_signin))
    |}];
  (* The platform's sign-in takes a pasted code: the dialog asks for it. *)
  H.step h (Signin_code_prompt Wanted);
  H.show h;
  H.mode h;
  [%expect
    {|
    ┌─ Paste the code the page shows after Allow ──────────────────────────────────┐
    └──────────────────────────────────────────────────────────────────────────────┘
    ────────────────── signing in through the browser: follow the link it opens… ───
    ? ▏
    Enter sends the code · Esc cancels the sign-in
    text_prompt
    |}];
  (* Enter with nothing pasted keeps asking. *)
  H.enter h;
  H.mode h;
  [%expect {| text_prompt |}];
  H.step h (Intent (Paste "prigh1:stale"));
  H.show h;
  [%expect
    {|
    ┌─ Paste the code the page shows after Allow ──────────────────────────────────┐
    └──────────────────────────────────────────────────────────────────────────────┘
    ────────────────────────────────────────────────────────────────────────────────
    ? prigh1:stale▏
    Enter sends the code · Esc cancels the sign-in
    |}];
  H.enter h;
  H.show h;
  [%expect
    {|
    (Signin_code (prigh1:stale))







    ───────────────────────────────────────────────────────── checking the code… ───
    > ▏
    connecting…
    |}];
  (* It does not open: why, and the dialog again. *)
  H.step
    h
    (Signin_code_prompt
       (Refused
          "that code is not for this sign-in (from an earlier one, or changed \
           on the way): paste the code the page shows for this link, or open \
           the link again"));
  H.show h;
  [%expect
    {|
    ┌─ Warning ────────────────────────────────────────────────────────────────────┐
    │ that code is not for this sign-in (from an earlier one, or changed on the    │
    │ way): paste the code the page shows for this link, or open the link again    │
    └────────────────────────────────────────────────────────────── Esc dismisses ─┘
    ┌─ Paste the code the page shows after Allow ──────────────────────────────────┐
    └──────────────────────────────────────────────────────────────────────────────┘
    ────────────────────────────────────────────────────────────────────────────────
    ? ▏
    Enter sends the code · Esc cancels the sign-in
    |}];
  H.step h (Intent (Paste "prigh1:good"));
  H.enter h;
  relinked
    h
    ~link:(remote ~user:None "https://ai.example.com/")
    (Connected (hello {|{"client_id":"c2"}|}));
  H.mode h;
  connection h;
  [%expect
    {|
    (Signin_code (prigh1:good))
    (Rpc (method_ get_state) (params ()) (tag Initial_state))
    (Rpc (method_ get_messages) (params ()) (tag Initial_messages))
    (Rpc (method_ auth_status) (params ()) (tag Auth_refresh))
    (Rpc (method_ forge_status) (params ()) (tag Forge_refresh))
    (Rpc (method_ get_config) (params ()) (tag Config))
    (Rpc (method_ list_models) (params ()) (tag Models_catalog))
    (Rpc (method_ get_pending) (params ()) (tag Pending))
    (Rpc (method_ list_sessions) (params ()) (tag Sessions_cache))
    editing
    Connected
    |}]
;;

let%expect_test
    "over SSH: Esc cancels the sign-in; a forwarded port closes the dialog"
  =
  let h = H.create ~width:80 ~height:10 () in
  H.step h (Server_link (remote ~user:None "https://ai.example.com/"));
  H.step h (Signin_required proxy_login);
  H.step h Start;
  H.keys h "y";
  H.step h (Signin_code_prompt Wanted);
  H.keys h "prigh1:half";
  H.esc h;
  H.show h;
  [%expect
    {|
    Load_history
    (Relink
      (generation 1)
      (change     Browser_signin))
    (Signin_code ())







    ──────────────────────────────────────────────────── cancelling the sign-in… ───
    > ▏
    connecting…
    |}];
  relinked
    h
    ~link:(remote ~user:None "https://ai.example.com/")
    (Signin_required "not signed in through the browser: cancelled");
  H.mode h;
  [%expect {| confirm |}];
  (* Signed in through the forwarded port instead: the dialog goes. *)
  H.keys h "y";
  H.step h (Signin_code_prompt Wanted);
  relinked
    h
    ~generation:2
    ~link:(remote ~user:None "https://ai.example.com/")
    (Connected (hello {|{"client_id":"c2"}|}));
  H.mode h;
  H.show h;
  [%expect
    {|
    (Relink
      (generation 2)
      (change     Browser_signin))
    (Rpc (method_ get_state) (params ()) (tag Initial_state))
    (Rpc (method_ get_messages) (params ()) (tag Initial_messages))
    (Rpc (method_ auth_status) (params ()) (tag Auth_refresh))
    (Rpc (method_ forge_status) (params ()) (tag Forge_refresh))
    (Rpc (method_ get_config) (params ()) (tag Config))
    (Rpc (method_ list_models) (params ()) (tag Models_catalog))
    (Rpc (method_ get_pending) (params ()) (tag Pending))
    (Rpc (method_ list_sessions) (params ()) (tag Sessions_cache))
    editing







    ────────────────────────────────────────── connected to wss://ai.example.com ───
    > ▏
    connecting…
    |}];
  (* A late prompt, with nothing under way, opens nothing. *)
  H.step h (Signin_code_prompt Wanted);
  H.mode h;
  [%expect {| editing |}]
;;

let%expect_test "the proxy's cookie expires: a reconnect asks, no more retries" =
  let h = on (remote "https://ai.example.com/") in
  H.step ~quiet:true h Backend_closed;
  H.reply_error h (Reconnect 1) (Server_link.proxy_signin_error proxy_login);
  H.show h;
  connection h;
  [%expect
    {|
    ┌─ Confirm ────────────────────────────────────────────────────────────────────────────────────────┐
    │ A sign-in proxy guards the backend. Sign in through the browser? (y/n)                           │
    └──────────────────────────────────────────────────────────────────────────────────────────────────┘
    ──────── ai.example.com answered with a login page (HTTP 302 Found to https://auth.example.com/) ───
    ? ▏
    not signed in to wss://ai.example.com · /signin signs in · /connect switches server
    (Disconnected (
      reason
      "ai.example.com answered with a login page (HTTP 302 Found to https://auth.example.com/)"))
    |}];
  (* /connect to another server while connected: the login is an error,
     the connection stays. *)
  let h = on (remote "10.0.0.5:7777") in
  H.keys h "/connect https://ai.example.com/";
  H.enter h;
  relinked h ~link:(remote "10.0.0.5:7777") (Signin_required proxy_login);
  H.show h;
  connection h;
  [%expect
    {|
    (Relink (generation 1) (change (Connect (wss://ai.example.com/ws))))



      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    ┌─ Error ──────────────────────────────────────────────────────────────────────────────────────────┐
    │ ai.example.com answered with a login page (HTTP 302 Found to https://auth.example.com/); still   │
    │ on 10.0.0.5:7777                                                                                 │
    └────────────────────────────────────────────────────────────────────────────────── Esc dismisses ─┘
    ────────────────────────────────────────────────────────────────────────────────────────────────────
    > ▏
    DeepSeek V4.1 Flash  think:off  mode:auto  ctx:0.1%/1.0M  $0.01  server:10.0.0.5:7777  user:lloyd
    Connected
    |}]
;;
