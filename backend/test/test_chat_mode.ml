open! Core
open! Prigh
open Tool_test_helpers

let%expect_test "legacy Chat sessions reopen asking first and require a host" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let dir = t.dir ^/ "sessions" in
  let session = Session.create ~dir ~cwd:t.dir () in
  ignore
    (Session.set_approval session ~mode:"auto" ~plan:false ~chat:true
     : Session.Entry.t);
  ignore
    (Session.append_message session (Message.user "keep me") : Session.Entry.t);
  let agent =
    Agent.create
      ~env:t.env
      ~sw
      ~provider:(Routed_provider.create ~main:[] [])
      ~tools:[]
      ~sessions_dir:dir
      ~home:t.dir
      ~backend_host:false
      ~cwd:t.dir
      ()
  in
  Or_error.ok_exn (Agent.switch_session agent ~path:(Session.path session));
  let state = Agent.state agent in
  printf
    "%s %d\n"
    (Approval_mode.to_string state.approval_mode)
    (List.length (Session.messages (Agent.session agent)));
  print_s [%sexp (Agent.prompt agent "hi" : unit Or_error.t)];
  [%expect {|
    ask 1
    (Error
     "no tool host connected: connect one with `prigh tool-host -connect ...` or a TUI, then pick it with /host")
    |}]
;;
