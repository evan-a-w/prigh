open! Core
open! Prigh
open Tool_test_helpers
module Reply = Faux_provider.Reply
module Json = Jsonaf

let eventually ?(timeout = 10.) t f =
  let clock = Eio.Stdenv.clock t.env in
  let deadline = Eio.Time.now clock +. timeout in
  let rec go () =
    if f ()
    then true
    else if Float.( > ) (Eio.Time.now clock) deadline
    then false
    else (
      Eio.Time.sleep clock 0.01;
      go ())
  in
  go ()
;;

(* A [-listen]-style JSON-lines port; [drop] closes every connection from
   the server side. *)
module Listener = struct
  type t =
    { port : int
    ; flows : (unit -> unit) list ref
    }

  let start t ~sw server =
    let socket =
      Eio.Net.listen
        ~sw
        ~backlog:16
        ~reuse_addr:true
        (Eio.Stdenv.net t.env)
        (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
    in
    let port =
      match Eio.Net.listening_addr socket with
      | `Tcp (_, port) -> port
      | `Unix _ -> assert false
    in
    let flows = ref [] in
    Eio.Fiber.fork_daemon ~sw (fun () ->
      while true do
        let flow, _ = Eio.Net.accept ~sw socket in
        let served, set_served = Eio.Promise.create () in
        let shutdown how =
          try Eio.Flow.shutdown flow how with
          | _ -> ()
        in
        (* The server reads the end first and is done with the connection
           before the peer hears of it: had it still been writing, it would
           say that it could not. *)
        flows
        := (fun () ->
             shutdown `Receive;
             Eio.Promise.await served;
             shutdown `Send)
           :: !flows;
        Eio.Fiber.fork_daemon ~sw (fun () ->
          Rpc_router.serve_connection
            (Rpc_router.single server)
            ~input:flow
            ~output:flow;
          Eio.Promise.resolve set_served ();
          `Stop_daemon)
      done;
      `Stop_daemon);
    { port; flows }
  ;;

  let drop t =
    List.iter !(t.flows) ~f:(fun shutdown -> shutdown ());
    t.flows := []
  ;;
end

module Host = struct
  type t = { logs : string Queue.t }

  (* Runs [Tool_host.connect] until [sw] ends or it gives up; logs (and why
     it gave up) are kept, with the port masked. *)
  let start ?terminals ?computer ?user ?host_id t ~sw ~port ~token ~cwd =
    let logs = Queue.create () in
    let log line =
      Queue.enqueue
        logs
        (String.substr_replace_all
           line
           ~pattern:(sprintf ":%d" port)
           ~with_:":PORT")
    in
    Eio.Fiber.fork_daemon ~sw (fun () ->
      Tool_host.connect
        ~env:t.env
        ?terminals
        ~log
        ?computer
        ~initial_backoff:(Time_ns.Span.of_sec 0.05)
        ~max_backoff:(Time_ns.Span.of_sec 0.2)
        ~backend:
          (Or_error.ok_exn
             (Backend_address.parse (sprintf "127.0.0.1:%d" port)))
        ~token
        ?user
        ?host_id
        ~name:"box"
        ~cwd
        ()
      |> Error.to_string_hum
      |> sprintf "gave up: %s"
      |> log;
      `Stop_daemon);
    { logs }
  ;;

  let wait_logs t host n =
    ignore (eventually t (fun () -> Queue.length host.logs >= n) : bool);
    List.iter
      (List.take (Queue.to_list host.logs) n)
      ~f:(fun line -> print_endline (mask t line));
    for _ = 1 to n do
      ignore (Queue.dequeue host.logs : string option)
    done
  ;;
end

let call t (h : Test_rpc.H.t) meth params =
  print_endline
    (mask
       t
       (Json.to_string
          (Rpc_server.handle
             h.server
             h.client
             (Json.of_string
                (sprintf
                   {|{"id": "r", "method": "%s", "params": %s}|}
                   meth
                   params)))))
;;

(* [host_id], when given, is shown as <host-id>. *)
let show_hosts ?host_id t agent =
  let mask s =
    mask
      t
      (match host_id with
       | None -> s
       | Some id -> String.substr_replace_all s ~pattern:id ~with_:"<host-id>")
  in
  printf
    "active=%s hosts=%s\n"
    (mask (Agent.active_host agent))
    (mask (Sexp.to_string [%sexp (Agent.hosts agent : Agent.Host.t list)]))
;;

let tool_result_texts agent =
  List.filter_map (Agent.messages agent) ~f:(function
    | Message.Tool_result r -> Some r.text
    | _ -> None)
;;

let tool_results t agent =
  List.iter (Agent.messages agent) ~f:(function
    | Message.Tool_result r ->
      print_endline (mask t (sprintf "tool_result: %S" r.text));
      List.iter r.images ~f:(fun i ->
        printf
          "  <image %s, %d bytes>\n"
          i.mime_type
          (String.length (Base64.decode_exn i.data)))
    | _ -> ())
;;

let%expect_test "network tool host: the user name must be the namespace's" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let agent, h =
    Test_rpc.make_server
      ~token:"sekrit"
      ~namespace:"me"
      t
      ~sw
      ~provider:(Faux_provider.create [])
  in
  let listener = Listener.start t ~sw h.server in
  Eio.Switch.run (fun sw ->
    let bad =
      Host.start
        t
        ~sw
        ~port:listener.port
        ~user:"alice"
        ~token:(Some "sekrit")
        ~cwd:t.dir
    in
    Host.wait_logs t bad 1);
  [%expect
    {| gave up: 127.0.0.1:PORT refused the login: unauthorised: bad user name or password |}];
  let host =
    Host.start
      t
      ~sw
      ~port:listener.port
      ~user:"me"
      ~host_id:"host-box"
      ~token:(Some "sekrit")
      ~cwd:t.dir
  in
  Host.wait_logs t host 1;
  print_s
    [%sexp
      (List.filter_map (Agent.hosts agent) ~f:(fun h ->
         Option.some_if
           (not (String.equal h.id Agent.Host.backend_id))
           (h.id, h.name))
       : (string * string) list)];
  [%expect
    {|
    connected to 127.0.0.1:PORT as client-3
    ((host-box box))
    |}]
;;

let%expect_test "network tool host: hello, run tools, reconnect, bad token" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let host_dir = Filename.concat t.dir "host" in
  Core_unix.mkdir_p host_dir;
  let agent, h =
    Test_rpc.make_server
      ~token:"sekrit"
      t
      ~sw
      ~provider:
        (Faux_provider.create
           [ Reply.tool_call
               ~id:"c1"
               ~name:"bash"
               ~arguments:{|{"command":"pwd; echo from-host"}|}
               ()
           ; Reply.text "done"
           ; Reply.tool_call
               ~id:"c2"
               ~name:"bash"
               ~arguments:{|{"command":"pwd"}|}
               ()
           ; Reply.text "done again"
           ])
  in
  Core_unix.mkdir_p (Filename.concat host_dir "sub");
  call t h "hello" {|{"token": "sekrit"}|};
  let listener = Listener.start t ~sw h.server in
  let host =
    Host.start t ~sw ~port:listener.port ~token:(Some "sekrit") ~cwd:host_dir
  in
  Host.wait_logs t host 1;
  (* One random host id for the life of the process, sent in every hello. *)
  let host_id =
    (List.find_exn (Agent.hosts agent) ~f:(fun h ->
       not (String.equal h.id Agent.Host.backend_id)))
      .id
  in
  printf
    "host id: %s\n"
    (String.map host_id ~f:(fun c -> if Char.is_hex_digit c then 'x' else c));
  show_hosts ~host_id t agent;
  [%expect
    {|
    {"type":"response","id":"r","ok":true,"result":{"client_id":"client-1","host_id":"client-1","namespace":null,"user":null,"superuser":false,"features":["pasted_text","client_message_id"],"state":{"session_id":"<id>","session_path":"$DIR/sessions/<stamp>_<id>.jsonl","session_name":null,"session_description":null,"cwd":"$DIR","git_branch":null,"model":{"id":"deepseek-flash","provider":"deepseek","key":"deepseek/deepseek-flash","name":"DeepSeek V4.1 Flash","context_window":1000000,"max_output":384000,"supports_thinking":true,"thinking_options":["off","default","low","high","max"],"thinking_default":"high","supports_images":true,"legacy":false,"image_limit":{"max_bytes":3538944,"max_dimension":8000},"cost":{"input":0.3,"output":1.2,"cache_read":0.006}},"thinking":"default","running":false,"message_count":0,"usage":{"input":0,"output":0,"cache_read":0},"cost_usd":0,"context_tokens":0,"active_host":"backend","active_host_name":"<host>","hosts":[{"id":"backend","name":"<host>","cwd":"$DIR","session_id":null,"session_name":null,"home":"$HOME"}],"subagents":[],"jobs":[],"budget_usd":null,"goal":null,"reminders":[],"resume_at_ms":null,"approval_mode":"auto","plan_mode":false,"no_host":null,"computer_control":null,"plan":null,"session_rules":[]}}}
    connected to 127.0.0.1:PORT as client-2
    host id: host-xxxxxxxxxxxxxxxx
    active=backend hosts=(((id backend)(name <host>)(cwd $DIR)(session_id())(session_name())(home $HOME)(git_location))((id <host-id>)(name box)(cwd $DIR/host)(session_id(<id>))(session_name())(home $HOME)(exec_input)(git_location)))
    |}];
  (* Switching resolves the directory on the host; the bash call runs there. *)
  call t h "set_active_host" (sprintf {|{"host": "%s", "cwd": "sub"}|} host_id);
  call t h "prompt" {|{"text": "run it"}|};
  Agent.wait_idle agent;
  show_hosts ~host_id t agent;
  tool_results t agent;
  [%expect
    {|
    {"type":"response","id":"r","ok":true,"result":{"cwd":"$DIR/host/sub","created":false}}
    {"type":"response","id":"r","ok":true,"result":{}}
    active=<host-id> hosts=(((id backend)(name <host>)(cwd $DIR)(session_id())(session_name())(home $HOME)(git_location))((id <host-id>)(name box)(cwd $DIR/host/sub)(session_id(<id>))(session_name())(home $HOME)(exec_input)(git_location)))
    tool_result: "$DIR/host/sub\nfrom-host\n"
    |}];
  (* The server dropping the connection: the host comes back on a new
     connection with the same host id, and the session resumes on it in the
     same directory. *)
  Listener.drop listener;
  Host.wait_logs t host 3;
  ignore (eventually t (fun () -> List.length (Agent.hosts agent) = 2) : bool);
  show_hosts ~host_id t agent;
  call t h "prompt" {|{"text": "again"}|};
  Agent.wait_idle agent;
  print_endline (mask t (List.last_exn (tool_result_texts agent)));
  [%expect
    {|
    disconnected from 127.0.0.1:PORT
    retrying within 50ms
    connected to 127.0.0.1:PORT as client-3
    active=<host-id> hosts=(((id backend)(name <host>)(cwd $DIR)(session_id())(session_name())(home $HOME)(git_location))((id <host-id>)(name box)(cwd $DIR/host/sub)(session_id(<id>))(session_name())(home $HOME)(exec_input)(git_location)))
    {"type":"response","id":"r","ok":true,"result":{}}
    $DIR/host/sub
    |}];
  (* A wrong token is refused once: retrying cannot fix it. *)
  Eio.Switch.run (fun sw ->
    let bad =
      Host.start t ~sw ~port:listener.port ~token:(Some "nope") ~cwd:host_dir
    in
    Host.wait_logs t bad 1);
  [%expect
    {| gave up: 127.0.0.1:PORT refused the login: unauthorised: bad user name or password |}];
  (* Nothing listening. *)
  let closed_port =
    Eio.Switch.run (fun sw -> (Listener.start t ~sw h.server).port)
  in
  Eio.Switch.run (fun sw ->
    let host = Host.start t ~sw ~port:closed_port ~token:None ~cwd:host_dir in
    Host.wait_logs t host 2);
  [%expect
    {|
    cannot connect to 127.0.0.1:PORT: connection refused
    retrying within 50ms
    |}]
;;

let%expect_test "network tool host: images read on the host reach the model" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let host_dir = Filename.concat t.dir "host" in
  write t "host/shot.png" (Image_fixtures.bytes Image_fixtures.png_3x2);
  write t "host/notes.txt" "hi\n";
  let on_request (request : Provider.Request.t) =
    List.iter request.messages ~f:(function
      | Message.User { images = _ :: _ as images; _ } ->
        printf "model sees a prompt with %d image(s)\n" (List.length images)
      | _ -> ())
  in
  let agent, h =
    Test_rpc.make_server
      t
      ~sw
      ~provider:
        (Faux_provider.create
           ~on_request
           [ Reply.tool_call
               ~id:"c1"
               ~name:"read"
               ~arguments:{|{"path":"shot.png"}|}
               ()
           ; Reply.text "a red square"
           ])
  in
  call t h "hello" {|{}|};
  let listener = Listener.start t ~sw h.server in
  let host =
    Host.start
      t
      ~sw
      ~port:listener.port
      ~host_id:"host-box"
      ~token:None
      ~cwd:host_dir
  in
  Host.wait_logs t host 1;
  call t h "set_active_host" {|{"host": "host-box"}|};
  call
    t
    h
    "prompt"
    {|{"text": "and @shot.png", "attachments": ["shot.png", "notes.txt"]}|};
  Agent.wait_idle agent;
  tool_results t agent;
  [%expect
    {|
    {"type":"response","id":"r","ok":true,"result":{"client_id":"client-1","host_id":"client-1","namespace":null,"user":null,"superuser":false,"features":["pasted_text","client_message_id"],"state":{"session_id":"<id>","session_path":"$DIR/sessions/<stamp>_<id>.jsonl","session_name":null,"session_description":null,"cwd":"$DIR","git_branch":null,"model":{"id":"deepseek-flash","provider":"deepseek","key":"deepseek/deepseek-flash","name":"DeepSeek V4.1 Flash","context_window":1000000,"max_output":384000,"supports_thinking":true,"thinking_options":["off","default","low","high","max"],"thinking_default":"high","supports_images":true,"legacy":false,"image_limit":{"max_bytes":3538944,"max_dimension":8000},"cost":{"input":0.3,"output":1.2,"cache_read":0.006}},"thinking":"default","running":false,"message_count":0,"usage":{"input":0,"output":0,"cache_read":0},"cost_usd":0,"context_tokens":0,"active_host":"backend","active_host_name":"<host>","hosts":[{"id":"backend","name":"<host>","cwd":"$DIR","session_id":null,"session_name":null,"home":"$HOME"}],"subagents":[],"jobs":[],"budget_usd":null,"goal":null,"reminders":[],"resume_at_ms":null,"approval_mode":"auto","plan_mode":false,"no_host":null,"computer_control":null,"plan":null,"session_rules":[]}}}
    connected to 127.0.0.1:PORT as client-2
    {"type":"response","id":"r","ok":true,"result":{"cwd":"$DIR/host","created":false}}
    {"type":"response","id":"r","ok":true,"result":{}}
    model sees a prompt with 1 image(s)
    model sees a prompt with 1 image(s)
    tool_result: "Read image file [image/png, 3x2]"
      <image image/png, 84 bytes>
    |}]
;;

(* The stdio worker, driven over pipes like a frontend does. *)
module Worker = struct
  type t =
    { input : Eio_unix.sink_ty Eio.Resource.t
    ; output : Eio.Buf_read.t
    }

  let start ?terminals ?computer (sandbox : Tool_test_helpers.t) ~sw =
    let input_r, input_w = Eio_unix.pipe sw in
    let output_r, output_w = Eio_unix.pipe sw in
    Eio.Fiber.fork ~sw (fun () ->
      Tool_host.run
        ~env:sandbox.env
        ?terminals
        ?computer
        ~input:input_r
        ~output:output_w
        ();
      Eio.Resource.close output_w;
      print_endline "(worker finished)");
    { input = (input_w :> Eio_unix.sink_ty Eio.Resource.t)
    ; output = Eio.Buf_read.of_flow output_r ~max_size:(64 * 1024 * 1024)
    }
  ;;

  let send t line = Eio.Flow.copy_string (line ^ "\n") t.input

  let read_line t =
    match Eio.Buf_read.line t.output with
    | line -> Some line
    | exception End_of_file -> None
  ;;

  let close t = Eio.Resource.close t.input
end

let%expect_test
    "stdio worker: a broken output ends the worker even with input open"
  =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let input, writer = Eio_unix.pipe sw in
  let _, output = Eio_unix.pipe sw in
  Eio.Resource.close output;
  Eio.Flow.copy_string
    {|{"type":"exec","exec_id":"broken","name":"unknown","arguments":{}}
|}
    writer;
  (match
     Eio.Time.with_timeout (Eio.Stdenv.clock t.env) 5. (fun () ->
       Ok (Tool_host.run ~env:t.env ~input ~output ()))
   with
   | Ok () -> print_endline "finished"
   | Error `Timeout -> print_endline "stuck");
  [%expect {| finished |}]
;;

let%expect_test "stdio worker: exec, output, cancel" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let w = Worker.start t ~sw in
  Worker.send
    w
    (sprintf
       {|{"type":"exec","exec_id":"e1","name":"bash","arguments":{"command":"echo one $PWD"},"cwd":"%s"}|}
       t.dir);
  let rec until_result () =
    match Worker.read_line w with
    | None -> ()
    | Some line ->
      print_endline (mask t line);
      if not (String.is_substring line ~substring:{|"type":"result"|})
      then until_result ()
  in
  until_result ();
  write t "shot.png" (Image_fixtures.bytes Image_fixtures.png_3x2);
  Worker.send
    w
    (sprintf
       {|{"type":"exec","exec_id":"e1b","name":"read","arguments":{"path":"shot.png"},"cwd":"%s"}|}
       t.dir);
  until_result ();
  Worker.send
    w
    {|{"type":"exec","exec_id":"e2","name":"bash","arguments":{"command":"sleep 30"}}|};
  Worker.send w {|{"type":"cancel","exec_id":"e2"}|};
  Option.iter (Worker.read_line w) ~f:print_endline;
  Worker.send w "not json";
  Worker.close w;
  print_s [%sexp (Worker.read_line w : string option)];
  [%expect
    {|
    {"type":"output","exec_id":"e1","chunk":"one $DIR\n"}
    {"type":"result","exec_id":"e1","text":"one $DIR\n","is_error":false}
    {"type":"result","exec_id":"e1b","text":"Read image file [image/png, 3x2]","is_error":false,"images":[{"mime_type":"image/png","data":"iVBORw0KGgoAAAANSUhEUgAAAAMAAAACAQMAAACnuvRZAAAAA1BMVEX/AAAZ4gk3AAAADElEQVQI12NgYGAAAAAEAAEnNCcKAAAAAElFTkSuQmCC"}]}
    {"type":"result","exec_id":"e2","text":"[cancelled]","is_error":true}
    (worker finished)
    ()
    |}]
;;

let%expect_test "stdio worker: $process lines both ways" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let w = Worker.start t ~sw in
  let peer =
    Filename.concat (Sys_unix.getcwd ()) "fake_line_peer/fake_line_peer.exe"
  in
  (* The pid and the paths of the peer and of prigh vary. *)
  let mask line =
    Re.replace
      (Re.compile (Re.Perl.re {|\\"(pid|path|prigh)\\":(\\"[^\\]*\\"|[0-9]+)|}))
      ~f:(fun group ->
        sprintf {|\"%s\":<%s>|} (Re.Group.get group 1) (Re.Group.get group 1))
      line
    |> mask t
  in
  let input frame =
    Worker.send
      w
      (Json.to_string
         (`Object
             [ "type", `String "input"
             ; "exec_id", `String "p1"
             ; "data", `String (Host_process.Down.to_line frame)
             ]))
  in
  let next () =
    Option.iter (Worker.read_line w) ~f:(fun l -> print_endline (mask l))
  in
  Worker.send
    w
    (Json.to_string
       (`Object
           [ "type", `String "exec"
           ; "exec_id", `String "p1"
           ; "name", `String Host_process.op
           ; ( "arguments"
             , Host_process.Arguments.to_json
                 (Host_process.Arguments.create ~argv:[ peer ]) )
           ; "cwd", `String t.dir
           ; "stdin", `True
           ]));
  next ();
  input (In "hello");
  next ();
  input Close;
  next ();
  next ();
  Worker.close w;
  ignore (Worker.read_line w : string option);
  [%expect
    {|
    {"type":"output","exec_id":"p1","chunk":"{\"t\":\"started\",\"pid\":<pid>,\"path\":<path>,\"prigh\":<prigh>}\n"}
    {"type":"output","exec_id":"p1","chunk":"{\"t\":\"out\",\"s\":1,\"line\":\"echo hello\"}\n"}
    {"type":"output","exec_id":"p1","chunk":"{\"t\":\"err\",\"text\":\"bye\\n\"}\n"}
    {"type":"result","exec_id":"p1","text":"{\"exit\":{\"code\":0},\"stderr_tail\":\"bye\"}","is_error":false}
    (worker finished)
    |}]
;;

let%expect_test "stdio worker: instructions come from the host's own home" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  write t "backend-home/.prigh/AGENTS.md" "the backend's";
  write t "host-home/.prigh/AGENTS.md" "the host's";
  write
    t
    "backend-home/.prigh/skills/b/SKILL.md"
    "---\ndescription: backend's\n---\nb";
  write
    t
    "host-home/.prigh/skills/h/SKILL.md"
    "---\ndescription: host's\n---\nh";
  Core_unix.mkdir_p (Filename.concat t.dir "proj");
  let old_home = Sys.getenv "HOME" in
  Core_unix.putenv ~key:"HOME" ~data:(Filename.concat t.dir "host-home");
  let w = Worker.start t ~sw in
  let exec id name arguments =
    Worker.send
      w
      (sprintf
         {|{"type":"exec","exec_id":"%s","name":"%s","arguments":%s,"cwd":"%s/proj"}|}
         id
         name
         (sprintf arguments t.dir)
         t.dir);
    Worker.read_line w
  in
  let replies =
    [ exec "i1" "$instructions" {|{"home":"%s/backend-home","with_nix":true}|}
    ; exec "s1" "$skill" {|{"home":"%s/backend-home","name":"b"}|}
    ; exec "s2" "$skill" {|{"home":"%s/backend-home","name":"h"}|}
    ]
  in
  Option.iter old_home ~f:(fun data -> Core_unix.putenv ~key:"HOME" ~data);
  List.iter (List.filter_opt replies) ~f:(fun line ->
    print_endline
      (mask
         t
         (Re.replace_string
            (Re.Perl.compile_pat {|\\"nix\\":(true|false)|})
            ~by:{|\"nix\":<bool>|}
            line)));
  Worker.close w;
  ignore (Worker.read_line w : string option);
  [%expect
    {|
    {"type":"result","exec_id":"i1","text":"{\"files\":[{\"path\":\"$DIR/host-home/.prigh/AGENTS.md\",\"text\":\"the host's\"}],\"nix\":<bool>,\"skills\":[{\"name\":\"h\",\"description\":\"host's\",\"path\":\"$DIR/host-home/.prigh/skills/h/SKILL.md\",\"model_invocable\":true}]}","is_error":false}
    {"type":"result","exec_id":"s1","text":"unknown skill \"b\"; did you mean: h (/skills lists them all)","is_error":true}
    {"type":"result","exec_id":"s2","text":"{\"skill\":{\"name\":\"h\",\"description\":\"host's\",\"path\":\"$DIR/host-home/.prigh/skills/h/SKILL.md\",\"model_invocable\":true},\"body\":\"h\"}","is_error":false}
    (worker finished)
    |}]
;;

let%expect_test
    "network tool host: a failed browser sign-in is not started again on every \
     retry"
  =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let proxy =
    Fake_signin_proxy.start ~env:t.env ~sw ~fresh_state:true ~upstream:1 ()
  in
  let signins = ref 0 in
  let logs = Queue.create () in
  Eio.Fiber.fork_daemon ~sw (fun () ->
    ignore
      (Tool_host.connect
         ~env:t.env
         ~log:(fun line ->
           Queue.enqueue
             logs
             (String.substr_replace_all
                line
                ~pattern:(sprintf ":%d" proxy)
                ~with_:":PORT"))
         ~initial_backoff:(Time_ns.Span.of_sec 0.01)
         ~max_backoff:(Time_ns.Span.of_sec 0.01)
         ~signin:(fun ~why:_ _ ->
           incr signins;
           Error "the sign-in was cancelled in the browser")
         ~backend:
           (Or_error.ok_exn
              (Backend_address.parse (sprintf "http://127.0.0.1:%d" proxy)))
         ~token:(Some "sekrit")
         ~name:"box"
         ~cwd:t.dir
         ()
       : Error.t);
    `Stop_daemon);
  ignore (eventually t (fun () -> Queue.length logs >= 8) : bool);
  printf "sign-ins: %d\n" !signins;
  List.iter (List.take (Queue.to_list logs) 4) ~f:print_endline;
  [%expect
    {|
    sign-ins: 1
    not signed in: the sign-in was cancelled in the browser (not asking again: sign in with `prigh browser-signin -connect http://127.0.0.1:PORT/`, then restart the tool host)
    retrying within 10ms
    cannot connect to ws://127.0.0.1:PORT/ws: 127.0.0.1:PORT answered with a login page (HTTP 302 Found to https://login.example.com/outpost.goauthentik.io/start?state=login-state-2)
    retrying within 10ms
    |}]
;;

let%expect_test "stdio worker: the computer tool, off and on" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let screenshot_once w =
    Worker.send
      w
      {|{"type":"exec","exec_id":"e1","name":"computer","arguments":{"action":"click","x":10,"y":20}}|};
    Option.iter (Worker.read_line w) ~f:(fun line ->
      (* The screenshot's data is long and says nothing. *)
      print_endline
        (Re.replace_string
           (Re.compile (Re.Perl.re {|"data":"[^"]*"|}))
           ~by:{|"data":"…"|}
           line))
  in
  let off = Worker.start t ~sw in
  screenshot_once off;
  Worker.close off;
  ignore (Worker.read_line off : string option);
  let fake = Computer_fake.create () in
  let computer =
    Computer_helper.create
      (Computer_fake.info fake)
      ~start:(fun ?monitor:_ () -> Computer_fake.transport fake)
  in
  let on = Worker.start t ~sw ~computer in
  screenshot_once on;
  Worker.close on;
  ignore (Worker.read_line on : string option);
  List.iter (Computer_fake.log fake) ~f:print_endline;
  [%expect
    {|
    {"type":"result","exec_id":"e1","text":"computer use is off on this tool host: start it with -computer (prigh tool-host -computer, prigh desktop -computer, or programs.prigh.desktop .computerUse in Home Manager)","is_error":true}
    (worker finished)
    {"type":"result","exec_id":"e1","text":"click (10, 20) → (20, 40) on the screen\ncursor at (10, 20)\nscreenshot 1280×800","is_error":false,"images":[{"mime_type":"image/png","data":"…"}]}
    (worker finished)
    move 20,40
    click left×1
    |}]
;;

let%expect_test "network tool host: hello says it runs the computer tool" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let host_dir = Filename.concat t.dir "host" in
  Core_unix.mkdir_p host_dir;
  let agent, h =
    Test_rpc.make_server t ~sw ~provider:(Faux_provider.create [])
  in
  call t h "hello" {|{}|};
  [%expect
    {| {"type":"response","id":"r","ok":true,"result":{"client_id":"client-1","host_id":"client-1","namespace":null,"user":null,"superuser":false,"features":["pasted_text","client_message_id"],"state":{"session_id":"<id>","session_path":"$DIR/sessions/<stamp>_<id>.jsonl","session_name":null,"session_description":null,"cwd":"$DIR","git_branch":null,"model":{"id":"deepseek-flash","provider":"deepseek","key":"deepseek/deepseek-flash","name":"DeepSeek V4.1 Flash","context_window":1000000,"max_output":384000,"supports_thinking":true,"thinking_options":["off","default","low","high","max"],"thinking_default":"high","supports_images":true,"legacy":false,"image_limit":{"max_bytes":3538944,"max_dimension":8000},"cost":{"input":0.3,"output":1.2,"cache_read":0.006}},"thinking":"default","running":false,"message_count":0,"usage":{"input":0,"output":0,"cache_read":0},"cost_usd":0,"context_tokens":0,"active_host":"backend","active_host_name":"<host>","hosts":[{"id":"backend","name":"<host>","cwd":"$DIR","session_id":null,"session_name":null,"home":"$HOME"}],"subagents":[],"jobs":[],"budget_usd":null,"goal":null,"reminders":[],"resume_at_ms":null,"approval_mode":"auto","plan_mode":false,"no_host":null,"computer_control":null,"plan":null,"session_rules":[]}}} |}];
  let listener = Listener.start t ~sw h.server in
  let fake = Computer_fake.create () in
  let computer =
    Computer_helper.create
      (Computer_fake.info fake)
      ~start:(fun ?monitor:_ () -> Computer_fake.transport fake)
  in
  let host =
    Host.start
      t
      ~sw
      ~computer
      ~port:listener.port
      ~host_id:"host-box"
      ~token:None
      ~cwd:host_dir
  in
  Host.wait_logs t host 1;
  show_hosts t agent;
  call t h "get_state" {|{}|};
  [%expect
    {|
    connected to 127.0.0.1:PORT as client-2
    active=backend hosts=(((id backend)(name <host>)(cwd $DIR)(session_id())(session_name())(home $HOME)(git_location))((id host-box)(name box)(cwd $DIR/host)(session_id(<id>))(session_name())(home $HOME)(exec_input)(git_location)(computer((backend fake)(detail())(platform linux)(output(FAKE-1))(width 2560)(height 1600)(scale 1)(scaled_width 1280)(scaled_height 800)(monitors())))))
    {"type":"response","id":"r","ok":true,"result":{"session_id":"<id>","session_path":"$DIR/sessions/<stamp>_<id>.jsonl","session_name":null,"session_description":null,"cwd":"$DIR","git_branch":null,"model":{"id":"deepseek-flash","provider":"deepseek","key":"deepseek/deepseek-flash","name":"DeepSeek V4.1 Flash","context_window":1000000,"max_output":384000,"supports_thinking":true,"thinking_options":["off","default","low","high","max"],"thinking_default":"high","supports_images":true,"legacy":false,"image_limit":{"max_bytes":3538944,"max_dimension":8000},"cost":{"input":0.3,"output":1.2,"cache_read":0.006}},"thinking":"default","running":false,"message_count":0,"usage":{"input":0,"output":0,"cache_read":0},"cost_usd":0,"context_tokens":0,"active_host":"backend","active_host_name":"<host>","hosts":[{"id":"backend","name":"<host>","cwd":"$DIR","session_id":null,"session_name":null,"home":"$HOME"},{"id":"host-box","name":"box","cwd":"$DIR/host","session_id":"<id>","session_name":null,"home":"$HOME","computer":{"backend":"fake","platform":"linux","output":"FAKE-1","width":2560,"height":1600,"scale":1,"scaled_width":1280,"scaled_height":800}}],"subagents":[],"jobs":[],"budget_usd":null,"goal":null,"reminders":[],"resume_at_ms":null,"approval_mode":"auto","plan_mode":false,"no_host":null,"computer_control":null,"plan":null,"session_rules":[]}}
    |}]
;;
