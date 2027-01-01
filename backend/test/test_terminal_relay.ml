open! Core
open! Prigh
open Tool_test_helpers
module Json = Jsonaf

(* The server side of a terminal relayed to a tool-host client, with the
   host played by hand and the browser by a [Terminal_channel.Fed]. *)

let%expect_test
    "revoking a login stops pending terminal input and subsequent output"
  =
  with_sandbox (fun _ ->
    let valid = ref true in
    let fed =
      Terminal_channel.Fed.create ~send:(fun _ -> print_endline "sent")
    in
    let channel =
      Terminal_channel.while_valid
        (Terminal_channel.Fed.channel fed)
        ~valid:(fun () -> !valid)
    in
    Terminal_channel.send_text channel "before";
    Eio.Fiber.both
      (fun () ->
         let frame = Terminal_channel.read channel in
         printf
           "closed=%b delivered=%b\n"
           (Terminal_channel.is_closed channel)
           (Option.is_some frame))
      (fun () ->
         valid := false;
         Terminal_channel.Fed.push fed (`Binary "after"));
    Terminal_channel.send_text channel "after");
  [%expect
    {|
    sent
    closed=true delivered=false
    |}]
;;

let settle () =
  for _ = 1 to 200 do
    Eio.Fiber.yield ()
  done
;;

let print_target t server ~session =
  let target =
    match Rpc_server.terminal_target server ~session with
    | `Backend cwd -> sprintf "Backend %s" cwd
    | `Host (host, cwd) -> sprintf "Host %s %s" host cwd
    | `Unavailable reason -> sprintf "Unavailable %S" reason
  in
  print_endline (mask t target)
;;

let request (h : Test_rpc.H.t) t client meth params =
  print_endline
    (mask
       t
       (Json.to_string
          (Rpc_server.handle
             h.server
             client
             (`Object
                 [ "id", `String meth
                 ; "method", `String meth
                 ; "params", params
                 ]))))
;;

let print_terminal_events t sent =
  Queue.iter sent ~f:(fun json ->
    match Json.member "event" json with
    | Some (`String name) when String.is_prefix name ~prefix:"terminal_" ->
      print_endline (mask t (Json.to_string json))
    | _ -> ());
  Queue.clear sent
;;

module Browser = struct
  type t =
    { fed : Terminal_channel.Fed.t
    ; received : Terminal_channel.Frame.t Queue.t
    ; mutable finished : bool
    }

  (* Opens a relayed terminal in its own fiber. *)
  let open_ ~sw (h : Test_rpc.H.t) ~host ~key ~cwd =
    let received = Queue.create () in
    let fed = Terminal_channel.Fed.create ~send:(Queue.enqueue received) in
    let t = { fed; received; finished = false } in
    Eio.Fiber.fork ~sw (fun () ->
      Rpc_server.relay_terminal
        h.server
        ~host
        ~key
        ~cwd
        ~cols:80
        ~rows:24
        (Terminal_channel.Fed.channel fed);
      t.finished <- true);
    settle ();
    t
  ;;

  let print t =
    Queue.iter t.received ~f:(fun frame ->
      print_s [%sexp (frame : Terminal_channel.Frame.t)]);
    Queue.clear t.received;
    printf "relay finished: %b\n" t.finished
  ;;
end

let%expect_test "a failed open does not leave a live relay" =
  Eio_main.run
  @@ fun _ ->
  let relay = Terminal_relay.create () in
  let channel =
    Terminal_channel.Fed.create ~send:ignore |> Terminal_channel.Fed.channel
  in
  let host = "host" in
  (try
     Terminal_relay.serve
       relay
       ~host
       ~key:"key"
       ~cwd:"/"
       ~cols:80
       ~rows:24
       ~send_event:(fun _ -> raise Exit)
       channel
   with
   | Exit -> ());
  let params = `Object [ "term_id", `String "term-1" ] in
  printf
    "still live: %b\n"
    (Result.is_ok (Terminal_relay.closed relay ~host params));
  [%expect {| still live: false |}]
;;

let%expect_test "terminal relay: target, frames both ways, closes, host loss" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let agent, h =
    Test_rpc.make_server t ~sw ~provider:(Faux_provider.create [])
  in
  let session = Session.id (Agent.session agent) in
  print_target t h.server ~session:None;
  print_target t h.server ~session:(Some "unknown");
  print_target t h.server ~session:(Some session);
  [%expect
    {|
    Backend $DIR
    Backend $DIR
    Backend $DIR
    |}];
  let sent = Queue.create () in
  let laptop = Rpc_server.connect h.server ~send:(Queue.enqueue sent) in
  ignore
    (Rpc_server.handle
       h.server
       laptop
       (Json.of_string
          (sprintf
             {|{"id": 1, "method": "hello", "params": {"name": "laptop", "tools": true, "host_id": "host-laptop", "cwd": "/home/me/proj", "session": "%s"}}|}
             session))
     : Json.t);
  print_target t h.server ~session:(Some session);
  [%expect {| Host host-laptop /home/me/proj |}];
  Queue.clear sent;
  let browser =
    Browser.open_ ~sw h ~host:"host-laptop" ~key:session ~cwd:"/home/me/proj"
  in
  Terminal_channel.Fed.push browser.fed (`Binary "echo hi\r");
  Terminal_channel.Fed.push browser.fed (`Text {|{"type":"ping"}|});
  settle ();
  print_terminal_events t sent;
  [%expect
    {|
    {"type":"event","event":"terminal_open","host":"host-laptop","term_id":"term-1","key":"<id>","cwd":"/home/me/proj","cols":80,"rows":24}
    {"type":"event","event":"terminal_frame","host":"host-laptop","term_id":"term-1","kind":"binary","data":"ZWNobyBoaQ0="}
    {"type":"event","event":"terminal_frame","host":"host-laptop","term_id":"term-1","kind":"text","data":"{\"type\":\"ping\"}"}
    |}];
  (* The host answers; only it may write to its terminals. *)
  let frame client fields =
    request h t client "terminal_frame" (`Object fields)
  in
  frame
    laptop
    [ "term_id", `String "term-1"
    ; "kind", `String "binary"
    ; "data", `String (Base64.encode_string "hi\r\n")
    ];
  frame
    laptop
    [ "term_id", `String "term-1"
    ; "kind", `String "text"
    ; "data", `String {|{"type":"pong"}|}
    ];
  frame
    h.client
    [ "term_id", `String "term-1"; "kind", `String "text"; "data", `String "x" ];
  frame
    laptop
    [ "term_id", `String "term-9"; "kind", `String "text"; "data", `String "x" ];
  frame
    laptop
    [ "term_id", `String "term-1"
    ; "kind", `String "binary"
    ; "data", `String "!!"
    ];
  frame laptop [ "term_id", `String "term-1"; "kind", `String "other" ];
  request
    h
    t
    h.client
    "terminal_closed"
    (`Object [ "term_id", `String "term-1" ]);
  settle ();
  Browser.print browser;
  [%expect
    {|
    {"type":"response","id":"terminal_frame","ok":true,"result":{}}
    {"type":"response","id":"terminal_frame","ok":true,"result":{}}
    {"type":"response","id":"terminal_frame","ok":false,"error":"no terminal \"term-1\""}
    {"type":"response","id":"terminal_frame","ok":false,"error":"no terminal \"term-9\""}
    {"type":"response","id":"terminal_frame","ok":false,"error":"bad base64 in \"data\": Wrong padding"}
    {"type":"response","id":"terminal_frame","ok":false,"error":"a frame needs \"kind\" (\"binary\" or \"text\") and a string \"data\""}
    {"type":"response","id":"terminal_closed","ok":false,"error":"no terminal \"term-1\""}
    (Binary "hi\r\n")
    (Text "{\"type\":\"pong\"}")
    relay finished: false
    |}];
  (* The host finishing with the viewer ends the relay (the web server then
     closes the socket); the host hears nothing more. *)
  request h t laptop "terminal_closed" (`Object [ "term_id", `String "term-1" ]);
  settle ();
  Browser.print browser;
  print_terminal_events t sent;
  request h t laptop "terminal_closed" (`Object [ "term_id", `String "term-1" ]);
  [%expect
    {|
    {"type":"response","id":"terminal_closed","ok":true,"result":{}}
    relay finished: true
    {"type":"response","id":"terminal_closed","ok":false,"error":"no terminal \"term-1\""}
    |}];
  (* The browser going away tells the host. *)
  let browser =
    Browser.open_ ~sw h ~host:"host-laptop" ~key:session ~cwd:"/x"
  in
  Terminal_channel.Fed.close browser.fed;
  settle ();
  Browser.print browser;
  print_terminal_events t sent;
  [%expect
    {|
    relay finished: true
    {"type":"event","event":"terminal_open","host":"host-laptop","term_id":"term-2","key":"<id>","cwd":"/x","cols":80,"rows":24}
    {"type":"event","event":"terminal_close","host":"host-laptop","term_id":"term-2"}
    |}];
  (* The host going away closes the browser side with an error; the session
     keeps it as its active host, so new terminals are refused. *)
  let browser =
    Browser.open_ ~sw h ~host:"host-laptop" ~key:session ~cwd:"/x"
  in
  Rpc_server.disconnect h.server laptop;
  settle ();
  Browser.print browser;
  print_target t h.server ~session:(Some session);
  let late = Browser.open_ ~sw h ~host:"host-laptop" ~key:session ~cwd:"/x" in
  Browser.print late;
  [%expect
    {|
    (Text "{\"type\":\"error\",\"message\":\"the tool host disconnected\"}")
    relay finished: true
    Unavailable "waiting for tool host \"laptop\" to reconnect; /host picks another"
    (Text "{\"type\":\"error\",\"message\":\"the tool host disconnected\"}")
    relay finished: true
    |}];
  (* The host reconnecting (same host id, new connection) serves terminals
     again; they are routed to the new connection. *)
  let connect_laptop () =
    let sent = Queue.create () in
    let client = Rpc_server.connect h.server ~send:(Queue.enqueue sent) in
    let reply =
      Rpc_server.handle
        h.server
        client
        (Json.of_string
           {|{"id": 1, "method": "hello", "params": {"name": "laptop", "tools": true, "host_id": "host-laptop", "cwd": "/home/me"}}|})
    in
    let field name =
      Option.bind (Json.member "result" reply) ~f:(Json.member name)
      |> Option.value_map ~default:"" ~f:Json.to_string
    in
    printf
      "connected: client_id=%s host_id=%s\n"
      (field "client_id")
      (field "host_id");
    client, sent
  in
  Queue.clear sent;
  let laptop2, sent2 = connect_laptop () in
  print_target t h.server ~session:(Some session);
  let browser =
    Browser.open_ ~sw h ~host:"host-laptop" ~key:session ~cwd:"/x"
  in
  print_terminal_events t sent2;
  frame
    laptop2
    [ "term_id", `String "term-4"; "kind", `String "text"; "data", `String "y" ];
  settle ();
  Browser.print browser;
  [%expect
    {|
    connected: client_id="client-3" host_id="host-laptop"
    Host host-laptop /home/me/proj
    {"type":"event","event":"terminal_open","host":"host-laptop","term_id":"term-4","key":"<id>","cwd":"/x","cols":80,"rows":24}
    {"type":"response","id":"terminal_frame","ok":true,"result":{}}
    (Text y)
    relay finished: false
    |}];
  (* A newer connection claiming the id takes it over: the older one's
     terminals end, and it can no longer write to them. *)
  let _laptop3, sent3 = connect_laptop () in
  settle ();
  Browser.print browser;
  frame
    laptop2
    [ "term_id", `String "term-4"; "kind", `String "text"; "data", `String "z" ];
  let browser =
    Browser.open_ ~sw h ~host:"host-laptop" ~key:session ~cwd:"/x"
  in
  print_terminal_events t sent2;
  print_terminal_events t sent3;
  Terminal_channel.Fed.close browser.fed;
  settle ();
  Browser.print browser;
  [%expect
    {|
    connected: client_id="client-4" host_id="host-laptop"
    (Text "{\"type\":\"error\",\"message\":\"the tool host disconnected\"}")
    relay finished: true
    {"type":"response","id":"terminal_frame","ok":false,"error":"no terminal \"term-4\""}
    {"type":"event","event":"terminal_open","host":"host-laptop","term_id":"term-5","key":"<id>","cwd":"/x","cols":80,"rows":24}
    relay finished: true
    |}]
;;

(* Deleting a session ends its terminals on the hosts that ran one: those
   with the [terminal_kill] feature are told to kill the shell; older hosts
   only hear that the browser went away (their idle timeout ends it). *)
let%expect_test "deleting a session kills its terminals on the hosts" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let _agent, h =
    Test_rpc.make_server t ~sw ~provider:(Faux_provider.create [])
  in
  let doomed =
    Session.create ~dir:(Filename.concat t.dir "sessions") ~cwd:t.dir ()
  in
  ignore (Session.append_message doomed (Message.user "hi") : Session.Entry.t);
  let key = Session.id doomed in
  let connect ~host_id ~features =
    let sent = Queue.create () in
    let client = Rpc_server.connect h.server ~send:(Queue.enqueue sent) in
    ignore
      (Rpc_server.handle
         h.server
         client
         (`Object
             [ "id", `Number "1"
             ; "method", `String "hello"
             ; ( "params"
               , `Object
                   [ "name", `String host_id
                   ; "tools", `True
                   ; "host_id", `String host_id
                   ; ( "features"
                     , `Array (List.map features ~f:(fun f -> `String f)) )
                   ] )
             ])
       : Json.t);
    sent
  in
  let laptop = connect ~host_id:"host-laptop" ~features:[ "terminal_kill" ] in
  let old = connect ~host_id:"host-old" ~features:[] in
  let other = connect ~host_id:"host-other" ~features:[ "terminal_kill" ] in
  (* The laptop's browser went away earlier (its shell lives on there); the
     old host's is still attached; the other host never ran one for it. *)
  let gone = Browser.open_ ~sw h ~host:"host-laptop" ~key ~cwd:"/x" in
  Terminal_channel.Fed.close gone.fed;
  let attached = Browser.open_ ~sw h ~host:"host-old" ~key ~cwd:"/x" in
  settle ();
  List.iter [ laptop; old; other ] ~f:Queue.clear;
  request
    h
    t
    h.client
    "delete_session"
    (`Object [ "path", `String (Session.path doomed) ]);
  settle ();
  List.iter
    [ "laptop", laptop; "old", old; "other", other ]
    ~f:(fun (name, sent) ->
      printf "%s:\n" name;
      print_terminal_events t sent);
  Browser.print attached;
  [%expect
    {|
    {"type":"response","id":"delete_session","ok":true,"result":{}}
    laptop:
    {"type":"event","event":"terminal_kill","host":"host-laptop","key":"<id>"}
    old:
    {"type":"event","event":"terminal_close","host":"host-old","term_id":"term-2"}
    other:
    relay finished: true
    |}]
;;
