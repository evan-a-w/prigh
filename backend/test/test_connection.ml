open! Core
open! Prigh
open Tool_test_helpers
module Reply = Faux_provider.Reply
module Json = Jsonaf
module Fiber = Eio.Fiber

(* How connections hold up when their peers do not: a peer that stops
   reading, a write that fails, a connection that closes with requests in
   flight, the same page connecting again, a socket gone quiet. *)

let make_server t ~sw ~provider =
  let login =
    Login_manager.create
      ~env:t.env
      ~sw
      ~getenv:(fun _ -> None)
      ~store:(Auth_store.create ~path:(Filename.concat t.dir "auth.json"))
      ()
  in
  let sessions_dir = Filename.concat t.dir "sessions" in
  let new_agent ?session ~cwd () =
    Agent.create
      ~env:t.env
      ~sw
      ~provider
      ~tools:Tools.all
      ~sessions_dir
      ~home:t.dir
      ?session
      ~cwd
      ()
  in
  Rpc_server.create ~env:t.env ~sw ~login ~sessions_dir ~cwd:t.dir ~new_agent ()
;;

let sleep t seconds = Eio.Time.sleep (Eio.Stdenv.clock t.env) seconds

(* A connection fed from the test, serving in its own fiber. *)
module Conn = struct
  type t =
    { input : string option Eio.Stream.t
    ; responses : Json.t Queue.t
    ; events : Json.t Queue.t
    ; mutable ended : bool
    }

  let start
        ?finish_requests
        ?(write : [ `Record | `Never | `Fail | `After of unit Eio.Promise.t ] =
          `Record)
        server
        ~sw
    =
    let c =
      { input = Eio.Stream.create 20_000
      ; responses = Queue.create ()
      ; events = Queue.create ()
      ; ended = false
      }
    in
    Fiber.fork ~sw (fun () ->
      ignore
        (Rpc_server.serve_lines
           ?finish_requests
           server
           ~read_line:(fun () -> Eio.Stream.take c.input)
           ~write_line:(fun line ->
             let record () =
               let json = Json.of_string line in
               match Json.member "type" json with
               | Some (`String "response") -> Queue.enqueue c.responses json
               | _ -> Queue.enqueue c.events json
             in
             match write with
             | `Record -> record ()
             | `After ready ->
               Eio.Promise.await ready;
               record ()
             | `Never -> Fiber.await_cancel ()
             | `Fail -> failwith "connection reset by peer")
         : (Json.t * string) option);
      c.ended <- true);
    c
  ;;

  let send c line = Eio.Stream.add c.input (Some line)
  let close c = Eio.Stream.add c.input None

  let rec response t c id =
    match
      Queue.find c.responses ~f:(fun r ->
        String.equal
          (Json.to_string (Option.value (Json.member "id" r) ~default:`Null))
          (Json.to_string id))
    with
    | Some r -> r
    | None ->
      sleep t 0.01;
      response t c id
  ;;

  let ok t c id =
    let r = response t c (`Number (Int.to_string id)) in
    match Json.member "ok" r with
    | Some `True -> "ok"
    | _ ->
      Option.value_map (Json.member "error" r) ~default:"?" ~f:Json.to_string
  ;;
end

let session_id_of t (c : Conn.t) id =
  match
    Json.member "result" (Conn.response t c (`Number (Int.to_string id)))
  with
  | Some result ->
    (match
       Option.bind (Json.member "state" result) ~f:(Json.member "session_id")
     with
     | Some (`String id) -> id
     | _ -> failwith "no session id")
  | None -> failwith "no result"
;;

let rec wait_until t f =
  if not (f ())
  then (
    sleep t 0.01;
    wait_until t f)
;;

let many_deltas n =
  { Reply.events = List.init n ~f:(fun _ -> Assistant_event.Text_delta "x")
  ; stop_reason = End_turn
  ; usage = Usage.zero
  }
;;

(* A frontend that reads slower than the model writes (a slow link, a busy
   machine) while a long reply streams. The updates waiting for it merge, so
   it is not dropped for being behind, and it ends up with the whole
   message: as deltas covering every piece once, or (a frontend that does
   not take deltas) with each update carrying the whole message so far. *)
let slow_peer_keeps_up ~takes_deltas =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let deltas =
    List.init 12_000 ~f:(fun i ->
      if i < 2_000
      then Assistant_event.Thinking_delta "t"
      else Assistant_event.Text_delta (Int.to_string (i % 10)))
  in
  let server =
    make_server
      t
      ~sw
      ~provider:
        (Faux_provider.create
           [ { Reply.events = deltas
             ; stop_reason = End_turn
             ; usage = Usage.zero
             }
           ])
  in
  let watcher = Conn.start server ~sw in
  Conn.send watcher {|{"id": 1, "method": "hello", "params": {}}|};
  let session = session_id_of t watcher 1 in
  let ready, set_ready = Eio.Promise.create () in
  let slow = Conn.start server ~sw ~write:(`After ready) in
  Conn.send
    slow
    (sprintf
       {|{"id": 1, "method": "hello", "params": {"session": "%s"%s}}|}
       session
       (if takes_deltas then {|, "features": ["stream_deltas"]|} else ""));
  Conn.send watcher {|{"id": 2, "method": "prompt", "params": {"text": "go"}}|};
  print_endline (Conn.ok t watcher 2);
  let rec wait_for_the_run id =
    Conn.send watcher (sprintf {|{"id": %d, "method": "get_state"}|} id);
    match
      Option.bind
        (Json.member
           "result"
           (Conn.response t watcher (`Number (Int.to_string id))))
        ~f:(Json.member "running")
    with
    | Some `False -> ()
    | _ ->
      sleep t 0.05;
      wait_for_the_run (id + 1)
  in
  wait_for_the_run 100;
  Eio.Promise.resolve set_ready ();
  Conn.send slow {|{"id": 2, "method": "ping"}|};
  wait_until t (fun () ->
    slow.ended
    || Queue.exists slow.responses ~f:(fun r ->
      match Json.member "id" r with
      | Some (`Number "2") -> true
      | _ -> false));
  let member path json =
    List.fold path ~init:(Some json) ~f:(fun json key ->
      Option.bind json ~f:(Json.member key))
  in
  let string path json =
    match member path json with
    | Some (`String s) -> s
    | _ -> ""
  in
  let updates =
    Queue.to_list slow.events
    |> List.filter ~f:(fun e ->
      String.equal (string [ "event" ] e) "message_update")
  in
  let joined kind =
    List.filter_map updates ~f:(fun e ->
      Option.some_if
        (String.equal (string [ "delta"; "type" ] e) kind)
        (string [ "delta"; "text" ] e))
    |> String.concat
  in
  let text = joined "text_delta" in
  let thinking = joined "thinking_delta" in
  let last_partial =
    match List.last updates with
    | Some e -> Option.map (member [ "partial" ] e) ~f:Json.to_string
    | None -> None
  in
  let number key e =
    match member [ key ] e with
    | Some (`Number n) -> Some (Int.of_string n)
    | _ -> None
  in
  let pieces =
    List.map updates ~f:(fun e ->
      let seq = Option.value_exn (number "seq" e) in
      Option.value (number "from" e) ~default:seq, seq)
  in
  let final =
    Queue.to_list slow.events
    |> List.find_map ~f:(fun e ->
      if
        String.equal (string [ "event" ] e) "message_end"
        && String.equal (string [ "message"; "role" ] e) "assistant"
      then member [ "message"; "content" ] e
      else None)
  in
  print_s
    [%message
      ""
        ~ended:(slow.ended : bool)
        ~updates:(List.length updates : int)
        ~text_length:(String.length text : int)
        ~text_is_the_reply:
          (String.equal
             text
             (String.concat
                (List.init 10_000 ~f:(fun i -> Int.to_string ((i + 2_000) % 10))))
           : bool)
        ~thinking_length:(String.length thinking : int)
        ~last_partial_has_the_whole_text:
          (Option.map last_partial ~f:(String.is_substring ~substring:text)
           : bool option)
        (pieces : (int * int) list)
        ~final_content:
          (Option.map final ~f:Json.to_string |> Option.map ~f:String.length
           : int option)];
  Conn.close watcher;
  Conn.close slow;
  Rpc_server.shutdown server
;;

let%expect_test "a peer joining mid-stream, or asking, gets the whole message" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let events = ref 0 in
  let pauses = Queue.create () in
  let pause_after = [ 3; 6 ] in
  let delay_between_events () =
    incr events;
    if List.mem pause_after !events ~equal:Int.equal
    then (
      let resume, set_resume = Eio.Promise.create () in
      Queue.enqueue pauses set_resume;
      Eio.Promise.await resume)
    else Fiber.yield ()
  in
  let reply =
    { Reply.events =
        List.init 9 ~f:(fun i -> Assistant_event.Text_delta (Int.to_string i))
    ; stop_reason = End_turn
    ; usage = Usage.zero
    }
  in
  let server =
    make_server
      t
      ~sw
      ~provider:(Faux_provider.create ~delay_between_events [ reply ])
  in
  let hello ?session c =
    Conn.send
      c
      (sprintf
         {|{"id": 1, "method": "hello", "params": {%s"features": ["stream_deltas"]}}|}
         (Option.value_map
            session
            ~default:""
            ~f:(sprintf {|"session": "%s", |})))
  in
  let watcher = Conn.start server ~sw in
  hello watcher;
  let session = session_id_of t watcher 1 in
  Conn.send watcher {|{"id": 2, "method": "prompt", "params": {"text": "go"}}|};
  print_endline (Conn.ok t watcher 2);
  let resume () = Eio.Promise.resolve (Queue.dequeue_exn pauses) () in
  wait_until t (fun () -> Queue.length pauses = 1);
  let joiner = Conn.start server ~sw in
  hello joiner ~session;
  print_endline (Conn.ok t joiner 1);
  resume ();
  wait_until t (fun () -> Queue.length pauses = 1);
  Conn.send joiner {|{"id": 2, "method": "resync"}|};
  print_endline (Conn.ok t joiner 2);
  resume ();
  let member path json =
    List.fold path ~init:(Some json) ~f:(fun json key ->
      Option.bind json ~f:(Json.member key))
  in
  let ended (c : Conn.t) =
    Queue.exists c.events ~f:(fun e ->
      match member [ "event" ] e, member [ "message"; "role" ] e with
      | Some (`String "message_end"), Some (`String "assistant") -> true
      | _ -> false)
  in
  wait_until t (fun () -> ended watcher && ended joiner);
  let show name (c : Conn.t) =
    Queue.iter c.events ~f:(fun e ->
      match member [ "event" ] e with
      | Some (`String "message_update") ->
        let field key =
          Option.value_map (member [ key ] e) ~default:"-" ~f:Json.to_string
        in
        let partial =
          Option.value_map
            (member [ "partial"; "content" ] e)
            ~default:""
            ~f:(fun c -> " partial " ^ Json.to_string c)
        in
        printf
          "%s: seq %s from %s delta %s%s\n"
          name
          (field "seq")
          (field "from")
          (Option.value_map
             (member [ "delta"; "text" ] e)
             ~default:""
             ~f:Json.to_string)
          partial
      | _ -> ())
  in
  show "watcher" watcher;
  show "joiner" joiner;
  Conn.close watcher;
  Conn.close joiner;
  Rpc_server.shutdown server;
  [%expect
    {|
    ok
    ok
    ok
    watcher: seq 1 from - delta "0"
    watcher: seq 2 from - delta "1"
    watcher: seq 3 from - delta "2"
    watcher: seq 4 from - delta "3"
    watcher: seq 5 from - delta "4"
    watcher: seq 6 from - delta "5"
    watcher: seq 7 from - delta "6"
    watcher: seq 8 from - delta "7"
    watcher: seq 9 from - delta "8"
    joiner: seq 3 from - delta "2" partial [{"type":"text","text":"012"}]
    joiner: seq 4 from - delta "3"
    joiner: seq 5 from - delta "4"
    joiner: seq 6 from - delta "5" partial [{"type":"text","text":"012345"}]
    joiner: seq 7 from - delta "6"
    joiner: seq 8 from - delta "7"
    joiner: seq 9 from - delta "8"
    |}]
;;

(* A laptop that went to sleep, a phone gone from the network behind a proxy
   that keeps the socket open: nothing it is sent is taken. The session it
   watched keeps running, and so do the others, and the connection ends once
   it is hopelessly behind. *)

let%expect_test "a failed write ends the connection" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let server = make_server t ~sw ~provider:(Faux_provider.create []) in
  let broken = Conn.start server ~sw ~write:`Fail in
  Conn.send broken {|{"id": 1, "method": "ping"}|};
  (* Its reader still waits for input: the failed write alone ends it. *)
  wait_until t (fun () -> broken.ended);
  print_endline "ended";
  let other = Conn.start server ~sw in
  Conn.send other {|{"id": 1, "method": "ping"}|};
  print_endline (Conn.ok t other 1);
  Conn.close other;
  [%expect
    {|
    prigh: closing the connection of client-1: cannot write: (Failure "connection reset by peer")
    ended
    ok
    |}]
;;

let%expect_test "a closed connection's requests are cancelled; stdio's finish" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let server = make_server t ~sw ~provider:(Faux_provider.create []) in
  let started = Time_float.now () in
  let gone = Conn.start server ~sw in
  Conn.send
    gone
    {|{"id": 1, "method": "shell", "params": {"command": "touch started; sleep 30"}}|};
  Eio.Time.with_timeout_exn (Eio.Stdenv.clock t.env) 5. (fun () ->
    wait_until t (fun () ->
      Sys_unix.file_exists_exn (Filename.concat t.dir "started")));
  Conn.close gone;
  wait_until t (fun () -> gone.ended);
  printf
    "ended without waiting for the command: %b\n"
    Time_float.(Span.( < ) (diff (now ()) started) (Span.of_sec 10.));
  let stdio = Conn.start server ~sw ~finish_requests:true in
  Conn.send
    stdio
    {|{"id": 1, "method": "shell", "params": {"command": "echo done"}}|};
  Conn.close stdio;
  wait_until t (fun () -> stdio.ended);
  print_endline (Conn.ok t stdio 1);
  [%expect
    {|
    ended without waiting for the command: true
    ok
    |}]
;;

let%expect_test "a newer connection from the same page takes over" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let server = make_server t ~sw ~provider:(Faux_provider.create []) in
  let first = Conn.start server ~sw in
  Conn.send first {|{"id": 1, "method": "hello", "params": {"tab": "page-1"}}|};
  print_endline (Conn.ok t first 1);
  let elsewhere = Conn.start server ~sw in
  Conn.send
    elsewhere
    {|{"id": 1, "method": "hello", "params": {"tab": "page-2"}}|};
  print_endline (Conn.ok t elsewhere 1);
  let second = Conn.start server ~sw in
  Conn.send second {|{"id": 1, "method": "hello", "params": {"tab": "page-1"}}|};
  print_endline (Conn.ok t second 1);
  wait_until t (fun () -> first.ended);
  printf
    "first ended: %b, second ended: %b, other page ended: %b\n"
    first.ended
    second.ended
    elsewhere.ended;
  Conn.close second;
  Conn.close elsewhere;
  [%expect
    {|
    ok
    ok
    prigh: closing the connection of client-1: a newer connection from the same page took over
    ok
    first ended: true, second ended: false, other page ended: false
    |}]
;;

(* Two pages opening the same saved session at once (its file is parsed
   yielding to other fibers) end up in the same live session. *)
let%expect_test "opening a saved session twice at once loads it once" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let server = make_server t ~sw ~provider:(Faux_provider.create []) in
  let session =
    Session.create ~dir:(Filename.concat t.dir "sessions") ~cwd:t.dir ()
  in
  ignore (Session.append_message session (Message.user "hi") : Session.Entry.t);
  let open_it () =
    let c = Conn.start server ~sw in
    Conn.send
      c
      (sprintf
         {|{"id": 1, "method": "hello", "params": {"session": "%s"}}|}
         (Session.id session));
    c
  in
  let a = open_it () in
  let b = open_it () in
  print_endline (Conn.ok t a 1);
  print_endline (Conn.ok t b 1);
  Conn.send a {|{"id": 2, "method": "list_sessions"}|};
  (match Json.member "result" (Conn.response t a (`Number "2")) with
   | Some (`Array [ listed ]) ->
     print_endline
       (Json.to_string
          (`Object
              [ "live", Option.value (Json.member "live" listed) ~default:`Null
              ; ( "clients"
                , Option.value (Json.member "clients" listed) ~default:`Null )
              ]))
   | _ -> print_endline "unexpected list");
  Conn.close a;
  Conn.close b;
  [%expect
    {|
    ok
    ok
    {"live":true,"clients":2}
    |}]
;;

(* The file of a live session grows with every message: listing sums it up
   from memory rather than parsing it again. *)
let%expect_test "listing sums up live sessions from memory" =
  with_sandbox
  @@ fun t ->
  let dir = Filename.concat t.dir "sessions" in
  let live = Session.create ~dir ~cwd:t.dir () in
  let saved = Session.create ~dir ~cwd:t.dir () in
  List.iter [ live; saved ] ~f:(fun s ->
    ignore (Session.append_message s (Message.user "hi") : Session.Entry.t));
  let list () =
    Session.list_with
      ~yield:ignore
      ~live:(fun path ->
        Option.some_if (String.equal path (Session.path live)) live)
      ~load:(fun path ->
        printf
          "parsed the %s one\n"
          (if String.equal path (Session.path saved) then "saved" else "live");
        Session.load path)
      ~dir
    |> List.map ~f:(fun (s : Session.Summary.t) -> s.message_count)
    |> List.sort ~compare:Int.compare
  in
  print_s [%sexp (list () : int list)];
  ignore (Session.append_message live (Message.user "again") : Session.Entry.t);
  print_s [%sexp (list () : int list)];
  [%expect
    {|
    parsed the saved one
    (1 1)
    (1 2)
    |}]
;;

(* Over a socket pair: the server's end of a WebSocket with a keepalive, the
   other end a peer that answers pings (by reading), or not. *)
let keepalive_with ~peer =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let server_end, peer_end = Eio_unix.Net.socketpair_stream ~sw () in
  let ws =
    Websocket.create
      ~reader:(Eio.Buf_read.of_flow server_end ~max_size:(64 * 1024 * 1024))
      ~flow:server_end
      ()
  in
  let shut = ref false in
  let outcome =
    Fiber.first
      (fun () ->
         Websocket.keepalive
           ws
           ~clock:(Eio.Stdenv.mono_clock t.env)
           ~shutdown:(fun () ->
             shut := true;
             Eio.Flow.shutdown server_end `All)
           ~interval:0.05
           ~timeout:0.3
           ~write_timeout:0.5
           ();
         "the peer looked gone")
      (fun () ->
         Fiber.first
           (fun () -> Eio.Time.sleep (Eio.Stdenv.clock t.env) 1.5)
           (fun () ->
              Fiber.both
                (fun () -> peer ws peer_end)
                (* The server reads, as its connection does. *)
                (fun () -> ignore (Websocket.read ws : _ option));
              Fiber.await_cancel ());
         "still open")
  in
  printf "%s (shut down: %b)\n" outcome !shut
;;

let%expect_test "a silent WebSocket peer is dropped" =
  keepalive_with ~peer:(fun _ _ -> Fiber.await_cancel ());
  [%expect {| the peer looked gone (shut down: true) |}]
;;

let blocking_sink ~on_write =
  let module S = struct
    type t = unit -> unit

    let single_write f _ =
      f ();
      0
    ;;

    let copy f ~src:_ = f ()
  end
  in
  Eio.Resource.T (on_write, Eio.Flow.Pi.sink (module S))
;;

let%expect_test "Websocket.write re-raises Eio.Cancel.Cancelled" =
  with_sandbox
  @@ fun _ ->
  let write_started, resolve_started = Eio.Promise.create () in
  let flow =
    blocking_sink ~on_write:(fun () ->
      Eio.Promise.resolve resolve_started ();
      Fiber.await_cancel ())
  in
  let ws = Websocket.create ~reader:(Eio.Buf_read.of_string "") ~flow () in
  let saw_cancelled = ref false in
  Fiber.first
    (fun () ->
       try Websocket.send_text ws "hello" with
       | Eio.Cancel.Cancelled _ as exn ->
         saw_cancelled := true;
         raise exn)
    (fun () -> Eio.Promise.await write_started);
  printf "cancelled: %b; closed: %b\n" !saw_cancelled (Websocket.is_closed ws);
  [%expect {| cancelled: true; closed: true |}]
;;

let%expect_test
    "keepalive drops a peer within timeout even when a write is blocked"
  =
  with_sandbox
  @@ fun _ ->
  let clock = Eio_mock.Clock.Mono.make () in
  let write_started, resolve_started = Eio.Promise.create () in
  let flow =
    blocking_sink ~on_write:(fun () ->
      Eio.Promise.resolve resolve_started ();
      Fiber.await_cancel ())
  in
  let ws = Websocket.create ~reader:(Eio.Buf_read.of_string "") ~flow () in
  let shut = ref false in
  let elapsed_ticks = ref 0 in
  Fiber.first
    (fun () ->
       Websocket.keepalive
         ws
         ~clock
         ~shutdown:(fun () -> shut := true)
         ~interval:15.
         ~timeout:45.
         ~write_timeout:300.
         ())
    (fun () ->
       Fiber.both
         (fun () -> Websocket.send_text ws "stalled")
         (fun () ->
            Eio.Promise.await write_started;
            while not !shut do
              for _ = 1 to 5 do
                Eio.Fiber.yield ()
              done;
              if Eio_mock.Clock.Mono.try_advance clock then incr elapsed_ticks
            done;
            Fiber.await_cancel ()));
  printf
    "shut: %b; closed: %b; under_write_timeout: %b\n"
    !shut
    (Websocket.is_closed ws)
    (!elapsed_ticks < 20);
  [%expect
    {|
    +mock time is now 5
    +mock time is now 10
    +mock time is now 15
    +mock time is now 20
    +mock time is now 25
    +mock time is now 30
    +mock time is now 35
    +mock time is now 40
    +mock time is now 45
    +mock time is now 50
    shut: true; closed: true; under_write_timeout: true
    |}]
;;

let mono_s s = Mtime.of_uint64_ns Int64.(of_int s * 1_000_000_000L)

let%expect_test "keepalive grants bounded ping grace after a stall and drops if still silent"
  =
  let run_stall ~peer_replies =
    with_sandbox
    @@ fun _ ->
    Eio.Switch.run
    @@ fun sw ->
    let clock = Eio_mock.Clock.Mono.make () in
    let server_end, peer_end = Eio_unix.Net.socketpair_stream ~sw () in
    let ws =
      Websocket.create
        ~reader:(Eio.Buf_read.of_flow server_end ~max_size:(64 * 1024 * 1024))
        ~flow:server_end
        ()
    in
    let peer_ws =
      Websocket.create
        ~role:`Client
        ~reader:(Eio.Buf_read.of_flow peer_end ~max_size:(64 * 1024 * 1024))
        ~flow:peer_end
        ()
    in
    let shut = ref false in
    let yield_n () =
      for _ = 1 to 10 do
        Eio.Fiber.yield ()
      done
    in
    let server_heard_marker, resolve_server_heard_marker =
      Eio.Promise.create ()
    in
    Fiber.fork_daemon ~sw (fun () ->
      let rec loop () =
        match Websocket.read ws with
        | None -> ()
        | Some (`Text "pong-marker") ->
          if not (Eio.Promise.is_resolved server_heard_marker)
          then Eio.Promise.resolve resolve_server_heard_marker ();
          loop ()
        | Some _ -> loop ()
      in
      loop ();
      `Stop_daemon);
    Fiber.fork_daemon ~sw (fun () ->
      Websocket.keepalive
        ws
        ~clock
        ~shutdown:(fun () ->
          shut := true;
          Eio.Flow.shutdown server_end `All)
        ~interval:15.
        ~timeout:45.
        ~write_timeout:300.
        ();
      `Stop_daemon);
    yield_n ();
    (* Simulate a 50s stall: watch wakes late past timeout (45s), so bounded
       grace (15s) is granted and a fresh Ping is sent. *)
    Eio_mock.Clock.Mono.set_time clock (mono_s 50);
    yield_n ();
    let after_stall = !shut in
    if peer_replies
    then (
      (* Peer reads the grace Ping (automatically answering Pong) and sends a
         marker frame so we wait deterministically for server [heard_seq] to
         advance before advancing the clock. *)
      Fiber.fork_daemon ~sw (fun () ->
        ignore (Websocket.read peer_ws : _ option);
        `Stop_daemon);
      Websocket.send_text peer_ws "pong-marker";
      Eio.Promise.await server_heard_marker;
      Eio_mock.Clock.Mono.set_time clock (mono_s 70);
      yield_n ())
    else (
      (* Still inside grace at 60s; dropped once grace (65s) expires at 70s. *)
      Eio_mock.Clock.Mono.set_time clock (mono_s 60);
      yield_n ();
      let mid_grace = !shut in
      Eio_mock.Clock.Mono.set_time clock (mono_s 70);
      yield_n ();
      printf
        "silent: after_stall=%b mid_grace=%b after_grace=%b closed=%b\n"
        after_stall
        mid_grace
        !shut
        (Websocket.is_closed ws));
    if peer_replies
    then
      printf
        "replied: after_stall=%b after_pong=%b closed=%b\n"
        after_stall
        !shut
        (Websocket.is_closed ws)
  in
  run_stall ~peer_replies:true;
  run_stall ~peer_replies:false;
  [%expect {|
    +mock time is now 50
    +mock time is now 70
    +mock time is now 50
    +mock time is now 60
    +mock time is now 70
    replied: after_stall=false after_pong=false closed=false
    silent: after_stall=false mid_grace=false after_grace=true closed=true
    |}]
;;

let%expect_test "an outbox writes in order, and what waits when it finishes" =
  with_sandbox
  @@ fun _ ->
  let outbox = Outbox.create ~max_lines:3 () in
  List.iter [ "a"; "b" ] ~f:(Outbox.send outbox);
  Outbox.finish outbox;
  Outbox.send outbox "after finish";
  Outbox.run outbox ~write:print_endline;
  let full = Outbox.create ~max_lines:3 () in
  List.iter [ "1"; "2"; "3"; "4"; "5" ] ~f:(Outbox.send full);
  printf
    "%s; waiting: %d\n"
    (Option.value (Eio.Promise.peek (Outbox.failed full)) ~default:"not failed")
    (Outbox.waiting full);
  Outbox.run full ~write:print_endline;
  [%expect
    {|
    a
    b
    the peer is not reading what is sent to it (4 messages waiting); waiting: 0
    |}]
;;

let%expect_test
    "a deferred event render failure stops the drain like a failed write"
  =
  let outbox = Outbox.create () in
  let _late =
    Outbox.send_late outbox ~bytes:1 (fun () -> failwith "bad event")
  in
  Outbox.send outbox "not delivered";
  Outbox.finish outbox;
  Outbox.run outbox ~write:print_endline;
  printf
    "failed=%b waiting=%d bytes=%d\n"
    (Option.is_some (Eio.Promise.peek (Outbox.failed outbox)))
    (Outbox.waiting outbox)
    (Outbox.bytes outbox);
  [%expect {| failed=true waiting=0 bytes=0 |}]
;;

let%expect_test "outbox enforces max_bytes on Rendered_late entries" =
  with_sandbox
  @@ fun _ ->
  let outbox = Outbox.create ~max_lines:10 ~max_bytes:100 () in
  let late = Outbox.send_late outbox ~bytes:40 (fun () -> "payload") in
  printf
    "initial: waiting=%d bytes=%d\n"
    (Outbox.waiting outbox)
    (Outbox.bytes outbox);
  Outbox.resize_late outbox late ~bytes:90;
  printf
    "resized: waiting=%d bytes=%d\n"
    (Outbox.waiting outbox)
    (Outbox.bytes outbox);
  Outbox.finish outbox;
  Outbox.run outbox ~write:ignore;
  printf
    "drained: waiting=%d bytes=%d\n"
    (Outbox.waiting outbox)
    (Outbox.bytes outbox);
  let capped = Outbox.create ~max_lines:10 ~max_bytes:100 () in
  let late2 = Outbox.send_late capped ~bytes:40 (fun () -> "never") in
  Outbox.resize_late capped late2 ~bytes:101;
  printf
    "capped: %s; waiting=%d bytes=%d\n"
    (Option.value
       (Eio.Promise.peek (Outbox.failed capped))
       ~default:"not failed")
    (Outbox.waiting capped)
    (Outbox.bytes capped);
  [%expect
    {|
    initial: waiting=1 bytes=40
    resized: waiting=1 bytes=90
    drained: waiting=0 bytes=0
    capped: the peer is not reading what is sent to it (101 bytes waiting); waiting=0 bytes=0
    |}]
;;
