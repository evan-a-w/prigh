open! Core
open! Import

let field json name =
  match json with
  | `Object fields -> List.Assoc.find fields ~equal:String.equal name
  | _ -> None
;;

let string_field json name =
  match field json name with
  | Some (`String s) -> Some s
  | _ -> None
;;

let int_field json name ~default =
  match field json name with
  | Some (`Number n) -> Option.value (Int.of_string_opt n) ~default
  | _ -> default
;;

module Reply = struct
  type t =
    | Output of
        { exec_id : string
        ; chunk : string
        }
    | Result of
        { exec_id : string
        ; result : Tool.Result.t
        }
    | Terminal_frame of
        { term_id : string
        ; frame : Terminal_channel.Frame.t
        }
    | Terminal_closed of { term_id : string }

  let fields = function
    | Output { exec_id; chunk } ->
      [ "exec_id", `String exec_id; "chunk", `String chunk ]
    | Result { exec_id; result } ->
      [ "exec_id", `String exec_id
      ; "text", `String result.text
      ; ("is_error", if result.is_error then `True else `False)
      ]
      @
      if List.is_empty result.images
      then []
      else [ "images", [%jsonaf_of: Image.t list] result.images ]
    | Terminal_frame { term_id; frame } ->
      ("term_id", `String term_id) :: Terminal_channel.Frame.to_fields frame
    | Terminal_closed { term_id } -> [ "term_id", `String term_id ]
  ;;

  let worker_type = function
    | Output _ -> "output"
    | Result _ -> "result"
    | Terminal_frame _ -> "terminal_frame"
    | Terminal_closed _ -> "terminal_closed"
  ;;

  let method_ = function
    | Output _ -> "tool_exec_output"
    | Result _ -> "tool_exec_result"
    | Terminal_frame _ -> "terminal_frame"
    | Terminal_closed _ -> "terminal_closed"
  ;;
end

let worker_kind = function
  | "tool_exec" -> Some "exec"
  | "tool_exec_cancel" -> Some "cancel"
  | "tool_exec_input" -> Some "input"
  | ("terminal_open" | "terminal_frame" | "terminal_close" | "terminal_kill") as
    kind -> Some kind
  | _ -> None
;;

(* The execs and terminal viewers of one frontend or connection. *)
module Worker = struct
  type t =
    { env : Env.t
    ; sw : Switch.t
    ; terminals : Terminals.t Lazy.t
    ; mcp : Mcp_hub.t
    ; computer : Computer_helper.t option
    ; default_cwd : string
    ; files : session_id:string option -> call_id:string option -> File_access.t
    ; send : Reply.t -> unit
    ; running : Cancellation.t String.Table.t
    ; inputs : Stdin_feed.t String.Table.t (** execs whose stdin stays open *)
    ; viewers : Terminal_channel.Fed.t String.Table.t
    }

  let create
        ~env
        ~sw
        ~terminals
        ~mcp
        ?computer
        ~default_cwd
        ?(files = fun ~session_id:_ ~call_id:_ -> File_access.local)
        ~send
        ()
    =
    { env
    ; sw
    ; terminals
    ; mcp
    ; computer
    ; default_cwd
    ; files
    ; send
    ; running = String.Table.create ()
    ; inputs = String.Table.create ()
    ; viewers = String.Table.create ()
    }
  ;;

  let exec t json =
    match string_field json "exec_id", string_field json "name" with
    | Some exec_id, Some name ->
      let arguments =
        Option.value (field json "arguments") ~default:(`Object [])
      in
      (* The backend's home is not ours: instructions, skills and MCP
         servers come from this machine's. *)
      let arguments =
        match arguments with
        | `Object fields when String.is_prefix name ~prefix:"$" ->
          `Object
            (List.filter fields ~f:(fun (key, _) ->
               not (String.equal key "home")))
        | arguments -> arguments
      in
      let cwd = Option.value (string_field json "cwd") ~default:t.default_cwd in
      let files =
        t.files
          ~session_id:(string_field json "session_id")
          ~call_id:(string_field json "call_id")
      in
      let cancel = Cancellation.create () in
      Hashtbl.set t.running ~key:exec_id ~data:cancel;
      let stdin =
        match field json "stdin" with
        | Some `True ->
          let feed = Stdin_feed.create () in
          Hashtbl.set t.inputs ~key:exec_id ~data:feed;
          Some feed
        | _ -> None
      in
      Guarded.fork ~sw:t.sw ~what:("tool " ^ name) (fun () ->
        let result =
          match
            Host_ops.execute
              ~mcp:(Some t.mcp)
              ?computer:t.computer
              ~env:t.env
              ?stdin
              ~files
              ~cancel
              ~on_output:(fun chunk -> t.send (Output { exec_id; chunk }))
              ~cwd
              ~name
              ~arguments
              ()
          with
          | result -> result
          | exception exn ->
            Tool.Result.error (sprintf "%s failed: %s" name (Exn.to_string exn))
        in
        Hashtbl.remove t.running exec_id;
        Hashtbl.remove t.inputs exec_id;
        Option.iter stdin ~f:Stdin_feed.finish;
        t.send (Result { exec_id; result }))
    | _ -> ()
  ;;

  let error_frame message : Terminal_channel.Frame.t =
    `Text
      (Json.to_string
         (`Object [ "type", `String "error"; "message", `String message ]))
  ;;

  let terminal_open t json =
    match
      ( string_field json "term_id"
      , string_field json "key"
      , string_field json "cwd" )
    with
    | Some term_id, Some key, Some cwd ->
      let fed =
        Terminal_channel.Fed.create ~send:(fun frame ->
          t.send (Terminal_frame { term_id; frame }))
      in
      let channel = Terminal_channel.Fed.channel fed in
      Hashtbl.set t.viewers ~key:term_id ~data:fed;
      Guarded.fork ~sw:t.sw ~what:"a terminal" (fun () ->
        (match
           Terminals.serve
             (Lazy.force t.terminals)
             ~key
             ~cwd
             ~cols:(int_field json "cols" ~default:80)
             ~rows:(int_field json "rows" ~default:24)
             channel
         with
         | () -> ()
         | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
         | exception exn ->
           Terminal_channel.send channel (error_frame (Exn.to_string exn)));
        (match Hashtbl.find t.viewers term_id with
         | Some current when phys_equal current fed ->
           Hashtbl.remove t.viewers term_id
         | Some _ | None -> ());
        if not (Terminal_channel.is_closed channel)
        then t.send (Terminal_closed { term_id }))
    | _ -> ()
  ;;

  let viewer t json =
    Option.bind (string_field json "term_id") ~f:(Hashtbl.find t.viewers)
  ;;

  let handle t ~kind json =
    match kind with
    | "exec" -> exec t json
    | "cancel" ->
      Option.iter (string_field json "exec_id") ~f:(fun exec_id ->
        Option.iter (Hashtbl.find t.running exec_id) ~f:Cancellation.cancel)
    | "input" ->
      Option.iter
        (Option.bind (string_field json "exec_id") ~f:(Hashtbl.find t.inputs))
        ~f:(fun feed ->
          ignore
            (Stdin_feed.write
               feed
               (Option.value (string_field json "data") ~default:"")
               ~close:
                 (match field json "close" with
                  | Some `True -> true
                  | _ -> false)
             : unit Or_error.t))
    | "terminal_open" -> terminal_open t json
    | "terminal_frame" ->
      Option.iter (viewer t json) ~f:(fun fed ->
        Result.iter (Terminal_channel.Frame.of_json json) ~f:(fun frame ->
          Terminal_channel.Fed.push fed frame))
    | "terminal_close" ->
      Option.iter (viewer t json) ~f:(fun fed ->
        Option.iter (string_field json "term_id") ~f:(Hashtbl.remove t.viewers);
        Terminal_channel.Fed.close fed)
    | "terminal_kill" ->
      if Lazy.is_val t.terminals
      then
        Option.iter (string_field json "key") ~f:(fun key ->
          Guarded.fork ~sw:t.sw ~what:"killing a terminal" (fun () ->
            Terminals.kill (Lazy.force t.terminals) ~key))
    | _ -> ()
  ;;

  let running t = Hashtbl.keys t.running

  (* Their sockets on the backend are gone with the connection. *)
  let close_viewers t =
    Hashtbl.iter t.viewers ~f:Terminal_channel.Fed.close;
    Hashtbl.clear t.viewers
  ;;

  let handle_event t json =
    Option.iter
      (Option.bind (string_field json "event") ~f:worker_kind)
      ~f:(fun kind -> handle t ~kind json)
  ;;

  let stop t =
    Hashtbl.iter t.running ~f:Cancellation.cancel;
    close_viewers t
  ;;
end

(* Where a connected tool host's replies go: the current connection, once
   its [hello] is answered. In between, results and output wait for the next
   one (the execs carry on meanwhile: the backend waits for a host that
   comes back with them, see [Rpc_server]), up to [max_held_output] bytes
   of output; terminal frames are dropped, their viewers are gone. *)
module Link = struct
  type t =
    { mutable send : (Reply.t -> unit) option
    ; held : Reply.t Queue.t
    ; mutable held_output : int
    }

  (* Large enough for a [Host_process.max_line] JSON-escaped frame so a
     reconnect does not drop a single line and break sequence numbers. *)
  let max_held_output = Host_process.max_line * 2
  let create () = { send = None; held = Queue.create (); held_output = 0 }

  let hold t (reply : Reply.t) =
    match reply with
    | Terminal_frame _ | Terminal_closed _ -> ()
    | Result _ -> Queue.enqueue t.held reply
    | Output { chunk; _ } ->
      if t.held_output + String.length chunk <= max_held_output
      then (
        t.held_output <- t.held_output + String.length chunk;
        Queue.enqueue t.held reply)
  ;;

  let send t reply =
    match t.send with
    | Some send -> send reply
    | None -> hold t reply
  ;;

  (* Executions whose results wait to be delivered. *)
  let finished t =
    Queue.to_list t.held
    |> List.filter_map ~f:(function
      | Reply.Result { exec_id; _ } -> Some exec_id
      | Output _ | Terminal_frame _ | Terminal_closed _ -> None)
  ;;

  let connect t send =
    let held = Queue.to_list t.held in
    Queue.clear t.held;
    t.held_output <- 0;
    t.send <- Some send;
    List.iter held ~f:send
  ;;

  let disconnect t = t.send <- None
end

(* Lines go out in order through one writer fiber; nothing is written once
   [close] was called. *)
module Outbox = struct
  type t =
    { lines : string option Eio.Stream.t
    ; mutable closed : bool
    }

  let create ~sw ?(on_error = ignore) ~write () =
    let t = { lines = Eio.Stream.create Int.max_value; closed = false } in
    Fiber.fork ~sw (fun () ->
      let rec loop () =
        match Eio.Stream.take t.lines with
        | None -> ()
        | Some line ->
          (match write line with
           | () -> loop ()
           | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
           | exception _ ->
             t.closed <- true;
             on_error ())
      in
      loop ());
    t
  ;;

  let send t json =
    if not t.closed then Eio.Stream.add t.lines (Some (Json.to_string json))
  ;;

  let close t =
    if not t.closed
    then (
      t.closed <- true;
      Eio.Stream.add t.lines None)
  ;;
end

let read_lines flow ~f =
  let reader = Eio.Buf_read.of_flow flow ~max_size:(64 * 1024 * 1024) in
  let rec loop () =
    match Eio.Buf_read.line reader with
    | exception (End_of_file | Eio.Io _) -> ()
    | exception Eio.Buf_read.Buffer_limit_exceeded ->
      eprintf "prigh tool-host: a line from the frontend is over 64 MiB\n%!"
    | line ->
      (match Json.parse line with
       | Error _ -> ()
       | Ok json ->
         Guarded.run ~what:"a request from the frontend" (fun () -> f json));
      loop ()
  in
  loop ()
;;

let run ~env ?terminals ?computer ~input ~output () =
  Switch.run
  @@ fun sw ->
  let owned = Option.is_none terminals in
  let terminals =
    Option.value terminals ~default:(lazy (Terminals.create ~env ~sw ()))
  in
  let mcp = Mcp_hub.create ~env ~sw () in
  let broken, set_broken = Promise.create () in
  let outbox =
    Outbox.create
      ~sw
      ~on_error:(fun () -> Promise.resolve set_broken ())
      ~write:(fun line -> Eio.Flow.copy_string (line ^ "\n") output)
      ()
  in
  let worker =
    Worker.create
      ~env
      ~sw
      ~terminals
      ~mcp
      ?computer
      ~default_cwd:(Core_unix.getcwd ())
      ~send:(fun reply ->
        Outbox.send
          outbox
          (`Object
              (("type", `String (Reply.worker_type reply)) :: Reply.fields reply)))
      ()
  in
  Fiber.first
    (fun () ->
       read_lines input ~f:(fun json ->
         Option.iter (string_field json "type") ~f:(fun kind ->
           Worker.handle worker ~kind json)))
    (fun () -> Promise.await broken);
  Worker.stop worker;
  if owned && Lazy.is_val terminals
  then Terminals.close_all (Lazy.force terminals);
  Mcp_hub.close mcp;
  Outbox.close outbox
;;

let features = [ "exec_input"; "terminal_kill"; "git_location" ]

(* One connection: [`Served] once [hello] succeeded, [`Refused] when the
   backend rejected the credentials, else why it did not. The [worker] and
   what it runs outlive it. *)
let serve_connection
      ~clock
      ~computer
      ~heartbeat:(interval, timeout)
      ~worker
      ~link
      ~log
      ~on_connect
      ~address
      ~token
      ~user
      ~host_id
      ~name
      ~cwd
      socket
  =
  Switch.run
  @@ fun sw ->
  let outbox =
    Outbox.create
      ~sw
      ~on_error:(fun () -> Backend_socket.close socket)
      ~write:(Backend_socket.write_line socket)
      ()
  in
  (* Requests by id until answered, with the replies they carry: those
     unanswered when the connection ends go again on the next one. *)
  let pending = Int.Table.create () in
  let next_id = ref 0 in
  let request (reply : Reply.t) =
    incr next_id;
    Hashtbl.set pending ~key:!next_id ~data:reply;
    Outbox.send
      outbox
      (`Object
          [ "id", `Number (Int.to_string !next_id)
          ; "method", `String (Reply.method_ reply)
          ; "params", `Object (Reply.fields reply)
          ])
  in
  Outbox.send
    outbox
    (`Object
        [ "id", `String "hello"
        ; "method", `String "hello"
        ; ( "params"
          , `Object
              (List.filter_opt
                 [ Option.map token ~f:(fun token -> "token", `String token)
                 ; Option.map user ~f:(fun user -> "user", `String user)
                 ; Some ("name", `String name)
                 ; Some ("cwd", `String cwd)
                 ; Option.map (Sys.getenv "HOME") ~f:(fun home ->
                     "home", `String home)
                 ; Some ("tools", `True)
                 ; Option.map computer ~f:(fun helper ->
                     ( "computer"
                     , Computer_info.to_json (Computer_helper.info helper) ))
                 ; Some ("host_id", `String host_id)
                 ; Some
                     ( "features"
                     , `Array
                         (List.map
                            (features
                             @ [ "heartbeat" ]
                             @ Option.value_map
                                 computer
                                 ~default:[]
                                 ~f:(fun _ -> [ Computer_info.feature ]))
                            ~f:(fun f -> `String f)) )
                 ; Some
                     ( "running_execs"
                     , `Array
                         (List.map
                            (Worker.running worker @ Link.finished link)
                            ~f:(fun id -> `String id)) )
                 ]) )
        ]);
  let outcome = ref (`Failed (sprintf "disconnected from %s" address)) in
  let rec loop () =
    match Backend_socket.read_line socket with
    | None ->
      (match !outcome with
       | `Served -> log (sprintf "disconnected from %s" address)
       | `Failed _ | `Refused _ -> ())
    | Some line ->
      let continue =
        match Json.parse line with
        | Error _ -> true
        | Ok json ->
          (match string_field json "type", field json "ok" with
           | Some "response", ok ->
             let error = Option.value (string_field json "error") ~default:"" in
             (match field json "id", ok with
              | Some (`String "hello"), Some `True ->
                outcome := `Served;
                Link.connect link request;
                on_connect ();
                log
                  (sprintf
                     "connected to %s as %s"
                     address
                     (Option.value
                        (Option.bind (field json "result") ~f:(fun r ->
                           string_field r "client_id"))
                        ~default:"?"));
                true
              | Some (`String "hello"), _ ->
                outcome
                := if String.is_prefix error ~prefix:"unauthorised"
                   then `Refused error
                   else `Failed ("hello failed: " ^ error);
                false
              | Some (`Number id), ok ->
                let reply =
                  Option.bind
                    (Int.of_string_opt id)
                    ~f:(Hashtbl.find_and_remove pending)
                in
                (match ok with
                 | Some `True -> ()
                 | _ ->
                   log
                     (sprintf
                        "%s failed: %s"
                        (Option.value_map
                           reply
                           ~default:"request"
                           ~f:Reply.method_)
                        error));
                true
              | _ -> true)
           | Some "event", _ ->
             Option.iter
               (Option.bind (string_field json "event") ~f:worker_kind)
               ~f:(fun kind ->
                 Guarded.run ~what:"a request from the backend" (fun () ->
                   Worker.handle worker ~kind json));
             true
           | _ -> true)
      in
      if continue then loop ()
  in
  let watch () =
    Backend_socket.heartbeat
      socket
      ~clock
      ~log
      ~interval
      ~timeout
      ~on_silent:(fun seconds ->
        let message =
          sprintf
            "no reply from %s for %gs: giving up on the connection"
            address
            seconds
        in
        match !outcome with
        | `Served -> log message
        | `Failed _ | `Refused _ -> outcome := `Failed message)
      ()
  in
  Exn.protect
    ~f:(fun () -> Fiber.first loop watch)
    ~finally:(fun () ->
      Link.disconnect link;
      Hashtbl.to_alist pending
      |> List.sort ~compare:(fun (a, _) (b, _) -> Int.compare a b)
      |> List.iter ~f:(fun (_, reply) -> Link.hold link reply);
      Worker.close_viewers worker;
      Outbox.close outbox);
  !outcome
;;

let connect
      ~env
      ?terminals
      ?(log = fun line -> eprintf "prigh tool-host: %s\n%!" line)
      ?(initial_backoff = Time_ns.Span.of_sec 0.5)
      ?(max_backoff = Time_ns.Span.of_sec 10.)
      ?(heartbeat_interval = 10.)
      ?(heartbeat_timeout = 30.)
      ?(on_connect = fun () -> ())
      ?computer
      ?signin
      ~backend
      ~token
      ?user
      ?(host_id = Host_id.generate ())
      ~name
      ~cwd
      ()
  =
  Switch.run
  @@ fun sw ->
  let owned = Option.is_none terminals in
  let terminals =
    Option.value terminals ~default:(lazy (Terminals.create ~env ~sw ()))
  in
  let mcp = Mcp_hub.create ~env ~sw () in
  let link = Link.create () in
  let worker =
    Worker.create
      ~env
      ~sw
      ~terminals
      ~mcp
      ?computer
      ~default_cwd:cwd
      ~send:(Link.send link)
      ()
  in
  let address = Backend_address.to_string backend in
  let backend = ref backend in
  let browser_login = Option.is_none token && not !backend.lines in
  let token = ref token in
  let user = ref user in
  let asked = ref false in
  (* A failed sign-in is not started again on its own (each one would print
     a new address, or open another tab): the connection is retried. *)
  let signin_failed = ref false in
  let attempt () =
    Switch.run (fun sw ->
      let socket = Backend_socket.connect ~env ~sw !backend in
      Exn.protect
        ~finally:(fun () -> Backend_socket.close socket)
        ~f:(fun () ->
          serve_connection
            ~computer
            ~clock:(Eio.Stdenv.mono_clock env)
            ~heartbeat:(heartbeat_interval, heartbeat_timeout)
            ~worker
            ~link
            ~log
            ~on_connect
            ~address
            ~token:!token
            ~user:!user
            ~host_id
            ~name
            ~cwd
            socket))
  in
  let rec loop backoff =
    let retry backoff =
      let backoff = Time_ns.Span.min max_backoff backoff in
      log (sprintf "retrying within %s" (Time_ns.Span.to_string_hum backoff));
      let delay = Time_ns.Span.to_sec backoff *. (0.5 +. Random.float 0.5) in
      Eio.Time.Mono.sleep (Eio.Stdenv.mono_clock env) delay;
      loop (Time_ns.Span.min max_backoff (Time_ns.Span.scale backoff 2.))
    in
    let stop error =
      Worker.stop worker;
      if owned && Lazy.is_val terminals
      then Terminals.close_all (Lazy.force terminals);
      Mcp_hub.close mcp;
      Error.createf "%s refused the login: %s" address error
    in
    match attempt () with
    | `Served ->
      asked := false;
      retry initial_backoff
    | `Refused _ when browser_login && (not !asked) && Option.is_some signin ->
      asked := true;
      (match
         (Option.value_exn signin) ~why:"account sign-in required" !backend
       with
       | Ok (grant : Browser_signin.Grant.t)
         when Option.is_some grant.token
              && Option.for_all !user ~f:(fun u ->
                Option.equal String.equal (Some u) grant.user) ->
         backend
         := Backend_address.with_proxy_cookie !backend (Some grant.proxy_cookie);
         token := grant.token;
         user := grant.user;
         loop initial_backoff
       | Ok _ -> stop "sign in with the same account as this tool host"
       | Error message -> stop message)
    | `Refused error -> stop error
    | `Failed message ->
      log message;
      retry backoff
    | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
    | exception Backend_address.Signin_required why
      when Option.is_some signin && not !signin_failed ->
      (match (Option.value_exn signin) ~why !backend with
       | Ok (grant : Browser_signin.Grant.t) ->
         log "signed in through the browser: connecting";
         backend
         := Backend_address.with_proxy_cookie !backend (Some grant.proxy_cookie);
         if Option.is_none !token
         then (
           token := grant.token;
           user := grant.user);
         loop initial_backoff
       | Error error ->
         signin_failed := true;
         log
           (sprintf
              "not signed in: %s (not asking again: sign in with `prigh \
               browser-signin -connect %s`, then restart the tool host)"
              error
              (Backend_address.web_url !backend));
         retry max_backoff)
    | exception exn ->
      log
        (sprintf
           "cannot connect to %s: %s"
           address
           (match exn with
            | Failure message
            | Backend_address.Not_upgraded message
            | Backend_address.Signin_required message -> message
            | exn -> Net_error.to_string_hum exn));
      retry backoff
  in
  loop initial_backoff
;;
