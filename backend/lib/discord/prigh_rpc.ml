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

let bool_field json name =
  match field json name with
  | Some `True -> Some true
  | Some `False -> Some false
  | _ -> None
;;

let int_field json name =
  match field json name with
  | Some (`Number s) -> Int.of_string_opt s
  | _ -> None
;;

module State = struct
  type t =
    { session_id : string
    ; session_path : string
    ; model_key : string
    ; model_name : string
    ; thinking : string
    ; engine : string
    ; adapter : string option
    ; active_host : string
    ; active_host_name : string option
    ; hosts : (string * string) list
    ; running : bool
    }
  [@@deriving sexp_of]

  let engine_display t =
    match t.adapter with
    | Some a when not (String.is_empty a) -> sprintf "%s (%s)" t.engine a
    | _ ->
      (match t.engine with
       | "native" | "harness" | "api" -> "API"
       | engine -> engine)
  ;;

  let of_json json =
    let obj =
      match field json "state" with
      | Some (`Object _ as s) -> s
      | _ -> json
    in
    let model_obj = Option.value (field obj "model") ~default:`Null in
    let model_key =
      Option.first_some
        (string_field model_obj "key")
        (string_field model_obj "id")
      |> Option.value ~default:"unknown"
    in
    let model_name =
      Option.value (string_field model_obj "name") ~default:model_key
    in
    let hosts =
      match field obj "hosts" with
      | Some (`Array items) ->
        List.filter_map items ~f:(fun h ->
          match string_field h "id", string_field h "name" with
          | Some id, Some name -> Some (id, name)
          | _ -> None)
      | _ -> []
    in
    let thinking =
      match field obj "thinking" with
      | Some (`String s) -> s
      | Some (`Object _ as o) ->
        Option.value (string_field o "level") ~default:"default"
      | _ -> "default"
    in
    { session_id = Option.value (string_field obj "session_id") ~default:""
    ; session_path = Option.value (string_field obj "session_path") ~default:""
    ; model_key
    ; model_name
    ; thinking
    ; engine = Option.value (string_field obj "engine") ~default:"native"
    ; adapter = string_field obj "adapter"
    ; active_host = Option.value (string_field obj "active_host") ~default:""
    ; active_host_name = string_field obj "active_host_name"
    ; hosts
    ; running = Option.value (bool_field obj "running") ~default:false
    }
  ;;
end

module Model_info = struct
  type t =
    { key : string
    ; id : string
    ; name : string
    ; provider : string
    }
  [@@deriving sexp_of]

  let of_json json =
    let id = Option.value (string_field json "id") ~default:"" in
    let key = Option.value (string_field json "key") ~default:id in
    let name = Option.value (string_field json "name") ~default:key in
    let provider =
      Option.value (string_field json "provider") ~default:"native"
    in
    { key; id; name; provider }
  ;;
end

module Session_info = struct
  type t =
    { id : string
    ; path : string
    ; name : string option
    ; description : string option
    ; first_prompt : string option
    ; updated_at : string
    ; message_count : int
    ; archived : bool
    ; running : bool
    }
  [@@deriving sexp_of]

  let non_empty_opt = function
    | Some s ->
      let s = String.strip s in
      if String.is_empty s then None else Some s
    | None -> None
  ;;

  let display_title t =
    let collapse s =
      String.split_on_chars s ~on:[ '\n'; '\r'; '\t'; ' ' ]
      |> List.filter ~f:(Fn.non String.is_empty)
      |> String.concat ~sep:" "
      |> fun collapsed ->
      if String.length collapsed <= 60
      then collapsed
      else String.prefix collapsed 57 ^ "..."
    in
    match
      Option.first_some
        (non_empty_opt t.name)
        (Option.first_some
           (non_empty_opt t.description)
           (non_empty_opt t.first_prompt))
    with
    | Some s -> collapse s
    | None -> t.id
  ;;

  let of_json json =
    let id = Option.value (string_field json "id") ~default:"" in
    let path = Option.value (string_field json "path") ~default:id in
    { id
    ; path
    ; name = non_empty_opt (string_field json "name")
    ; description = non_empty_opt (string_field json "description")
    ; first_prompt = non_empty_opt (string_field json "first_prompt")
    ; updated_at = Option.value (string_field json "updated_at") ~default:""
    ; message_count = Option.value (int_field json "message_count") ~default:0
    ; archived = Option.value (bool_field json "archived") ~default:false
    ; running = Option.value (bool_field json "running") ~default:false
    }
  ;;
end

module Event = struct
  type t =
    | Text_delta of string
    | Tool_start of { name : string }
    | Turn_end of
        { text : string
        ; stop_reason : string
        }
    | Agent_end of { texts : string list }
    | Approval_request of
        { call_id : string
        ; agent_id : string option
        ; name : string
        ; summary : string
        }
    | Question of
        { call_id : string
        ; questions : string list
        }
    | State of State.t
    | Error of string
    | Disconnected of string
  [@@deriving sexp_of]

  let extract_assistant_text msg =
    match field msg "content" with
    | Some (`Array blocks) ->
      List.filter_map blocks ~f:(fun b ->
        match string_field b "type" with
        | Some "text" -> string_field b "text"
        | _ -> None)
      |> String.concat ~sep:""
    | _ -> ""
  ;;

  let of_json json =
    match string_field json "event" with
    | Some "message_update" ->
      let delta = Option.value (field json "delta") ~default:`Null in
      (match string_field delta "type", string_field delta "text" with
       | Some "text_delta", Some text -> Some (Text_delta text)
       | _ -> None)
    | Some "tool_start" ->
      let call = Option.value (field json "call") ~default:`Null in
      Option.map (string_field call "name") ~f:(fun name -> Tool_start { name })
    | Some "turn_end" ->
      let assistant = Option.value (field json "assistant") ~default:`Null in
      let text = extract_assistant_text assistant in
      let stop_reason =
        match field assistant "stop_reason" with
        | Some (`String s) -> s
        | Some (`Object _ as o) ->
          Option.value (string_field o "kind") ~default:"end_turn"
        | _ -> "end_turn"
      in
      Some (Turn_end { text; stop_reason })
    | Some "agent_end" ->
      let texts =
        match field json "messages" with
        | Some (`Array msgs) ->
          List.filter_map msgs ~f:(fun m ->
            match string_field m "role" with
            | Some "assistant" ->
              let t = extract_assistant_text m in
              if String.is_empty (String.strip t) then None else Some t
            | _ -> None)
        | _ -> []
      in
      Some (Agent_end { texts })
    | Some "tool_confirm" ->
      (match
         ( string_field json "call_id"
         , string_field json "name"
         , string_field json "summary" )
       with
       | Some call_id, Some name, Some summary ->
         let agent_id = string_field json "agent_id" in
         Some (Approval_request { call_id; agent_id; name; summary })
       | _ -> None)
    | Some "ask_user" ->
      (match string_field json "call_id", field json "questions" with
       | Some call_id, Some (`Array qs) ->
         let questions =
           List.filter_map qs ~f:(fun q ->
             Option.first_some
               (string_field q "question")
               (string_field q "text"))
         in
         Some (Question { call_id; questions })
       | _ -> None)
    | Some "state" ->
      Option.map (field json "state") ~f:(fun s -> State (State.of_json s))
    | Some "notice" ->
      Option.map (string_field json "text") ~f:(fun s -> Error s)
    | Some "retry" ->
      Option.map (string_field json "error") ~f:(fun e ->
        Error (sprintf "Retrying after error: %s" e))
    | _ -> None
  ;;
end

type t =
  { socket : Backend_socket.t
  ; env : Env.t
  ; mutable closed : bool
  ; release : string -> unit
  ; next_id : int ref
  ; pending : Json.t Or_error.t Promise.u String.Table.t
  ; pending_mutex : Eio.Mutex.t
  }

let fail_all_pending t reason =
  Eio.Mutex.use_rw ~protect:true t.pending_mutex (fun () ->
    Hashtbl.iter t.pending ~f:(fun resolver ->
      Promise.resolve resolver (Or_error.error_string reason));
    Hashtbl.clear t.pending)
;;

let disconnect t reason =
  if not t.closed
  then (
    t.closed <- true;
    t.release reason;
    fail_all_pending t reason)
;;

let close t =
  if not t.closed
  then
    Eio.Cancel.protect (fun () ->
      t.closed <- true;
      fail_all_pending t "RPC connection closed";
      Fun.protect
        ~finally:(fun () -> t.release "RPC connection closed")
        (fun () ->
           try
             Eio.Time.with_timeout_exn (Eio.Stdenv.clock t.env) 1. (fun () ->
               Backend_socket.close t.socket)
           with
           | Eio.Time.Timeout -> ()))
;;

let is_closed t = t.closed

let call ?(timeout_s = 30.0) t ~meth ~params =
  if t.closed
  then Or_error.error_string "RPC connection is closed"
  else (
    let id =
      Int.incr t.next_id;
      sprintf "discord-%d" !(t.next_id)
    in
    let promise, resolver = Promise.create () in
    let payload =
      Json.to_string
        (`Object
            [ "id", `String id
            ; "method", `String meth
            ; "params", `Object params
            ])
    in
    Eio.Mutex.use_rw ~protect:true t.pending_mutex (fun () ->
      Hashtbl.set t.pending ~key:id ~data:resolver);
    Fun.protect
      ~finally:(fun () ->
        Eio.Cancel.protect (fun () ->
          Eio.Mutex.use_rw ~protect:true t.pending_mutex (fun () ->
            Hashtbl.remove t.pending id)))
      (fun () ->
         try
           Eio.Time.with_timeout_exn
             (Eio.Stdenv.clock t.env)
             timeout_s
             (fun () ->
                Backend_socket.write_line t.socket payload;
                Promise.await promise)
         with
         | Eio.Cancel.Cancelled _ as exn -> raise exn
         | Eio.Time.Timeout ->
           Or_error.errorf "RPC %s timed out after %.0fs" meth timeout_s
         | exn -> Or_error.errorf "RPC write failed: %s" (Exn.to_string exn)))
;;

let connect
      ~env
      ~sw
      ~address
      ~(credentials : Web_connect.Credentials.t)
      ~on_event
  =
  (* Each reconnect owns its descriptor only until disconnect, not until
     the bot's switch exits. Keep event delivery outside that lifetime. *)
  let scope, publish = Promise.create () in
  let done_, finish = Promise.create () in
  Fiber.fork_daemon ~sw (fun () ->
    Switch.run (fun socket_sw ->
      Promise.resolve publish socket_sw;
      Promise.await done_);
    `Stop_daemon);
  let release () = Promise.resolve finish () in
  match
    try
      let socket_sw = Promise.await scope in
      Ok (socket_sw, Backend_socket.connect ~env ~sw:socket_sw address)
    with
    | Eio.Cancel.Cancelled _ as exn ->
      release ();
      raise exn
    | exn ->
      release ();
      Or_error.errorf
        "Could not connect to prigh server %s: %s"
        (Backend_address.to_string address)
        (Exn.to_string exn)
  with
  | Error _ as err -> err
  | Ok (socket_sw, socket) ->
    let events = Eio.Stream.create Int.max_value in
    let t =
      { socket
      ; env
      ; release =
          (fun reason ->
            release ();
            Eio.Stream.add events (Event.Disconnected reason))
      ; closed = false
      ; next_id = ref 0
      ; pending = String.Table.create ()
      ; pending_mutex = Eio.Mutex.create ()
      }
    in
    (* A handler can wait for the same channel lock as a caller awaiting an
       RPC reply. The socket reader must keep reading while it waits. *)
    Fiber.fork_daemon ~sw (fun () ->
      let rec deliver () =
        let ev = Eio.Stream.take events in
        (try on_event ev with
         | Eio.Cancel.Cancelled _ as exn -> raise exn
         | _ -> ());
        match ev with
        | Event.Disconnected _ -> `Stop_daemon
        | _ -> deliver ()
      in
      deliver ());
    Fiber.fork_daemon ~sw:socket_sw (fun () ->
      Backend_socket.heartbeat
        socket
        ~clock:(Eio.Stdenv.mono_clock env)
        ~on_silent:(fun _ -> close t)
        ();
      `Stop_daemon);
    Fiber.fork_daemon ~sw:socket_sw (fun () ->
      let rec loop () =
        match Backend_socket.read_line socket with
        | None ->
          disconnect t "prigh server disconnected";
          `Stop_daemon
        | Some line ->
          (match Json.parse line with
           | Error _ -> ()
           | Ok json ->
             (match string_field json "type" with
              | Some "event" ->
                Option.iter (Event.of_json json) ~f:(Eio.Stream.add events)
              | _ ->
                (match string_field json "id" with
                 | Some id ->
                   let resolver =
                     Eio.Mutex.use_rw ~protect:true t.pending_mutex (fun () ->
                       Hashtbl.find_and_remove t.pending id)
                   in
                   Option.iter resolver ~f:(fun r ->
                     let res =
                       match
                         ( field json "ok"
                         , field json "result"
                         , field json "error" )
                       with
                       | Some `True, Some result, _ -> Ok result
                       | Some `True, None, _ -> Ok (`Object [])
                       | _, _, Some (`String err) -> Or_error.error_string err
                       | _ -> Or_error.errorf "Unexpected RPC response: %s" line
                     in
                     Promise.resolve r res)
                 | None -> ())));
          loop ()
      in
      try loop () with
      | Eio.Cancel.Cancelled _ as exn ->
        Eio.Cancel.protect (fun () -> close t);
        raise exn
      | exn ->
        let msg = Exn.to_string exn in
        disconnect t msg;
        `Stop_daemon);
    let hello_params =
      List.filter_opt
        [ Some ("name", `String "prigh discord")
        ; Option.map credentials.token ~f:(fun v -> "token", `String v)
        ; Option.map credentials.user ~f:(fun v -> "user", `String v)
        ]
    in
    (match call t ~meth:"hello" ~params:hello_params with
     | exception exn ->
       Eio.Cancel.protect (fun () -> close t);
       raise exn
     | Ok _ -> Ok t
     | Error err ->
       close t;
       Error err)
;;

let get_state t =
  Or_error.map (call t ~meth:"get_state" ~params:[]) ~f:State.of_json
;;

let new_session t ?engine ?adapter () =
  let params =
    List.filter_opt
      [ Option.map engine ~f:(fun e -> "engine", `String e)
      ; Option.map adapter ~f:(fun a -> "adapter", `String a)
      ]
  in
  Or_error.map (call t ~meth:"new_session" ~params) ~f:State.of_json
;;

let switch_session t ~path =
  Or_error.map
    (call t ~meth:"switch_session" ~params:[ "path", `String path ])
    ~f:State.of_json
;;

let list_sessions t =
  let%map.Or_error json =
    call ~timeout_s:20.0 t ~meth:"list_sessions" ~params:[]
  in
  match json with
  | `Array items -> List.map items ~f:Session_info.of_json
  | _ -> []
;;

let prompt t ~text =
  Or_error.ignore_m (call t ~meth:"prompt" ~params:[ "text", `String text ])
;;

let steer t ~text =
  Or_error.ignore_m (call t ~meth:"steer" ~params:[ "text", `String text ])
;;

let abort t = Or_error.ignore_m (call t ~meth:"abort" ~params:[])

let set_model t ~model =
  Or_error.ignore_m
    (call t ~meth:"set_model" ~params:[ "model", `String model ])
;;

let set_adapter t ~adapter =
  Or_error.map
    (call t ~meth:"set_adapter" ~params:[ "adapter", `String adapter ])
    ~f:State.of_json
;;

let list_models t =
  let%map.Or_error json =
    call ~timeout_s:20.0 t ~meth:"list_models" ~params:[]
  in
  match json with
  | `Array items -> List.map items ~f:Model_info.of_json
  | _ -> []
;;

let set_thinking t ~thinking =
  Or_error.ignore_m
    (call t ~meth:"set_thinking" ~params:[ "thinking", `String thinking ])
;;

let set_host t ~host =
  Or_error.ignore_m
    (call t ~meth:"set_active_host" ~params:[ "host", `String host ])
;;

let approve t ~call_id ?agent_id ~allow () =
  let params =
    [ "call_id", `String call_id; ("allow", if allow then `True else `False) ]
    @ Option.value_map agent_id ~default:[] ~f:(fun id ->
      [ "agent_id", `String id ])
  in
  Or_error.ignore_m (call t ~meth:"tool_confirm_respond" ~params)
;;

let answer_question t ~call_id ~answers =
  let answers_json =
    `Array
      (List.map answers ~f:(fun row ->
         `Array (List.map row ~f:(fun s -> `String s))))
  in
  Or_error.ignore_m
    (call
       t
       ~meth:"ask_user_respond"
       ~params:[ "call_id", `String call_id; "answers", answers_json ])
;;
