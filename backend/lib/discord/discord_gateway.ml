open! Core
open! Import

let default_intents = 37377

module Ready = struct
  type t =
    { bot_user_id : string
    ; application_id : string option
    ; session_id : string
    ; resume_gateway_url : string option
    }
  [@@deriving sexp_of, equal]
end

module Message_create = struct
  type t =
    { id : string
    ; channel_id : string
    ; guild_id : string option
    ; author_id : string
    ; author_username : string
    ; author_is_bot : bool
    ; content : string
    }
  [@@deriving sexp_of, equal]
end

module Codec = struct
  module Payload = struct
    type t =
      | Hello of { heartbeat_interval_ms : int }
      | Heartbeat of int option
      | Heartbeat_ack
      | Reconnect
      | Invalid_session of { resumable : bool }
      | Dispatch of
          { seq : int
          ; event_type : string
          ; data : Json.t
          }
      | Unknown of int
    [@@deriving sexp_of]
  end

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

  let int_field json name =
    match field json name with
    | Some (`Number s) -> Int.of_string_opt s
    | _ -> None
  ;;

  let bool_field json name =
    match field json name with
    | Some `True -> Some true
    | Some `False -> Some false
    | _ -> None
  ;;

  let encode_identify ~token ~intents =
    Json.to_string
      (`Object
          [ "op", `Number "2"
          ; ( "d"
            , `Object
                [ "token", `String token
                ; "intents", `Number (Int.to_string intents)
                ; ( "properties"
                  , `Object
                      [ "os", `String "linux"
                      ; "browser", `String "prigh"
                      ; "device", `String "prigh"
                      ] )
                ] )
          ])
  ;;

  let encode_resume ~token ~session_id ~seq =
    Json.to_string
      (`Object
          [ "op", `Number "6"
          ; ( "d"
            , `Object
                [ "token", `String token
                ; "session_id", `String session_id
                ; "seq", `Number (Int.to_string seq)
                ] )
          ])
  ;;

  let encode_heartbeat seq =
    let d =
      match seq with
      | None -> `Null
      | Some n -> `Number (Int.to_string n)
    in
    Json.to_string (`Object [ "op", `Number "1"; "d", d ])
  ;;

  let decode_payload raw =
    let%bind.Or_error json = Json.parse raw in
    match int_field json "op" with
    | None -> Or_error.errorf "Gateway payload missing numeric \"op\": %s" raw
    | Some 10 ->
      let d = Option.value (field json "d") ~default:`Null in
      (match int_field d "heartbeat_interval" with
       | Some ms -> Ok (Payload.Hello { heartbeat_interval_ms = ms })
       | None -> Or_error.errorf "Hello missing heartbeat_interval: %s" raw)
    | Some 1 ->
      let seq =
        match field json "d" with
        | Some (`Number s) -> Int.of_string_opt s
        | _ -> None
      in
      Ok (Payload.Heartbeat seq)
    | Some 11 -> Ok Payload.Heartbeat_ack
    | Some 7 -> Ok Payload.Reconnect
    | Some 9 ->
      let resumable =
        match field json "d" with
        | Some `True -> true
        | _ -> false
      in
      Ok (Payload.Invalid_session { resumable })
    | Some 0 ->
      let seq = Option.value (int_field json "s") ~default:0 in
      let event_type = Option.value (string_field json "t") ~default:"" in
      let data = Option.value (field json "d") ~default:`Null in
      Ok (Payload.Dispatch { seq; event_type; data })
    | Some op -> Ok (Payload.Unknown op)
  ;;

  let parse_ready data =
    let user = Option.value (field data "user") ~default:`Null in
    match string_field user "id", string_field data "session_id" with
    | Some bot_user_id, Some session_id ->
      let resume_gateway_url = string_field data "resume_gateway_url" in
      let application_id =
        Option.bind (field data "application") ~f:(fun app ->
          string_field app "id")
      in
      Ok { Ready.bot_user_id; application_id; session_id; resume_gateway_url }
    | _ -> Or_error.error_string "READY missing user.id or session_id"
  ;;

  let parse_message_create data =
    let author = Option.value (field data "author") ~default:`Null in
    match
      ( string_field data "id"
      , string_field data "channel_id"
      , string_field author "id" )
    with
    | Some id, Some channel_id, Some author_id ->
      let guild_id = string_field data "guild_id" in
      let author_username =
        Option.value (string_field author "username") ~default:""
      in
      let author_is_bot =
        Option.value (bool_field author "bot") ~default:false
      in
      let content = Option.value (string_field data "content") ~default:"" in
      Ok
        { Message_create.id
        ; channel_id
        ; guild_id
        ; author_id
        ; author_username
        ; author_is_bot
        ; content
        }
    | _ ->
      Or_error.error_string "MESSAGE_CREATE missing id/channel_id/author.id"
  ;;

  let parse_thread_ids_from_guild_create data =
    match field data "threads" with
    | Some (`Array items) ->
      List.filter_map items ~f:(fun item -> string_field item "id")
    | _ -> []
  ;;

  let parse_thread_id_from_thread_create data = string_field data "id"
end

let connect_wss ~env ~sw url =
  let uri = Uri.of_string url in
  let host =
    match Uri.host uri with
    | Some h -> h
    | None -> failwith ("Gateway URL missing host: " ^ url)
  in
  let port = Option.value (Uri.port uri) ~default:443 in
  let path =
    match Uri.path uri with
    | "" -> "/"
    | p -> p
  in
  let target = path ^ "?v=10&encoding=json" in
  let net = Eio.Stdenv.net env in
  let addrs =
    Eio.Net.getaddrinfo_stream ~service:(Int.to_string port) net host
  in
  let addr =
    match addrs with
    | a :: _ -> a
    | [] -> failwith ("Could not resolve gateway host: " ^ host)
  in
  let tcp = Eio.Net.connect ~sw net addr in
  Web_server.keepalive tcp;
  let flow =
    (Http_client.tls_client ~host tcp :> Eio.Flow.two_way_ty Eio.Resource.t)
  in
  let reader = Eio.Buf_read.of_flow ~max_size:(16 * 1024 * 1024) flow in
  let host_header = if port = 443 then host else sprintf "%s:%d" host port in
  match Websocket.connect ~reader ~flow ~host:host_header ~target () with
  | Ok ws -> ws
  | Error refusal ->
    failwith
      (sprintf
         "Discord gateway WebSocket upgrade refused: %s"
         (Websocket.Refusal.to_string refusal))
;;

type session_state =
  { mutable bot_user_id : string option
  ; mutable session_id : string option
  ; mutable resume_url : string option
  ; mutable seq : int option
  }

let run
      ~env
      ~sw
      ~token
      ?(intents = default_intents)
      ~log
      ~on_ready
      ~on_thread
      ~on_message
      ~on_interaction
      ()
  =
  let clock = Eio.Stdenv.clock env in
  let state =
    { bot_user_id = None; session_id = None; resume_url = None; seq = None }
  in
  let backoff = ref 1.0 in
  let resolve_gateway_url () =
    match state.resume_url with
    | Some url -> Ok url
    | None -> Discord_api.get_gateway_bot ~env ~token
  in
  let run_once () =
    match resolve_gateway_url () with
    | Error err ->
      log (sprintf "Failed to get gateway URL: %s" (Error.to_string_hum err))
    | Ok base_url ->
      log (sprintf "Connecting to Discord Gateway %s..." base_url);
      Switch.run (fun conn_sw ->
        let ws = connect_wss ~env ~sw:conn_sw base_url in
        let ack_received = ref true in
        let heartbeat_started = ref false in
        let start_heartbeat interval_ms =
          if not !heartbeat_started
          then (
            heartbeat_started := true;
            let interval_s = Float.of_int interval_ms /. 1000.0 in
            Fiber.fork_daemon ~sw:conn_sw (fun () ->
              (* Jitter initial heartbeat slightly *)
              let jitter = Random.float (Float.min 1.0 (interval_s *. 0.5)) in
              Eio.Time.sleep clock jitter;
              let rec hb_loop () =
                if Websocket.is_closed ws
                then `Stop_daemon
                else if not !ack_received
                then (
                  log "Discord Gateway heartbeat ACK missed; reconnecting...";
                  Websocket.close ~code:4000 ws;
                  `Stop_daemon)
                else (
                  ack_received := false;
                  (try
                     Websocket.send_text ws (Codec.encode_heartbeat state.seq)
                   with
                   | _ -> Websocket.close ws);
                  Eio.Time.sleep clock interval_s;
                  hb_loop ())
              in
              hb_loop ()))
        in
        let rec read_loop () =
          match Websocket.read_text ws with
          | None -> log "Discord Gateway connection closed"
          | Some text ->
            (match Codec.decode_payload text with
             | Error err ->
               log
                 (sprintf "Gateway decode error: %s" (Error.to_string_hum err));
               read_loop ()
             | Ok (Hello { heartbeat_interval_ms }) ->
               start_heartbeat heartbeat_interval_ms;
               (match state.session_id, state.seq with
                | Some sid, Some seq ->
                  log (sprintf "Resuming Discord session %s (seq %d)" sid seq);
                  Websocket.send_text
                    ws
                    (Codec.encode_resume ~token ~session_id:sid ~seq)
                | _ ->
                  log "Identifying with Discord Gateway...";
                  Websocket.send_text ws (Codec.encode_identify ~token ~intents));
               read_loop ()
             | Ok (Heartbeat _) ->
               Websocket.send_text ws (Codec.encode_heartbeat state.seq);
               read_loop ()
             | Ok Heartbeat_ack ->
               ack_received := true;
               read_loop ()
             | Ok Reconnect ->
               log "Discord Gateway requested Reconnect (Op 7)";
               Websocket.close ~code:4000 ws
             | Ok (Invalid_session { resumable }) ->
               log
                 (sprintf
                    "Discord Gateway Invalid Session (Op 9, resumable=%b)"
                    resumable);
               if not resumable
               then (
                 state.session_id <- None;
                 state.resume_url <- None;
                 state.seq <- None);
               Eio.Time.sleep clock (1.0 +. Random.float 2.0);
               Websocket.close ~code:4000 ws
             | Ok (Dispatch { seq; event_type; data }) ->
               if seq > 0 then state.seq <- Some seq;
               (match event_type with
                | "READY" ->
                  backoff := 1.0;
                  (match Codec.parse_ready data with
                   | Ok ready ->
                     state.bot_user_id <- Some ready.bot_user_id;
                     state.session_id <- Some ready.session_id;
                     state.resume_url <- ready.resume_gateway_url;
                     on_ready ready
                   | Error err ->
                     log
                       (sprintf
                          "Failed to parse READY: %s"
                          (Error.to_string_hum err)))
                | "RESUMED" ->
                  backoff := 1.0;
                  log "Discord Gateway session resumed"
                | "GUILD_CREATE" ->
                  List.iter
                    (Codec.parse_thread_ids_from_guild_create data)
                    ~f:on_thread
                | "THREAD_CREATE" ->
                  Option.iter
                    (Codec.parse_thread_id_from_thread_create data)
                    ~f:on_thread
                | "MESSAGE_CREATE" ->
                  (match Codec.parse_message_create data, state.bot_user_id with
                   | Ok msg, Some bot_user_id ->
                     Fiber.fork ~sw (fun () ->
                       try on_message ~bot_user_id msg with
                       | Eio.Cancel.Cancelled _ as exn -> raise exn
                       | exn ->
                         log
                           (sprintf
                              "Error handling message %s: %s"
                              msg.id
                              (Exn.to_string exn)))
                   | Ok _, None -> ()
                   | Error err, _ ->
                     log
                       (sprintf
                          "Failed to parse MESSAGE_CREATE: %s"
                          (Error.to_string_hum err)))
                | "INTERACTION_CREATE" ->
                  (match
                     Discord_commands.interaction data, state.bot_user_id
                   with
                   | Some interaction, Some bot_user_id ->
                     Fiber.fork ~sw (fun () ->
                       try on_interaction ~bot_user_id interaction with
                       | Eio.Cancel.Cancelled _ as exn -> raise exn
                       | _ -> log "Error handling Discord slash command")
                   | _ -> ())
                | _ -> ());
               read_loop ()
             | Ok (Unknown _) -> read_loop ())
        in
        Exn.protect ~finally:(fun () -> Websocket.close ws) ~f:read_loop)
  in
  let rec forever () =
    (try run_once () with
     | Eio.Cancel.Cancelled _ as exn -> raise exn
     | exn -> log (sprintf "Discord Gateway error: %s" (Exn.to_string exn)));
    let delay = !backoff in
    backoff := Float.min 30.0 (delay *. 2.0);
    log (sprintf "Reconnecting to Discord Gateway in %.0fs..." delay);
    Eio.Time.sleep clock delay;
    forever ()
  in
  forever ()
;;
