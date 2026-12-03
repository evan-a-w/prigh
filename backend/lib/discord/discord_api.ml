open! Core
open! Import

let api_base = "https://discord.com/api/v10"

let headers ~token =
  [ "Authorization", "Bot " ^ token
  ; "Content-Type", "application/json"
  ; "User-Agent", "DiscordBot (prigh, 1.0)"
  ]
;;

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

module Guild = struct
  type t =
    { id : string
    ; name : string
    ; owner_id : string
    }
  [@@deriving sexp_of, equal]

  let of_json json =
    match
      ( string_field json "id"
      , string_field json "name"
      , string_field json "owner_id" )
    with
    | Some id, Some name, Some owner_id -> Ok { id; name; owner_id }
    | _ -> Or_error.error_string "Guild JSON missing id, name, or owner_id"
  ;;
end

module Channel = struct
  type t =
    { id : string
    ; name : string
    ; kind : int
    ; parent_id : string option
    ; position : int
    }
  [@@deriving sexp_of, equal]

  let of_json json =
    match string_field json "id" with
    | None -> Or_error.error_string "Channel JSON missing id"
    | Some id ->
      let name = Option.value (string_field json "name") ~default:"" in
      let kind = Option.value (int_field json "type") ~default:0 in
      let parent_id = string_field json "parent_id" in
      let position = Option.value (int_field json "position") ~default:0 in
      Ok { id; name; kind; parent_id; position }
  ;;
end

module Permission_overwrite = struct
  type t =
    { id : string
    ; kind : int
    ; allow : string
    ; deny : string
    }
  [@@deriving sexp_of, equal]

  let to_json t =
    `Object
      [ "id", `String t.id
      ; "type", `Number (Int.to_string t.kind)
      ; "allow", `String t.allow
      ; "deny", `String t.deny
      ]
  ;;
end

let retry_after_of_response (resp : Http_client.Response.t) body =
  let from_body =
    match Json.parse body with
    | Ok json ->
      (match field json "retry_after" with
       | Some (`Number s) -> Float.of_string_opt s
       | _ -> None)
    | Error _ -> None
  in
  match from_body with
  | Some s -> Float.clamp_exn s ~min:0.1 ~max:30.0
  | None ->
    (match Http_client.Response.header resp "retry-after" with
     | Some s ->
       Float.of_string_opt s
       |> Option.value ~default:1.0
       |> Float.clamp_exn ~min:0.1 ~max:30.0
     | None -> 1.0)
;;

let rec do_request ~env ~retries f =
  match f () with
  | Error err ->
    Or_error.errorf "Discord HTTP error: %s" (Http_client.Error.to_string err)
  | Ok ((resp : Http_client.Response.t), body) ->
    if resp.status = 429 && retries > 0
    then (
      let delay = retry_after_of_response resp body in
      Eio.Time.sleep (Eio.Stdenv.clock env) delay;
      do_request ~env ~retries:(retries - 1) f)
    else if resp.status >= 200 && resp.status < 300
    then Ok body
    else
      Or_error.errorf
        "Discord API HTTP %d: %s"
        resp.status
        (String.prefix body 300)
;;

let get_gateway_bot ~env ~token =
  let url = api_base ^ "/gateway/bot" in
  let%bind.Or_error body =
    do_request ~env ~retries:1 (fun () ->
      Http_client.get
        ~env
        ~timeout:(Time_ns.Span.of_sec 15.)
        ~url
        ~headers:(headers ~token)
        ())
  in
  match Json.parse body with
  | Error err ->
    Or_error.errorf "Invalid gateway/bot JSON: %s" (Error.to_string_hum err)
  | Ok json ->
    (match string_field json "url" with
     | Some url -> Ok url
     | None ->
       Or_error.errorf "Missing \"url\" in /gateway/bot response: %s" body)
;;

let send_chunk ~env ~token ~channel_id content =
  let url = sprintf "%s/channels/%s/messages" api_base channel_id in
  let body = Json.to_string (`Object [ "content", `String content ]) in
  let%map.Or_error (_ : string) =
    do_request ~env ~retries:2 (fun () ->
      Http_client.post
        ~env
        ~timeout:(Time_ns.Span.of_sec 15.)
        ~url
        ~headers:(headers ~token)
        ~body
        ())
  in
  ()
;;

let send_message ~env ~token ~channel_id ~content =
  let chunks = Discord_format.chunk_message content in
  List.fold_result chunks ~init:() ~f:(fun () chunk ->
    send_chunk ~env ~token ~channel_id chunk)
;;

let register_commands ~env ~token ~application_id =
  let url = sprintf "%s/applications/%s/commands" api_base application_id in
  List.fold_result Discord_commands.definitions ~init:() ~f:(fun () command ->
    let%map.Or_error (_ : string) =
      do_request ~env ~retries:2 (fun () ->
        Http_client.post
          ~env
          ~timeout:(Time_ns.Span.of_sec 15.)
          ~url
          ~headers:(headers ~token)
          ~body:(Json.to_string command)
          ())
    in
    ())
;;

let interaction_request ~env ~timeout ~meth ~url body =
  match
    Http_client.request
      ~env
      ~timeout:(Time_ns.Span.of_sec timeout)
      ~meth
      ~url
      ~headers:[ "content-type", "application/json" ]
      ~body:(Json.to_string body)
      ()
  with
  | Ok ((resp : Http_client.Response.t), _)
    when resp.status >= 200 && resp.status < 300 -> Ok ()
  | Ok (resp, _) -> Or_error.errorf "Discord interaction HTTP %d" resp.status
  | Error _ -> Or_error.error_string "Discord interaction connection failed"
;;

let interaction_defer ~env (i : Discord_commands.interaction) =
  let url =
    sprintf
      "%s/interactions/%s/%s/callback"
      api_base
      i.id
      (Uri.pct_encode ~component:`Path i.token)
  in
  interaction_request
    ~env
    ~timeout:2.5
    ~meth:`POST
    ~url
    (`Object [ "type", `Number "5"; "data", `Object [ "flags", `Number "64" ] ])
;;

let interaction_reply ~env (i : Discord_commands.interaction) =
  let base =
    sprintf
      "%s/webhooks/%s/%s"
      api_base
      i.application_id
      (Uri.pct_encode ~component:`Path i.token)
  in
  let first = ref true in
  fun content ->
    List.fold_result
      (Discord_format.chunk_message content)
      ~init:()
      ~f:(fun () content ->
        let original = !first in
        let meth, url =
          if original then `PATCH, base ^ "/messages/@original" else `POST, base
        in
        let fields =
          [ "content", `String content
          ; "allowed_mentions", `Object [ "parse", `Array [] ]
          ]
        in
        let fields =
          if original then fields else ("flags", `Number "64") :: fields
        in
        let%map.Or_error () =
          interaction_request ~env ~timeout:10. ~meth ~url (`Object fields)
        in
        first := false)
;;

let create_thread_from_message
      ~env
      ~token
      ~channel_id
      ~message_id
      ~name
      ?(auto_archive_duration = 1440)
      ()
  =
  let url =
    sprintf "%s/channels/%s/messages/%s/threads" api_base channel_id message_id
  in
  let body =
    Json.to_string
      (`Object
          [ "name", `String name
          ; ( "auto_archive_duration"
            , `Number (Int.to_string auto_archive_duration) )
          ])
  in
  let%bind.Or_error resp_body =
    do_request ~env ~retries:1 (fun () ->
      Http_client.post
        ~env
        ~timeout:(Time_ns.Span.of_sec 15.)
        ~url
        ~headers:(headers ~token)
        ~body
        ())
  in
  match Json.parse resp_body with
  | Error err ->
    Or_error.errorf "Invalid thread response JSON: %s" (Error.to_string_hum err)
  | Ok json ->
    (match string_field json "id" with
     | Some id -> Ok id
     | None -> Or_error.errorf "Missing \"id\" in thread response: %s" resp_body)
;;

let trigger_typing ~env ~token ~channel_id =
  let url = sprintf "%s/channels/%s/typing" api_base channel_id in
  let%map.Or_error (_ : string) =
    do_request ~env ~retries:0 (fun () ->
      Http_client.post
        ~env
        ~timeout:(Time_ns.Span.of_sec 10.)
        ~url
        ~headers:(headers ~token)
        ~body:""
        ())
  in
  ()
;;

let get_guild ~env ~token ~guild_id =
  let url = sprintf "%s/guilds/%s" api_base guild_id in
  let%bind.Or_error body =
    do_request ~env ~retries:1 (fun () ->
      Http_client.get
        ~env
        ~timeout:(Time_ns.Span.of_sec 15.)
        ~url
        ~headers:(headers ~token)
        ())
  in
  let%bind.Or_error json = Json.parse body in
  Guild.of_json json
;;

let get_guild_channels ~env ~token ~guild_id =
  let url = sprintf "%s/guilds/%s/channels" api_base guild_id in
  let%bind.Or_error body =
    do_request ~env ~retries:1 (fun () ->
      Http_client.get
        ~env
        ~timeout:(Time_ns.Span.of_sec 15.)
        ~url
        ~headers:(headers ~token)
        ())
  in
  let%bind.Or_error json = Json.parse body in
  match json with
  | `Array items -> List.map items ~f:Channel.of_json |> Or_error.combine_errors
  | _ -> Or_error.error_string "Expected JSON array from /guilds/.../channels"
;;

let create_guild_channel
      ~env
      ~token
      ~guild_id
      ~name
      ~kind
      ?parent_id
      ?permission_overwrites
      ()
  =
  let url = sprintf "%s/guilds/%s/channels" api_base guild_id in
  let fields =
    [ "name", `String name; "type", `Number (Int.to_string kind) ]
    @ Option.value_map parent_id ~default:[] ~f:(fun pid ->
      [ "parent_id", `String pid ])
    @ Option.value_map permission_overwrites ~default:[] ~f:(fun ows ->
      [ ( "permission_overwrites"
        , `Array (List.map ows ~f:Permission_overwrite.to_json) )
      ])
  in
  let body = Json.to_string (`Object fields) in
  let%bind.Or_error resp_body =
    do_request ~env ~retries:1 (fun () ->
      Http_client.post
        ~env
        ~timeout:(Time_ns.Span.of_sec 15.)
        ~url
        ~headers:(headers ~token)
        ~body
        ())
  in
  let%bind.Or_error json = Json.parse resp_body in
  Channel.of_json json
;;

let delete_channel ~env ~token ~channel_id =
  let url = sprintf "%s/channels/%s" api_base channel_id in
  let%map.Or_error (_ : string) =
    do_request ~env ~retries:1 (fun () ->
      Http_client.request
        ~env
        ~timeout:(Time_ns.Span.of_sec 15.)
        ~meth:`DELETE
        ~url
        ~headers:(headers ~token)
        ())
  in
  ()
;;

let modify_channel_positions ~env ~token ~guild_id ~positions =
  if List.is_empty positions
  then Ok ()
  else (
    let url = sprintf "%s/guilds/%s/channels" api_base guild_id in
    let body =
      Json.to_string
        (`Array
            (List.map positions ~f:(fun (id, pos) ->
               `Object
                 [ "id", `String id; "position", `Number (Int.to_string pos) ])))
    in
    let%map.Or_error (_ : string) =
      do_request ~env ~retries:1 (fun () ->
        Http_client.request
          ~env
          ~timeout:(Time_ns.Span.of_sec 15.)
          ~meth:`PATCH
          ~url
          ~headers:(headers ~token)
          ~body
          ())
    in
    ())
;;

let modify_channel ~env ~token ~channel_id ?name ?parent_id () =
  let url = sprintf "%s/channels/%s" api_base channel_id in
  let fields =
    Option.value_map name ~default:[] ~f:(fun n -> [ "name", `String n ])
    @ Option.value_map parent_id ~default:[] ~f:(fun pid ->
      [ "parent_id", `String pid ])
  in
  let body = Json.to_string (`Object fields) in
  let%bind.Or_error resp_body =
    do_request ~env ~retries:1 (fun () ->
      Http_client.request
        ~env
        ~timeout:(Time_ns.Span.of_sec 15.)
        ~meth:`PATCH
        ~url
        ~headers:(headers ~token)
        ~body
        ())
  in
  let%bind.Or_error json = Json.parse resp_body in
  Channel.of_json json
;;
