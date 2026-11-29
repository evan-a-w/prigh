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
