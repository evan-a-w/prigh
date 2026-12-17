open! Core
open! Import

module Outcome = struct
  type t =
    | Completed
    | Aborted
    | Failed of string
  [@@deriving sexp_of]
end

let member_string name json =
  match Json.member name json with
  | Some (`String s) -> Some s
  | _ -> None
;;

let subscription_sharing_usage_code =
  "subscription_sharing_usage_limit_exceeded"
;;

let quota_codes =
  [ "usage_limit_reached"
  ; "insufficient_quota"
  ; "billing_hard_limit_reached"
  ; subscription_sharing_usage_code
  ]
;;

let has_code error code =
  List.exists [ "type"; "code" ] ~f:(fun key ->
    Option.equal String.equal (member_string key error) (Some code))
;;

let is_quota_error error = List.exists quota_codes ~f:(has_code error)

let usage_settings_hint =
  " (manage app usage limits at https://chatgpt.com/settings/usage)"
;;

let with_usage_hint error message =
  if
    has_code error subscription_sharing_usage_code
    && not
         (String.is_substring
            message
            ~substring:"https://chatgpt.com/settings/usage")
  then message ^ usage_settings_hint
  else message
;;

let stream_error error message =
  let message = with_usage_hint error message in
  if is_quota_error error then message ^ " " ^ Usage_limit.marker else message
;;

let missing_thought_signature =
  "Gemini refused the history: a tool call in it lacks its thought signature. \
   /compact (which summarises the old tool calls) or /new gets past it; please \
   report it with the session, as prigh should have sent one."
;;

let readable detail =
  if String.is_substring detail ~substring:"thought_signature"
  then missing_thought_signature
  else detail
;;

(* The message, plus [Usage_limit.marker] when the error's type or code (or,
   for Anthropic's subscriptions, [limit_rejected]) says the allowance is used
   up rather than briefly rate limited. *)
let error_message_of_body ?(limit_rejected = false) ?resets_at ~status body =
  let detail, quota =
    match Json.parse body with
    | Ok json ->
      (* Gemini's OpenAI-compatible endpoint wraps its error in an array. *)
      let json =
        match json with
        | `Array [ (`Object _ as error) ] -> error
        | json -> json
      in
      (match Json.member "error" json with
       | Some err ->
         let msg = Option.value (member_string "message" err) ~default:body in
         with_usage_hint err msg, is_quota_error err
       | None ->
         (match member_string "detail" json with
          | Some detail -> detail, false
          | None -> body, false))
    | Error _ -> body, false
  in
  let exhausted = limit_rejected || quota in
  sprintf
    "HTTP %d: %s%s"
    status
    (readable (String.strip detail))
    (if exhausted
     then
       " "
       ^ Usage_limit.marker
       ^ Option.value_map resets_at ~default:"" ~f:Usage_limit.reset_note
     else "")
;;

let default_idle_timeout = Time_ns.Span.of_min 5.

let run
      ~env
      ?timeout
      ?(idle_timeout = default_idle_timeout)
      ~cancel
      ~url
      ~headers
      ~body
      ~on_event
      ()
  =
  let sse = Sse.create () in
  let status = ref 0 in
  let error_body = Buffer.create 256 in
  let on_chunk chunk =
    if !status / 100 = 2
    then
      List.iter
        (Trace.span
           ~detailed:true
           "sse_parse"
           ~attrs:[ "bytes", Int (String.length chunk) ]
           (fun () -> Sse.feed sse chunk))
        ~f:on_event
    else Buffer.add_string error_body chunk
  in
  Trace.add_attrs
    ~under:"model_request"
    [ "request_bytes", Int (String.length body) ];
  let result =
    Http_client.post_stream
      ~env
      ?timeout
      ~idle_timeout
      ~cancel
      ~url
      ~headers:
        ([ "Content-Type", "application/json"; "Accept", "text/event-stream" ]
         @ headers)
      ~body
      ~on_response:(fun r ->
        status := r.status;
        Trace.add_attrs ~under:"model_request" [ "http_status", Int r.status ];
        Trace.phase "first_token")
      ~on_chunk
      ()
  in
  Option.iter (Sse.finish sse) ~f:on_event;
  match result with
  | Error Cancelled -> Outcome.Aborted
  | Error e -> Failed (Http_client.Error.to_string e)
  | Ok response when response.status / 100 <> 2 ->
    let body = Buffer.contents error_body in
    Failed
      (error_message_of_body
         ?resets_at:
           (Usage_limit.reset_time
              ~now:(Eio.Time.now (Eio.Stdenv.clock env))
              ~headers:response.headers
              ~body)
         ~limit_rejected:
           (Option.equal
              String.equal
              (Http_client.Response.header
                 response
                 "anthropic-ratelimit-unified-status")
              (Some "rejected"))
         ~status:response.status
         body)
  | Ok _ -> Completed
;;
