open! Core

module Confirm = struct
  module Kind = struct
    type t =
      | Tool
      | Judged of
          { model : string
          ; reason : string
          }
      | Computer_use of { host : string }
    [@@deriving sexp_of, equal]

    let of_json j =
      let open Or_error.Let_syntax in
      match%bind Json.string_opt_field j "kind" with
      | Some "computer_use" ->
        let%map host = Json.string_opt_field j "host" in
        Computer_use { host = Option.value host ~default:"this computer" }
      | Some "judged" ->
        let%bind model = Json.string_field j "model" in
        let%map reason = Json.string_field j "reason" in
        Judged { model; reason }
      | Some _ | None -> Ok Tool
    ;;
  end

  type t =
    { call_id : string
    ; agent_id : string option
    ; name : string
    ; summary : string
    ; rules : string list
    ; kind : Kind.t [@default Kind.Tool] [@sexp_drop_default.equal]
    }
  [@@deriving sexp_of, equal]

  let of_json j =
    let open Or_error.Let_syntax in
    let%bind call_id = Json.string_field j "call_id" in
    let%bind agent_id = Json.string_opt_field j "agent_id" in
    let%bind name = Json.string_field j "name" in
    let%bind summary = Json.string_field j "summary" in
    let%bind rules =
      Json.optional_list_field j "rules" ~f:Json.to_string_or_error
    in
    let%map kind = Kind.of_json j in
    { call_id; agent_id; name; summary; rules; kind }
  ;;
end

module Ask = struct
  type t =
    { call_id : string
    ; questions : Question.t list
    ; deadline : Time_ns.Alternate_sexp.t option
      (** when the agent stops waiting and carries on by itself *)
    }
  [@@deriving sexp_of, equal]

  let of_json j =
    let open Or_error.Let_syntax in
    let%bind call_id = Json.string_field j "call_id" in
    let%bind questions = Json.list_field j "questions" ~f:Question.of_json in
    let%map deadline = Json.time_ms_opt_field j "deadline_ms" in
    { call_id; questions; deadline }
  ;;
end

type t =
  { steer_texts : string list
  ; follow_up_texts : string list
  ; interrupt_id : string option
  ; agents : Agent_queue.t list (** the subagents' queues, those not empty *)
  ; confirms : Confirm.t list
  ; questions : Ask.t list
  ; confirmed_client_message_ids : string list [@sexp.list]
  }
[@@deriving sexp_of, equal]

let of_json j =
  let open Or_error.Let_syntax in
  let strings name =
    Json.optional_list_field j name ~f:Json.to_string_or_error
  in
  let%bind interrupt_id = Json.string_opt_field j "interrupt_id" in
  let%bind steer_texts = strings "steer_texts" in
  let%bind follow_up_texts = strings "follow_up_texts" in
  let%bind agents =
    Json.optional_list_field j "agents" ~f:Agent_queue.of_json
  in
  let%bind confirms =
    Json.optional_list_field j "confirms" ~f:Confirm.of_json
  in
  let%bind questions = Json.optional_list_field j "questions" ~f:Ask.of_json in
  let%map confirmed_client_message_ids =
    strings "confirmed_client_message_ids"
  in
  { steer_texts
  ; follow_up_texts
  ; interrupt_id
  ; agents
  ; confirms
  ; questions
  ; confirmed_client_message_ids
  }
;;
