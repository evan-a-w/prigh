open! Core

type t =
  { job : Job_info.t
  ; agent_id : string option
  ; tail : string
  ; truncated : bool
  ; merged : bool
  }
[@@deriving sexp_of, equal]

let of_json j =
  let open Or_error.Let_syntax in
  let%bind job = Json.object_field j "job" in
  let%bind job = Job_info.of_json job in
  let%bind agent_id = Json.string_opt_field j "agent_id" in
  let%bind tail = Json.string_field j "tail" in
  let%bind truncated = Json.bool_field j "truncated" in
  let%map merged = Json.bool_field j "merged" in
  { job; agent_id; tail; truncated; merged }
;;
