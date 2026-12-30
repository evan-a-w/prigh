open! Core

type t =
  { enabled : bool
  ; time : string
  ; next : string
  ; last : string
  }
[@@deriving sexp_of, equal]

let of_json j =
  let open Or_error.Let_syntax in
  let%bind enabled = Json.bool_field j "enabled" in
  let%bind time = Json.string_field j "time" in
  let%bind next = Json.string_field j "next" in
  let%map last = Json.string_field j "last" in
  { enabled; time; next; last }
;;
