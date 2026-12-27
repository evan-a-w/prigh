open! Core

type t =
  { id : string
  ; command : string
  ; running : bool
  ; exit : string option
  ; delivered : bool
  ; started_at : Time_ns.t option
  ; ended_at : Time_ns.t option
  ; elapsed : float
  ; bytes : Int64.t
  ; last_line : string option
  }
[@@deriving sexp_of, equal]

let of_json j =
  let open Or_error.Let_syntax in
  let%bind id = Json.string_field j "id" in
  let%bind command = Json.string_field j "command" in
  let%bind running = Json.bool_field j "running" in
  let%bind exit = Json.string_opt_field j "exit" in
  let%bind delivered = Json.bool_field j "delivered" in
  let%bind started_at = Json.time_ms_opt_field j "started_at_ms" in
  let%bind ended_at = Json.time_ms_opt_field j "ended_at_ms" in
  let%bind elapsed = Json.float_field j "elapsed" in
  let%bind bytes = Json.int64_field j "bytes" in
  let%map last_line = Json.string_opt_field j "last_line" in
  { id
  ; command
  ; running
  ; exit
  ; delivered
  ; started_at
  ; ended_at
  ; elapsed
  ; bytes
  ; last_line
  }
;;
