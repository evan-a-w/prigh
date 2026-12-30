open! Core

type t =
  { enabled : bool
  ; time : string
  ; next : string
  ; last : string
  }
[@@deriving sexp_of, equal]

val of_json : Json.t -> t Or_error.t
