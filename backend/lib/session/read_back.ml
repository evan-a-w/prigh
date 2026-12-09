open! Core
open! Import

type t =
  { session : string
  ; at : string
  ; messages : int
  }
[@@deriving sexp_of, equal]

let readable t index = index < t.messages
