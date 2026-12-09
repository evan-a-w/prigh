open! Core
open! Import

(** Where messages are read back with the [sessions] tool: [session] as it
    was at entry [at] ([read]'s [at]), so their indices stay right whatever
    it compacts, trims or rewinds later. Its first [messages] are readable. *)

type t =
  { session : string
  ; at : string
  ; messages : int
  }
[@@deriving sexp_of, equal]

val readable : t -> int -> bool
