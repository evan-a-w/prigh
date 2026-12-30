open! Core
open! Import

module Status : sig
  type t =
    | Working
    | Partially_blocked
    | Blocked
    | Done
  [@@deriving sexp, jsonaf, equal]

  val label : t -> string
  val active : t -> bool
end

type t =
  { status : Status.t
  ; reason : string
  ; delegated : bool
  ; hidden : bool option [@jsonaf.option] [@sexp.option]
  ; tools : string list option [@jsonaf.option] [@sexp.option]
  }
[@@deriving sexp, jsonaf, equal]

type t_work = t [@@deriving sexp_of, equal]

module Node : sig
  type t =
    { id : string
    ; parent : string option
    ; name : string
    ; work : t_work
    }
  [@@deriving sexp_of, equal]
end

val idle : t
val visible : t -> bool

val sidebar_status
  :  children:(string -> String.Set.t)
  -> status:(string -> Status.t)
  -> id:string
  -> Status.t
  -> Status.t

val node
  :  id:string
  -> parent:string option
  -> name:string option
  -> t
  -> Node.t
