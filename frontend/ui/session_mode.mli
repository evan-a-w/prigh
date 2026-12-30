open! Core
open! Import

type t = P.Approval_mode.t [@@deriving sexp_of, equal]

val of_state : P.State.t -> t
val cycle : t -> t
val label : t -> string
val choices : t list
val of_name : string -> t option
val title : t -> string
val describe : t -> string

(** [set_mode]'s parameters. *)
val params : t -> (string * P.Json.t) list

val names : string list
