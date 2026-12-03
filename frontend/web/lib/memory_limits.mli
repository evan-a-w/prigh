open! Core
open! Import

(** The settings page's memory limit fields ([memory_note_max_bytes] and
    [memory_max_notes]): what the user is typing in each field before
    leaving it or pressing Enter, and any validation error on that field. *)

module Field : sig
  type t =
    | Note_max_bytes
    | Max_notes
  [@@deriving sexp_of, equal, enumerate]

  val config_field : t -> string
  val default_value : t -> int
  val unit : t -> string
end

val default_note_max_bytes : int
val default_max_notes : int

type t [@@deriving sexp_of, equal]

val empty : t
val draft : t -> Field.t -> string option
val error : t -> Field.t -> string option
val drafted : t -> Field.t list
val input : t -> Field.t -> string -> t
val clear : t -> Field.t -> t

(** Parses the field's draft:
    - [None] when nothing was typed or the draft is invalid (sets [error])
    - [Some None] when empty (reset to backend default)
    - [Some (Some n)] when a positive whole number *)
val commit : t -> Field.t -> t * int option option
