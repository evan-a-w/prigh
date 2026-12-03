open! Core
open! Import

(** The settings page's "Stop keybind" field: what is typed there until it
    is applied (Enter, or leaving the field), and why it was refused. *)

type t [@@deriving sexp_of, equal]

type commit =
  | Unchanged
  | Set of string option
[@@deriving sexp_of, equal]

val empty : t

(** Typed, not yet applied. *)
val draft : t -> string option

(** Said under the field. *)
val error : t -> string option

val input : t -> string -> t

(** Validates and applies the draft: an empty draft disables the keybind
    ([Set None]), a valid keybind canonicalises it ([Set (Some canonical)]),
    and an invalid draft keeps the draft with an inline error ([Unchanged]). *)
val commit : t -> t * commit
