open! Core

val files : string list

(** The remaining source data (if any) and the new target contents. *)
val merge
  :  string
  -> source:string
  -> target:string option
  -> string option * string
