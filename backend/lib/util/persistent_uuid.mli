open! Core

(** A UUID URN stored across backend restarts. *)
val generate : unit -> string

val load_or_create : path:string -> unit -> string Or_error.t
