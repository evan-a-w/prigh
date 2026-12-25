open! Core
open! Import

(** Help the user choose a host without sending the draft. *)

(** The reason, when the strip shows. *)
val reason : App.Model.t -> string option

val view : App.Model.t -> inject:(App.Action.t -> unit Effect.t) -> Node.t
