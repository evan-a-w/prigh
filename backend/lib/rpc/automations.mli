open! Core
open! Import

(** One schedule file per namespace. Only its exclusive owner can dispatch. *)
type t

val create : sessions_dir:string -> t
val start : t -> sw:Eio.Switch.t -> now:float -> unit
val stop : t -> unit
val enabled : t -> bool
val forget : t -> string -> unit
val json : t -> string -> Json.t
val change : t -> session:string -> now:float -> Json.t -> unit Or_error.t

(** [prepare session] may yield. Its result submits a message after a durable
    claim and returns a short outcome for the management view. *)
val tick
  :  t
  -> now:(unit -> float)
  -> prepare:(string -> string -> string)
  -> changed:(string -> unit)
  -> unit
