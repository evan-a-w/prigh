open! Core

(** Bounded in-memory staging for one live session, never a filesystem. *)
type t

val create : unit -> t
val max_size : int
val handle : string -> string
val is_handle : string -> bool
val add : t -> path:string -> string -> unit Or_error.t

(** Snapshot uploaded text at enqueue time. Only Code can pass host paths. *)
val resolve : t -> chat:bool -> string list -> (string * string) list Or_error.t
