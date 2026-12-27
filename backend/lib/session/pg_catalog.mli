open! Core
open! Import

(** A rebuildable index for one sessions directory. An unavailable index
    returns [None] so callers can fall back to files. *)
type t

val create : env:Env.t -> dir:string -> namespace:string option -> t option
val change : t -> changed:Session.Summary.t list -> removed:string list -> unit
val flush : t -> unit

val list
  :  t
  -> scan:(unit -> Session.Summary.t list)
  -> Session.Summary.t list option

val find : t -> id:string -> string option

val index
  :  t
  -> sessions:(unit -> Session.Summary.t list)
  -> load:(Session.Summary.t -> Session.t option)
  -> int option

val search
  :  t
  -> sessions:(unit -> Session.Summary.t list)
  -> load:(Session.Summary.t -> Session.t option)
  -> query:string
  -> limit:int
  -> Session_search.Hit.t list option
