open! Core
open! Import

type t

(** Hold the process lock and recover storage before opening any user state. *)
val lock : sw:Eio.Switch.t -> home:string -> unit Or_error.t

(** Single-user processes can share a home with each other. *)
val lock_single : sw:Eio.Switch.t -> home:string -> unit Or_error.t

val check_single : home:string -> unit Or_error.t

(** Finish any queued migration before starting per-user servers. *)
val start
  :  home:string
  -> access:User_access.t
  -> pull:(User_access.Signed_in.t -> Json.t Or_error.t) option
  -> t Or_error.t

val methods : string list

val dispatch
  :  t option
  -> namespace:string option
  -> signed_in:User_access.Signed_in.t option
  -> meth:string
  -> params:Json.t
  -> Json.t Or_error.t option
