open! Core
open! Import

type t

val create : home:string -> auth:string -> now:(unit -> float) -> t
val start : t -> sw:Switch.t -> env:Env.t -> unit
val tick : t -> unit

val dispatch
  :  t option
  -> signed_in:User_access.Signed_in.t option
  -> meth:string
  -> params:Json.t
  -> Json.t Or_error.t option
