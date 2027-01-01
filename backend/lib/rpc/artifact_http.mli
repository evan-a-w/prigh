open! Core
open! Import

type t

val configure : home:string -> User_access.t option -> t option Or_error.t
val tools : t -> user:string -> Tool.t list
val isolate : t -> Web_server.Request.t -> Web_server.on_http option

val dispatch
  :  env:Env.t
  -> t option
  -> Web_server.Request.t
  -> Web_server.on_http option
