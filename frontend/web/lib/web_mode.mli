open! Import

val argument : string -> string
val defaults : Default_mode.t list
val label : Default_mode.t -> string
val choices : Session_mode.t -> Session_mode.t list
val cycle : Session_mode.t -> Session_mode.t
