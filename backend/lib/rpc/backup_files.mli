open! Core

exception Low_space
exception Changed

val private_dir : string -> unit
val save : string -> string -> unit
val snapshot : home:string -> auth:string -> root:string -> stamp:string -> unit
