open! Core
open! Import

type t

val create : home:string -> origin:string -> quota:int -> t
val limit : int

val publish
  :  t
  -> user:string
  -> id:string option
  -> title:string option
  -> entry:string option
  -> deps:string list
  -> (string * string) list
  -> Json.t Or_error.t

val list : t -> user:string -> Json.t Or_error.t

val inspect
  :  t
  -> user:string
  -> id:string
  -> version:string
  -> (int * Json.t) Or_error.t

val read
  :  t
  -> user:string
  -> id:string
  -> version:string
  -> path:string option
  -> (string * string) Or_error.t

val share
  :  t
  -> user:string
  -> id:string
  -> readers:string list
  -> everyone:bool
  -> Json.t Or_error.t

val delete : t -> user:string -> id:string -> unit Or_error.t
