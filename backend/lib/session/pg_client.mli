open! Core

(** One statement in autocommit mode. Requires an Eio event loop.
    Text parameters use $1, $2, ... and must contain no NUL bytes. *)
val query
  :  conninfo:string
  -> sql:string
  -> params:string list
  -> string option list list Or_error.t
