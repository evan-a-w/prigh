open! Core
open! Import

(** Persistent mapping of Discord channel/thread IDs to prigh session IDs,
    stored as a JSON object in [<home>/.prigh/discord-sessions.json] with
    atomic writes. *)

type t

val default_path : home:string -> string
val load : path:string -> t
val find : t -> string -> string option
val set : t -> channel_id:string -> session_id:string -> unit
val remove : t -> string -> unit
val to_alist : t -> (string * string) list
