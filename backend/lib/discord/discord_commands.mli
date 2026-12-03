open! Core
open! Import

(** Global CHAT_INPUT commands for guild installs, also visible in bot DMs
    where the command applies. *)
val definitions : Json.t list

(** Convert a registered slash command and its typed options into the
    existing text command syntax. *)
val parse : Json.t -> string option

type interaction =
  { id : string
  ; token : string
  ; application_id : string
  ; channel_id : string
  ; guild_id : string option
  ; user_id : string
  ; username : string
  ; command : string option
  }

val interaction : Json.t -> interaction option
