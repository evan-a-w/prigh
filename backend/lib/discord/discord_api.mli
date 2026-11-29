open! Core
open! Import

(** Minimal Discord REST API v10 client over {!Http_client}. *)

val api_base : string

(** [GET /gateway/bot] -> gateway WSS URL (e.g. ["wss://gateway.discord.gg"]). *)
val get_gateway_bot : env:Env.t -> token:string -> string Or_error.t

(** [POST /channels/{channel_id}/messages]. Automatically splits [content]
    into <= 2000-char chunks respecting newlines and code fences. *)
val send_message
  :  env:Env.t
  -> token:string
  -> channel_id:string
  -> content:string
  -> unit Or_error.t

(** [POST /channels/{channel_id}/messages/{message_id}/threads]. Returns the
    created thread's channel ID. Default [auto_archive_duration] is 1440
    (24 hours). *)
val create_thread_from_message
  :  env:Env.t
  -> token:string
  -> channel_id:string
  -> message_id:string
  -> name:string
  -> ?auto_archive_duration:int
  -> unit
  -> string Or_error.t

(** [POST /channels/{channel_id}/typing]. *)
val trigger_typing
  :  env:Env.t
  -> token:string
  -> channel_id:string
  -> unit Or_error.t
