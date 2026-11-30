open! Core
open! Import

val register_commands
  :  env:Env.t
  -> token:string
  -> application_id:string
  -> unit Or_error.t

val interaction_defer
  :  env:Env.t
  -> Discord_commands.interaction
  -> unit Or_error.t

(** Replies are private to the invoking user, including extra chunks. *)
val interaction_reply
  :  env:Env.t
  -> Discord_commands.interaction
  -> string
  -> unit Or_error.t

(** Minimal Discord REST API v10 client over {!Http_client}. *)

val api_base : string

module Guild : sig
  type t =
    { id : string
    ; name : string
    ; owner_id : string
    }
  [@@deriving sexp_of, equal]
end

module Channel : sig
  type t =
    { id : string
    ; name : string
    ; kind : int
    ; parent_id : string option
    ; position : int
    }
  [@@deriving sexp_of, equal]
end

module Permission_overwrite : sig
  type t =
    { id : string
    ; kind : int (** 0 = role, 1 = member *)
    ; allow : string
    ; deny : string
    }
  [@@deriving sexp_of, equal]
end

(** [GET /gateway/bot] -> gateway WSS URL (e.g. ["wss://gateway.discord.gg"]). *)
val get_gateway_bot : env:Env.t -> token:string -> string Or_error.t

(** [GET /guilds/{guild_id}]. *)
val get_guild
  :  env:Env.t
  -> token:string
  -> guild_id:string
  -> Guild.t Or_error.t

(** [GET /guilds/{guild_id}/channels]. *)
val get_guild_channels
  :  env:Env.t
  -> token:string
  -> guild_id:string
  -> Channel.t list Or_error.t

(** [POST /guilds/{guild_id}/channels]. [kind]: [0] = text, [4] = category. *)
val create_guild_channel
  :  env:Env.t
  -> token:string
  -> guild_id:string
  -> name:string
  -> kind:int
  -> ?parent_id:string
  -> ?permission_overwrites:Permission_overwrite.t list
  -> unit
  -> Channel.t Or_error.t

(** [DELETE /channels/{channel_id}]. *)
val delete_channel
  :  env:Env.t
  -> token:string
  -> channel_id:string
  -> unit Or_error.t

(** [PATCH /guilds/{guild_id}/channels] with [(channel_id, position)] pairs. *)
val modify_channel_positions
  :  env:Env.t
  -> token:string
  -> guild_id:string
  -> positions:(string * int) list
  -> unit Or_error.t

(** [PATCH /channels/{channel_id}]. *)
val modify_channel
  :  env:Env.t
  -> token:string
  -> channel_id:string
  -> ?name:string
  -> ?parent_id:string
  -> unit
  -> Channel.t Or_error.t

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
