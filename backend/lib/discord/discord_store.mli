open! Core
open! Import

(** Persistent state for the Discord bot, stored as JSON in
    [<home>/.prigh/discord-sessions.json] with atomic writes.

    Backwards-compatible with older flat channel->session JSON files as well
    as [sessions]-only JSON files. *)

module Channel_meta : sig
  type t =
    { session_id : string
    ; owner_user_id : string option
    ; guild_id : string option
    ; last_used : float
    }
  [@@deriving sexp_of, equal]
end

module Guild_config : sig
  type t =
    { guild_id : string
    ; general_channel_id : string
    ; user_categories : (string * string) list (** (user_id, category_id) *)
    }
  [@@deriving sexp_of, equal]
end

type t

val default_path : home:string -> string
val load : path:string -> t

(** Legacy convenience lookup returning just the bound [session_id]. *)
val find : t -> string -> string option

(** Full channel metadata lookup. *)
val find_channel : t -> string -> Channel_meta.t option

(** Sets or updates [session_id] for [channel_id], preserving existing
    [owner_user_id], [guild_id], and [last_used] if already present. *)
val set : t -> channel_id:string -> session_id:string -> unit

(** Sets the full metadata for [channel_id]. *)
val set_channel : t -> channel_id:string -> Channel_meta.t -> unit

(** Updates [last_used] for an existing bound channel. *)
val touch_channel : t -> channel_id:string -> now:float -> unit

val remove : t -> string -> unit
val to_alist : t -> (string * string) list

(** Returns [(channel_id, meta)] for all bound channels owned by [user_id]
    in [guild_id]. *)
val channels_for_user_in_guild
  :  t
  -> guild_id:string
  -> user_id:string
  -> (string * Channel_meta.t) list

(** Returns an already-open channel ID for [(guild_id, user_id, session_id)],
    if one exists. *)
val find_channel_for_session
  :  t
  -> guild_id:string
  -> user_id:string
  -> session_id:string
  -> string option

val find_guild : t -> string -> Guild_config.t option
val set_guild : t -> Guild_config.t -> unit
val find_user_category : t -> guild_id:string -> user_id:string -> string option

val set_user_category
  :  t
  -> guild_id:string
  -> user_id:string
  -> category_id:string
  -> unit
