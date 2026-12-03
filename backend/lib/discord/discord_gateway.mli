open! Core
open! Import

(** Discord Gateway v10 WebSocket client and JSON codec. *)

(** [GUILDS (1) | GUILD_MESSAGES (512) | DIRECT_MESSAGES (4096) |
    MESSAGE_CONTENT (32768)] = 37377. *)
val default_intents : int

module Ready : sig
  type t =
    { bot_user_id : string
    ; application_id : string option
    ; session_id : string
    ; resume_gateway_url : string option
    }
  [@@deriving sexp_of, equal]
end

module Message_create : sig
  type t =
    { id : string
    ; channel_id : string
    ; guild_id : string option
    ; author_id : string
    ; author_username : string
    ; author_is_bot : bool
    ; content : string
    }
  [@@deriving sexp_of, equal]
end

module Codec : sig
  module Payload : sig
    type t =
      | Hello of { heartbeat_interval_ms : int }
      | Heartbeat of int option
      | Heartbeat_ack
      | Reconnect
      | Invalid_session of { resumable : bool }
      | Dispatch of
          { seq : int
          ; event_type : string
          ; data : Json.t
          }
      | Unknown of int
    [@@deriving sexp_of]
  end

  val encode_identify : token:string -> intents:int -> string
  val encode_resume : token:string -> session_id:string -> seq:int -> string
  val encode_heartbeat : int option -> string
  val decode_payload : string -> Payload.t Or_error.t
  val parse_ready : Json.t -> Ready.t Or_error.t
  val parse_message_create : Json.t -> Message_create.t Or_error.t
  val parse_thread_ids_from_guild_create : Json.t -> string list
  val parse_thread_id_from_thread_create : Json.t -> string option
end

(** Connects to the Discord Gateway, maintains heartbeats, resumes or
    re-identifies on disconnect with exponential backoff, and dispatches
    events to callbacks (each [on_message] runs in its own fiber). Returns
    only when [sw] is cancelled. *)
val run
  :  env:Env.t
  -> sw:Switch.t
  -> token:string
  -> ?intents:int
  -> log:(string -> unit)
  -> on_ready:(Ready.t -> unit)
  -> on_thread:(string -> unit)
  -> on_message:(bot_user_id:string -> Message_create.t -> unit)
  -> on_interaction:(bot_user_id:string -> Discord_commands.interaction -> unit)
  -> unit
  -> unit
