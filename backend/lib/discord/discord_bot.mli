open! Core
open! Import

(** Main Discord bot runner bridging Discord channels/threads/DMs to a prigh
    backend via {!Prigh_rpc}, {!Discord_gateway}, and {!Discord_api}. *)

module Config : sig
  type t =
    { discord_token : string
    ; address : Backend_address.t
    ; credentials : Web_connect.Credentials.t
    ; allow_users : String.Set.t option
    ; sessions_file : string
    }
  [@@deriving sexp_of]
end

(** Pure LRU channel position calculator.

    Given [(channel_id, last_used)] pairs *before* touching
    [touched_channel_id] at [now], returns [None] if [touched_channel_id] is
    already at position 0 (or is the sole channel), avoiding redundant Discord
    API calls; otherwise returns [Some positions] ordered by [last_used]
    descending starting at position [0]. *)
val compute_lru_positions
  :  channels:(string * float) list
  -> touched_channel_id:string
  -> now:float
  -> (string * int) list option

(** Multi-layer confirmation state machine for [/init-server] (per
    [(guild_id, user_id)], 2-minute expiry). *)
module Init_server : sig
  type t

  type start_result =
    | Rejected of string
    | Need_layer1 of string
  [@@deriving sexp_of, equal]

  type reply_result =
    | Not_pending
    | Expired of string
    | Cancelled of string
    | Rejected of string
    | Need_layer2 of string
    | Confirmed of
        { guild_id : string
        ; guild_name : string
        }
  [@@deriving sexp_of, equal]

  val create : unit -> t

  val start
    :  t
    -> guild:Discord_api.Guild.t
    -> channels:Discord_api.Channel.t list
    -> user_id:string
    -> already_initialized:bool
    -> force:bool
    -> now:float
    -> start_result

  val handle_reply
    :  t
    -> guild_id:string
    -> user_id:string
    -> content:string
    -> now:float
    -> reply_result
end

val run : env:Env.t -> sw:Switch.t -> log:(string -> unit) -> Config.t -> unit
