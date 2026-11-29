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

val run : env:Env.t -> sw:Switch.t -> log:(string -> unit) -> Config.t -> unit
