open! Core
open! Import

(** What a tool host reports about its MCP servers ([$mcp_servers]), and
    the prigh tools made from it. *)

module Status : sig
  type t =
    | Ready
    | Failed of string
    | Needs_approval
    | Needs_sign_in of string
  [@@deriving sexp_of]
end

module Server : sig
  type t =
    { name : string
    ; source : string
    ; project : bool
    ; status : Status.t
    ; tools : Mcp_client.Tool.t list
    ; url : string option (** an HTTP server's *)
    ; oauth : Mcp_config.Oauth.t option (** its configured client *)
    }
  [@@deriving sexp_of]
end

module Listing : sig
  type t =
    { servers : Server.t list
    ; problems : string list
    }
  [@@deriving sexp_of]

  val empty : t
  val of_hub : Mcp_hub.Server_status.t list * string list -> t
  val to_json : t -> Json.t
  val of_json : Json.t -> t Or_error.t

  (** The RPC's [list_mcp] result: tools under their prigh names, an HTTP
      server's [url] and whether the user is [signed_in] to it (never the
      OAuth client's configuration). *)
  val to_rpc_json : ?signed_in:(string -> bool) -> t -> Json.t

  (** [t] with the tools [previous] listed for each server that has failed
      or needs a sign-in now, so that the tools offered stay the same (and
      the prompt cache valid) while it is down: calling one says that it is
      down and what to do. *)
  val keep_tools : t -> previous:t -> t

  (** One line per problem, failed server and server awaiting approval or a
      sign-in, each saying what to do. *)
  val notices : t -> string list
end

(** [mcp__SERVER__TOOL], with characters providers reject replaced by [_]
    and cut to 64 characters. *)
val tool_name : server:string -> tool:string -> string

(** The tools of the servers that are not awaiting approval (a failed one
    lists none, unless {!Listing.keep_tools} kept them), in the listing's
    order; [call] runs one on the host, its text bounded as prigh's own
    tools bound theirs ({!Truncate.head_and_tail}). Names that collide after
    sanitising keep the first. *)
val tools
  :  Listing.t
  -> call:
       (Tool.Context.t
        -> source:string
        -> server:string
        -> tool:string
        -> Json.t
        -> Tool_result.t)
  -> Tool.t list
