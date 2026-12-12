open! Core
open! Import

(** Calls of prigh's tools over MCP in a harness's running turn, by tool
    name, in order, each with a value: an MCP call carries no id the
    harness's events share, so a call is matched by its tool (as the
    harness's event names it, {!Canonical_tool}) and its arguments (as JSON,
    key order aside), or else, with [~oldest], the tool's oldest. *)

type 'a t

val create : unit -> 'a t
val clear : _ t -> unit
val is_empty : _ t -> bool
val add : 'a t -> tool:string -> args:Json.t -> 'a -> unit

(** Removes and returns the value of [tool]'s call with [args] (or, with
    [oldest], its oldest call when none has them). *)
val take : ?oldest:bool -> 'a t -> tool:string -> args:Json.t -> 'a option
