open! Core
open! Import

(** What a composer session tells an external agent that takes it over: on
    a switch of adapter (Codex, Claude Code, an ACP agent) or tool host, or
    when its thread cannot be resumed. Not a summary written by a model but
    a selection of the session's own messages, verbatim, within a token
    budget, under a fixed header that names where the session came from,
    what was left out and how to read it (the [sessions] tool prigh offers
    the agent). Historical material is marked as context, not a request.

    The target gets everything ([Full]) when it has no thread on this host
    yet, else only what came after its last turn ([Since]). *)

module Strategy : sig
  type t =
    | Full
    | Since of { entry : string (** the last entry the target saw *) }
  [@@deriving sexp_of, equal]
end

type t =
  { text : string
  ; strategy : Strategy.t
  ; covered : (int * int) option
    (** the first and last message index (as the [sessions] tool's [read]
        counts them) considered *)
  ; included : int list (** the message indices quoted, oldest first *)
  ; omitted : int list (** considered but left out, oldest first *)
  ; tokens : int (** estimated size of [text] *)
  }
[@@deriving sexp_of]

(** 24k tokens. *)
val default_budget : int

(** 10k tokens, a fork's default: its task says what it is for, so it
    leans on the latest messages. *)
val fork_budget : int

(** A session forked for a subagent: a temporary copy of [parent]'s messages,
    with the same indices. *)
module Fork : sig
  type t = { parent : string option (** its id; [None]: not readable *) }
  [@@deriving sexp_of, equal]
end

(** What a runner's first handoff comes from: the engine the session ran on,
    and whether the session is a fork. *)
module Origin : sig
  type t =
    { engine : Engine_choice.t
    ; fork : Fork.t option
    }
  [@@deriving sexp_of, equal]
end

(** Whether [adapter] needs a handoff at all: prigh's own harness reads the
    session's messages itself. *)
val needed : Adapter_id.t -> bool

(** The handoff for [to_] on [host] in [cwd]; [None] when there is nothing
    it has not seen. [from] is the engine the session ran on until now
    ([None]: none yet); [from_host] and [from_cwd] default to those of the
    session's latest external thread. [fresh]: [to_]'s thread is new (its
    recorded one could not be continued), so it gets the whole session
    whatever it saw before (default: false). The last [pending] messages
    (default: 0) are the prompts the handoff goes with: left out. The active
    plan is given to a newcomer, and to a returning thread only when it
    changed since. Its messages are read back with the [sessions] tool in
    the session itself, or for a [fork] (whose [budget] defaults to
    {!fork_budget}) in its parent; a temporary session's are not readable. *)
val build
  :  session:Session.t
  -> from:Engine_choice.t option
  -> ?fresh:bool
  -> ?pending:int
  -> ?from_host:string
  -> ?from_cwd:string
  -> ?fork:Fork.t
  -> to_:Adapter_id.t
  -> host:string
  -> cwd:string
  -> ?budget:int
  -> unit
  -> t option
