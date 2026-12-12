open! Core
open! Import

(** How full an external agent's context is, as its runner saw it: the
    rules by which what the agent reports during a turn, or its silence,
    become the size prigh shows and compacts by. *)

type t =
  { tokens : int option
    (** [None]: nothing known in this process (the session's record
        stands, {!Session.context_tokens}) *)
  ; window : int option
  }
[@@deriving sexp_of, equal]

(** Nothing known. *)
val unknown : t

(** It reported its usage: the size and window it gave, if it did. *)
val usage : t -> context_tokens:int option -> context_window:int option -> t

(** It compacted its own context: the size it gave after, if it did. *)
val compacted : t -> tokens_after:int option -> t

(** How a turn ended, for {!end_turn}. *)
module Turn : sig
  type t =
    | Ran (** a prompt's, or one the agent started *)
    | Compaction of { succeeded : bool }
    (** its compact command's: the input of its requests is from before *)
end

(** After a turn: the size it gave during it ([during], as fed by {!usage}
    and {!compacted} from {!unknown}); else, for a [Ran] turn, the input of
    its last request since it last compacted ([last_input]) when no more
    than [estimate ()] (Antigravity's sums the turn's requests); else, unless
    its compaction failed (which leaves it over its threshold: [before]),
    [estimate ()], what the session says it holds
    ({!Session.agent_context_estimate}). *)
val end_turn
  :  before:t
  -> during:t
  -> last_input:int option
  -> Turn.t
  -> estimate:(unit -> int)
  -> t

(** How full a turn in which the agent compacted its context left it, as
    recorded ({!Session.record_agent_compaction}): the size it gave, else
    the input of a request since ([last_input], of a prompt's turn: on its
    compact command's, that is the request it compacted with); [None]:
    unknown. *)
val after_compaction : during:t -> last_input:int option -> Turn.t -> int option

(** The tokens known, else [session ()]. *)
val tokens : t -> session:(unit -> int option) -> int option
