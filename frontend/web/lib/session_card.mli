open! Core
open! Import

(** The desktop activity popover and the phone sheet share visibility.
    The desktop history groups and the phone sections fold independently. *)

module Section : sig
  type t =
    | Parents
    | Subagents
    | Ended (** the finished and failed subagents, in one row *)
    | Jobs
    | Ended_jobs (** the jobs that exited or were killed, in one row *)
    | History
    | Failed
    | Finished
    | Worktrees
  [@@deriving sexp_of, equal]
end

module Action : sig
  type t =
    | Fold of Section.t (** fold or unfold it *)
    | Toggle_pin
    | Sheet of bool (** open or close activity, resetting desktop history *)
  [@@deriving sexp_of]
end

type t =
  { subagents_open : bool
  ; ended_open : bool
  ; jobs_open : bool
  ; ended_jobs_open : bool
  ; worktrees_open : bool
  ; history_open : bool
  ; failed_open : bool
  ; finished_open : bool
  ; sheet : bool
  ; pinned : bool
  }
[@@deriving sexp_of, equal]

(** The subagents and jobs unfolded (the running ones; those that ended in
    one folded row each), the worktrees folded, the sheet closed. *)
val default : t

(** Another session's: the ended subagents and jobs folded again, the sheet
    closed. *)
val for_session : t -> t

(** Yield to another panel unless pinned. *)
val dismiss : t -> t

val is_open : t -> Section.t -> bool
val apply : t -> Action.t -> t

(** What a subagent is doing, as its row says it: ["thinking…"] (between
    tools), ["working…"] (in a tool), or how long ago it finished
    (["now"], ["2m"], ["3h"]), ["failed 2m"] when it failed. *)
module Activity : sig
  type t =
    | Thinking
    | Working
    | Finished of
        { failed : bool
        ; ago : string
        }
  [@@deriving sexp_of, equal]

  val of_agent : Agents.Agent.t -> now:Time_ns.t -> t
  val to_string : t -> string
  val running : t -> bool
end

(** How a background job stands, as its row says it. *)
module Job_state : sig
  type t =
    | Running
    | Done (** exited 0 *)
    | Killed
    | Failed of string (** ["exit 2"], or ["failed"] when it did not run *)
  [@@deriving sexp_of, equal]

  val of_job : Agents.Job.t -> t

  (** With how long it ran (its elapsed time), unless it ended within a
      second: ["12s"] while it runs, ["done 3s"], ["exit 2 3s"],
      ["killed"]. *)
  val to_string : t -> elapsed:Time_ns.Span.t -> string
end
