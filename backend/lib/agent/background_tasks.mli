open! Core
open! Import

(** The background work of one agent: subagents (the [subagent] tool at depth
    0) and shell jobs ([bash] with [background]). They outlive the turn that
    started them, and each finished task's report is delivered to the agent
    exactly once: either through [take_undelivered]/[take_next] (as a
    message) or by [cancel_and_wait] (as a tool result). *)

(** The first line of a task or command, at most 60 characters. *)
val short_task : string -> string

(** [30s], [0.5s]. *)
val seconds_text : float -> string

module Kind : sig
  type t =
    | Subagent (** ids [a<n>] *)
    | Job (** ids [j<n>] *)
  [@@deriving sexp_of, equal]
end

module Outcome : sig
  type t =
    { status : string (** e.g. [finished], [failed], [exited 0], [killed] *)
    ; body : string
    ; is_error : bool
    }
  [@@deriving sexp_of]
end

module Task : sig
  type t

  val id : t -> string
  val kind : t -> Kind.t

  (** The subagent's task or the job's command. *)
  val label : t -> string

  (** A subagent's name ({!Subagent_name}). *)
  val name : t -> string option

  val outcome : t -> Outcome.t option
  val running : t -> bool
  val delivered : t -> bool
  val started_at : t -> float
  val finished_at : t -> float option

  (** What [run] wrote to its [on_output]. *)
  val output : t -> Output_tail.t

  (** Wait until the output byte count differs from [offset] or the task ends. *)
  val await_output : t -> offset:int -> unit

  (** A job's stdin. *)
  val input : t -> Stdin_feed.t option

  (** A subagent's messages from the user and the main agent. *)
  val inbox : t -> Subagent_inbox.t option

  (** [[<kind> <id> <status>] <label>] followed by the body. *)
  val report : t -> string
end

(** Runs a parked subagent again: [max_turns] more turns (default: its
    limit), after [message], from its caller, when given. [call_id] is the
    call it now runs for ([None]: the one that started it). *)
module Resume : sig
  type t =
    max_turns:int option
    -> message:(Subagent_inbox.From.t * string) option
    -> inbox:Subagent_inbox.t option
    -> call_id:string option
    -> cancel:Cancellation.t
    -> emit:(Agent_event.t -> unit)
    -> Outcome.t
end

(** What clients are told about tasks that are running or not yet delivered. *)
module Summary : sig
  type t =
    { id : string
    ; label : string
    ; name : string option (** a subagent's ({!Subagent_name}) *)
    ; host : string option
      (** a subagent's tool host, when not the session's active one *)
    ; running : bool
    ; status : string option (** the outcome's, once finished *)
    }
  [@@deriving sexp_of]
end

type t

module Owner : sig
  type t =
    { id : string
    ; parent : string option
    ; data_dir : string
    ; temporary : bool
    }
end

val bind_session : t -> (unit -> Owner.t) -> unit
val session : t -> Owner.t option

(** Live descendants, keyed by full subagent id. Job ids are local to each. *)
val child : t -> agent_id:string -> t option

val with_child : t -> agent_id:string -> t -> f:(unit -> 'a) -> 'a

val create
  :  env:Env.t
  -> sw:Switch.t
  -> first_subagent_id:int
  -> first_job_id:int
  -> unit
  -> t

(** New subagents get ids other than [ids] (those of a reloaded
    [Subagent_log]). *)
val avoid_subagent_ids : t -> string list -> unit

(** [emit] receives the tasks' events (the agent broadcasts them and rolls up
    their usage); [on_change] is called whenever a task starts, finishes or is
    delivered, after its state is updated. [auto_background] (default: none)
    is how many seconds a foreground command may run before it is moved to
    the background ({!run_foreground}), [None] for {!max_foreground_seconds};
    it is asked each time, so it follows the configuration.
    [on_queue_change] is called whenever a task's {!Subagent_inbox}
    changes. *)
val connect
  :  ?auto_background:(unit -> float option)
  -> ?on_queue_change:(unit -> unit)
  -> t
  -> emit:(Agent_event.t -> unit)
  -> on_change:(unit -> unit)
  -> unit

(** The longest a foreground command may block its caller, in seconds (4m50s):
    one still running then is moved to the background whatever the
    configuration says. *)
val max_foreground_seconds : float

(** When a foreground command is moved to the background: the [auto_background]
    given to {!connect}, at most {!max_foreground_seconds}. *)
val auto_background : t -> float

(** The [auto_background] given to {!connect}, for a subagent's tasks to
    follow. *)
val auto_background_setting : t -> float option

(** Starts [run] in a fiber of its own and returns the task id. [run] gets the
    id, the task's own cancellation token, the event sink (whose events also
    update a subagent's last activity) and the output sink. [inbox] is
    closed when [run] returns, before the task counts as finished. *)
val spawn
  :  ?input:Stdin_feed.t
  -> ?inbox:Subagent_inbox.t
  -> ?name:string
  -> ?host:string
       (** the tool host a subagent works on, when not the session's
           active one (its name), which [status_text] shows *)
  -> t
  -> kind:Kind.t
  -> label:string
  -> run:
       (id:string
        -> cancel:Cancellation.t
        -> emit:(Agent_event.t -> unit)
        -> on_output:(string -> unit)
        -> Outcome.t)
  -> string

module Foreground : sig
  type 'a t =
    | Finished of 'a
    | Moved of Task.t
    (** still running after [after] seconds: it became this task (with the
        next id of its kind), which keeps running and is delivered like a
        spawned one *)
end

(** Runs [run] for the calling fiber, in a fiber of the tasks' switch, and
    waits for it up to [after] seconds. Until then its output goes to
    [on_output] (and is kept), and [cancel] cancels it (the call then waits
    for it to end). If it is still running then, it is moved to the
    background without being restarted: a task whose output so far is
    [run]'s, whose outcome is [outcome] of [run]'s result, and whose
    cancellation (for [cancel]/[job_kill]) is [run]'s. Exceptions [run]
    raises before that are raised here. *)
val run_foreground
  :  ?input:Stdin_feed.t
  -> t
  -> kind:Kind.t
  -> label:string
  -> after:float
  -> cancel:Cancellation.t
  -> on_output:(string -> unit)
  -> run:(cancel:Cancellation.t -> on_output:(string -> unit) -> 'a)
  -> outcome:('a -> output:Output_tail.t -> Outcome.t)
  -> 'a Foreground.t

(** Every task of [kind], oldest first. *)
val tasks : t -> kind:Kind.t -> Task.t list

val find : t -> kind:Kind.t -> string -> Task.t Or_error.t

(** Read-only inspection includes completed subagent runs. *)
val inspect_jobs : t -> agent_id:string option -> Task.t list Or_error.t

val inspect_job : t -> agent_id:string option -> string -> Task.t Or_error.t
val job_status : t -> agent_id:string option -> string Or_error.t

(** Of [kind], or of any kind. *)
val has_running : ?kind:Kind.t -> t -> bool

(** Running tasks of any kind. *)
val running_count : t -> int

val summaries : t -> kind:Kind.t -> Summary.t list

(** Finished tasks of any kind not delivered yet, oldest first; marks them
    delivered. *)
val take_undelivered : t -> Task.t list

val has_undelivered : t -> bool

(** One user message carrying the reports of [tasks]. *)
val delivery_message : Task.t list -> Message.t

(** One user message carrying [reports], each like {!Task.report}'s. *)
val reports_message : string list -> Message.t

(** [take_undelivered], but when nothing is undelivered and tasks are
    running, it first blocks until one of them finishes (or [cancel], or
    [interrupt] returns). [[]] when nothing is running, on [cancel] or on
    [interrupt]. *)
val take_next
  :  ?interrupt:(unit -> unit)
  -> t
  -> cancel:Cancellation.t
  -> Task.t list

(** A running subagent's inbox, or an error saying what to do instead (it
    finished, it is unknown, it is a subagent's own). *)
val inbox_of : t -> string -> Subagent_inbox.t Or_error.t

(** Queues a message for a running subagent ({!inbox_of}). The user's
    message to a background subagent that finished, its report delivered,
    runs it again with the message instead (a chat with it): it does not
    report to the main agent again. *)
val send
  :  t
  -> id:string
  -> Steer_queue.Kind.t
  -> from:Subagent_inbox.From.t
  -> string
  -> unit Or_error.t

(** The subagents with queued messages, oldest first. *)
val queues : t -> Subagent_inbox.Listing.t list

(** {2 Continuable subagents}

    A subagent that finished, failed, or stopped at its turn limit is parked
    with what it needs to carry on: [subagent_continue] runs it again (with
    a follow-up message and/or more turns). A background one keeps its task
    (and id), which runs again and reports again; a synchronous one (a
    subagent's own, parked in its caller's tasks) is run by its caller.
    Cancelling it, {!cancel_all} and {!forget_finished} free it. A
    background subagent that finished can also be chatted with by the user
    ({!send}). *)

val park : t -> string -> out_of_turns:bool -> Resume.t -> unit

(** Parked and continuable by [subagent_continue]. *)
val is_parked : t -> string -> bool

(** Unparks [id]: a background subagent's task runs it again ([`Restarted]:
    it is running, and reports again when it finishes); one without a task
    is returned to run ([`Run_here]). The error says why it cannot be
    continued, and which can. *)
val continue_
  :  t
  -> string
  -> max_turns:int option
  -> message:string option
  -> [ `Restarted | `Run_here of Resume.t ] Or_error.t

(** Requests cancellation; the task still finishes and is delivered as
    usual. A parked subagent is freed. *)
val cancel : t -> kind:Kind.t -> string -> unit Or_error.t

(** Cancels [id], waits for it to finish and marks it delivered. *)
val cancel_and_wait
  :  t
  -> kind:Kind.t
  -> string
  -> cancel:Cancellation.t
  -> Task.t Or_error.t

(** Cancels every running task. With [discard], every task is marked
    delivered so nothing reaches the agent. *)
val cancel_all : ?discard:bool -> t -> unit

(** Drops every finished task (for a session replaced in place, so its
    tasks are not listed in the next one). *)
val forget_finished : t -> unit

(** Blocks until no task is running. *)
val wait_all : t -> unit

(** A table of every task of [kind]: id, state, elapsed seconds, label, and
    the last activity (subagents) or output size and last line (jobs). *)
val status_text : t -> kind:Kind.t -> string

module For_testing : sig
  (** What {!status_text} adds to a running task's last activity: for a
      subagent inside a tool call for a minute or more, how long, how long
      without output, and after 10 minutes without output that it may be
      stuck; for a job, how long without output (a minute or more). *)
  val stall_text
    :  kind:Kind.t
    -> now:float
    -> in_call_since:float option
    -> output_at:float
    -> string
end
