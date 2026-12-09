open! Core
open! Import

(** The [bash] tool. With [background] (when the context has background
    tasks: a subagent's are its own) it starts a job that runs the command
    through the context's executor, i.e. on the active tool host, and returns
    at once. Without it, a command still running after
    {!Background_tasks.auto_background} seconds (or the context's
    [wait_limit], if sooner) becomes such a job (its output so far kept, its
    process left running, its timeout at most an hour) and the call returns:
    a foreground call never blocks for more than
    {!Background_tasks.max_foreground_seconds}. *)

val tool : Tool.t

(** Saves a long output in full where the model can read it (under
    [$TMPDIR/prigh-output-<uid>/], a directory only this user can enter, in
    a file only they can read; kept for 7 days) and returns its path. Raises
    if that directory is a symlink or another user's. *)
val save_output : Tool.Context.t -> string -> string

(** The paths of saved outputs ({!save_output}) a result's text mentions. *)
val output_paths : string -> string list

(** Whether [path] is in this process's own output directory. *)
val is_own_output : string -> bool

(** [bash] for subagents: its [background] parameter says that they finish
    only once their jobs have exited. *)
val subagent_tool : Tool.t

(** Whether this call starts a job rather than running the command. *)
val starts_job : Tool.Context.t -> Json.t -> bool

(** Whether this call must run in the backend rather than be forwarded to
    the tool host: it starts a job, or it is a foreground call that is moved
    to the background (a job) if it is still running after
    {!Background_tasks.auto_background} seconds, as every one is where the
    context has background tasks. Either way the command itself then runs
    through the context's executor, on the host. *)
val runs_in_backend : Tool.Context.t -> Json.t -> bool

(** When a foreground call is moved to the background, if it is. *)
val auto_background : Tool.Context.t -> Json.t -> float option

(** The arguments of a foreground call that cannot be moved to the
    background (on another host than the active one, with [on_host]): its
    timeout at most how long the caller may be blocked
    ({!Background_tasks.max_foreground_seconds}, or less as its [wait_limit]
    says). *)
val unmovable_arguments : Tool.Context.t -> Json.t -> Json.t

(** The job id in the result of a call that was moved to the background. *)
val moved_job_id : string -> string option

(** Starts a job for [command]. [run] runs it in the foreground (with
    [foreground_arguments]), its stdin fed from [stdin] (the task's
    {!Background_tasks.Task.input}, for [job_input]; closed at once, and
    [job_input] refused, unless [keep_stdin]), and its output goes to
    [on_output]; the outcome's status is read from the result's trailer
    ([exited N], [killed], ...). *)
val start_job
  :  ?keep_stdin:bool
  -> Background_tasks.t
  -> command:string
  -> run:
       (id:string
        -> cancel:Cancellation.t
        -> stdin:Stdin_feed.t
        -> on_output:(string -> unit)
        -> Tool_result.t)
  -> string

(** The arguments of a background job's foreground run: [background] and
    [stdin] dropped, and no timeout unless one was given. *)
val foreground_arguments : Json.t -> Json.t

(** The outcome of a finished job from its foreground result and output. *)
val job_outcome
  :  Tool_result.t
  -> output:Output_tail.t
  -> Background_tasks.Outcome.t

module For_testing : sig
  (** [save_output] in [tmp] rather than [$TMPDIR]. *)
  val save_output : tmp:string -> call_id:string -> string -> string
end

(** How long a host running [bash] with these arguments may take to answer,
    in seconds: their timeout and a grace for the kill and the network
    ([None] without a timeout). *)
val host_deadline : Json.t -> float option
