open! Core
open! Import

(** Wire encoding for the frontend: plain tagged JSON objects rather than the
    derived [["Ctor", ...]] form. *)

val message : Message.t -> Json.t

(** [message] with ["at"], milliseconds since the epoch, when known. *)
val timed_message : Timed_message.t -> Json.t

val delta : Assistant_event.t -> block:int -> Json.t
val state : Agent.State.t -> Json.t

(** What [trim] or [untrim] took out or brought back: [{messages, tokens}]. *)
val trim_result : Session.Trim.t -> Json.t

(** A range out of the context ([get_state]'s [hidden], and what
    [trim_after], [delete], [untrim] and [undelete] answer): [{entry, kind:
    trim_before|trim_after|deleted, message, through?, messages, tokens,
    at?, divider?}]; [message] is the entry id of the message it is about,
    [entry] the one to undo. *)
val hidden : Session.Hidden.t -> Json.t

(** [{"name", "text", "on": "stop", "max_repeats", "repeats"}] or [{"name",
    "text", "every_turns"}]; [repeats]: the times it fired in a row, from
    [stops] (see [Agent.State.reminder_stops]). *)
val reminder : stops:int -> Reminder.t -> Json.t

val config : Config.t -> Json.t

(** [{id, root, path, first, last, anchor, status: open|resolved, thread:
    [{author: user|agent, text, at_ms, delivered, proposal?: {edits:
    [{old_text, new_text}], state: pending|accepted|rejected|failed,
    error?}}]}]. *)
val review_comment : Review_comment.t -> Json.t

(** [{comments, approvals: [{root?, path, hash}], snapshots: [{root, path,
    action, by?, at_ms, content: {kind: text|absent|binary|too_large, md5?,
    bytes?}}]}] ([root] missing: approved before worktrees were told apart,
    in the session's repository; [snapshots] by file, each file's oldest
    first, without their texts). *)
val review : Review_state.t -> Json.t

(** [{path, index, snapshot, current, changed, added, removed, diff, note?}]:
    a snapshot and contents as in [review]'s [snapshots]. *)
val review_since : Review_state.Since.t -> Json.t

val model : Model.t -> Json.t

(** A job for [list_jobs]: id, command, running, exit, delivered, start
    and end times in epoch milliseconds, elapsed
    seconds, bytes and last output line. *)
val job : now:float -> Background_tasks.Task.t -> Json.t

val job_detail
  :  now:float
  -> agent_id:string option
  -> Background_tasks.Task.t
  -> Json.t

(** With [repo] when it is known ([null]: not in a repository) and the
    worktrees made for its subagents. *)
val session_summary : Session.Summary.t -> Json.t

val session_stats : Agent.Session_stats.t -> Json.t

(** [{summary; level; spans}] (the span count), and [perfetto] (the Chrome
    trace event format) when asked. *)
val trace_report : Trace_report.Report.t -> perfetto:bool -> Json.t

val entry : Session.Entry.t -> Json.t
val thinking : Thinking.t -> Json.t
val thinking_of_string : string -> Thinking.t Or_error.t
(** [shared]: the logins other users share with the client's user (each
    provider gets its own); [shareable]: the user may share their logins
    (each built-in provider's says so). *)
val auth_status
  :  ?shared:Account_shares.Shared.t list
  -> ?shareable:bool
  -> ?usage:(Provider_id.t -> Account_ref.t -> Account_ledger.Periods.t)
       (** what ran on a login (for a shared one, the user's own use), as
           each account's [usage] when anything did in the last 30 days *)
  -> Provider_auth.Status.t
  -> Json.t

(** [("type", "event"); ("event", name); ...fields]. With [now] (seconds),
    the messages of [message_start] and [message_end] events, also nested in
    [subagent] ones, carry it as their ["at"]: a [message_end] is sent as its
    message is appended to the session, so it agrees with [get_messages]
    (and [get_subagent]) to within milliseconds. A [message_update] carries
    only its delta (and the stream's id and the delta's [seq]), unless
    [resync]: then also the whole message so far ([partial]), for a client
    that has not followed the stream from its start. *)
val event : ?now:float -> ?resync:bool -> Agent.Event.t -> Json.t

(** [("type", "event"); ("event", "auth"); ("kind", ...); ...fields]. *)
val login_event : Login_manager.Event.t -> Json.t

(** Times are milliseconds since the epoch ([*_ms]); [stale]: finished
    before the session's latest run started. *)
val subagent_summary : Subagent_log.Summary.t -> Json.t

(** [{"subagent": summary, "messages": transcript}]. *)
val subagent : Subagent_log.Summary.t * Timed_message.t list -> Json.t

(** [{"steer_texts", "follow_up_texts", "interrupt_id"?, "agents": [{agent_id, steer_texts,
    follow_up_texts}], "confirms": [{call_id, agent_id, name, summary,
    rules}], "questions": [{call_id, questions}]}]. *)
val pending
  :  confirmed_client_message_ids:string list option
  -> steer:string list
  -> follow_up:string list
  -> interrupt_id:string option
  -> agents:Subagent_inbox.Listing.t list
  -> confirms:Agent.Pending_confirm.t list
  -> questions:Agent.Pending_question.t list
  -> Json.t
