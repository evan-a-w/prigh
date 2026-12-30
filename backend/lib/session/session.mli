open! Core
open! Import

(** Append-only JSONL session log forming a tree of entries. The active
    conversation is the path from the root to [head]; rewinding moves [head]
    to an earlier entry so new messages branch from there. *)

(** The tool host a session runs on (see [Agent]). *)
module Host : sig
  type t =
    { id : string
    ; name : string (** as last seen, for when it is disconnected *)
    ; pinned : bool (** chosen explicitly rather than by default *)
    }
  [@@deriving sexp, jsonaf, equal]
end

(** Where a session was before a worktree switch moved it into a worktree
    ({!home}), for switching it back. *)
module Home : sig
  type t =
    { cwd : string
    ; host : Host.t option (** [None]: the session had no host yet *)
    ; repo : Git_location.t option
      (** where [cwd] is in git, when known: its branch names it *)
    }
  [@@deriving sexp, jsonaf, equal]
end

(** Where a composer thread is forked or rolled back to: the last turn to
    keep, as the external agent names it (its turn id; the id of its last
    message, for Claude Code). *)
module Fork_point : sig
  type t =
    { turn_id : string option
    ; mark : string option
    }
  [@@deriving sexp, jsonaf, equal]
end

module Entry : sig
  module Payload : sig
    type t =
      | Message of Message.t
      | Model of
          { model : string
          ; thinking : Thinking.t
          ; account : string option [@jsonaf.option] [@sexp.option]
          ; compact_percent : int option [@jsonaf.option] [@sexp.option]
          }
      | Compaction of
          { summary : string
          ; kept_from : string
            (** id of the first entry retained after the summary *)
          ; pinned : Pinned_messages.t
            (** messages before [kept_from] carried ahead of the summary:
                the user's own, and their latest as it is, when the
                compaction falls in the middle of the work on it *)
          }
      | Masked of { through : string }
      (** observation masking ({!Observation_mask}): the messages of the
          active path up to the entry [through] are sent masked from here
          on; the last one on the path counts *)
      | Name of { name : string }
      | Description of
          { text : string
          ; native : bool
                [@jsonaf.default false]
                [@jsonaf_drop_default.equal]
                [@sexp.default false]
                [@sexp_drop_default.equal]
          }
      (** model-written or external-harness one-line summary, see
          [Session_description] *)
      | Cwd of
          { cwd : string
          ; host : Host.t option
            (** where [cwd] is: from here on the session runs there;
                absent before a session has a host, and in files written
                before hosts were recorded *)
          }
      | System_prompt of { text : string }
      | Goal of { goal : Goal.t option } (** [None]: cleared *)
      | Reminders of { reminders : Reminder.t list }
      (** the session's reminders from here on, all of them *)
      | Budget of { usd : float option }
      (** the session's cost budget; [None]: none, overriding the default *)
      | Approval of
          { mode : string (** an [Approval_mode] *)
          ; plan : bool
          ; chat : bool
          }
      (** Approval and plan mode. [chat] is only true in legacy sessions. *)
      | Allow_rule of { rule : string }
      | Allowed_call of Allowed_call.t
      (** an [Approval_rule] the user allowed for the session *)
      | Forget_allowed_call of { call : Allowed_call.Call.t option }
      (** the [allowed_call] entries for [call] no longer count; [None]: none
          of those before it *)
      | Archived of { archived : bool }
      (** archived or unarchived by hand (see {!Summary.is_archived}); not
          copied by [fork] *)
      | Pinned of { pinned : bool }
      (** pinned or unpinned by hand: the last one on any branch counts (see
          {!pinned}); not copied by [fork] *)
      | Spend of
          { usage : Usage.t
          ; cost_usd : float
          ; purpose : string option [@jsonaf.option] [@sexp.option]
            (** what it was for, when it is not a subagent, compaction or
                [btw]: ["approval"] for the approval model ({!Approval_judge}) *)
          }
      (** spend the messages do not record: a subagent's response, a
          compaction, a [btw] answer *)
      | Session_work of Session_tree.t
      | Resume_at of { at : float option }
      (** a run scheduled to resume when a usage limit resets (seconds since
          the epoch); [None]: no longer *)
      | Told_environment of Told_environment.t
      (** what the model was last told about its environment, see
          {!told_environment} *)
      | Review of Review_state.Change.t
      (** a change to the review of the working tree: a comment, an
          approval; see {!review} *)
      | Repo of
          { cwd : string
          ; repo : Git_location.t option (** [None]: not in a repository *)
          } (** where [cwd] is in git, found on its host (see {!repo}) *)
      | Agent_worktree of Agent_worktree.t
      (** a worktree made for one of its subagents; not copied by [fork] *)
      | Worktree of Session_worktree.t
      (** a worktree it made or checked a pull request out in (those it
          moves into are its [Repo] entries') *)
      | Worktree_removed of { path : string }
      (** the worktree at [path] was removed: none of its worktrees
          ({!worktrees}) any more *)
      | Home of { home : Home.t option }
      (** where a worktree switch took it from; [None]: cleared (it went
          back, or elsewhere). Like [Cwd], the last one on any branch
          counts. *)
      | Transcript_filter of { filter : string option }
      (** which kinds of the transcript prigh-web shows for the session,
          opaque here; [None]: everything. The last one on any branch
          counts; [fork] copies it. *)
      | Trim of { before : string }
      (** from here on the model's context starts at the message [before]
          (one of the user's): what comes before it is dropped (see
          {!messages}) *)
      | Untrim (** cancels the latest [Trim] or [Trim_after] in effect *)
      | Trim_after of
          { after : string
          ; through : string
          }
      (** from here on the messages after [after] up to [through] (the
          newest when it was made) are dropped from the model's context;
          those that come later stay in it *)
      | Delete of { message : string }
      (** from here on the message [message] is out of the model's context,
          and so are the results of its tool calls *)
      | Restore of { entry : string }
      (** cancels the [Trim], [Trim_after] or [Delete] entry [entry] *)
      | Engine of
          { engine : string (** an [Engine_id] *)
          ; adapter : string option [@jsonaf.option] [@sexp.option]
            (** an [Adapter_id], for the composer *)
          ; antigravity_login : string option [@jsonaf.option] [@sexp.option]
          }
      (** the engine the session runs on from here on, see {!engine}; absent
          from harness sessions (all of those from before engines) *)
      | Thread of
          { adapter : string
          ; host : string (** the [Host.id] the external agent ran on *)
          ; thread_id : string (** its own id of the conversation *)
          ; cwd : string
          ; fork_from : Fork_point.t option [@jsonaf.option] [@sexp.option]
            (** the session is to continue a fork of [thread_id] (another
                session's) at this point, not [thread_id] itself *)
          }
      (** the composer's adapter reported its thread, see {!threads}; not
          copied by [fork], so a fork never writes to its parent's thread *)
      | External_turn of
          { thread_id : string
          ; turn_id : string
          ; through : string (** the last entry of the turn *)
          ; first_turn_id : string option [@jsonaf.option] [@sexp.option]
            (** the agent's first turn of the run, when it took several *)
          ; mark : string option [@jsonaf.option] [@sexp.option]
            (** where its conversation ended (Claude Code: its last message) *)
          ; before : string option [@jsonaf.option] [@sexp.option]
            (** the checkpoint of the files before the run ({!Checkpoint}) *)
          ; after : string option [@jsonaf.option] [@sexp.option]
            (** ... and after it *)
          ; cost_total : float option [@jsonaf.option] [@sexp.option]
            (** the running cost total the agent reported after it *)
          }
      (** an external agent's turn, for mapping rewinds onto its history;
          not copied by [fork] *)
      | Handoff of
          { from_adapter : string option [@jsonaf.option] [@sexp.option]
          ; to_adapter : string
          ; text : string
          }
      (** the summary of the session pushed to [to_adapter] when it took
          over (another adapter or host, a thread that could not resume);
          [from_adapter] is an [Adapter_id], or [harness] after prigh's
          harness engine *)
      | Agent_compacted of
          { tokens_after : int option [@jsonaf.option] [@sexp.option] }
      (** recorded at the end of a turn in which the external agent compacted
          its own context (its compact command, or on its own): from here it
          holds what it kept, [tokens_after] tokens at the end of that turn
          when known, and what comes after ({!context_tokens}) *)
    [@@deriving sexp, jsonaf]
  end

  type t =
    { id : string
    ; parent : string option
    ; at : float option
      (** when it was appended (seconds since the epoch); absent in files
          written before entries recorded it *)
    ; payload : Payload.t
    }
  [@@deriving sexp, jsonaf]
end

type t

(** Nothing is written until the session has a message or a name; an
    abandoned empty session leaves no file. A [temporary] one (default:
    false) writes nothing at all, until {!keep}. *)
val create
  :  dir:string
  -> cwd:string
  -> ?parent:string
  -> ?temporary:bool
  -> unit
  -> t

val temporary : t -> bool

(** Makes a temporary session a normal one: its file is written now, with
    everything so far, if it has anything worth saving (else on the first
    such line, as for any session). *)
val keep : t -> unit

(** Lines it cannot read (a torn last line, kinds of entries from a newer
    prigh) are skipped, with a warning each in {!skipped}; the entries after
    an unreadable entry stay on the path through it, and the next append
    starts on a new line. Fails only without a readable header. [yield] is
    called every few hundred kilobytes parsed. *)
val load : ?yield:(unit -> unit) -> string -> t Or_error.t

(** As [load], opening and reading each 64 KiB chunk on a worker. The
    shared parse finishes even if the initiating fibre is cancelled. *)
val load_eio : string -> t Or_error.t

(** Why [load] skipped lines, one warning each. *)
val skipped : t -> string list

(** Where the line of the entry [id] starts in the session's file, once it
    is written there. *)
val entry_offset : t -> string -> int option

(** The entry whose line starts at [offset] in the session file [path]
    ({!entry_offset}), if there is one. *)
val read_entry_at : string -> offset:int -> Entry.t option

(** Whether its file was written and has been deleted since. *)
val gone : t -> bool

(** Whether the file at [path] exists yet. *)
val persisted : t -> bool

val id : t -> string
val path : t -> string
val cwd : t -> string

(** The host of the last [cwd] entry that has one. *)
val host : t -> Host.t option

(** The last [cwd] on each host, by [Host.id]. *)
val host_cwds : t -> string String.Map.t

val parent : t -> string option
val head : t -> string option
val entries : t -> Entry.t list
val created_at : t -> string
val updated_at : t -> string

(** Seconds from [created_at] to the last modification (or now, when the file
    has not been written since creation). *)
val duration_seconds : t -> float

(** Last [name] entry written to the file. *)
val name : t -> string option

(** Last [description] entry written to the file. *)
val description : t -> string option

(** Entries on the active path, root first. *)
val active_path : t -> Entry.t list

(** Messages for the next model request: those on the active path, folded
    in order: a compaction's summary replaces everything before its
    [kept_from] in the context so far, preceded by the compaction's pinned
    messages; a trim drops everything before its message (the summary and
    the pinned messages too, when it cuts into a compaction's kept part), a
    trim after a message what comes after it up to its [through], a
    deletion its message and the results of that message's tool calls. An
    untrim cancels the latest trim in effect, a restore the entry it names:
    what they took out comes back, in front of the context as it is now for
    a trim before a message (a compaction after a trim summarised only what
    came after it), else where it was; but for what another range in effect
    would have taken out, which stays out. Those up to the last [Masked]
    entry's [through] are masked ({!Observation_mask.mask}). The others
    ([timed_messages], [identified_messages]) are what the user sees: not
    masked. *)
val messages : t -> Message.t list

(** {!messages} that came after the latest [forget_allowed_call] forgetting
    them all (all of them when there is none): those that still permit the
    hosts they name ([on_host]). *)
val messages_since_forget_all : t -> Message.t list

module Trim : sig
  type t =
    { before : string
      (** the entry id of the message the context starts at, the latest
          trim's *)
    ; messages : int
    ; tokens : int (** estimated ({!Message.estimate_tokens}) *)
    ; at : float option (** when the latest trim was made *)
    }
  [@@deriving sexp_of]
end

(** What is out of the model's context: a range of messages that a trim
    (before or after a message) or a deletion took out. *)
module Hidden : sig
  module Kind : sig
    type t =
      | Trim_before of { before : string }
      | Trim_after of
          { after : string
          ; through : string
          }
      | Deleted of { message : string }
    [@@deriving sexp_of, equal]

    val is_trim : t -> bool
  end

  type t =
    { entry : string (** the entry that made it, for [undelete]/[untrim] *)
    ; kind : Kind.t
    ; messages : int (** the messages it keeps out of the context now *)
    ; tokens : int (** their estimated tokens *)
    ; at : float option
    ; divider : int option
      (** for a trim after a message: where its divider goes, as the number
          of messages of {!identified_messages} before it *)
    }
  [@@deriving sexp_of]
end

(** The trims before a message in effect on the active path: the latest
    one's point, and every one's messages and tokens. *)
val trim : t -> Trim.t option

(** The ranges in effect on the active path, oldest first. *)
val hidden : t -> Hidden.t list

(** What the trims before a message in effect dropped from the context,
    oldest first. *)
val trimmed_messages : t -> (string option * Timed_message.t) list

(** What the range [entry] (see {!Hidden.t.entry}) keeps out of the context,
    oldest first; empty if it is not in effect. *)
val hidden_messages
  :  t
  -> entry:string
  -> (string option * Timed_message.t) list

(** Drops everything before the message [before] from the context: it must
    be a user message or a reply in {!messages} other than the first, not
    after a call whose result comes after it. The context may then start
    with a reply ([Provider.Request.prepare] puts a user turn ahead of it).
    Answers what it dropped. *)
val append_trim : t -> before:string -> Trim.t Or_error.t

(** Drops everything after the message [after] from the context, up to the
    newest message: messages appended later stay in it. [after] must be in
    {!messages}, not the newest, after any compaction summary, and not a
    message whose tool calls are answered after it. *)
val append_trim_after : t -> after:string -> Hidden.t Or_error.t

(** Drops the message [message] from the context: a user or assistant
    message in {!messages} (a tool result goes with its call), with the
    results of its tool calls. *)
val append_delete : t -> message:string -> Hidden.t Or_error.t

(** Cancels the latest trim (before or after a message) in effect, or the
    one [entry] made, answering what it brought back. *)
val append_untrim : ?entry:string -> t -> Hidden.t Or_error.t

(** Cancels the latest deletion in effect, or the one [entry] made,
    answering what it brought back. *)
val append_undelete : ?entry:string -> t -> Hidden.t Or_error.t

(** The input tokens of the latest reply on the active path's request, or
    the size an external agent said it left its context at when it last
    compacted it ([Agent_compacted], 0 when it did not say), whichever came
    last; adjusted by the estimated tokens the compactions, trims, deletions
    and their undoing since took out or brought back (or, after
    [Agent_compacted], the messages since added); 0 before any reply. *)
val context_tokens : t -> int

(** The estimated tokens of an external agent's context: since it last
    compacted it ([Agent_compacted], with no compaction of prigh's since),
    the size it said it left (0 when it did not) and the messages since;
    else all the messages. *)
val agent_context_estimate : t -> int

(** The entry id of each of [messages] ([None] for a compaction summary). *)
val context_ids : t -> string option list

(** The cwd each of [messages] was appended in: the last [cwd] entry written
    before it, on any branch (the current cwd for the summary). *)
val context_cwds : t -> string list

(** A compaction summary as it appears in [messages]. *)
val summary_message : string -> Message.t

val is_summary_message : Message.t -> bool

(** The summary a {!summary_message} carries. *)
val summary_of_message : Message.t -> string option

(** [messages] with the times they were appended (none for the summary). *)
val timed_messages : t -> Timed_message.t list

(** [timed_messages], each with the id of its entry ([None] for the
    summary). *)
val identified_messages : t -> (string option * Timed_message.t) list

(** {!identified_messages} as they were when [entry] was the head: what a
    handoff's message indices count, whatever was compacted or trimmed
    since. A message the user has deleted since is [None] (its index kept);
    an error when [entry] is no longer on the current branch (rewound past),
    whose messages the user has abandoned. *)
val identified_messages_at
  :  t
  -> entry:string
  -> (string option * Timed_message.t option) list Or_error.t

(** All of its {!identified_messages} as of now, at its head; [None] for a
    temporary or an empty session. *)
val read_back : t -> Read_back.t option

val transcript : t -> Transcript.t
val model : t -> (string * Thinking.t) option

(** The account of the latest model choice. *)
val account : t -> string option

(** The latest model the session switched to, on its active path, of those
    [f] accepts (by key). *)
val last_model : t -> f:(string -> bool) -> (string * Thinking.t) option

(** The account of the latest model choice on the active path whose model
    [f] accepts. *)
val last_account : t -> f:(string -> bool) -> string option

(** The active model entry's optional auto-compaction limit, in percent. *)
val compact_percent : t -> int option

(** {2 Engines}

    Which engine a session runs on (the last [Engine] entry on the active
    path; the harness without one), and what the composer recorded of the
    external agent it drives. *)

(** An external agent's conversation, as its adapter reported it. *)
module Thread : sig
  type t =
    { adapter : string (** an [Adapter_id] *)
    ; host : string (** the [Host.id] it ran on *)
    ; thread_id : string
    ; cwd : string
    ; fork_from : Fork_point.t option
      (** to be forked at this point (from another session's thread) *)
    }
  [@@deriving sexp_of, equal]
end

(** A run of an external agent: its turns and what they did to the files. *)
module External_turn : sig
  type t =
    { thread_id : string
    ; turn_id : string (** its last turn *)
    ; through : string (** the last entry of the run *)
    ; first_turn_id : string option (** its first turn, if not [turn_id] *)
    ; mark : string option
      (** where the conversation ended, for an agent that rolls back to a
          message (Claude Code) *)
    ; before : string option (** the files' checkpoint before the run *)
    ; after : string option (** ... and after it *)
    ; cost_total : float option
      (** the running cost total its agent reported after it, to seed a
          resume (the composer's [Start.cost_total]) *)
    }
  [@@deriving sexp_of, equal]
end

(** The harness for a session with no [Engine] entry; an error for one
    naming an engine or adapter this prigh does not know (a newer one's). *)
val engine : t -> Engine_choice.t Or_error.t

val set_engine : t -> Engine_choice.t -> Entry.t

(** Antigravity's pinned account ref on the active path. This follows the
    session across engine changes, but is only read or set on Antigravity. *)
val antigravity_login : t -> string option

val set_antigravity_login : t -> string option -> unit

(** The [Thread] entries on the active path, newest first. *)
val threads : t -> Thread.t list

val record_thread : t -> Thread.t -> Entry.t

(** The [External_turn] entries on the active path (with [all]: in the
    whole file, abandoned branches too), oldest first. *)
val external_turns : ?all:bool -> t -> External_turn.t list

val record_external_turn : t -> External_turn.t -> Entry.t

val record_handoff
  :  t
  -> from_adapter:string option
  -> to_adapter:string
  -> text:string
  -> Entry.t

(** Records that the external agent compacted its own context
    ([Agent_compacted]). *)
val record_agent_compaction : t -> tokens_after:int option -> Entry.t

(** The system prompt fixed for this conversation, if one was recorded on the
    active path. *)
val system_prompt : t -> string option

val set_system_prompt : t -> text:string -> Entry.t

(** The last [goal] entry on the active path. *)
val goal : t -> Goal.t option

val set_goal : t -> Goal.t option -> Entry.t

(** The last [reminders] entry on the active path. *)
val reminders : t -> Reminder.t list

val set_reminders : t -> Reminder.t list -> Entry.t

(** Every reminder name in the file, on any branch, also those removed. *)
val reminder_names : t -> string list

(** The last [budget] entry on the active path: [None] when there is none
    (the default applies), [Some None] when it was turned off. *)
val budget : t -> float option option

val set_budget : t -> usd:float option -> Entry.t

module Mode : sig
  type t =
    { approval : string (** an [Approval_mode] *)
    ; plan : bool
    ; chat : bool
    }
  [@@deriving sexp_of, equal]
end

(** The last [approval] entry on the active path. *)
val approval : t -> Mode.t option

val set_approval : t -> mode:string -> plan:bool -> chat:bool -> Entry.t

(** The last [told_environment] entry on the active path: what the model
    was last told about its environment. [None] in sessions from before it
    was recorded. *)
val told_environment : t -> Told_environment.t option

val set_told_environment : t -> Told_environment.t -> Entry.t

(** The [review] entries of every branch, in the order written: rewinding
    keeps comments and approvals. *)
val review : t -> Review_state.t

val record_review : t -> Review_state.Change.t -> Entry.t

(** Where the session's cwd is in git, as last recorded for that cwd:
    [None] when nothing was (an older session, a host that cannot tell),
    [Some None] outside a repository. *)
val repo : t -> Git_location.t option option

val set_repo : t -> cwd:string -> Git_location.t option -> Entry.t

(** The worktrees that matter to it and were not removed since, by when
    they first did: those it made ({!add_worktree}), moved into (its [Repo]
    entries away from the main checkout) or made for its subagents. A fork
    keeps them but its parent's subagents'. *)
val worktrees : t -> Session_worktree.t list

val add_agent_worktree : t -> Agent_worktree.t -> Entry.t
val add_worktree : t -> Session_worktree.t -> Entry.t
val worktree_removed : t -> path:string -> Entry.t

(** The last [Home] entry, on any branch; [fork] copies it. *)
val home : t -> Home.t option

val set_home : t -> Home.t option -> Entry.t

(** The last [Transcript_filter] entry, on any branch. *)
val transcript_filter : t -> string option

val set_transcript_filter : t -> string option -> Entry.t

(** The [allow_rule] entries on the active path, oldest first. *)
val allow_rules : t -> string list

val add_allow_rule : t -> rule:string -> Entry.t

(** The [allowed_call] entries on the active path, oldest first, without those a
    later [forget_allowed_call] forgot. *)
val allowed_calls : t -> Allowed_call.t list

val add_allowed_call : t -> Allowed_call.t -> Entry.t

(** [None] forgets them all. *)
val forget_allowed_call : t -> Allowed_call.Call.t option -> Entry.t

(** [at] defaults to now. *)
val append_message : t -> ?at:float -> Message.t -> Entry.t

(** [account]: the login chosen for the model's provider ({!Account_id};
    [None]: its default). *)
val set_model
  :  ?account:string
  -> ?compact_percent:int
  -> t
  -> model:string
  -> thinking:Thinking.t
  -> Entry.t

val set_name : t -> name:string -> Entry.t
val set_description : ?native:bool -> t -> text:string -> Entry.t

(** Archiving a pinned session unpins it too. *)
val set_archived : t -> archived:bool -> Entry.t

(** The last [Pinned] entry, on any branch; [false] without one. *)
val pinned : t -> bool

(** Pinning a session archived by hand unarchives it too (which counts as
    activity, as unarchiving does). Returns the [Pinned] entry. *)
val set_pinned : t -> pinned:bool -> Entry.t

val add_spend
  :  ?purpose:string
  -> t
  -> usage:Usage.t
  -> cost_usd:float
  -> Entry.t

(** The [Spend] entries' total, on every branch. *)
val spend : t -> Usage.t * float

(** How many [Spend] entries were for [purpose], on every branch, and their
    cost. *)
val spend_for : t -> purpose:string -> int * float

(** Every reply's model and usage, on every branch, oldest first: for
    pricing each at its model's price. *)
val replies : t -> (string * Usage.t) list

(** Delegation and last reported progress, independent of conversation rewinds. *)
val work : t -> Session_tree.t

val set_work : t -> Session_tree.t -> unit
val node : t -> Session_tree.Node.t

(** The last [Resume_at] entry's time, on any branch. *)
val resume_at : t -> float option

(** Appends a [Resume_at] entry unless [resume_at] already says so. *)
val set_resume_at : t -> float option -> unit

(** Records a [cwd] entry; a subsequent [load] restores it. *)
val set_cwd : t -> ?host:Host.t -> cwd:string -> unit -> Entry.t

val append_compaction
  :  ?pinned:Pinned_messages.t
  -> t
  -> summary:string
  -> kept_from:string
  -> Entry.t

(** Masks the messages up to the entry [through] (on the active path) from
    now on. *)
val append_masked : t -> through:string -> Entry.t

(** Moves [head] to [to_]. The trims and deletions in effect stay: each is
    recorded again while its message is still in the context (rewinding to
    before it drops it; a trim after a message then reaches as far as the
    path does), and those on the new path that were not in effect are
    cancelled. *)
val rewind : t -> to_:string -> unit Or_error.t

(** Copy [src_path] into [dir] under a fresh stamp. The session id is kept
    unless it already exists in [dir]. *)
val import : dir:string -> string -> t Or_error.t

(** A new session in [dir] containing a copy of the active path up to and
    including [at] (default: head), with the trims and deletions in effect,
    as {!rewind} keeps them. *)
val fork : ?at:string -> t -> dir:string -> t Or_error.t

module Export_format : sig
  type t =
    | Markdown
    | Jsonl
  [@@deriving sexp_of]

  val of_string : string -> t Or_error.t
  val extension : t -> string
end

(** Markdown transcript of the active path; message headings carry their
    time (UTC) when known. *)
val to_markdown : t -> string

module Summary : sig
  type t =
    { id : string
    ; path : string
    ; name : string option
    ; description : string option
    ; cwd : string
    ; host : string option
      (** the id of the tool host [cwd] is on, when the session records it *)
    ; created_at : string
    ; updated_at : string
    ; first_prompt : string option
    ; message_count : int
    ; failed : bool (** its last reply ended in an error *)
    ; parent : string option
    ; archived : bool option
      (** the last [Archived] entry, when it comes after the last message *)
    ; pinned : bool (** {!pinned} *)
    ; last_activity : float
      (** seconds since the epoch: the last message's time (else the file's
          mtime), or a later unarchiving *)
    ; work : Session_tree.t [@sexp.default Session_tree.idle]
    ; resume_at : float option (** {!resume_at} *)
    ; bytes : int (** {!disk_usage} *)
    ; repo : Git_location.t option option (** {!repo} *)
    ; worktrees : Session_worktree.t list (** {!worktrees} *)
    ; home : Home.t option (** {!home} *)
    }
  [@@deriving sexp]

  (** Never while [active] (a run or background work going on) or pinned; else
      archived by hand, or automatically when the last activity is more than
      [archive_after_days] days before [now] (seconds; [0] days: never). *)
  val is_archived
    :  t
    -> now:float
    -> archive_after_days:float
    -> active:bool
    -> bool
end

(** Most recently updated first. Files are only parsed again when their size
    or mtime changed since they were last summed up, by this process or
    another: the summaries are kept in [dir]'s [.cache] too, rewritten when
    a listing parsed a file or found one gone. *)
val list : dir:string -> Summary.t list

(** [list], parsing with [load], except the files of [live] sessions (by
    path: the sessions open in memory, which write them), summed up from
    memory instead. [yield] is called after each file, so that a listing in
    the background lets other fibers run. *)
val list_with
  :  yield:(unit -> unit)
  -> live:(string -> t option)
  -> load:(string -> t Or_error.t)
  -> dir:string
  -> Summary.t list

(** What {!list_with} lists of the one session file [path] ([None]: gone or
    unreadable). *)
val summary_with
  :  live:(string -> t option)
  -> load:(string -> t Or_error.t)
  -> string
  -> Summary.t option

(** Forgets the summaries in memory, as a new process starts: the next
    listing reads them from the [.cache] file. For tests. *)
val forget_cached_summaries : unit -> unit

(** The directory under [dir] where caches of what is in its session files
    are kept ({!list}'s summaries, the search index). *)
val cache_dir : dir:string -> string

(** Writes [path] whole or not at all (a temporary file renamed over it);
    errors are ignored: for caches. *)
val write_atomically : string -> data:string -> unit

(** A session's own directory next to its file, [<stamp>_<id>/] for
    [<stamp>_<id>.jsonl], for per-session data (it may not exist). *)
val data_dir : string -> string

(** The session file [path], its {!data_dir} and its trace
    ({!Trace_file.paths}), those that exist. *)
val files : string -> string list

(** Bytes used by {!files}. *)
val disk_usage : string -> int

(** Removes {!files}. *)
val delete_files : string -> unit

module For_testing : sig
  (** What the session answers about its active path ({!messages},
      {!hidden}, {!context_tokens}, {!approval}, ...) and its totals
      ({!spend}, {!name}, ...), as kept up to date entry by entry. *)
  val cached : t -> Sexp.t

  (** The same derived again from all the entries. *)
  val uncached : t -> Sexp.t
end

(** The summary whose id is [key], else the only one whose id starts with
    it; errors say whether none or several matched. *)
val find_summary : Summary.t list -> string -> Summary.t Or_error.t

(** Which saved sessions [prune] should delete; every given field must
    match. [cwd] is compared verbatim, so resolve it first. *)
module Filter : sig
  type t =
    { max_messages : int option
    ; cwd : string option
    ; older_than_days : float option
    ; prompt : string option (** substring of the first prompt *)
    }
  [@@deriving sexp_of]

  val matches : t -> now:Time_float.t -> Summary.t -> bool
end

(** Removes the session's files. *)
val delete : Summary.t -> unit

val default_dir : home:string -> string
