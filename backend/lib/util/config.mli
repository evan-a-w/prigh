open! Core
open! Import

(** How the terminal frontend tells the user that something needs them while
    they look elsewhere ([/notify]); prigh-web keeps its own setting with the
    user's preferences ({!User_prefs}). *)
module Notify : sig
  type t =
    | Off
    | Bell (** the terminal bell *)
    | Desktop (** a desktop notification (OSC 9 / OSC 777) *)
  [@@deriving sexp_of, equal, enumerate]

  val to_string : t -> string
  val of_string : string -> t Or_error.t
end

type t =
  { scoped_models : string list
  ; approval_mode : Approval_mode.t
    (** the mode new sessions start in; [confirm_tools] (true: [ask], false:
        [auto]) in files written before it, replaced by it on save *)
  ; default_chat_mode : bool
    (** whether new sessions start in chat mode, over [approval_mode] (which
        leaving chat returns to); sessions from disk keep their own mode *)
  ; permissions : Approval.Rules.t
    (** [permissions]: allow/ask/deny rules for every session *)
  ; default_model : string option
    (** model key for new sessions, set by [/change_default] *)
  ; default_thinking : Thinking.t option
  ; chat_model : string option [@sexp.option]
  ; chat_thinking : Thinking.t option [@sexp.option]
    (** Chat counterparts of the Code defaults above. Missing fields in
        old files inherit the shared values; null means built-in. *)
  ; fallback_models : string list
    (** model keys, in order: when a model's usage runs out (or it has no
        credentials), a run hands over to the next one after it *)
  ; default_cwd : string option
    (** where new sessions start on [default_host] (the backend's host when
        there is none) *)
  ; default_host : string option
    (** the id of the tool host a frontend without tools (prigh-web) starts
        new sessions on while it is connected; [None]: where the frontend's
        session is (see [Rpc_server.new_session]) *)
  ; worktrees_dir : string
    (** where prigh creates git worktrees on the tool host (default
        [~/.prigh/worktrees], see {!Worktree}) *)
  ; max_budget_usd : float option
    (** the cost budget of sessions that set none ([/budget]); the CLI's
        [-max-budget-usd] overrides it *)
  ; goal_max_continuations : int
    (** automatic continuations a [/goal] gets before it stops *)
  ; resume_on_limit_reset : bool
    (** resume a run stopped by a usage limit when the limit resets *)
  ; ask_user_timeout_seconds : float
    (** how long an [ask_user] question waits for an answer before the
        agent carries on by itself (default 300; 0: never); the model can
        only shorten it *)
  ; archive_after_days : float
    (** a session inactive for this long is archived (default 7; 0: never),
        see {!Session.Summary.is_archived} *)
  ; notify : Notify.t (** default [Bell] *)
  ; snippets : Snippet.t list
    (** text the frontends insert into the prompt editor ([/snippet]) *)
  ; auto_background_seconds : float
    (** a foreground [bash] call (of any agent) still running after this
        long is moved to the background as a job (default 30); whatever it
        says (0 included), one still running after 4m50s is
        ({!Background_tasks.max_foreground_seconds}) *)
  ; generate_model : string option
    (** the model that drafts commit messages, pull requests, branch names
        and session titles ([generate_text]); [None]: the session's *)
  ; mask_observations : bool
    (** replace old tool outputs with placeholders before summarising the
        conversation ({!Observation_mask}; default true) *)
  ; computer_screenshots : int
    (** how many of the latest [computer] screenshots requests carry as
        images after a prune; older ones are sent as ["[screenshot
        omitted]"] (default 3) *)
  ; computer_screenshots_max : int
    (** screenshots pile up to this many before older ones are omitted, all
        at once down to [computer_screenshots], so that requests between
        prunes share their prefix (the provider's prompt cache); at least
        [computer_screenshots] (default 8) *)
  ; computer_native : bool
    (** offer the [computer] tool in the model's native form when it has one
        (Anthropic's computer tool, OpenAI's computer tool); false: always
        prigh's own schema (default true) *)
  ; computer_stop_on_input : bool
    (** stop computer use if the user moves the mouse or presses a key on
        the controlled screen (default true) *)
  ; computer_stop_keybind : string option
    (** global keybind that always stops computer use, even when
        [computer_stop_on_input] is false (default [Some "Ctrl+Shift+Escape"];
        [None] disables the keybind) *)
  ; computer_monitor : string option
    (** monitor for computer use: output name (e.g. ["DP-1"]), 1-based index
        (e.g. ["2"]), ["ask"] (PipeWire portal picker), or [None] for auto /
        primary / focused (default [None]) *)
  ; compact_at_tokens : int
    (** compact a conversation once its context exceeds this many tokens,
        or 80% of the model's window if that comes first (default 200000; 0:
        only at 80%) *)
  ; compaction_model : string option
    (** the model that writes compaction summaries, prigh's or an external
        harness's ([ADAPTER/MODEL]); [None]: the conversation's (an external
        harness's session: its own model, on its harness) *)
  ; naming_model : string option
    (** the model that names sessions and subagents ({!Session_description},
        {!Subagent_name}); [None]: [generate_model], else the session's *)
  ; approval_model : string option
    (** the model that judges tool calls in the [smart] approval mode
        ({!Approval_judge}); [None]: the session's *)
  ; memory_note_max_bytes : int option
    (** maximum length of a single memory note in bytes; [None]: {!Memory.max_text} *)
  ; memory_max_notes : int option
    (** maximum number of memory notes kept in total; [None]: {!Memory.max_notes} *)
  ; trace : Trace.Level.t
    (** what sessions record in their trace ({!Trace_file}; default
        [Default]); [PRIGH_TRACE] overrides it *)
  }
[@@deriving sexp_of]

val default : t
val default_worktrees_dir : string
val default_computer_stop_keybind : string

(** Validates and canonicalises a computer-use stop keybind string (matching
    [desktop/computer/src/keybind.rs]), e.g. ["ctrl+shift+esc"] ->
    [Ok "Ctrl+Shift+Escape"]. *)
val validate_computer_stop_keybind : string -> string Or_error.t

(** [auto_background_seconds], [None] when 0 (only the 4m50s limit). *)
val auto_background : t -> float option

(** [ask_user_timeout_seconds], [None] when off. *)
val ask_user_timeout : t -> float option

(** [compact_at_tokens], [None] when off. *)
val compact_at : t -> int option

(** The model for Chat or Code (default: [default_chat_mode]), else the
    first of [fallback_models]. *)
val start_model : ?chat:bool -> t -> string option

(** Reads [~/.prigh/config.json] under [home]. A missing file yields
    {!default}; unknown fields are ignored. *)
val load : home:string -> t Or_error.t

(** What is wrong with the file, each saying where and what to do: settings
    of the wrong type (which make {!load} fail) and unknown top-level fields.
    Unreadable or invalid JSON is {!read_fields}'s error, not repeated here. *)
val problems : home:string -> string list

(** Writes [~/.prigh/config.json], creating parent directories, as pretty
    JSON. Fields it does not own (such as [providers]) are kept, and so is
    [permissions], which is edited by hand; [confirm_tools] is dropped in
    favour of [approval_mode]. Refuses to replace a file that fails {!load}. *)
val save : home:string -> t -> unit Or_error.t

(** The file's top-level fields ([[]] when it is missing), for the parts of
    the file other modules own. *)
val read_fields : home:string -> (string * Json.t) list Or_error.t

(** Replaces the file atomically. *)
val write_fields : home:string -> (string * Json.t) list -> unit Or_error.t

val path : home:string -> string
val to_json : t -> Json.t
val of_json : Json.t -> t Or_error.t
