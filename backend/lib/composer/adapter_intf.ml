open! Core
open! Import

(** How a composer session starts its external harness's process. *)
module Start = struct
  type t =
    { cwd : string
    ; model : string option (** [None]: the harness's default *)
    ; thinking : Thinking.t
    ; approval : Approval_mode.t
    ; plan : bool
    ; resume : string option (** the harness's thread to continue *)
    ; fork : bool (** continue [resume] in a new thread *)
    ; at : Session.Fork_point.t option
      (** continue [resume] only up to this turn: its fork ([fork]) is
          made there, or (an agent that rolls back by resuming at a
          message: {!Rollback.Resume_at}) it is rolled back to it *)
    ; cost_total : float option
      (** the running cost total [resume] reported last: the harnesses that
          report a session's cost as a running total carry it on when the
          thread is continued, so only what comes after it is new spend *)
    ; developer_instructions : string option
      (** appended to the harness's own system prompt *)
    ; thread_prompted : bool
      (** [resume] has had a prompt (the session records a turn of it): a
          harness that cannot put [developer_instructions] in its system
          prompt gave them with that thread's first prompt, so it does not
          again *)
    ; mcp_servers : (string * Json.t) list
      (** stdio MCP servers to give it: name and [{command, args, env}] *)
    ; login : Cli_credential.t option
      (** one of prigh's logins to run on, for a harness that can take one
          ({!Cli_login}); [None]: its own *)
    ; login_refused : (string option[@sexp.opaque])
      (** the token of [login] the previous process was refused with, or lost
          the use of: this one wants a newer one ({!S.renewal}) *)
    ; no_sandbox : string option
      (** the harness's own sandbox cannot run on the tool host: where and
          why (e.g. ["laptop (no user namespaces)"]). It runs without it,
          still asking prigh before what the session's mode asks about. *)
    ; extra_dirs : string list
      (** additional workspace directories the harness may access and write
          alongside [cwd] (e.g. the session's git worktrees under
          [worktrees_dir]) *)
    }
  [@@deriving sexp_of]

  let default ~cwd =
    { cwd
    ; model = None
    ; thinking = Thinking.default
    ; approval = Ask
    ; plan = false
    ; resume = None
    ; fork = false
    ; at = None
    ; cost_total = None
    ; developer_instructions = None
    ; thread_prompted = false
    ; mcp_servers = []
    ; login = None
    ; login_refused = None
    ; no_sandbox = None
    ; extra_dirs = []
    }
  ;;
end

(** The settings a turn runs with: the session's, which may have changed
    since the process started. *)
module Settings = struct
  type t =
    { model : string option
    ; thinking : Thinking.t
    ; approval : Approval_mode.t
    ; plan : bool
    ; extra_dirs : string list
    }
  [@@deriving sexp_of, equal]

  let of_start (s : Start.t) =
    { model = s.model
    ; thinking = s.thinking
    ; approval = s.approval
    ; plan = s.plan
    ; extra_dirs = s.extra_dirs
    }
  ;;
end

(** The process to run, on the session's tool host. *)
module Launch = struct
  (** [launch] or [completion] could not obtain the requested login. *)
  exception Login_failed of Error.t

  (** A secret for the process, kept out of its environment where its host
      can: there the commands it runs would inherit it. *)
  module Secret : sig
    (** Made by {!create} or {!of_login} only, so that [value] is always
        what [login] says it holds. *)
    type t = private
      { fd_env : string
        (** the variable naming the descriptor it is read from, on a host
            that can hand it so ({!Host_process}'s [secret]) *)
      ; env : string (** the variable carrying it, on another host *)
      ; value : string [@sexp.opaque]
      ; login : Login_token.t option
        (** the token of prigh's login [value] holds, for a harness that
            reads it only when it starts (Antigravity): its process runs on
            that one for its life ({!Line_transport.login_token}) *)
      }
    [@@deriving sexp_of]

    (** A secret that pins its process to no login token. *)
    val create : fd_env:string -> env:string -> string -> t

    (** [login], handed as [encode login]. *)
    val of_login
      :  fd_env:string
      -> env:string
      -> encode:(Login_token.t -> string)
      -> Login_token.t
      -> t
  end = struct
    type t =
      { fd_env : string
      ; env : string
      ; value : string [@sexp.opaque]
      ; login : Login_token.t option
      }
    [@@deriving sexp_of]

    let create ~fd_env ~env value = { fd_env; env; value; login = None }

    let of_login ~fd_env ~env ~encode login =
      { fd_env; env; value = encode login; login = Some login }
    ;;
  end

  type t =
    { argv : string list
    ; env_set : (string * string) list
    ; env_unset : string list
    ; cwd : string
    ; mcp : bool
      (** with an MCP side channel, through which prigh's tools reach a
          harness that has no MCP of its own in its protocol *)
    ; secret : Secret.t option
    }
  [@@deriving sexp_of]

  let login_token t = Option.bind t.secret ~f:(fun (s : Secret.t) -> s.login)
end

(** Why a harness's process did not open its thread ({!S.start}) or say its
    catalog ({!S.catalog}), as far as what reported it could tell. *)
module Start_error = struct
  type t =
    | Not_logged_in of Error.t
    (** it has no login, or the login it was given (its own or prigh's)
        was refused: logging in again is what helps *)
    | Not_installed of Error.t
    (** its program is not on the host (the host found no such program,
        or its shell none: exit code 127) *)
    | Unreachable of Error.t
    (** the host it runs on is not connected, or went away *)
    | Failed of Error.t (** anything else: what the harness or the host said *)
  [@@deriving sexp_of]

  let to_error = function
    | Not_logged_in e | Not_installed e | Unreachable e | Failed e -> e
  ;;

  let of_or_error r = Result.map_error r ~f:(fun e -> Failed e)
  let to_or_error r = Result.map_error r ~f:to_error

  (* A shell's exit code for a command it could not find. *)
  let command_not_found = 127

  (** [e], about a process that ended as [exit]: not logged in when its
      stderr says so in [logged_out]'s words (its harness's). *)
  let of_exit ~logged_out (exit : Line_transport.Exit.t) e =
    match exit with
    | { unavailable = Some Not_installed; _ } -> Not_installed e
    | { unavailable = Some Host_gone; _ } -> Unreachable e
    | { code = Some code; _ } when code = command_not_found -> Not_installed e
    | { stderr_tail; unavailable = None; code = _ }
      when Login_phrases.said logged_out stderr_tail -> Not_logged_in e
    | _ -> Failed e
  ;;
end

(** Where a harness runs a one-shot text completion ({!S.complete}). *)
module Completion_process = struct
  type t =
    | Session_process
    (** in an ephemeral thread of the process its sessions run in, when
        they share one ({!Harness_pool}: no start-up of its own); otherwise
        in a process launched as a session's ({!S.launch}) but without the
        MCP side channel. For a harness whose session process is already
        lean for this (Codex's app-server, most ACP agents). *)
    | Own of Launch.t
    (** in a process of its own, launched so (no MCP side channel, no tools
        or session persistence where the harness can turn them off) *)
  [@@deriving sexp_of]
end

module Input = struct
  type t =
    { text : string
    ; images : Image.t list
    }
  [@@deriving sexp_of]
end

(** What a harness says of its login without a thread: its models (its
    default first, as {!External_model.default_id}) and, for a subscription
    login, how much of its usage limits it has used. *)
module Catalog = struct
  type t =
    { models : Model.t list
    ; limits : Subscription_usage.Status.t option
    ; account : Account_ref.t option
      (** Prigh login actually accepted by the adapter. *)
    }
  [@@deriving sexp_of]
end

(** Input to a one-shot tool-less text completion ({!S.complete}). *)
module Complete_input = struct
  (** What a completion is for, which says how it runs
      ({!External_complete.Purpose}). *)
  module Purpose = struct
    type t =
      | Short (** a name, a description, a draft *)
      | Summary (** a compaction's summary of a conversation *)
    [@@deriving sexp_of, equal]
  end

  type t =
    { system : string
    ; prompt : string
    ; model : string option
      (** Adapter-native model id; [None]: the purpose's
          ({!External_complete.Purpose.model}). *)
    ; purpose : Purpose.t
    ; catalog_models : Model.t list
      (** Previously known models for this adapter, if any. *)
    }
  [@@deriving sexp_of]
end

(** Result of a one-shot tool-less text completion ({!S.complete}). *)
module Completion = struct
  type t =
    { text : string
    ; usage : Usage.t
    ; cost_usd : float
    ; model : string option (** External model key that answered, if known. *)
    }
  [@@deriving sexp_of]
end

(** Why a harness on one of prigh's logins wants its process replaced
    before the next turn, its thread continued ({!S.renewal}): for a harness
    that takes the login only when it starts (Claude Code, Antigravity). *)
module Login_renewal = struct
  type t =
    | Expiring (** the token it was given expires soon *)
    | Expired (** the token it was given expired: it can do nothing more *)
    | Lost of string
    (** it lost the use of this token (a turn said so): a newer one, though
        the login is good *)
    | Refused of string (** it was refused with this token *)
  [@@deriving sexp_of, equal]

  (** Whether a turn the harness started by itself ({!S.on_autonomous}) can
      run on the process: not once its token expired. One lost or refused
      (by another session on a shared process) is left to fail, if it does,
      and be retried. *)
  let usable = function
    | None | Some (Expiring | Lost _ | Refused _) -> true
    | Some Expired -> false
  ;;
end

(** How a harness takes its conversation back to an earlier turn. *)
module Rollback = struct
  type t =
    | Unsupported
    | Revert (** asked of the running process ({!S.revert}) *)
    | Resume_at
    (** its next process continues the thread at a turn's end
          ([Start.at], with {!S.mark}) *)
  [@@deriving sexp_of, equal]
end

(** An external harness (Codex, Claude Code, ...) driven over its process's
    protocol. After {!S.start}, the harness's events arrive on
    {!S.next_event}, in order; each turn {!S.send} starts ends with exactly
    one [Turn_end] (also when the process exits, or does not answer an
    interrupt within the grace period). *)
module type S = sig
  type t

  (** ["codex"], ["claude"]: the prefix of the models the session records. *)
  val id : string

  (** ["Codex"], ["Claude Code"]. *)
  val display_name : string

  (** What it can do before its process says more ({!current_capabilities}). *)
  val capabilities : Capabilities.t

  (** What the running harness can do: an ACP agent says, at [initialize]
      and when the session opens. *)
  val current_capabilities : t -> Capabilities.t

  (** Whether the harness asks the user questions itself (else prigh's
      [ask_user] tool is offered to it). *)
  val native_questions : bool

  (** Whether its process is started when a session opens on it, before the
      first turn ({!Runner.prewarm}): for a harness slow to start whose
      running process says all its catalog would (ACP agents; Codex and
      Claude Code say their limits only when asked or after a turn). *)
  val starts_early : bool

  (** Whether prigh exposes its full toolset ([bash], [read], [edit], ...)
      over MCP instead of only the extras ({!Injected_tools.select_all}):
      true when the external CLI runs with its built-in tools disabled. *)
  val all_tools : bool

  (** Whether the external CLI runs on the backend rather than the session's
      active tool host: changing the tool host or [cwd] keeps the process
      and thread alive while tools route to the active host. *)
  val on_backend : bool

  (** Whether it reads prigh's MCP tools only when its session opens (agy
      caches [tools/list] at [session/load] and ignores
      [notifications/tools/list_changed]): a change to them needs a new
      process on the same thread, so they should change rarely. *)
  val tools_fixed_at_open : bool

  val launch : Start.t -> Launch.t

  (** Where its one-shot text completions ({!complete}) run. *)
  val completion : Start.t -> Completion_process.t

  (** Talks to the process [transport] runs: the handshake, then the thread
      (new, resumed or forked). Fails, saying why, when the process does not
      answer as expected, in time ([request_timeout] for each request, 60s),
      or exits. Cancelling the calling fiber abandons it. [interrupt_grace]: how long an
      interrupted turn may take to end before it is ended for it (10s).
      [injected]: prigh's tools, for a harness that carries MCP in-band
      (Claude Code); the others reach them through [Start.mcp_servers]. *)
  val start
    :  sw:Switch.t
    -> ?interrupt_grace:Time_float.Span.t
    -> ?request_timeout:Time_float.Span.t
    -> ?injected:Injected_tools.t
    -> Line_transport.t
    -> Start.t
    -> (t, Start_error.t) Result.t

  val next_event : t -> Adapter_event.t

  (** Starts a turn with [input]. Fails when one is running or the process
      exited. *)
  val send : t -> Settings.t -> Input.t -> unit Or_error.t

  (** The models the running harness offers, once it said ([] before):
      its default first, as {!External_model.default_id}. *)
  val models : t -> Model.t list

  (** How much of its login's usage limits it said were used, last ([None]
      before it said, or for a login without limits). *)
  val limits : t -> Subscription_usage.Status.t option

  (** [f] is called whenever {!models} or {!limits} change. *)
  val on_change : t -> (unit -> unit) -> unit

  (** [f] is called when the harness starts a turn of its own between
      prompts (e.g. woken by a background task), so the session can drive
      and record it as a run. *)
  val on_autonomous : t -> (unit -> unit) -> unit

  (** [f] is called when the harness reports a session title between turns. *)
  val on_title : t -> (string -> unit) -> unit

  (** Runs the process [transport] runs only to ask its {!Catalog}: the
      handshake, its models and its login's limits, opening no thread
      (nothing is recorded with the harness); the caller stops the
      process. Fails for a harness that cannot say without a thread. *)
  val catalog
    :  sw:Switch.t
    -> ?request_timeout:Time_float.Span.t
    -> Line_transport.t
    -> Start.t
    -> (Catalog.t, Start_error.t) Result.t

  (** Runs one tool-less text completion over [transport] in an ephemeral
      session/thread, auto-denying any unexpected approval or question request,
      streaming text deltas to [on_delta], and stopping cleanly on [cancel],
      [timeout] or turn end. *)
  val complete
    :  sw:Switch.t
    -> ?timeout:Time_float.Span.t
    -> ?request_timeout:Time_float.Span.t
    -> ?on_delta:(string -> unit)
    -> cancel:Cancellation.t
    -> Line_transport.t
    -> Start.t
    -> Complete_input.t
    -> Completion.t Or_error.t

  (** Compacts the thread's context ([/compact]): runs as a turn, ending
      with [Turn_end]. *)
  val compact : t -> Settings.t -> instructions:string option -> unit Or_error.t

  (** Adds [input] to the running turn, when the harness can. *)
  val steer : t -> Input.t -> unit Or_error.t

  (** Asks the running turn to stop: it ends [Interrupted]. *)
  val interrupt : t -> unit

  val reply_approval
    :  t
    -> request_id:string
    -> Adapter_event.Approval_reply.t
    -> unit

  val answer : t -> request_id:string -> User_question.Reply.t -> unit
  val rollback : Rollback.t

  (** Whether it forks a thread at a turn itself (else a fork is a new
      thread, handed the session). *)
  val fork_native : bool

  (** Drops the turns from [before_turn_id] on from the thread (not the
      files: those are prigh's to restore). Only for {!Rollback.Revert}. *)
  val revert : t -> before_turn_id:string -> unit Or_error.t

  (** After a turn: where its conversation ends, for {!Rollback.Resume_at}
      (Claude Code: the id of its last message). *)
  val mark : t -> string option

  (** The thread to resume later. *)
  val thread_id : t -> string option

  (** The running cost total the harness reported last for its thread, to
      seed {!Start.cost_total} when the thread is continued; [None] for one
      that reports no running total. *)
  val cost_total : t -> float option

  val in_turn : t -> bool

  (** Whether the harness still has in-flight work after its last turn ended
      (e.g. an ACP background tool call still open and waiting to complete). *)
  val has_open_work : t -> bool

  (** Whether its process still runs. *)
  val alive : t -> bool

  (** Blocks until the process exits. *)
  val await_exit : t -> unit

  (** The login of prigh's its process runs on ([Start.login], unless it
      could not take it); [None]: its own. *)
  val login : t -> Cli_credential.t option

  (** Whether its process should be replaced before the next turn: see
      {!Login_renewal}. A harness that renews its login itself: [None]. *)
  val renewal : t -> Login_renewal.t option

  (** Stops the process. *)
  val stop : t -> unit
end
