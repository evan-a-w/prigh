open! Core

module Subagent : sig
  (** A background subagent that is running or whose report has not been
      delivered to the main agent yet. *)
  type t =
    { id : string
    ; task : string
    ; name : string option
      (** a few words saying what it does; [None] from older backends *)
    ; host : string option
      (** the tool host it works on (its name), when not the session's
        active one *)
    ; running : bool
    }
  [@@deriving sexp_of, equal]
end

module Job : sig
  (** A background shell job that is running or whose report has not been
      delivered to the main agent yet. *)
  type t =
    { id : string
    ; command : string
    ; running : bool
    ; exit : string option (** e.g. [exited 0], [killed], once finished *)
    }
  [@@deriving sexp_of, equal]
end

module Session_ancestor : sig
  type t =
    { id : string
    ; name : string
    }
  [@@deriving sexp_of, equal]
end

module Session_node : sig
  type t =
    { id : string
    ; parent : string option
    ; name : string
    ; status : string
    ; reason : string
    }
  [@@deriving sexp_of, equal]
end

type t =
  { session_id : string
  ; session_path : string
  ; session_name : string option
  ; session_description : string option
  ; cwd : string
  ; home : Session_home.t option
    (** where a worktree switch took it from, for [/worktree back] *)
  ; git_branch : string option
  ; model : Model.t
  ; thinking : string
  ; running : bool
  ; message_count : int
  ; usage : Usage.t
  ; cost_usd : float
  ; context_tokens : int
  ; active_host : string (** [Host.id]; "backend" or a client id *)
  ; active_host_name : string option
    (** its name as last seen, also while it is disconnected (absent from
        [hosts]); [None] when unknown or from older backends *)
  ; hosts : Host.t list
    (** backend first, then connected tool-capable clients *)
  ; subagents : Subagent.t list
  ; jobs : Job.t list
  ; automations : Automation.t list option [@sexp.option]
  ; budget_usd : float option (** no turn starts once [cost_usd] reaches it *)
  ; goal : Goal.t option
  ; reminders : Reminder.t list (** [/remind] *)
  ; session_tree : Session_node.t list [@sexp.omit_nil]
  ; session_ancestors : Session_ancestor.t list [@sexp.omit_nil]
    (** Delegating sessions, root first, excluding this session. *)
  ; resume_at : Time_ns.t option
    (** when a run stopped by a usage limit resumes by itself *)
  ; approval_mode : Approval_mode.t
  ; plan_mode : bool (** read-only planning, until the user turns it off *)
  ; no_host : string option
    (** why a message cannot run now (no tool host), and
        what to do *)
  ; computer_control : string option
    (** the host (its name) whose screen the user allowed prigh to control,
        while that lasts *)
  ; plan : Plan.t option (** the model's [update_plan] *)
  ; session_rules : string list
    (** rules the user allowed for the session ("don't ask again") *)
  ; allowed_calls : string list
    (** the exact calls let through in smart mode, which run again without
        being judged (empty when absent) *)
  ; trim : Trim.t option (** what is trimmed from the model's context *)
  ; hidden : Hidden.t list
    (** what trims and deletions keep out of the model's context, oldest
        first *)
  ; transcript_filter : string option
    (** what prigh-web shows of the session's transcript
        ([Transcript_filter.to_string]); [None]: everything, also from
        backends without it *)
  ; temporary : bool
    (** not saved or listed, deleted when left: [new_session] with
        [temporary] made it, and only its [temporary_key] reaches it *)
  ; engine : Session_engine.t
    (** the engine it runs on: the harness when the backend says nothing *)
  ; account : string option
    (** the login of [model]'s provider the session chose ([set_model]
        with [account], or [model@account]); [None]: the provider's
        default *)
  }
[@@deriving sexp_of, equal]

val of_json : Json.t -> t Or_error.t
