open! Core

module Subagent_result : sig
  type t =
    { text : string
    ; is_error : bool
    }
  [@@deriving sexp_of, equal]

  val of_json : Json.t -> t Or_error.t
end

module Frame_kind : sig
  type t =
    | Binary (** [data] is base64 *)
    | Text
  [@@deriving sexp_of, equal]

  val of_string : string -> t Or_error.t
  val to_string : t -> string
end

type t =
  | Agent_start
  | Agent_end of Message.t list
  | Turn_start
  | Turn_end of
      { assistant : Message.Assistant.t
      ; tool_results : Message.Tool_result.t list
      }
  | Message_start of Message.t
  | Message_update of Stream_update.t
  | Message_end of Message.t
  | Retry of Retry.t
  | Agent_waiting of
      { agent : string (** "Codex", "Claude Code" *)
      ; starting : bool (** its process is starting: not asked yet *)
      }
  (** The session's agent CLI (a composer session's) is starting, or was
      asked and has said nothing since. *)
  | Tool_start of Tool_call.t
  | Tool_output of
      { call_id : string
      ; chunk : string
      }
  | Tool_end of
      { call : Tool_call.t
      ; result : Message.Tool_result.t
      }
  | Tool_confirm of Pending.Confirm.t
  | Tool_allowed of
      { call_id : string
      ; agent_id : string option
      ; model : string (** the approval model *)
      ; reason : string
      }
  (** the approval model ([smart] mode) let the call run without asking,
      for [reason]: a note on the call *)
  | Tool_confirm_done of
      { call_id : string
      ; agent_id : string option
      } (** answered by any frontend, let through or withdrawn: close it *)
  | Ask_user of Pending.Ask.t
  | Ask_user_done of
      { call_id : string
      ; timed_out : bool
        (** nobody answered in time: the agent carries on (a [Notice] says
            so) *)
      } (** answered (by any frontend), timed out or withdrawn *)
  | State of State.t
  | Compacted of string
  | Masked of
      { masked : int (** how many messages *)
      ; tokens_saved : int (** estimated *)
      }
  (** old tool outputs were replaced with placeholders to make room in the
      context (observation masking) *)
  | Config_changed of Config.t
  | Review of Review.t (** the session's review changed *)
  | Notice of string
  | Queue_update of
      { steer : string list (** the queued texts, oldest first *)
      ; follow_up : string list
      ; interrupt_id : string option
      }
  | Agent_queues of Agent_queue.t list
  (** the background subagents' queues ({!Agent_queue}), those not empty;
      after every change of one *)
  | Subagent_start of
      { call_id : string
      ; agent_id : string
      ; task : string
      ; name : string option
        (** a few words saying what it does; [None] from older backends *)
      ; model : string
      ; tools : string list
      ; host : string option
        (** the tool host it works on (its name), when not the session's
            active one *)
      ; engine : string option [@sexp.option]
        (** the engine/adapter key ([harness], [codex], [claude], [acp:NAME])
            it runs on, when not the session's own *)
      ; worktree : Agent_worktree.t option
        (** a worktree made for it, which it works in *)
      ; forked : bool (** it started from its caller's conversation *)
      ; continued : bool
        (** it ran out of turns and runs again under the same ids
            ([subagent_continue]): it ends again, with totals over all its
            runs *)
      }
  | Subagent of
      { call_id : string
      ; agent_id : string
      ; event : t
      }
  | Subagent_end of
      { call_id : string
      ; agent_id : string
      ; usage : Usage.t
      ; turns : int
      ; cost_usd : float
      ; result : Subagent_result.t
      }
  | Auth of Auth_event.t
  | Tool_exec of
      { exec_id : string
      ; call_id : string
      ; name : string
      ; arguments : Json.t
      ; cwd : string
      ; stdin : bool (** keep a stdin pipe open: a background job *)
      } (** run this tool on our machine (we are the active host) *)
  | Tool_exec_cancel of string
  | Tool_exec_input of
      { exec_id : string
      ; data : string
      ; close : bool
      } (** text for a running exec's stdin, then maybe end it *)
  | Terminal_open of
      { term_id : string
      ; key : string
      ; cwd : string
      ; cols : int
      ; rows : int
      } (** relayed to our tool host worker (we are the active host) *)
  | Terminal_frame of
      { term_id : string
      ; kind : Frame_kind.t
      ; data : string
      }
  | Terminal_close of string
  | Terminal_kill of string
  (** a session's key: it was deleted, so its terminal on our worker (if
      any) is killed; sent because our [hello] has the [terminal_kill]
      feature *)
  | Btw_delta of
      { btw_id : string
      ; delta : string
      } (** streamed answer to our own [btw] request *)
  | Generate_delta of
      { gen_id : string
      ; delta : string
      } (** streamed text of our own [generate_text] request *)
  | Accounts_changed
  (** a provider's accounts were renamed, reordered or given a new default:
      reread [auth_status] *)
  | Sessions_changed of Session_summary.Change.t option
  (** something [list_sessions] shows changed, in any session: what, or
      [None] to refetch it *)
  | Temporary_ended of
      { session : string
      ; messages : int (** it had: none, and nothing was lost *)
      ; kept : (string * string) list
        (** what could not be deleted (worktrees with uncommitted
            changes): paths, and why *)
      } (** the temporary session this client left is deleted *)
  | Prefs_changed of Prefs.Change.t list
  (** another frontend of the user changed their preferences *)
  | Adapters_changed of Adapter_status.t list
  (** the composer's agent CLIs were checked again on a host, or a host
      connected: every status checked so far *)
  | Models_changed
  (** what [list_models] answers changed (a Codex or Claude Code session's
      CLI listed its models or usage limits): ask again *)
  | Memory_changed of Memory.t
  (** a note was saved, edited or forgotten, or memory turned on or off *)
  | Custom_instructions_changed of Custom_instructions.t
  (** one was added, edited or removed (by the user or a model), or the
      model's say over them turned on or off *)
  | User_info_changed of User_info.t
  (** the user changed what they wrote about themselves *)
  | Mcp_settings_changed of Mcp_settings.t
  (** the MCP servers in the user's settings changed *)
  | Mcp_auth_changed
  (** the user signed in to or out of an MCP server (or a sign-in lapsed):
      list the servers again *)
  | Nix_gc_progress of Nix_gc_progress.t
  (** how far the [nix_store_gc] we asked for got *)
[@@deriving sexp_of, equal]

val of_json : Json.t -> t Or_error.t

(** What a frontend says about [Masked]. *)
val masked_notice : masked:int -> tokens_saved:int -> string
