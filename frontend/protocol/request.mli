open! Core

type t =
  { id : int
  ; method_ : string
  ; params : (string * Json.t) list
  }
[@@deriving sexp_of]

(** Typed constructors for methods whose parameters are worth spelling out. *)
module Method : sig
  type t =
    | List_skills
    | List_mcp of { reconnect : bool } (** restart failed/dead servers *)
    | Mcp_approve of
        { source : string (** the [.mcp.json] that defines the server *)
        ; server : string
        }
    | Mcp_sign_in of
        { source : string
        ; server : string
        ; redirect_base : string option
          (** where the authorization server sends the browser back: the
              page's origin; [None] from a terminal *)
        } (** answered with [{url}], the page to open *)
    | Mcp_sign_out of
        { source : string
        ; server : string
        } (** answered like [List_mcp] *)
    | Set_archived of
        { path : string (** a session's path or id *)
        ; archived : bool
        }
    | Subagent_finish of string
    | Set_hidden of bool (** Hide or show the current child in session lists. *)
    | Set_pinned of
        { path : string (** a session's path or id *)
        ; pinned : bool
        } (** pinning unarchives, archiving unpins *)
    | Delete_sessions of
        { paths : string list
        ; switch_to : Switch_to.t option
          (** where to move first if the client's session is among them *)
        } (** see {!Delete_result} *)
    | Delete_archived of { switch_to : Switch_to.t option }
    (** every session shown as archived *)
    | Get_messages_page of
        { session : string (** a path or id; need not be the client's *)
        ; before : string option
          (** {!Message_page.before}; [None]: the newest page *)
        ; from : string option
          (** an entry id ({!Message_page.before} of a page): the messages
              from that one to the newest, whatever [limit] *)
        ; limit : int
        } (** see {!Message_page} *)
    | Get_outline of { session : string (** a path or id *) }
    (** see {!Outline} *)
    | Get_trim_points (** the client's session's: {!Trim.Point.list_of_json} *)
    | Get_trimmed
    (** what is trimmed from the client's session: {!Trim.trimmed_of_json} *)
    | Trim of { before : string (** {!Trim.Point.before} *) }
    (** drops what comes before it from the model's context: {!Trim.Freed} *)
    | Untrim (** cancels the latest trim (before or after): {!Hidden} *)
    | Get_message_points
    (** the client's session's messages that can be deleted or trimmed
        after: {!Message_point.list_of_json} *)
    | Get_hidden of { entry : string (** {!Hidden.entry} *) }
    (** what that range keeps out of the context: {!Trim.trimmed_of_json} *)
    | Trim_after of { after : string (** {!Message_point.message} *) }
    (** drops what comes after it, up to the newest message, from the
        model's context: {!Hidden} *)
    | Delete_message of { message : string (** {!Message_point.message} *) }
    (** drops it (and its tool calls' results) from the model's context:
        {!Hidden} *)
    | Undelete (** cancels the latest deletion: {!Hidden} *)
    | Restore of Hidden.t (** cancels that range: {!Hidden} *)
    | Get_tool_output of
        { call_id : string
        ; agent_id : string option (** in this subagent's transcript *)
        } (** a whole output ([{text, is_error}]) that was {!Elided} *)
    | Change_dir of
        { target : Dir_change.Target.t
        ; path : string
        ; if_missing : Dir_change.If_missing.t
        } (** [set_cwd] or [set_active_host]; see {!Dir_change.Outcome} *)
    | Enter_worktree of string
    (** [set_cwd] to this path as a worktree switch: the session's home
        ({!Session_home}) is recorded; see {!Dir_change.Outcome} *)
    | Worktree_back of { main : bool }
    (** back to the session's home, or with [main] to its repository's main
        checkout; see {!Dir_change.Outcome} *)
    | Forge_status (** see {!Forge_account.list_of_json} *)
    | Usage_limits (** {!Subscription_usage}: Claude's and ChatGPT's limits *)
    | Forge_login of
        { host : string
        ; kind : string option (** [github] or [forgejo]; [None]: guess *)
        ; method_ : string option
          (** [oauth] or [token]; [None]: OAuth when available *)
        } (** a login flow: [auth] events, ending in [Forge_done] or [Failed] *)
    | Forge_logout of string (** the host; [Forge_logged_out] follows *)
    | Pr_list of
        { state : string option (** [open] (default), [closed], [all] *) }
    (** see {!Pr_list} *)
    | Pr_view of int (** see {!Pr_detail} *)
    | Pr_defaults of
        { dir : string option
          (** a worktree's branch (default: the session's) *)
        } (** see {!Pr_defaults} *)
    | Pr_create of
        { dir : string option (** in that worktree's repository *)
        ; title : string
        ; body : string
        ; base : string option (** default: the repository's default branch *)
        ; head : string option (** default: the current branch *)
        ; draft : bool
        ; push : bool (** push the branch to the remote first *)
        } (** answers {!Pr_detail} without checks or diff *)
    | Pr_checkout of int (** see {!Pr_checkout} *)
    | List_worktrees of
        { cwd : string option
          (** in its repository (default: the session cwd's) *)
        } (** see {!Worktree.Listing} *)
    | Create_worktree of
        { branch : string
        ; base : string option
          (** a new branch from it; [None]: an existing branch, the one
              remote branch of that name, or a new one from [HEAD] *)
        ; cwd : string option
          (** in its repository (default: the session cwd's) *)
        } (** see {!Worktree.Created} *)
    | Remove_worktree of
        { path : string
        ; force : bool (** also with uncommitted changes, or locked *)
        ; cwd : string option
          (** in its repository (default: the session cwd's) *)
        } (** see {!Worktree.removed_of_json} *)
    | Get_review (** {!Review} *)
    | Review_comment of
        { root : string
        ; path : string (** relative to [root] *)
        ; range : Review_comment.Range.t
        ; anchor : string (** the lines' text *)
        ; text : string
        } (** a new comment: the {!Review_comment} *)
    | Review_reply of
        { id : string
        ; text : string
        }
    | Review_set_status of
        { id : string
        ; status : Review_comment.Status.t
        }
    | Review_delete of { id : string }
    | Review_submit of { root : string option }
    (** [{count}]: the comments sent to the agent (with [root]: those on
        that worktree) *)
    | Review_decide of
        { id : string
        ; post : int (** in the thread, from 0 *)
        ; accept : bool
        } (** a proposal: accepted (applied) or rejected *)
    | Review_approve of
        { root : string option (** the worktree, as [git_diff] says *)
        ; path : string
        ; hash : string
        } (** the {!Review} *)
    | Review_unapprove of
        { root : string option
        ; path : string
        }
    | Review_since of
        { root : string
        ; path : string option (** default: every file with actions *)
        ; index : int option
          (** of [path]'s action to compare with, in {!Review.history}
              (default: the last) *)
        } (** {!Review_since} *)
    | Fs_preview of { path : string } (** {!File_preview} *)
    | Git_show of
        { dir : string option
        ; rev : string
        ; path : string
        } (** a file of a commit: {!Git_diff.shown_of_json} *)
    | Fs_write of
        { path : string
        ; text : string
        ; expected : string option (** the [md5] it was read with *)
        ; review_root : string option
          (** saved in the review's editor, of that worktree: an action on
              the file *)
        } (** [{path, md5}] *)
    | Git_status of
        { dir : string option (** the worktree (default: the session's) *) }
    (** {!Git_status} *)
    | Git_stage of
        { dir : string option
        ; paths : string list (** relative to the worktree's top directory *)
        ; tracked : bool (** and every change to tracked files ([git add -u]) *)
        } (** {!Git_status} after *)
    | Git_unstage of
        { dir : string option
        ; paths : string list
        } (** {!Git_status} after *)
    | Git_commit of
        { dir : string option
        ; message : string (** empty with [amend]: the commit's own *)
        ; amend : bool
        ; paths : string list (** staged first *)
        } (** {!Git_status.Commit} *)
    | Git_push of { dir : string option }
    (** {!Git_status.Push}: to the upstream, set when there is none *)
    | Generate_text of
        { gen_id : string (** names its [Generate_delta] events *)
        ; kind : Generated.Kind.t
        ; dir : string option (** the worktree, for commits and PRs *)
        ; base : string option (** [Pr]: what it merges into *)
        ; task : string option (** [Branch_name]: what the branch is for *)
        } (** {!Generated} *)
    | Generate_cancel of { gen_id : string }
    | List_adapters of { refresh : bool }
    (** {!Adapter_status.list_of_json}: the composer's agent CLIs on each
        connected host; [refresh] checks again rather than answering from
        what was checked in the last minute *)
    | Retry_models
    (** asks the session's agent CLI for its models again, after it could not
        list them ([state]'s [harness_models]) *)
    | Set_adapter of { adapter : string }
    | Set_adapter_login of
        { adapter : string
        ; login : string option (** a login's ref; [None]: the CLI's own *)
        }
    (** {!Adapter_login.list_of_json}: the CLI runs the user's composer
        sessions on that login from their next turn *)
    | Set_session_login of
        { adapter : string
        ; login : string option (** a login's ref; [None]: follow Settings *)
        } (** Override the adapter login for the current session only. *)
    | Import_adapter_login of
        { adapter : string
        ; host : string option (** id or name; [None]: the session's *)
        ; confirm : bool
        }
    (** {!Adapter_login.Import}: moves the host's own CLI login into
        prigh; without [confirm] only finds it, for the user to consent *)
    | Credentials_list
    | Credentials_set of
        { user : string
        ; email : string
        ; password : (string[@sexp.opaque])
        ; create : bool
        }
    | Credentials_disable_password of { user : string }
    | Credentials_pull
    | Credentials_preview of
        { source : string
        ; target : string
        }
    | Credentials_merge of
        { source : string
        ; target : string
        ; token : (string[@sexp.opaque])
        ; confirmation : string
        ; transfer_admin : bool
        }
    | Backup_status
    | Backup_now (** Superusers. Returns the updated status on completion. *)
    | Set_backup_schedule of
        { enabled : bool
        ; time : string
        }
    | Nix_store_status (** superusers: {!Nix_store_status} *)
    | Nix_store_gc of { delete_generations : Nix_generations.t option }
    (** superusers: {!Nix_gc_progress} events, then a {!Nix_gc_report}; can
        take minutes *)
    | Get_memory (** {!Memory} *)
    | Save_memory of
        { id : string option (** edit this note; [None]: add one *)
        ; title : string option
        ; text : string
        } (** [{note}]: {!Memory.note_of_reply} *)
    | Forget_memory of { id : string }
    | Forget_allowed_call of
        { call : string option
          (** a line of {!State.t.allowed_calls}; [None]: all of them *)
        } (** smart mode judges it again *)
    | Set_memory_enabled of { enabled : bool }
    | Get_custom_instructions (** {!Custom_instructions} *)
    | Save_custom_instruction of
        { id : string option (** edits it; without, adds one *)
        ; title : string option
        ; text : string
        } (** [{note}]: {!Custom_instructions.note_of_reply} *)
    | Remove_custom_instruction of { id : string }
    | Set_custom_instructions_enabled of { enabled : bool }
    | Get_user_info (** {!User_info} *)
    | Set_user_info of { form : User_info.Form.t }
    (** replaces the form: {!User_info}, as saved *)
    | Set_user_info_field of
        { field : string (** {!User_info.Form.fields} *)
        ; value : string (** empty: clears it *)
        } (** {!User_info}, as saved *)
    | Get_mcp_settings (** {!Mcp_settings} *)
    | Add_mcp_servers of (string * Mcp_settings.Transport.t) list
    (** added enabled, all or none; {!Mcp_settings} *)
    | Add_mcp_servers_text of { text : string }
    (** pasted Claude Code [mcpServers] JSON, the backend parses it *)
    | Update_mcp_server of
        { name : string
        ; rename : string option
        ; transport : Mcp_settings.Transport.t
        }
    | Remove_mcp_server of { name : string }
    | Set_mcp_server_enabled of
        { name : string
        ; enabled : bool
        }
  [@@deriving sexp_of, equal]

  val name : t -> string
  val params : t -> (string * Json.t) list
end

val create : id:int -> Method.t -> t
val to_json : t -> Json.t
val to_line : t -> string
