open! Core
open! Import

module Reply_tag = struct
  type t =
    | Ignore
    | Show_error
    | Initial_state
    | Initial_messages
    | Reload_messages
    | Auth_refresh
    | Auth_show
    | Auth_login_picker
    | Auth_logout_picker
    | Share_targets of string (** the login's ref *)
    | Usage_limits of { show : bool }
    (** [usage_limits]: kept for [/accounts]; [show]: [/usage] shows them *)
    | Forge_refresh
    | Prs_picker of string option (** the state asked for *)
    | Pr_shown
    | Pr_form_defaults of
        { title : string option (** the title typed *)
        ; generate : bool
        }
    | Pr_created
    | Pr_drafted of string
    | Commit_staged of
        { command : string (** back in the editor if it fails *)
        ; commit : Commit_command.t
        }
    | Committed of { amend : bool }
    | Commit_drafted of string
    | Pushed
    | Pr_checked_out of int
    | Models_for_picker of string
    | Models_for_switch of string
    | Models_after_login of string
    | Sessions_picker
    | Sessions_cache
    | Session_hits
    | Session_stats
    | Trace
    | Entries_for_fork
    | Entries_for_rewind
    | Entries_for_tree
    | Export_done
    | Sessions_refresh (** the open sessions picker and the cache *)
    | Sessions_deleted
    | Sessions_to_delete of string list (** [/delete]'s arguments *)
    | Archived_to_delete
    | Archive_done of
        { name : string
        ; archived : bool
        }
    | Session_to_archive of
        { arg : string
        ; archived : bool
        }
    | Pin_done of
        { name : string
        ; pinned : bool
        }
    | Session_to_pin of
        { arg : string
        ; pinned : bool
        }
    | Paths_for_autocomplete of string
    | Dirs_for_autocomplete of string
    | Set_model_done of string (** the key requested *)
    | Config
    | Config_saved
    | Default_saved
    | Fallback_shown
    | Fallback_saved of string
    | Default_dir_shown
    | Default_dir_saved of string
    | Compaction_shown
    | Compaction_saved of string
    | Generate_model_shown
    | Generate_model_saved of string
    | Approval_model_shown
    | Approval_model_saved of string
    | Naming_shown
    | Naming_saved of string
    | Auto_archive_shown
    | Auto_archive_saved of string
    | Resume_saved of string
    | Default_host_shown
    | Default_host_saved of string
    | Default_budget_shown
    | Default_budget_saved of string
    | Models_catalog
    | Models_for_scoped
    | Compact_done
    | Trim_points_picker
    | Message_points of [ `Delete | `Trim_after ]
    | Trimmed of [ `Trim | `Trim_after | `Untrim ]
    | Deleted of [ `Delete | `Undelete ]
    | Trim_reload (** the context's messages, after what it hides changed *)
    | Trimmed_shown of string option
    | Git_diff
    | Review_comments of
        { target : P.Git_diff.Target.t
        ; base : string option
        ; direct : bool
        } (** [/review [WORKTREE|BRANCH] [--base REV]]: then the diff *)
    | Review_status of
        { review : P.Review.t
        ; target : P.Git_diff.Target.t
          (** [Dir None]: the session's own worktree *)
        }
    | Review_since of
        { review : P.Review.t
        ; diff : P.Git_diff.t
        } (** then what changed since the files' last actions *)
    | Review_named of
        { command : string
        ; name : string
        ; base : string option
        ; direct : bool
        ; model : string option
        } (** [/review NAME]: [list_worktrees], to find it *)
    | Review_started
    | Abort_done
    | Notice_on_success of string
    | History
    | Prefs_history
    | Dequeued
    | Agent_message of
        { agent_id : string
        ; kind : Queued_message.Kind.t
        ; text : string
        ; retry : string
        }
    | Editor_text
    | Reload_messages_notice of string
    | Reconnect of int (** generation; stale replies are ignored *)
    | Btw of string (** btw id *)
    | Users_list
    | Adapters_shown (** [/adapters] *)
    | Adapter_login_picker of string option (** the adapter named *)
    | Adapter_login_set of string (** the adapter *)
    | Adapter_import_found (** [/adapters import]: for the user to consent *)
    | Adapter_imported
    | Nix_store_shown (** [/nix-gc] *)
    | Nix_gc_done (** [/nix-gc run] *)
    | User_switched
    | Jobs_picker
    | Job_output
    | Job_started
    | Skills_picker
    | Snippets_saved of string (** the notice *)
    | Reminder_added
    | Skills_for_autocomplete of string (** the [Location_cache] key *)
    | Skill_prompt of string (** the [/skill:] text sent *)
    | Mcp_settings_for_picker
    | Mcp_picker of P.Mcp_settings.t (** with the disabled ones listed *)
    | Memory_picker
    | Instructions_picker
    | Instruction_saved of string (** the command, put back on failure *)
    | User_info_shown
    | User_info_saved of string
    | Mcp_reconnected
    | Mcp_approved of string (** server *)
    | Mcp_sign_in_lookup of string (** [/mcp signin NAME]: find its source *)
    | Mcp_sign_out_lookup of string
    | Mcp_sign_in_url of string (** server *)
    | Mcp_signed_out of string
    | Mcp_auth_refreshed
    | Pending
    | Mode_set of string (** the notice *)
    | Refresh_state
    | Subagent_loaded
    (** [get_subagent], for a subagent whose events we missed *)
    | Dir_changed of P.Dir_change.Target.t
    (** [Missing]: confirm creating it; otherwise acknowledge *)
    | Worktrees_picker
    | Worktrees_for_autocomplete of string
    | Refs_for_autocomplete of string
    | Worktree_target of
        { command : string
        ; action : Worktree_command.Action.t
        }
    | Worktree_created
    | Worktree_entered of string
    | Worktree_went_back of P.Session_home.t option
    | Worktree_session_started of
        { path : string
        ; notice : string
        }
    | Worktree_removed of
        { target : string
        ; force : bool
        }
    | Retry_in_editor of
        { command : string
        ; hint : string
        ; then_ : t
        }
  [@@deriving sexp_of, equal]
end

module Command = struct
  type t =
    | Rpc of
        { method_ : string
        ; params : (string * P.Json.t) list
        ; tag : Reply_tag.t
        }
    | Open_browser of string
    | Load_history
    | Append_history of string
    | Copy_to_clipboard of string
    | Suspend
    | Edit_externally of string
    | Reconnect of
        { generation : int
        ; delay_ms : int
        ; session : string option
        ; as_user : string option
        }
    | Relink of
        { generation : int
        ; change : Server_link.Change.t
        }
    | Signin_code of string option
    | Sign_out
    | Notify of
        { mode : Notify.Mode.t
        ; notification : Notify.t
        }
    | Quit
  [@@deriving sexp_of, equal]
end

module Connection = struct
  type t =
    | Connected
    | Reconnecting of
        { attempt : int
        ; generation : int
        ; delay_ms : int
        ; session : string option
          (** the session to resume; dropped once the backend says it no longer
            exists (a never-persisted session has no file) *)
        }
    | Switching of
        { generation : int
        ; previous : t (** back to it when the new server cannot be reached *)
        ; notices : string list
        }
    | Disconnected of { reason : string }
  [@@deriving sexp_of, equal]

  let session_missing error = String.is_prefix error ~prefix:"no session "
  let max_delay_ms = 60_000
  let max_attempt = 9

  (* 250ms, 500ms, 1s, ... capped at 60s. Check the cap before calculating the
     exponential backoff so that a large attempt cannot overflow the integer
     arithmetic. *)
  let delay_ms ~attempt =
    if attempt >= max_attempt
    then max_delay_ms
    else (
      let exponent = if attempt <= 1 then 0 else attempt - 1 in
      250 * Int.pow 2 exponent)
  ;;

  let next_attempt attempt =
    if attempt >= max_attempt then max_attempt else attempt + 1
  ;;
end

module Action = struct
  type t =
    | Start
    | Key of Key.t
    | Intent of Intent.t
    | Event of P.Event.t
    | Protocol_error of string
    | Stderr of string
    | Backend_closed
    | Reply of Reply_tag.t * (P.Json.t, string) Result.t
    | Tick
    | Set_home of string
    | Set_utc_offset of Time_ns.Span.t
    | Focus of bool
    | Hello of P.Hello_reply.t
    | Server_link of Server_link.t
    | Relinked of
        { generation : int
        ; outcome : Server_link.Outcome.t
        }
    | Rejected of string
    | Signin_required of string
    | Signin_code_prompt of Server_link.Code_prompt.t
    | Resize of
        { width : int
        ; height : int
        }
  [@@deriving sexp_of]
end

module Model = struct
  type t =
    { state : P.State.t option
    ; models : P.Model.t list
    ; auth : P.Auth_status.t list
    ; usage_limits : P.Subscription_usage.t option
      (** the last [usage_limits] answer: the logins' limits *)
    ; forge : P.Forge_account.t list
    ; transcript : Transcript.t
    ; agents : Agent_view.t list
    ; focus : [ `Main | `Agent of string ]
    ; editor : Editor.t
    ; mode : Mode.t
    ; autocomplete : Autocomplete.t option
    ; sessions : P.Session_summary.t list option
    ; sessions_changes : int
    ; sessions_asked : int
    ; known_sessions : (Session_link.Known.t[@sexp.opaque])
    ; skills : P.Skill.t list Location_cache.t
    ; worktrees : P.Worktree.Listing.t Location_cache.t
    ; refs : P.Git_diff.Refs.t Location_cache.t
      (** the repository's branches and tags, for [/review]'s completion *)
    ; known_paths : String.Set.t
    ; queued_messages : Queued_message.t list
    ; agent_queues : Agent_queues.t
    ; login_lines : string list
    ; viewport : Viewport.t
    ; pending_quit : bool
    ; spinner : int
    ; activity : Activity.t
    ; verbosity : Verbosity.t
    ; transcript_filter : Transcript_filter.t
    ; config : P.Config.t option
    ; home : string option
    ; client_id : string option (** our host id, from [hello] *)
    ; namespace : string option
    ; user : string option
    ; superuser : bool
    ; pasted_text : bool
    ; deployed : P.Deployed_engines.t
    ; stderr_tail : string list
    ; pending_confirms : P.Pending.Confirm.t list
    ; pending_questions : P.Pending.Ask.t list
    ; connection : Connection.t
    ; reconnect_generation : int
    ; btw : Btw_box.t option
    ; btw_seq : int
    ; commit_draft : Commit_draft.t option
    ; gen_seq : int
    ; width : int
    ; height : int
    ; quitting : bool
    ; utc_offset : Time_ns.Span.t
    ; terminal_focus : Focus.t
    ; server : Server_link.t option
    ; notice : Notice.t option
    ; nix_gc : P.Nix_gc_progress.t option
    ; sidebar : bool
    }
  [@@deriving sexp_of]

  let running t =
    Option.value_map t.state ~default:false ~f:(fun s -> s.running)
  ;;

  let activity t =
    Activity.asking
      (Activity.set_running t.activity (running t))
      ~confirms:
        ((not (List.is_empty t.pending_confirms))
         ||
         match t.mode with
         | Confirm { action = Tool_confirm _; _ } -> true
         | _ -> false)
      ~questions:
        ((not (List.is_empty t.pending_questions))
         ||
         match t.mode with
         | Question _ -> true
         | _ -> false)
  ;;

  let agents_running t =
    List.exists t.agents ~f:(fun (a : Agent_view.t) ->
      Agent_view.Status.equal a.status Running)
    || Option.exists t.state ~f:(fun s ->
      List.exists s.subagents ~f:(fun a -> a.running))
  ;;

  let jobs_running t =
    Option.exists t.state ~f:(fun s ->
      List.exists s.jobs ~f:(fun (j : P.State.Job.t) -> j.running))
  ;;

  let backend_gone t =
    match t.connection with
    | Connected -> false
    | Reconnecting _ | Switching _ | Disconnected _ -> true
  ;;

  let acting_as t =
    P.Hello_reply.acting_as
      { client_id = ""
      ; namespace = t.namespace
      ; user = t.user
      ; superuser = t.superuser
      ; features = []
      ; deployed = Prigh_protocol.Deployed_engines.harness_only
      }
  ;;
end

open Model

let rpc ?(params = []) ?(tag = Reply_tag.Show_error) method_ =
  Command.Rpc { method_; params; tag }
;;

let call ?(tag = Reply_tag.Show_error) (method_ : P.Request.Method.t) =
  Command.Rpc
    { method_ = P.Request.Method.name method_
    ; params = P.Request.Method.params method_
    ; tag
    }
;;

let str = P.Json.str

let focused_agent m =
  match m.focus with
  | `Main -> None
  | `Agent id -> Agent_view.find m.agents id
;;

let shown_queue m =
  match m.focus with
  | `Main -> m.queued_messages
  | `Agent agent_id -> Agent_queues.messages m.agent_queues ~agent_id
;;

let editor_row_count m =
  let inner = Int.max 1 (m.width - 2) in
  List.sum
    (module Int)
    (Editor.lines m.editor)
    ~f:(fun line -> List.length (Text_width.chunks line ~width:inner))
;;

let layout m =
  Layout.compute
    ~width:m.width
    ~height:m.height
    ~sidebar:m.sidebar
    ~editor_rows:(editor_row_count m)
;;

let transcript_width m = (layout m).main_width

let unfiltered_transcript m =
  match m.focus with
  | `Main -> m.transcript
  | `Agent id ->
    (match Agent_view.find m.agents id with
     | Some agent -> agent.transcript
     | None -> m.transcript)
;;

(* What the transcript shows: [/filter] leaves out the kinds it hides. *)
let focused_transcript m =
  Transcript.filter (unfiltered_transcript m) m.transcript_filter
;;

let with_sessions m sessions =
  { m with
    sessions = Some sessions
  ; known_sessions = Session_link.Known.create sessions
  }
;;

let transcript_line_count m =
  Transcript.line_count
    ~sessions:m.known_sessions
    (focused_transcript m)
    ~width:(transcript_width m)
    ~verbosity:m.verbosity
;;

(* A focused subagent's header takes the transcript's first row. *)
let transcript_rows m =
  let rows = (layout m).main_rows in
  match m.focus with
  | `Agent _ -> Int.max 0 (rows - 1)
  | `Main -> rows
;;

(* Counts what [change] appended beneath an anchored viewport. *)
let counting_arrivals m ~change =
  match m.viewport with
  | Viewport.Follow -> change m
  | Viewport.Anchored _ ->
    let before = unfiltered_transcript m in
    let m = change m in
    (match m.viewport with
     | Viewport.Follow -> m
     | Viewport.Anchored { top; new_lines; new_items } ->
       let added =
         Transcript.arrivals
           ~sessions:m.known_sessions
           ~before
           (unfiltered_transcript m)
           ~filter:m.transcript_filter
           ~width:(transcript_width m)
           ~verbosity:m.verbosity
       in
       { m with
         viewport =
           Viewport.Anchored
             { top
             ; new_lines = new_lines + Int.max 0 added.lines
             ; new_items = new_items + Int.max 0 added.items
             }
       })
;;

(* The single place transcript edits go through so the anchored viewport can
   count what is appended beneath it. *)
let with_transcript m ~f =
  counting_arrivals m ~change:(fun m -> { m with transcript = f m.transcript })
;;

(* Same as [with_transcript] but for the agent list, so streaming inside a
   focused subagent still bumps the anchored viewport. *)
let update_agents m ~f =
  counting_arrivals m ~change:(fun m -> { m with agents = f m.agents })
;;

(* Acknowledgements go to the notice slot and expire; [log] is for what
   belongs to the session's history. *)
let notice ?severity m text =
  { m with notice = Some (Notice.create ?severity text) }
;;

let log ?severity m text =
  with_transcript m ~f:(fun t -> Transcript.notice ?severity t text)
;;

let error m text = notice ~severity:Error m text
let warn m text = notice ~severity:Warn m text

let with_state m ~f =
  match m.state with
  | Some state -> notice m (f state), []
  | None -> warn m "not connected to the backend yet", []
;;

let confirm_tool m (c : P.Pending.Confirm.t) =
  { m with
    mode =
      Confirm { question = Confirm_prompt.title c; action = Tool_confirm c }
  ; autocomplete = None
  }
;;

let same_confirm (a : P.Pending.Confirm.t) (b : P.Pending.Confirm.t) =
  String.equal a.call_id b.call_id
  && Option.equal String.equal a.agent_id b.agent_id
;;

(* What is shown or queued already is not added again ([get_pending] after
   the events). *)
let add_pending_confirms m confirms =
  let known (c : P.Pending.Confirm.t) =
    List.exists m.pending_confirms ~f:(same_confirm c)
    ||
    match m.mode with
    | Confirm { action = Tool_confirm shown; _ } -> same_confirm shown c
    | Text_prompt { action = Deny_reason { confirm; _ }; _ } ->
      same_confirm confirm c
    | _ -> false
  in
  { m with
    pending_confirms =
      m.pending_confirms @ List.filter confirms ~f:(Fn.non known)
  }
;;

let add_pending_questions m questions =
  let known (q : P.Pending.Ask.t) =
    List.exists m.pending_questions ~f:(fun p ->
      String.equal p.call_id q.call_id)
    ||
    match m.mode with
    | Question { call_id; _ } -> String.equal call_id q.call_id
    | _ -> false
  in
  { m with
    pending_questions =
      m.pending_questions @ List.filter questions ~f:(Fn.non known)
  }
;;

(* Confirmations first, then the model's questions, one dialog at a time. *)
let maybe_open_pending m =
  if Model.backend_gone m
  then m
  else (
    match m.mode, m.pending_confirms, m.pending_questions with
    | (Editing | Output _), c :: rest, _ ->
      { (confirm_tool m c) with pending_confirms = rest }
    | (Editing | Output _), [], (q : P.Pending.Ask.t) :: rest ->
      { m with
        mode =
          Question
            { call_id = q.call_id
            ; form = Question_form.create ?deadline:q.deadline q.questions
            }
      ; autocomplete = None
      ; pending_questions = rest
      }
    | _ -> m)
;;

let answer_confirm
      ?reason
      m
      (c : P.Pending.Confirm.t)
      (answer : Confirm_prompt.Answer.t)
  =
  ( log m (Confirm_prompt.acknowledgement c answer)
  , [ rpc
        "tool_confirm_respond"
        ~params:(Confirm_prompt.params c answer ~reason)
        ~tag:Show_error
    ] )
;;

let verbosity_notice = function
  | Verbosity.Quiet ->
    "view: quiet — intermediate output and thinking are hidden"
  | Normal -> "view: normal — tool output is summarised"
  | Verbose -> "view: verbose — everything is shown"
;;

let log_block m content =
  with_transcript m ~f:(fun t -> Transcript.add t (Block content))
;;

(* Over the transcript, unless a dialog is open: then into it, so that a
   late reply is not lost. *)
let output m ~title content =
  if Mode.is_dialog m.mode
  then log_block m content
  else
    { m with
      mode = Output (Output_box.create ~title content)
    ; autocomplete = None
    }
;;

let follow m = { m with viewport = Viewport.Follow }

(* Paths shown are on the active tool host, so [~] is its home. Ours when
   that host is this frontend's own and did not say, or when no host says
   (a backend predating [Host.home]). *)
let host_home m =
  match m.state with
  | None -> m.home
  | Some (s : P.State.t) ->
    let says = List.exists s.hosts ~f:(fun h -> Option.is_some h.home) in
    (match List.find s.hosts ~f:(fun h -> String.equal h.id s.active_host) with
     | Some { home = Some home; _ } -> Some home
     | Some h when Option.exists m.client_id ~f:(String.equal h.id) -> m.home
     | Some _ | None -> if says then None else m.home)
;;

let tilde m path =
  match host_home m with
  | Some home when String.equal path home -> "~"
  | Some home
    when (not (String.equal home "/"))
         && String.is_prefix path ~prefix:(home ^ "/") ->
    "~" ^ String.drop_prefix path (String.length home)
  | _ -> path
;;

let banner m (state : P.State.t) : Content.Line.t =
  let where =
    match state.session_name with
    | Some name -> sprintf "%s %S" (tilde m state.cwd) name
    | None -> tilde m state.cwd
  in
  [ { text =
        sprintf "prigh in %s · /help · Esc aborts · Ctrl+C twice quits" where
    ; style = Style.fg Gray
    }
  ]
;;

let set_verbosity m verbosity =
  follow (notice { m with verbosity } (verbosity_notice verbosity))
;;

let init =
  { state = None
  ; models = []
  ; auth = []
  ; usage_limits = None
  ; forge = []
  ; transcript = Transcript.empty
  ; agents = []
  ; focus = `Main
  ; editor = Editor.empty
  ; mode = Editing
  ; autocomplete = None
  ; sessions = None
  ; sessions_changes = 0
  ; sessions_asked = 0
  ; known_sessions = Session_link.Known.empty
  ; skills = Location_cache.empty
  ; worktrees = Location_cache.empty
  ; refs = Location_cache.empty
  ; known_paths = String.Set.empty
  ; queued_messages = []
  ; agent_queues = []
  ; login_lines = []
  ; viewport = Viewport.Follow
  ; pending_quit = false
  ; spinner = 0
  ; activity = Idle
  ; verbosity = Verbosity.Normal
  ; transcript_filter = Transcript_filter.all
  ; config = None
  ; home = None
  ; client_id = None
  ; namespace = None
  ; user = None
  ; superuser = false
  ; pasted_text = false
  ; deployed = P.Deployed_engines.harness_only
  ; stderr_tail = []
  ; pending_confirms = []
  ; pending_questions = []
  ; connection = Connected
  ; reconnect_generation = 0
  ; btw = None
  ; btw_seq = 0
  ; commit_draft = None
  ; gen_seq = 0
  ; width = 80
  ; height = 24
  ; quitting = false
  ; utc_offset = Time_ns.Span.zero
  ; terminal_focus = Unknown
  ; server = None
  ; notice = None
  ; nix_gc = None
  ; sidebar = false
  }
;;

(* What a new connection shows, also after [/connect] and [/signin]. *)
let refill_commands =
  [ rpc "get_state" ~tag:Initial_state
  ; rpc "get_messages" ~tag:Initial_messages
  ; rpc "auth_status" ~tag:Auth_refresh
  ; call Forge_status ~tag:Forge_refresh
  ; rpc "get_config" ~tag:Config
  ; rpc "list_models" ~tag:Models_catalog
  ; rpc "get_pending" ~tag:Pending
  ; rpc "list_sessions" ~tag:Sessions_cache
  ]
;;

(* The user's prompt history is the backend's ([get_prefs], [push_pref]),
   shared with prigh-web; [~/.prigh/history] is this machine's, read first
   and for when the backend keeps none or is out of reach. *)
let history_key = "history"
let history_max = 500

(* [/filter]'s kinds hidden, as [Transcript_filter.to_string]. *)
let filter_key = "tui.transcript-filter"

let filter_notice filter =
  match Transcript_filter.summary filter with
  | None -> "filter: everything shown"
  | Some summary -> sprintf "filter: %s — /filter all shows everything" summary
;;

let set_filter m filter =
  ( follow (notice { m with transcript_filter = filter } (filter_notice filter))
  , [ rpc
        "set_prefs"
        ~params:
          (P.Prefs.set_params
             [ { key = filter_key
               ; value =
                   (if Transcript_filter.is_all filter
                    then None
                    else Some (`String (Transcript_filter.to_string filter)))
               }
             ])
        ~tag:Ignore
    ] )
;;

(* The backend's copy, at startup and when another TUI changes it. *)
let filter_of_prefs m (changes : P.Prefs.Change.t list) =
  match List.find changes ~f:(fun c -> String.equal c.key filter_key) with
  | None -> m
  | Some { value = Some (`String s); _ } ->
    { m with transcript_filter = Transcript_filter.of_string s }
  | Some _ -> { m with transcript_filter = Transcript_filter.all }
;;

let filter_of_picker picker =
  let checked = Picker.checked picker in
  Transcript_filter.of_hidden
    (List.filter Transcript_filter.Kind.all ~f:(fun kind ->
       not (Set.mem checked (Transcript_filter.Kind.name kind))))
;;

let start_commands =
  refill_commands
  @ [ Command.Load_history
    ; rpc
        "get_prefs"
        ~params:(P.Prefs.get_params ~keys:[ history_key; filter_key ])
        ~tag:Prefs_history
    ]
;;

(* Newest first, as the backend keeps it. *)
let history_of_json = function
  | Some (`Array items) ->
    Some
      (List.filter_map items ~f:(function
         | `String s -> Some s
         | _ -> None))
  | _ -> None
;;

let set_backend_history m entries =
  if Editor.browsing_history m.editor
  then m
  else { m with editor = Editor.set_history m.editor (List.rev entries) }
;;

let push_history text =
  rpc
    "push_pref"
    ~params:
      (P.Prefs.push_params ~key:history_key (`String text) ~max:history_max)
    ~tag:Ignore
;;

let decode_list json ~f =
  match json with
  | `Array items -> Or_error.all (List.map items ~f)
  | other -> Or_error.errorf "expected array, got %s" (P.Json.to_string other)
;;

let strings json = decode_list json ~f:P.Json.to_string_or_error

(* The texts given back, each with its pasted texts ([pasted] is there when
   any has some). *)
let decode_restored json =
  let open Or_error.Let_syntax in
  let%bind restored =
    match P.Json.field json "restored" with
    | None -> Ok []
    | Some (`Array _ as items) -> strings items
    | Some other ->
      Or_error.errorf
        "restored: expected array, got %s"
        (P.Json.to_string other)
  in
  let%bind pasted = P.Json.optional_list_field json "pasted" ~f:strings in
  match List.zip restored pasted with
  | Ok pairs -> Ok pairs
  | Unequal_lengths -> Ok (List.map restored ~f:(fun text -> text, []))
;;

(* A message given back to the editor: its pasted texts are tokens again,
   where the text names them or else after it. *)
let restore_pasted editor (text, pasted) =
  let editor, pairs =
    List.fold_mapi pasted ~init:editor ~f:(fun i editor p ->
      let editor, token = Editor.paste_token editor p in
      editor, (sprintf "[%s]" (Pasted_text.name (i + 1)), token))
  in
  let missing =
    List.filter_map pairs ~f:(fun (name, token) ->
      Option.some_if (not (String.is_substring text ~substring:name)) token)
  in
  ( editor
  , String.concat
      ~sep:" "
      (List.filter
         (Pasted_text.replace_tokens text pairs :: missing)
         ~f:(Fn.non String.is_empty)) )
;;

(* A provider prigh has no login for is a CLI's (Codex, Claude Code), which
   lists only what its own login offers. *)
let logged_in m provider =
  match
    List.find m.auth ~f:(fun (a : P.Auth_status.t) ->
      String.equal a.provider provider)
  with
  | None -> not (List.is_empty m.auth)
  | Some a -> Option.is_some a.configured
;;

(** Models Ctrl+P / Ctrl+T / [/scoped-models] operate on, in catalog order. *)
let effective_scope m =
  match m.config with
  | Some { P.Config.scoped_models = _ :: _ as keys; _ } ->
    List.filter m.models ~f:(fun (model : P.Model.t) ->
      List.mem keys model.key ~equal:String.equal)
  | _ ->
    let logged =
      List.filter m.models ~f:(fun model -> logged_in m model.provider)
    in
    if List.is_empty logged then m.models else logged
;;

(* Empty when every model is in scope: a mark on every row says nothing. *)
let scoped_keys m =
  let scope = effective_scope m in
  if List.length scope >= List.length m.models
  then String.Set.empty
  else
    String.Set.of_list
      (List.map scope ~f:(fun (model : P.Model.t) -> model.key))
;;

(* ---- pickers ---------------------------------------------------------- *)

let open_picker m kind picker =
  if Mode.is_dialog m.mode
  then warn m "close the current dialog first (Esc)"
  else { m with mode = Picker { kind; picker }; pending_quit = false }
;;

let format_price (c : P.Model.Cost.t) =
  if Float.(c.input = 0. && c.output = 0.)
  then "price unknown"
  else sprintf "$%g/$%g per M" c.input c.output
;;

let format_tokens n =
  if Float.(n < 1000.)
  then sprintf "%.0f" n
  else if Float.(n < 10000.)
  then sprintf "%.1fk" (n /. 1e3)
  else if Float.(n < 1e6)
  then sprintf "%.0fk" (Float.round (n /. 1e3))
  else if Float.(n < 1e7)
  then sprintf "%.1fM" (n /. 1e6)
  else sprintf "%.0fM" (Float.round (n /. 1e6))
;;

let filter_placeholder_models ~keep models =
  let providers_with_real =
    List.fold models ~init:String.Set.empty ~f:(fun acc (model : P.Model.t) ->
      if String.equal model.id "default"
      then acc
      else Set.add acc model.provider)
  in
  List.filter models ~f:(fun (model : P.Model.t) ->
    (not (String.equal model.id "default"))
    || keep model
    || not (Set.mem providers_with_real model.provider))
;;

let format_model_key m key =
  if List.length (P.Engine_mode.deployed_modes m.deployed) > 1
  then (
    match
      List.find m.models ~f:(fun (model : P.Model.t) ->
        String.equal model.key key)
    with
    | Some model ->
      P.Engine_mode.format_model ~name:model.name ~provider:model.provider
    | None ->
      (match String.lsplit2 key ~on:'/' with
       | Some (provider, id) -> P.Engine_mode.format_model ~name:id ~provider
       | None -> key))
  else key
;;

let model_items m ~logged_in_only =
  let current = Option.map m.state ~f:(fun s -> s.model.key) in
  let scoped = scoped_keys m in
  let multi_mode = List.length (P.Engine_mode.deployed_modes m.deployed) > 1 in
  let models =
    filter_placeholder_models
      ~keep:(fun model -> Option.equal String.equal current (Some model.key))
      m.models
  in
  let models =
    if logged_in_only
    then List.filter models ~f:(fun model -> logged_in m model.provider)
    else models
  in
  List.map models ~f:(fun (model : P.Model.t) ->
    let logged = logged_in m model.provider in
    let scoped_mark = if Set.mem scoped model.key then " ◆" else "" in
    let mode = P.Engine_mode.of_provider model.provider in
    let label =
      if multi_mode
      then P.Engine_mode.format_model ~name:model.name ~provider:model.provider
      else model.name
    in
    let provider_detail =
      if P.Engine_mode.equal mode Native
      then model.key
      else P.Session_engine.harness_label model.provider
    in
    let search =
      if multi_mode
      then
        sprintf
          "%s @ %s %s %s"
          model.name
          (P.Engine_mode.to_string mode)
          (P.Session_engine.harness_label model.provider)
          model.key
      else model.name ^ " " ^ model.key
    in
    Picker.Item.create
      ~id:model.key
      ~detail:
        (String.concat
           ~sep:"  "
           ([ provider_detail ^ scoped_mark ]
            @ (if model.context_window > 0
               then
                 [ "ctx " ^ format_tokens (Float.of_int model.context_window) ]
               else [])
            @ [ format_price model.cost ]
            @ if logged then [] else [ "not logged in" ]))
      ~search
      ~marked:
        (Option.value_map current ~default:false ~f:(String.equal model.key))
      ~dimmed:(not logged)
      label)
;;

(* The session's agent CLI could not list its models: what to do about it,
   as commands, above the models. *)
let harness_fixes m =
  match m.state with
  | Some { engine = { models = Some (Failed { message; fixes; _ }); _ }; _ } ->
    List.map fixes ~f:(fun fix ->
      Picker.Item.create
        ~id:(P.Harness_models.Fix.command fix)
        ~detail:(P.Harness_models.Fix.command fix ^ "  " ^ message)
        (P.Harness_models.Fix.label fix))
  | _ -> []
;;

let model_picker_value m ~logged_in_only ~query =
  let title = if logged_in_only then "Model (logged in)" else "Model" in
  let title =
    match m.state with
    | Some ({ engine = { models = Some (Failed _); _ }; _ } as s) ->
      sprintf
        "%s: %s"
        title
        (P.Session_engine.model_label
           s.engine
           ~model:(P.Model.display_name s.model))
    | _ -> title
  in
  Picker.create ~query ~title (harness_fixes m @ model_items m ~logged_in_only)
;;

let model_picker ?(logged_in_only = false) m ~query =
  open_picker
    m
    (Models { logged_in_only })
    (model_picker_value m ~logged_in_only ~query)
;;

let scoped_models_picker m =
  let checked =
    match m.config with
    | Some { P.Config.scoped_models = _ :: _ as keys; _ } ->
      String.Set.of_list keys
    | _ -> scoped_keys m
  in
  let multi_mode = List.length (P.Engine_mode.deployed_modes m.deployed) > 1 in
  let models =
    filter_placeholder_models
      ~keep:(fun model -> Set.mem checked model.key)
      m.models
  in
  let items =
    List.map models ~f:(fun (model : P.Model.t) ->
      let label =
        if multi_mode
        then
          P.Engine_mode.format_model ~name:model.name ~provider:model.provider
        else model.name
      in
      let detail =
        if P.Engine_mode.equal (P.Engine_mode.of_provider model.provider) Native
        then model.name
        else P.Session_engine.harness_label model.provider
      in
      Picker.Item.create ~id:model.key ~detail label)
  in
  open_picker
    m
    Scoped_models
    (Picker.create ~multi:true ~checked ~title:"Scoped models" items)
;;

let thinking_picker m =
  let current =
    Option.map m.state ~f:(fun s -> P.Thinking.normalize s.thinking)
  in
  let options =
    Option.value_map m.state ~default:P.Thinking.all ~f:(fun s ->
      P.Thinking.options s.model)
  in
  let title =
    Option.value_map m.state ~default:"Thinking level" ~f:(fun s ->
      "Thinking level for " ^ P.Model.display_name s.model)
  in
  let items =
    List.map options ~f:(fun level ->
      Picker.Item.create
        ~id:level
        ~detail:(P.Thinking.description level)
        ~marked:
          (Option.value_map current ~default:false ~f:(String.equal level))
        (P.Thinking.label level))
  in
  open_picker m Thinking (Picker.create ~title items)
;;

(* ---- engines ------------------------------------------------------------ *)

let current_choice m =
  Option.map m.state ~f:(fun (s : P.State.t) ->
    P.Deployed_engines.Choice.of_session s.engine)
;;

(* [/new]'s choices, or [/engine]'s (the composer's adapters): this session's
   first. *)
let engine_choices m ~switch =
  let choices =
    if switch
    then P.Deployed_engines.switch_targets m.deployed
    else P.Deployed_engines.choices m.deployed
  in
  match current_choice m with
  | Some c when List.mem choices c ~equal:P.Deployed_engines.Choice.equal ->
    c :: List.filter choices ~f:(Fn.non (P.Deployed_engines.Choice.equal c))
  | _ -> choices
;;

let engine_picker ?choices ?mode_label m ~switch =
  let current = current_choice m in
  let choices = Option.value choices ~default:(engine_choices m ~switch) in
  let items =
    List.map choices ~f:(fun c ->
      let key = P.Deployed_engines.Choice.key c in
      let label = P.Deployed_engines.Choice.label c in
      let mode = P.Engine_mode.to_string (P.Engine_mode.of_adapter c.adapter) in
      Picker.Item.create
        ~id:key
        ~search:(sprintf "%s %s %s" key label mode)
        ~detail:(P.Deployed_engines.Choice.describe c)
        ~marked:(Option.equal P.Deployed_engines.Choice.equal current (Some c))
        label)
  in
  let base_title =
    if switch then "Switch this session to" else "New session on"
  in
  let title =
    match mode_label with
    | Some ml -> sprintf "%s (%s)" base_title ml
    | None -> base_title
  in
  open_picker m (Engines { switch }) (Picker.create ~title items)
;;

let new_session_on m (c : P.Deployed_engines.Choice.t) =
  ( m
  , [ rpc
        "new_session"
        ~params:(P.Deployed_engines.Choice.params c)
        ~tag:
          (Reload_messages_notice
             (sprintf "new %s session" (P.Deployed_engines.Choice.label c)))
    ] )
;;

let switch_adapter m (c : P.Deployed_engines.Choice.t) =
  let target = Option.value c.adapter ~default:c.engine in
  match c.adapter with
  | _
    when Option.equal
           P.Deployed_engines.Choice.equal
           (current_choice m)
           (Some c) ->
    notice m (sprintf "already on %s" (P.Deployed_engines.Choice.label c)), []
  | Some _ | None ->
    ( notice m (sprintf "switching to %s…" (P.Deployed_engines.Choice.label c))
    , [ call (Set_adapter { adapter = target }) ] )
;;

let engine_chosen m ~switch arg =
  let choices =
    if switch
    then P.Deployed_engines.switch_targets m.deployed
    else P.Deployed_engines.choices m.deployed
  in
  match P.Engine_mode.of_string arg with
  | Some mode ->
    let matching =
      List.filter (engine_choices m ~switch) ~f:(fun c ->
        P.Engine_mode.equal (P.Engine_mode.of_adapter c.adapter) mode)
    in
    (match matching with
     | [ c ] -> if switch then switch_adapter m c else new_session_on m c
     | _ :: _ :: _ ->
       ( engine_picker
           ~choices:matching
           ~mode_label:(P.Engine_mode.label mode)
           m
           ~switch
       , [] )
     | [] ->
       (match P.Deployed_engines.find_in choices arg with
        | Error e -> error m (Error.to_string_hum e), []
        | Ok c -> if switch then switch_adapter m c else new_session_on m c))
  | None ->
    (match P.Deployed_engines.find_in choices arg with
     | Error e -> error m (Error.to_string_hum e), []
     | Ok c -> if switch then switch_adapter m c else new_session_on m c)
;;

let new_command m args =
  match args with
  | [] when P.Deployed_engines.has_choice m.deployed ->
    engine_picker m ~switch:false, []
  | [] -> m, [ rpc "new_session" ~tag:(Reload_messages_notice "new session") ]
  | [ arg ] when P.Deployed_engines.has_choice m.deployed ->
    engine_chosen m ~switch:false arg
  | [ _ ] ->
    ( error m "this backend runs only the harness: /new starts a session on it"
    , [] )
  | _ -> error m "usage: /new [engine]  (e.g. /new codex)", []
;;

let engine_command m args =
  match args, P.Deployed_engines.switch_targets m.deployed with
  | _, [] ->
    ( error
        m
        "this backend runs no composer adapters: start it with -engines \
         harness,composer -adapters codex,claude to switch between them"
    , [] )
  | [], _ -> engine_picker m ~switch:true, []
  | [ arg ], _ -> engine_chosen m ~switch:true arg
  | _ -> error m "usage: /engine [adapter]  (e.g. /engine claude)", []
;;

let verbosity_picker m =
  let items =
    List.map Verbosity.all ~f:(fun verbosity ->
      Picker.Item.create
        ~id:(Verbosity.name verbosity)
        ~marked:(Verbosity.equal verbosity m.verbosity)
        (String.capitalize (Verbosity.name verbosity)))
  in
  open_picker m Verbosity (Picker.create ~title:"Transcript verbosity" items)
;;

let filter_picker m =
  let items =
    List.map Transcript_filter.Kind.all ~f:(fun kind ->
      Picker.Item.create
        ~id:(Transcript_filter.Kind.name kind)
        ~detail:(Transcript_filter.Kind.detail kind)
        (Transcript_filter.Kind.label kind))
  in
  let checked =
    List.filter
      Transcript_filter.Kind.all
      ~f:(Transcript_filter.shows m.transcript_filter)
    |> List.map ~f:Transcript_filter.Kind.name
    |> String.Set.of_list
  in
  open_picker
    m
    Transcript_filter
    (Picker.create ~multi:true ~checked ~title:"Show in the transcript" items)
;;

let login_items m =
  List.concat_map m.auth ~f:(fun (s : P.Auth_status.t) ->
    List.map s.methods ~f:(fun meth ->
      let configured =
        match s.configured with
        | Some c when String.equal c.method_ meth.method_ ->
          sprintf "logged in via %s" c.source
        | _ -> ""
      in
      match s.custom with
      | Some c ->
        Picker.Item.create
          ~id:(s.provider ^ " " ^ meth.method_)
          ~detail:(sprintf "custom: %s (%s)" c.base_url c.api)
          ~search:(s.provider ^ " custom " ^ c.base_url)
          (s.name ^ " (edit)")
      | None ->
        Picker.Item.create
          ~id:(s.provider ^ " " ^ meth.method_)
          ~detail:
            (String.strip
               (Provider_logins.own_label ~provider:s.name meth.label
                ^ "  "
                ^ configured))
          ~marked:(not (String.is_empty configured))
          (s.name ^ " (" ^ meth.method_ ^ ")")))
  @ [ Picker.Item.create
        ~id:"custom api_key"
        ~detail:"aiproxy, LiteLLM, OpenRouter, vLLM, Ollama, ..."
        "custom (add an OpenAI-compatible endpoint)"
    ]
  @ Forge_accounts.login_items m.forge
;;

let login_picker m =
  open_picker m Login (Picker.create ~title:"Log in to" (login_items m))
;;

(* A custom provider's logout asks itself what to remove (a backend login
   prompt), so it needs no confirmation here. *)
let logout m provider =
  if
    List.exists m.auth ~f:(fun s ->
      String.equal s.provider provider && Option.is_some s.custom)
  then m, [ rpc "logout" ~params:[ "provider", str provider ] ]
  else
    ( { m with
        mode =
          Confirm
            { question =
                sprintf
                  "Log out of %s and delete its credential? (y/n)"
                  provider
            ; action = Logout provider
            }
      }
    , [] )
;;

let logout_items m =
  List.filter_map m.auth ~f:(fun (s : P.Auth_status.t) ->
    Option.map s.configured ~f:(fun c ->
      Picker.Item.create
        ~id:s.provider
        ~detail:
          (match s.custom with
           | Some custom ->
             sprintf "custom: %s, key: %s" custom.base_url c.source
           | None -> sprintf "%s via %s" c.method_ c.source)
        s.name))
  @ Forge_accounts.logout_items m.forge
;;

let logout_picker m =
  let items = logout_items m in
  if List.is_empty items
  then notice m "no provider or git host is signed in; /login signs in"
  else open_picker m Logout (Picker.create ~title:"Log out of" items)
;;

let current_session m = Option.map m.state ~f:(fun s -> s.session_path)

let sessions_picker ?named_only m (sessions : P.Session_summary.t list) =
  let selection = Session_selection.create ?named_only sessions in
  let picker =
    Session_selection.picker selection ~current:(current_session m)
  in
  if List.is_empty (Picker.visible picker)
  then notice m "no saved sessions"
  else open_picker m (Sessions selection) picker
;;

(* Back in the editor (unless something else is there now), to correct rather
   than retype. *)
let restore_command m command =
  if Editor.is_empty m.editor
  then { m with editor = Editor.set_text m.editor command }
  else m
;;

(* ---- provider logins -------------------------------------------------- *)

let logins_picker ?(query = "") ?section m ~title rows =
  let items =
    List.map rows ~f:(fun (r : Provider_logins.Row.t) ->
      Picker.Item.create
        ?section
        ~id:r.id
        ~detail:r.detail
        ~marked:r.marked
        r.label)
  in
  open_picker m Commands (Picker.create ~query ~title items)
;;

let logins_request m command (r : Provider_logins.Request.t) =
  ( m
  , [ rpc
        r.method_
        ~params:r.params
        ~tag:
          (Retry_in_editor
             { command; hint = ""; then_ = Notice_on_success r.done_ })
    ] )
;;

let confirm_logout m (l : Provider_logins.Login.t) =
  { m with
    mode =
      Confirm
        { question =
            sprintf
              "Log out of %s and delete its credential? (y/n)"
              (Provider_logins.title l)
        ; action =
            Logout_login
              { provider = l.provider.provider; account = l.account.id }
        }
  }
;;

let share_picker m ~ref_ users =
  match Provider_logins.find m.auth ref_, users with
  | Error e, _ -> error m e
  | Ok _, [] -> notice m "no other users on this server to share with"
  | Ok l, users ->
    logins_picker
      m
      ?section:(Provider_logins.share_note l)
      ~title:(Provider_logins.share_title l)
      (Provider_logins.share_rows_for l users)
;;

let logins_picker_title = "Logins"

(* An open [/accounts] picker shows the logins' latest usage. *)
let logins_refreshed m =
  match m.mode with
  | Picker { kind = Commands; picker }
    when String.equal (Picker.title picker) logins_picker_title ->
    { m with
      mode =
        Picker
          { kind = Commands
          ; picker =
              Picker.set_items
                picker
                (List.map
                   (Provider_logins.rows
                      ?usage:m.usage_limits
                      m.auth
                      ~session:m.state)
                   ~f:(fun (r : Provider_logins.Row.t) ->
                     Picker.Item.create
                       ~id:r.id
                       ~detail:r.detail
                       ~marked:r.marked
                       r.label))
          }
    }
  | _ -> m
;;

(* [/usage]: each login's limits and what ran on it. *)
let format_usage m (usage : P.Subscription_usage.t) : Content.t =
  let now = usage.fetched_at in
  let dim text = { Content.Span.text; style = Style.dim Style.plain } in
  let logins = Provider_logins.all m.auth in
  if List.is_empty logins
  then [ [ dim "no logins yet: /login signs in to a provider" ] ]
  else
    List.concat_map logins ~f:(fun l ->
      let windows =
        match Login_usage_text.limits_of (Some usage) ~ref_:l.account.ref_ with
        | Some (Limits { windows; _ }) ->
          List.map windows ~f:(fun (w : P.Subscription_usage.Window.t) ->
            let style =
              if Float.( >= ) w.used_percent 90.
              then Style.fg Red
              else if Float.( >= ) w.used_percent 70.
              then Style.fg Yellow
              else Style.plain
            in
            [ { Content.Span.text = "  " ^ Login_usage_text.window ~now w
              ; style
              }
            ])
        | Some (Failed e) -> [ [ dim ("  limits unknown: " ^ e) ] ]
        | Some (Not_signed_in | Api_key) | None -> []
      in
      ([ { Content.Span.text = Provider_logins.title l
         ; style = Style.bold Style.plain
         }
       ; dim ("  " ^ l.account.ref_)
       ]
       :: windows)
      @ List.map
          (Login_usage_text.period_lines
             ~cost:(Login_usage_text.billed l.account)
             l.account.usage)
          ~f:(fun line -> [ dim ("  " ^ line) ]))
    @ [ []
      ; [ dim
            "Limits as the providers report them; requests and tokens per \
             login (UTC days), with the cost of API keys. /accounts manages \
             the logins."
        ]
      ]
;;

let accounts_command m (cmd : Commands.Parsed.t) =
  let command = "/accounts " ^ cmd.rest in
  match Provider_logins.Command.parse cmd.rest with
  | Share { account; user = "" } ->
    (match Provider_logins.shareable m.auth account with
     | Ok l ->
       m, [ rpc "account_share_targets" ~tag:(Share_targets l.account.ref_) ]
     | Error e -> error (restore_command m command) e, [])
  | Pick query ->
    if List.is_empty (Provider_logins.all m.auth)
    then notice m "no logins yet: /login signs in to a provider", []
    else
      ( logins_picker
          m
          ~query
          ~title:logins_picker_title
          (Provider_logins.rows ?usage:m.usage_limits m.auth ~session:m.state)
      , [ rpc "auth_status" ~tag:Auth_refresh
        ; rpc "usage_limits" ~tag:(Usage_limits { show = false })
        ] )
  | Menu arg ->
    (match Provider_logins.find m.auth arg with
     | Ok l ->
       ( logins_picker
           m
           ~title:(Provider_logins.title l)
           (Provider_logins.menu l ~session:m.state)
       , [] )
     | Error e -> error (restore_command m command) e, [])
  | Remove arg ->
    (match Provider_logins.find m.auth arg with
     | Ok l when Option.is_none l.account.shared_by -> confirm_logout m l, []
     | Ok _ ->
       (match Provider_logins.request m.auth (Remove arg) with
        | Ok r -> logins_request m command r
        | Error e -> error (restore_command m command) e, [])
     | Error e -> error (restore_command m command) e, [])
  | c ->
    (match Provider_logins.request m.auth c with
     | Ok r -> logins_request m command r
     | Error e -> error (restore_command m command) e, [])
;;

let account_command m (cmd : Commands.Parsed.t) =
  match m.state with
  | None -> notice m "not connected", []
  | Some state
    when String.is_empty cmd.rest
         && Option.is_some (Provider_logins.no_choice m.auth state) ->
    notice m (Option.value_exn (Provider_logins.no_choice m.auth state)), []
  | Some state when String.is_empty cmd.rest ->
    ( logins_picker
        m
        ~title:
          (sprintf
             "%s login for this session"
             (Provider_logins.provider_name m.auth state.model.provider))
        (Provider_logins.session_rows m.auth state)
    , [] )
  | Some state ->
    let command = "/account " ^ cmd.rest in
    (match Provider_logins.session_request m.auth state cmd.rest with
     | Ok r -> logins_request m command r
     | Error e -> error (restore_command m command) e, [])
;;

(* ---- git hosting ------------------------------------------------------ *)

let forge_login m (login : Forge_accounts.Login.t) =
  match login with
  | Host { host; kind; method_ } ->
    ( notice m (sprintf "signing in to %s…" host)
    , [ call (Forge_login { host; kind; method_ }) ] )
  | Ask_host { kind; method_ } ->
    ( { m with
        mode =
          Text_prompt
            { question = Forge_accounts.Login.host_question ~kind
            ; action = Forge_host { kind; method_ }
            }
      ; editor = Editor.clear m.editor
      ; autocomplete = None
      }
    , [] )
;;

let forge_logout m host =
  match Forge_accounts.find m.forge host with
  | Some account when not (P.Forge_account.signed_in account) ->
    ( notice
        m
        (sprintf
           "not signed in to %s; /login %s signs in"
           host
           (P.Forge_account.login_arg account))
    , [] )
  | account ->
    let user =
      match Option.bind account ~f:(fun a -> a.user) with
      | Some user -> sprintf " (%s)" user
      | None -> ""
    in
    ( { m with
        mode =
          Confirm
            { question =
                sprintf "Sign out of %s%s and delete its token? (y/n)" host user
            ; action = Forge_logout host
            }
      }
    , [] )
;;

let pr_command m rest =
  match Pr_command.parse rest with
  | Error e -> error (restore_command m (String.strip ("/pr " ^ rest))) e, []
  | Ok (List { state }) ->
    ( notice m "reading pull requests…"
    , [ call (Pr_list { state }) ~tag:(Prs_picker state) ] )
  | Ok (View number) ->
    ( notice m (sprintf "reading pull request #%d…" number)
    , [ call (Pr_view number) ~tag:Pr_shown ] )
  | Ok (New { title; generate }) ->
    ( notice m "reading the branch…"
    , [ call
          (Pr_defaults { dir = None })
          ~tag:(Pr_form_defaults { title; generate })
      ] )
  | Ok (Checkout number) ->
    ( notice m (sprintf "checking out pull request #%d…" number)
    , [ call (Pr_checkout number) ~tag:(Pr_checked_out number) ] )
;;

(* ---- git: /commit, /push and drafts ---------------------------------- *)

let next_gen_id m =
  let seq = m.gen_seq + 1 in
  { m with gen_seq = seq }, sprintf "gen-%d" seq
;;

let cancel_generation gen_id = call (Generate_cancel { gen_id }) ~tag:Ignore

(* Closing what shows a draft stops it. *)
let generation_cancels m =
  List.map
    (Option.to_list (Option.map m.commit_draft ~f:(fun d -> d.gen_id))
     @
     match m.mode with
     | Pr_form form -> Option.to_list (Pr_form.generating form)
     | _ -> [])
    ~f:cancel_generation
;;

let draft_commit_message m ~amend =
  let stale =
    Option.to_list
      (Option.map m.commit_draft ~f:(fun d -> cancel_generation d.gen_id))
  in
  let m, gen_id = next_gen_id m in
  ( { m with commit_draft = Some (Commit_draft.create ~gen_id ~amend) }
  , stale
    @ [ call
          (Generate_text
             { gen_id
             ; kind = Commit_message
             ; dir = None
             ; base = None
             ; task = None
             })
          ~tag:(Commit_drafted gen_id)
      ] )
;;

let stop_commit_draft m =
  match m.commit_draft with
  | None -> m, []
  | Some d ->
    ( notice { m with commit_draft = None } "stopped drafting the commit message"
    , [ cancel_generation d.gen_id ] )
;;

let commit_now m ~command (c : Commit_command.t) =
  match c.message with
  | Generate -> draft_commit_message m ~amend:c.amend
  | Text message ->
    ( notice m (if c.amend then "amending the last commit…" else "committing…")
    , [ call
          (Git_commit { dir = None; message; amend = c.amend; paths = [] })
          ~tag:
            (Retry_in_editor
               { command; hint = ""; then_ = Committed { amend = c.amend } })
      ] )
;;

let commit_command m rest =
  let command = String.strip ("/commit " ^ rest) in
  match Commit_command.parse rest with
  | Error e -> error (restore_command m command) e, []
  | Ok commit when commit.stage_tracked ->
    ( notice m "staging the changes to tracked files…"
    , [ call
          (Git_stage { dir = None; paths = []; tracked = true })
          ~tag:
            (Retry_in_editor
               { command; hint = ""; then_ = Commit_staged { command; commit } })
      ] )
  | Ok commit -> commit_now m ~command commit
;;

(* The whole message goes into the editor as the command that commits it;
   anything typed meanwhile is one undo away. *)
let commit_drafted m (g : P.Generated.t) =
  match m.commit_draft with
  | Some d when String.equal d.gen_id g.gen_id ->
    let typed = not (Editor.is_empty m.editor) in
    let m =
      { m with
        commit_draft = None
      ; editor =
          Editor.replace_text
            m.editor
            (Commit_command.command ~amend:d.amend (String.strip g.text))
      ; autocomplete = None
      }
    in
    notice
      m
      (sprintf
         "commit message drafted by %s ($%.4f): Enter commits it, or edit it \
          first%s"
         g.model
         g.cost_usd
         (if typed then "; Ctrl+_ brings back what you had typed" else ""))
  | _ -> m
;;

let commit_draft_failed m gen_id e =
  match m.commit_draft with
  | Some d when String.equal d.gen_id gen_id ->
    error
      { m with commit_draft = None }
      ("could not draft the commit message: " ^ e)
  | _ -> m
;;

let push_command m rest =
  if not (String.is_empty (String.strip rest))
  then
    ( error
        (restore_command m "/push")
        "usage: /push (it pushes the session's worktree's branch to its \
         upstream)"
    , [] )
  else notice m "pushing…", [ call (Git_push { dir = None }) ~tag:Pushed ]
;;

let prs_picker m ~state (list : P.Pr_list.t) =
  match list.prs with
  | [] ->
    notice
      m
      (sprintf
         "no %spull requests in %s; /pr new creates one%s"
         (match state with
          | None -> "open "
          | Some "all" -> ""
          | Some state -> state ^ " ")
         (P.Forge_repo.slug list.repo)
         (match state with
          | Some "all" -> ""
          | _ -> ", /pr list all lists every one"))
  | prs ->
    open_picker
      m
      Pull_requests
      (Picker.create
         ~title:(Pr_view.picker_title list ~state)
         (List.map prs ~f:Pr_view.item))
;;

let pr_checked_out m number (checkout : P.Pr_checkout.t) =
  let what =
    sprintf
      "%s pull request #%d (%s) at %s"
      (if checkout.created then "checked out" else "updated")
      number
      checkout.branch
      checkout.path
  in
  if Mode.is_dialog m.mode
  then notice m (sprintf "%s: /cd %s goes there" what checkout.path)
  else
    { (notice m what) with
      mode =
        Confirm
          { question =
              sprintf
                "Change the session's directory to %s? (y/n)"
                checkout.path
          ; action = Cd_to_checkout checkout.path
          }
    ; autocomplete = None
    }
;;

let archive_verb ~archived = if archived then "archived" else "unarchived"

(* No argument: the current session; otherwise it is looked up in the list
   ([Session_to_archive]). *)
let archive_command m ~archived arg =
  match arg, m.state with
  | "", None -> error m "not connected", []
  | "", Some state ->
    ( m
    , [ call
          (Set_archived { path = state.session_path; archived })
          ~tag:
            (Notice_on_success
               (if archived
                then "archived this session (your next message unarchives it)"
                else "unarchived this session"))
      ] )
  | arg, _ ->
    m, [ rpc "list_sessions" ~tag:(Session_to_archive { arg; archived }) ]
;;

let archive_resolved m ~arg ~archived sessions =
  match Session_selection.resolve sessions [ arg ] with
  | Error e ->
    let command =
      sprintf "/%s %s" (if archived then "archive" else "unarchive") arg
    in
    error (restore_command m command) e, []
  | Ok found ->
    let set (s : P.Session_summary.t) =
      let notice =
        sprintf "%s %s" (archive_verb ~archived) (Session_selection.describe s)
      in
      call
        (Set_archived { path = s.path; archived })
        ~tag:(Notice_on_success notice)
    in
    m, List.map found ~f:set
;;

let pin_verb ~pinned = if pinned then "pinned" else "unpinned"
let cannot_pin = "this backend cannot pin sessions: update it to pin"

(* No argument: the current session; otherwise it is looked up in the list
   ([Session_to_pin]). *)
let pin_command m ~pinned arg =
  match arg, m.state with
  | "", None -> error m "not connected", []
  | "", Some state ->
    ( m
    , [ call
          (Set_pinned { path = state.session_path; pinned })
          ~tag:
            (Notice_on_success
               (if pinned
                then "pinned this session to the top of /sessions"
                else "unpinned this session"))
      ] )
  | arg, _ -> m, [ rpc "list_sessions" ~tag:(Session_to_pin { arg; pinned }) ]
;;

let pin_resolved m ~arg ~pinned sessions =
  match Session_selection.resolve sessions [ arg ] with
  | Error e ->
    let command = sprintf "/%s %s" (if pinned then "pin" else "unpin") arg in
    error (restore_command m command) e, []
  | Ok found
    when List.exists found ~f:(fun (s : P.Session_summary.t) ->
           Option.is_none s.pinned) -> error m cannot_pin, []
  | Ok found ->
    let set (s : P.Session_summary.t) =
      let notice =
        sprintf "%s %s" (pin_verb ~pinned) (Session_selection.describe s)
      in
      call
        (Set_pinned { path = s.path; pinned })
        ~tag:(Notice_on_success notice)
    in
    m, List.map found ~f:set
;;

let format_stats (s : P.Session_stats.t) : Content.t =
  let tools =
    if List.is_empty s.tool_calls
    then "none"
    else
      String.concat
        ~sep:", "
        (List.map s.tool_calls ~f:(fun (name, count) ->
           sprintf "%s %d" name count))
  in
  let rows =
    [ "messages", Int.to_string s.message_count
    ; "turns", Int.to_string s.turns
    ; "tools", tools
    ; ( "usage"
      , sprintf
          "in %s out %s cache %s"
          (format_tokens s.usage.input)
          (format_tokens s.usage.output)
          (format_tokens s.usage.cache_read) )
    ; "cost", sprintf "$%.4f" s.cost_usd
    ; "context", sprintf "%.1f%%" s.context_percent
    ; "model changes", Int.to_string s.model_changes
    ; "compactions", Int.to_string s.compactions
    ; "maskings", Int.to_string s.masks
    ; ( "approvals"
      , sprintf "%d judged, $%.4f" s.approvals_judged s.approvals_cost_usd )
    ; "duration", sprintf "%.1fs" s.duration_seconds
    ]
  in
  let width =
    List.fold rows ~init:0 ~f:(fun acc (label, _) ->
      Int.max acc (String.length label))
  in
  List.map rows ~f:(fun (label, value) ->
    [ { Content.Span.text = Text_width.pad_right label ~width
      ; style = Style.bold Style.plain
      }
    ; { text = "  " ^ value; style = Style.plain }
    ])
;;

let decode_entries json =
  let open Or_error.Let_syntax in
  let%bind head = P.Json.string_opt_field json "head" in
  let%map entries = P.Json.list_field json "entries" ~f:P.Entry.of_json in
  head, entries
;;

let first_line text =
  match String.split_lines text with
  | line :: _ -> line
  | [] -> ""
;;

let user_first_line = Injected_note.label

let message_first_line (m : P.Message.t) =
  match m with
  | P.Message.User user -> user_first_line user
  | P.Message.Assistant { content; _ } ->
    (match
       List.find_map content ~f:(function
         | P.Content.Text text -> Some text
         | _ -> None)
     with
     | Some text -> first_line text
     | None ->
       (match
          List.find_map content ~f:(function
            | P.Content.Server_tool s -> Some s
            | _ -> None)
        with
        | Some s -> Tool_summary.server_tool_line s
        | None -> "(assistant)"))
  | P.Message.Tool_result { tool_name; text; _ } ->
    let line = first_line text in
    if String.is_empty line then tool_name else line
;;

let user_entries entries =
  List.filter_map entries ~f:(fun (entry : P.Entry.t) ->
    match entry.kind with
    | P.Entry.Kind.Message (P.Message.User user) -> Some (entry, user)
    | _ -> None)
;;

(* Deleted messages are gone from the transcript: not offered either. *)
let entry_picker m kind ~title entries =
  let deleted =
    Option.value_map m.state ~default:[] ~f:(fun (s : P.State.t) ->
      List.filter_map s.hidden ~f:(fun (h : P.Hidden.t) ->
        match h.kind with
        | Deleted -> Some h.message
        | Trim_before | Trim_after _ -> None))
  in
  let users =
    List.filter (user_entries entries) ~f:(fun ((entry : P.Entry.t), _) ->
      not (List.mem deleted entry.id ~equal:String.equal))
  in
  let count = List.length users in
  let items =
    List.mapi users ~f:(fun i ((entry : P.Entry.t), user) ->
      Picker.Item.create
        ~id:entry.id
        ~detail:(sprintf "#%d" (i + 1))
        ~marked:(i = count - 1)
        (user_first_line user))
  in
  if List.is_empty items
  then notice m "no user messages"
  else open_picker m (kind entries) (Picker.create ~title items)
;;

let fork_picker m entries =
  entry_picker m (fun entries -> Fork entries) ~title:"Fork at" entries
;;

let rewind_picker m entries =
  entry_picker m (fun entries -> Rewind entries) ~title:"Rewind to" entries
;;

let tree_items entries head =
  let by_id =
    String.Map.of_alist_reduce
      (List.map entries ~f:(fun (e : P.Entry.t) -> e.id, e))
      ~f:(fun first _ -> first)
  in
  let is_message (e : P.Entry.t) =
    match e.kind with
    | P.Entry.Kind.Message _ -> true
    | _ -> false
  in
  (* Settings entries (model, name, cwd, archived...) are not listed: a
     message hangs under the nearest message above it. *)
  let rec message_parent parent =
    match Option.bind parent ~f:(Map.find by_id) with
    | None -> parent
    | Some (e : P.Entry.t) ->
      if is_message e then Some e.id else message_parent e.parent
  in
  let entries =
    List.filter_map entries ~f:(fun (e : P.Entry.t) ->
      Option.some_if (is_message e) { e with parent = message_parent e.parent })
  in
  let ids =
    String.Set.of_list (List.map entries ~f:(fun (e : P.Entry.t) -> e.id))
  in
  let children =
    String.Map.of_alist_multi
      (List.filter_map entries ~f:(fun (e : P.Entry.t) ->
         Option.map e.parent ~f:(fun parent -> parent, e)))
  in
  let roots =
    List.filter entries ~f:(fun (e : P.Entry.t) ->
      match e.parent with
      | None -> true
      | Some parent -> not (Set.mem ids parent))
  in
  let active =
    let rec go id acc =
      match
        List.find entries ~f:(fun (e : P.Entry.t) -> String.equal e.id id)
      with
      | None -> acc
      | Some entry ->
        let acc = Set.add acc id in
        (match entry.parent with
         | None -> acc
         | Some parent -> go parent acc)
    in
    match message_parent head with
    | None -> String.Set.empty
    | Some head -> go head String.Set.empty
  in
  let items = ref [] in
  let rec walk depth (entry : P.Entry.t) =
    let glyph =
      match entry.kind with
      | P.Entry.Kind.Message (P.Message.User _) -> ">"
      | P.Entry.Kind.Message (P.Message.Assistant _) -> "·"
      | P.Entry.Kind.Message (P.Message.Tool_result _) -> "⚙"
      | P.Entry.Kind.Model _
      | P.Entry.Kind.Compaction _
      | P.Entry.Kind.Name _
      | P.Entry.Kind.Description _
      | P.Entry.Kind.Cwd _
      | P.Entry.Kind.Archived _
      | P.Entry.Kind.System_prompt
      | P.Entry.Kind.Other _ -> "·"
    in
    let label =
      sprintf
        "%s%s %s"
        (String.make (2 * depth) ' ')
        glyph
        (match entry.kind with
         | P.Entry.Kind.Message message -> message_first_line message
         | _ -> "")
    in
    items
    := Picker.Item.create ~id:entry.id ~marked:(Set.mem active entry.id) label
       :: !items;
    List.iter
      (Option.value (Map.find children entry.id) ~default:[])
      ~f:(walk (depth + 1))
  in
  List.iter roots ~f:(walk 0);
  List.rev !items
;;

let tree_picker m entries head =
  let items = tree_items entries head in
  if List.is_empty items
  then notice m "no messages"
  else open_picker m (Tree entries) (Picker.create ~title:"Session tree" items)
;;

let agent_status_text (a : Agent_view.t) =
  match a.status with
  | Running -> "running"
  | Done { turns; cost_usd } -> sprintf "done %d turns $%.2f" turns cost_usd
  | Failed _ -> "failed"
;;

let agents_picker m =
  if List.is_empty m.agents
  then notice m "no subagents", []
  else (
    let items =
      List.map m.agents ~f:(fun (a : Agent_view.t) ->
        Picker.Item.create
          ~id:a.id
          ~detail:
            (sprintf
               "%s  %s%s  %s%s"
               a.id
               (agent_status_text a)
               (Option.value_map a.engine ~default:"" ~f:(fun key ->
                  sprintf
                    "  %s"
                    (if String.equal key "harness"
                     then "prigh harness"
                     else P.Session_engine.adapter_label key)))
               a.model
               (Option.value_map a.host ~default:"" ~f:(sprintf "  on %s")))
          ~marked:
            (match m.focus with
             | `Agent id -> String.equal id a.id
             | `Main -> false)
          (Agent_view.title a))
    in
    open_picker m Agents (Picker.create ~title:"Subagents" items), [])
;;

let format_elapsed seconds =
  let s = Float.iround_down_exn seconds in
  if s < 60
  then sprintf "%ds" s
  else if s < 3600
  then sprintf "%dm%02ds" (s / 60) (s % 60)
  else sprintf "%dh%02dm" (s / 3600) (s % 3600 / 60)
;;

let jobs_picker m (jobs : P.Job_info.t list) =
  if List.is_empty jobs
  then notice m "no jobs", []
  else (
    let items =
      List.map jobs ~f:(fun (j : P.Job_info.t) ->
        let state =
          match j.exit with
          | None -> "running"
          | Some status -> status
        in
        Picker.Item.create
          ~id:j.id
          ~detail:
            (sprintf
               "%s  %s  %s%s"
               j.id
               state
               (format_elapsed j.elapsed)
               (Option.value_map j.last_line ~default:"" ~f:(fun l ->
                  "  " ^ String.prefix l 80)))
          ~search:(j.id ^ " " ^ j.command)
          j.command)
    in
    open_picker m Jobs (Picker.create ~title:"Jobs" items), [])
;;

let queue_picker m =
  let queued = shown_queue m in
  if List.is_empty queued
  then notice m "nothing queued", []
  else (
    let items =
      List.map queued ~f:(fun (q : Queued_message.t) ->
        Picker.Item.create
          ~id:(Queued_message.id q)
          ~detail:(Queued_message.Kind.describe q.kind)
          (Queued_message.one_line q))
    in
    open_picker m Queue (Picker.create ~title:"Queued" items), [])
;;

(* [edit]: back into the editor, as [Dequeue] does. *)
let unqueue m id ~edit =
  let m = { m with mode = Editing } in
  match Queued_message.find (shown_queue m) ~id with
  | None -> notice m "that message is no longer queued", []
  | Some q ->
    let method_, params =
      match m.focus with
      | `Main -> "remove_queued", Queued_message.remove_params q
      | `Agent agent_id ->
        ( "remove_agent_queued"
        , ("agent_id", str agent_id) :: Queued_message.remove_params q )
    in
    ( m
    , [ rpc
          method_
          ~params
          ~tag:
            (if edit
             then Dequeued
             else
               Notice_on_success
                 (sprintf
                    "removed from the queue: %s"
                    (Queued_message.one_line q)))
      ] )
;;

let kill_job m id =
  ( m
  , [ rpc
        "kill_job"
        ~params:[ "job_id", str id ]
        ~tag:(Notice_on_success (sprintf "killing job %s" id))
    ] )
;;

let job_output m id =
  ( { m with mode = Editing }
  , [ rpc
        "job_output"
        ~params:[ "job_id", str id; "lines", P.Json.int 200 ]
        ~tag:Job_output
    ] )
;;

(* ---- skills and MCP servers ------------------------------------------ *)

let skills_hint =
  "add one as .prigh/skills/<name>/SKILL.md (or .claude/skills/<name>/) in the \
   project, or under ~/.prigh/skills/"
;;

(* [/abs/proj/.claude/skills/x/SKILL.md] as [~/proj/.claude/skills/x]. *)
let skill_location m (skill : P.Skill.t) =
  let dir =
    Option.value
      (String.chop_suffix skill.path ~suffix:"/SKILL.md")
      ~default:skill.path
  in
  tilde m dir
;;

let skills_picker m (skills : P.Skill.t list) =
  if List.is_empty skills
  then notice m ("no skills here; " ^ skills_hint)
  else (
    let items =
      List.map skills ~f:(fun (s : P.Skill.t) ->
        let location = skill_location m s in
        Picker.Item.create
          ~id:s.name
          ~detail:
            (String.concat
               ~sep:"  "
               ([ s.description; location ]
                @ if s.model_invocable then [] else [ "(only you invoke it)" ]))
          ~search:(s.name ^ " " ^ s.description ^ " " ^ location)
          s.name)
    in
    open_picker m Skills (Picker.create ~title:"Skills" items))
;;

let open_skills m = m, [ call List_skills ~tag:Skills_picker ]

let mcp_config_hint =
  "add one with /mcp add NAME URL|COMMAND, in Settings → MCP servers, or under \
   \"mcpServers\" in ~/.prigh/mcp.json or a project's .mcp.json"
;;

let plural n word = sprintf "%d %s%s" n word (if n = 1 then "" else "s")

let mcp_status (s : P.Mcp_server.t) =
  match s.status with
  | Ready ->
    "ready, "
    ^ plural (List.length s.tools) "tool"
    ^ if s.signed_in then ", signed in" else ""
  | Failed -> "failed: " ^ Option.value s.error ~default:"unknown error"
  | Needs_approval -> "needs approval"
  | Needs_sign_in -> "needs sign-in: Enter signs in"
;;

let mcp_sign_in (s : P.Mcp_server.t) =
  call
    (Mcp_sign_in { source = s.source; server = s.name; redirect_base = None })
    ~tag:(Mcp_sign_in_url s.name)
;;

let mcp_problems m (list : P.Mcp_list.t) =
  List.fold list.problems ~init:m ~f:(fun m problem ->
    warn m ("MCP config: " ^ problem))
;;

let mcp_disabled_prefix = "disabled:"
let mcp_overridden_prefix = "overridden:"

let mcp_picker ?(problems = true) ?(settings = []) m (list : P.Mcp_list.t) =
  let m = if problems then mcp_problems m list else m in
  let source s = Mcp_command.source_label ~home:m.home s in
  let disabled =
    List.filter settings ~f:(fun (s : P.Mcp_settings.Server.t) -> not s.enabled)
  in
  (* Enabled settings servers a host or project file defines too. *)
  let overridden =
    List.filter_map settings ~f:(fun (s : P.Mcp_settings.Server.t) ->
      if not s.enabled
      then None
      else
        List.find list.servers ~f:(fun (l : P.Mcp_server.t) ->
          String.equal l.name s.name
          && not (String.equal l.source P.Mcp_settings.source))
        |> Option.map ~f:(fun (l : P.Mcp_server.t) -> s.name, source l.source))
  in
  if List.is_empty list.servers && List.is_empty disabled
  then notice m ("no MCP servers; " ^ mcp_config_hint)
  else (
    let items =
      List.mapi list.servers ~f:(fun i (s : P.Mcp_server.t) ->
        Picker.Item.create
          ~id:(Int.to_string i)
          ~detail:(mcp_status s ^ "  " ^ source s.source)
          ~search:(s.name ^ " " ^ source s.source)
          ~dimmed:(P.Mcp_server.Status.equal s.status Failed)
          s.name)
      @ List.map disabled ~f:(fun (s : P.Mcp_settings.Server.t) ->
        Picker.Item.create
          ~id:(mcp_disabled_prefix ^ s.name)
          ~detail:"disabled  Settings"
          ~search:(s.name ^ " Settings")
          ~dimmed:true
          s.name)
      @ List.map overridden ~f:(fun (name, by) ->
        Picker.Item.create
          ~id:(mcp_overridden_prefix ^ name)
          ~detail:("overridden by " ^ by ^ "  Settings")
          ~search:(name ^ " Settings")
          ~dimmed:true
          name)
    in
    open_picker m (Mcp list) (Picker.create ~title:"MCP servers" items))
;;

let mcp_tools ~source (s : P.Mcp_server.t) : Content.t =
  let header : Content.Line.t =
    [ { Content.Span.text = s.name; style = Style.bold (Style.fg Cyan) }
    ; { text = "  " ^ plural (List.length s.tools) "tool"; style = Style.plain }
    ; { text = "  " ^ source; style = Style.dim Style.plain }
    ]
  in
  let width =
    List.fold s.tools ~init:0 ~f:(fun acc (t : P.Mcp_server.Tool.t) ->
      Int.max acc (Text_width.string t.name))
  in
  header
  :: List.map s.tools ~f:(fun (t : P.Mcp_server.Tool.t) ->
    [ { Content.Span.text = "  " ^ Text_width.pad_right t.name ~width
      ; style = Style.bold Style.plain
      }
    ; { text = "  " ^ first_line t.description; style = Style.plain }
    ])
;;

let mcp_selected m (list : P.Mcp_list.t) id =
  match Option.bind (Int.of_string_opt id) ~f:(List.nth list.servers) with
  | None ->
    (match String.chop_prefix id ~prefix:mcp_disabled_prefix with
     | Some name ->
       ( notice m (sprintf "%s is disabled; /mcp enable %s starts it" name name)
       , [] )
     | None ->
       (match String.chop_prefix id ~prefix:mcp_overridden_prefix with
        | Some name ->
          let by =
            List.find list.servers ~f:(fun (l : P.Mcp_server.t) ->
              String.equal l.name name)
            |> Option.value_map ~default:"a file on the host" ~f:(fun l ->
              Mcp_command.source_label ~home:m.home l.source)
          in
          ( notice
              m
              (sprintf
                 "the %s in your settings is not used: %s defines %s too, and \
                  the closest definition wins; rename one of them to use both"
                 name
                 by
                 name)
          , [] )
        | None -> m, []))
  | Some s ->
    (match s.status with
     | Ready ->
       ( output
           m
           ~title:("MCP: " ^ s.name)
           (mcp_tools
              ~source:(Mcp_command.source_label ~home:m.home s.source)
              s)
       , [] )
     | Failed ->
       ( error
           m
           (sprintf
              "%s %s; %s, then /mcp reconnect"
              s.name
              (mcp_status s)
              (Mcp_command.edit_hint s.source))
       , [] )
     | Needs_sign_in ->
       ( notice m (sprintf "starting the sign-in to %s…" s.name)
       , [ mcp_sign_in s ] )
     | Needs_approval ->
       ( notice m (sprintf "approving %s from %s…" s.name s.source)
       , [ call
             (Mcp_approve { source = s.source; server = s.name })
             ~tag:(Mcp_approved s.name)
         ] ))
;;

(* One line per server, for [/mcp reconnect]. *)
let mcp_summary m (list : P.Mcp_list.t) : Content.t =
  let width =
    List.fold list.servers ~init:0 ~f:(fun acc (s : P.Mcp_server.t) ->
      Int.max acc (Text_width.string s.name))
  in
  List.map list.servers ~f:(fun (s : P.Mcp_server.t) ->
    let style =
      match s.status with
      | Ready -> Style.fg Green
      | Failed -> Style.fg Red
      | Needs_approval | Needs_sign_in -> Style.fg Yellow
    in
    [ { Content.Span.text = Text_width.pad_right s.name ~width
      ; style = Style.bold Style.plain
      }
    ; { text = "  " ^ mcp_status s; style }
    ; { text = "  " ^ Mcp_command.source_label ~home:m.home s.source
      ; style = Style.dim Style.plain
      }
    ])
;;

(* A host's display name: "(here)" marks this frontend, "(in ...)" a client
   attached to another session. *)
let host_label m (h : P.Host.t) =
  if Option.value_map m.client_id ~default:false ~f:(String.equal h.id)
  then h.name ^ " (here)"
  else (
    let ours = Option.map m.state ~f:(fun (s : P.State.t) -> s.session_id) in
    match h.session_id with
    | Some id when not (Option.equal String.equal ours (Some id)) ->
      sprintf "%s (in %s)" h.name (Option.value h.session_name ~default:id)
    | _ -> h.name)
;;

let hosts_picker m =
  match m.state with
  | None -> notice m "not connected", []
  | Some s ->
    let items =
      List.map s.hosts ~f:(fun h ->
        Picker.Item.create
          ~id:h.id
          ~detail:h.cwd
          ~search:(h.name ^ " " ^ h.id ^ " " ^ h.cwd)
          ~marked:(String.equal h.id s.active_host)
          (host_label m h))
    in
    open_picker m Hosts (Picker.create ~title:"Tool host" items), []
;;

(* The session cwd belongs to the host, so switching asks for the directory to
   use there, prefilled with the current one. *)
let host_cwd_prompt m (host : P.Host.t) =
  let current =
    Option.value_map m.state ~default:host.cwd ~f:(fun s -> s.cwd)
  in
  { m with
    mode =
      Text_prompt
        { question = sprintf "Working directory on %s" (host_label m host)
        ; action = Host_cwd host.id
        }
  ; editor = Editor.set_text (Editor.clear m.editor) current
  ; autocomplete = None
  }
;;

let change_dir ?(if_missing = P.Dir_change.If_missing.Ask) ~target path =
  call (Change_dir { target; path; if_missing }) ~tag:(Dir_changed target)
;;

let host_target m id : P.Dir_change.Target.t =
  let name =
    Option.bind m.state ~f:(fun (s : P.State.t) ->
      List.find s.hosts ~f:(fun h -> String.equal h.id id))
    |> Option.value_map ~default:id ~f:(fun (h : P.Host.t) -> h.name)
  in
  Host { id; name }
;;

let set_host_command m ~host ~cwd = change_dir ~target:(host_target m host) cwd

let create_dir_question (target : P.Dir_change.Target.t) path =
  match target with
  | Cwd -> sprintf "Create %s? (y/n)" path
  | Host { name; _ } -> sprintf "Create %s on %s? (y/n)" path name
;;

let switch_host m arg =
  match m.state with
  | None -> notice m "not connected", []
  | Some s ->
    let arg = String.strip arg in
    let matches =
      List.filter s.hosts ~f:(fun h ->
        String.equal h.id arg
        || String.equal h.name arg
        || (String.equal arg "here"
            && Option.value_map
                 m.client_id
                 ~default:false
                 ~f:(String.equal h.id)))
    in
    (match matches with
     | [ h ] -> host_cwd_prompt m h, []
     | [] ->
       ( error
           m
           (sprintf
              "unknown host %S; one of: %s"
              arg
              (String.concat ~sep:", " (List.map s.hosts ~f:(host_label m))))
       , [] )
     | _ -> hosts_picker m)
;;

let set_focus m focus = follow { m with focus }

(* Agents stay listed while they run and until the backend has handed their
   report to the main agent; after that, until the next prompt. *)
let prune_agents m =
  let undelivered id =
    Option.exists m.state ~f:(fun (s : P.State.t) ->
      List.exists s.subagents ~f:(fun a -> String.equal a.id id))
  in
  let agents =
    List.filter m.agents ~f:(fun (a : Agent_view.t) ->
      Agent_view.Status.equal a.status Running || undelivered a.id)
  in
  let focus =
    match m.focus with
    | `Agent id when not (List.exists agents ~f:(fun a -> String.equal a.id id))
      -> `Main
    | focus -> focus
  in
  { m with agents; focus }
;;

(* The session's subagents whose events this client missed (it switched
   session or reconnected) join the list at once and their transcripts
   follow. *)
let set_state m (state : P.State.t) =
  let missed =
    List.filter state.subagents ~f:(fun a ->
      Option.is_none (Agent_view.find m.agents a.id))
  in
  let adopted =
    List.map missed ~f:(fun a ->
      let agent =
        Agent_view.create
          ?name:a.name
          ?host:a.host
          ~call_id:""
          ~agent_id:a.id
          ~task:a.task
          ~model:""
          ()
      in
      if a.running
      then agent
      else { agent with status = Done { turns = 0; cost_usd = 0. } })
  in
  (* A trim, a deletion or an undo, here or in another frontend: the
     transcript is the context, so it starts again. *)
  let trim_changed =
    match m.state with
    | Some old ->
      String.equal old.session_id state.session_id
      && not
           (Option.equal P.Trim.equal old.trim state.trim
            && List.equal P.Hidden.equal old.hidden state.hidden)
    | None -> false
  in
  ( { m with state = Some state; agents = m.agents @ adopted }
  , List.map missed ~f:(fun a ->
      rpc "get_subagent" ~params:[ "id", str a.id ] ~tag:Subagent_loaded)
    @ if trim_changed then [ rpc "get_messages" ~tag:Trim_reload ] else [] )
;;

let subagent_loaded m (d : P.Subagent_detail.t) =
  update_agents m ~f:(fun agents ->
    Agent_view.replace agents d.id (fun a ->
      { a with
        call_id = d.call_id
      ; name = Option.first_some d.name a.name
      ; model = d.model
      ; turns = d.turns
      ; status =
          (match d.result with
           | None -> a.status
           | Some result ->
             Agent_view.status_of_result ~turns:d.turns ~cost_usd:0. result)
      ; transcript =
          List.fold
            d.messages
            ~init:(Transcript.clear a.transcript)
            ~f:Transcript.add_message
      }))
;;

(* [arg] is the agent's number in the strip or its id. *)
let cancel_agent m arg =
  match Agents_command.find m.agents arg with
  | None when List.is_empty m.agents -> error m "no subagents to cancel", []
  | None ->
    ( error
        m
        (sprintf
           "no subagent %s; /agents lists them (1–%d), Ctrl+D there cancels"
           arg
           (List.length m.agents))
    , [] )
  | Some a when not (Agent_view.Status.equal a.status Running) ->
    notice m (sprintf "subagent %s is not running" a.id), []
  | Some a ->
    ( m
    , [ rpc
          "cancel_subagent"
          ~params:[ "agent_id", str a.id ]
          ~tag:(Notice_on_success (sprintf "cancelling subagent %s" a.id))
      ] )
;;

(* What the user types to a focused subagent, or with [/agents steer]: a
   finished one takes nothing, and the text stays to send elsewhere. *)
let message_agent
      m
      (a : Agent_view.t)
      (kind : Queued_message.Kind.t)
      text
      ~retry
      ~finished_hint
      ~ack
  =
  match a.status with
  | Done _ | Failed _ ->
    ( error
        (restore_command m retry)
        (sprintf "%s has finished: %s" a.id finished_hint)
    , [] )
  | Running ->
    let m =
      { m with
        agent_queues = Agent_queues.add m.agent_queues ~agent_id:a.id kind text
      }
    in
    let m =
      if ack
      then
        notice
          m
          (sprintf
             "%s for %s queued: %s"
             (Queued_message.Kind.name kind)
             a.id
             (match kind with
              | Steer -> "it reads it at its next step"
              | Follow_up -> "it reads it before it reports"))
      else m
    in
    ( m
    , [ rpc
          "steer_agent"
          ~params:
            [ "agent_id", str a.id
            ; ( "text"
              , str
                  (let text, pasted =
                     Pasted_text.resolve text (Editor.pasted m.editor)
                   in
                   Pasted_text.inline ~text pasted) )
            ; "mode", str (Queued_message.Kind.wire kind)
            ]
          ~tag:(Agent_message { agent_id = a.id; kind; text; retry })
      ; Command.Append_history text
      ; push_history text
      ] )
;;

let agent_message_failed m ~agent_id ~kind ~text ~retry e =
  let m =
    { m with
      agent_queues = Agent_queues.remove m.agent_queues ~agent_id kind text
    }
  in
  error (restore_command m retry) e
;;

let agents_command m rest =
  match Agents_command.run rest with
  | Pick -> agents_picker m
  | Cancel arg -> cancel_agent m arg
  | Error e -> error (restore_command m ("/agents " ^ rest)) e, []
  | Message { agent; kind; text } ->
    (match Agents_command.find m.agents agent with
     | None ->
       ( error
           (restore_command m ("/agents " ^ rest))
           (Agents_command.unknown m.agents agent)
       , [] )
     | Some a ->
       message_agent
         m
         a
         kind
         text
         ~retry:("/agents " ^ rest)
         ~finished_hint:"tell the main agent instead"
         ~ack:true)
;;

let cycle_focus m =
  let n = List.length m.agents in
  match m.focus with
  | `Main -> if n = 0 then m else set_focus m (`Agent (List.hd_exn m.agents).id)
  | `Agent id ->
    (match List.findi m.agents ~f:(fun _ a -> String.equal a.id id) with
     | Some (i, _) when i + 1 < n ->
       set_focus m (`Agent (List.nth_exn m.agents (i + 1)).id)
     | _ -> set_focus m `Main)
;;

let focus_agent m n =
  match List.nth m.agents (n - 1) with
  | Some a -> set_focus m (`Agent a.id)
  | None -> m
;;

(* ---- auth ------------------------------------------------------------- *)

let format_auth m : Content.t =
  let statuses = m.auth in
  let width =
    List.fold statuses ~init:0 ~f:(fun acc s ->
      Int.max acc (String.length s.provider))
  in
  List.concat_map statuses ~f:(fun (s : P.Auth_status.t) ->
    let methods =
      String.concat
        ~sep:", "
        (List.map s.methods ~f:(fun m -> m.method_ ^ " (" ^ m.label ^ ")"))
    in
    let state : Content.Line.t =
      match s.configured, s.custom with
      | configured, Some custom ->
        [ { text = "custom"; style = Style.fg Cyan }
        ; { text = sprintf " %s (%s)" custom.base_url custom.api
          ; style = Style.plain
          }
        ; { text =
              (match configured with
               | Some { source = "no key"; _ } | None -> "  no key"
               | Some c -> "  key: " ^ c.source)
          ; style = Style.dim Style.plain
          }
        ]
      | Some c, None ->
        [ { text = "logged in"; style = Style.fg Green }
        ; { text = " via " ^ c.source; style = Style.plain }
        ]
      | None, None -> [ { text = "not configured"; style = Style.fg Gray } ]
    in
    let line : Content.Line.t =
      [ { Content.Span.text = Text_width.pad_right s.provider ~width ^ "  "
        ; style = Style.bold Style.plain
        }
      ]
      @ state
      @
      if Option.is_some s.custom
      then []
      else [ { text = "  [" ^ methods ^ "]"; style = Style.dim Style.plain } ]
    in
    line
    ::
    (if Option.is_some s.custom || List.length s.accounts < 2
     then []
     else
       List.map s.accounts ~f:(fun account ->
         let l = { Provider_logins.Login.provider = s; account } in
         [ { Content.Span.text =
               String.make (width + 2) ' '
               ^ "@ "
               ^ Provider_logins.label account
           ; style = Style.plain
           }
         ; { text = sprintf "  %s  %s" (Provider_logins.detail l) account.ref_
           ; style = Style.dim Style.plain
           }
         ])))
  @ (if List.is_empty (Provider_logins.all statuses)
     then []
     else
       [ [ { Content.Span.text = "/accounts manages a provider's logins"
           ; style = Style.dim Style.plain
           }
         ]
       ])
  @ [ [ { Content.Span.text = "/login custom adds an OpenAI-compatible endpoint"
        ; style = Style.dim Style.plain
        }
      ]
    ]
  @ if List.is_empty m.forge then [] else [] :: Forge_accounts.describe m.forge
;;

let logins_title = "Logins"

(* What lists the git hosts is redrawn when they change. *)
let forge_refreshed m forge =
  let m = { m with forge } in
  match m.mode with
  | Picker { kind = Login; picker } ->
    { m with
      mode =
        Picker
          { kind = Login; picker = Picker.set_items picker (login_items m) }
    }
  | Picker { kind = Logout; picker } ->
    { m with
      mode =
        Picker
          { kind = Logout; picker = Picker.set_items picker (logout_items m) }
    }
  | Output box when String.equal box.title logins_title ->
    { m with mode = Output { box with lines = format_auth m } }
  | _ -> m
;;

(* ---- reconnection ----------------------------------------------------- *)

let schedule_reconnect m ~attempt ~delay_ms ~session =
  let generation = m.reconnect_generation + 1 in
  ( { m with
      connection = Reconnecting { attempt; generation; delay_ms; session }
    ; reconnect_generation = generation
    }
  , [ Command.Reconnect
        { generation; delay_ms; session; as_user = Model.acting_as m }
    ] )
;;

(* Closes the dialogs answering the session's agent and drops what is waiting
   to be shown; [get_pending] brings back what is still open. *)
let drop_pending m =
  let m = { m with pending_confirms = []; pending_questions = [] } in
  match m.mode with
  | Confirm { action = Tool_confirm _; _ }
  | Question _
  | Picker { kind = Agents | Queue | Reminders | Worktrees _; _ }
  | Confirm { action = Remove_worktree _; _ } -> { m with mode = Editing }
  | Text_prompt { action = Deny_reason { draft; _ }; _ } ->
    { m with mode = Editing; editor = Editor.set_text m.editor draft }
  | _ -> m
;;

(* Everything that belongs to the session shown, reset when it is replaced
   (a switch, another user, a reconnect), and the requests that refill it. *)
let reset_session m =
  let m = drop_pending m in
  let cancels = generation_cancels m in
  ( follow
      { m with
        commit_draft = None
      ; btw = None
      ; mode =
          (match m.mode with
           | Output _ | Pr_form _ | Search _ | Confirm _
           | Picker
               { kind =
                   ( Pull_requests
                   | Fork _
                   | Rewind _
                   | Trim _
                   | Trim_after _
                   | Delete_message _
                   | Tree _
                   | Jobs
                   | Skills
                   | Snippets
                   | Mcp _ )
               ; _
               }
           | Text_prompt
               { action = Name | Cd | Mkdir | Export_path | Import_path; _ } ->
             Editing
           | mode -> mode)
      ; notice = None
      ; skills = Location_cache.empty
      ; worktrees = Location_cache.empty
      ; refs = Location_cache.empty
      ; agents = []
      ; focus = `Main
      ; queued_messages = []
      ; agent_queues = []
      ; transcript = Transcript.clear m.transcript
      ; activity = Idle
      }
  , cancels
    @ [ rpc "get_state" ~tag:Initial_state
      ; rpc "get_messages" ~tag:Initial_messages
      ; rpc "get_pending" ~tag:Pending
      ] )
;;

let backend_closed m =
  let m =
    let m = drop_pending m in
    { m with
      state = Option.map m.state ~f:(fun s -> { s with running = false })
    ; commit_draft = None
    ; mode =
        (match m.mode with
         | Pr_form form -> Pr_form (Pr_form.stop form)
         | mode -> mode)
    }
  in
  let m =
    log
      ~severity:Error
      m
      "backend connection lost; reconnecting (/retry-backend-connection to \
       retry now, Ctrl+C quits)"
  in
  let m =
    if List.is_empty m.stderr_tail
    then m
    else
      log_block
        m
        (Content.lines
           ~style:(Style.dim Style.plain)
           (String.concat ~sep:"\n" m.stderr_tail))
  in
  schedule_reconnect
    { m with stderr_tail = [] }
    ~attempt:1
    ~delay_ms:0
    ~session:(Option.map m.state ~f:(fun s -> s.session_path))
;;

(* ---- the server: /connect, /signin, /signout ---------------------------- *)

let remote_address m =
  Option.bind m.server ~f:(fun (s : Server_link.t) -> s.address)
;;

let server_user m =
  Option.first_some
    (Option.bind m.server ~f:(fun (s : Server_link.t) -> s.user))
    m.user
;;

(* Everything that came from the old connection (the session, the user, the
   models, any dialog about them), as when switching users; the editor's
   draft and the prompt history are the user's and stay. *)
let reset_connection m =
  let m, (_ : Command.t list) = reset_session m in
  { m with
    state = None
  ; models = []
  ; auth = []
  ; usage_limits = None
  ; forge = []
  ; sessions = None
  ; known_sessions = Session_link.Known.empty
  ; config = None
  ; client_id = None
  ; namespace = None
  ; user = None
  ; superuser = false
  ; pasted_text = false
  ; deployed = P.Deployed_engines.harness_only
  ; stderr_tail = []
  ; known_paths = String.Set.empty
  ; login_lines = []
  ; btw = None
  ; nix_gc = None
  ; mode = Editing
  ; autocomplete = None
  ; pending_quit = false
  }
;;

let sign_in_dialog ?error ?user m =
  match remote_address m with
  | None -> m
  | Some address ->
    { m with
      mode =
        Sign_in
          (Sign_in_form.create
             ~address
             ~user:(Option.first_some user (server_user m))
             ~error)
    ; autocomplete = None
    }
;;

(* The server refused our credentials: nothing of it is shown any more, and
   the sign-in dialog asks for others. *)
let signed_out ?user m ~reason =
  let user = Option.first_some user (server_user m) in
  let form =
    match m.mode with
    | Sign_in form -> Some form
    | _ -> None
  in
  let m = { (reset_connection m) with connection = Disconnected { reason } } in
  match form with
  | Some form ->
    { m with mode = Sign_in (Sign_in_form.failed form ~error:reason) }
  | None -> sign_in_dialog m ?user ~error:reason
;;

let not_here m command =
  ( error
      m
      (sprintf
         "%s is for the terminal UI (prigh-tui); here, /signout signs in again \
          or to another backend"
         command)
  , [] )
;;

let relink ?doing m change =
  match m.connection with
  | Switching _ -> warn m "still connecting; wait for it, or Ctrl+C quits", []
  | previous ->
    let generation = m.reconnect_generation + 1 in
    let m =
      { m with
        connection = Switching { generation; previous; notices = [] }
      ; reconnect_generation = generation
      }
    in
    ( Option.value_map doing ~default:m ~f:(notice m)
    , [ Command.Relink { generation; change } ] )
;;

let connect_hint =
  "/connect HOST:PORT (of prigh serve -listen), /connect wss://HOST/ws (a \
   prigh-web URL, e.g. behind an HTTPS proxy), or /connect local"
;;

let connect m arg =
  match m.server with
  | None -> not_here m "/connect"
  | Some server ->
    (match String.strip arg with
     | "" ->
       ( { m with
           mode =
             Text_prompt
               { question =
                   sprintf
                     "Connect to HOST:PORT, a prigh-web URL (wss://…) or local \
                      (now: %s)"
                     (Server_link.describe server)
               ; action = Connect
               }
         ; editor =
             Editor.set_text
               m.editor
               (Option.value
                  (Option.first_some server.address server.saved)
                  ~default:"")
         ; autocomplete = None
         }
       , [] )
     | "local" -> relink m (Connect None) ~doing:"starting a local backend…"
     | address ->
       (match Server_address.parse address with
        | Error e -> error m (sprintf "%s; or /connect local" e), []
        | Ok parsed ->
          relink
            m
            (Connect (Some (Server_address.normalize address)))
            ~doing:(sprintf "connecting to %s…" (Server_address.display parsed))))
;;

let nothing_to_sign_in m what =
  ( notice
      m
      (sprintf
         "prigh-tui started this backend: there is nothing to %s (/connect \
          HOST:PORT for a remote one)"
         what)
  , [] )
;;

let sign_in m args =
  match m.server, args with
  | None, _ -> not_here m "/signin"
  | Some { address = None; _ }, _ -> nothing_to_sign_in m "sign in to"
  | Some _, ([] | [ _ ]) -> sign_in_dialog m ?user:(List.hd args), []
  | Some _, _ -> error m "usage: /signin [user]", []
;;

let sign_out m =
  match m.server, m.connection with
  | None, _ -> m, [ Command.Sign_out ]
  | Some { address = None; _ }, _ -> nothing_to_sign_in m "sign out of"
  | Some _, Switching _ ->
    warn m "still connecting; wait for it, or Ctrl+C quits", []
  | Some { address = Some address; _ }, _ ->
    let m = signed_out { m with mode = Editing } ~reason:"signed out" in
    ( notice
        m
        (sprintf
           "signed out of %s; the saved token is forgotten"
           (Server_address.display_string address))
    , [ Command.Sign_out ] )
;;

let connected_notice m (link : Server_link.t) =
  match link.address with
  | None -> "connected to a local backend"
  | Some address ->
    let address = Server_address.display_string address in
    (match m.user, m.namespace with
     | Some user, _ | None, Some user ->
       sprintf "connected to %s as %s" address user
     | None, None -> sprintf "connected to %s" address)
;;

(* A sign-in proxy in front of the backend answered with its login: no
   retries until the user signs in through the browser (or /connect). *)
let ask_browser_signin m ~why =
  let m =
    { (reset_connection m) with connection = Disconnected { reason = why } }
  in
  { (warn m why) with
    mode =
      Confirm
        { question =
            "A sign-in proxy guards the backend. Sign in through the browser? \
             (y/n)"
        ; action = Browser_signin
        }
  ; autocomplete = None
  }
;;

let signin_code_question = "Paste the code the page shows after Allow"

(* The browser sign-in under way also takes the page's code: ask for it in
   place of the dialog (none is open while it waits). *)
let signin_code_prompt m (prompt : Server_link.Code_prompt.t) =
  match m.connection with
  | Switching _ ->
    let m =
      match prompt with
      | Wanted -> m
      | Refused why -> warn m why
    in
    ( { m with
        mode =
          Text_prompt { question = signin_code_question; action = Signin_code }
      ; editor = Editor.clear m.editor
      ; autocomplete = None
      }
    , [] )
  | Connected | Reconnecting _ | Disconnected _ -> m, []
;;

let relinked m ~generation (outcome : Server_link.Outcome.t) =
  match m.connection with
  | Switching { generation = current; previous; notices }
    when generation = current ->
    let m = { m with server = Some outcome.link } in
    let m =
      match m.mode with
      | Text_prompt { action = Signin_code; _ } ->
        { m with mode = Editing; editor = Editor.clear m.editor }
      | _ -> m
    in
    (match outcome.result with
     | Unreachable e ->
       let m = { m with connection = previous } in
       let m =
         match m.mode with
         | Sign_in form ->
           { m with mode = Sign_in (Sign_in_form.failed form ~error:e) }
         | _ ->
           error
             m
             (sprintf
                "%s; still on %s (is prigh serve -listen running there?)"
                e
                (Server_link.describe outcome.link))
       in
       (match previous with
        | Reconnecting { attempt; session; _ } ->
          schedule_reconnect m ~attempt ~delay_ms:0 ~session
        | Connected | Switching _ | Disconnected _ -> m, [])
     | Signin_required why ->
       let m = { m with connection = previous } in
       (match previous with
        | Connected ->
          ( error
              m
              (sprintf
                 "%s; still on %s"
                 why
                 (Server_link.describe outcome.link))
          , [] )
        | Reconnecting _ | Switching _ | Disconnected _ ->
          ask_browser_signin m ~why, [])
     | Rejected e when Server_link.is_rejection e -> signed_out m ~reason:e, []
     | Rejected e ->
       let m =
         { (reset_connection m) with connection = Disconnected { reason = e } }
       in
       ( error
           m
           (sprintf
              "%s: %s; %s"
              (Server_link.describe outcome.link)
              e
              connect_hint)
       , [] )
     | Connected json ->
       let m = reset_connection m in
       let m =
         match P.Hello_reply.of_json json with
         | Ok
             ({ client_id
              ; namespace
              ; user
              ; superuser
              ; features = _
              ; deployed = _
              } as hello) ->
           { m with
             client_id = Some client_id
           ; namespace
           ; user
           ; superuser
           ; pasted_text = P.Hello_reply.pasted_text hello
           ; deployed = hello.deployed
           }
         | Error _ -> m
       in
       let m = { m with connection = Connected } in
       let m =
         List.fold_right notices ~init:m ~f:(fun text m ->
           with_transcript m ~f:(fun t ->
             Transcript.apply t (P.Event.Notice text)))
       in
       follow (notice m (connected_notice m outcome.link)), refill_commands)
  | _ -> m, []
;;

let retry_backend_connection m =
  match m.connection with
  | Connected -> notice m "backend is connected", []
  | Reconnecting { attempt; session; _ } ->
    schedule_reconnect (notice m "reconnecting…") ~attempt ~delay_ms:0 ~session
  | Switching _ -> notice m "connecting already…", []
  | Disconnected { reason } ->
    ( warn
        m
        (sprintf
           "not connected (%s): /signin signs in, /connect switches server"
           reason)
    , [] )
;;

let reconnect_reply m ~generation result =
  match m.connection with
  | Reconnecting { generation = current; attempt; session; _ }
    when generation = current ->
    (match result with
     | Error e
       when Server_link.is_rejection e && Option.is_some (remote_address m) ->
       signed_out m ~reason:e, []
     | Error e when Option.is_some (Server_link.proxy_signin_of_error e) ->
       ( ask_browser_signin
           m
           ~why:(Option.value_exn (Server_link.proxy_signin_of_error e))
       , [] )
     | Error e when Option.is_some session && Connection.session_missing e ->
       schedule_reconnect
         (log
            ~severity:Warn
            m
            (sprintf
               "%s; the session was never saved or has been deleted, starting \
                a new one"
               e))
         ~attempt
         ~delay_ms:0
         ~session:None
     | Error e ->
       let attempt = Connection.next_attempt attempt in
       let delay_ms = Connection.delay_ms ~attempt in
       schedule_reconnect
         (warn
            m
            (sprintf
               "reconnect failed: %s; retrying in %gs (attempt %d)"
               e
               (Float.of_int delay_ms /. 1000.)
               attempt))
         ~attempt
         ~delay_ms
         ~session
     | Ok json ->
       let client_id, namespace, user, superuser, pasted_text, deployed =
         match P.Hello_reply.of_json json with
         | Ok
             ({ client_id
              ; namespace
              ; user
              ; superuser
              ; features = _
              ; deployed = _
              } as hello) ->
           ( Some client_id
           , namespace
           , user
           , superuser
           , P.Hello_reply.pasted_text hello
           , hello.deployed )
         | Error _ ->
           ( m.client_id
           , m.namespace
           , m.user
           , m.superuser
           , m.pasted_text
           , m.deployed )
       in
       let m, session_commands =
         reset_session
           { m with
             connection = Connected
           ; client_id
           ; namespace
           ; user
           ; superuser
           ; pasted_text
           ; deployed
           }
       in
       let m =
         match session, m.state with
         | None, Some { session_path; _ } ->
           log
             ~severity:Warn
             (notice m "reconnected to the backend")
             (sprintf
                "session %s no longer exists (it was never saved, or was \
                 deleted); starting a new one"
                session_path)
         | _ -> notice m "reconnected to the backend"
       in
       ( follow m
       , session_commands
         @ [ rpc "auth_status" ~tag:Auth_refresh
           ; call Forge_status ~tag:Forge_refresh
           ; rpc "get_config" ~tag:Config
           ; rpc "list_models" ~tag:Models_catalog
           ] ))
  | Connected | Reconnecting _ | Switching _ | Disconnected _ -> m, []
;;

(* ---- slash commands --------------------------------------------------- *)

(* A login pinned for the session carries over to a model of its provider. *)
let set_model_command ?(account = []) key =
  rpc
    "set_model"
    ~params:(("model", str key) :: account)
    ~tag:(Set_model_done key)
;;

let set_model_keeping m key =
  let account =
    match
      List.find m.models ~f:(fun (model : P.Model.t) ->
        String.equal model.key key)
    with
    | Some model -> Provider_logins.keep_pin m.state ~provider:model.provider
    | None -> []
  in
  set_model_command ~account key
;;

let export_command path =
  let format =
    if String.is_suffix path ~suffix:".jsonl" then "jsonl" else "markdown"
  in
  rpc
    "export"
    ~params:[ "format", str format; "path", str path ]
    ~tag:Export_done
;;

let switch_model m arg =
  let arg, login = Model_match.split_account m.models arg in
  match Model_match.resolve m.models arg with
  | Found model ->
    (match login with
     | None -> m, [ set_model_keeping m model.key ]
     | Some login ->
       (match Provider_logins.find ~provider:model.provider m.auth login with
        | Ok l ->
          ( m
          , [ set_model_command
                ~account:[ "account", str l.account.id ]
                model.key
            ] )
        | Error e ->
          error (restore_command m ("/model " ^ arg ^ "@" ^ login)) e, []))
  | Ambiguous _ ->
    ( model_picker (notice m (sprintf "several models match %S" arg)) ~query:arg
    , [] )
  | Not_found suggestions ->
    let hint =
      match suggestions with
      | [] -> ""
      | l ->
        sprintf
          " (did you mean %s?)"
          (String.concat ~sep:", " (List.map l ~f:(fun s -> s.name)))
    in
    let m = error m (sprintf "unknown model %S%s; pick one below" arg hint) in
    model_picker m ~query:"", []
;;

let cycle_model m ~step =
  let scope = effective_scope m in
  match scope with
  | [] -> notice m "no models in scope", []
  | [ _ ] -> notice m "only one model in scope", []
  | models ->
    let n = List.length models in
    let index =
      match Option.map m.state ~f:(fun s -> s.model.key) with
      | None -> 0
      | Some key ->
        Option.value_map
          (List.findi models ~f:(fun _ (model : P.Model.t) ->
             String.equal model.key key))
          ~default:0
          ~f:fst
    in
    let next = List.nth_exn models ((index + step + n) mod n) in
    let set = set_model_keeping m next.key in
    let m =
      match m.state with
      | Some s -> { m with state = Some { s with model = next } }
      | None -> m
    in
    m, [ set ]
;;

let cycle_thinking m =
  match m.state with
  | None -> notice m "not connected", []
  | Some s when not s.model.supports_thinking ->
    notice m "thinking: n/a for this model", []
  | Some s ->
    let next = P.Thinking.next s.model ~current:s.thinking in
    let m = { m with state = Some { s with thinking = next } } in
    ( notice m (sprintf "thinking: %s" (P.Thinking.label next))
    , [ rpc "set_thinking" ~params:[ "thinking", str next ] ] )
;;

(* The backend keeps the fields left out, so each command sends only its own:
   a stale or missing [m.config] cannot undo another change. *)
let set_config ~tag fields =
  rpc "set_config" ~params:[ "config", `Object fields ] ~tag
;;

let notify_summary_of (mode : Notify.Mode.t) (focus : Focus.t) =
  match mode with
  | Off -> "notifications off (/notify bell or /notify desktop turns them on)"
  | Bell | Desktop ->
    sprintf
      "notifications: %s when a turn ends, a tool waits for you or background \
       work finishes, while this terminal is not focused%s"
      (match mode with
       | Desktop -> "a desktop notification"
       | Bell | Off -> "the bell")
      (match focus with
       | Unknown ->
         " (it has not reported focus yet: in tmux, set -g focus-events on)"
       | Focused | Unfocused -> "")
;;

let notify_summary m =
  notify_summary_of (Notify.Mode.of_config m.config) m.terminal_focus
;;

(* While the user looks elsewhere: the terminal says so when it reports
   focus; one that never has is assumed to have it. *)
let notify m (e : P.Event.t) =
  match Notify.Mode.of_config m.config, m.terminal_focus with
  | Off, _ | _, (Unknown | Focused) -> []
  | ((Bell | Desktop) as mode), Unfocused ->
    (match Notify.of_event e ~where:(Notify.where m.state) with
     | Some notification -> [ Command.Notify { mode; notification } ]
     | None -> [])
;;

(* The default mode for new sessions, which the backend applies to this
   one too. *)
let set_default_mode m ?enabled (mode : Default_mode.t) =
  let label =
    match enabled, mode, m.config with
    | Some enabled, _, _ ->
      sprintf
        "tool confirmation %s (approval mode %s, also for new sessions)"
        (if enabled then "on" else "off")
        (Default_mode.to_string mode)
    | None, Approval approval, _ ->
      sprintf
        "approval mode %s, also for new sessions"
        (P.Approval_mode.to_string approval)
    | None, Chat, Some config ->
      sprintf
        "chat mode, also for new sessions (leaving it: %s)"
        (P.Approval_mode.to_string config.approval_mode)
    | None, Chat, None -> "chat mode, also for new sessions"
  in
  let config =
    Default_mode.apply mode (Option.value m.config ~default:P.Config.default)
  in
  ( { m with config = Option.map m.config ~f:(Default_mode.apply mode) }
  , [ set_config
        ~tag:(Notice_on_success label)
        (Default_mode.json_fields mode config)
    ] )
;;

let set_confirm m enabled =
  set_default_mode m ~enabled (Approval (if enabled then Ask else Auto))
;;

(* Shown at once; the backend's state follows. *)
let set_mode m (mode : Session_mode.t) =
  match m.state with
  | None -> notice m "not connected", []
  | Some s ->
    let m =
      { m with
        state =
          Some
            { s with
              approval_mode = mode.approval
            ; plan_mode = mode.plan
            ; chat_mode = mode.chat
            }
      }
    in
    ( m
    , [ rpc
          "set_mode"
          ~params:(Session_mode.params mode)
          ~tag:
            (Mode_set
               (sprintf
                  "mode: %s — %s"
                  (Session_mode.label mode)
                  (Session_mode.describe mode)))
      ] )
;;

(* Plan mode leaves chat mode: planning needs the project. *)
let set_plan m (s : P.State.t) ~on =
  let mode = Session_mode.of_state s in
  set_mode
    m
    (if on
     then { mode with plan = true; chat = false }
     else { mode with plan = false })
;;

let set_chat m (s : P.State.t) ~on =
  let mode = Session_mode.of_state s in
  set_mode
    m
    (if on then { mode with chat = true } else Session_mode.leaving_chat mode)
;;

let cycle_mode m =
  match m.state with
  | None -> notice m "not connected", []
  | Some s ->
    set_mode
      m
      (Session_mode.cycle
         ~plan:(P.Session_engine.supports s.engine Plan_mode)
         (Session_mode.of_state s))
;;

let mode_picker m =
  match m.state with
  | None -> notice m "not connected", []
  | Some s ->
    let current = Session_mode.of_state s in
    let items =
      List.map
        (Session_mode.choices
           ~plan:(P.Session_engine.supports s.engine Plan_mode)
           ~current
           ())
        ~f:(fun mode ->
          Picker.Item.create
            ~id:(Session_mode.label mode)
            ~detail:(Session_mode.describe mode)
            ~marked:(Session_mode.equal mode current)
            (Session_mode.label mode))
    in
    open_picker m Modes (Picker.create ~title:"Mode (Alt+M cycles)" items), []
;;

let mode_by_name m name =
  match m.state with
  | None -> notice m "not connected", []
  | Some s ->
    (match Session_mode.of_name ~current:(Session_mode.of_state s) name with
     | Some mode -> set_mode m mode
     | None ->
       ( error
           m
           (sprintf
              "unknown mode %S; use %s"
              name
              (String.concat ~sep:", " Session_mode.names))
       , [] ))
;;

let show_plan m =
  match Option.bind m.state ~f:(fun s -> s.plan) with
  | None ->
    notice m "no plan: the model has not made one (it uses update_plan)", []
  | Some plan ->
    ( output
        m
        ~title:"Plan"
        (Content.lines
           (String.concat
              ~sep:"\n"
              (sprintf
                 "plan %d/%d"
                 (P.Plan.completed plan)
                 (List.length plan.steps)
               :: Plan_view.lines plan)))
    , [] )
;;

let show_permissions m =
  match m.state with
  | None -> notice m "not connected", []
  | Some s ->
    let mode = Session_mode.of_state s in
    let rules title = function
      | [] -> []
      | rules -> [ title ^ ": " ^ String.concat ~sep:", " rules ]
    in
    let calls = function
      | [] -> []
      | calls ->
        ("exact calls allowed this session (smart mode does not judge them \
          again; /permissions forget N or all forgets them):"
         :: List.mapi calls ~f:(fun i c -> sprintf "  %d. %s" (i + 1) c))
        @ [ "  forgetting one you let run on another host takes that host back \
             (its calls ask again); forgetting all takes back every other host \
             until you name it again"
          ]
    in
    let config =
      match m.config with
      | None -> []
      | Some c ->
        rules "allow (config)" c.permissions.allow
        @ rules "ask (config)" c.permissions.ask
        @ rules "deny (config)" c.permissions.deny
    in
    let lines =
      [ sprintf
          "mode: %s — %s"
          (Session_mode.label mode)
          (Session_mode.describe mode)
      ]
      @ rules "allowed this session" s.session_rules
      @ calls s.allowed_calls
      @ config
      @ [ "rules: permissions in ~/.prigh/config.json, e.g. {\"allow\": \
           [\"bash(git status:*)\"], \"deny\": [\"bash(rm:*)\"]}; /mode or \
           Alt+M switches the mode"
        ]
    in
    ( output
        m
        ~title:"Permissions"
        (Content.lines (String.concat ~sep:"\n" lines))
    , [] )
;;

(* [/permissions forget N|all]: N counts from 1 in [show_permissions]'s
   list. *)
let forget_allowed_call m args =
  match m.state with
  | None -> notice m "not connected", []
  | Some s ->
    let calls = s.allowed_calls in
    let forget which ~says =
      ( m
      , [ call
            (Forget_allowed_call { call = which })
            ~tag:(Notice_on_success says)
        ] )
    in
    (match args, calls with
     | _, [] ->
       ( notice
           m
           "no calls are remembered: smart mode remembers the calls it allows"
       , [] )
     | [ "all" ], _ ->
       forget
         None
         ~says:
           (match calls with
            | [ _ ] ->
              "forgot the remembered call: smart mode judges it again, and \
               other hosts ask until you name them"
            | _ ->
              sprintf
                "forgot all %d remembered calls: smart mode judges them again, \
                 and other hosts ask until you name them"
                (List.length calls))
     | [ n ], _
       when Option.is_some
              (Option.bind (Int.of_string_opt n) ~f:(fun i ->
                 List.nth calls (i - 1))) ->
       let line = List.nth_exn calls (Int.of_string n - 1) in
       forget
         (Some line)
         ~says:(sprintf "forgot %s: smart mode judges it again" line)
     | _ ->
       ( error
           m
           (sprintf
              "use /permissions forget N (1 to %d, as /permissions lists them) \
               or /permissions forget all"
              (List.length calls))
       , [] ))
;;

let fallback_summary m (config : P.Config.t) =
  match config.fallback_models with
  | [] ->
    "no fallback models: /fallback MODEL [MODEL...] sets the chain that takes \
     over when a model's usage runs out"
  | chain ->
    let now =
      Option.value_map m.state ~default:"" ~f:(fun s ->
        sprintf " (now on %s)" s.model.key)
    in
    sprintf "fallback: %s%s" (String.concat ~sep:" → " chain) now
;;

let default_dir_summary (config : P.Config.t) =
  match config.default_cwd with
  | Some dir ->
    sprintf
      "default directory: %s (new sessions start there; /default-dir off \
       clears it)"
      dir
  | None ->
    "no default directory: /default-dir PATH makes new sessions start there"
;;

let show_config m ~tag ~summary =
  match m.config with
  | Some config -> notice m (summary config), []
  | None -> m, [ rpc "get_config" ~tag ]
;;

let set_fallback m (cmd : Commands.Parsed.t) =
  let models =
    match cmd.args with
    | [ "off" ] -> []
    | models -> models
  in
  ( m
  , [ set_config
        ~tag:(Fallback_saved ("/fallback " ^ cmd.rest))
        [ "fallback_models", `Array (List.map models ~f:str) ]
    ] )
;;

let set_default_dir m (cmd : Commands.Parsed.t) =
  let dir =
    match cmd.args with
    | [ "off" ] -> `Null
    | _ -> str cmd.rest
  in
  ( m
  , [ set_config
        ~tag:(Default_dir_saved ("/default-dir " ^ cmd.rest))
        [ "default_cwd", dir ]
    ] )
;;

let compaction_command m (cmd : Commands.Parsed.t) =
  match Compaction_command.parse cmd.rest with
  | Show ->
    show_config m ~tag:Compaction_shown ~summary:Compaction_command.summary
  | Error e ->
    error (restore_command m (String.strip ("/compaction " ^ cmd.rest))) e, []
  | (Set_at _ | Set_model _ | Set_mask _) as action ->
    ( m
    , [ set_config
          ~tag:(Compaction_saved ("/compaction " ^ cmd.rest))
          (Compaction_command.fields action)
      ] )
;;

let generate_model_command m (cmd : Commands.Parsed.t) =
  match Generate_model_command.parse cmd.rest with
  | Show ->
    show_config
      m
      ~tag:Generate_model_shown
      ~summary:Generate_model_command.summary
  | Error e ->
    ( error (restore_command m (String.strip ("/generate-model " ^ cmd.rest))) e
    , [] )
  | Set_model _ as action ->
    ( m
    , [ set_config
          ~tag:(Generate_model_saved ("/generate-model " ^ cmd.rest))
          (Generate_model_command.fields action)
      ] )
;;

let approval_model_command m (cmd : Commands.Parsed.t) =
  match Approval_model_command.parse cmd.rest with
  | Show ->
    show_config
      m
      ~tag:Approval_model_shown
      ~summary:Approval_model_command.summary
  | Error e ->
    ( error (restore_command m (String.strip ("/approval-model " ^ cmd.rest))) e
    , [] )
  | Set_model _ as action ->
    ( m
    , [ set_config
          ~tag:(Approval_model_saved ("/approval-model " ^ cmd.rest))
          (Approval_model_command.fields action)
      ] )
;;

let naming_command m (cmd : Commands.Parsed.t) =
  match Naming_command.parse cmd.rest with
  | Show -> show_config m ~tag:Naming_shown ~summary:Naming_command.summary
  | Error e ->
    error (restore_command m (String.strip ("/naming " ^ cmd.rest))) e, []
  | Set_model _ as action ->
    ( m
    , [ set_config
          ~tag:(Naming_saved ("/naming " ^ cmd.rest))
          (Naming_command.fields action)
      ] )
;;

let auto_archive_command m (cmd : Commands.Parsed.t) =
  match Auto_archive_command.parse cmd.rest with
  | Show ->
    show_config m ~tag:Auto_archive_shown ~summary:Auto_archive_command.summary
  | Error e ->
    error (restore_command m (String.strip ("/auto-archive " ^ cmd.rest))) e, []
  | Set _ as action ->
    ( m
    , [ set_config
          ~tag:(Auto_archive_saved ("/auto-archive " ^ cmd.rest))
          (Auto_archive_command.fields action)
      ] )
;;

let resume_command m (cmd : Commands.Parsed.t) =
  match Resume_command.parse cmd.rest with
  | Show ->
    with_state m ~f:(fun s ->
      Loop_status.describe_resume s ~utc_offset:m.utc_offset
      ^ Option.value_map m.config ~default:"" ~f:(fun c ->
        "; " ^ Resume_command.summary c))
  | Now -> m, [ rpc "resume_now" ~tag:(Notice_on_success "resuming now") ]
  | Cancel ->
    ( m
    , [ rpc
          "cancel_resume"
          ~tag:(Notice_on_success "automatic resume cancelled")
      ] )
  | Error e ->
    error (restore_command m (String.strip ("/resume " ^ cmd.rest))) e, []
  | Set _ as action ->
    ( m
    , [ set_config
          ~tag:(Resume_saved ("/resume " ^ cmd.rest))
          (Resume_command.fields action)
      ] )
;;

let state_hosts m = Option.value_map m.state ~default:[] ~f:(fun s -> s.hosts)

let default_host_command m (cmd : Commands.Parsed.t) =
  match Default_host_command.parse cmd.rest with
  | Show ->
    show_config
      m
      ~tag:Default_host_shown
      ~summary:(Default_host_command.summary ~hosts:(state_hosts m))
  | Error e ->
    error (restore_command m (String.strip ("/default-host " ^ cmd.rest))) e, []
  | Set _ as action ->
    ( m
    , [ set_config
          ~tag:(Default_host_saved ("/default-host " ^ cmd.rest))
          (Default_host_command.fields action)
      ] )
;;

let default_budget_command m (cmd : Commands.Parsed.t) =
  match Default_budget_command.parse cmd.rest with
  | Show ->
    show_config
      m
      ~tag:Default_budget_shown
      ~summary:Default_budget_command.summary
  | Error e ->
    ( error (restore_command m (String.strip ("/default-budget " ^ cmd.rest))) e
    , [] )
  | Set _ as action ->
    ( m
    , [ set_config
          ~tag:(Default_budget_saved ("/default-budget " ^ cmd.rest))
          (Default_budget_command.fields action)
      ] )
;;

(* ---- snippets ---------------------------------------------------------- *)

let snippets m = Option.map m.config ~f:(fun (c : P.Config.t) -> c.snippets)

let last_prompt m =
  Transcript.items m.transcript
  |> List.rev
  |> List.find_map ~f:(function
    | Transcript.Item.User user ->
      Option.some_if
        (not (String.is_empty (String.strip (Injected_note.typed user))))
        (Injected_note.typed user)
    | _ -> None)
;;

let snippet_picker m (snippets : P.Snippet.t list) =
  let items =
    List.map snippets ~f:(fun (s : P.Snippet.t) ->
      Picker.Item.create
        ~id:s.name
        ~detail:(P.Snippet.first_line s)
        ~search:(s.name ^ " " ^ s.text)
        s.name)
  in
  open_picker m Snippets (Picker.create ~title:"Snippets" items)
;;

let insert_snippet m (snippet : P.Snippet.t) =
  { m with mode = Editing; editor = Editor.insert m.editor snippet.text }
;;

let snippet_action m (action : Snippet_command.Action.t) =
  match action with
  | Pick snippets -> snippet_picker m snippets, []
  | Insert snippet -> insert_snippet m snippet, []
  | Save { snippets; notice } ->
    ( m
    , [ set_config
          ~tag:(Snippets_saved notice)
          (Snippet_command.config_fields snippets)
      ] )
  | Info text -> notice m text, []
  | Error text -> error m text, []
;;

(* ---- reminders --------------------------------------------------------- *)

let reminders m = Option.map m.state ~f:(fun (s : P.State.t) -> s.reminders)

let reminder_picker m (reminders : P.Reminder.t list) =
  let items =
    List.map reminders ~f:(fun (r : P.Reminder.t) ->
      Picker.Item.create
        ~id:r.name
        ~detail:
          (sprintf
             "%s · %s"
             (P.Reminder.Trigger.describe r.trigger)
             (P.Reminder.first_line r))
        ~search:(r.name ^ " " ^ r.text)
        r.name)
  in
  open_picker m Reminders (Picker.create ~title:"Reminders" items)
;;

(* ---- memory ------------------------------------------------------------ *)

let memory_title (memory : P.Memory.t) =
  let n = List.length memory.notes in
  sprintf
    "Memory · %s · %d note%s"
    (if memory.enabled then "on" else "off: the model is not given it")
    n
    (if n = 1 then "" else "s")
;;

let one_line text = String.concat ~sep:" " (String.split_lines text)

let memory_label (note : P.Memory.Note.t) =
  Option.value note.title ~default:(one_line note.text)
;;

(* Newest first. *)
let memory_items (memory : P.Memory.t) =
  List.rev_map memory.notes ~f:(fun (note : P.Memory.Note.t) ->
    Picker.Item.create
      ~id:note.id
      ~detail:
        (match note.title with
         | Some _ ->
           sprintf "%s · %s" (P.Memory.Note.date note) (one_line note.text)
         | None -> P.Memory.Note.date note)
      ~search:(Option.value note.title ~default:"" ^ " " ^ note.text)
      (memory_label note))
;;

let memory_picker m (memory : P.Memory.t) =
  if List.is_empty memory.notes
  then
    notice
      m
      (sprintf
         "memory is empty (%s): the model saves a note when you ask it to \
          remember something, and recalls it when you refer back"
         (if memory.enabled
          then "on; /memory off takes it away"
          else "off; /memory on gives the model the memory tool"))
  else
    open_picker
      m
      (Memory memory)
      (Picker.create ~title:(memory_title memory) (memory_items memory))
;;

let refresh_memory_picker (memory : P.Memory.t) picker =
  Picker.set_items ~title:(memory_title memory) picker (memory_items memory)
;;

(* [memory_changed]: an open picker (or the one a confirmation returns to)
   follows. *)
let memory_changed m (memory : P.Memory.t) =
  match m.mode with
  | Picker { kind = Memory _; picker } ->
    { m with
      mode =
        Picker
          { kind = Memory memory; picker = refresh_memory_picker memory picker }
    }
  | Confirm
      { question
      ; action = Forget_memory { note; back = Some { kind = Memory _; picker } }
      } ->
    { m with
      mode =
        Confirm
          { question
          ; action =
              Forget_memory
                { note
                ; back =
                    Some
                      { kind = Memory memory
                      ; picker = refresh_memory_picker memory picker
                      }
                }
          }
    }
  | _ -> m
;;

let confirm_forget_memory m (note : P.Memory.Note.t) ~back =
  ( { m with
      mode =
        Confirm
          { question =
              sprintf
                "forget %S? The model can no longer recall it (y/n)"
                (memory_label note)
          ; action = Forget_memory { note; back }
          }
    }
  , [] )
;;

(* ---- custom instructions ----------------------------------------------- *)

let instructions_title (ci : P.Custom_instructions.t) =
  let n = List.length ci.notes in
  sprintf
    "Custom instructions · %d · ~%d tokens per session · model edits %s"
    n
    (P.Custom_instructions.tokens ci.notes)
    (if ci.enabled then "on" else "off")
;;

(* In order, as the model sees them. *)
let instructions_items (ci : P.Custom_instructions.t) =
  List.map ci.notes ~f:(fun (note : P.Custom_instructions.Note.t) ->
    Picker.Item.create
      ~id:note.id
      ~detail:
        (match note.title with
         | Some _ -> sprintf "%s · %s" note.id (one_line note.text)
         | None -> note.id)
      ~search:
        (note.id ^ " " ^ Option.value note.title ~default:"" ^ " " ^ note.text)
      (memory_label note))
;;

let instructions_picker m (ci : P.Custom_instructions.t) =
  if List.is_empty ci.notes
  then
    notice
      m
      "no custom instructions: /instructions add TEXT adds one (in the context \
       of every session), or tell the model a lasting preference"
  else
    open_picker
      m
      (Custom_instructions ci)
      (Picker.create ~title:(instructions_title ci) (instructions_items ci))
;;

let refresh_instructions_picker (ci : P.Custom_instructions.t) picker =
  Picker.set_items ~title:(instructions_title ci) picker (instructions_items ci)
;;

let instructions_changed m (ci : P.Custom_instructions.t) =
  match m.mode with
  | Picker { kind = Custom_instructions _; picker } ->
    { m with
      mode =
        Picker
          { kind = Custom_instructions ci
          ; picker = refresh_instructions_picker ci picker
          }
    }
  | Confirm
      { question
      ; action =
          Remove_custom_instruction
            { note; back = Some { kind = Custom_instructions _; picker } }
      } ->
    { m with
      mode =
        Confirm
          { question
          ; action =
              Remove_custom_instruction
                { note
                ; back =
                    Some
                      { kind = Custom_instructions ci
                      ; picker = refresh_instructions_picker ci picker
                      }
                }
          }
    }
  | _ -> m
;;

let confirm_remove_instruction m (note : P.Custom_instructions.Note.t) ~back =
  ( { m with
      mode =
        Confirm
          { question =
              sprintf
                "remove %s %S? It leaves every session's context (y/n)"
                note.id
                (memory_label note)
          ; action = Remove_custom_instruction { note; back }
          }
    }
  , [] )
;;

let instructions_command m args =
  let rest = String.concat ~sep:" " args in
  match args with
  | [] -> m, [ call Get_custom_instructions ~tag:Instructions_picker ]
  | [ (("on" | "off") as word) ] ->
    let enabled = String.equal word "on" in
    ( m
    , [ call
          (Set_custom_instructions_enabled { enabled })
          ~tag:
            (Notice_on_success
               (if enabled
                then
                  "custom instructions: the model may add, edit and remove them"
                else
                  "custom instructions: the model may not change them; they \
                   stay in every session's context"))
      ] )
  | "add" :: (_ :: _ as words) ->
    let text = String.concat ~sep:" " words in
    ( m
    , [ call
          (Save_custom_instruction { id = None; title = None; text })
          ~tag:(Instruction_saved ("/instructions " ^ rest))
      ] )
  | _ ->
    ( error
        (restore_command m ("/instructions " ^ rest))
        (sprintf
           "unknown argument %S: /instructions lists them (Ctrl+D removes \
            one), add TEXT adds one, on or off lets the model change them or \
            not; prigh-web's Settings edits them"
           rest)
    , [] )
;;

(* ---- user info --------------------------------------------------------- *)

let user_info_where =
  "~/.prigh/about_you.json on the backend; prigh-web: Settings, About you"
;;

let user_info_fields =
  String.concat
    ~sep:"\n"
    (List.map P.User_info.Form.fields ~f:(fun (field, what) ->
       sprintf "  %-14s %s" field what))
;;

let user_info_shown m (info : P.User_info.t) =
  output
    m
    ~title:
      (if String.is_empty info.text
       then "About you · nothing yet"
       else
         sprintf
           "About you · given to the model in every session · %d bytes"
           (String.length info.text))
    (Content.lines
       ((if String.is_empty info.text
         then
           "Nothing about you yet: tell the model who you are, in every \
            session."
         else info.text)
        ^ "\n\n\
           /user-info FIELD VALUE sets a field (an empty VALUE clears it), \
           /user-info clear clears them all ("
        ^ user_info_where
        ^ "). The fields:\n"
        ^ user_info_fields))
;;

let user_info_saved m (info : P.User_info.t) =
  notice
    m
    (if String.is_empty info.text
     then
       "cleared what you set about yourself: open sessions are told with your \
        next message"
     else
       sprintf
         "saved (%d bytes): the model has it in new sessions, and in open ones \
          from your next message"
         (String.length info.text))
;;

let user_info_command m (cmd : Commands.Parsed.t) =
  match cmd.args with
  | [] -> m, [ call Get_user_info ~tag:User_info_shown ]
  | [ "clear" ] ->
    ( { m with
        mode =
          Confirm
            { question =
                "clear everything you set about yourself? The model is no \
                 longer given it (y/n)"
            ; action = Clear_user_info
            }
      }
    , [] )
  | field :: _ ->
    let field = String.lowercase field in
    let field =
      match field with
      | "timezone" | "tz" -> "time_zone"
      | "date" | "dates" -> "date_format"
      | "else" | "other" -> "anything_else"
      | field -> String.tr field ~target:'-' ~replacement:'_'
    in
    if not (List.Assoc.mem P.User_info.Form.fields field ~equal:String.equal)
    then
      ( error
          (restore_command m ("/user-info " ^ cmd.rest))
          (sprintf
             "no field %S: /user-info FIELD VALUE, where FIELD is one of %s"
             field
             (String.concat ~sep:", " (List.map P.User_info.Form.fields ~f:fst)))
      , [] )
    else (
      let value =
        match String.lsplit2 (String.strip cmd.rest) ~on:' ' with
        | Some (_, value) -> String.strip value
        | None -> ""
      in
      ( m
      , [ call
            (Set_user_info_field { field; value })
            ~tag:(User_info_saved ("/user-info " ^ cmd.rest))
        ] ))
;;

let memory_command m args =
  match args with
  | [] -> m, [ rpc "get_memory" ~tag:Memory_picker ]
  | [ (("on" | "off") as word) ] ->
    let enabled = String.equal word "on" in
    ( m
    , [ rpc
          "set_memory_enabled"
          ~params:(P.Memory.set_enabled_params enabled)
          ~tag:
            (Notice_on_success
               (if enabled
                then
                  "memory on: the model can save and recall notes when you ask"
                else
                  "memory off: the model is not given the memory tool; your \
                   notes are kept (/memory lists them)"))
      ] )
  | _ ->
    ( error
        (restore_command m ("/memory " ^ String.concat ~sep:" " args))
        (sprintf
           "unknown argument %S; use on or off, or nothing to list the notes"
           (String.concat ~sep:" " args))
    , [] )
;;

let nix_gc_still_running m =
  ( warn
      m
      "the Nix garbage collection you started is still running (see the status \
       line)"
  , [] )
;;

let start_nix_gc m generations =
  if Option.is_some m.nix_gc
  then nix_gc_still_running m
  else
    ( notice
        { m with
          nix_gc =
            Some { paths_deleted = 0; generations_deleted = 0; message = None }
        }
        (Nix_gc_command.starting generations)
    , [ call
          (Nix_store_gc { delete_generations = generations })
          ~tag:Nix_gc_done
      ] )
;;

let adapters_command m rest =
  match Adapters_command.parse rest with
  | Error e ->
    ( error
        (restore_command m (String.strip ("/adapters " ^ rest)))
        (Error.to_string_hum e)
    , [] )
  | Ok (List { refresh }) ->
    ( notice m "checking the agent CLIs on the tool hosts…"
    , [ call (List_adapters { refresh }) ~tag:Adapters_shown ] )
  | Ok Retry ->
    notice m "asking the agent CLI for its models again…", [ call Retry_models ]
  | Ok (Login { adapter; login = None }) ->
    ( notice m "reading the logins…"
    , [ call
          (List_adapters { refresh = false })
          ~tag:(Adapter_login_picker adapter)
      ] )
  | Ok (Login { adapter; login = Some login }) ->
    let adapter = Option.value adapter ~default:"codex" in
    ( notice m "changing the login…"
    , [ call
          (Set_adapter_login
             { adapter
             ; login =
                 (if String.Caseless.equal login "own" then None else Some login)
             })
          ~tag:(Adapter_login_set adapter)
      ] )
  | Ok (Import { adapter; host }) ->
    ( notice
        m
        (sprintf
           "looking for %s's login on %s…"
           (P.Session_engine.adapter_label adapter)
           (Option.value host ~default:"the session's tool host"))
    , [ call
          (Import_adapter_login { adapter; host; confirm = false })
          ~tag:Adapter_import_found
      ] )
;;

let nix_gc_command m rest =
  match Nix_gc_command.parse rest with
  | Status ->
    ( notice m "reading the Nix store…"
    , [ call Nix_store_status ~tag:Nix_store_shown ] )
  | Error e ->
    error (restore_command m (String.strip ("/nix-gc " ^ rest))) e, []
  | Collect _ when Option.is_some m.nix_gc -> nix_gc_still_running m
  | Collect None -> start_nix_gc m None
  | Collect (Some generations as g) ->
    ( { m with
        mode =
          Confirm
            { question = Option.value_exn (Nix_gc_command.warning g)
            ; action = Nix_gc generations
            }
      ; autocomplete = None
      }
    , [] )
;;

let remind_action m ~command (action : Remind_command.Action.t) =
  match action with
  | Pick reminders -> reminder_picker m reminders, []
  | Info text -> notice m text, []
  | Error text -> error (restore_command m command) text, []
  | Add _ | Remove _ | Clear _ ->
    (match Remind_command.rpc action with
     | None -> m, []
     | Some (method_, params) ->
       let then_ : Reply_tag.t =
         match action with
         | Remove name -> Notice_on_success (Remind_command.removed name)
         | Clear n -> Notice_on_success (Remind_command.cleared n)
         | _ -> Reminder_added
       in
       ( { m with mode = Editing }
       , [ rpc
             method_
             ~params
             ~tag:(Retry_in_editor { command; hint = ""; then_ })
         ] ))
;;

(* ---- worktrees -------------------------------------------------------- *)

let worktree_key m = Location_cache.key m.state

let cache_worktrees m listing =
  { m with
    worktrees = Location_cache.put m.worktrees ~key:(worktree_key m) listing
  }
;;

let worktree_items (listing : P.Worktree.Listing.t) =
  List.map listing.worktrees ~f:(fun (w : P.Worktree.t) ->
    let label = P.Worktree.label w in
    let describe = Worktree_command.describe w in
    Picker.Item.create
      ~id:w.path
      ~detail:
        (Option.value
           (String.chop_prefix describe ~prefix:(label ^ " · "))
           ~default:describe)
      ~search:(Worktree_command.target w ^ " " ^ w.path)
      ~marked:w.current
      ~dimmed:w.prunable
      label)
;;

let worktrees_title m (listing : P.Worktree.Listing.t) =
  sprintf "Worktrees of %s" (tilde m listing.root)
;;

let worktrees_picker m listing =
  open_picker
    (cache_worktrees m listing)
    (Worktrees listing)
    (Picker.create ~title:(worktrees_title m listing) (worktree_items listing))
;;

(* A new session starts there: it has nowhere to switch back to. *)
let enter_worktree ?(new_session = false) ~notice path =
  call
    (if new_session
     then Change_dir { target = Cwd; path; if_missing = Fail }
     else Enter_worktree path)
    ~tag:(Worktree_entered notice)
;;

let open_worktree m (w : P.Worktree.t) ~new_session =
  let m = { m with mode = Editing } in
  if w.prunable
  then
    ( error
        m
        (sprintf
           "the worktree %s is gone (%s was deleted); /worktree rm %s forgets \
            it"
           (P.Worktree.label w)
           w.path
           (Worktree_command.target w))
    , [] )
  else (
    let where = sprintf "the worktree %s at %s" (P.Worktree.label w) w.path in
    if new_session
    then
      ( notice m ("starting a session in " ^ where ^ "…")
      , [ rpc
            "new_session"
            ~tag:
              (Worktree_session_started
                 { path = w.path; notice = "new session in " ^ where })
        ] )
    else m, [ enter_worktree ~notice:("working in " ^ where) w.path ])
;;

let remove_command ~force target =
  sprintf "/worktree rm %s%s" (if force then "-f " else "") target
;;

let confirm_remove_worktree m (w : P.Worktree.t) ~force ~back =
  match Worktree_command.cannot_remove w with
  | Some reason -> error m reason, []
  | None ->
    ( { m with
        mode =
          Confirm
            { question = Worktree_command.confirm_remove w ~force ^ " (y/n)"
            ; action = Remove_worktree { worktree = w; force; back }
            }
      ; autocomplete = None
      }
    , [] )
;;

let worktree_command m rest =
  let command = String.strip ("/worktree " ^ rest) in
  match Worktree_command.parse rest with
  | Error text -> error (restore_command m command) text, []
  | List -> m, [ call (List_worktrees { cwd = None }) ~tag:Worktrees_picker ]
  | New { branch; base } ->
    ( notice m (sprintf "creating a worktree for %s…" branch)
    , [ call
          (Create_worktree { branch; base; cwd = None })
          ~tag:
            (Retry_in_editor { command; hint = ""; then_ = Worktree_created })
      ] )
  | Back { main } ->
    let home = Option.bind m.state ~f:(fun (s : P.State.t) -> s.home) in
    (match m.state with
     | Some { home = None; _ } ->
       error (restore_command m command) Worktree_command.no_home, []
     | Some { home = Some _; _ } | None ->
       ( m
       , [ call
             (Worktree_back { main })
             ~tag:
               (Retry_in_editor
                  { command; hint = ""; then_ = Worktree_went_back home })
         ] ))
  | (Open _ | Remove _) as action ->
    ( m
    , [ call
          (List_worktrees { cwd = None })
          ~tag:(Worktree_target { command; action })
      ] )
;;

let worktree_target m ~command (action : Worktree_command.Action.t) listing =
  let m = cache_worktrees m listing in
  let resolve target ~f =
    match Worktree_command.find listing target with
    | Error e -> error (restore_command m command) e, []
    | Ok w -> f w
  in
  match action with
  | List | New _ | Back _ | Error _ -> m, []
  | Open { target; new_session } ->
    resolve target ~f:(open_worktree m ~new_session)
  | Remove { target; force } ->
    resolve target ~f:(confirm_remove_worktree m ~force ~back:None)
;;

(* One with uncommitted changes is kept unless forced: [rm -f] is. *)
let worktree_remove_failed m ~target ~force e =
  if (not force) && String.is_substring e ~substring:"force"
  then (
    let command = remove_command ~force:true target in
    ( error
        (restore_command m command)
        (sprintf "%s; %s removes it with its changes" e command)
    , [] ))
  else error (restore_command m (remove_command ~force target)) e, []
;;

(* [/review]: the files' approvals of a worktree, or the model's review. *)
let rec review_action m ~command (action : Review_command.Action.t) =
  match action with
  | Show { target; base; direct } ->
    ( notice m "reading the review…"
    , [ rpc "get_review" ~tag:(Review_comments { target; base; direct }) ] )
  | Named { name; base; direct; model } ->
    ( m
    , [ call
          (List_worktrees { cwd = None })
          ~tag:(Review_named { command; name; base; direct; model })
      ] )
  | Model args ->
    ( notice m "reading the changes to review…"
    , [ rpc
          "review"
          ~params:[ "args", str args ]
          ~tag:(Retry_in_editor { command; hint = ""; then_ = Review_started })
      ] )
  | Error e -> error (restore_command m command) e, []

and review_command m rest =
  review_action
    m
    ~command:(String.strip ("/review " ^ rest))
    (Review_command.parse rest)
;;

let cancel_btw m =
  match m.btw with
  | Some box when Btw_box.is_streaming box ->
    [ rpc "btw_cancel" ~params:[ "btw_id", str box.id ] ~tag:Ignore ]
  | _ -> []
;;

(* A newer question replaces (and cancels) the previous one. *)
let start_btw m question =
  let id = sprintf "btw-%d" (m.btw_seq + 1) in
  ( { m with btw = Some (Btw_box.create ~id ~question); btw_seq = m.btw_seq + 1 }
  , cancel_btw m
    @ [ rpc
          "btw"
          ~params:[ "question", str question; "btw_id", str id ]
          ~tag:(Btw id)
      ] )
;;

let dismiss_btw m = { m with btw = None }, cancel_btw m

let update_btw m id ~f =
  match m.btw with
  | Some box when String.equal box.id id -> { m with btw = Some (f box) }
  | _ -> m
;;

(* The command goes back into the editor as typed, so nothing is lost; the
   error names the closest command to fix it to. *)
let unknown_command m name ~retry =
  let m = { m with editor = Editor.set_text m.editor (retry name) } in
  match Commands.closest ~superuser:m.superuser name with
  | Some c ->
    error
      m
      (sprintf
         "unknown command /%s (back in the editor); did you mean /%s?"
         name
         c.name)
  | None ->
    error
      m
      (sprintf
         "unknown command /%s (back in the editor); Tab or / lists commands"
         name)
;;

let help_heading text : Content.Line.t =
  [ { text; style = Style.bold (Style.fg Gray) } ]
;;

let trim_refused =
  "cannot trim while a run is in progress: wait for the run to end or abort it \
   (Esc)"
;;

let trim_command m rest =
  match String.strip rest with
  | "" when running m -> error m trim_refused, []
  | "" ->
    ( notice m "finding where to trim…"
    , [ call Get_trim_points ~tag:Trim_points_picker ] )
  | "after" when running m -> error m trim_refused, []
  | "after" ->
    ( notice m "finding where to trim…"
    , [ call Get_message_points ~tag:(Message_points `Trim_after) ] )
  | "undo" when running m ->
    ( error
        m
        "cannot undo a trim while a run is in progress: wait for the run to \
         end or abort it (Esc)"
    , [] )
  | "undo" -> notice m "restoring…", [ call Untrim ~tag:(Trimmed `Untrim) ]
  | "show" ->
    let before, after =
      match m.state with
      | None -> None, []
      | Some s -> s.trim, P.Hidden.trims_after s.hidden
    in
    (match before, after with
     | None, [] -> notice m "nothing is trimmed: /trim picks a point", []
     | _ ->
       ( m
       , Option.value_map before ~default:[] ~f:(fun _ ->
           [ call Get_trimmed ~tag:(Trimmed_shown None) ])
         @ List.map after ~f:(fun (h : P.Hidden.t) ->
           call
             (Get_hidden { entry = h.entry })
             ~tag:(Trimmed_shown (Some h.entry))) ))
  | "hide" ->
    let after =
      None
      :: List.map
           (Option.value_map m.state ~default:[] ~f:(fun s ->
              P.Hidden.trims_after s.hidden))
           ~f:(fun (h : P.Hidden.t) -> Some h.entry)
    in
    let transcript =
      List.fold after ~init:m.transcript ~f:(fun t after ->
        fst (Transcript.show_trimmed t ~after None))
    in
    { m with transcript }, []
  | other ->
    ( error
        m
        (sprintf
           "unknown /trim argument %S: /trim picks a message, /trim after, \
            /trim undo, /trim show or /trim hide"
           other)
    , [] )
;;

let delete_command m rest =
  match String.strip rest with
  | "" when running m ->
    ( error
        m
        "cannot delete a message while a run is in progress: wait for the run \
         to end or abort it (Esc)"
    , [] )
  | "" ->
    ( notice m "finding messages to delete…"
    , [ call Get_message_points ~tag:(Message_points `Delete) ] )
  | "undo" when running m ->
    ( error
        m
        "cannot undo a deletion while a run is in progress: wait for the run \
         to end or abort it (Esc)"
    , [] )
  | _undo -> notice m "restoring…", [ call Undelete ~tag:(Deleted `Undelete) ]
;;

let trim_time m at =
  let date, ofday =
    Time_ns.to_date_ofday
      (Time_ns.add at m.utc_offset)
      ~zone:Time_float.Zone.utc
  in
  let parts = Time_ns.Ofday.to_parts ofday in
  sprintf "%s %02d:%02d" (Date.to_string date) parts.hr parts.min
;;

let freed_label ({ messages; tokens } : P.Trim.Freed.t) =
  sprintf
    "%d message%s · %s"
    messages
    (if messages = 1 then "" else "s")
    (P.Trim.tokens_label tokens)
;;

let role_label : P.Message_point.Role.t -> string = function
  | User -> "you"
  | Assistant -> "reply"
  | Tool_result -> "result"
;;

(* [/trim]: the user's messages and the replies, newest first, as
   [/trim after] and [/delete] list them. *)
let trim_picker m (points : P.Trim.Point.t list) =
  match List.rev points with
  | [] ->
    notice
      m
      "nothing to trim: nothing comes before the context's first message \
       (/compact summarises instead)"
  | newest_first ->
    let items =
      List.map newest_first ~f:(fun (p : P.Trim.Point.t) ->
        let role = role_label (if p.reply then Assistant else User) in
        Picker.Item.create
          ~id:p.before
          ~search:(role ^ " " ^ p.text)
          ~detail:
            (String.concat
               ~sep:"  "
               (Option.to_list (Option.map p.at ~f:(trim_time m))
                @ [ P.Trim.label ~messages:p.messages ~tokens:p.tokens ]))
          (sprintf "%-6s  %s" role (first_line p.text)))
    in
    open_picker
      m
      (Trim points)
      (Picker.create ~title:"Trim everything before" items)
;;

(* [/delete] and [/trim after]: the context's messages that allow it, newest
   first. *)
let message_points_picker m how (points : P.Message_point.t list) =
  let freed (p : P.Message_point.t) =
    match how with
    | `Delete -> p.delete
    | `Trim_after -> p.trim_after
  in
  let points = List.filter points ~f:(fun p -> Option.is_some (freed p)) in
  match List.rev points, how with
  | [], `Delete -> notice m "nothing to delete: the context has no messages"
  | [], `Trim_after ->
    notice
      m
      "nothing to trim after: no message has messages after it that can go \
       (/trim trims before one)"
  | newest_first, _ ->
    let items =
      List.map newest_first ~f:(fun (p : P.Message_point.t) ->
        let what =
          match how, freed p with
          | `Delete, Some freed -> freed_label freed
          | `Trim_after, Some { messages; tokens } ->
            P.Trim.label ~messages ~tokens
          | _, None -> ""
        in
        Picker.Item.create
          ~id:p.message
          ~search:(role_label p.role ^ " " ^ p.text)
          ~detail:
            (String.concat
               ~sep:"  "
               (Option.to_list (Option.map p.at ~f:(trim_time m)) @ [ what ]))
          (sprintf "%-6s  %s" (role_label p.role) (first_line p.text)))
    in
    (match how with
     | `Delete ->
       open_picker
         m
         (Delete_message points)
         (Picker.create ~title:"Delete a message" items)
     | `Trim_after ->
       open_picker
         m
         (Trim_after points)
         (Picker.create ~title:"Trim everything after" items))
;;

(* The context's messages, after a trim, a deletion or an undo (here or
   elsewhere): the transcript starts again, at the divider of the trims
   before a message, with those of the trims after one where they were. *)
let add_context_messages m messages =
  let before, after =
    match m.state with
    | None -> None, []
    | Some s -> s.trim, P.Hidden.trims_after s.hidden
  in
  let divider t (h : P.Hidden.t) =
    Transcript.add
      t
      (Trimmed
         { after = Some h.entry
         ; messages = h.messages
         ; tokens = h.tokens
         ; shown = None
         })
  in
  let dividers_at t i =
    List.fold after ~init:t ~f:(fun t (h : P.Hidden.t) ->
      if Option.value h.divider ~default:Int.max_value = i
      then divider t h
      else t)
  in
  let transcript =
    match before with
    | None -> m.transcript
    | Some { messages; tokens; _ } ->
      Transcript.add
        m.transcript
        (Trimmed { after = None; messages; tokens; shown = None })
  in
  let count = List.length messages in
  let transcript =
    List.foldi messages ~init:transcript ~f:(fun i t message ->
      Transcript.add_message (dividers_at t i) message)
  in
  let transcript =
    List.fold after ~init:transcript ~f:(fun t (h : P.Hidden.t) ->
      match h.divider with
      | Some i when i < count -> t
      | _ -> divider t h)
  in
  { m with transcript }
;;

let run_command_unchecked m (cmd : Commands.Parsed.t) =
  match cmd.name, cmd.args with
  | "", _ -> m, []
  | "help", [] ->
    ( output
        m
        ~title:"Help"
        (List.concat
           [ help_heading "Commands" :: Commands.help ~superuser:m.superuser
           ; [ []; help_heading "In the prompt" ]
           ; Commands.input_help
           ; [ []; help_heading "Keys" ]
           ; Keymap.help
           ; [ []; help_heading "In lists" ]
           ; Keymap.list_help
           ])
    , [] )
  | "help", name :: _ ->
    (match Commands.find ~superuser:m.superuser name with
     | Some spec ->
       let usage = Commands.usage spec in
       ( output
           m
           ~title:("/" ^ spec.name)
           [ [ { Content.Span.text = usage; style = Style.bold Style.plain }
             ; { text = "  " ^ spec.help; style = Style.plain }
             ]
           ]
       , [] )
     | None -> unknown_command m name ~retry:(fun name -> "/help " ^ name), [])
  | "hotkeys", _ ->
    ( output
        m
        ~title:"Keys"
        ((help_heading "Keys" :: Keymap.help)
         @ ([] :: help_heading "In lists" :: Keymap.list_help))
    , [] )
  | "model", [] ->
    if List.is_empty m.models
    then m, [ rpc "list_models" ~tag:(Models_for_picker "") ]
    else model_picker m ~query:"", []
  | "model", _ ->
    if List.is_empty m.models
    then m, [ rpc "list_models" ~tag:(Models_for_switch cmd.rest) ]
    else switch_model m cmd.rest
  | "scoped-models", _ ->
    if List.is_empty m.models
    then m, [ rpc "list_models" ~tag:Models_for_scoped ]
    else scoped_models_picker m, []
  | "thinking", [] -> thinking_picker m, []
  | "thinking", level :: _ ->
    (match m.state with
     | Some s
       when not
              (List.mem
                 (P.Thinking.options s.model)
                 (P.Thinking.normalize level)
                 ~equal:String.equal) ->
       error m (P.Thinking.unsupported s.model level), []
     | _ ->
       ( m
       , [ rpc
             "set_thinking"
             ~params:[ "thinking", str (P.Thinking.normalize level) ]
         ] ))
  | "filter", [] -> filter_picker m, []
  | "filter", _ ->
    (match Transcript_filter.parse m.transcript_filter cmd.rest with
     | Ok filter -> set_filter m filter
     | Error e -> error m e, [])
  | "verbosity", [] -> verbosity_picker m, []
  | "verbosity", name :: _ ->
    (match
       List.find Verbosity.all ~f:(fun v ->
         String.equal (Verbosity.name v) name)
     with
     | Some verbosity -> set_verbosity m verbosity, []
     | None ->
       ( error
           m
           (sprintf "unknown verbosity %S; use quiet, normal or verbose" name)
       , [] ))
  | "confirm", [] ->
    (match m.state with
     | Some s ->
       let mode = Session_mode.of_state s in
       ( notice
           m
           (sprintf
              "mode: %s — %s%s (/confirm MODE sets both: on, off, ask, \
               auto-edit, smart, auto or chat; /mode only this session's)"
              (Session_mode.label mode)
              (Session_mode.describe mode)
              (Option.value_map m.config ~default:"" ~f:(fun c ->
                 "; new sessions: " ^ Default_mode.summary c)))
       , [] )
     | None -> notice m "not connected", [])
  | "mode", [] -> mode_picker m
  | "mode", name :: _ -> mode_by_name m name
  | "plan", [] ->
    (match m.state with
     | None -> notice m "not connected", []
     | Some s -> set_plan m s ~on:(s.chat_mode || not s.plan_mode))
  | "plan", (("on" | "off") as on) :: _ ->
    (match m.state with
     | None -> notice m "not connected", []
     | Some s -> set_plan m s ~on:(String.equal on "on"))
  | "plan", other :: _ ->
    ( error
        m
        (sprintf
           "unknown argument %S; use on or off (or nothing to toggle)"
           other)
    , [] )
  | "chat", [] ->
    (match m.state with
     | None -> notice m "not connected", []
     | Some s -> set_chat m s ~on:(not s.chat_mode))
  | "chat", (("on" | "off") as on) :: _ ->
    (match m.state with
     | None -> notice m "not connected", []
     | Some s -> set_chat m s ~on:(String.equal on "on"))
  | "chat", other :: _ ->
    ( error
        m
        (sprintf
           "unknown argument %S; use on or off (or nothing to toggle)"
           other)
    , [] )
  | "todos", _ -> show_plan m
  | "permissions", [] -> show_permissions m
  | "permissions", "forget" :: args -> forget_allowed_call m args
  | "permissions", other :: _ ->
    ( error
        m
        (sprintf
           "unknown argument %S; use /permissions, or /permissions forget N|all"
           other)
    , [] )
  | "confirm", ("on" | "true") :: _ -> set_confirm m true
  | "confirm", ("off" | "false") :: _ -> set_confirm m false
  | "confirm", other :: _ ->
    (match Default_mode.of_string other with
     | Some mode -> set_default_mode m mode
     | None ->
       ( error
           m
           (sprintf
              "unknown argument %S; use on, off, ask, auto-edit, smart, auto \
               or chat"
              other)
       , [] ))
  | "notify", [] -> notice m (notify_summary m), []
  | "notify", [ word ] when Option.is_some (Notify.Mode.of_string word) ->
    let mode = Option.value_exn (Notify.Mode.of_string word) in
    ( { m with
        config =
          Option.map m.config ~f:(fun config ->
            { config with P.Config.notify = word })
      }
    , [ set_config
          ~tag:(Notice_on_success (notify_summary_of mode m.terminal_focus))
          [ "notify", P.Json.str word ]
      ] )
  | "notify", _ -> error m "usage: /notify [off|bell|desktop]", []
  | "change_default", _ -> m, [ rpc "change_default" ~tag:Default_saved ]
  | "fallback", [] ->
    show_config m ~tag:Fallback_shown ~summary:(fallback_summary m)
  | "fallback", _ -> set_fallback m cmd
  | "default-dir", [] ->
    show_config m ~tag:Default_dir_shown ~summary:default_dir_summary
  | "default-dir", _ -> set_default_dir m cmd
  | "default-host", _ -> default_host_command m cmd
  | "default-budget", _ -> default_budget_command m cmd
  | "compaction", _ -> compaction_command m cmd
  | "generate-model", _ -> generate_model_command m cmd
  | "approval-model", _ -> approval_model_command m cmd
  | "naming", _ -> naming_command m cmd
  | "auto-archive", _ -> auto_archive_command m cmd
  | "auth", _ ->
    ( m
    , [ rpc "auth_status" ~tag:Auth_show; call Forge_status ~tag:Forge_refresh ]
    )
  | "budget", [] -> with_state m ~f:Loop_status.describe_budget
  | "budget", _ ->
    (match Loop_status.parse_budget cmd.rest with
     | Error e -> error m e, []
     | Ok usd ->
       ( m
       , [ rpc
             "set_budget"
             ~params:
               [ "usd", Option.value_map usd ~default:`Null ~f:P.Json.float ]
             ~tag:
               (Notice_on_success
                  (match usd with
                   | None -> "budget removed"
                   | Some usd -> sprintf "budget set to $%.2f" usd))
         ] ))
  | "goal", [] -> with_state m ~f:Loop_status.describe_goal
  | "goal", [ "off" ] ->
    m, [ rpc "clear_goal" ~tag:(Notice_on_success "goal cleared") ]
  | "goal", [ "resume" ] ->
    m, [ rpc "resume_goal" ~tag:(Notice_on_success "goal resumed") ]
  | "goal", _ ->
    ( m
    , [ rpc
          "set_goal"
          ~params:[ "text", str cmd.rest ]
          ~tag:
            (Retry_in_editor
               { command = "/goal " ^ cmd.rest
               ; hint = ""
               ; then_ =
                   Notice_on_success "goal set: the agent works until it is met"
               })
      ] )
  | "resume", _ -> resume_command m cmd
  | "downsize-images", [] ->
    ( m
    , [ rpc
          "downsize_images"
          ~tag:
            (Notice_on_success
               "images will be sent smaller; retrying a failed reply")
      ] )
  | "downsize-images", _ -> error m "usage: /downsize-images", []
  | "login", [] ->
    ( m
    , [ rpc "auth_status" ~tag:Auth_login_picker
      ; call Forge_status ~tag:Forge_refresh
      ] )
  | "login", _ :: _ when List.mem cmd.args "as" ~equal:String.equal ->
    (match Provider_logins.split_as cmd.args with
     | provider :: rest, Some label ->
       ( m
       , [ rpc
             "login"
             ~params:
               (Provider_logins.login_params
                  m.auth
                  ~provider
                  ~method_:(List.hd rest)
                  ~label:(Some label))
         ] )
     | _ ->
       ( error
           (restore_command m ("/login " ^ cmd.rest))
           "/login PROVIDER [METHOD] as LABEL: type the login's label after as"
       , [] ))
  | "login", provider :: rest ->
    (match Forge_accounts.Login.parse m.forge cmd.args with
     | Some (Ok login) -> forge_login m login
     | Some (Error e) -> error (restore_command m ("/login " ^ cmd.rest)) e, []
     | None ->
       let params =
         ("provider", str provider)
         :: Option.to_list
              (Option.map (List.hd rest) ~f:(fun meth -> "method", str meth))
       in
       m, [ rpc "login" ~params ])
  | "logout", [] ->
    ( m
    , [ rpc "auth_status" ~tag:Auth_logout_picker
      ; call Forge_status ~tag:Forge_refresh
      ] )
  | "logout", _ :: _ when Provider_logins.names_login cmd.rest ->
    (match Provider_logins.find m.auth cmd.rest with
     | Ok l when Option.is_some l.account.shared_by ->
       logins_request m ("/logout " ^ cmd.rest) (Provider_logins.logout l)
     | Ok l -> confirm_logout m l, []
     | Error e -> error (restore_command m ("/logout " ^ cmd.rest)) e, [])
  | "accounts", _ -> accounts_command m cmd
  | "usage", [] ->
    ( notice m "reading the logins' usage…"
    , [ rpc "auth_status" ~tag:Auth_refresh
      ; rpc "usage_limits" ~tag:(Usage_limits { show = true })
      ] )
  | "usage", _ -> error m "usage: /usage", []
  | "account", _ -> account_command m cmd
  | "logout", provider :: _ ->
    (match Forge_accounts.logout_host m.forge provider with
     | Some host -> forge_logout m host
     | None -> logout m provider)
  | "compact", _ ->
    ( notice m "compacting…"
    , [ rpc
          "compact"
          ~params:
            (if String.is_empty cmd.rest
             then []
             else [ "instructions", str cmd.rest ])
          ~tag:Compact_done
      ] )
  | "trim", _ -> trim_command m cmd.rest
  | "delete", ([] | [ "undo" ]) -> delete_command m cmd.rest
  | "pr", _ -> pr_command m cmd.rest
  | "commit", _ -> commit_command m cmd.rest
  | "push", _ -> push_command m cmd.rest
  | "diff", _ ->
    ( notice m "reading the changes…"
    , [ rpc
          "git_diff"
          ~params:
            (if String.is_empty cmd.rest then [] else [ "path", str cmd.rest ])
          ~tag:Git_diff
      ] )
  | "review", _ -> review_command m cmd.rest
  | "init", _ -> m, [ rpc "init" ~tag:Review_started ]
  | "new", args -> new_command m args
  | "engine", args -> engine_command m args
  | "name", [] ->
    ( { m with
        mode = Text_prompt { question = "Session name"; action = Name }
      ; editor = Editor.clear m.editor
      }
    , [] )
  | "name", _ ->
    ( m
    , [ rpc
          "set_session_name"
          ~params:[ "name", str cmd.rest ]
          ~tag:(Notice_on_success "session named")
      ] )
  | "session", _ -> m, [ rpc "session_stats" ~tag:Session_stats ]
  | "trace", _ -> m, [ rpc "trace" ~tag:Trace ]
  | "agents", _ -> agents_command m cmd.rest
  | "jobs", [ "kill"; id ] -> kill_job m id
  | "jobs", "kill" :: _ -> error m "usage: /jobs kill <id>", []
  | "jobs", [] -> m, [ rpc "list_jobs" ~tag:Jobs_picker ]
  | "queue", _ -> queue_picker m
  | "jobs", [ id ] -> job_output m id
  | "host", [] -> hosts_picker m
  | "host", _ -> switch_host m cmd.rest
  | "sessions", _ | "switch", [] ->
    m, [ rpc "list_sessions" ~tag:Sessions_picker ]
  | "delete", args -> m, [ rpc "list_sessions" ~tag:(Sessions_to_delete args) ]
  | "delete-archived", _ -> m, [ rpc "list_sessions" ~tag:Archived_to_delete ]
  | (("archive" | "unarchive") as verb), _ ->
    archive_command m ~archived:(String.equal verb "archive") cmd.rest
  | (("pin" | "unpin") as verb), _ ->
    pin_command m ~pinned:(String.equal verb "pin") cmd.rest
  | "switch", _ ->
    ( m
    , [ rpc
          "switch_session"
          ~params:[ "path", str cmd.rest ]
          ~tag:
            (Retry_in_editor
               { command = "/switch " ^ cmd.rest
               ; hint = "/sessions lists them, or Tab after /switch completes"
               ; then_ = Reload_messages
               })
      ] )
  | "cd", [] ->
    ( { m with
        mode = Text_prompt { question = "Change directory to"; action = Cd }
      ; editor = Editor.clear m.editor
      }
    , [] )
  | "cd", _ ->
    ( m
    , [ call
          (Change_dir { target = Cwd; path = cmd.rest; if_missing = Ask })
          ~tag:
            (Retry_in_editor
               { command = "/cd " ^ cmd.rest
               ; hint = "Tab after /cd completes directories"
               ; then_ = Dir_changed Cwd
               })
      ] )
  | "mkdir", [] ->
    ( { m with
        mode =
          Text_prompt
            { question = "Create and change to directory"; action = Mkdir }
      ; editor = Editor.clear m.editor
      }
    , [] )
  | "mkdir", _ ->
    ( m
    , [ call
          (Change_dir { target = Cwd; path = cmd.rest; if_missing = Create })
          ~tag:
            (Retry_in_editor
               { command = "/mkdir " ^ cmd.rest
               ; hint = ""
               ; then_ = Dir_changed Cwd
               })
      ] )
  | "fork", _ -> m, [ rpc "get_entries" ~tag:Entries_for_fork ]
  | "rewind", _ -> m, [ rpc "get_entries" ~tag:Entries_for_rewind ]
  | "tree", _ ->
    ( m
    , [ rpc
          "get_entries"
          ~params:[ "all", P.Json.bool true ]
          ~tag:Entries_for_tree
      ] )
  | "clone", _ ->
    m, [ rpc "clone" ~tag:(Reload_messages_notice "cloned session") ]
  | "export", [] ->
    ( { m with
        mode = Text_prompt { question = "Export to"; action = Export_path }
      ; editor = Editor.clear m.editor
      }
    , [] )
  | "export", _ -> m, [ export_command cmd.rest ]
  | "import", [] ->
    ( { m with
        mode = Text_prompt { question = "Import from"; action = Import_path }
      ; editor = Editor.clear m.editor
      }
    , [] )
  | "import", _ ->
    m, [ rpc "import" ~params:[ "path", str cmd.rest ] ~tag:Reload_messages ]
  | "abort", _ -> m, [ rpc "abort" ]
  | "skills", _ -> open_skills m
  | "snippet", _ ->
    snippet_action
      m
      (Snippet_command.run
         ~snippets:(snippets m)
         ~last_prompt:(last_prompt m)
         cmd.rest)
  | "worktree", _ -> worktree_command m cmd.rest
  | "memory", args -> memory_command m args
  | "instructions", args -> instructions_command m args
  | "user-info", _ -> user_info_command m cmd
  | "remind", _ ->
    remind_action
      m
      ~command:(String.strip ("/remind " ^ cmd.rest))
      (Remind_command.run ~reminders:(reminders m) cmd.rest)
  | "mcp", _ ->
    (match Mcp_command.parse cmd.rest with
     | List -> m, [ call Get_mcp_settings ~tag:Mcp_settings_for_picker ]
     | Reconnect ->
       ( notice m "reconnecting MCP servers…"
       , [ call (List_mcp { reconnect = true }) ~tag:Mcp_reconnected ] )
     | Sign_in name ->
       ( notice m (sprintf "starting the sign-in to %s…" name)
       , [ call (List_mcp { reconnect = false }) ~tag:(Mcp_sign_in_lookup name)
         ] )
     | Sign_out name ->
       ( notice m (sprintf "signing out of %s…" name)
       , [ call (List_mcp { reconnect = false }) ~tag:(Mcp_sign_out_lookup name)
         ] )
     | Change { request; done_ } ->
       ( { m with mode = Editing }
       , [ call
             request
             ~tag:
               (Retry_in_editor
                  { command = "/mcp " ^ cmd.rest
                  ; hint = ""
                  ; then_ = Notice_on_success done_
                  })
         ] )
     | Error e -> error (restore_command m ("/mcp " ^ cmd.rest)) e, [])
  | "btw", [] -> error m "usage: /btw <question>", []
  | "btw", _ -> start_btw m cmd.rest
  | "retry-backend-connection", _ -> retry_backend_connection m
  | "state", _ ->
    let text =
      Option.value_map m.state ~default:"not connected" ~f:(fun s ->
        Sexp.to_string_hum (P.State.sexp_of_t s))
    in
    output m ~title:"State" (Content.lines ~style:(Style.fg Gray) text), []
  | "clear", _ ->
    follow { m with transcript = Transcript.clear m.transcript }, []
  | "connect", _ -> connect m cmd.rest
  | "signin", args -> sign_in m args
  | "signout", _ -> sign_out m
  | "adapters", _ -> adapters_command m cmd.rest
  | "nix-gc", _ when m.superuser -> nix_gc_command m cmd.rest
  | "setusr", [] -> m, [ rpc "list_users" ~tag:Users_list ]
  | "setusr", [ user ] ->
    m, [ rpc "set_user" ~params:[ "user", str user ] ~tag:User_switched ]
  | "setusr", _ -> error m "usage: /setusr [user]", []
  | "quit", _ | "exit", _ -> { m with quitting = true }, [ Quit ]
  | name, _ ->
    ( unknown_command m name ~retry:(fun name ->
        String.strip (sprintf "/%s %s" name cmd.rest))
    , [] )
;;

(* The feature a slash command needs of the session's engine: checked before
   any picker opens, so a refusal comes first. *)
let command_feature (cmd : Commands.Parsed.t)
  : P.Session_engine.Feature.t option
  =
  match cmd.name, cmd.args with
  | ("fork" | "clone"), _ -> Some Fork
  | "rewind", _ -> Some Rewind
  | ("trim" | "untrim"), _ | "delete", ([] | [ "undo" ]) -> Some Context_edit
  | "compact", _ -> Some Compact
  | "downsize-images", _ -> Some Downsize_images
  | "btw", _ :: _ -> Some Btw
  | "plan", ([] | "on" :: _) -> Some Plan_mode
  | _ -> None
;;

let engine_refuses m (cmd : Commands.Parsed.t) =
  match m.state, command_feature cmd with
  | Some (s : P.State.t), Some feature
    when not (P.Session_engine.supports s.engine feature) ->
    Some (P.Session_engine.refusal s.engine feature)
  | _ -> None
;;

let run_command m (cmd : Commands.Parsed.t) =
  match engine_refuses m cmd with
  | Some why -> error m why, []
  | None -> run_command_unchecked m cmd
;;

(* ---- editing mode ----------------------------------------------------- *)

let attachments m text =
  String.split text ~on:'\n'
  |> List.concat_map ~f:(String.split ~on:' ')
  |> List.filter_map ~f:(fun token ->
    match String.chop_prefix token ~prefix:"@" with
    | Some path when (not (String.is_empty path)) && Set.mem m.known_paths path
      -> Some path
    | _ -> None)
  |> List.dedup_and_sort ~compare:String.compare
;;

let user_params m text =
  let text, pasted = Pasted_text.resolve text (Editor.pasted m.editor) in
  let attachments = attachments m text in
  Pasted_text.params ~backend_takes:m.pasted_text ~text pasted
  @
  if List.is_empty attachments
  then []
  else
    [ "attachments", `Array (List.map attachments ~f:(fun p -> P.Json.str p)) ]
;;

let shell_command m text =
  if String.is_prefix text ~prefix:"!&"
  then (
    let command = String.drop_prefix text 2 |> String.strip in
    if String.is_empty command
    then error m "usage: !&command (runs it as a background job)", []
    else
      ( m
      , [ rpc
            "shell"
            ~params:[ "command", str command; "background", P.Json.bool true ]
            ~tag:Job_started
        ] ))
  else if Model.running m
  then
    ( warn
        { m with editor = Editor.set_text m.editor text }
        (sprintf
           "%s waits for the turn to end (kept in the editor); !&%s runs it in \
            the background now"
           text
           (String.lstrip (String.lstrip ~drop:(Char.equal '!') text)))
    , [] )
  else (
    let add_to_context = not (String.is_prefix text ~prefix:"!!") in
    let command =
      String.drop_prefix text (if add_to_context then 1 else 2) |> String.strip
    in
    if String.is_empty command
    then error m "usage: !command (!! for without context)", []
    else
      ( m
      , [ rpc
            "shell"
            ~params:
              [ "command", str command
              ; "add_to_context", P.Json.bool add_to_context
              ]
        ] ))
;;

(* [/skill:NAME ARGS] is a prompt that the backend expands; a failure (an
   unknown name) puts the text back. *)
let skill_invocation text =
  match Commands.parse text with
  | Some { name; _ } -> String.is_prefix name ~prefix:"skill:"
  | None -> false
;;

let prompt_tag text : Reply_tag.t =
  if skill_invocation text then Skill_prompt text else Show_error
;;

(* Shown at once; the backend's [queue_update] replaces it. *)
let shown_queued m (kind : Queued_message.Kind.t) text =
  let index =
    List.count m.queued_messages ~f:(fun q ->
      Queued_message.Kind.equal q.kind kind)
  in
  m.queued_messages @ [ { Queued_message.kind; index; text } ]
;;

let no_host_question reason =
  reason ^ ". Send it as a chat (chat mode: no tool host)? (y/n: keep it)"
;;

(* Why a message cannot run now, outside chat mode: no tool host. *)
let needs_host m =
  match m.state with
  | Some (s : P.State.t) when not s.chat_mode -> s.no_host
  | Some _ | None -> None
;;

let send_prompt m text =
  let m, cmds =
    if String.is_prefix text ~prefix:"!"
    then shell_command m text
    else if Model.running m
    then
      ( { m with queued_messages = shown_queued m Steer text }
      , [ rpc "steer" ~params:(user_params m text) ~tag:(prompt_tag text) ] )
    else
      ( prune_agents m
      , [ rpc "prompt" ~params:(user_params m text) ~tag:(prompt_tag text) ] )
  in
  m, cmds @ [ Command.Append_history text; push_history text ]
;;

let submit ?(kind = Queued_message.Kind.Steer) m =
  let text, editor = Editor.submit m.editor in
  let m = follow { m with editor; autocomplete = None } in
  if String.is_empty (String.strip text)
  then m, []
  else (
    match Commands.parse text, focused_agent m with
    | None, None
      when (not (String.is_prefix text ~prefix:"!"))
           && (not (Model.running m))
           && Option.is_some (needs_host m) ->
      (* Kept in the editor: Esc leaves it there. *)
      ( { m with
          editor = Editor.set_text m.editor text
        ; mode =
            Confirm
              { question = no_host_question (Option.value_exn (needs_host m))
              ; action = Chat_without_host text
              }
        }
      , [] )
    | Some { name = "skill:"; _ }, _ -> open_skills m
    | Some { name; _ }, _ when String.is_prefix name ~prefix:"skill:" ->
      send_prompt m (String.strip text)
    | Some cmd, _ -> run_command m cmd
    | None, Some a when not (String.is_prefix text ~prefix:"!") ->
      message_agent
        m
        a
        kind
        text
        ~retry:text
        ~finished_hint:"tell the main agent instead (Esc goes back to it)"
        ~ack:false
    | None, _ -> send_prompt m text)
;;

let queue_follow_up m =
  if Option.is_some (focused_agent m)
  then submit ~kind:Follow_up m
  else if not (Model.running m)
  then submit m
  else (
    let text, editor = Editor.submit m.editor in
    if String.is_empty (String.strip text)
    then m, []
    else (
      let m = follow { m with editor; autocomplete = None } in
      let m = { m with queued_messages = shown_queued m Follow_up text } in
      ( m
      , [ rpc "follow_up" ~params:(user_params m text) ~tag:(prompt_tag text)
        ; Command.Append_history text
        ; push_history text
        ] )))
;;

let last_assistant_text m =
  Transcript.items (unfiltered_transcript m)
  |> List.rev
  |> List.find_map ~f:(function
    | Transcript.Item.Assistant { text; _ } -> Some text
    | _ -> None)
;;

let copy_last m =
  match last_assistant_text m with
  | Some text when not (String.is_empty (String.strip text)) ->
    ( notice m (sprintf "copied %d chars" (String.length text))
    , [ Command.Copy_to_clipboard text ] )
  | _ -> notice m "nothing to copy", []
;;

let current_line m =
  let pos = Editor.position m.editor in
  let line =
    Option.value (List.nth (Editor.lines m.editor) pos.line) ~default:""
  in
  let before =
    String.concat (List.take (List.map (Text_width.uchars line) ~f:fst) pos.col)
  in
  line, String.length before
;;

(* Path and directory completions come from the backend (from the tool host, so
   they reflect the machine tools run on); the same prefix is not asked for
   twice. *)
let fetch_autocomplete m ac =
  match Autocomplete.source ac with
  | (Autocomplete.Source.Path | Directory _) as source ->
    let same =
      match m.autocomplete with
      | Some prev ->
        Autocomplete.Source.equal (Autocomplete.source prev) source
        && String.equal (Autocomplete.prefix prev) (Autocomplete.prefix ac)
      | None -> false
    in
    if same
    then m, []
    else (
      let prefix = Autocomplete.prefix ac in
      let request =
        match source with
        | Directory { host } ->
          rpc
            "list_dirs"
            ~params:
              (("prefix", `String prefix)
               :: Option.value_map host ~default:[] ~f:(fun h ->
                 [ "host", `String h ]))
            ~tag:(Dirs_for_autocomplete prefix)
        | _ ->
          rpc
            "list_paths"
            ~params:[ "prefix", `String prefix ]
            ~tag:(Paths_for_autocomplete prefix)
      in
      { m with autocomplete = Some ac }, [ request ])
  | Autocomplete.Source.Skill ->
    let key = Location_cache.key m.state in
    (match Location_cache.request m.skills ~key with
     | None -> { m with autocomplete = Some ac }, []
     | Some skills ->
       ( { m with autocomplete = Some ac; skills }
       , [ call List_skills ~tag:(Skills_for_autocomplete key) ] ))
  | Autocomplete.Source.Argument
      { argument = Some ((Worktree | Review) as kind); _ } ->
    let key = worktree_key m in
    let m, worktrees =
      match Location_cache.request m.worktrees ~key with
      | None -> m, []
      | Some worktrees ->
        ( { m with worktrees }
        , [ call
              (List_worktrees { cwd = None })
              ~tag:(Worktrees_for_autocomplete key)
          ] )
    in
    let m, refs =
      match kind, Location_cache.request m.refs ~key with
      | Review, Some refs ->
        { m with refs }, [ rpc "git_refs" ~tag:(Refs_for_autocomplete key) ]
      | _ -> m, []
    in
    { m with autocomplete = Some ac }, worktrees @ refs
  | Autocomplete.Source.Argument spec
    when match spec.argument with
         | Some (Commands.Argument.Sessions | Delete) ->
           Option.is_none m.sessions
         | _ -> false ->
    ( { m with autocomplete = Some ac }
    , [ rpc "list_sessions" ~tag:Sessions_cache ] )
  | _ -> { m with autocomplete = Some ac }, []
;;

(* [default_cwd] is a directory on the backend's host, unless the backend runs
   no tools ([-no-backend-host]): then it is used on whichever host runs them. *)
let default_dir_host m =
  Option.bind m.state ~f:(fun (s : P.State.t) ->
    Option.some_if
      (List.exists s.hosts ~f:(fun h -> String.equal h.id P.Host.backend_id))
      P.Host.backend_id)
;;

let refresh_command_autocomplete m =
  let line, col = current_line m in
  let line_index = (Editor.position m.editor).line in
  match
    Autocomplete.compute
      ~superuser:m.superuser
      ~line
      ~col
      ~line_index
      ~models:m.models
      ~auth:m.auth
      ~forge:m.forge
      ~sessions:m.sessions
      ~skills:(Location_cache.find m.skills ~key:(Location_cache.key m.state))
      ~snippets:(Option.value (snippets m) ~default:[])
      ~reminders:(Option.value (reminders m) ~default:[])
      ~agents:m.agents
      ~worktrees:
        (Option.map
           (Location_cache.find m.worktrees ~key:(worktree_key m))
           ~f:(fun (l : P.Worktree.Listing.t) -> l.worktrees))
      ~refs:
        (Option.value
           (Location_cache.find m.refs ~key:(worktree_key m))
           ~default:P.Git_diff.Refs.empty)
      ~logged_in:(logged_in m)
      ~default_dir_host:(default_dir_host m)
      ~server:m.server
      ~engines:m.deployed
      ~model:(Option.map m.state ~f:(fun s -> s.model))
  with
  | None -> { m with autocomplete = None }, []
  | Some ac -> fetch_autocomplete m ac
;;

(* A dialog's text (a directory prompt prefilled with [/work], say) is not a
   command line: its completion, if any, is its own. *)
let refresh_autocomplete m =
  if Mode.is_dialog m.mode then m, [] else refresh_command_autocomplete m
;;

(* The directory prompts complete on the host the answer is for. *)
let refresh_directory_autocomplete m ~host =
  let text = Editor.text m.editor in
  match host with
  | None -> { m with autocomplete = None }, []
  | Some host -> fetch_autocomplete m (Autocomplete.directory ~host ~text)
;;

let path_complete m =
  let pos = Editor.position m.editor in
  let line =
    Option.value (List.nth (Editor.lines m.editor) pos.line) ~default:""
  in
  let start = Editor.word_start m.editor in
  let word =
    let pieces = List.map (Text_width.uchars line) ~f:fst in
    String.concat (List.take (List.drop pieces start.col) (pos.col - start.col))
  in
  let editor =
    if String.is_prefix word ~prefix:"@"
    then m.editor
    else Editor.insert (Editor.goto m.editor start) "@"
  in
  refresh_autocomplete { m with editor }
;;

let accept_autocomplete m ~submit_now =
  match m.autocomplete with
  | None -> None
  | Some ac ->
    (match Autocomplete.selected_item ac with
     | None -> None
     | Some item ->
       let editor =
         match Autocomplete.source ac with
         | Snippet ->
           (match
              P.Snippet.find (Option.value (snippets m) ~default:[]) item.id
            with
            | Some snippet -> Autocomplete.insert_snippet ac m.editor snippet
            | None -> m.editor)
         | _ ->
           Editor.set_text
             m.editor
             (Autocomplete.accept ac ~editor_text:(Editor.text m.editor))
       in
       let m = { m with editor; autocomplete = None } in
       let m, cmds =
         match Autocomplete.source ac, submit_now with
         | Autocomplete.Source.Snippet, _ -> m, []
         | Autocomplete.Source.Command, true ->
           (match Commands.find ~superuser:m.superuser item.id with
            (* [/review] and [/agents] alone are the common case, and [/new]
               and [/engine] alone open their picker: they run at once. *)
            | Some { argument = Some (Review | Agents | Engine | Adapter); _ }
              -> submit m
            | Some spec when Option.is_some spec.argument ->
              refresh_autocomplete m
            | _ -> submit m)
         | Autocomplete.Source.Command, false
           when String.is_suffix item.id ~suffix:":" -> refresh_autocomplete m
         | Autocomplete.Source.Command, false -> m, []
         | (Autocomplete.Source.Argument _ | Path | Directory _ | Skill), true
           -> submit m
         | (Autocomplete.Source.Argument _ | Path | Directory _ | Skill), false
           -> m, []
       in
       Some (m, cmds))
;;

(* Denies pending tool confirmations and aborts the running turn. *)
let abort m =
  let denies =
    List.map m.pending_confirms ~f:(fun c ->
      rpc
        "tool_confirm_respond"
        ~params:(Confirm_prompt.params c Deny ~reason:None)
        ~tag:Ignore)
  in
  (* The backend withdraws the questions as the run stops. *)
  ( { m with pending_confirms = []; pending_questions = [] }
  , denies @ [ rpc "abort" ~tag:Abort_done ] )
;;

(* Ctrl+C: clear the editor; else abort the running turn; else quit on the
   second press. *)
let interrupt m =
  if Model.backend_gone m || m.pending_quit
  then { m with quitting = true }, [ Command.Quit ]
  else if not (Editor.is_empty m.editor)
  then { m with editor = Editor.clear m.editor; pending_quit = false }, []
  else if Model.running m
  then (
    let m, cmds = abort { m with pending_quit = true } in
    warn m "aborting; Ctrl+C again quits", cmds)
  else { m with pending_quit = true }, []
;;

let page_size m = Int.max 1 (m.height / 2)

(* Ten rows, fewer when the transcript area is short: the title and the
   filter take two. *)
let picker_rows m = Int.max 1 (Int.min 10 ((layout m).main_rows - 2))
let wheel_lines = 3

let scroll_up m ~lines =
  match m.viewport with
  | Viewport.Follow ->
    { m with
      viewport =
        Viewport.anchored
          (Int.max 0 (transcript_line_count m - transcript_rows m - lines))
    }
  | Viewport.Anchored a ->
    { m with
      viewport = Viewport.Anchored { a with top = Int.max 0 (a.top - lines) }
    }
;;

let scroll_down m ~lines =
  match m.viewport with
  | Viewport.Follow -> m
  | Viewport.Anchored a ->
    let top = a.top + lines in
    if top + transcript_rows m >= transcript_line_count m
    then follow m
    else { m with viewport = Viewport.Anchored { a with top } }
;;

let focused_lines m =
  Transcript.render_all
    ~sessions:m.known_sessions
    (focused_transcript m)
    ~width:(transcript_width m)
    ~verbosity:m.verbosity
;;

let matches_of (lines : Content.t) query =
  if String.is_empty query
  then []
  else (
    let needle = String.lowercase query in
    List.filter_mapi lines ~f:(fun i line ->
      Option.some_if
        (String.is_substring
           ~substring:needle
           (String.lowercase (Content.Line.to_plain line)))
        i))
;;

let search_top_for m line = Int.max 0 (line - (transcript_rows m / 2))

let search_view m matches current =
  match List.nth matches current with
  | None -> m
  | Some line -> { m with viewport = Viewport.anchored (search_top_for m line) }
;;

let open_search m =
  { m with
    mode = Search { query = ""; matches = []; current = 0 }
  ; autocomplete = None
  }
;;

let search m (intent : Intent.t) =
  match m.mode with
  | Search { query; matches; current } ->
    let recompute q =
      let matches = matches_of (focused_lines m) q in
      let m = { m with mode = Search { query = q; matches; current = 0 } } in
      if List.is_empty matches then m else search_view m matches 0
    in
    let move step =
      if List.is_empty matches
      then m, []
      else (
        let count = List.length matches in
        let current = (((current + step) mod count) + count) mod count in
        let m = { m with mode = Search { query; matches; current } } in
        search_view m matches current, [])
    in
    (match intent with
     | Cancel | Interrupt -> { m with mode = Editing }, []
     | Force_quit -> { m with quitting = true }, [ Command.Quit ]
     | Down | Submit -> move 1
     | Up -> move (-1)
     | Insert s -> recompute (query ^ s), []
     | Backspace ->
       let drop_last_char s =
         let rec back i =
           if i > 0 && Char.to_int s.[i] land 0xC0 = 0x80
           then back (i - 1)
           else i
         in
         if String.is_empty s
         then s
         else String.prefix s (back (String.length s - 1))
       in
       recompute (drop_last_char query), []
     | _ -> m, [])
  | _ -> m, []
;;

let current_top m =
  match m.viewport with
  | Viewport.Follow -> Int.max 0 (transcript_line_count m - transcript_rows m)
  | Viewport.Anchored { top; _ } -> top
;;

let jump_user_message m ~direction =
  let lines =
    Transcript.user_message_lines
      ~filter:m.transcript_filter
      ~sessions:m.known_sessions
      (unfiltered_transcript m)
      ~width:(transcript_width m)
      ~verbosity:m.verbosity
  in
  let top = current_top m in
  match direction with
  | `Prev ->
    (match List.last (List.filter lines ~f:(fun line -> line < top)) with
     | Some line -> { m with viewport = Viewport.anchored line }, []
     | None -> warn m "no earlier message", [])
  | `Next ->
    (match List.find lines ~f:(fun line -> line > top) with
     | Some line -> { m with viewport = Viewport.anchored line }, []
     | None -> follow m, [])
;;

let editing_intent m (intent : Intent.t) =
  let ed f = { m with editor = f m.editor }, [] in
  match intent with
  | Insert s -> ed (fun e -> Editor.insert e s)
  | Paste s ->
    (match
       Option.bind
         (Option.some_if (Pasted_text.is_long s) s)
         ~f:Pasted_text.too_large
     with
     | Some error -> notice m error, []
     | None -> ed (fun e -> Editor.insert_paste e s))
  | Submit -> submit m
  | Submit_as_typed -> submit { m with autocomplete = None }
  | Newline -> ed Editor.newline
  | Backspace -> ed Editor.backspace
  | Delete -> ed Editor.delete
  | Left -> ed Editor.left
  | Right -> ed Editor.right
  | Word_left -> ed Editor.word_left
  | Word_right -> ed Editor.word_right
  | Delete_word_forward -> ed Editor.delete_word_forward
  | Yank -> ed Editor.yank
  | Yank_pop -> ed Editor.yank_pop
  | Undo -> ed Editor.undo
  | Home ->
    (match m.mode, Editor.is_empty m.editor with
     | Editing, true -> { m with viewport = Viewport.anchored 0 }, []
     | _ -> ed Editor.home)
  | End ->
    (match m.mode, Editor.is_empty m.editor with
     | Editing, true -> follow m, []
     | _ -> ed Editor.end_)
  | Up ->
    ed (fun e ->
      match Editor.up e with
      | Some e -> e
      | None -> Option.value (Editor.history_prev e) ~default:e)
  | Down ->
    ed (fun e ->
      match Editor.down e with
      | Some e -> e
      | None -> Option.value (Editor.history_next e) ~default:e)
  | Page_up -> scroll_up m ~lines:(page_size m), []
  | Page_down -> scroll_down m ~lines:(page_size m), []
  | Scroll_up -> scroll_up m ~lines:wheel_lines, []
  | Scroll_down -> scroll_down m ~lines:wheel_lines, []
  | Complete -> m, []
  | Cancel ->
    (match m.focus with
     | `Agent _ -> set_focus m `Main, []
     | `Main ->
       if Model.running m
       then abort m
       else (
         match m.viewport with
         | Viewport.Anchored _ -> follow m, []
         | Viewport.Follow -> { m with notice = None }, []))
  | Interrupt -> interrupt m
  | Force_quit -> { m with quitting = true }, [ Quit ]
  | Kill_to_end -> ed Editor.kill_to_end
  | Kill_to_start -> ed Editor.kill_to_start
  | Kill_word -> ed Editor.kill_word
  | Cycle_verbosity -> set_verbosity m (Verbosity.next m.verbosity), []
  | Next_model -> cycle_model m ~step:1
  | Prev_model -> cycle_model m ~step:(-1)
  | Next_thinking -> cycle_thinking m
  | Cycle_mode -> cycle_mode m
  | Next_agent -> cycle_focus m, []
  | Focus_agent n -> focus_agent m n, []
  | Queue_follow_up -> queue_follow_up m
  | Dequeue ->
    (match m.focus with
     | `Main -> m, [ rpc "dequeue" ~tag:Dequeued ]
     | `Agent agent_id ->
       ( m
       , [ rpc
             "dequeue_agent"
             ~params:[ "agent_id", str agent_id ]
             ~tag:Dequeued
         ] ))
  | Copy_last -> copy_last m
  | Suspend -> m, [ Command.Suspend ]
  | Path_complete -> path_complete m
  | Edit_externally -> m, [ Command.Edit_externally (Editor.text m.editor) ]
  | Model_picker ->
    if List.is_empty m.models
    then m, [ rpc "list_models" ~tag:(Models_for_picker "") ]
    else model_picker m ~query:"", []
  | Snippet_picker -> snippet_action m (Snippet_command.pick (snippets m))
  | Picker_toggle_filter -> m, []
  | Search -> open_search m, []
  | Prev_user_message -> jump_user_message m ~direction:`Prev
  | Next_user_message -> jump_user_message m ~direction:`Next
  | Toggle_archived
  | Toggle_pinned
  | Toggle_sidebar
  | Review_highlighted
  | Jump_to_bottom -> m, []
;;

(* Autocomplete is a sub-state of editing: while it is open it owns a few keys,
   everything else edits the buffer and then recomputes the completion. *)
let rec editing m (intent : Intent.t) =
  match intent with
  | Suspend when Editor.can_undo_token m.editor -> editing m Undo
  | Yank when Editor.can_redo_token m.editor ->
    refresh_autocomplete { m with editor = Editor.redo_token m.editor }
  | Cancel when Option.is_some m.commit_draft && Option.is_none m.autocomplete
    -> stop_commit_draft m
  | Cancel when Option.is_some m.btw -> dismiss_btw m
  | Next_agent -> cycle_focus m, []
  | Focus_agent n -> focus_agent m n, []
  | Search -> open_search m, []
  | _ ->
    (match m.autocomplete with
     | Some _ ->
       (match intent with
        | Complete ->
          Option.value (accept_autocomplete m ~submit_now:false) ~default:(m, [])
        | Submit ->
          (match m.autocomplete with
           | Some ac when not (Autocomplete.accepts_on_enter ac) ->
             submit { m with autocomplete = None }
           | _ ->
             Option.value
               (accept_autocomplete m ~submit_now:true)
               ~default:(submit m))
        | Submit_as_typed -> submit { m with autocomplete = None }
        | Up ->
          ( { m with
              autocomplete = Option.map m.autocomplete ~f:Autocomplete.up
            }
          , [] )
        | Down ->
          ( { m with
              autocomplete = Option.map m.autocomplete ~f:Autocomplete.down
            }
          , [] )
        | Cancel -> { m with autocomplete = None }, []
        | Insert _
        | Paste _
        | Newline
        | Backspace
        | Delete
        | Left
        | Right
        | Word_left
        | Word_right
        | Delete_word_forward
        | Home
        | End
        | Page_up
        | Page_down
        | Scroll_up
        | Scroll_down
        | Interrupt
        | Force_quit
        | Kill_to_end
        | Kill_to_start
        | Kill_word
        | Yank
        | Yank_pop
        | Undo
        | Cycle_verbosity
        | Next_model
        | Prev_model
        | Next_thinking
        | Cycle_mode
        | Next_agent
        | Focus_agent _
        | Queue_follow_up
        | Dequeue
        | Copy_last
        | Suspend
        | Path_complete
        | Edit_externally
        | Model_picker
        | Snippet_picker
        | Picker_toggle_filter
        | Prev_user_message
        | Next_user_message
        | Toggle_archived
        | Toggle_pinned
        | Review_highlighted
        | Toggle_sidebar
        | Jump_to_bottom
        | Search ->
          let m, cmds = editing_intent m intent in
          let m, more = refresh_autocomplete m in
          m, cmds @ more)
     | None ->
       (match intent with
        | Complete when Editor.is_empty m.editor ->
          refresh_autocomplete { m with editor = Editor.insert m.editor "/" }
        | Complete -> refresh_autocomplete m
        | _ ->
          let m, cmds = editing_intent m intent in
          let m, more = refresh_autocomplete m in
          m, cmds @ more))
;;

(* ---- picker mode ------------------------------------------------------ *)

let picker_selected m (kind : Mode.Picker_kind.t) (item : Picker.Item.t) =
  let m = { m with mode = Editing } in
  match kind with
  | Models _ when String.is_prefix item.id ~prefix:"/" ->
    (* One of [harness_fixes]. *)
    (match Commands.parse item.id with
     | Some cmd -> run_command m cmd
     | None -> m, [])
  | Models _ -> m, [ set_model_keeping m item.id ]
  | Scoped_models | Transcript_filter -> m, []
  | Thinking -> m, [ rpc "set_thinking" ~params:[ "thinking", str item.id ] ]
  | Modes -> mode_by_name m item.id
  | Verbosity ->
    let verbosity =
      Option.value
        (List.find Verbosity.all ~f:(fun v ->
           String.equal (Verbosity.name v) item.id))
        ~default:Verbosity.Normal
    in
    set_verbosity m verbosity, []
  | Login ->
    (match
       ( Forge_accounts.login_of_item_id m.forge item.id
       , String.split item.id ~on:' ' )
     with
     | Some login, _ -> forge_login m login
     | None, [ provider; meth ] ->
       ( m
       , [ rpc "login" ~params:[ "provider", str provider; "method", str meth ]
         ] )
     | None, _ -> error m "bad login selection", [])
  | Logout ->
    (match Forge_accounts.logout_of_item_id item.id with
     | Some host -> forge_logout m host
     | None -> logout m item.id)
  | Pull_requests -> pr_command m item.id
  | Commands ->
    if Provider_logins.asks item.id
    then { m with editor = Editor.set_text m.editor item.id }, []
    else (
      match Commands.parse item.id with
      | Some cmd -> run_command m cmd
      | None -> m, [])
  | Sessions _ ->
    ( m
    , [ rpc
          "switch_session"
          ~params:[ "path", str item.id ]
          ~tag:Reload_messages
      ] )
  | Fork entries ->
    (match
       List.find entries ~f:(fun (entry : P.Entry.t) ->
         String.equal entry.id item.id)
     with
     | Some { kind = P.Entry.Kind.Message (P.Message.User user); _ } ->
       (* Its pasted texts come back as tokens, sent again with it. *)
       let editor, text =
         restore_pasted
           m.editor
           (Injected_note.typed user, Injected_note.pasted user)
       in
       ( { m with editor = Editor.set_text editor text }
       , [ rpc "fork" ~params:[ "at", str item.id ] ~tag:Reload_messages ] )
     | _ -> m, [])
  | Trim points ->
    (match
       List.find points ~f:(fun (p : P.Trim.Point.t) ->
         String.equal p.before item.id)
     with
     | Some p ->
       ( { m with
           mode =
             Confirm
               { question =
                   sprintf
                     "Trim %d message%s (%s) before %S? They leave the model's \
                      context; /trim undo brings them back (y/n)"
                     p.messages
                     (if p.messages = 1 then "" else "s")
                     (P.Trim.tokens_label p.tokens)
                     (first_line p.text)
               ; action = Trim p.before
               }
         }
       , [] )
     | None -> m, [])
  | Trim_after points ->
    (match
       List.find points ~f:(fun (p : P.Message_point.t) ->
         String.equal p.message item.id)
     with
     | Some ({ trim_after = Some { messages; tokens }; _ } as p) ->
       ( { m with
           mode =
             Confirm
               { question =
                   sprintf
                     "Trim %d message%s (%s) after %S? They leave the model's \
                      context; /trim undo brings them back (y/n)"
                     messages
                     (if messages = 1 then "" else "s")
                     (P.Trim.tokens_label tokens)
                     (first_line p.text)
               ; action = Trim_after p.message
               }
         }
       , [] )
     | Some _ | None -> m, [])
  | Delete_message _ ->
    ( notice m "deleting…"
    , [ call (Delete_message { message = item.id }) ~tag:(Deleted `Delete) ] )
  | Rewind entries ->
    (match
       List.find entries ~f:(fun (entry : P.Entry.t) ->
         String.equal entry.id item.id)
     with
     | Some { kind = P.Entry.Kind.Message message; _ } ->
       ( { m with
           mode =
             Confirm
               { question =
                   sprintf
                     "Rewind to %S? Later messages are abandoned (y/n)"
                     (message_first_line message)
               ; action = Rewind item.id
               }
         }
       , [] )
     | _ -> m, [])
  | Tree _ ->
    m, [ rpc "rewind" ~params:[ "to", str item.id ] ~tag:Reload_messages ]
  | Agents -> set_focus m (`Agent item.id), []
  | Jobs -> job_output m item.id
  | Queue -> unqueue m item.id ~edit:true
  | Hosts ->
    (match
       Option.bind m.state ~f:(fun s ->
         List.find s.hosts ~f:(fun h -> String.equal h.id item.id))
     with
     | Some host -> host_cwd_prompt m host, []
     | None -> error m (sprintf "unknown host %S" item.id), [])
  | Skills ->
    { m with editor = Editor.set_text m.editor ("/skill:" ^ item.id ^ " ") }, []
  | Snippets ->
    (match P.Snippet.find (Option.value (snippets m) ~default:[]) item.id with
     | Some snippet -> insert_snippet m snippet, []
     | None ->
       ( error
           m
           (sprintf "snippet %S is gone; /snippet lists the others" item.id)
       , [] ))
  | Reminders ->
    (match P.Reminder.find (Option.value (reminders m) ~default:[]) item.id with
     | Some r ->
       ( notice
           m
           (sprintf
              "%s (%s): %s · /remind rm %s removes it"
              r.name
              (P.Reminder.Trigger.describe r.trigger)
              r.text
              r.name)
       , [] )
     | None ->
       ( error
           m
           (sprintf "reminder %s is gone; /remind lists the others" item.id)
       , [] ))
  | Worktrees listing ->
    (match
       List.find listing.worktrees ~f:(fun w -> String.equal w.path item.id)
     with
     | Some w -> open_worktree m w ~new_session:false
     | None -> m, [])
  | Memory memory ->
    (match
       List.find memory.notes ~f:(fun (n : P.Memory.Note.t) ->
         String.equal n.id item.id)
     with
     | Some note ->
       ( notice
           m
           (sprintf
              "%s (saved %s): %s · Ctrl+D in /memory forgets it"
              (Option.value note.title ~default:note.id)
              (P.Memory.Note.date note)
              note.text)
       , [] )
     | None -> error m "that note is gone; /memory lists the others", [])
  | Custom_instructions ci ->
    (match
       List.find ci.notes ~f:(fun (n : P.Custom_instructions.Note.t) ->
         String.equal n.id item.id)
     with
     | Some note ->
       ( notice
           m
           (sprintf
              "%s%s: %s · Ctrl+D in /instructions removes it"
              note.id
              (Option.value_map note.title ~default:"" ~f:(sprintf " (%s)"))
              note.text)
       , [] )
     | None -> error m "that one is gone; /instructions lists the others", [])
  | Mcp list -> mcp_selected m list item.id
  | Engines { switch } -> engine_chosen m ~switch item.id
  | Auth_select id ->
    ( { m with mode = Editing }
    , [ rpc "auth_respond" ~params:[ "id", str id; "value", str item.id ] ] )
  | Adapter_login adapter ->
    ( notice m "changing the login…"
    , [ call
          (Set_adapter_login
             { adapter
             ; login =
                 (if String.equal item.id "own" then None else Some item.id)
             })
          ~tag:(Adapter_login_set adapter)
      ] )
;;

let save_scoped_models m picker =
  let checked = Picker.checked picker in
  let scoped_models =
    List.filter_map m.models ~f:(fun (model : P.Model.t) ->
      Option.some_if (Set.mem checked model.key) model.key)
  in
  ( { m with mode = Editing }
  , [ set_config
        ~tag:Config_saved
        [ "scoped_models", `Array (List.map scoped_models ~f:str) ]
    ] )
;;

(* ---- sessions picker --------------------------------------------------- *)

let confirm_delete m ~back selection (sessions : P.Session_summary.t list) =
  let current = current_session m in
  match Session_selection.deletable sessions ~current with
  | Error e -> error m e, []
  | Ok [] -> m, []
  | Ok sessions ->
    let switch_to =
      Session_selection.moving_to selection ~deleting:sessions ~current
    in
    ( { m with
        mode =
          Confirm
            { question =
                Session_selection.delete_question
                  ?moving:switch_to
                  selection
                  sessions
            ; action =
                Delete_sessions
                  { paths =
                      List.map sessions ~f:(fun (s : P.Session_summary.t) ->
                        s.path)
                  ; switch_to
                  ; back
                  }
            }
      }
    , [] )
;;

let confirm_delete_archived m ~back selection =
  let current = current_session m in
  match Session_selection.delete_archived_question selection ~current with
  | None -> notice m "no archived sessions to delete", []
  | Some question ->
    let archived = Session_selection.archived_to_delete selection ~current in
    let paths =
      List.map archived ~f:(fun (s : P.Session_summary.t) -> s.path)
    in
    let switch_to =
      Session_selection.moving_to selection ~deleting:archived ~current
    in
    ( { m with
        mode =
          Confirm
            { question; action = Delete_sessions { paths; switch_to; back } }
      }
    , [] )
;;

(* The row that takes the highlighted one's place when it moves to the other
   section. *)
let neighbour picker =
  let visible = Picker.visible picker in
  let index = Picker.selected picker in
  Option.map
    (Option.first_some
       (List.nth visible (index + 1))
       (List.nth visible (index - 1)))
    ~f:(fun (item : Picker.Item.t) -> item.id)
;;

let toggle_archived m selection picker =
  match
    Option.bind (Picker.selected_item picker) ~f:(fun item ->
      Session_selection.find selection item.id)
  with
  | None -> m, []
  | Some session when session.running && not session.archived ->
    ( error
        m
        (sprintf
           "%s is running: wait for it, or switch to it and /abort, before \
            archiving"
           (Session_selection.describe session))
    , [] )
  | Some session ->
    let archived = not session.archived in
    let selection =
      Session_selection.set_archived selection ~path:session.path ~archived
    in
    let picker =
      Session_selection.picker
        ~previous:picker
        ?select:(neighbour picker)
        selection
        ~current:(current_session m)
    in
    ( { m with mode = Picker { kind = Sessions selection; picker } }
    , [ call
          (Set_archived { path = session.path; archived })
          ~tag:
            (Archive_done
               { name = Session_selection.describe session; archived })
      ] )
;;

let toggle_pinned m selection picker =
  match
    Option.bind (Picker.selected_item picker) ~f:(fun item ->
      Session_selection.find selection item.id)
  with
  | None -> m, []
  | Some { pinned = None; _ } -> error m cannot_pin, []
  | Some ({ pinned = Some was; _ } as session) ->
    let pinned = not (was && not session.archived) in
    let selection =
      Session_selection.set_pinned selection ~path:session.path ~pinned
    in
    let picker =
      Session_selection.picker
        ~previous:picker
        ~select:session.path
        selection
        ~current:(current_session m)
    in
    ( { m with mode = Picker { kind = Sessions selection; picker } }
    , [ call
          (Set_pinned { path = session.path; pinned })
          ~tag:(Pin_done { name = Session_selection.describe session; pinned })
      ] )
;;

(* Applies [f] to the sessions picker, open or waiting behind a confirmation. *)
let map_sessions_picker m ~f =
  let current = current_session m in
  let update selection picker =
    let selection = f selection in
    ( Mode.Picker_kind.Sessions selection
    , Session_selection.picker ~previous:picker selection ~current )
  in
  match m.mode with
  | Picker { kind = Sessions selection; picker } ->
    let kind, picker = update selection picker in
    { m with mode = Picker { kind; picker } }
  | Confirm
      { question
      ; action =
          Delete_sessions
            { paths
            ; switch_to
            ; back = Some { kind = Sessions selection; picker }
            }
      } ->
    let kind, picker = update selection picker in
    let back = Some { Mode.Open_picker.kind; picker } in
    { m with
      mode =
        Confirm
          { question; action = Delete_sessions { paths; switch_to; back } }
    }
  | _ -> m
;;

let sessions_picker_shown m =
  match m.mode with
  | Picker { kind = Sessions _; _ }
  | Confirm
      { action = Delete_sessions { back = Some { kind = Sessions _; _ }; _ }
      ; _
      } -> true
  | _ -> false
;;

(* What the open sessions picker lists. *)
let picker_sessions m =
  match m.mode with
  | Picker { kind = Sessions selection; _ }
  | Confirm
      { action =
          Delete_sessions { back = Some { kind = Sessions selection; _ }; _ }
      ; _
      } -> Some selection.Session_selection.sessions
  | _ -> None
;;

(* Single-entry changes can reach us before the answer to a [list_sessions]
   sent before them (the client hands answers on after events that came
   after them): one applied since the last was sent may be missing from it. *)
let sessions_stale m = m.sessions_changes > m.sessions_asked

(* The cached list and the open picker show [sessions]. *)
let sessions_refreshed m sessions =
  let m =
    map_sessions_picker m ~f:(fun selection -> { selection with sessions })
  in
  let m = with_sessions m sessions in
  match m.mode, m.autocomplete with
  | Editing, Some _ -> refresh_autocomplete m
  | _ -> m, []
;;

let worktree_in_picker m (listing : P.Worktree.Listing.t) picker ~f =
  match
    Option.bind (Picker.selected_item picker) ~f:(fun item ->
      List.find listing.worktrees ~f:(fun w -> String.equal w.path item.id))
  with
  | Some w -> f w
  | None -> m, []
;;

(* The /sessions picker's filter also asks the backend to search the
   messages, at each change of its words; replies for other words are
   dropped. *)
let search_sessions_messages (kind : Mode.Picker_kind.t) ~before ~after =
  match kind with
  | Sessions _
    when (not
            (Session_search.same_words
               (Picker.query before)
               (Picker.query after)))
         && not (List.is_empty (Session_search.words (Picker.query after))) ->
    [ rpc
        "search_sessions"
        ~params:(P.Session_hits.params ~query:(Picker.query after) ~limit:50)
        ~tag:Session_hits
    ]
  | _ -> []
;;

let picker m (kind : Mode.Picker_kind.t) picker (intent : Intent.t) =
  let back = Some { Mode.Open_picker.kind; picker } in
  match intent with
  | (Complete | Toggle_archived | Toggle_pinned | Delete_word_forward)
    when match kind with
         | Sessions _ -> true
         | _ -> false ->
    (match kind, intent with
     | Sessions _, Complete ->
       ( { m with mode = Picker { kind; picker = Picker.toggle_check picker } }
       , [] )
     | Sessions selection, Toggle_archived -> toggle_archived m selection picker
     | Sessions selection, Toggle_pinned -> toggle_pinned m selection picker
     | Sessions selection, _ -> confirm_delete_archived m ~back selection
     | _ -> m, [])
  | Review_highlighted ->
    (match kind with
     | Worktrees listing ->
       worktree_in_picker m listing picker ~f:(fun w ->
         review_action
           { m with mode = Editing }
           ~command:(Review_command.command ~target:(Dir (Some w.path)) ())
           (Show { target = Dir (Some w.path); base = None; direct = false }))
     | _ -> m, [])
  | Picker_toggle_filter ->
    (match kind with
     | Sessions selection ->
       let selection =
         { selection with named_only = not selection.named_only }
       in
       ( { m with
           mode =
             Picker
               { kind = Sessions selection
               ; picker =
                   Session_selection.picker
                     ~previous:picker
                     selection
                     ~current:(current_session m)
               }
         }
       , [] )
     | Worktrees listing ->
       worktree_in_picker m listing picker ~f:(fun w ->
         open_worktree m w ~new_session:true)
     | Models { logged_in_only } ->
       let logged_in_only = not logged_in_only in
       let picker =
         model_picker_value m ~logged_in_only ~query:(Picker.query picker)
       in
       { m with mode = Picker { kind = Models { logged_in_only }; picker } }, []
     | _ -> m, [])
  | Submit when Mode.Picker_kind.equal kind Transcript_filter ->
    set_filter { m with mode = Editing } (filter_of_picker picker)
  | Submit when Picker.multi picker -> save_scoped_models m picker
  | Force_quit ->
    (match kind with
     | Agents ->
       (match Picker.selected_item picker with
        | None -> m, []
        | Some item -> cancel_agent { m with mode = Editing } item.id)
     | Jobs ->
       (match Picker.selected_item picker with
        | None -> m, []
        | Some item -> kill_job { m with mode = Editing } item.id)
     | Queue ->
       (match Picker.selected_item picker with
        | None -> m, []
        | Some item -> unqueue m item.id ~edit:false)
     | Reminders ->
       (match Picker.selected_item picker with
        | None -> m, []
        | Some item ->
          remind_action
            m
            ~command:("/remind rm " ^ item.id)
            (Remind_command.Action.Remove item.id))
     | Sessions selection ->
       confirm_delete
         m
         ~back
         selection
         (Session_selection.targets selection picker)
     | Worktrees listing ->
       worktree_in_picker m listing picker ~f:(fun w ->
         confirm_remove_worktree m w ~force:false ~back)
     | Memory memory ->
       (match
          Option.bind (Picker.selected_item picker) ~f:(fun item ->
            List.find memory.notes ~f:(fun (n : P.Memory.Note.t) ->
              String.equal n.id item.id))
        with
        | None -> m, []
        | Some note -> confirm_forget_memory m note ~back)
     | Custom_instructions ci ->
       (match
          Option.bind (Picker.selected_item picker) ~f:(fun item ->
            List.find ci.notes ~f:(fun (n : P.Custom_instructions.Note.t) ->
              String.equal n.id item.id))
        with
        | None -> m, []
        | Some note -> confirm_remove_instruction m note ~back)
     | _ -> { m with quitting = true }, [ Command.Quit ])
  | _ ->
    (match
       Picker.handle
         picker
         (if Intent.equal intent Interrupt then Cancel else intent)
         ~page:(picker_rows m)
     with
     | Continue next ->
       ( { m with mode = Picker { kind; picker = next } }
       , search_sessions_messages kind ~before:picker ~after:next )
     | Selected item -> picker_selected m kind item
     | Cancelled ->
       let m = { m with mode = Editing; login_lines = [] } in
       (match kind with
        | Auth_select _ -> m, [ rpc "auth_cancel" ]
        | _ -> m, []))
;;

(* ---- login prompt mode ------------------------------------------------ *)

let login_prompt m ~id ~(prompt : P.Auth_event.Prompt.t) (intent : Intent.t) =
  let allow_empty, keep_lines =
    match prompt with
    | Secret { allow_empty; _ } -> allow_empty, false
    | Text _ -> true, false
    | Manual_code _ -> false, true
    | Select _ -> false, false
  in
  match intent with
  | Submit | Submit_as_typed ->
    (* Answers are never prompt history. *)
    let value, editor = Editor.submit ~secret:true m.editor in
    let value = String.strip value in
    if String.is_empty value && not allow_empty
    then m, []
    else
      ( { m with
          editor
        ; mode = Editing
        ; login_lines = (if keep_lines then m.login_lines else [])
        }
      , [ rpc "auth_respond" ~params:[ "id", str id; "value", str value ] ] )
  | Cancel | Interrupt ->
    ( { m with editor = Editor.clear m.editor; mode = Editing; login_lines = [] }
    , [ rpc "auth_cancel" ] )
  | Force_quit -> { m with quitting = true }, [ Quit ]
  | Up
  | Down
  | Page_up
  | Page_down
  | Scroll_up
  | Scroll_down
  | Complete
  | Cycle_verbosity
  | Next_model
  | Prev_model
  | Next_thinking
  | Cycle_mode
  | Next_agent
  | Focus_agent _
  | Queue_follow_up
  | Dequeue
  | Copy_last
  | Suspend
  | Path_complete
  | Edit_externally
  | Model_picker
  | Snippet_picker
  | Picker_toggle_filter
  | Search
  | Prev_user_message
  | Next_user_message
  | Toggle_archived
  | Toggle_pinned
  | Review_highlighted
  | Toggle_sidebar
  | Jump_to_bottom
  | Newline -> m, []
  | Insert _
  | Paste _
  | Backspace
  | Delete
  | Left
  | Right
  | Word_left
  | Word_right
  | Delete_word_forward
  | Home
  | End
  | Kill_to_end
  | Kill_to_start
  | Kill_word
  | Yank
  | Yank_pop
  | Undo ->
    let m', cmds = editing m intent in
    { m' with mode = m.mode }, cmds
;;

let text_prompt m ~(action : Mode.Text_prompt_action.t) (intent : Intent.t) =
  let submit text =
    let m =
      { m with
        mode = Editing
      ; editor = Editor.clear m.editor
      ; autocomplete = None
      }
    in
    match action with
    | Name ->
      if String.is_empty text
      then m, []
      else
        ( m
        , [ rpc
              "set_session_name"
              ~params:[ "name", str text ]
              ~tag:(Notice_on_success "session named")
          ] )
    | Cd ->
      if String.is_empty text then m, [] else m, [ change_dir ~target:Cwd text ]
    | Mkdir ->
      if String.is_empty text
      then m, []
      else m, [ change_dir ~if_missing:Create ~target:Cwd text ]
    | Export_path ->
      let command =
        if String.is_empty text
        then rpc "export" ~params:[ "format", str "markdown" ] ~tag:Export_done
        else export_command text
      in
      m, [ command ]
    | Import_path ->
      if String.is_empty text
      then m, []
      else m, [ rpc "import" ~params:[ "path", str text ] ~tag:Reload_messages ]
    | Host_cwd host ->
      if String.is_empty text
      then m, []
      else m, [ set_host_command m ~host ~cwd:text ]
    | Connect -> if String.is_empty text then m, [] else connect m text
    | Forge_host { kind; method_ } ->
      if String.is_empty text
      then m, []
      else forge_login m (Host { host = text; kind = Some kind; method_ })
    | Signin_code ->
      if String.is_empty text
      then
        ( { m with
            mode =
              Text_prompt
                { question = signin_code_question; action = Signin_code }
          }
        , [] )
      else notice m "checking the code…", [ Signin_code (Some text) ]
    | Deny_reason { confirm; draft } ->
      answer_confirm
        { m with editor = Editor.set_text m.editor draft }
        confirm
        Deny_with_reason
        ~reason:text
  in
  let submit_text m =
    let text, _ = Editor.submit m.editor in
    submit (String.strip text)
  in
  (* Directory answers complete on the host they are for. *)
  let directory_host =
    match action with
    | Cd | Mkdir ->
      Some
        (Option.value_map m.state ~default:"backend" ~f:(fun s -> s.active_host))
    | Host_cwd host -> Some host
    | Name
    | Export_path
    | Import_path
    | Deny_reason _
    | Connect
    | Forge_host _
    | Signin_code -> None
  in
  let edit m =
    let m', cmds = editing_intent m intent in
    let m' = { m' with mode = m.mode } in
    match directory_host with
    | None -> m', cmds
    | Some _ ->
      let m', more = refresh_directory_autocomplete m' ~host:directory_host in
      m', cmds @ more
  in
  let accept ~submit_now =
    match m.autocomplete with
    | None -> None
    | Some ac ->
      Option.map (Autocomplete.selected_item ac) ~f:(fun _ ->
        let text = Autocomplete.accept ac ~editor_text:(Editor.text m.editor) in
        let m = { m with editor = Editor.set_text m.editor text } in
        if submit_now
        then submit_text m
        else refresh_directory_autocomplete m ~host:directory_host)
  in
  match intent with
  | Submit ->
    (match m.autocomplete with
     | Some ac when Autocomplete.accepts_on_enter ac ->
       Option.value (accept ~submit_now:true) ~default:(submit_text m)
     | _ -> submit_text m)
  | Submit_as_typed -> submit_text { m with autocomplete = None }
  | Complete ->
    (match m.autocomplete with
     | Some _ -> Option.value (accept ~submit_now:false) ~default:(m, [])
     | None -> refresh_directory_autocomplete m ~host:directory_host)
  | Up when Option.is_some m.autocomplete ->
    { m with autocomplete = Option.map m.autocomplete ~f:Autocomplete.up }, []
  | Down when Option.is_some m.autocomplete ->
    { m with autocomplete = Option.map m.autocomplete ~f:Autocomplete.down }, []
  | Cancel when Option.is_some m.autocomplete ->
    { m with autocomplete = None }, []
  | Cancel | Interrupt ->
    (match action with
     | Deny_reason { confirm; draft } ->
       (* Back to the question, nothing answered yet. *)
       ( { (confirm_tool m confirm) with
           editor = Editor.set_text m.editor draft
         }
       , [] )
     | Signin_code ->
       ( notice
           { m with
             editor = Editor.clear m.editor
           ; mode = Editing
           ; autocomplete = None
           }
           "cancelling the sign-in…"
       , [ Signin_code None ] )
     | Name
     | Cd
     | Mkdir
     | Export_path
     | Import_path
     | Host_cwd _
     | Connect
     | Forge_host _ ->
       ( { m with
           editor = Editor.clear m.editor
         ; mode = Editing
         ; autocomplete = None
         }
       , [] ))
  | Force_quit -> { m with quitting = true }, [ Quit ]
  | Newline -> m, []
  | Insert _
  | Paste _
  | Backspace
  | Delete
  | Left
  | Right
  | Word_left
  | Word_right
  | Delete_word_forward
  | Home
  | End
  | Kill_to_end
  | Kill_to_start
  | Kill_word
  | Yank
  | Yank_pop
  | Undo -> edit m
  | Up
  | Down
  | Page_up
  | Page_down
  | Scroll_up
  | Scroll_down
  | Cycle_verbosity
  | Next_model
  | Prev_model
  | Next_thinking
  | Cycle_mode
  | Next_agent
  | Focus_agent _
  | Queue_follow_up
  | Dequeue
  | Copy_last
  | Suspend
  | Path_complete
  | Edit_externally
  | Model_picker
  | Snippet_picker
  | Picker_toggle_filter
  | Search
  | Prev_user_message
  | Next_user_message
  | Toggle_archived
  | Toggle_pinned
  | Review_highlighted
  | Toggle_sidebar
  | Jump_to_bottom -> m, []
;;

(* ---- confirm mode ----------------------------------------------------- *)

let back_to m (back : Mode.Open_picker.t option) =
  match back with
  | Some { kind; picker } -> { m with mode = Picker { kind; picker } }
  | None -> m
;;

let confirm m ~(action : Mode.Confirm_action.t) (intent : Intent.t) =
  let yes m =
    match action with
    | Logout provider ->
      m, [ rpc "logout" ~params:[ "provider", str provider ] ]
    | Logout_login { provider; account } ->
      ( m
      , [ rpc
            "logout"
            ~params:[ "provider", str provider; "account", str account ]
        ] )
    | Forge_logout host -> m, [ call (Forge_logout host) ]
    | Cd_to_checkout path ->
      m, [ call (Enter_worktree path) ~tag:(Dir_changed Cwd) ]
    | Rewind id ->
      m, [ rpc "rewind" ~params:[ "to", str id ] ~tag:Reload_messages ]
    | Trim before ->
      notice m "trimming…", [ call (Trim { before }) ~tag:(Trimmed `Trim) ]
    | Trim_after after ->
      ( notice m "trimming…"
      , [ call (Trim_after { after }) ~tag:(Trimmed `Trim_after) ] )
    | Delete_sessions { paths; switch_to; back } ->
      ( back_to m back
      , [ call (Delete_sessions { paths; switch_to }) ~tag:Sessions_deleted ] )
    | Tool_confirm c -> answer_confirm m c Allow
    | Nix_gc generations -> start_nix_gc m (Some generations)
    | Import_adapter_login { adapter; host } ->
      ( notice m "moving the login into prigh…"
      , [ call
            (Import_adapter_login { adapter; host = Some host; confirm = true })
            ~tag:Adapter_imported
        ] )
    | Browser_signin ->
      relink
        m
        Browser_signin
        ~doing:"signing in through the browser: follow the link it opens…"
    | Create_dir { target; path } ->
      m, [ change_dir ~if_missing:Create ~target path ]
    | Forget_memory { note; back } ->
      ( back_to m back
      , [ rpc
            "forget_memory"
            ~params:(P.Memory.forget_params ~id:note.id)
            ~tag:(Notice_on_success (sprintf "forgot %S" (memory_label note)))
        ] )
    | Remove_custom_instruction { note; back } ->
      ( back_to m back
      , [ call
            (Remove_custom_instruction { id = note.id })
            ~tag:(Notice_on_success (sprintf "removed %s" note.id))
        ] )
    | Clear_user_info ->
      ( m
      , [ call
            (Set_user_info { form = P.User_info.Form.empty })
            ~tag:(User_info_saved "")
        ] )
    | Chat_without_host text ->
      (match m.state with
       | None -> notice m "not connected", []
       | Some s ->
         let m, mode_cmds =
           set_mode m { (Session_mode.of_state s) with chat = true }
         in
         let m, send_cmds =
           send_prompt { m with editor = Editor.clear m.editor } text
         in
         m, mode_cmds @ send_cmds)
    | Remove_worktree { worktree; force; back = _ } ->
      ( notice m (sprintf "removing the worktree at %s…" worktree.path)
      , [ call
            (Remove_worktree { path = worktree.path; force; cwd = None })
            ~tag:
              (Worktree_removed
                 { target = Worktree_command.target worktree; force })
        ] )
  in
  let no m =
    match action with
    | Tool_confirm c -> answer_confirm m c Deny
    | Delete_sessions { back = Some _ as back; _ } -> back_to m back, []
    | Remove_worktree { back = Some _ as back; _ } -> back_to m back, []
    | Forget_memory { back; _ } -> back_to m back, []
    | Remove_custom_instruction { back; _ } -> back_to m back, []
    | Clear_user_info -> notice m "kept what you set about yourself", []
    | Chat_without_host _ ->
      ( notice
          m
          "not sent: the message stays in the editor (/chat, or a tool host)"
      , [] )
    | Create_dir { path; _ } -> notice m (sprintf "not created: %s" path), []
    | Cd_to_checkout path ->
      notice m (sprintf "staying here; /cd %s goes there" path), []
    | Browser_signin ->
      ( notice
          m
          "not signed in: /connect tries again (it asks again), or exempt /ws \
           and /terminal from the proxy (see DOCKER.md)"
      , [] )
    | Logout _
    | Logout_login _
    | Forge_logout _
    | Rewind _
    | Trim _
    | Trim_after _
    | Delete_sessions _
    | Remove_worktree _
    | Nix_gc _
    | Import_adapter_login _ -> notice m "cancelled", []
  in
  match intent, action with
  | (Insert ("y" | "Y") | Submit), _ -> yes { m with mode = Editing }
  | (Insert ("n" | "N") | Cancel | Interrupt), _ -> no { m with mode = Editing }
  | Insert ("a" | "A"), Tool_confirm ({ rules = _ :: _; _ } as c) ->
    answer_confirm { m with mode = Editing } c Always
  | Insert ("r" | "R"), Tool_confirm c ->
    ( { m with
        mode =
          Text_prompt
            { question = Confirm_prompt.reason_question
            ; action = Deny_reason { confirm = c; draft = Editor.text m.editor }
            }
      ; editor = Editor.clear m.editor
      ; autocomplete = None
      }
    , [] )
  | Force_quit, _ -> { m with quitting = true }, [ Quit ]
  | _ -> m, []
;;

(* ---- sign-in dialog --------------------------------------------------- *)

let sign_in_mode m form (intent : Intent.t) =
  let set form = { m with mode = Sign_in form }, [] in
  match intent with
  | Submit | Submit_as_typed ->
    (match m.connection with
     | Switching _ -> m, []
     | Connected | Reconnecting _ | Disconnected _ ->
       (match Sign_in_form.submit form with
        | `Wait form -> set form
        | `Sign_in (form, change) ->
          relink { m with mode = Sign_in form } change))
  | Cancel | Interrupt -> { m with mode = Editing }, []
  | Force_quit -> { m with quitting = true }, [ Quit ]
  | Complete | Up | Down -> set (Sign_in_form.toggle form)
  | Insert text | Paste text -> set (Sign_in_form.insert form text)
  | Backspace -> set (Sign_in_form.backspace form)
  | Kill_to_start | Kill_word -> set (Sign_in_form.clear form)
  | _ -> m, []
;;

(* ---- the pull request form -------------------------------------------- *)

let draft_pr ?title m form =
  let m', gen_id = next_gen_id m in
  match Pr_form.generate ?title form ~gen_id with
  | None -> { m with mode = Pr_form form }, []
  | Some (form, request) ->
    { m' with mode = Pr_form form }, [ call request ~tag:(Pr_drafted gen_id) ]
;;

let pr_form_mode m form (intent : Intent.t) =
  let set form = { m with mode = Pr_form form }, [] in
  match intent with
  | Submit | Submit_as_typed ->
    (match Pr_form.submit form with
     | `Wait form -> set form
     | `Create (form, request) ->
       { m with mode = Pr_form form }, [ call request ~tag:Pr_created ])
  | Edit_externally -> draft_pr m form
  | Undo -> set (Pr_form.undo form)
  | Cancel when Option.is_some (Pr_form.generating form) ->
    ( { m with mode = Pr_form (Pr_form.stop form) }
    , List.map (Option.to_list (Pr_form.generating form)) ~f:cancel_generation )
  | Cancel | Interrupt ->
    ( notice
        { m with mode = Editing }
        (if Pr_form.submitting form
         then "closed; the pull request is still being created"
         else "no pull request created")
    , List.map (Option.to_list (Pr_form.generating form)) ~f:cancel_generation )
  | Force_quit -> { m with quitting = true }, [ Quit ]
  | Complete | Down -> set (Pr_form.next form)
  | Next_agent | Up -> set (Pr_form.prev form)
  | Newline -> set (Pr_form.newline form)
  | Insert text | Paste text -> set (Pr_form.insert form text)
  | Backspace -> set (Pr_form.backspace form)
  | Kill_to_start -> set (Pr_form.clear form)
  | Kill_word -> set (Pr_form.kill_word form)
  | _ -> m, []
;;

(* ---- question mode ---------------------------------------------------- *)

let question m ~call_id ~form (intent : Intent.t) =
  let respond m params =
    ( { m with mode = Editing }
    , [ rpc "ask_user_respond" ~params:(("call_id", str call_id) :: params) ] )
  in
  let set form = { m with mode = Question { call_id; form } }, [] in
  match intent with
  | Submit ->
    (match Question_form.accept form with
     | `Next form -> set form
     | `Done answers ->
       respond
         (notice m "answered")
         [ ( "answers"
           , `Array (List.map answers ~f:(fun a -> `Array (List.map a ~f:str)))
           )
         ])
  | Cancel | Interrupt ->
    respond (notice m "declined to answer") [ "decline", P.Json.bool true ]
  | Up -> set (Question_form.up form)
  | Down -> set (Question_form.down form)
  | Left -> set (Question_form.prev form)
  | Right | Complete -> set (Question_form.next form)
  | Insert " " -> set (Question_form.toggle form)
  | Insert text | Paste text -> set (Question_form.insert form text)
  | Backspace -> set (Question_form.backspace form)
  | Force_quit -> { m with quitting = true }, [ Quit ]
  | _ -> m, []
;;

(* ---- output box ------------------------------------------------------- *)

(* The box owns the keys that scroll it and Esc; anything else closes it and
   goes to the editor, so typing on after [/help] just works. *)
let output_mode m box (intent : Intent.t) =
  let rows = Int.max 1 ((layout m).main_rows - 2) in
  let width = Boxed.inner_width ~width:(transcript_width m) in
  let scroll by =
    { m with mode = Output (Output_box.scroll box ~by ~width ~rows) }, []
  in
  match intent with
  | Cancel | Interrupt | Submit -> { m with mode = Editing }, []
  | Up | Scroll_up -> scroll (-1)
  | Down | Scroll_down -> scroll 1
  | Page_up -> scroll (-rows)
  | Page_down -> scroll rows
  | Home -> scroll (-List.length (Output_box.wrapped box ~width))
  | End -> scroll (List.length (Output_box.wrapped box ~width))
  | Force_quit -> { m with quitting = true }, [ Command.Quit ]
  | _ -> editing { m with mode = Editing } intent
;;

let toggle_sidebar m =
  let m = { m with sidebar = not m.sidebar } in
  let narrow = m.width < Layout.sidebar_threshold in
  match m.sidebar, narrow with
  | true, true ->
    notice
      m
      (sprintf
         "sidebar on: it shows at %d columns and more (now %d)"
         Layout.sidebar_threshold
         m.width)
  | false, true -> notice m "sidebar off"
  | _, false -> m
;;

let intent m (intent : Intent.t) =
  let m =
    if Intent.equal intent Interrupt then m else { m with pending_quit = false }
  in
  match m.mode, intent with
  | _, Toggle_sidebar -> toggle_sidebar m, []
  | _, Jump_to_bottom -> follow m, []
  | Output box, _ -> output_mode m box intent
  | mode, _ ->
    (match mode with
     | Output _ -> m, []
     | Editing -> editing m intent
     | Picker { kind; picker = p } -> picker m kind p intent
     | Login_prompt { id; prompt } -> login_prompt m ~id ~prompt intent
     | Text_prompt { action; _ } -> text_prompt m ~action intent
     | Confirm { action; _ } -> confirm m ~action intent
     | Question { call_id; form } -> question m ~call_id ~form intent
     | Sign_in form -> sign_in_mode m form intent
     | Pr_form form -> pr_form_mode m form intent
     | Search _ -> search m intent)
;;

(* ---- backend events --------------------------------------------------- *)

let auth_event m (e : P.Auth_event.t) =
  match e with
  | Auth_url { url; instructions } ->
    let lines = [ "Open this URL to log in:"; "  " ^ url; instructions ] in
    { m with login_lines = m.login_lines @ lines }, [ Command.Open_browser url ]
  | Prompt { id; prompt } ->
    if
      Mode.is_dialog m.mode
      && not
           (match m.mode with
            | Login_prompt _ | Picker { kind = Auth_select _; _ } -> true
            | _ -> false)
    then
      ( warn
          m
          "login prompt arrived while a dialog was open; press Esc to reach it"
      , [ rpc "auth_cancel" ] )
    else (
      match prompt with
      | Select { message; options } ->
        let items =
          List.map options ~f:(fun (id, label) ->
            Picker.Item.create ~id ~detail:id label)
        in
        ( { m with
            mode =
              Picker
                { kind = Auth_select id
                ; picker = Picker.create ~title:message items
                }
          }
        , [] )
      | Secret _ | Manual_code _ | Text _ ->
        let lines =
          String.split_lines (P.Auth_event.Prompt.message prompt)
          @
          match prompt with
          | Manual_code { placeholder; _ } ->
            [ "e.g. " ^ placeholder ^ "?code=..." ]
          | Text { placeholder; default; _ }
            when (not (String.is_empty placeholder))
                 && not (String.equal placeholder default) ->
            [ "e.g. " ^ placeholder ]
          | Secret { allow_empty = true; _ } ->
            [ "(Enter with nothing typed for none)" ]
          | Secret _ | Text _ | Select _ -> []
        in
        let editor =
          match prompt with
          | Text { default; _ } ->
            Editor.set_text (Editor.clear m.editor) default
          | Secret _ | Manual_code _ | Select _ -> Editor.clear m.editor
        in
        ( { m with
            mode = Login_prompt { id; prompt }
          ; editor
          ; login_lines = m.login_lines @ lines
          }
        , [] ))
  | Prompt_cancelled { id } ->
    (match m.mode with
     | Login_prompt { id = current; _ } when String.equal id current ->
       ( { m with
           mode = Editing
         ; editor = Editor.clear m.editor
         ; login_lines = []
         }
       , [] )
     | Picker { kind = Auth_select current; _ } when String.equal id current ->
       { m with mode = Editing; login_lines = [] }, []
     | _ -> m, [])
  | Progress message -> { m with login_lines = m.login_lines @ [ message ] }, []
  | Done { provider; method_; account = _ } ->
    let m =
      match m.mode with
      | Login_prompt _ | Picker { kind = Auth_select _; _ } ->
        { m with mode = Editing }
      | _ -> m
    in
    let m = { m with login_lines = [] } in
    let m = notice m (sprintf "logged in to %s (%s)" provider method_) in
    let same =
      Option.value_map m.state ~default:false ~f:(fun s ->
        String.equal s.model.provider provider)
    in
    ( m
    , rpc "auth_status" ~tag:Auth_refresh
      ::
      (if same
       then []
       else [ rpc "list_models" ~tag:(Models_after_login provider) ]) )
  | Failed { provider; error = e } ->
    let m =
      match m.mode with
      | Login_prompt _ | Picker { kind = Auth_select _; _ } ->
        { m with mode = Editing }
      | _ -> m
    in
    let m = { m with login_lines = [] } in
    error m (sprintf "login to %s failed: %s" provider e), []
  | Logged_out { provider; account = _ } ->
    ( notice m (sprintf "logged out of %s" provider)
    , [ rpc "auth_status" ~tag:Auth_refresh ] )
  | Forge_done { host; user; method_ } ->
    let m =
      match m.mode with
      | Login_prompt _ | Picker { kind = Auth_select _; _ } ->
        { m with mode = Editing }
      | _ -> m
    in
    let m = { m with login_lines = [] } in
    ( notice
        m
        (sprintf
           "signed in to %s%s (%s)"
           host
           (Option.value_map user ~default:"" ~f:(fun u -> " as " ^ u))
           method_)
    , [ call Forge_status ~tag:Forge_refresh ] )
  | Forge_logged_out host ->
    ( notice m (sprintf "signed out of %s" host)
    , [ call Forge_status ~tag:Forge_refresh ] )
;;

(* A message the user sent a subagent, once it takes it: a quiet line in the
   main transcript. *)
let note_agent_message m ~agent_id (user : P.Message.User.t) =
  let from_user (n : P.Origin.Note.t) =
    P.Origin.Kind.equal n.kind (Other "steer")
    && String.is_prefix n.title ~prefix:"You"
  in
  match
    Option.bind user.origin ~f:(fun o -> List.find o.notes ~f:from_user)
  with
  | None -> m
  | Some note ->
    let text =
      String.split_lines (P.Message.User.body user)
      |> List.map ~f:String.strip
      |> List.filter ~f:(Fn.non String.is_empty)
      |> String.concat ~sep:" "
    in
    let kind =
      if String.is_substring note.title ~substring:"follow-up"
      then " (follow-up)"
      else ""
    in
    with_transcript m ~f:(fun t ->
      Transcript.add
        t
        (Note
           { kind = note.kind
           ; title = sprintf "%s%s: %s" agent_id kind text
           ; text = ""
           ; joined = true
           }))
;;

let apply_event m (e : P.Event.t) =
  let m = with_transcript m ~f:(fun t -> Transcript.apply t e) in
  let m = { m with activity = Activity.apply m.activity e } in
  let m = update_agents m ~f:(fun agents -> Agent_view.apply_all agents e) in
  match e with
  | State state -> set_state m state
  | Queue_update { steer; follow_up } ->
    { m with queued_messages = Queued_message.of_queues ~steer ~follow_up }, []
  | Agent_queues agent_queues -> { m with agent_queues }, []
  | Subagent { agent_id; event = Message_end (User user); _ } ->
    note_agent_message m ~agent_id user, []
  | Config_changed config -> { m with config = Some config }, []
  | Review _ -> m, []
  | Auth a -> auth_event m a
  | Tool_confirm c -> add_pending_confirms m [ c ], []
  | Tool_confirm_done { call_id; agent_id } ->
    let done_ (c : P.Pending.Confirm.t) =
      String.equal c.call_id call_id
      && Option.equal String.equal c.agent_id agent_id
    in
    let m =
      { m with
        pending_confirms = List.filter m.pending_confirms ~f:(Fn.non done_)
      }
    in
    (match m.mode with
     | Confirm { action = Tool_confirm c; _ } when done_ c ->
       notice { m with mode = Editing } "confirmation answered elsewhere", []
     | Text_prompt { action = Deny_reason { confirm; draft }; _ }
       when done_ confirm ->
       ( notice
           { m with mode = Editing; editor = Editor.set_text m.editor draft }
           "confirmation answered elsewhere"
       , [] )
     | _ -> m, [])
  | Ask_user a -> add_pending_questions m [ a ], []
  | Ask_user_done { call_id; timed_out } ->
    let m =
      { m with
        pending_questions =
          List.filter m.pending_questions ~f:(fun q ->
            not (String.equal q.call_id call_id))
      }
    in
    (match m.mode with
     | Question { call_id = shown; _ } when String.equal shown call_id ->
       (* On a timeout the backend's notice says so. *)
       if timed_out
       then { m with mode = Editing }, []
       else notice { m with mode = Editing } "question answered elsewhere", []
     | _ -> m, [])
  | Btw_delta { btw_id; delta } ->
    update_btw m btw_id ~f:(fun box -> Btw_box.add_delta box delta), []
  | Agent_start
  | Agent_end _
  | Turn_start
  | Turn_end _
  | Message_start _
  | Message_update _
  | Message_end _
  | Retry _
  | Agent_waiting _
  | Tool_start _
  | Tool_output _
  | Tool_end _
  | Tool_allowed _
  | Compacted _
  | Masked _
  | Notice _
  | Subagent_start _
  | Subagent _
  | Subagent_end _
  | Tool_exec _
  | Tool_exec_cancel _
  | Tool_exec_input _
  | Terminal_open _
  | Terminal_frame _
  | Terminal_close _
  | Terminal_kill _ -> m, []
  | Memory_changed memory -> memory_changed m memory, []
  | Custom_instructions_changed ci -> instructions_changed m ci, []
  | User_info_changed _ | Mcp_settings_changed _ | Adapters_changed _ -> m, []
  | Models_changed -> m, [ rpc "list_models" ~tag:Models_catalog ]
  | Mcp_auth_changed ->
    m, [ call (List_mcp { reconnect = false }) ~tag:Mcp_auth_refreshed ]
  | Prefs_changed changes ->
    let m = filter_of_prefs m changes in
    (match
       List.find changes ~f:(fun c -> String.equal c.key history_key)
       |> Option.bind ~f:(fun c -> history_of_json c.value)
     with
     | Some entries -> set_backend_history m entries, []
     | None -> m, [])
  | Generate_delta { gen_id; delta } ->
    (match m.commit_draft, m.mode with
     | Some d, _ when String.equal d.gen_id gen_id ->
       { m with commit_draft = Some (Commit_draft.add_delta d delta) }, []
     | _, Pr_form form ->
       ( { m with mode = Pr_form (Pr_form.generated_delta form ~gen_id delta) }
       , [] )
     | _ -> m, [])
  | Nix_gc_progress progress ->
    (match m.nix_gc with
     | Some _ -> { m with nix_gc = Some progress }, []
     | None -> m, [])
  | Accounts_changed -> m, [ rpc "auth_status" ~tag:Auth_refresh ]
  | Temporary_ended _ -> m, []
  | Sessions_changed change ->
    (match change, Option.first_some m.sessions (picker_sessions m) with
     | Some change, Some sessions ->
       sessions_refreshed
         { m with sessions_changes = m.sessions_changes + 1 }
         (P.Session_summary.Change.apply change sessions)
     | _ ->
       if sessions_picker_shown m || Option.is_some m.sessions
       then m, [ rpc "list_sessions" ~tag:Sessions_refresh ]
       else m, [])
;;

(* A stream with pieces missed (the main agent's or a subagent's) is sent
   again whole. *)
let wants_resync m =
  Transcript.wants_resync m.transcript
  || List.exists m.agents ~f:(fun (a : Agent_view.t) ->
    Transcript.wants_resync a.transcript)
;;

let event m e =
  let wanted = wants_resync m in
  let m, cmds = apply_event m e in
  if (not wanted) && wants_resync m
  then m, cmds @ [ rpc "resync" ~tag:Ignore ]
  else m, cmds
;;

(* ---- rpc replies ------------------------------------------------------ *)

let decode_skills json = P.Json.list_field json "skills" ~f:P.Skill.of_json

(* Back in the editor (unless something else is there now) so the name can be
   fixed, and no longer queued. *)
let skill_prompt_failed m text e =
  let queued_messages =
    List.filter m.queued_messages ~f:(fun (q : Queued_message.t) ->
      not (String.equal q.text text))
  in
  let editor =
    if Editor.is_empty m.editor then Editor.set_text m.editor text else m.editor
  in
  error { m with queued_messages; editor } e
;;

let skills_for_autocomplete m =
  match m.mode, m.autocomplete with
  | Editing, Some ac
    when Autocomplete.Source.equal (Autocomplete.source ac) Skill ->
    refresh_autocomplete m
  | _ -> m, []
;;

let mcp_sign_in_title server = "MCP sign-in: " ^ server

let mcp_sign_in_url m server url =
  ( output
      { m with notice = None }
      ~title:(mcp_sign_in_title server)
      (Content.lines
         (String.concat
            ~sep:"\n"
            [ "Open this page to sign in (copied; opening your browser):"
            ; "  " ^ url
            ; "The server reconnects once you have signed in."
            ]))
  , [ Command.Copy_to_clipboard url; Command.Open_browser url ] )
;;

(* After a sign-in or sign-out (here or on another client): the open list
   follows, otherwise the remote servers' states are told. *)
let mcp_auth_refreshed m (list : P.Mcp_list.t) =
  match m.mode with
  | Picker { kind = Mcp _; _ } ->
    mcp_picker ~problems:false { m with mode = Editing } list, []
  | _ ->
    (* The sign-in's box closes once its server is up. *)
    let m =
      match m.mode with
      | Output box
        when List.exists list.servers ~f:(fun (s : P.Mcp_server.t) ->
               String.equal box.Output_box.title (mcp_sign_in_title s.name)
               && not (P.Mcp_server.Status.equal s.status Needs_sign_in)) ->
        { m with mode = Editing }
      | _ -> m
    in
    let remote =
      List.filter list.servers ~f:(fun (s : P.Mcp_server.t) ->
        Option.is_some s.url)
    in
    if List.is_empty remote
    then m, []
    else
      ( notice
          m
          ("MCP sign-ins changed: "
           ^ String.concat
               ~sep:"; "
               (List.map remote ~f:(fun (s : P.Mcp_server.t) ->
                  s.name ^ " " ^ mcp_status s)))
      , [] )
;;

let mcp_approved m server (list : P.Mcp_list.t) =
  let m =
    match
      List.find list.servers ~f:(fun (s : P.Mcp_server.t) ->
        String.equal s.name server)
    with
    | Some ({ status = Failed; _ } as s) ->
      error
        m
        (sprintf
           "approved %s, but it %s; %s, then /mcp reconnect"
           server
           (mcp_status s)
           (Mcp_command.edit_hint s.source))
    | Some s -> notice m (sprintf "approved %s: %s" server (mcp_status s))
    | None -> notice m (sprintf "approved %s" server)
  in
  (* Back to the refreshed list, unless the user has moved on meanwhile. *)
  if Mode.is_dialog m.mode || not (Editor.is_empty m.editor)
  then m, []
  else mcp_picker ~problems:false m list, []
;;

(* A missing directory is created only once confirmed; when another dialog
   has opened meanwhile, the notice says how to create it instead. *)
let dir_changed
      m
      (target : P.Dir_change.Target.t)
      (outcome : P.Dir_change.Outcome.t)
  =
  match outcome, target with
  | Missing path, Cwd when Mode.is_dialog m.mode ->
    warn m (sprintf "%s does not exist; /mkdir %s creates it" path path), []
  | Missing path, Host { name; _ } when Mode.is_dialog m.mode ->
    ( warn
        m
        (sprintf "%s does not exist on %s; /host %s asks again" path name name)
    , [] )
  | Missing path, _ ->
    ( { m with
        mode =
          Confirm
            { question = create_dir_question target path
            ; action = Create_dir { target; path }
            }
      ; autocomplete = None
      }
    , [] )
  | Changed { created; cwd }, _ ->
    let created =
      if created
      then sprintf "created %s; " (Option.value cwd ~default:"the directory")
      else ""
    in
    (match target with
     | Cwd -> notice m (created ^ "cwd changed"), []
     | Host _ -> notice m (created ^ "tool host switched"), [])
;;

let rec reply m (tag : Reply_tag.t) (result : (P.Json.t, string) Result.t) =
  let decode json ~f k =
    match f json with
    | Ok v -> k v
    | Error e ->
      log ~severity:Error m ("protocol error: " ^ Error.to_string_hum e), []
  in
  match result with
  | Error e ->
    (match tag with
     | Retry_in_editor { command; hint; then_ = _ } ->
       let editor =
         if Editor.is_empty m.editor
         then Editor.set_text m.editor command
         else m.editor
       in
       ( error
           { m with editor }
           (if String.is_empty hint then e else sprintf "%s; %s" e hint)
       , [] )
     | Ignore | Prefs_history | Session_hits -> m, []
     | Review_named { command; model = Some args; _ } ->
       (* Not a repository: no worktree by that name, the model reviews. *)
       review_action m ~command (Model args)
     | Review_named { command; _ } -> error (restore_command m command) e, []
     | Review_since { review; diff } ->
       (* An older backend, or a file not readable: without it. *)
       output m ~title:"Review" (File_approval.render diff review), []
     | Forge_refresh ->
       (* A backend without git hosting: the hosts stay unlisted. *)
       m, []
     | Btw id -> update_btw m id ~f:(fun box -> Btw_box.fail box e), []
     | Set_model_done _ ->
       (* The backend formats "did you mean"; the picker helps recover. *)
       model_picker (error m e) ~query:"", []
     | Skill_prompt text -> skill_prompt_failed m text e, []
     | Agent_message { agent_id; kind; text; retry } ->
       agent_message_failed m ~agent_id ~kind ~text ~retry e, []
     | User_info_saved text
     | Instruction_saved text
     | Fallback_saved text
     | Default_dir_saved text
     | Compaction_saved text
     | Generate_model_saved text
     | Approval_model_saved text
     | Naming_saved text
     | Default_host_saved text
     | Default_budget_saved text
     | Auto_archive_saved text
     | Resume_saved text ->
       (* Back in the editor, to correct rather than retype. *)
       let editor =
         if Editor.is_empty m.editor
         then Editor.set_text m.editor text
         else m.editor
       in
       error { m with editor } e, []
     | Skills_for_autocomplete key ->
       skills_for_autocomplete
         { m with skills = Location_cache.set m.skills ~key [] }
     | Mcp_approved server ->
       error m (sprintf "approving MCP server %s failed: %s" server e), []
     | Mcp_sign_in_lookup server | Mcp_sign_in_url server ->
       error m (sprintf "signing in to MCP server %s failed: %s" server e), []
     | Mcp_sign_out_lookup server | Mcp_signed_out server ->
       error m (sprintf "signing out of MCP server %s failed: %s" server e), []
     | Mcp_auth_refreshed -> m, []
     | Mcp_settings_for_picker ->
       (* An older backend, without servers in the settings. *)
       m, [ call (List_mcp { reconnect = false }) ~tag:(Mcp_picker []) ]
     | Mode_set _ ->
       (* The mode shown at once was not taken. *)
       error m e, [ rpc "get_state" ~tag:Refresh_state ]
     | Worktrees_for_autocomplete key ->
       refresh_autocomplete
         { m with
           worktrees =
             Location_cache.set
               m.worktrees
               ~key
               { root = ""; project_dir = ""; worktrees = [] }
         }
     | Refs_for_autocomplete key ->
       refresh_autocomplete
         { m with refs = Location_cache.set m.refs ~key P.Git_diff.Refs.empty }
     | Worktree_removed { target; force } ->
       worktree_remove_failed m ~target ~force e
     | Archive_done _ | Pin_done _ ->
       (* Undo the picker's optimistic change. *)
       error m e, [ rpc "list_sessions" ~tag:Sessions_refresh ]
     | Pr_created ->
       (match m.mode with
        | Pr_form form ->
          { m with mode = Pr_form (Pr_form.failed form ~error:e) }, []
        | _ -> error m e, [])
     | Pr_drafted gen_id ->
       (match m.mode with
        | Pr_form form ->
          ( { m with
              mode = Pr_form (Pr_form.generation_failed form ~gen_id ~error:e)
            }
          , [] )
        | _ -> m, [])
     | Commit_drafted gen_id -> commit_draft_failed m gen_id e, []
     | Pushed -> error m e, []
     | Nix_gc_done -> error { m with nix_gc = None } e, []
     | _ -> error m e, [])
  | Ok json ->
    (match tag with
     | Retry_in_editor { then_; _ } -> reply m then_ result
     | Ignore | Show_error | Reconnect _ -> m, []
     | Skill_prompt _ | Agent_message _ -> m, []
     | Skills_picker ->
       decode json ~f:decode_skills (fun skills -> skills_picker m skills, [])
     | Skills_for_autocomplete key ->
       decode json ~f:decode_skills (fun skills ->
         skills_for_autocomplete
           { m with skills = Location_cache.set m.skills ~key skills })
     | Mcp_settings_for_picker ->
       decode json ~f:P.Mcp_settings.of_json (fun settings ->
         m, [ call (List_mcp { reconnect = false }) ~tag:(Mcp_picker settings) ])
     | Mcp_picker settings ->
       decode json ~f:P.Mcp_list.of_json (fun list ->
         mcp_picker ~settings m list, [])
     | Memory_picker ->
       decode json ~f:P.Memory.of_json (fun memory ->
         memory_picker m memory, [])
     | Instructions_picker ->
       decode json ~f:P.Custom_instructions.of_json (fun ci ->
         instructions_picker m ci, [])
     | User_info_shown ->
       decode json ~f:P.User_info.of_json (fun info ->
         user_info_shown m info, [])
     | User_info_saved _ ->
       decode json ~f:P.User_info.of_json (fun info ->
         user_info_saved m info, [])
     | Instruction_saved _ ->
       decode json ~f:P.Custom_instructions.note_of_reply (fun note ->
         ( notice
             m
             (sprintf
                "added %s, in the context of every session: /instructions \
                 lists them"
                note.id)
         , [] ))
     | Adapters_shown ->
       decode json ~f:P.Adapter_status.list_of_json (fun statuses ->
         decode json ~f:P.Adapter_login.list_of_json (fun logins ->
           ( output
               { m with notice = None }
               ~title:"Agent CLIs"
               (Content.lines
                  (String.concat
                     ~sep:"\n"
                     (Adapters_command.lines statuses logins)))
           , [] )))
     | Adapter_login_picker adapter ->
       decode json ~f:P.Adapter_login.list_of_json (fun logins ->
         match Adapters_command.find_login logins ~adapter with
         | Error e -> error { m with notice = None } (Error.to_string_hum e), []
         | Ok l ->
           let current ref_ =
             Option.equal
               String.equal
               (Option.map l.login ~f:(fun c -> c.ref_))
               ref_
           in
           let items =
             Picker.Item.create
               ~id:"own"
               ~detail:"on the session's tool host (log in there)"
               ~marked:(current None)
               (P.Session_engine.adapter_label l.adapter ^ "'s own login")
             :: List.map l.choices ~f:(fun (c : P.Adapter_login.Choice.t) ->
               Picker.Item.create
                 ?section:(P.Adapter_login.warning l)
                 ~id:c.ref_
                 ~detail:(c.ref_ ^ ", prigh hands it short-lived tokens")
                 ~marked:(current (Some c.ref_))
                 c.label)
           in
           ( open_picker
               { m with notice = None }
               (Adapter_login l.adapter)
               (Picker.create
                  ~title:(P.Session_engine.adapter_label l.adapter ^ " runs on")
                  items)
           , [] ))
     | Adapter_login_set adapter ->
       decode json ~f:P.Adapter_login.list_of_json (fun logins ->
         match
           List.find logins ~f:(fun (l : P.Adapter_login.t) ->
             String.equal l.adapter adapter)
         with
         | None -> notice m "changed", []
         | Some l -> notice m (Adapters_command.changed l), [])
     | Adapter_import_found ->
       decode json ~f:P.Adapter_login.Import.of_json (fun i ->
         ( { m with
             notice = None
           ; mode =
               Confirm
                 { question = P.Adapter_login.Import.question i
                 ; action =
                     Import_adapter_login { adapter = i.adapter; host = i.host }
                 }
           ; autocomplete = None
           }
         , [] ))
     | Adapter_imported ->
       decode json ~f:P.Adapter_login.Import.of_json (fun i ->
         notice m (P.Adapter_login.Import.done_ i), [])
     | Nix_store_shown ->
       decode json ~f:P.Nix_store_status.of_json (fun status ->
         ( output
             m
             ~title:"Nix store"
             (Content.lines
                (String.concat
                   ~sep:"\n"
                   (Nix_gc_command.status_lines ~utc_offset:m.utc_offset status)))
         , [] ))
     | Nix_gc_done ->
       decode json ~f:P.Nix_gc_report.of_json (fun report ->
         ( notice
             { m with nix_gc = None }
             ("Nix garbage collected: " ^ Nix_gc_command.report report)
         , [] ))
     | Mcp_reconnected ->
       decode json ~f:P.Mcp_list.of_json (fun list ->
         let m = mcp_problems m list in
         if List.is_empty list.servers
         then notice m ("no MCP servers; " ^ mcp_config_hint), []
         else output m ~title:"MCP servers" (mcp_summary m list), [])
     | Mcp_approved server ->
       decode json ~f:P.Mcp_list.of_json (mcp_approved m server)
     | Mcp_sign_in_lookup name ->
       decode json ~f:P.Mcp_list.of_json (fun list ->
         match Mcp_command.find_server list name with
         | Error e -> error m (e ^ "; /mcp lists them"), []
         | Ok s when Option.is_none s.url ->
           ( error
               m
               (sprintf
                  "%s is not a remote (HTTP) server: it has no sign-in"
                  name)
           , [] )
         | Ok s -> m, [ mcp_sign_in s ])
     | Mcp_sign_out_lookup name ->
       decode json ~f:P.Mcp_list.of_json (fun list ->
         match Mcp_command.find_server list name with
         | Error e -> error m (e ^ "; /mcp lists them"), []
         | Ok s ->
           ( m
           , [ call
                 (Mcp_sign_out { source = s.source; server = s.name })
                 ~tag:(Mcp_signed_out name)
             ] ))
     | Mcp_sign_in_url server ->
       decode
         json
         ~f:(fun j -> P.Json.string_field j "url")
         (mcp_sign_in_url m server)
     | Mcp_signed_out server ->
       decode json ~f:P.Mcp_list.of_json (fun _ ->
         notice m (sprintf "signed out of %s" server), [])
     | Mcp_auth_refreshed ->
       decode json ~f:P.Mcp_list.of_json (mcp_auth_refreshed m)
     | Pending ->
       decode json ~f:P.Pending.of_json (fun pending ->
         let m =
           { m with
             queued_messages =
               Queued_message.of_queues
                 ~steer:pending.steer_texts
                 ~follow_up:pending.follow_up_texts
           ; agent_queues = pending.agents
           }
         in
         ( add_pending_questions
             (add_pending_confirms m pending.confirms)
             pending.questions
         , [] ))
     | Mode_set text ->
       decode json ~f:P.State.of_json (fun state ->
         let m, commands = set_state m state in
         notice m text, commands)
     | Refresh_state -> decode json ~f:P.State.of_json (set_state m)
     | Subagent_loaded ->
       decode json ~f:P.Subagent_detail.of_json (fun d ->
         subagent_loaded m d, [])
     | Btw id ->
       decode
         json
         ~f:(fun json -> P.Json.string_field json "text")
         (fun text -> update_btw m id ~f:(Btw_box.finish ~text), [])
     | Notice_on_success text -> notice m text, []
     | Reminder_added -> notice m (Remind_command.added json), []
     | Dir_changed target ->
       decode json ~f:P.Dir_change.Outcome.of_json (fun outcome ->
         dir_changed m target outcome)
     | Worktrees_picker ->
       decode json ~f:P.Worktree.Listing.of_json (fun listing ->
         worktrees_picker m listing, [])
     | Worktrees_for_autocomplete key ->
       decode json ~f:P.Worktree.Listing.of_json (fun listing ->
         refresh_autocomplete
           { m with worktrees = Location_cache.set m.worktrees ~key listing })
     | Refs_for_autocomplete key ->
       decode json ~f:P.Git_diff.Refs.of_json (fun refs ->
         refresh_autocomplete
           { m with refs = Location_cache.set m.refs ~key refs })
     | Worktree_target { command; action } ->
       decode json ~f:P.Worktree.Listing.of_json (fun listing ->
         worktree_target m ~command action listing)
     | Worktree_created ->
       decode json ~f:P.Worktree.Created.of_json (fun created ->
         let text = Worktree_command.created created in
         ( notice { m with worktrees = Location_cache.empty } text
         , [ enter_worktree ~notice:text created.worktree.path ] ))
     | Worktree_entered text ->
       decode json ~f:P.Dir_change.Outcome.of_json (function
         | Changed _ -> notice m text, []
         | Missing path ->
           error m (sprintf "%s is gone; /worktree lists the others" path), [])
     | Worktree_went_back home ->
       decode json ~f:P.Dir_change.Outcome.of_json (function
         | Changed { cwd; _ } ->
           ( notice m (Worktree_command.back_notice home ~cwd ~tilde:(tilde m))
           , [] )
         | Missing path -> error m (sprintf "%s is gone" path), [])
     | Worktree_session_started { path; notice } ->
       let m, commands = reset_session m in
       follow m, commands @ [ enter_worktree ~new_session:true ~notice path ]
     | Worktree_removed _ ->
       decode json ~f:P.Worktree.removed_of_json (fun w ->
         ( notice
             { m with worktrees = Location_cache.empty }
             (Worktree_command.removed w)
         , [] ))
     | Set_model_done key ->
       (match
          List.find m.models ~f:(fun model -> String.equal model.key key)
        with
        | Some model when not (logged_in m model.provider) ->
          ( warn
              m
              (sprintf
                 "model: %s (not logged in; /login %s)"
                 key
                 model.provider)
          , [] )
        | _ -> notice m (sprintf "model: %s" key), [])
     | Compact_done -> notice m "context compacted", []
     | Git_diff ->
       decode json ~f:P.Git_diff.of_json (fun diff ->
         if String.is_empty diff.diff
         then
           ( notice
               m
               (sprintf
                  "no changes in %s against %s"
                  diff.root
                  (Diff_files.against diff))
           , [] )
         else output m ~title:"Changes" (Diff_files.render diff), [])
     | Review_comments { target; base; direct } ->
       decode json ~f:P.Review.of_json (fun review ->
         let status = Reply_tag.Review_status { review; target } in
         ( m
         , [ rpc
               "git_diff"
               ~params:(P.Git_diff.params ?base ~direct ~target ())
               ~tag:
                 (match target, base, direct with
                  | Dir None, None, false -> status
                  | _ ->
                    Retry_in_editor
                      { command =
                          Review_command.command ~target ?base ~direct ()
                      ; hint = ""
                      ; then_ = status
                      })
           ] ))
     | Review_named { command; name; base; direct; model } ->
       decode json ~f:P.Worktree.Listing.of_json (fun listing ->
         review_action
           (cache_worktrees m listing)
           ~command
           (Review_command.resolve listing ~name ~base ~direct ~model))
     | Review_status { review; target } ->
       decode json ~f:P.Git_diff.of_json (fun diff ->
         let review =
           P.Review.scope
             review
             ~root:(P.Git_diff.review_root diff)
             ~own:(P.Git_diff.Target.equal target (Dir None))
         in
         if String.is_empty diff.diff && List.is_empty review.comments
         then
           ( notice
               m
               (sprintf
                  "nothing to review: no changes in %s against %s"
                  (Diff_files.where diff)
                  (Diff_files.against diff))
           , [] )
         else if List.is_empty review.snapshots
         then output m ~title:"Review" (File_approval.render diff review), []
         else
           ( m
           , [ rpc
                 "review_since"
                 ~params:[ "root", P.Json.str diff.root ]
                 ~tag:(Review_since { review; diff })
             ] ))
     | Review_since { review; diff } ->
       decode json ~f:P.Review_since.of_json (fun since ->
         output m ~title:"Review" (File_approval.render ~since diff review), [])
     | Review_started ->
       (* The run's first message shows what started; a busy agent queues it. *)
       (match m.state with
        | Some { running = true; _ } ->
          notice m "queued: it starts when the current run ends", []
        | Some _ | None -> m, [])
     | Abort_done ->
       decode json ~f:decode_restored (fun restored ->
         match restored with
         | [] -> m, []
         | restored ->
           let editor, texts =
             List.fold_map restored ~init:m.editor ~f:restore_pasted
           in
           let joined = String.concat ~sep:"\n\n" texts in
           let text =
             if Editor.is_empty m.editor
             then joined
             else joined ^ "\n\n" ^ Editor.text m.editor
           in
           let count = List.length restored in
           let noun = if count = 1 then "message" else "messages" in
           let m =
             { m with
               editor = Editor.set_text editor text
             ; queued_messages = []
             }
           in
           ( notice m (sprintf "restored %d queued %s to the editor" count noun)
           , [] ))
     | Initial_state ->
       decode json ~f:P.State.of_json (fun state ->
         let m, commands = set_state m state in
         log_block m [ banner m state ], commands)
     | Initial_messages ->
       decode json ~f:(decode_list ~f:P.Message.of_json) (fun messages ->
         follow (add_context_messages m messages), [])
     | Trim_reload ->
       decode json ~f:(decode_list ~f:P.Message.of_json) (fun messages ->
         let m = { m with transcript = Transcript.clear m.transcript } in
         let m =
           match m.state with
           | Some state -> log_block m [ banner m state ]
           | None -> m
         in
         follow (add_context_messages m messages), [])
     | Trim_points_picker ->
       decode json ~f:P.Trim.Point.list_of_json (fun points ->
         trim_picker { m with notice = None } points, [])
     | Message_points how ->
       decode json ~f:P.Message_point.list_of_json (fun points ->
         message_points_picker { m with notice = None } how points, [])
     | Deleted how ->
       decode json ~f:P.Hidden.of_json (fun hidden ->
         ( notice
             m
             (match how, hidden.messages with
              | `Delete, 1 -> "Message deleted: /delete undo brings it back"
              | `Delete, _ ->
                P.Hidden.deleted_label hidden
                ^ " (a reply and its tool results): /delete undo brings them \
                   back"
              | `Undelete, 1 -> "Message restored"
              | `Undelete, n -> sprintf "%d messages restored" n)
         , [] ))
     | Trimmed how ->
       decode json ~f:P.Trim.Freed.of_json (fun { messages; tokens } ->
         let what =
           sprintf
             "%d message%s (%s)"
             messages
             (if messages = 1 then "" else "s")
             (P.Trim.tokens_label tokens)
         in
         ( notice
             m
             (match how with
              | `Trim | `Trim_after ->
                sprintf "trimmed %s: /trim undo brings them back" what
              | `Untrim -> sprintf "%s back in the model's context" what)
         , [] ))
     | Trimmed_shown after ->
       decode json ~f:P.Trim.trimmed_of_json (fun messages ->
         let transcript, found =
           Transcript.show_trimmed m.transcript ~after (Some messages)
         in
         if found
         then { m with transcript }, []
         else notice m "nothing is trimmed: /trim picks a point", [])
     | Reload_messages | Reload_messages_notice _ ->
       let m, commands = reset_session m in
       let m =
         match tag with
         | Reload_messages_notice text -> notice m text
         | _ -> m
       in
       follow m, commands
     | Users_list ->
       decode
         json
         ~f:
           (decode_list ~f:(fun j ->
              match j with
              | `String s -> Ok s
              | _ -> Or_error.error_string "expected a user name"))
         (fun users ->
            ( output
                m
                ~title:"Users"
                (Content.lines
                   (String.concat
                      ~sep:"\n"
                      ("users (/setusr NAME to act as one):"
                       :: List.map users ~f:(fun u -> "  " ^ u))))
            , [] ))
     | User_switched ->
       decode
         json
         ~f:P.Hello_reply.of_json
         (fun
             ({ client_id
              ; namespace
              ; user
              ; superuser = _
              ; features = _
              ; deployed = _
              } as hello)
            ->
            let m, session_commands =
              reset_session
                { m with
                  client_id = Some client_id
                ; namespace
                ; user
                ; sessions = None
                ; known_sessions = Session_link.Known.empty
                ; pasted_text = P.Hello_reply.pasted_text hello
                ; deployed = hello.deployed
                }
            in
            let m =
              notice
                m
                (match Model.acting_as m, namespace with
                 | Some other, _ -> sprintf "acting as %s" other
                 | None, Some own -> sprintf "back to %s" own
                 | None, None -> "switched user")
            in
            ( follow m
            , session_commands
              @ [ rpc "auth_status" ~tag:Auth_refresh
                ; call Forge_status ~tag:Forge_refresh
                ; rpc "get_config" ~tag:Config
                ; rpc "list_sessions" ~tag:Sessions_cache
                ] ))
     | Session_stats ->
       decode json ~f:P.Session_stats.of_json (fun stats ->
         output m ~title:"Session" (format_stats stats), [])
     | Trace ->
       decode json ~f:P.Trace_report.of_json (fun report ->
         output m ~title:"Trace" (Content.lines report.summary), [])
     | Entries_for_fork ->
       decode json ~f:decode_entries (fun (_head, entries) ->
         fork_picker m entries, [])
     | Entries_for_rewind ->
       decode json ~f:decode_entries (fun (_head, entries) ->
         rewind_picker m entries, [])
     | Entries_for_tree ->
       decode json ~f:decode_entries (fun (head, entries) ->
         tree_picker m entries head, [])
     | Export_done ->
       decode
         json
         ~f:(fun j -> P.Json.string_field j "path")
         (fun path -> notice m (sprintf "exported to %s" path), [])
     | Sessions_deleted ->
       decode json ~f:P.Delete_result.of_json (fun result ->
         let severity : Severity.t =
           match result.deleted, result.refused with
           | _, [] -> Info
           | [], _ -> Error
           | _ -> Warn
         in
         let paths =
           List.map result.deleted ~f:(fun (d : P.Delete_result.Deleted.t) ->
             d.path)
         in
         let m = map_sessions_picker m ~f:(Session_selection.remove ~paths) in
         let m =
           match m.sessions with
           | None -> m
           | Some sessions ->
             with_sessions
               m
               (Session_selection.remove
                  (Session_selection.create sessions)
                  ~paths)
                 .sessions
         in
         (* Moved out of a deleted session: as a switch from the picker,
            which closes it. *)
         let m, commands =
           match result.moved_to with
           | None -> m, []
           | Some _ ->
             let m =
               if sessions_picker_shown m then { m with mode = Editing } else m
             in
             reset_session m
         in
         notice ~severity m (P.Delete_result.summary result), commands)
     | Sessions_to_delete args ->
       decode
         json
         ~f:(decode_list ~f:P.Session_summary.of_json)
         (fun sessions ->
            match
              Result.bind
                (Session_selection.resolve sessions args)
                ~f:(Session_selection.deletable ~current:(current_session m))
            with
            | Error e ->
              ( error
                  (restore_command m ("/delete " ^ String.concat ~sep:" " args))
                  e
              , [] )
            | Ok _ when Mode.is_dialog m.mode ->
              warn m "close the current dialog first (Esc)", []
            | Ok found ->
              confirm_delete
                m
                ~back:None
                (Session_selection.create sessions)
                found)
     | Archived_to_delete ->
       decode
         json
         ~f:(decode_list ~f:P.Session_summary.of_json)
         (fun sessions ->
            if Mode.is_dialog m.mode
            then warn m "close the current dialog first (Esc)", []
            else
              confirm_delete_archived
                m
                ~back:None
                (Session_selection.create sessions))
     | Archive_done { name; archived } ->
       notice m (sprintf "%s %s" (archive_verb ~archived) name), []
     | Session_to_archive { arg; archived } ->
       decode
         json
         ~f:(decode_list ~f:P.Session_summary.of_json)
         (archive_resolved m ~arg ~archived)
     | Pin_done { name; pinned } ->
       notice m (sprintf "%s %s" (pin_verb ~pinned) name), []
     | Session_to_pin { arg; pinned } ->
       decode
         json
         ~f:(decode_list ~f:P.Session_summary.of_json)
         (pin_resolved m ~arg ~pinned)
     | (Sessions_refresh | Sessions_cache) when sessions_stale m ->
       m, [ rpc "list_sessions" ~tag:Sessions_refresh ]
     | Sessions_refresh ->
       decode
         json
         ~f:(decode_list ~f:P.Session_summary.of_json)
         (sessions_refreshed m)
     | Auth_refresh ->
       decode json ~f:(decode_list ~f:P.Auth_status.of_json) (fun auth ->
         logins_refreshed { m with auth }, [])
     | Usage_limits { show } ->
       decode json ~f:P.Subscription_usage.of_json (fun usage ->
         let m = logins_refreshed { m with usage_limits = Some usage } in
         if show
         then output m ~title:"Usage" (format_usage m usage), []
         else m, [])
     | Auth_show ->
       decode json ~f:(decode_list ~f:P.Auth_status.of_json) (fun auth ->
         let m = { m with auth } in
         output m ~title:logins_title (format_auth m), [])
     | Auth_login_picker ->
       decode json ~f:(decode_list ~f:P.Auth_status.of_json) (fun auth ->
         login_picker { m with auth }, [])
     | Auth_logout_picker ->
       decode json ~f:(decode_list ~f:P.Auth_status.of_json) (fun auth ->
         logout_picker { m with auth }, [])
     | Share_targets ref_ ->
       decode json ~f:strings (fun users -> share_picker m ~ref_ users, [])
     | Forge_refresh ->
       decode json ~f:P.Forge_account.list_of_json (fun forge ->
         forge_refreshed m forge, [])
     | Prs_picker state ->
       decode json ~f:P.Pr_list.of_json (fun list ->
         prs_picker m ~state list, [])
     | Pr_shown ->
       decode json ~f:P.Pr_detail.of_json (fun detail ->
         ( output
             m
             ~title:(sprintf "Pull request #%d" detail.pr.number)
             (Pr_view.render detail)
         , [] ))
     | Pr_form_defaults { title; generate } ->
       decode json ~f:P.Pr_defaults.of_json (fun defaults ->
         if Mode.is_dialog m.mode
         then warn m "close the current dialog first (Esc), then /pr new", []
         else (
           let form = Pr_form.create ?title defaults in
           let m = { m with mode = Pr_form form; autocomplete = None } in
           if generate
           then draft_pr ~title:(Option.is_none title) m form
           else m, []))
     | Pr_drafted _ ->
       decode json ~f:P.Generated.of_json (fun g ->
         match m.mode with
         | Pr_form form ->
           { m with mode = Pr_form (Pr_form.generated form g) }, []
         | _ -> m, [])
     | Commit_staged { command; commit } -> commit_now m ~command commit
     | Committed { amend } ->
       decode json ~f:P.Git_status.Commit.of_json (fun c ->
         log { m with notice = None } (Commit_command.committed ~amend c), [])
     | Commit_drafted _ ->
       decode json ~f:P.Generated.of_json (fun g -> commit_drafted m g, [])
     | Pushed ->
       decode json ~f:P.Git_status.Push.of_json (fun p ->
         log { m with notice = None } (Commit_command.pushed p), [])
     | Pr_created ->
       decode json ~f:P.Pr_detail.of_json (fun { pr; _ } ->
         let m =
           match m.mode with
           | Pr_form _ -> { m with mode = Editing }
           | _ -> m
         in
         notice m (sprintf "#%d created: %s" pr.number pr.url), [])
     | Pr_checked_out number ->
       decode json ~f:P.Pr_checkout.of_json (fun checkout ->
         pr_checked_out m number checkout, [])
     | Config ->
       decode json ~f:P.Config.of_json (fun config ->
         { m with config = Some config }, [])
     | Config_saved ->
       decode json ~f:P.Config.of_json (fun config ->
         let count = List.length config.scoped_models in
         ( notice
             { m with config = Some config }
             (sprintf "scoped models saved (%d)" count)
         , [] ))
     | Default_saved ->
       decode json ~f:P.Config.of_json (fun config ->
         let model =
           Option.value_map
             config.default_model
             ~default:"?"
             ~f:(format_model_key m)
         in
         let thinking = Option.value config.default_thinking ~default:"?" in
         ( notice
             { m with config = Some config }
             (sprintf "default: %s, thinking %s" model thinking)
         , [] ))
     | Fallback_shown | Fallback_saved _ ->
       decode json ~f:P.Config.of_json (fun config ->
         let m = { m with config = Some config } in
         notice m (fallback_summary m config), [])
     | Snippets_saved text ->
       decode json ~f:P.Config.of_json (fun config ->
         notice { m with config = Some config } text, [])
     | Default_dir_shown | Default_dir_saved _ ->
       decode json ~f:P.Config.of_json (fun config ->
         notice { m with config = Some config } (default_dir_summary config), [])
     | Compaction_shown | Compaction_saved _ ->
       decode json ~f:P.Config.of_json (fun config ->
         ( notice
             { m with config = Some config }
             (Compaction_command.summary config)
         , [] ))
     | Generate_model_shown | Generate_model_saved _ ->
       decode json ~f:P.Config.of_json (fun config ->
         ( notice
             { m with config = Some config }
             (Generate_model_command.summary config)
         , [] ))
     | Approval_model_shown | Approval_model_saved _ ->
       decode json ~f:P.Config.of_json (fun config ->
         ( notice
             { m with config = Some config }
             (Approval_model_command.summary config)
         , [] ))
     | Naming_shown | Naming_saved _ ->
       decode json ~f:P.Config.of_json (fun config ->
         ( notice { m with config = Some config } (Naming_command.summary config)
         , [] ))
     | Default_host_shown | Default_host_saved _ ->
       decode json ~f:P.Config.of_json (fun config ->
         ( notice
             { m with config = Some config }
             (Default_host_command.summary ~hosts:(state_hosts m) config)
         , [] ))
     | Default_budget_shown | Default_budget_saved _ ->
       decode json ~f:P.Config.of_json (fun config ->
         ( notice
             { m with config = Some config }
             (Default_budget_command.summary config)
         , [] ))
     | Auto_archive_shown | Auto_archive_saved _ ->
       decode json ~f:P.Config.of_json (fun config ->
         ( notice
             { m with config = Some config }
             (Auto_archive_command.summary config)
         , [] ))
     | Resume_saved _ ->
       decode json ~f:P.Config.of_json (fun config ->
         ( notice { m with config = Some config } (Resume_command.summary config)
         , [] ))
     | Models_catalog ->
       decode json ~f:(decode_list ~f:P.Model.of_json) (fun models ->
         let m = { m with models } in
         match m.mode with
         | Picker { kind = Models { logged_in_only } as kind; picker } ->
           let picker =
             Picker.set_items
               picker
               (harness_fixes m @ model_items m ~logged_in_only)
           in
           { m with mode = Picker { kind; picker } }, []
         | _ -> m, [])
     | Models_for_scoped ->
       decode json ~f:(decode_list ~f:P.Model.of_json) (fun models ->
         scoped_models_picker { m with models }, [])
     | Models_for_picker query ->
       decode json ~f:(decode_list ~f:P.Model.of_json) (fun models ->
         model_picker { m with models } ~query, [])
     | Models_for_switch arg ->
       decode json ~f:(decode_list ~f:P.Model.of_json) (fun models ->
         switch_model { m with models } arg)
     | Models_after_login provider ->
       decode json ~f:(decode_list ~f:P.Model.of_json) (fun models ->
         let m = { m with models } in
         match
           List.find models ~f:(fun model ->
             String.equal model.provider provider)
         with
         | Some model ->
           ( notice m (sprintf "model set to %s; /model to change" model.key)
           , [ set_model_command model.key ] )
         | None -> m, [])
     | Jobs_picker ->
       decode json ~f:(decode_list ~f:P.Job_info.of_json) (jobs_picker m)
     | Job_output ->
       decode
         json
         ~f:(fun json -> P.Json.string_field json "text")
         (fun text -> output m ~title:"Job output" (Content.lines text), [])
     | Job_started ->
       decode
         json
         ~f:(fun json -> P.Json.string_field json "job_id")
         (fun id ->
            ( notice
                m
                (sprintf
                   "started job %s; /jobs shows it, and its exit is reported \
                    to the agent"
                   id)
            , [] ))
     | Sessions_picker ->
       decode
         json
         ~f:(decode_list ~f:P.Session_summary.of_json)
         (fun sessions ->
            ( sessions_picker m sessions
            , if sessions_stale m
              then [ rpc "list_sessions" ~tag:Sessions_refresh ]
              else [] ))
     | Session_hits ->
       decode json ~f:P.Session_hits.of_json (fun hits ->
         match m.mode with
         | Picker { kind = Sessions _ as kind; picker }
           when Session_search.same_words hits.query (Picker.query picker) ->
           ( { m with
               mode =
                 Picker { kind; picker = Picker.set_content picker (Some hits) }
             }
           , [] )
         | _ -> m, [])
     | Sessions_cache ->
       decode
         json
         ~f:(decode_list ~f:P.Session_summary.of_json)
         (fun sessions -> refresh_autocomplete (with_sessions m sessions))
     | Prefs_history ->
       (* Not worth a word when it is not what we expect. *)
       (match P.Prefs.of_reply json with
        | Error _ -> m, []
        | Ok changes ->
          let m = filter_of_prefs m changes in
          (match
             List.find changes ~f:(fun c -> String.equal c.key history_key)
             |> Option.bind ~f:(fun c -> history_of_json c.value)
           with
           | Some entries -> set_backend_history m entries, []
           | None ->
             (* The first frontend of this user to ask: this machine's. *)
             (match List.take (Editor.history m.editor) history_max with
              | [] -> m, []
              | entries ->
                ( m
                , [ rpc
                      "set_prefs"
                      ~params:
                        (P.Prefs.set_params
                           [ { key = history_key
                             ; value =
                                 Some
                                   (`Array
                                       (List.map entries ~f:(fun s -> `String s)))
                             }
                           ])
                      ~tag:Ignore
                  ] ))))
     | History ->
       decode json ~f:(decode_list ~f:P.Json.to_string_or_error) (fun lines ->
         { m with editor = Editor.set_history m.editor lines }, [])
     | Editor_text ->
       decode json ~f:P.Json.to_string_or_error (fun text ->
         { m with editor = Editor.set_text m.editor text }, [])
     | Dequeued ->
       (match json with
        | `Null -> notice m "nothing queued", []
        | _ ->
          decode
            json
            ~f:(fun j ->
              let%bind.Or_error text = P.Json.string_field j "text" in
              let%map.Or_error pasted =
                P.Json.optional_list_field
                  j
                  "pasted"
                  ~f:P.Json.to_string_or_error
              in
              text, pasted)
            (fun queued ->
               let editor, text = restore_pasted m.editor queued in
               let editor =
                 if Editor.is_empty m.editor
                 then Editor.set_text editor text
                 else
                   Editor.set_text editor (text ^ "\n\n" ^ Editor.text m.editor)
               in
               { m with editor }, []))
     | Paths_for_autocomplete prefix ->
       decode json ~f:(decode_list ~f:P.Json.to_string_or_error) (fun paths ->
         let m =
           { m with
             known_paths =
               List.fold paths ~init:m.known_paths ~f:(fun acc p ->
                 Set.add acc p)
           }
         in
         match m.autocomplete with
         | Some ac
           when (match Autocomplete.source ac with
                 | Autocomplete.Source.Path -> true
                 | _ -> false)
                && String.equal (Autocomplete.prefix ac) prefix ->
           let items =
             List.map paths ~f:(fun p -> Picker.Item.create ~id:p p)
           in
           { m with autocomplete = Some (Autocomplete.set_items ac items) }, []
         | _ -> m, [])
     | Dirs_for_autocomplete prefix ->
       decode json ~f:(decode_list ~f:P.Json.to_string_or_error) (fun dirs ->
         match m.autocomplete with
         | Some ac
           when (match Autocomplete.source ac with
                 | Autocomplete.Source.Directory _ -> true
                 | _ -> false)
                && String.equal (Autocomplete.prefix ac) prefix ->
           let items = List.map dirs ~f:(fun d -> Picker.Item.create ~id:d d) in
           { m with autocomplete = Some (Autocomplete.set_items ac items) }, []
         | _ -> m, []))
;;

let stderr_tail_limit = 20

let is_backend_command = function
  | Command.Rpc _ -> true
  | _ -> false
;;

let block_backend_rpc m cmds =
  if Model.backend_gone m && List.exists cmds ~f:is_backend_command
  then (
    let why =
      match m.connection with
      | Disconnected _ ->
        "not connected: /signin signs in, /connect switches server"
      | Switching _ -> "not connected yet"
      | Connected | Reconnecting _ -> "backend is gone"
    in
    error m why, List.filter cmds ~f:(Fn.non is_backend_command))
  else m, cmds
;;

(* What the session's engine cannot do is refused here, in the backend's
   words, rather than sent. *)
let block_engine_refused m cmds =
  match m.state with
  | None -> m, cmds
  | Some (s : P.State.t) ->
    List.fold cmds ~init:(m, []) ~f:(fun (m, kept) cmd ->
      match cmd with
      | Command.Rpc { method_; params; _ } ->
        (match P.Session_engine.refuse s.engine ~method_ ~params with
         | Some why -> error m why, kept
         | None -> m, cmd :: kept)
      | _ -> m, cmd :: kept)
    |> fun (m, kept) -> m, List.rev kept
;;

(* The last [list_sessions] sent was after this many changes. *)
let note_sessions_asked m cmds =
  if
    List.exists cmds ~f:(function
      | Command.Rpc
          { tag = Sessions_cache | Sessions_refresh | Sessions_picker; _ } ->
        true
      | _ -> false)
  then { m with sessions_asked = m.sessions_changes }, cmds
  else m, cmds
;;

let update m (action : Action.t) =
  if m.quitting
  then m, []
  else (
    let m, cmds =
      match action with
      | Start ->
        (match m.connection with
         | Disconnected _ -> m, [ Command.Load_history ]
         | Connected | Reconnecting _ | Switching _ -> m, start_commands)
      (* The next key press retires the notice it acknowledged; the key's
         own notice, if any, replaces it. *)
      | Key key ->
        (match Keymap.lookup key with
         | Some i -> intent { m with notice = None } i
         | None -> m, [])
      | Intent i -> intent { m with notice = None } i
      | Event e ->
        let m =
          match m.connection, e with
          | Switching s, Notice text ->
            { m with
              connection = Switching { s with notices = text :: s.notices }
            }
          | _ -> m
        in
        let m, cmds = event m e in
        m, cmds @ notify m e
      | Protocol_error text ->
        log ~severity:Error m ("protocol error: " ^ text), []
      | Stderr line ->
        let all = m.stderr_tail @ [ line ] in
        let stderr_tail =
          List.drop all (Int.max 0 (List.length all - stderr_tail_limit))
        in
        log ~severity:Debug { m with stderr_tail } ("backend: " ^ line), []
      | Backend_closed ->
        (match m.connection with
         | Connected -> backend_closed m
         | Switching _ | Disconnected _ -> m, []
         | Reconnecting { attempt; session; _ } ->
           (* An attempt got as far as connecting and then lost the transport
              again; its reply (if any) is now stale. *)
           let attempt = Connection.next_attempt attempt in
           schedule_reconnect
             m
             ~attempt
             ~delay_ms:(Connection.delay_ms ~attempt)
             ~session)
      | Reply (Reconnect generation, result) ->
        reconnect_reply m ~generation result
      | Reply (tag, result) -> reply m tag result
      | Tick ->
        ( { m with
            spinner = m.spinner + 1
          ; notice = Option.bind m.notice ~f:Notice.tick
          }
        , [] )
      | Set_home home -> { m with home = Some home }, []
      | Set_utc_offset utc_offset -> { m with utc_offset }, []
      | Focus focused ->
        { m with terminal_focus = (if focused then Focused else Unfocused) }, []
      | Hello
          ({ client_id; namespace; user; superuser; features = _; deployed = _ }
           as hello) ->
        ( { m with
            client_id = Some client_id
          ; namespace
          ; user
          ; superuser
          ; pasted_text = P.Hello_reply.pasted_text hello
          ; deployed = hello.deployed
          }
        , [] )
      | Server_link link -> { m with server = Some link }, []
      | Relinked { generation; outcome } -> relinked m ~generation outcome
      | Rejected reason -> signed_out m ~reason, []
      | Signin_required why -> ask_browser_signin m ~why, []
      | Signin_code_prompt prompt -> signin_code_prompt m prompt
      | Resize { width; height } -> { m with width; height }, []
    in
    let m, cmds = block_backend_rpc m cmds in
    let m, cmds = block_engine_refused m cmds in
    let m, cmds = note_sessions_asked m cmds in
    maybe_open_pending m, cmds)
;;
