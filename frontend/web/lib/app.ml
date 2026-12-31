open! Core
open! Import

module Auth_purpose = struct
  type t =
    | Refresh
    | Login_picker
    | Logout_picker
    | Show
  [@@deriving sexp_of, equal]
end

module Entries_purpose = struct
  type t =
    | Rewind
    | Tree
  [@@deriving sexp_of, equal]
end

module Users_purpose = struct
  type t =
    | Probe
    | Picker
  [@@deriving sexp_of, equal]
end

module Skills_purpose = struct
  type t =
    | Complete
    | Picker of string
  [@@deriving sexp_of, equal]
end

module Mcp_purpose = struct
  type t =
    | Picker
    | Reconnect
    | Refreshed of string
    | Sign_in_lookup of string
    | Sign_out_lookup of string
    | Auth_changed
  [@@deriving sexp_of, equal]
end

module Forge_reply = struct
  type t =
    | Status
    | Logout of string
    | List of
        { session : string
        ; filter : Pull_requests.Filter.t
        }
    | View of
        { session : string
        ; number : int
        }
    | Defaults of string
    | Created
    | Checkout of
        { session : string
        ; number : int
        }
  [@@deriving sexp_of, equal]
end

module Worktrees_purpose = struct
  type t =
    | Sidebar of int
    | Picker
    | Review_pick
    | Target of
        { command : string
        ; action : Prigh_ui.Worktree_command.Action.t
        }
    | Review_target of
        { command : string
        ; name : string
        ; base : string option
        ; direct : bool
        ; model : string option
        }
  [@@deriving sexp_of, equal]
end

module Trim_purpose = struct
  type t =
    | Picker
    | Before of
        { from_end : int
        ; at : Time_ns.Alternate_sexp.t option
        }
  [@@deriving sexp_of, equal]
end

module Points_purpose = struct
  type t =
    | Delete_picker
    | Trim_after_picker
    | Trim_before of
        { index : int
        ; at : Time_ns.Alternate_sexp.t option
        }
    | Delete of
        { entry : int
        ; index : int
        ; at : Time_ns.Alternate_sexp.t option
        }
    | Trim_after of
        { index : int
        ; last : int
        ; at : Time_ns.Alternate_sexp.t option
        }
  [@@deriving sexp_of, equal]
end

module Reply_tag = struct
  type t =
    | Ignore
    | Show_error
    | State
    | Page of
        { path : string
        ; before : string option (** [None]: the newest page *)
        }
    | Tool_output of
        { agent_id : string option
        ; call_id : string
        }
    | Outline of string
    | Pending
    | Sent of
        { text : string
        ; images : Image.t list
        ; delivery_id : string option [@sexp_drop_if Fn.const true]
        }
    | Steered of
        { agent : string
        ; draft : string
        ; delivery_id : string option [@sexp_drop_if Fn.const true]
        }
    | Sessions
    | Session_hits of int
    | Models
    | Reload_state
    | Subagent of string (** the [subagent] call or agent id *)
    | Subagents
    | Jobs
    | Agent_jobs of int
    | Job_detail of int
    | Automation_saved of int
    | Job_started
    | Auth_status of Auth_purpose.t
    | Paths of string
    | Restored
    | Dequeued
    | Interrupt_requested of string * string
    | Unqueued of string
    | Sessions_deleted
    | Moved_and_deleted of Switch_to.t
    | Archived_set of
        { title : string
        ; archived : bool
        }
    | Pinned_set of
        { title : string
        ; pinned : bool
        }
    | Subagent_finished
    | Refresh_sessions
    | Login_started
    | Notice of string
    | Reminder of
        { command : string
        ; notice : string option
        }
    | Mcp_command of
        { command : string
        ; notice : string
        }
    | Share_targets
    | Login_users of string (** [account_usage] of the login with this ref *)
    | Logins_changed of
        { command : string
        ; notice : string
        }
    | Mcp_settings_loaded
    | Mcp_host_listed
    | Mcp_sign_in_url of
        { source : string
        ; server : string
        }
    | Mcp_signed_out of string
    | Mcp_draft_saved
    | Mcp_pasted
    | Mcp_removed of string
    | Mcp_toggled of string
    | Reconnect of int
    | Config
    | Config_saved of string
    | Fallback_saved
    | Default_dir_saved
    | Default_set of New_default.t
    | Compaction_saved
    | Memory_limits_saved of Memory_limits.Field.t
    | Generate_model_saved
    | Approval_model_saved
    | Naming_saved
    | Auto_archive_saved
    | Default_saved
    | Session_stats
    | Trace
    | Entries of Entries_purpose.t
    | Reload_messages
    | Exported
    | Imported
    | Dir_changed of Dir_change.Target.t
    (** [Missing] asks to create it; the prompt or dialog closes once changed *)
    | Prompt_paths of string
    | Btw of string
    | Users of Users_purpose.t
    | User_switched
    | Skills of
        { place : string
        ; purpose : Skills_purpose.t
        }
    | Mcp of Mcp_purpose.t
    | Worktrees of
        { place : string
        ; purpose : Worktrees_purpose.t
        }
    | Worktree_created of { command : string }
    | Review_checked_out of Code_review.Target.t
    | Worktree_entered of string
    | Worktree_went_back of
        { command : string
        ; home : Session_home.t option
        }
    | Worktree_session of
        { path : string
        ; notice : string
        }
    | Worktree_removed of
        { target : string
        ; force : bool
        }
    | Repo_worktrees of string
    | Plan_switched of Context_menu.Plan.t
    | Plan_entered of Context_menu.Plan.t
    | Mode_set of string
    | Preset_set of string
    | Model_set
    | Filter_saved of string
    | Thinking_set
    | Git_diff
    | Command_prompt of string (** [/review] or [/init] as typed *)
    | Files of Files.Reply.t
    | Code of Code_editor.Reply.t
    | Review of Code_review.Reply.t
    | Sent_with_files of
        { text : string
        ; images : Image.t list
        ; attachments : Files.Attachment.t list
        ; pasted : string list
        ; delivery_id : string option [@sexp_drop_if Fn.const true]
        }
    | Resync of
        { session : string (** its id *)
        ; from : string option
        ; events : int (** [transcript_events] when it was asked for *)
        }
    (** the session's messages after reconnecting, [from] the first one on
        show *)
    | Ui_sent of
        { session : string
        ; call_id : string
        ; component : string
        }
    | Ui_image of
        { session : string
        ; path : string
        }
    | Resync_pending
    | Answer
    (** to a confirmation or a question: asked again when it does not
        reach the agent *)
    | Session_gone of
        { generation : int
        ; session : string
        } (** reconnected, but the backend no longer has [session] *)
    | Forge of Forge_reply.t
    | Prefs
    | Generated of string
    | Git of Git_bar.Reply.t
    | Backups_loaded of { saved : bool }
    | Backup_finished
    | Nix_status of { open_settings : bool }
    | Nix_collected
    | Memory_loaded
    | Usage_loaded
    | Adapters_loaded
    | Adapter_logins_loaded of string option
    (** the picker to open, for an adapter *)
    | Adapter_login_saved of string
    | Adapter_import_found
    | Adapter_imported
    | Instructions_loaded
    | Instruction_saved
    | Instruction_removed
    | Instructions_enabled
    | Memory_saved
    | Memory_forgot
    | Memory_enabled
    | About_you_loaded
    | About_you_saved
    | Trim_points of Trim_purpose.t
    | Trimmed
    | Untrimmed
    | Trimmed_messages of string
    | Message_points of Points_purpose.t
    | Deleted of { entry : int option }
    | Trimmed_after
    | Range_restored of string
    | Hidden_messages of
        { path : string
        ; entry : string
        }
  [@@deriving sexp_of, equal]
end

module Command = struct
  type t =
    | Rpc of
        { method_ : string
        ; params : (string * Json.t) list
        ; tag : Reply_tag.t
        }
    | Reconnect of
        { generation : int
        ; delay_ms : int
        ; session : string option
        }
    | Set_url_session of string
    | Expire_toast of
        { id : int
        ; after_ms : int
        }
    | Search_sessions_later of
        { search : int
        ; after_ms : int
        }
    | Focus of string
    | Clear_text_selection
    | Place_popover
    | Pick_images
    | Downsize_image of
        { image : Image.t
        ; target : Image_size.Target.t
        }
    | Annotate_setup
    | Annotate_undo
    | Annotate_clear
    | Annotate_export
    | Place_menu of Context_menu.Anchor.t
    | Place_field_menu of Context_menu.Anchor.t
    | Edit_field of Field_menu.Item.t option
    | Open_window of string
    | Set_caret of int
    (** the editor's caret, at this byte offset of the draft, once rendered
        (and focused): after text was put in at the caret *)
    | Sign_out
    | Quit_desktop
    | Scroll_change of int
    | Copy of
        { text : string
        ; copied : string
        }
    | Select_message of int
    | Switch_account of Accounts.Account.t
    | Add_account
    | Scroll_chat of int
    | Jump_to_user_message of int
    | Scroll_to_entry of int
    | Scroll_to_bottom
    | Scroll_to_trimmed
    | Scroll_to_hidden of string
    | Scroll_to_message of int
    | Focus_terminal
    | Notify of Prigh_ui.Notify.t
    | Request_notification_permission
    | Set_title of string
    | Files of Files.Page.t
    | Code_editor of Code_editor.Command.t
    | Cache_prefs of Prefs.Change.t list
    | Apply_theme of Theme.t
    | Keep_scroll_position
    (** older messages are being added above: what shows stays in place *)
    | Probe_connection
    (** the socket may have died unnoticed (a suspended page, a new network):
        drop it unless the backend answers soon *)
    | Drop_connection
    | Reload_page of { keep_session : bool }
    (** the connection keeps dropping: load the page again, in this
        session or not *)
    | Auth_failed of string
    (** the backend refused the saved sign-in: the sign-in page, saying this *)
    | Apply_update
    | Remember_temporary of (string * string) option
  [@@deriving sexp_of, equal]
end

module Connection = struct
  type t =
    | Connected
    | Reconnecting of
        { attempt : int
        ; generation : int
        }
  [@@deriving sexp_of, equal]

  let delay_ms ~attempt =
    if attempt <= 0
    then 0
    else Int.min 30_000 (250 * (1 lsl Int.min 10 (attempt - 1)))
  ;;
end

module Toast = Toast
module Drops = Drops

module Action = struct
  type t =
    | Start
    | Hello of Hello_reply.t
    | Saved_login
    | Event of Event.t
    | Protocol_error of string
    | Backend_closed
    | Reply of Reply_tag.t * (Json.t, string) Result.t
    | Tick of Time_ns.t
    | Set_utc_offset of Time_ns.Span.t
    | Set_browser_time_zone of string
    | Set_narrow of bool
    | Code_size of int
    | Set_desktop of bool
    | Set_origin of string
    | Set_browser_shell of bool
    | Quit_desktop
    | Page_hidden of bool
    | Restore_prefs of
        { prefs : Prefs.Change.t list
        ; legacy : bool
        }
    | Set_notification_permission of string
    | Notification_permission of string
    | Copied of string
    | Copy_failed of { secure : bool }
    | Set_draft of string
    | Edit of
        { text : string
        ; cursor : int
        }
    | Send
    | Send_follow_up
    | Retry_delivery of string
    | Edit_delivery of string
    | Dismiss_delivery of string
    | Abort
    | History_older
    | History_newer
    | Complete_move of int
    | Complete_accept of { run : bool }
    | Complete_choose of int
    | Complete_close
    | New_session
    | Set_temporary of bool
    | New_temporary
    (** Ctrl+Shift+O: a new temporary session; on the new-session screen,
        the Temporary chip *)
    | Temporary_menu
    | Keep_session
    | Delete_temporary
    | Leave_keep
    | Leave_delete
    | Switch_session of string
    | Open_session_window of string
    | Follow_session_link of
        { id : string
        ; new_window : bool
        }
    | Ask_delete of string
    | Select_sessions of bool
    | Mark_session of
        { path : string
        ; range : bool
        }
    | Delete_marked
    | Archive_marked of bool
    | Ask_delete_archived
    | Set_archived of
        { path : string
        ; archived : bool
        }
    | Set_pinned of
        { path : string
        ; pinned : bool
        }
    | Toggle_archived
    | Open_control
    | Control_query of string
    | Control_back
    | Control_choose of int
    | Session_nav of
        { from : string
        ; by : int
        }
    | Leave_sidebar
    | Set_model of string
    | Set_thinking of string
    | Set_mode of Session_mode.t
    | Open_chip of Chip.t
    | Open_filter (** the transcript filter's menu; again: closes it *)
    | Filter_press of Filter_menu.Row.t option
    (** a row of the filter's menu (by click), or the one selected (Space) *)
    | Chip_step of int
    | Model_menu_tab of Model_menu.Tab.t
    | Model_menu_step of int (** the next provider along the rail (← →) *)
    | Model_menu_more (** "Show more": the provider's older models *)
    | Model_menu_access (** opens or closes the access menu in its foot *)
    | Open_presets
    | Edit_preset of Preset_editor.t
    | Use_preset of string
    | Save_preset of Model_preset.t
    | Remove_preset of string
    | Model_menu_engine_picker (** Alt+E: the engine picker, by keyboard *)
    | Model_menu_nth of int (** Alt+1…9: the list's Nth model *)
    | Toggle_favourite of string option
    (** stars or unstars the model ([None]: the highlighted one) *)
    | Open_snippets of int option
    | Open_help
    | Open_settings
    | Backup_now
    | Backup_save of
        { enabled : bool
        ; time : string
        }
    | Usage_refresh
    | Adapters_refresh
    | Copy_text of
        { text : string
        ; copied : string
        }
    | Settings_section of Settings_section.t
    | Settings_home
    | Settings_move of Settings_section.Move.t
    | Compact_at_input of string
    | Compact_at_commit
    | Archive_after_input of string
    | Archive_after_commit
    | Set_computer_stop_on_input of bool
    | Computer_stop_keybind_input of string
    | Computer_stop_keybind_commit
    | Computer_stop_keybind_reset
    | Computer_monitor_input of string
    | Computer_monitor_commit
    | Set_computer_monitor of string option
    | Set_default of New_default.t
    | Pick_default of New_default.Picker.t
    | Default_field_input of Default_fields.Which.t * string
    | Default_field_commit of Default_fields.Which.t
    | Switch_number of Switched_off.Key.t * bool
    | Memory_filter of string
    | Memory_limit_input of Memory_limits.Field.t * string
    | Memory_limit_commit of Memory_limits.Field.t
    | Memory_limit_reset of Memory_limits.Field.t
    | Memory_edit of string option
    | Memory_title of string
    | Memory_text of string
    | Memory_save
    | Memory_cancel
    | Memory_forget of string
    | Memory_forget_confirm
    | Memory_forget_cancel
    | Instruction_edit of string option
    | Instruction_title of string
    | Instruction_text of string
    | Instruction_save
    | Instruction_cancel
    | Instruction_remove of string
    | Instruction_remove_confirm
    | Instruction_remove_cancel
    | About_you_field of About_you.Field.t * string
    | About_you_save
    | About_you_revert
    | Mcp_edit of string option
    | Mcp_field of Mcp_page.Field.t
    | Mcp_save
    | Mcp_cancel
    | Mcp_paste
    | Mcp_paste_text of string
    | Mcp_paste_save
    | Mcp_remove of string
    | Mcp_remove_confirm
    | Mcp_remove_cancel
    | Mcp_toggle of string
    | Mcp_show_tools of string
    | Mcp_reconnect
    | Mcp_approve of
        { source : string
        ; server : string
        }
    | Mcp_sign_in of
        { source : string
        ; server : string
        }
    | Mcp_sign_out of
        { source : string
        ; server : string
        }
    | Open_rename
    | Open_subagent_n of int
    | Clock of Time_ns.t
    | Picker_query of string
    | Picker_move of int
    | Picker_accept
    | Picker_choose of string
    | Dialog_input of string
    | Dialog_move of int
    | Dialog_accept
    | Close_dialog
    | Login_choose of int
    | Start_login of string
    | Logout of string
    | Cancel_subagent of string
    | Finish_subagent of string
    | Retry_subagent of string
    | Kill_job of string
    | Inspect_job of string
    | Open_automations
    | Automation_edit of Automation_form.Action.t
    | Dequeue
    | Edit_queued of Recipient.t * Queued.Message.t
    | Interrupt of string * string
    | Remove_queued of Recipient.t * Queued.Message.t
    | Remove_reminder of string
    | New_session_in of string
    | New_worktree
    | New_worktree_input of
        { field : New_worktree.Field.t
        ; text : string
        }
    | Open_worktree of
        { path : string
        ; new_session : bool
        }
    | Ask_remove_worktree of string
    | Remove_worktree of { force : bool }
    | Open_menu of Context_menu.t
    | Open_field_menu of
        { field : Field_menu.Field.t
        ; anchor : Context_menu.Anchor.t
        }
    | Field_menu_move of int
    | Field_menu_select of Field_menu.Item.t
    | Field_menu_choose of Field_menu.Item.t option
    | Close_field_menu
    | Toggle_sidebar
    | Toggle_status_tray
    | Toggle_context_card
    (** the context ring's card: context, cost, compacting (tap; Esc
        closes) *)
    | Toggle_session_card
    | Session_card of Session_card.Action.t
    | Open_subagent_chat of string
    | Close_subagent_chat
    | Subagent_back
    | Subagent_fixed of Subagent_state.Fixed.t
    | Answer_confirm of
        { call_id : string
        ; agent_id : string option
        ; answer : Confirm_prompt.Answer.t
        }
    | Confirm_reason_input of string
    | Send_confirm_reason
    | Cancel_confirm_reason
    | Question of Question_dialog.Action.t
    | Cycle_mode
    | Add_image of Image.t
    | Remove_image of int
    | Paste_text of string
    (** a long paste into the composer ({!Prigh_ui.Pasted_text.is_long}):
          a chip *)
    | Forget_allowed_call of string option
    | Remove_pasted of int
    | Undo_paste
    | Redo_paste
    | Insert_pasted of int (** into [draft], as text *)
    | View_pasted of int
    | Downsize_image of int
    | Downsized of
        { original : Image.t
        ; image : Image.t
        }
    | Downsize_failed of
        { original : Image.t
        ; reason : string
        }
    | Annotate of
        { image : Image.t
        ; target : Annotate.Target.t
        }
    | Annotate_color of string
    | Annotate_size of int
    | Annotate_strokes of int
    | Annotate_undo
    | Annotate_clear
    | Annotate_save
    | Annotated of Image.t
    | Show_toast of
        { text : string
        ; error : bool
        }
    | Dismiss_toast of int
    | Search_sessions of int
    | Update_ready
    | Apply_update
    | Dismiss_update
    | Sign_out
    | Set_accounts of
        { accounts : Accounts.Account.t list
        ; current : Accounts.Account.t option
        }
    | Open_accounts
    | Cycle_verbosity
    | Ui of Ui_event.t
    | Toggle_fold of string
    | Cycle_model of int
    | Cycle_thinking
    | Copy_last
    | Close_btw
    | Dialog_toggle
    | Toggle_scoped of string
    | Dialog_complete
    | Choose_suggestion of int
    | Retry_connection
    | Reload_page of { keep_session : bool }
    | Scroll_chat of int
    | Jump_to_user_message of int
    | Jump_to of Jump.Target.t
    | Jump_older
    | Open_jump_list
    | Ask_trim of Jump.Target.t
    | Show_trimmed of bool
    | Untrim
    | Ask_delete_message of int
    | Ask_trim_after of int
    | Restore_hidden of Hidden.t
    | Restore_range of string
    | Show_hidden of
        { entry : string
        ; show : bool
        }
    | Chat_scrolled of { at_bottom : bool }
    | Jump_to_bottom
    | Run of string
    | Toggle_terminal
    | Close_terminal
    | New_shell
    | Terminal_status of
        { key : string
        ; status : Terminal.Status.t
        }
    | Files of Files.Action.t
    | Code of Code_editor.Action.t
    | Review of Code_review.Action.t
    | Review_pick of Review_picker.Which.t
    | Review_direct of bool
    | Compose_commit
    | Review_checkout
    | Review_worktree of
        { path : string
        ; base : string option
        }
    | Resize of Resize.Action.t
    | Load_older
    | Prefetch_session of string (** a path *)
    | Load_output of string (** a [Fold] key *)
    | Network of bool (** the browser's [online] and [offline] events *)
    | Pr_filter of Pull_requests.Filter.t
    | Pr_open of int
    | Pr_checkout of int
    | New_pr
    | Pr_form of Pr_create.Action.t
    | Preview_accent of string
    | Generate of Generate.Target.t
    | Generate_stop
    | Generate_undo of Generate.Target.t
    | Git of Git_bar.Action.t
  [@@deriving sexp_of]
end

module Model = struct
  type t =
    { connection : Connection.t
    ; generation : int
    ; drops : Drops.t
    ; hello : Hello_reply.t option
    ; saved_login : bool
    ; state : State.t option
    ; chat : Chat.t
    ; sessions : Session_summary.t list
    ; sessions_changes : int
    ; sessions_asked : int
    ; models : Llm.t list
    ; catalogue : Preset_editor.Catalogue.t
    ; auth : Auth_status.t list
    ; share_targets : string list
      (** the other users the user's logins can be shared with *)
    ; login_users : Login_usage.User.t list String.Map.t
      (** by login ref: who used the logins the user shares ([account_usage]) *)
    ; now : Time_ns.t option
    ; utc_offset : Time_ns.Span.t
    ; browser_time_zone : string option
    ; narrow : bool
    ; desktop : bool
    ; origin : string option
    ; browser_shell : bool
    ; field_menu : Field_menu.t option
    ; draft : string
    ; cursor : int
    ; completion : Completion.t option
    ; history : History.t
    ; images : Image.t list
    ; pasted : string list
    ; paste_undo : Paste_undo.t option
    ; downsizing : Image.t list
    ; queue : Queued.t
    ; agent_queues : Agent_queue.t list
    ; confirms : Pending.Confirm.t list
    ; confirm_reason : string option
    ; questions : Question_dialog.t list
    ; dialog : Dialog.t option
    ; cancelled_login : string option
    ; toasts : Toast.t list
    ; next_toast : int
    ; update_ready : bool
    ; sidebar_open : bool
    ; review_drawer : bool
    ; status_tray : bool
    ; context_card : bool (** tapped open: the context ring's card *)
    ; scrolled_up : bool
    ; session_hits : Session_hits.t option
    ; session_search : int
    ; archived_open : bool
    ; agents : Agents.t
    ; verbosity : Prigh_ui.Verbosity.t
    ; folds : String.Set.t
    ; ui : Ui_state.t
    ; transcript_filter : Transcript_filter.t
    ; config : Config.t option
    ; btw : Btw.t option
    ; btw_seq : int
    ; accounts : Accounts.Account.t list
    ; account : Accounts.Account.t option
    ; users : string list option
    ; terminal : Terminal.t
    ; skills : Skills.t
    ; worktrees : Worktrees.t
    ; repo_worktrees : Repo_listings.t
    ; pending : In_flight.t
    ; marks : Session_marks.t
    ; notifications : Page_notify.t
    ; files : Files.t
    ; code : Code_editor.t
    ; review : Code_review.t
    ; review_memory : Review_memory.t
    ; code_size : Code_size.t
    ; model_menu : Model_menu.t
      (** the model chip's menu: its tab, "Show more", the access menu *)
    ; presets : Model_preset.t list
    ; previous_presets : string list
    ; active_preset : string option
    ; favourite_models : string list
      (** starred in the model menu, oldest first (a preference) *)
    ; layout : Resize.t
    ; paging : Paging.t
    ; transcript_events : int
      (** events that changed the transcript: a page asked for before one
          of them may not have it *)
    ; chat_cache : Chat_cache.t
    ; jump : Jump.t
    ; trimmed : Trimmed.t
    ; outputs_loading : String.Set.t (** [Fold] keys *)
    ; session_gone : string option
      (** reconnected to a backend that no longer has this session: its
          transcript stays on show, read-only *)
    ; want_temporary : bool option
    ; leaving : Action.t option
    ; leave_ok : bool
    ; landing : bool
    ; forges : Forges.t
    ; backups : (Backup_status.t, string) Result.t option
    ; backing_up : bool
    ; nix_gc : Nix_gc.t
    ; usage : Usage_page.t
    ; adapters : Adapters_page.t
    ; memory : Memory_notes.t
    ; memory_limits : Memory_limits.t
    ; instructions : Instruction_notes.t
    ; about_you : About_you.t
    ; mcp : Mcp_page.t
    ; compact_at : Compact_at.t
    ; archive_after : Archive_after.t
    ; computer_keybind : Computer_keybind.t
    ; computer_monitor_draft : string option
    ; default_fields : Default_fields.t
    ; switched_off : Switched_off.t
    ; settings_section : Settings_section.t
      (* A phone's settings show the list of sections, not one of them. *)
    ; settings_home : bool
    ; return_to_settings : bool
    ; theme : Theme.t
    ; theme_preview : Theme.t option
    ; prefs : Pref_sync.t
    ; generate : Generate.t
    ; git_bar : Git_bar.t
    ; session_card : Session_card.t
    ; job_seq : int
    ; agent_jobs : Agents.Job.t list
    ; agent_poll : (int * Time_ns.t * bool) option
    ; subagent_chat : string option
    }
  [@@deriving sexp_of]

  (* Every field but the time, so that a new one must be placed: by
     identity, which a field nothing changed keeps. *)
  let same_outside ~transcript a b =
    let { connection
        ; generation
        ; drops
        ; hello
        ; saved_login
        ; share_targets
        ; login_users
        ; state
        ; chat
        ; sessions
        ; sessions_changes
        ; sessions_asked
        ; models
        ; catalogue
        ; auth
        ; now = _
        ; utc_offset
        ; browser_time_zone
        ; narrow
        ; desktop
        ; origin
        ; browser_shell
        ; field_menu
        ; draft = _
        ; cursor = _
        ; completion = _
        ; history
        ; images
        ; pasted
        ; paste_undo = _
        ; downsizing
        ; queue
        ; agent_queues
        ; confirms
        ; confirm_reason
        ; questions
        ; dialog
        ; cancelled_login
        ; toasts
        ; next_toast
        ; update_ready
        ; sidebar_open
        ; review_drawer
        ; status_tray
        ; context_card
        ; scrolled_up
        ; session_hits
        ; session_search
        ; archived_open
        ; agents
        ; verbosity
        ; folds
        ; ui
        ; transcript_filter
        ; config
        ; btw
        ; btw_seq
        ; accounts
        ; account
        ; users
        ; terminal
        ; skills
        ; worktrees
        ; repo_worktrees
        ; pending
        ; marks
        ; notifications
        ; files
        ; review
        ; review_memory
        ; code_size
        ; model_menu
        ; presets
        ; previous_presets
        ; active_preset
        ; favourite_models
        ; layout
        ; paging
        ; transcript_events
        ; chat_cache
        ; jump
        ; trimmed
        ; outputs_loading
        ; session_gone
        ; want_temporary
        ; leaving
        ; leave_ok
        ; landing
        ; forges
        ; backups
        ; backing_up
        ; nix_gc
        ; usage
        ; adapters
        ; memory
        ; memory_limits
        ; instructions
        ; about_you
        ; mcp
        ; compact_at
        ; archive_after
        ; computer_keybind
        ; computer_monitor_draft
        ; default_fields
        ; switched_off
        ; settings_section
        ; settings_home
        ; return_to_settings
        ; theme
        ; theme_preview
        ; prefs
        ; generate
        ; git_bar
        ; session_card
        ; job_seq
        ; agent_jobs
        ; agent_poll
        ; subagent_chat
        ; code
        }
      =
      a
    in
    phys_equal connection b.connection
    && phys_equal generation b.generation
    && phys_equal drops b.drops
    && phys_equal hello b.hello
    && phys_equal saved_login b.saved_login
    && phys_equal share_targets b.share_targets
    && phys_equal login_users b.login_users
    && phys_equal state b.state
    && (transcript || phys_equal chat b.chat)
    && phys_equal sessions b.sessions
    && phys_equal sessions_changes b.sessions_changes
    && phys_equal sessions_asked b.sessions_asked
    && phys_equal models b.models
    && Preset_editor.Catalogue.equal catalogue b.catalogue
    && phys_equal auth b.auth
    && phys_equal utc_offset b.utc_offset
    && phys_equal browser_time_zone b.browser_time_zone
    && phys_equal narrow b.narrow
    && phys_equal desktop b.desktop
    && phys_equal origin b.origin
    && phys_equal browser_shell b.browser_shell
    && phys_equal field_menu b.field_menu
    && phys_equal history b.history
    && phys_equal images b.images
    && phys_equal pasted b.pasted
    && phys_equal code b.code
    && phys_equal downsizing b.downsizing
    && phys_equal queue b.queue
    && phys_equal agent_queues b.agent_queues
    && phys_equal confirms b.confirms
    && phys_equal confirm_reason b.confirm_reason
    && phys_equal questions b.questions
    && phys_equal dialog b.dialog
    && phys_equal cancelled_login b.cancelled_login
    && phys_equal toasts b.toasts
    && phys_equal next_toast b.next_toast
    && phys_equal update_ready b.update_ready
    && phys_equal sidebar_open b.sidebar_open
    && phys_equal review_drawer b.review_drawer
    && phys_equal status_tray b.status_tray
    && phys_equal context_card b.context_card
    && phys_equal scrolled_up b.scrolled_up
    && phys_equal session_hits b.session_hits
    && phys_equal session_search b.session_search
    && phys_equal archived_open b.archived_open
    && phys_equal agents b.agents
    && phys_equal verbosity b.verbosity
    && phys_equal folds b.folds
    && phys_equal ui b.ui
    && phys_equal transcript_filter b.transcript_filter
    && phys_equal config b.config
    && phys_equal btw b.btw
    && phys_equal btw_seq b.btw_seq
    && phys_equal accounts b.accounts
    && phys_equal account b.account
    && phys_equal users b.users
    && phys_equal terminal b.terminal
    && phys_equal skills b.skills
    && phys_equal worktrees b.worktrees
    && phys_equal repo_worktrees b.repo_worktrees
    && phys_equal pending b.pending
    && phys_equal marks b.marks
    && phys_equal notifications b.notifications
    && phys_equal files b.files
    && phys_equal review b.review
    && phys_equal review_memory b.review_memory
    && phys_equal code_size b.code_size
    && phys_equal model_menu b.model_menu
    && phys_equal presets b.presets
    && phys_equal previous_presets b.previous_presets
    && phys_equal active_preset b.active_preset
    && phys_equal favourite_models b.favourite_models
    && phys_equal layout b.layout
    && phys_equal paging b.paging
    && (transcript || phys_equal transcript_events b.transcript_events)
    && (transcript || phys_equal chat_cache b.chat_cache)
    && phys_equal jump b.jump
    && phys_equal trimmed b.trimmed
    && phys_equal outputs_loading b.outputs_loading
    && phys_equal session_gone b.session_gone
    && phys_equal want_temporary b.want_temporary
    && phys_equal leaving b.leaving
    && phys_equal leave_ok b.leave_ok
    && phys_equal landing b.landing
    && phys_equal forges b.forges
    && phys_equal backups b.backups
    && Bool.equal backing_up b.backing_up
    && phys_equal nix_gc b.nix_gc
    && phys_equal usage b.usage
    && phys_equal adapters b.adapters
    && phys_equal memory b.memory
    && phys_equal memory_limits b.memory_limits
    && phys_equal instructions b.instructions
    && phys_equal about_you b.about_you
    && phys_equal mcp b.mcp
    && phys_equal compact_at b.compact_at
    && phys_equal archive_after b.archive_after
    && phys_equal computer_keybind b.computer_keybind
    && phys_equal computer_monitor_draft b.computer_monitor_draft
    && phys_equal default_fields b.default_fields
    && phys_equal switched_off b.switched_off
    && phys_equal settings_section b.settings_section
    && phys_equal settings_home b.settings_home
    && phys_equal return_to_settings b.return_to_settings
    && phys_equal theme b.theme
    && phys_equal theme_preview b.theme_preview
    && phys_equal prefs b.prefs
    && phys_equal generate b.generate
    && phys_equal git_bar b.git_bar
    && phys_equal session_card b.session_card
    && job_seq = b.job_seq
    && phys_equal agent_jobs b.agent_jobs
    && phys_equal agent_poll b.agent_poll
    && phys_equal subagent_chat b.subagent_chat
  ;;

  let same_but_composer a b = same_outside ~transcript:false a b
  let same_but_composer_and_transcript a b = same_outside ~transcript:true a b

  let look t =
    match t.dialog with
    | Some (Picker { kind = Themes; picker }) ->
      (match Picker.selected_item picker with
       | Some item ->
         { t.theme with
           name =
             Option.value (Theme.Name.of_string item.id) ~default:t.theme.name
         }
       | None -> t.theme)
    | Some (Picker { kind = Accents; picker }) ->
      let typed = Theme.Accent.of_string (Picker.query picker) in
      (match Picker.selected_item picker, typed with
       | _, Some (Custom _ as accent) -> { t.theme with accent }
       | Some item, _ ->
         { t.theme with
           accent =
             Option.value
               (Theme.Accent.of_string item.id)
               ~default:t.theme.accent
         }
       | None, _ -> t.theme)
    | _ -> Option.value t.theme_preview ~default:t.theme
  ;;

  let focused t = (t.review.open_ || t.code.open_) && not t.narrow
  let docked t = t.sidebar_open && not (t.narrow || focused t)

  let drawer t =
    if focused t then t.review_drawer else t.narrow && t.sidebar_open
  ;;

  let sidebar_shown t = docked t || drawer t

  let shown t =
    { Resize.Shown.sidebar = docked t
    ; files = t.files.open_
    ; preview = Option.is_some t.files.preview
    ; reviewing = t.review.open_ || (t.code.open_ && t.code.chat)
    ; narrow = t.narrow
    }
  ;;

  let running t =
    match t.state with
    | Some s -> s.running
    | None -> false
  ;;

  let waiting t = not (List.is_empty t.confirms && List.is_empty t.questions)

  let asking t chat =
    Prigh_ui.Activity.asking
      (Chat.activity chat)
      ~confirms:(not (List.is_empty t.confirms))
      ~questions:(not (List.is_empty t.questions))
  ;;

  let activity t = asking t t.chat

  let active t =
    match t.state with
    | Some s ->
      s.running
      || List.exists s.subagents ~f:(fun a -> a.running)
      || List.exists s.jobs ~f:(fun j -> j.running)
    | None -> false
  ;;

  let image_limit t =
    let model =
      match t.pending.model, t.state with
      | Some key, _ ->
        List.find t.models ~f:(fun (m : Llm.t) -> String.equal m.key key)
      | None, Some s -> Some s.model
      | None, None -> None
    in
    Option.bind model ~f:(fun (m : Llm.t) -> m.image_limit)
    |> Option.value ~default:Image_size.default_limit
  ;;

  let image_verdicts t =
    let limit = image_limit t in
    List.map t.images ~f:(Image_size.check limit)
  ;;

  let popup t =
    Option.filter t.completion ~f:(fun c ->
      not (List.is_empty (Completion.items c)))
  ;;

  let poll_agent_jobs t =
    Option.exists t.subagent_chat ~f:(fun id ->
      Option.is_none t.agent_poll
      || Option.exists t.agent_poll ~f:(fun (_, _, pending) -> pending)
      || Agents.running t.agents (Agent id)
      || List.exists t.agent_jobs ~f:(fun j -> j.info.running))
  ;;

  let ticking t =
    Agents.running_agents t.agents + Agents.running_jobs t.agents > 0
    || poll_agent_jobs t
    || (match t.dialog with
        | Some (Inspector d) -> Dialog.Inspector.live d
        | _ -> false)
    || Agents.fetching t.agents
    || (t.pending.messages && t.pending.resync_at_end)
  ;;

  let recipient t : Recipient.t =
    match t.subagent_chat with
    | Some id -> Agent id
    | None -> Main
  ;;

  let interrupt_target t =
    match t.connection, t.state, t.session_gone, recipient t with
    | Connected, Some s, None, Main when s.running ->
      Option.map (Queued.interrupt_id t.queue) ~f:(fun id -> s.session_id, id)
    | _ -> None
  ;;

  let shown_subagent t =
    Option.bind t.subagent_chat ~f:(Agents.find_agent t.agents)
  ;;

  let shown_chat t =
    match shown_subagent t with
    | None -> t.chat
    | Some a ->
      Option.value_map
        (Chat.find_subagent t.chat a.id)
        ~default:Chat.empty
        ~f:(fun s -> s.chat)
  ;;

  let shown_state t =
    match t.state, shown_subagent t with
    | Some s, Some a ->
      let sub = Chat.find_subagent t.chat a.id in
      Some
        (Subagent_state.of_agent
           s
           ~models:t.models
           a
           ~transcript:(Option.map sub ~f:(fun s -> s.chat))
           ~cost_usd:(Option.bind sub ~f:(fun s -> s.cost_usd)))
    | state, _ -> state
  ;;

  let shown_activity t = asking t (shown_chat t)

  let fold t =
    Fold.create
      ~filter:t.transcript_filter
      ~verbosity:t.verbosity
      ~toggled:t.folds
      ()
  ;;

  let message_index t = Message_index.create ~paging:t.paging t.chat

  let context_start t =
    if t.paging.older = 0 then Chat.first t.chat else Chat.first t.chat - 1
  ;;

  let message_menu t n : Context_menu.Message.t option =
    let index = message_index t in
    let menu (_ : Message_index.Span.t) ~reply ~calls text =
      Some
        { Context_menu.Message.reply
        ; calls
        ; text
        ; first = n <= context_start t
        ; newest = [%equal: int option] (Message_index.newest index) (Some n)
        ; running = running t
        ; select = t.narrow
        ; no_edit =
            Option.bind t.state ~f:(fun (s : State.t) ->
              if Session_engine.supports s.engine Context_edit
              then None
              else Some (Session_engine.refusal s.engine Context_edit))
        }
    in
    match
      ( Message_index.span index n
      , List.nth (Chat.entries t.chat) (n - Chat.first t.chat) )
    with
    | Some span, Some (User u) when Option.is_none (Message.User.source u) ->
      let body = Message.User.body u in
      menu
        span
        ~reply:false
        ~calls:0
        (Option.value_map (Skill_message.parse body) ~default:body ~f:(fun s ->
           s.args))
    | Some span, Some (Assistant { message; streaming = false }) ->
      menu
        span
        ~reply:true
        ~calls:
          (List.count message.content ~f:(function
             | Tool_call _ -> true
             | Text _ | Thinking _ | Server_tool _ -> false))
        (List.filter_map message.content ~f:(function
           | Text t when not (String.is_empty (String.strip t)) ->
             Some (String.strip t)
           | Text _ | Thinking _ | Tool_call _ | Server_tool _ -> None)
         |> String.concat ~sep:"\n\n")
    | _ -> None
  ;;

  let model_names t =
    Llm.display_names
      (t.models
       @ List.filter_map
           [ t.state; shown_state t ]
           ~f:(fun s -> Option.map s ~f:(fun (s : State.t) -> s.model)))
  ;;

  let message_time t =
    Message_time.create
      ~now:(Option.value t.now ~default:Time_ns.epoch)
      ~utc_offset:t.utc_offset
  ;;

  let kept_from_deletion t (s : Session_summary.t) =
    let current =
      Option.exists t.state ~f:(fun state -> String.equal state.session_id s.id)
    in
    (* The session you are in counts this tab among its clients. *)
    let others = if current then s.clients - 1 else s.clients in
    if s.running
    then Some "is running: it will be kept (wait for it or stop it first)"
    else if others > 0
    then
      Some
        "is open in another tab or terminal: it will be kept (close it there \
         first)"
    else None
  ;;

  let to_delete t (target : Dialog.Delete_target.t) =
    (match target with
     | Sessions paths ->
       List.filter t.sessions ~f:(fun s ->
         List.mem paths s.path ~equal:String.equal)
     | Archived -> List.filter t.sessions ~f:(fun s -> s.archived))
    |> List.filter ~f:(fun s -> Option.is_none (kept_from_deletion t s))
  ;;

  let moving_to t target : Switch_to.t option =
    let deleted = to_delete t target in
    let gone (s : Session_summary.t) =
      List.exists deleted ~f:(fun d -> String.equal d.path s.path)
    in
    match t.state with
    | Some state
      when List.exists deleted ~f:(fun s -> String.equal s.id state.session_id)
      ->
      let is_current (s : Session_summary.t) =
        String.equal s.id state.session_id
      in
      (* The sidebar's order; the whole list's when it does not show the
         session (filtered out, or archived and folded). *)
      let order =
        let shown =
          Session_list.shown t.sessions ~archived_open:t.archived_open
        in
        if List.exists shown ~f:is_current
        then shown
        else Session_list.shown t.sessions ~archived_open:true
      in
      let index =
        Option.value_map
          (List.findi order ~f:(fun _ s -> is_current s))
          ~default:0
          ~f:fst
      in
      let below = List.find (List.drop order (index + 1)) ~f:(Fn.non gone) in
      let above =
        List.find (List.rev (List.take order index)) ~f:(Fn.non gone)
      in
      Some
        (match Option.first_some below above with
         | Some s -> Session s.path
         | None -> New_session)
    | _ -> None
  ;;
end

let init =
  { Model.connection = Connected
  ; drops = Drops.initial
  ; generation = 0
  ; hello = None
  ; saved_login = false
  ; state = None
  ; chat = Chat.empty
  ; sessions = []
  ; sessions_changes = 0
  ; sessions_asked = 0
  ; models = []
  ; catalogue = Loading
  ; auth = []
  ; share_targets = []
  ; login_users = String.Map.empty
  ; now = None
  ; utc_offset = Time_ns.Span.zero
  ; browser_time_zone = None
  ; narrow = false
  ; desktop = false
  ; origin = None
  ; browser_shell = false
  ; field_menu = None
  ; draft = ""
  ; cursor = 0
  ; completion = None
  ; history = History.empty
  ; images = []
  ; pasted = []
  ; paste_undo = None
  ; downsizing = []
  ; queue = Queued.empty
  ; agent_queues = []
  ; confirms = []
  ; confirm_reason = None
  ; questions = []
  ; dialog = None
  ; cancelled_login = None
  ; toasts = []
  ; next_toast = 0
  ; update_ready = false
  ; sidebar_open = true
  ; status_tray = false
  ; context_card = false
  ; review_drawer = false
  ; scrolled_up = false
  ; session_hits = None
  ; session_search = 0
  ; archived_open = false
  ; agents = Agents.empty
  ; verbosity = Quiet
  ; folds = String.Set.empty
  ; ui = Ui_state.empty
  ; transcript_filter = Transcript_filter.all
  ; config = None
  ; btw = None
  ; btw_seq = 0
  ; accounts = []
  ; account = None
  ; users = None
  ; terminal = Terminal.closed
  ; skills = Skills.empty
  ; worktrees = Worktrees.empty
  ; repo_worktrees = Repo_listings.empty
  ; pending = In_flight.none
  ; marks = Session_marks.empty
  ; notifications = Page_notify.init
  ; files = Files.closed
  ; code = Code_editor.empty
  ; review = Code_review.empty
  ; review_memory = Review_memory.empty
  ; code_size = Code_size.default
  ; model_menu = Model_menu.init
  ; presets = Preset_editor.shipped
  ; previous_presets = Preset_editor.retired
  ; active_preset = None
  ; favourite_models = []
  ; layout = Resize.empty
  ; paging = Paging.all
  ; transcript_events = 0
  ; chat_cache = Chat_cache.empty
  ; jump = Jump.empty
  ; trimmed = Trimmed.empty
  ; outputs_loading = String.Set.empty
  ; session_gone = None
  ; want_temporary = None
  ; leaving = None
  ; leave_ok = false
  ; landing = false
  ; forges = Forges.empty
  ; backups = None
  ; backing_up = false
  ; nix_gc = Nix_gc.empty
  ; usage = Usage_page.empty
  ; adapters = Adapters_page.empty
  ; memory = Memory_notes.empty
  ; memory_limits = Memory_limits.empty
  ; instructions = Instruction_notes.empty
  ; about_you = About_you.empty
  ; mcp = Mcp_page.empty
  ; compact_at = Compact_at.empty
  ; archive_after = Archive_after.empty
  ; computer_keybind = Computer_keybind.empty
  ; computer_monitor_draft = None
  ; default_fields = Default_fields.empty
  ; switched_off = Switched_off.empty
  ; settings_section = Appearance
  ; settings_home = true
  ; return_to_settings = false
  ; theme = Theme.default
  ; theme_preview = None
  ; prefs = Pref_sync.init
  ; generate = Generate.empty
  ; git_bar = Git_bar.empty
  ; session_card = Session_card.default
  ; job_seq = 0
  ; agent_jobs = []
  ; agent_poll = None
  ; subagent_chat = None
  }
;;

let rpc ?(tag = Reply_tag.Show_error) method_ params =
  Command.Rpc { method_; params; tag }
;;

let call ?tag (method_ : Request.Method.t) =
  rpc ?tag (Request.Method.name method_) (Request.Method.params method_)
;;

let str s = `String s

let toast (m : Model.t) ?(error = false) ?replaces ?undo text =
  let toasts, toast =
    Toast.push m.toasts ~id:m.next_toast ?replaces ?undo ~error text
  in
  ( { m with toasts; next_toast = m.next_toast + 1 }
  , match Toast.lifetime_ms toast with
    | None -> []
    | Some after_ms -> [ Command.Expire_toast { id = toast.id; after_ms } ] )
;;

let error m text = toast m ~error:true text

(* What new sessions can run on ([hello]'s engines and adapters). *)
let deployed (m : Model.t) =
  Option.value_map
    m.hello
    ~default:Deployed_engines.harness_only
    ~f:(fun (h : Hello_reply.t) -> h.deployed)
;;

let current_choice (m : Model.t) =
  Option.map m.state ~f:(fun (s : State.t) ->
    Deployed_engines.Choice.of_session s.engine)
;;

(* In a browser there is nothing to quit: the tab is closed instead. *)
let quit_desktop (m : Model.t) =
  if m.desktop
  then m, [ Command.Quit_desktop ]
  else
    toast
      m
      "Close the tab to leave: the session stays in the backend (/signout \
       signs out)."
;;

(* What a trim, or its undo, did to the context: only the latest shows. *)
let context_toast m text =
  toast m ~replaces:[ "Trimmed "; "Back in the context: " ] text
;;

(* At most [max] bytes, cut at a character. *)
let clamp ?(max = 60) text =
  if String.length text <= max
  then text
  else (
    let rec cut i =
      if i > 0 && Char.to_int text.[i] land 0xC0 = 0x80 then cut (i - 1) else i
    in
    String.prefix text (cut (max - 1)) ^ "…")
;;

let drop_toast (m : Model.t) text =
  { m with
    toasts = List.filter m.toasts ~f:(fun t -> not (String.equal t.text text))
  }
;;

(* What a call made while the connection is down says. *)
let not_connected =
  "Not connected to the backend: try again once it reconnects."
;;

let reading_changes = "Reading the changes…"
let reading_review = "Reading the changes to review…"
let focus_editor = Command.Focus "editor"

(* On phones, leave the transcript visible until the user taps the editor. *)
let session_focus (m : Model.t) = if m.narrow then [] else [ focus_editor ]

let startup =
  [ rpc "get_state" [] ~tag:State
  ; rpc "list_models" [] ~tag:Models
  ; rpc "auth_status" [] ~tag:(Auth_status Refresh)
  ; rpc "get_config" [] ~tag:Config
  ; call Forge_status ~tag:(Forge Status)
  ]
;;

let decode (m : Model.t) json of_json ~f =
  match of_json json with
  | Ok value -> f value
  | Error e ->
    error
      m
      (sprintf
         "Could not read the backend's reply: %s. Reload the page; if this \
          persists, prigh-web and the backend may be different versions."
         (Error.to_string_hum e))
;;

let strings json = Json.list json ~f:Json.to_string_or_error

let field json name =
  match json with
  | `Object fields -> List.Assoc.find fields ~equal:String.equal name
  | _ -> None
;;

(* A queued message's pasted texts given back ([dequeue]), or each of
   several's ([abort]'s [restored]): chips again. *)
let restored_pasted json =
  match field json "pasted" with
  | Some (`Array items) ->
    List.concat_map items ~f:(function
      | `String s -> [ s ]
      | `Array _ as texts ->
        Option.value (Or_error.ok (strings texts)) ~default:[]
      | _ -> [])
  | _ -> []
;;

let close_dialog (m : Model.t) =
  (* The filter's menu hangs from its button in a phone's header tray: done
     with it, the tray goes too. *)
  let m =
    match m.dialog with
    | Some (Filter _) when m.status_tray -> { m with status_tray = false }
    | _ -> m
  in
  match m.return_to_settings, m.dialog with
  | ( true
    , Some
        ( Login _
        | Forge_host _
        | Nix_gc_confirm _
        | Import_login_confirm _
        | Login_label _
        | Picker
            { kind =
                ( Compaction_models
                | Generate_models
                | Approval_models
                | Naming_models
                | Adapter_logins _
                | Logins _
                | Defaults _ )
            ; _
            } ) ) ->
    ( { m with
        dialog = Some Settings
      ; return_to_settings = false
      ; theme_preview = None
      }
    , [ Command.Focus "dialog" ] )
  | _, Some (Review_pick p) ->
    ( { m with dialog = None; return_to_settings = false; theme_preview = None }
    , [ Command.Focus
          (match Review_picker.which p with
           | Target -> "review-target-button"
           | Base -> "review-base-button"
           | Since _ when m.review.open_ -> "review-since-button"
           | Since _ -> "files-since-button")
      ] )
  | _, Some (Picker { kind = Menu { target = Review_files _; _ }; _ })
    when m.review.open_ ->
    ( { m with dialog = None; return_to_settings = false; theme_preview = None }
    , [ Command.Focus "review-page" ] )
  | _, Some (Picker { kind = Menu { target = Message n; _ }; _ })
    when Option.is_some (Model.message_menu m n) ->
    ( { m with dialog = None; return_to_settings = false; theme_preview = None }
    , [ Command.Focus (Chat_view.message_id n) ] )
  | _ ->
    ( { m with dialog = None; return_to_settings = false; theme_preview = None }
    , [ focus_editor ] )
;;

let list_subagents = rpc "list_subagents" [] ~tag:Subagents
let list_jobs = rpc "list_jobs" [] ~tag:Jobs

let cancel_btw (m : Model.t) =
  match m.btw with
  | Some { status = Streaming; id; _ } ->
    [ rpc "btw_cancel" [ "btw_id", str id ] ~tag:Ignore ]
  | _ -> []
;;

let cancel_generate (m : Model.t) =
  match m.generate.running with
  | Some r -> [ call (Generate_cancel { gen_id = r.id }) ~tag:Ignore ]
  | None -> []
;;

(* A new session (switched, new, forked) starts from its own messages. *)
(* ---- the file browser and the attachments *)

let review_out (m : Model.t) (outs : Code_review.Out.t list) =
  List.fold outs ~init:(m, []) ~f:(fun (m, cmds) (out : Code_review.Out.t) ->
    match out with
    | Rpc { method_; reply } -> m, cmds @ [ call method_ ~tag:(Review reply) ]
    | Get_diff { reviewed; base; direct } ->
      let diff =
        rpc
          "git_diff"
          (Git_diff.params ?base ~direct ~target:reviewed ())
          ~tag:(Review Diff)
      in
      (* The page's git bar follows the worktree it reviews; a branch that
         is not checked out has none. *)
      (match reviewed with
       | Dir dir when m.review.open_ ->
         let git_bar, outs = Git_bar.watch m.git_bar ~dir in
         ( { m with git_bar }
         , cmds
           @ [ diff ]
           @ List.filter_map outs ~f:(function
             | Rpc { method_; reply } -> Some (call method_ ~tag:(Git reply))
             | Draft_message | Changed | Create_pr _ -> None) )
       | Dir _ | Rev _ -> m, cmds @ [ diff ])
    | Toast { text; error } ->
      let m, more = toast m ~error text in
      m, cmds @ more
    | Focus id -> m, cmds @ [ Command.Focus id ]
    | Clear_text_selection -> m, cmds @ [ Command.Clear_text_selection ]
    | Scroll_change by -> m, cmds @ [ Command.Scroll_change by ])
;;

(* On a phone the review page is a sheet: the sheets it was opened from
   close, or they would stay over it. *)
let with_review (m : Model.t) ((review : Code_review.t), outs) =
  let m =
    if m.narrow && review.open_ && not m.review.open_
    then
      { m with
        files = fst (Files.update m.files Close)
      ; sidebar_open = false
      ; session_card = Session_card.dismiss m.session_card
      }
    else m
  in
  review_out { m with review } outs
;;

let code_out (m : Model.t) (outs : Code_editor.Out.t list) =
  List.fold outs ~init:(m, []) ~f:(fun (m, cmds) (out : Code_editor.Out.t) ->
    match out with
    | Rpc { method_; params; reply } ->
      m, cmds @ [ rpc method_ params ~tag:(Code reply) ]
    | Command c -> m, cmds @ [ Command.Code_editor c ]
    | Toast { text; error } ->
      let m, more = toast m ~error text in
      m, cmds @ more
    | Focus id -> m, cmds @ [ Command.Focus id ]
    | Focus_composer -> m, cmds @ [ focus_editor ]
    | Refresh_changes ->
      let m, more = with_review m (Code_review.refresh m.review) in
      m, cmds @ more
    | Send _ -> m, cmds)
;;

(* The editor mode takes the place of the review page and the file
   browser. *)
let with_code (m : Model.t) ((code : Code_editor.t), outs) =
  let m =
    if code.open_ && not m.code.open_
    then
      { m with
        files = fst (Files.update m.files Close)
      ; review =
          (if m.review.open_
           then fst (Code_review.update m.review Close)
           else m.review)
      ; sidebar_open = m.sidebar_open && not m.narrow
      ; session_card =
          (if m.narrow
           then Session_card.dismiss m.session_card
           else m.session_card)
      }
    else m
  in
  code_out { m with code } outs
;;

let files_out (m : Model.t) (outs : Files.Out.t list) =
  List.fold outs ~init:(m, []) ~f:(fun (m, cmds) (out : Files.Out.t) ->
    match out with
    | Rpc { method_; params; reply } ->
      m, cmds @ [ rpc method_ params ~tag:(Files reply) ]
    | Page page -> m, cmds @ [ Command.Files page ]
    | Toast { text; error } ->
      let m, more = toast m ~error text in
      m, cmds @ more
    | Copy { text; copied } -> m, cmds @ [ Command.Copy { text; copied } ]
    | Insert text ->
      let draft =
        if
          String.is_empty m.draft
          || Char.is_whitespace (String.get m.draft (String.length m.draft - 1))
        then m.draft ^ text ^ " "
        else m.draft ^ " " ^ text ^ " "
      in
      { m with draft; cursor = String.length draft }, cmds @ [ focus_editor ]
    | Focus_editor -> m, cmds @ [ focus_editor ]
    | Edit path ->
      let m, more =
        with_code
          { m with files = fst (Files.update m.files Close) }
          (Code_editor.update m.code (Enter (Some path)))
      in
      m, cmds @ more)
;;

(* What the agent may have changed in the working tree: an edit, a write, a
   command, its own or a subagent's; and a run's end. *)
let rec touches_files (e : Event.t) =
  match e with
  | Tool_end { call; _ } ->
    List.mem
      [ "edit"; "write"; "apply_patch"; "bash" ]
      call.name
      ~equal:String.equal
  | Subagent { event; _ } -> touches_files event
  | Agent_end _ -> true
  | _ -> false
;;

let with_files (m : Model.t) ((files : Files.t), outs) =
  let was_open = m.files.open_ in
  let m =
    if m.narrow && files.open_ && not was_open
    then
      { m with
        sidebar_open = false
      ; session_card = Session_card.dismiss m.session_card
      }
    else m
  in
  let m, cmds = files_out { m with files } outs in
  (* The browser marks what changed: it reads the changes when it opens. *)
  if m.files.open_ && not was_open
  then (
    let m, more = with_review m (Code_review.refresh m.review) in
    m, cmds @ more)
  else m, cmds
;;

let files_where (m : Model.t) =
  Option.map m.state ~f:(fun (state : State.t) ->
    let name, _ = Terminal.where m.terminal state in
    { Files.Where.session = state.session_id
    ; host = state.active_host
    ; host_name = name
    ; cwd = state.cwd
    })
;;

(* ---- the transcript a page at a time *)

let page_rpc path ~before =
  call
    (Get_messages_page
       { session = path; before; from = None; limit = Paging.size })
    ~tag:(Page { path; before })
;;

(* Again what is on show and what came since: from its first message when
   older ones are not loaded, else all of them (or the newest page while the
   first one is still on its way). *)
let resync_from (m : Model.t) =
  if m.pending.messages then None else m.paging.before
;;

let resync_rpc (m : Model.t) (state : State.t) =
  let from = resync_from m in
  let limit =
    if m.pending.messages || Option.is_some from
    then Paging.size
    else Paging.everything
  in
  call
    (Get_messages_page
       { session = state.session_path; before = None; from; limit })
    ~tag:
      (Resync { session = state.session_id; from; events = m.transcript_events })
;;

let session_path (m : Model.t) = Option.map m.state ~f:(fun s -> s.session_path)

let session_id (m : Model.t) =
  Option.value_map m.state ~default:"" ~f:(fun s -> s.session_id)
;;

let is_current (m : Model.t) path =
  Option.equal String.equal (session_path m) (Some path)
;;

(* The transcript we leave stays at hand for coming back to it, its newest
   page forgotten if it changed since it came (it is refreshed then). *)
let keep_chat (m : Model.t) =
  match session_path m with
  (* A temporary session's transcript goes with it. *)
  | Some path when Option.exists m.state ~f:(fun s -> s.temporary) ->
    Chat_cache.remove m.chat_cache path
  | Some path when not m.pending.messages ->
    let paging = { m.paging with loading = false } in
    let entry =
      match Chat_cache.find m.chat_cache path with
      | Some cached
        when phys_equal cached.chat m.chat && Paging.equal cached.paging paging
        -> cached
      | Some _ | None ->
        { Chat_cache.Entry.chat = m.chat; paging; newest = None }
    in
    Chat_cache.set m.chat_cache path entry
  | Some _ | None -> m.chat_cache
;;

(* The newest page of [path], unless on its way. *)
let fetch_newest (m : Model.t) path =
  if Chat_cache.loading m.chat_cache path
  then m, []
  else
    ( { m with chat_cache = Chat_cache.set_loading m.chat_cache path true }
    , [ page_rpc path ~before:None ] )
;;

let subagent_rpc call_id =
  rpc
    "get_subagent"
    [ "id", str call_id; "elide", `True ]
    ~tag:(Subagent call_id)
;;

(* The session's transcript filter, as the backend keeps it. *)
let session_filter (state : State.t) =
  Option.value_map
    state.transcript_filter
    ~default:Transcript_filter.all
    ~f:Transcript_filter.of_string
;;

(* Another frontend changed the session's filter (or ours came back): an
   open menu keeps what the user toggled in it, and Esc puts back the
   session's. *)
let filter_changed (m : Model.t) filter =
  match m.dialog with
  | Some (Filter menu) ->
    let transcript_filter =
      if Transcript_filter.equal m.transcript_filter menu.original
      then filter
      else m.transcript_filter
    in
    { m with
      dialog = Some (Filter { menu with original = filter })
    ; transcript_filter
    }
  | _ -> { m with transcript_filter = filter }
;;

(* ---- the user's preferences (Pref_sync) *)

module Key = Pref_sync.Key

(* Acting as another user, theirs are not ours: ours stay, in this browser
   only, until we are back. *)
let acting_as (m : Model.t) = Option.bind m.hello ~f:Hello_reply.acting_as

let reconnect_fields m =
  Option.value_map (acting_as m) ~default:[] ~f:(fun user ->
    [ "as_user", `String user ])
;;

let saves_prefs (m : Model.t) =
  Pref_sync.saving m.prefs && Option.is_none (acting_as m)
;;

(* Kept in the browser, and on the backend unless it keeps none for us. *)
let save_prefs (m : Model.t) (changes : Prefs.Change.t list) =
  if List.is_empty changes
  then []
  else
    Command.Cache_prefs changes
    ::
    (if saves_prefs m
     then [ rpc "set_prefs" (Prefs.set_params changes) ]
     else [])
;;

let save_pref m key value = save_prefs m [ { Prefs.Change.key; value } ]

let set_state_without_files (m : Model.t) (state : State.t) =
  let chat_cache = keep_chat m in
  let changed =
    match m.state with
    | Some old -> not (String.equal old.session_id state.session_id)
    | None -> true
  in
  let background_changed =
    match m.state with
    | Some old ->
      [ ( not ([%equal: State.Subagent.t list] old.subagents state.subagents)
        , list_subagents )
      ; not ([%equal: State.Job.t list] old.jobs state.jobs), list_jobs
      ]
      |> List.filter_map ~f:(fun (changed, cmd) -> Option.some_if changed cmd)
    | None -> []
  in
  let pending =
    let confirmed key = Option.filter ~f:(Fn.non (String.equal key)) in
    { m.pending with
      model = confirmed state.model.key m.pending.model
    ; thinking =
        Option.bind m.pending.thinking ~f:(fun level ->
          Option.some_if state.model.supports_thinking level)
        |> confirmed state.thinking
    ; mode =
        Option.filter
          m.pending.mode
          ~f:(Fn.non (Session_mode.equal (Session_mode.of_state state)))
    }
  in
  let trim_changed =
    Option.exists m.state ~f:(fun (old : State.t) ->
      not
        ([%equal: Trim.t option] old.trim state.trim
         && [%equal: Hidden.t list] old.hidden state.hidden))
  in
  let m =
    match m.state with
    | _ when changed -> { m with transcript_filter = session_filter state }
    | Some old
      when m.pending.filters > 0
           || [%equal: string option]
                old.transcript_filter
                state.transcript_filter -> m
    | Some _ | None -> filter_changed m (session_filter state)
  in
  let m = { m with state = Some state; pending } in
  if changed
  then (
    let cached = Chat_cache.find chat_cache state.session_path in
    let m, fetch = fetch_newest { m with chat_cache } state.session_path in
    let pending =
      let p =
        In_flight.for_session_switch
          m.pending
          ~messages:(Option.is_none cached)
          ~refreshing:
            (Option.is_some cached
             && Chat_cache.loading m.chat_cache state.session_path)
      in
      let p = In_flight.start_reconcile p ~session_id:state.session_id in
      if Option.is_some cached && List.is_empty fetch
      then In_flight.reconcile_resync_done p ~session_id:state.session_id
      else p
    in
    ( { m with
        pending
      ; chat =
          (match cached with
           | Some c when state.running ->
             Chat.set_running (Chat.missed_output c.chat) true
           | Some c -> Chat.set_running c.chat false
           | None -> Chat.set_running Chat.empty state.running)
      ; paging =
          Option.value_map cached ~default:Paging.all ~f:(fun c -> c.paging)
      ; jump = Jump.empty
      ; trimmed = Trimmed.empty
      ; outputs_loading = String.Set.empty
      ; folds = String.Set.empty
      ; ui = Ui_state.empty
      ; confirms = []
      ; confirm_reason = None
      ; questions = []
      ; queue = Queued.empty
      ; agent_queues = []
      ; dialog = Option.filter m.dialog ~f:(Fn.non Dialog.per_session)
      ; agents = Agents.empty
      ; btw = None
      ; generate = Generate.empty
      ; git_bar = Git_bar.empty
      ; session_card = Session_card.for_session m.session_card
      ; agent_jobs = []
      ; agent_poll = None
      ; subagent_chat = None
      ; completion = None
      ; scrolled_up = false
      ; skills = Skills.empty
      ; worktrees = Worktrees.reset m.worktrees
      ; toasts =
          List.filter m.toasts ~f:(fun t ->
            not (t.error || Option.is_some t.undo))
      ; session_gone = None
      ; want_temporary = None
      ; leaving = None
      ; leave_ok = false
      ; landing = false
      ; field_menu = None
      ; context_card = false
      ; status_tray = false
      ; review_drawer = false
      ; downsizing = []
      ; model_menu = Model_menu.init
      ; active_preset = None
      }
    , cancel_btw m
      @ cancel_generate m
      @ [ Command.Set_url_session state.session_id ]
      @ fetch
      @ (if Option.is_some cached then [ Command.Scroll_to_bottom ] else [])
      @ [ (let check_ids =
             if Option.exists m.hello ~f:Hello_reply.client_message_id
             then In_flight.ids_to_check m.pending ~session_id:state.session_id
             else []
           in
           let params =
             if List.is_empty check_ids
             then []
             else [ "client_message_ids", `Array (List.map check_ids ~f:str) ]
           in
           rpc "get_pending" params ~tag:Pending)
        ; rpc "list_sessions" [] ~tag:Sessions
        ; list_subagents
        ; list_jobs
        ] ))
  else if trim_changed
  then (
    (* The context starts elsewhere: the transcript, which is the context,
       again from the backend. *)
    let path = state.session_path in
    let m, fetch =
      fetch_newest
        { m with chat_cache = Chat_cache.remove m.chat_cache path }
        path
    in
    ( { m with
        chat = Chat.set_running m.chat state.running
      ; jump = Jump.empty
      ; trimmed =
          { m.trimmed with
            shown = Folded
          ; ranges =
              Map.filter_keys m.trimmed.ranges ~f:(fun entry ->
                List.exists state.hidden ~f:(fun h ->
                  String.equal h.entry entry))
          }
      }
    , background_changed @ fetch ))
  else
    { m with chat = Chat.set_running m.chat state.running }, background_changed
;;

let host_label (m : Model.t) (h : Host.t) =
  let here =
    Option.exists m.hello ~f:(fun (hello : Hello_reply.t) ->
      String.equal hello.client_id h.id)
  in
  if here
  then h.name ^ " (this browser)"
  else (
    let ours = Option.map m.state ~f:(fun s -> s.session_id) in
    match h.session_id with
    | Some id when not (Option.equal String.equal ours (Some id)) ->
      sprintf "%s (in %s)" h.name (Option.value h.session_name ~default:id)
    | _ -> h.name)
;;

(* The session's host stays in the list while it is offline (gone, or given
   up on when it stopped answering), dimmed: choosing it says why not. *)
let hosts_list (m : Model.t) (state : State.t) =
  let offline =
    match Active_host.of_state state with
    | Disconnected { id; name } ->
      [ Picker.Item.create
          ~id
          ~detail:"offline: waiting for it to reconnect"
          ~search:(name ^ " " ^ id ^ " offline")
          ~marked:true
          ~dimmed:true
          name
      ]
    | Connected _ | Unset -> []
  in
  Picker.create
    ~title:"Where tools run"
    (List.map state.hosts ~f:(fun h ->
       Picker.Item.create
         ~id:h.id
         ~detail:h.cwd
         ~search:(h.name ^ " " ^ h.id ^ " " ^ h.cwd)
         ~marked:(String.equal h.id state.active_host)
         (host_label m h))
     @ offline)
;;

(* The hosts' menu follows hosts coming and going, keeping what is typed. *)
let refresh_hosts (m : Model.t) =
  match m.dialog, m.state with
  | Some (Popover { chip = Host; picker }), Some state ->
    let picker = Picker.set_query (hosts_list m state) (Picker.query picker) in
    { m with dialog = Some (Popover { chip = Host; picker }) }
  | Some (Picker { kind = Hosts; picker }), Some state ->
    let picker = Picker.set_query (hosts_list m state) (Picker.query picker) in
    { m with dialog = Some (Picker { kind = Hosts; picker }) }
  | _ -> m
;;

let set_state (m : Model.t) (state : State.t) =
  let old_state = m.state in
  let hosts_changed =
    Option.for_all m.state ~f:(fun (old : State.t) ->
      not
        ([%equal: Host.t list] old.hosts state.hosts
         && String.equal old.active_host state.active_host))
  in
  let entered =
    Option.for_all m.state ~f:(fun (old : State.t) ->
      not (String.equal old.session_id state.session_id))
  in
  let m, cmds = set_state_without_files m state in
  (* Another engine, adapter or host lists other models: none of the old
     ones are shown meanwhile. *)
  let m, models =
    match old_state with
    | Some old
      when not
             (String.equal old.engine.engine state.engine.engine
              && [%equal: string option] old.engine.adapter state.engine.adapter
              && (Session_engine.is_harness state.engine
                  || String.equal old.active_host state.active_host)) ->
      ( { m with models = []; catalogue = Loading }
      , [ rpc "list_models" [] ~tag:Models ] )
    | Some _ | None -> m, []
  in
  let m = if hosts_changed then refresh_hosts m else m in
  let m, more = with_files m (Files.set_where m.files (files_where m)) in
  let m =
    { m with
      code =
        Code_editor.set_where
          m.code
          ~session_changed:
            (entered
             || Option.exists old_state ~f:(fun (old : State.t) ->
               not (String.equal old.active_host state.active_host)))
          ~cwd:state.cwd
    }
  in
  let m, review =
    with_review
      m
      (Code_review.set_session
         m.review
         (Some state.session_id)
         ~watching:m.files.open_)
  in
  m, cmds @ models @ more @ review
;;

(* A provider prigh has no login for is a CLI's (Codex, Claude Code), which
   lists only what its own login offers. *)
let logged_in (m : Model.t) provider = Completion.logged_in m.auth provider

let compact_tokens n =
  if n >= 1_000_000
  then
    sprintf
      "%gM"
      (Float.round_decimal ~decimal_digits:1 (Float.of_int n /. 1e6))
  else if n >= 1000
  then sprintf "%dk" (n / 1000)
  else Int.to_string n
;;

let provider_display_name (m : Model.t) id =
  List.find m.auth ~f:(fun (s : Auth_status.t) -> String.equal s.provider id)
  |> Option.value_map ~default:(Session_engine.harness_label id) ~f:(fun s ->
    s.name)
;;

(* Those that can be used first, each provider's together. *)
let models_picker
      ?(query = "")
      ?(title = "Switch model")
      ?(leading = [])
      ?current
      (m : Model.t)
  =
  let current =
    match current with
    | Some current -> current
    | None -> Option.map m.state ~f:(fun (s : State.t) -> s.model.key)
  in
  let known = not (List.is_empty m.auth) in
  let usable (model : Llm.t) = (not known) || logged_in m model.provider in
  let is_current (model : Llm.t) =
    Option.equal String.equal current (Some model.key)
  in
  let models =
    List.filter m.models ~f:(fun (model : Llm.t) ->
      is_current model
      || ((not model.legacy) && not (String.equal model.id "default")))
  in
  let first (model : Llm.t) =
    List.findi m.models ~f:(fun _ (other : Llm.t) ->
      String.equal other.provider model.provider)
    |> Option.value_map ~default:0 ~f:fst
  in
  let models =
    List.stable_sort models ~compare:(fun a b ->
      match Bool.compare (usable b) (usable a) with
      | 0 -> Int.compare (first a) (first b)
      | c -> c)
  in
  let multi_mode = List.length (Engine_mode.deployed_modes (deployed m)) > 1 in
  let items =
    List.map models ~f:(fun model ->
      let label =
        if multi_mode
        then Engine_mode.format_model ~name:model.name ~provider:model.provider
        else model.name
      in
      let provider_name = provider_display_name m model.provider in
      let mode_str =
        let mode = Engine_mode.of_provider model.provider in
        Engine_mode.label mode ^ " " ^ Engine_mode.to_string mode
      in
      let search =
        if multi_mode
        then sprintf "%s @ %s %s %s" model.name mode_str provider_name model.key
        else model.name ^ " " ^ model.provider ^ " " ^ model.key
      in
      Picker.Item.create
        ~id:model.key
        ~detail:
          (sprintf
             "%s%s%s"
             provider_name
             (if model.context_window > 0
              then sprintf ", %s ctx" (compact_tokens model.context_window)
              else "")
             (if usable model then "" else ", not logged in"))
        ~search
        ~marked:(is_current model)
        ~dimmed:(not (usable model))
        label)
  in
  Picker.create ~query ~title (leading @ items)
;;

let model_picker ?query m =
  Dialog.Picker { kind = Models; picker = models_picker ?query m }
;;

let thinking_levels_picker (state : State.t) =
  let levels = Reasoning.rows state.model ~current:state.thinking in
  Picker.create
    ~title:("Thinking level for " ^ state.model.name)
    (List.map levels ~f:(fun r ->
       let detail = Thinking.description r.id in
       Picker.Item.create
         ~id:r.id
         ~detail:(if r.default then detail ^ " · default" else detail)
         ~marked:r.current
         r.label))
;;

let custom_detail (c : Auth_status.Custom.t) =
  sprintf "custom, %s, %s" c.base_url c.api_label
;;

let key_source (s : Auth_status.t) =
  match s.configured with
  | Some { source = "no key"; _ } | None -> "no key"
  | Some c -> "key: " ^ c.source
;;

let is_custom (auth : Auth_status.t list) provider =
  String.equal provider "custom"
  || List.exists auth ~f:(fun s ->
    String.equal s.provider provider && Option.is_some s.custom)
;;

let add_custom_item =
  Picker.Item.create
    ~id:"custom api_key"
    ~detail:
      "add an OpenAI-compatible endpoint (aiproxy, LiteLLM, OpenRouter, vLLM, \
       Ollama…)"
    ~search:"custom openai compatible endpoint"
    "Custom provider"
;;

let login_picker (statuses : Auth_status.t list) ~forges =
  let items =
    List.concat_map statuses ~f:(fun s ->
      List.map s.methods ~f:(fun meth ->
        match s.custom with
        | Some c ->
          Picker.Item.create
            ~id:(s.provider ^ " " ^ meth.method_)
            ~detail:(custom_detail c ^ ", edit")
            ~search:(String.concat ~sep:" " [ s.name; "custom"; c.base_url ])
            s.name
        | None ->
          let configured =
            match s.configured with
            | Some c when String.equal c.method_ meth.method_ ->
              sprintf ", logged in via %s" c.source
            | _ -> ""
          in
          Picker.Item.create
            ~id:(s.provider ^ " " ^ meth.method_)
            ~detail:
              (Prigh_ui.Provider_logins.own_label ~provider:s.name meth.label
               ^ configured)
            ~search:
              (String.concat
                 ~sep:" "
                 [ s.name; s.provider; meth.method_; meth.label ])
            ~marked:(not (String.is_empty configured))
            s.name))
    @ [ add_custom_item ]
    @ Forges.login_items forges
  in
  Dialog.Picker { kind = Login; picker = Picker.create ~title:"Log in" items }
;;

let logout_picker (statuses : Auth_status.t list) ~forges =
  List.filter_map statuses ~f:(fun s ->
    Option.map s.configured ~f:(fun c ->
      Picker.Item.create
        ~id:s.provider
        ~detail:
          (match s.custom with
           | Some custom -> custom_detail custom ^ ", " ^ key_source s
           | None -> sprintf "%s via %s" c.method_ c.source)
        ~search:(s.name ^ " " ^ s.provider)
        s.name))
  @ Forges.logout_items forges
  |> function
  | [] -> None
  | items ->
    Some
      (Dialog.Picker
         { kind = Logout; picker = Picker.create ~title:"Log out" items })
;;

(* The phone sheet yields to a destination. Desktop Activity stays open,
   including when its controls temporarily bring up a dialog. *)
let leave_activity (m : Model.t) =
  if m.narrow
  then Session_card.dismiss m.session_card
  else m.session_card
;;

let open_dialog (m : Model.t) ?(focus = "dialog") dialog =
  ( { m with
      dialog = Some dialog
    ; completion = None
    ; return_to_settings = false
    ; session_card = leave_activity m
    }
  , [ Command.Focus focus ] )
;;

let open_picker m dialog = open_dialog m ~focus:"picker-input" dialog

(* A dialog that needs a list from the backend shows at once, saying that it
   is loading; the reply replaces it (see [loads]). *)
let loading (m : Model.t) title cmds =
  let m, focus = open_dialog m (Loading title) in
  m, focus @ cmds
;;

let superuser (m : Model.t) = Option.exists m.hello ~f:(fun h -> h.superuser)

let composer_engine (m : Model.t) =
  Option.exists m.hello ~f:(fun h ->
    List.mem h.features "engines" ~equal:String.equal)
;;

let fetch_nix_status (m : Model.t) ~open_settings =
  ( { m with nix_gc = Nix_gc.loading m.nix_gc }
  , [ call Nix_store_status ~tag:(Nix_status { open_settings }) ] )
;;

let fetch_adapters ?(refresh = false) (m : Model.t) =
  ( { m with adapters = Adapters_page.loading m.adapters }
  , [ call (List_adapters { refresh }) ~tag:Adapters_loaded ] )
;;

let has_pending_host_models (m : Model.t) =
  List.exists m.models ~f:(fun (model : Llm.t) ->
    Engine_mode.equal (Engine_mode.of_provider model.provider) Host
    && String.equal model.id "default")
;;

let probe_host_if_needed (m : Model.t) mode =
  if Engine_mode.equal mode Host && has_pending_host_models m
  then [ rpc "list_models" [ "probe_host", `True ] ~tag:Models ]
  else []
;;

let probe_preset_catalogue (m : Model.t) =
  let probe = probe_host_if_needed m Host in
  let m =
    if List.is_empty probe then m else { m with catalogue = Probing_host }
  in
  m, probe
;;

let fetch_connections (m : Model.t) =
  if composer_engine m && not m.adapters.loading
  then fetch_adapters m
  else m, []
;;

let fetch_usage (m : Model.t) =
  ( { m with usage = Usage_page.loading m.usage }
  , [ call Usage_limits ~tag:Usage_loaded ] )
;;

(* Settings → Labs: each login's limits and what ran on it, and
   who used the logins the user shares. *)
let fetch_logins_usage (m : Model.t) =
  let m, limits = fetch_usage m in
  let limits = rpc "auth_status" [] ~tag:(Auth_status Refresh) :: limits in
  let shared =
    List.concat_map m.auth ~f:(fun (p : Auth_status.t) ->
      List.filter_map p.accounts ~f:(fun a ->
        Option.some_if
          (Option.is_none a.shared_by && not (List.is_empty a.shared_with))
          (rpc "account_usage" [ "ref", str a.ref_ ] ~tag:(Login_users a.ref_))))
  in
  let m, adapters = fetch_connections m in
  m, limits @ shared @ adapters
;;

let fetch_memory (m : Model.t) =
  ( { m with memory = Memory_notes.loading m.memory }
  , [ call Get_memory ~tag:Memory_loaded ] )
;;

let fetch_instructions (m : Model.t) =
  ( { m with instructions = Instruction_notes.loading m.instructions }
  , [ call Get_custom_instructions ~tag:Instructions_loaded ] )
;;

let fetch_about_you (m : Model.t) =
  ( { m with about_you = About_you.loading m.about_you }
  , [ call Get_user_info ~tag:About_you_loaded ] )
;;

(* The servers in the settings, and how the session's host is doing with
   them and its own. *)
let mcp_lists =
  [ call Get_mcp_settings ~tag:Mcp_settings_loaded
  ; call (List_mcp { reconnect = false }) ~tag:Mcp_host_listed
  ]
;;

let fetch_mcp (m : Model.t) = { m with mcp = Mcp_page.loading m.mcp }, mcp_lists

(* After a change: what is shown stays until the new lists replace it. *)
let refresh_mcp (m : Model.t) = m, mcp_lists

let mcp_save (m : Model.t) =
  let mcp, request = Mcp_page.save m.mcp in
  ( { m with mcp }
  , Option.to_list
      (Option.map request ~f:(fun r -> call r ~tag:Mcp_draft_saved)) )
;;

let mcp_paste_save (m : Model.t) =
  let mcp, request = Mcp_page.save_paste m.mcp in
  ( { m with mcp }
  , Option.to_list (Option.map request ~f:(fun r -> call r ~tag:Mcp_pasted)) )
;;

let mcp_remove (m : Model.t) =
  match m.mcp.removing with
  | None -> m, []
  | Some name ->
    let mcp, request = Mcp_page.remove m.mcp in
    ( { m with mcp }
    , Option.to_list
        (Option.map request ~f:(fun r -> call r ~tag:(Mcp_removed name))) )
;;

(* What a section shows is asked for as it opens. *)
let fetch_section (m : Model.t) : Settings_section.t -> _ = function
  | Memory -> fetch_memory m
  | About_you -> fetch_about_you m
  | Mcp -> fetch_mcp m
  | Custom_instructions -> fetch_instructions m
  | Labs -> fetch_logins_usage m
  | Model_creator ->
    let editor = Some (Preset_editor.create (List.hd m.presets)) in
    let m, adapters =
      fetch_connections { m with model_menu = { m.model_menu with editor } }
    in
    let m, probe = probe_preset_catalogue m in
    m, adapters @ probe
  | Engines when composer_engine m -> fetch_adapters m
  | Engines -> m, []
  | Admin when superuser m ->
    ( { m with backups = None }
    , [ call Backup_status ~tag:(Backups_loaded { saved = false }) ] )
  | Admin
  | Appearance
  | Sessions
  | Models
  | Notifications
  | Tools
  | Git_hosting
  | Nix_store
  | Account -> m, []
;;

(* Superusers see the Nix store there, as it is now; everyone their memory. *)
let open_settings ?(fetch = true) ?section (m : Model.t) =
  let settings_section = Option.value section ~default:m.settings_section in
  let m, cmds =
    open_dialog
      { m with
        compact_at = Compact_at.empty
      ; archive_after = Archive_after.empty
      ; computer_keybind = Computer_keybind.empty
      ; computer_monitor_draft = None
      ; default_fields = Default_fields.empty
      ; memory_limits = Memory_limits.empty
      ; settings_section
      ; settings_home = Option.is_none section
      }
      Settings
  in
  let m, cmds =
    if fetch
    then (
      let m, more = fetch_section m settings_section in
      m, cmds @ more)
    else m, cmds
  in
  if fetch && superuser m
  then (
    let m, fetch = fetch_nix_status m ~open_settings:false in
    m, cmds @ fetch)
  else m, cmds
;;

(* The model is given the memory tool, or not, from its next turn. *)
let set_memory_enabled (m : Model.t) enabled =
  let memory = m.memory in
  let m =
    { m with memory = { memory with memory = { memory.memory with enabled } } }
  in
  let m, cmds =
    toast
      m
      (if enabled
       then "Memory on: the model can save and recall notes"
       else "Memory off: the model no longer sees your notes")
  in
  m, cmds @ [ call (Set_memory_enabled { enabled }) ~tag:Memory_enabled ]
;;

(* The model is given the custom_instructions tool, or not, from its next
   turn; the instructions stay in context either way. *)
let set_instructions_enabled (m : Model.t) enabled =
  let n = m.instructions in
  let m =
    { m with
      instructions = { n with instructions = { n.instructions with enabled } }
    }
  in
  let m, cmds =
    toast
      m
      (if enabled
       then "The model may now add, edit and remove your custom instructions"
       else "The model may no longer change your custom instructions")
  in
  ( m
  , cmds
    @ [ call
          (Set_custom_instructions_enabled { enabled })
          ~tag:Instructions_enabled
      ] )
;;

(* [/settings SECTION]. *)
let settings_command (m : Model.t) arg =
  let sections =
    Settings_section.available
      ~composer:(composer_engine m)
      ~superuser:(superuser m)
      ()
  in
  match Settings_section.of_arg arg with
  | Some section when List.mem sections section ~equal:Settings_section.equal ->
    open_settings ~section m
  | found ->
    let try_ =
      String.concat
        ~sep:", "
        (List.map sections ~f:(fun s -> "/settings " ^ Settings_section.arg s))
    in
    error
      m
      (match found with
       | Some section ->
         sprintf
           "%s is only for superusers: try %s."
           (Settings_section.name section)
           try_
       | None -> sprintf "No settings section %S: try %s." arg try_)
;;

let nix_gc_still_running m =
  error
    m
    "The Nix garbage collection you started is still running: Settings shows \
     how far it got."
;;

let start_nix_gc (m : Model.t) generations =
  if Option.is_some m.nix_gc.collecting
  then nix_gc_still_running m
  else (
    let m, cmds =
      toast
        { m with nix_gc = Nix_gc.start m.nix_gc }
        (String.capitalize (Prigh_ui.Nix_gc_command.starting generations))
    in
    ( m
    , cmds
      @ [ call
            (Nix_store_gc { delete_generations = generations })
            ~tag:Nix_collected
        ] ))
;;

(* [/nix-gc]: Settings, with the store. *)
let nix_gc_command (m : Model.t) rest =
  match Prigh_ui.Nix_gc_command.parse rest with
  | Status -> fetch_nix_status m ~open_settings:true
  | Error e -> error m (String.capitalize e)
  | Collect _ when Option.is_some m.nix_gc.collecting -> nix_gc_still_running m
  | Collect None -> start_nix_gc m None
  | Collect (Some generations) -> open_dialog m (Nix_gc_confirm generations)
;;

let start_login (m : Model.t) ~provider ~method_ =
  let m, cmds = open_dialog m (Login (Login_flow.start provider)) in
  ( m
  , cmds
    @ [ rpc
          "login"
          (("provider", str provider)
           :: Option.value_map method_ ~default:[] ~f:(fun m ->
             [ "method", str m ]))
          ~tag:Login_started
      ] )
;;

(* A custom provider's logout asks what to remove; the others just happen. *)
let logout (m : Model.t) provider =
  if is_custom m.auth provider
  then (
    let m, cmds =
      open_dialog m (Login (Login_flow.start ~purpose:Logout provider))
    in
    m, cmds @ [ rpc "logout" [ "provider", str provider ] ~tag:Login_started ])
  else m, [ rpc "logout" [ "provider", str provider ] ]
;;

(* ---- git hosts ---------------------------------------------------------- *)

let forge_login (m : Model.t) ~host ~kind ~method_ ~again =
  let m, cmds = open_dialog m (Login (Login_flow.start ~forge:again host)) in
  m, cmds @ [ call (Forge_login { host; kind; method_ }) ~tag:Login_started ]
;;

let forge_account_login (m : Model.t) host =
  match Forges.find m.forges host with
  | Some a ->
    forge_login
      m
      ~host:a.host
      ~kind:(Some a.kind)
      ~method_:None
      ~again:(Forge_account.login_arg a)
  | None -> forge_login m ~host ~kind:None ~method_:None ~again:host
;;

let forge_host_dialog (m : Model.t) =
  open_dialog m ~focus:"dialog-input" (Forge_host { input = ""; error = None })
;;

let signing_out host = sprintf "Signing out of %s…" host

let forge_logout (m : Model.t) host =
  let m =
    { m with
      forges = { m.forges with signing_out = Set.add m.forges.signing_out host }
    }
  in
  let m, cmds = toast m (signing_out host) in
  m, cmds @ [ call (Forge_logout host) ~tag:(Forge (Logout host)) ]
;;

(* ---- pull requests ------------------------------------------------------ *)

let list_prs (m : Model.t) (l : Pull_requests.t) =
  let m, cmds = open_picker m (Pulls l) in
  ( m
  , cmds
    @ [ call
          (Pr_list { state = Some (Pull_requests.Filter.to_string l.filter) })
          ~tag:(Forge (List { session = session_id m; filter = l.filter }))
      ] )
;;

let open_pr ?back (m : Model.t) number =
  let m, cmds = open_dialog m (Pull (Pr_page.create ?back number)) in
  ( m
  , cmds
    @ [ call
          (Pr_view number)
          ~tag:(Forge (View { session = session_id m; number }))
      ] )
;;

let new_pr ?back ?dir (m : Model.t) ~title =
  let m, cmds =
    open_dialog m (Pr_create (Pr_create.create ?back ?dir ~title ()))
  in
  ( m
  , cmds @ [ call (Pr_defaults { dir }) ~tag:(Forge (Defaults (session_id m))) ]
  )
;;

let checkout_pr (m : Model.t) number =
  let m, cmds =
    match m.dialog with
    | Some (Pull p) when p.number = number ->
      { m with dialog = Some (Pull { p with checkout = Busy }) }, []
    | _ -> toast m (sprintf "Checking out pull request #%d…" number)
  in
  ( m
  , cmds
    @ [ call
          (Pr_checkout number)
          ~tag:(Forge (Checkout { session = session_id m; number }))
      ] )
;;

let pr_command (m : Model.t) rest =
  match Pull_requests.Command.parse rest with
  | Error usage -> error m usage
  | Ok (List filter) -> list_prs m (Pull_requests.create filter)
  | Ok (View number) -> open_pr m number
  | Ok (New title) -> new_pr m ~title
  | Ok (Checkout number) -> checkout_pr m number
;;

let no_thinking (m : Model.t) (state : State.t) =
  error
    m
    (sprintf
       "%s has no thinking levels: switch to a model that thinks with /model"
       state.model.name)
;;

let current_state (m : Model.t) ~f =
  match m.state with
  | Some state -> f state
  | None -> error m "Not connected yet: wait for the backend."
;;

let open_thinking_picker (m : Model.t) =
  current_state m ~f:(fun state ->
    if Option.is_none (Reasoning.known_default state.model)
    then no_thinking m state
    else
      open_picker
        m
        (Dialog.Picker
           { kind = Thinking; picker = thinking_levels_picker state }))
;;

let set_thinking (m : Model.t) level =
  let level =
    Option.bind m.state ~f:(fun state -> Reasoning.resolve state.model level)
    |> Option.value ~default:(Thinking.normalize level)
  in
  match m.state with
  | Some state when not state.model.supports_thinking -> no_thinking m state
  | Some state
    when not (List.mem (Thinking.options state.model) level ~equal:String.equal)
    -> error m (Thinking.unsupported state.model level)
  | state ->
    let unchanged =
      Option.exists state ~f:(fun s ->
        String.equal (Thinking.normalize s.thinking) level)
    in
    ( (if unchanged
       then m
       else { m with pending = { m.pending with thinking = Some level } })
    , [ rpc "set_thinking" [ "thinking", str level ] ~tag:Thinking_set ] )
;;

(* [login]: on that login ([Some None]: the provider's default); else a
   pinned login carries over to a model of its provider. *)
let set_model ?login (m : Model.t) key =
  let params =
    match login with
    | Some login ->
      Prigh_ui.Provider_logins.set_model_params ~model_key:key login
    | None ->
      ("model", str key)
      ::
      (match
         List.find m.models ~f:(fun model -> String.equal model.key key)
       with
       | Some model ->
         Prigh_ui.Provider_logins.keep_pin m.state ~provider:model.provider
       | None -> [])
  in
  let set = rpc "set_model" params ~tag:Model_set in
  let m =
    match m.state with
    | Some state when String.equal state.model.key key -> m
    | _ -> { m with pending = { m.pending with model = Some key } }
  in
  match List.find m.models ~f:(fun model -> String.equal model.key key) with
  | Some model
    when (not (List.is_empty m.auth)) && not (logged_in m model.provider) ->
    let m, cmds =
      toast
        m
        (sprintf
           "%s needs %s, which is not logged in: /login %s logs in."
           model.name
           model.provider
           model.provider)
    in
    m, set :: cmds
  | _ -> m, [ set ]
;;

let set_draft (m : Model.t) ?cursor draft =
  { m with draft; cursor = Option.value cursor ~default:(String.length draft) }
;;

let complete_draft (m : Model.t) ~skills =
  match
    Completion.compute
      ~skills
      ~snippets:(Option.value_map m.config ~default:[] ~f:(fun c -> c.snippets))
      ~reminders:
        (Option.value_map m.state ~default:[] ~f:(fun s -> s.reminders))
      ~worktrees:
        (Option.value_map
           (Worktrees.listing m.worktrees)
           ~default:[]
           ~f:(fun (l : Worktree.Listing.t) -> l.worktrees))
      ?refs:(Option.map m.review.diff ~f:Git_diff.refs)
      ~engines:(deployed m)
      ~sessions:m.sessions
      ~forges:(Forges.list m.forges)
      ~hosts:(Option.value_map m.state ~default:[] ~f:(fun s -> s.hosts))
      ~users:(Option.value m.users ~default:[])
      ~composer:(composer_engine m)
      ~superuser:(superuser m)
      ~text:m.draft
      ~cursor:m.cursor
      ~models:m.models
      ~auth:m.auth
      ~current_model:(Option.map m.state ~f:(fun s -> s.model.key))
      ()
  with
  | None -> { m with completion = None }, []
  | Some c when Completion.Source.equal (Completion.source c) (Argument File) ->
    (* [/edit]'s files are matched here, over the editor's list of them. *)
    let code, outs = Code_editor.load_index m.code in
    let top =
      let all =
        Prigh_ui.Fuzzy_path.rank ~query:(Completion.prefix c) code.index.files
      in
      Array.to_list (Array.sub all ~pos:0 ~len:(Int.min 50 (Array.length all)))
      |> List.map ~f:(fun (mt : Prigh_ui.Fuzzy_path.Match.t) -> mt.path)
    in
    code_out
      { m with completion = Some (Completion.set_files c top); code }
      outs
  | Some c ->
    (match m.completion with
     | Some old when Completion.same old c -> m, []
     | _ ->
       ( { m with completion = Some c }
       , (match Completion.request c with
          | None -> []
          | Some (method_, params) ->
            [ rpc method_ params ~tag:(Paths (Completion.prefix c)) ]) ))
;;

(* [/skill:] completes the skills listed where the tools run, fetched the
   first time it is typed there. *)
let fetch_skills (m : Model.t) =
  match Skills.place m.state with
  | Some place
    when String.is_prefix m.draft ~prefix:"/skill:"
         && Skills.unknown m.skills ~place ->
    ( { m with skills = Skills.requested ~place }
    , [ call List_skills ~tag:(Skills { place; purpose = Complete }) ] )
  | _ -> m, []
;;

let refresh_completion (m : Model.t) =
  let m, fetch = fetch_skills m in
  let skills =
    Option.bind (Skills.place m.state) ~f:(fun place ->
      Skills.find m.skills ~place)
  in
  let m, cmds = complete_draft m ~skills:(Option.value skills ~default:[]) in
  m, fetch @ cmds
;;

let edit m ?cursor text = refresh_completion (set_draft m ?cursor text)

(* A programmatic edit: the browser would put the caret at the end. *)
let edit_at_caret m ~cursor text =
  let m, cmds = edit m ~cursor text in
  m, cmds @ [ Command.Set_caret cursor ]
;;

let open_control (m : Model.t) =
  match m.dialog with
  | Some (Control _) -> close_dialog m
  | _ ->
    open_dialog
      { m with session_hits = None }
      ~focus:"control-input"
      (Control { root = Control_centre.empty; options = None })
;;

let related_session (m : Model.t) id =
  Option.exists m.state ~f:(fun s ->
    List.exists s.session_ancestors ~f:(fun n -> String.equal n.id id)
    || List.exists s.session_tree ~f:(fun n -> String.equal n.id id))
;;

(* The sidebar omits hidden sessions. Only pass session IDs or their
   displayed prefixes to the backend, never paths from message text. *)
let session_key id =
  Int.between (String.length id) ~low:8 ~high:16
  && String.for_all id ~f:Char.is_hex_digit
;;

let switch_session (m : Model.t) path =
  let m =
    { m with
      sidebar_open = m.sidebar_open && not m.narrow
    ; review_drawer = false
    }
  in
  let current = Option.map m.state ~f:(fun s -> s.session_path) in
  if
    Option.is_none m.pending.session
    && (Option.equal String.equal current (Some path)
        || String.equal (session_id m) path)
  then m, session_focus m
  else (
    (* Hidden sessions are addressed by id. Cache the page under its path
       once the switch returns that path. *)
    let m, fetch =
      if session_key path || related_session m path
      then m, []
      else fetch_newest m path
    in
    ( { m with pending = { m.pending with session = Some (Switching path) } }
    , [ rpc "switch_session" [ "path", str path ] ~tag:Reload_state ]
      @ fetch
      @ session_focus m ))
;;

let missing_link id closest =
  sprintf
    "No session %s: it was deleted, or it is not yours. %s"
    id
    (match closest with
     | Some (s : Session_summary.t) ->
       sprintf
         "Did you mean %s (%s)?"
         (String.prefix s.id 8)
         (Session_link.title s)
     | None -> "The sidebar lists your sessions.")
;;

let follow_session_link (m : Model.t) ~id ~new_window =
  match Session_link.Known.find (Session_link.Known.create m.sessions) id with
  | Found s when new_window -> m, [ Command.Open_window s.id ]
  | Found s -> switch_session m s.path
  | Ambiguous many ->
    error
      m
      (sprintf
         "Session %s is ambiguous: %s. Pick it in the sidebar."
         id
         (String.concat
            ~sep:", "
            (List.map many ~f:(fun (s : Session_summary.t) ->
               sprintf "%s (%s)" s.id (Session_link.title s)))))
  | Missing _ when session_key id || related_session m id ->
    let id = String.lowercase id in
    if new_window then m, [ Command.Open_window id ] else switch_session m id
  | Missing { closest } -> error m (missing_link id closest)
;;

(* Deleting the session we are in moves us first: the backend does both in
   the one request, which this shows as a switch ([switch_session] or
   [new_session]) under way. *)
let moving_for_deletion (m : Model.t) (switch_to : Switch_to.t) =
  let m =
    { m with
      sidebar_open = m.sidebar_open && not m.narrow
    ; review_drawer = false
    }
  in
  match switch_to with
  | Session path ->
    let m, fetch = fetch_newest m path in
    ( { m with pending = { m.pending with session = Some (Switching path) } }
    , fetch @ session_focus m )
  | New_session ->
    ( { m with pending = { m.pending with session = Some Starting } }
    , session_focus m )
;;

(* The backend kept us where we were (the session was refused after all). *)
let not_moving (m : Model.t) (switch_to : Switch_to.t) =
  let ours =
    match m.pending.session, switch_to with
    | Some (Switching path), Session target -> String.equal path target
    | Some Starting, New_session -> true
    | _ -> false
  in
  if ours then { m with pending = { m.pending with session = None } } else m
;;

(* The sidebar's sessions in the order it shows them. *)
let shown_sessions (m : Model.t) =
  Session_list.shown m.sessions ~archived_open:m.archived_open
;;

(* What is known of the repositories' worktrees: the session's own
   repository's, then the others'. *)
let worktree_listings (m : Model.t) =
  Option.to_list (Worktrees.listing m.worktrees)
  @ Repo_listings.listings m.repo_worktrees
;;

let session_order (m : Model.t) =
  List.map (shown_sessions m) ~f:(fun (s : Session_summary.t) -> s.path)
;;

let find_session_by_path (m : Model.t) path =
  List.find m.sessions ~f:(fun s -> String.equal s.path path)
;;

(* A path, an id, a unique id prefix or a name, as /archive and /delete take. *)
let find_session (m : Model.t) key =
  let key = String.strip key in
  let exactly =
    List.filter m.sessions ~f:(fun (s : Session_summary.t) ->
      String.equal s.path key
      || String.equal s.id key
      || Option.exists s.name ~f:(String.equal key))
  in
  let candidates =
    match exactly with
    | [] ->
      List.filter m.sessions ~f:(fun (s : Session_summary.t) ->
        String.is_prefix s.id ~prefix:key)
    | exactly -> exactly
  in
  match candidates with
  | [ s ] -> Ok s
  | [] ->
    Error
      (sprintf
         "No session “%s”: give its name, id or path (Ctrl+K searches them)."
         key)
  | several ->
    Error
      (sprintf
         "“%s” matches %d sessions (%s): give more of the id."
         key
         (List.length several)
         (String.concat
            ~sep:", "
            (List.map (List.take several 3) ~f:(fun (s : Session_summary.t) ->
               String.prefix s.id 8))))
;;

let set_archived (m : Model.t) (s : Session_summary.t) ~archived =
  if archived && s.running
  then
    error
      m
      (sprintf
         "“%s” is running: wait for it or stop it (Esc in it) before archiving."
         (Session_list.title s))
  else
    ( { m with
        sessions =
          List.map m.sessions ~f:(fun (x : Session_summary.t) ->
            if String.equal x.path s.path
            then
              { x with
                archived
              ; pinned =
                  (if archived
                   then Option.map x.pinned ~f:(fun _ -> false)
                   else x.pinned)
              }
            else x)
      }
    , [ call
          (Set_archived { path = s.path; archived })
          ~tag:(Archived_set { title = Session_list.title s; archived })
      ] )
;;

let cannot_pin = "This backend can't pin sessions: update it to pin."

(* Pinning unarchives; archiving unpins (as the backend does). *)
let set_pinned (m : Model.t) (s : Session_summary.t) ~pinned =
  match s.pinned with
  | None -> error m cannot_pin
  | Some _ ->
    ( { m with
        sessions =
          List.map m.sessions ~f:(fun (x : Session_summary.t) ->
            if String.equal x.path s.path
            then
              { x with
                pinned = Some pinned
              ; archived = x.archived && not pinned
              }
            else x)
      }
    , [ call
          (Set_pinned { path = s.path; pinned })
          ~tag:(Pinned_set { title = Session_list.title s; pinned })
      ] )
;;

let ask_delete (m : Model.t) paths =
  match paths with
  | [] -> toast m "Select the sessions to delete first (click them)."
  | paths -> open_dialog m (Delete (Sessions paths))
;;

let ask_delete_archived (m : Model.t) =
  if List.exists m.sessions ~f:(fun s -> s.archived)
  then open_dialog m (Delete Archived)
  else toast m "There are no archived sessions."
;;

(* A new session (or a clone, a fork) is on its way: the chat says so. *)
let starting (m : Model.t) =
  { m with pending = { m.pending with session = Some Starting } }
;;

(* The keyboard through the sidebar's (filtered) sessions: down from the
   search to the first, up from the first back to the search. *)
let session_nav (m : Model.t) ~from ~by =
  let ids = List.map (shown_sessions m) ~f:(fun s -> s.id) in
  let index =
    Option.value_map
      (List.findi ids ~f:(fun _ id -> String.equal id from))
      ~default:(-1)
      ~f:fst
  in
  let target = index + by in
  if target < 0
  then m, [ Command.Focus "control-open" ]
  else (
    match List.nth ids (Int.min target (List.length ids - 1)) with
    | Some id -> m, [ Command.Focus (Session_list.dom_id id) ]
    | None -> m, [])
;;

let open_rename (m : Model.t) =
  let name =
    Option.value_map m.state ~default:"" ~f:(fun s ->
      Option.value s.session_name ~default:"")
  in
  open_dialog m ~focus:"dialog-input" (Rename name)
;;

let fetch_prefs (m : Model.t) =
  match acting_as m with
  | Some _ -> []
  | None -> [ rpc "get_prefs" (Prefs.get_params ~keys:Key.all) ~tag:Prefs ]
;;

(* A preference from the browser's cache, the backend or another of the
   user's frontends. Whether the terminal is open follows only at [startup]:
   another browser opening its own is no reason to open ours. *)
let apply_pref (m : Model.t) ~startup ({ key; value } : Prefs.Change.t) =
  let string =
    match value with
    | Some (`String s) -> Some s
    | _ -> None
  in
  if String.equal key Key.theme
  then
    { m with
      theme =
        { m.theme with
          name =
            Option.value
              (Option.bind string ~f:Theme.Name.of_string)
              ~default:Theme.default.name
        }
    }
  else if String.equal key Key.accent
  then
    { m with
      theme =
        { m.theme with
          accent =
            Option.value
              (Option.bind string ~f:Theme.Accent.of_string)
              ~default:Theme.default.accent
        }
    }
  else if String.equal key Key.radius
  then
    { m with
      theme =
        { m.theme with
          radius =
            Option.value
              (Option.bind string ~f:Theme.Radius.of_string)
              ~default:Theme.default.radius
        }
    }
  else if String.equal key Key.sans
  then
    { m with
      theme =
        { m.theme with
          sans =
            Option.value
              (Option.bind string ~f:Theme.Sans.of_string)
              ~default:Theme.default.sans
        }
    }
  else if String.equal key Key.mono
  then
    { m with
      theme =
        { m.theme with
          mono =
            Option.value
              (Option.bind string ~f:Theme.Mono.of_string)
              ~default:Theme.default.mono
        }
    }
  else if String.equal key Key.verbosity
  then (
    let verbosity =
      Option.value
        (List.find Prigh_ui.Verbosity.all ~f:(fun v ->
           Option.equal String.equal string (Some (Prigh_ui.Verbosity.name v))))
        ~default:Quiet
    in
    if Prigh_ui.Verbosity.equal verbosity m.verbosity
    then m
    else { m with verbosity; folds = String.Set.empty })
  else if String.equal key Key.notify
  then (
    let enabled =
      match value with
      | Some `False -> false
      | _ -> true
    in
    { m with notifications = { m.notifications with enabled } })
  else if String.equal key Key.history
  then
    if History.browsing m.history
    then m
    else (
      let entries =
        match value with
        | Some (`Array items) ->
          List.filter_map items ~f:(function
            | `String s -> Some s
            | _ -> None)
        | _ -> []
      in
      { m with history = History.of_list entries })
  else if String.equal key Key.review
  then { m with review_memory = Review_memory.of_json value }
  else if String.equal key Key.code_size
  then
    { m with
      code_size =
        Option.value
          (Option.bind string ~f:Code_size.of_name)
          ~default:Code_size.default
    }
  else if String.equal key Key.model_presets
  then (
    let presets, previous_presets = Preset_editor.restore value in
    { m with presets; previous_presets })
  else if String.equal key Key.favourite_models
  then (
    let favourite_models =
      match value with
      | Some (`Array items) ->
        List.filter_map items ~f:(function
          | `String s -> Some s
          | _ -> None)
      | _ -> []
    in
    { m with favourite_models })
  else if String.equal key Key.terminal_open
  then
    if startup
    then (
      let open_ = Option.exists value ~f:(Json.equal `True) in
      { m with terminal = { m.terminal with open_ } })
    else m
  else (
    match
      List.find Resize.Handle.all ~f:(fun h ->
        String.equal (Resize.Handle.pref_key h) key)
    with
    | Some h ->
      let size =
        match value with
        | Some (`Number n) -> Int.of_string_opt n
        | _ -> None
      in
      let layout, _ =
        Resize.update m.layout (Model.shown m) (Restore [ h, size ])
      in
      { m with layout }
    | None -> m)
;;

let apply_prefs m ~startup changes =
  List.fold changes ~init:m ~f:(apply_pref ~startup)
;;

let prefs_loaded (m : Model.t) changes =
  let startup = Pref_sync.Remote.equal m.prefs.remote Unknown in
  let prefs, applied, upload = Pref_sync.loaded m.prefs changes in
  let m = apply_prefs { m with prefs } ~startup applied in
  (* The page may show another account's, from the browser's cache. *)
  ( m
  , Command.Apply_theme (Model.look m)
    :: Command.Cache_prefs applied
    ::
    (if List.is_empty upload
     then []
     else [ rpc "set_prefs" (Prefs.set_params upload) ]) )
;;

let theme_changes (theme : Theme.t) =
  [ { Prefs.Change.key = Key.theme
    ; value = Some (`String (Theme.Name.to_string theme.name))
    }
  ; { key = Key.accent
    ; value = Some (`String (Theme.Accent.to_string theme.accent))
    }
  ; { key = Key.radius
    ; value = Some (`String (Theme.Radius.to_string theme.radius))
    }
  ; { key = Key.sans; value = Some (`String (Theme.Sans.to_string theme.sans)) }
  ; { key = Key.mono; value = Some (`String (Theme.Mono.to_string theme.mono)) }
  ]
;;

let set_theme (m : Model.t) (theme : Theme.t) ~replaces ~notice =
  let m = { m with theme; theme_preview = None } in
  let m, cmds = toast m ~replaces notice in
  m, save_prefs m (theme_changes theme) @ cmds
;;

let theme_picker (m : Model.t) =
  Dialog.Picker
    { kind = Themes
    ; picker =
        Picker.create
          ~title:"Theme"
          (List.map Theme.Name.all ~f:(fun n ->
             Picker.Item.create
               ~id:(Theme.Name.to_string n)
               ~detail:(Theme.Name.describe n)
               ~marked:(Theme.Name.equal n m.theme.name)
               (String.capitalize (Theme.Name.to_string n))))
    }
;;

let accent_picker (m : Model.t) =
  let custom =
    match m.theme.accent with
    | Custom _ as accent -> [ accent ]
    | Preset _ -> []
  in
  Dialog.Picker
    { kind = Accents
    ; picker =
        Picker.create
          ~title:"Accent colour (or type #rrggbb)"
          (List.map (Theme.Accent.all_presets @ custom) ~f:(fun a ->
             Picker.Item.create
               ~id:(Theme.Accent.to_string a)
               ~marked:(Theme.Accent.equal a m.theme.accent)
               (match a with
                | Preset p ->
                  String.capitalize (Theme.Accent.Preset.to_string p)
                | Custom hex -> "Custom " ^ hex)))
    }
;;

let theme_named (m : Model.t) name =
  match Theme.Name.of_string name with
  | Some n ->
    set_theme
      m
      { m.theme with name = n }
      ~replaces:[ "Theme: " ]
      ~notice:
        (sprintf
           "Theme: %s, %s"
           (Theme.Name.to_string n)
           (Theme.Name.describe n))
  | None ->
    error
      m
      (sprintf
         "Unknown theme “%s”: use original, dark or light (/theme picks one)."
         name)
;;

let accent_named (m : Model.t) name =
  match Theme.Accent.of_string name with
  | Some accent ->
    set_theme
      m
      { m.theme with accent }
      ~replaces:[ "Accent: " ]
      ~notice:(sprintf "Accent: %s" (Theme.Accent.to_string accent))
  | None ->
    error
      m
      (sprintf
         "Unknown accent “%s”: use orange, blue, green, purple, pink, teal, \
          yellow or a colour like #3b82f6 (/accent picks one)."
         name)
;;

(* [/corners], [/font], [/code-font]: [name] among [all]'s, or the
   settings' appearance section to see them. *)
let look_named
      (m : Model.t)
      name
      ~command
      ~what
      ~all
      ~to_string
      ~of_string
      ~describe
      ~set
  =
  if String.is_empty (String.strip name)
  then open_settings ~section:Settings_section.Appearance m
  else (
    match of_string name with
    | Some v ->
      set_theme
        m
        (set m.theme v)
        ~replaces:[ what ^ ": " ]
        ~notice:(sprintf "%s: %s, %s" what (to_string v) (describe v))
    | None ->
      error
        m
        (sprintf
           "Unknown %s “%s”: use %s (/%s alone shows them in the settings)."
           (String.lowercase what)
           name
           (match List.rev_map all ~f:to_string with
            | last :: (_ :: _ as rest) ->
              String.concat ~sep:", " (List.rev rest) ^ " or " ^ last
            | names -> String.concat names)
           command))
;;

let corners_named m name =
  look_named
    m
    name
    ~command:"corners"
    ~what:"Corners"
    ~all:Theme.Radius.all
    ~to_string:Theme.Radius.to_string
    ~of_string:Theme.Radius.of_string
    ~describe:Theme.Radius.describe
    ~set:(fun t radius -> { t with radius })
;;

let font_named m name =
  look_named
    m
    name
    ~command:"font"
    ~what:"Font"
    ~all:Theme.Sans.all
    ~to_string:Theme.Sans.to_string
    ~of_string:Theme.Sans.of_string
    ~describe:Theme.Sans.describe
    ~set:(fun t sans -> { t with sans })
;;

let code_font_named m name =
  look_named
    m
    name
    ~command:"code-font"
    ~what:"Code font"
    ~all:Theme.Mono.all
    ~to_string:Theme.Mono.to_string
    ~of_string:Theme.Mono.of_string
    ~describe:Theme.Mono.describe
    ~set:(fun t mono -> { t with mono })
;;

(* ---- the terminal panel *)

let with_terminal (m : Model.t) ~f = { m with terminal = f m.terminal }

(* The shell takes the keyboard (Ctrl+` gives it back); on a phone the panel
   covers the page, the sidebar's drawer included. *)
(* [/terminal DIR]: a shell of its own there, for this session; [None]:
   the session's own again. *)
let with_terminal_dir (m : Model.t) dir =
  match m.state with
  | None -> m
  | Some state -> with_terminal m ~f:(fun t -> Terminal.set_dir t state dir)
;;

let open_terminal (m : Model.t) =
  ( { m with
      terminal = { m.terminal with open_ = true }
    ; sidebar_open = m.sidebar_open && not m.narrow
    ; review_drawer = false
    ; session_card =
        (if m.narrow
         then Session_card.dismiss m.session_card
         else m.session_card)
    }
  , (if m.terminal.open_ then [] else save_pref m Key.terminal_open (Some `True))
    @ [ Command.Focus_terminal ] )
;;

let close_terminal (m : Model.t) =
  ( with_terminal m ~f:(fun t -> { t with open_ = false })
  , save_pref m Key.terminal_open None @ [ focus_editor ] )
;;

let new_shell (m : Model.t) =
  ( with_terminal m ~f:(fun t ->
      { t with open_ = true; generation = t.generation + 1 })
  , [ Command.Focus_terminal ] )
;;

(* ---- subagents and jobs *)

let now_of (m : Model.t) = Option.value m.now ~default:Time_ns.epoch
let with_agents (m : Model.t) ~f = { m with agents = f m.agents }

(* Subagents' transcripts come with their calls (events, or [get_subagent]
   after a reload); those of calls not loaded, and nested ones, are fetched
   when shown. *)
let fetch_transcript (m : Model.t) id =
  let wanted =
    Agents.lineage m.agents id
    |> List.filter ~f:(fun (a : Agents.Agent.t) ->
      Option.is_none (Chat.find_subagent m.chat a.id)
      &&
      match Map.find m.agents.fetches a.id with
      | Some (Asked _) -> false
      | Some (Failed _) | None -> true)
  in
  ( with_agents m ~f:(fun agents ->
      { agents with
        fetches =
          List.fold wanted ~init:agents.fetches ~f:(fun fetches a ->
            Map.set fetches ~key:a.id ~data:(Asked m.now))
      })
  , List.map wanted ~f:(fun (a : Agents.Agent.t) -> subagent_rpc a.id) )
;;

(* After a new chat: the transcript on show, if it went with the old one. *)
let refetch_shown (m : Model.t) =
  match m.subagent_chat with
  | Some id -> fetch_transcript m id
  | None -> m, []
;;

(* ---- the session card, and a subagent's chat in the session's place *)

let toggle_session_card (m : Model.t) =
  ( { m with
      session_card =
        Session_card.apply m.session_card (Sheet (not m.session_card.sheet))
    ; status_tray = false
    }
  , [] )
;;

(* The composer writes to the subagent on show ([Model.recipient]); its
   draft is the session's. *)
let open_subagent_chat (m : Model.t) id =
  if
    Option.exists m.state ~f:(fun s ->
      List.exists s.session_tree ~f:(fun node -> String.equal id node.id))
  then switch_session { m with session_card = leave_activity m } id
  else (
    match Agents.find_agent m.agents id with
    | None -> error m (sprintf "No subagent %s in this session." id)
    | Some _ ->
      let m, fetch = fetch_transcript m id in
      ( { m with
          subagent_chat = Some id
        ; agent_jobs = []
        ; agent_poll = None
        ; session_card = leave_activity m
        ; status_tray = false
        }
      , fetch @ [ focus_editor ] ))
;;

let close_subagent_chat (m : Model.t) =
  match m.subagent_chat with
  | None -> m, []
  | Some _ ->
    ( { m with
        subagent_chat = None
      ; agent_jobs = []
      ; agent_poll = None
      ; session_card = leave_activity m
      }
    , [ focus_editor ] )
;;

let subagent_back (m : Model.t) =
  match
    Option.bind m.subagent_chat ~f:(fun id ->
      Option.bind (Agents.find_agent m.agents id) ~f:(fun a -> a.parent))
  with
  | Some parent -> open_subagent_chat m parent
  | None -> close_subagent_chat m
;;

(* A subagent's chips and folder are its own and fixed: why, and the way
   back. *)
let subagent_fixed ?error (m : Model.t) what =
  match Model.shown_subagent m with
  | None -> m, []
  | Some a ->
    let parent =
      match Option.bind a.parent ~f:(Agents.find_agent m.agents) with
      | Some p -> Agents.Agent.title p
      | None -> "the main agent"
    in
    toast
      m
      ?error
      (Subagent_state.Fixed.explain what ~title:(Agents.Agent.title a) ~parent)
;;

(* The subagents of the chat on show: the session's top-level ones, or the
   subagent's own. *)
let child_sessions (m : Model.t) =
  Option.value_map m.state ~default:[] ~f:(fun state ->
    List.filter state.session_tree ~f:(fun node ->
      Option.equal String.equal node.parent (Some state.session_id)))
;;

let open_subagent_n (m : Model.t) n =
  match List.nth (child_sessions m) (n - 1) with
  | Some node -> switch_session m node.id
  | None ->
    (match List.nth (Agents.children m.agents m.subagent_chat) (n - 1) with
     | Some a -> open_subagent_chat m a.id
     | None -> m, [])
;;

(* ---- writing to a subagent *)

(* [steer_agent]: [draft] (what was typed) goes back into the editor if it
   fails. *)
let message_agent (m : Model.t) ~agent ~text ~follow_up ~draft =
  let sid = session_id m in
  let supports_ids = Option.exists m.hello ~f:Hello_reply.client_message_id in
  let client_id =
    Option.value_map m.hello ~default:"web" ~f:(fun h -> h.client_id)
  in
  let pending, delivery_id =
    In_flight.next_id m.pending ~client_id ~now:m.now
  in
  let delivery : In_flight.Delivery.t =
    { id = delivery_id
    ; session_id = sid
    ; kind = Agent_steer { agent; follow_up }
    ; text
    ; draft
    ; images = []
    ; attachments = []
    ; pasted = []
    ; sent_with_id = supports_ids
    ; seen = 0
    ; status = Sending
    ; retried = false
    }
  in
  let params =
    [ "agent_id", str agent; "text", str text ]
    @ (if follow_up then [ "mode", str "follow_up" ] else [])
    @
    if supports_ids
    then [ "client_message_id", str delivery_id; "session", str sid ]
    else []
  in
  ( { m with pending = In_flight.add_delivery pending delivery }
  , [ rpc
        "steer_agent"
        params
        ~tag:(Steered { agent; draft; delivery_id = Some delivery_id })
    ] )
;;

let without_queued (m : Model.t) agent (q : Queued.Message.t) =
  { m with
    agent_queues =
      List.filter_map m.agent_queues ~f:(fun (a : Agent_queue.t) ->
        if not (String.equal a.agent_id agent)
        then Some a
        else (
          let drop kind texts =
            if Queued.Message.Kind.equal q.kind kind
            then List.filteri texts ~f:(fun i _ -> i <> q.index)
            else texts
          in
          match drop Steer a.steer, drop Follow_up a.follow_up with
          | [], [] -> None
          | steer, follow_up -> Some { a with steer; follow_up }))
  }
;;

(* Taken out of the queue at once, before the backend confirms. *)
let unqueue (m : Model.t) (recipient : Recipient.t) q ~tag =
  let params = Queued.Message.remove_params q in
  match recipient with
  | Main ->
    ( { m with queue = Queued.remove m.queue q }
    , [ rpc "remove_queued" params ~tag ] )
  | Agent agent ->
    ( without_queued m agent q
    , [ rpc "remove_agent_queued" (("agent_id", str agent) :: params) ~tag ] )
;;

(* The last [list_sessions] sent was after this many changes. *)
let note_sessions_asked ((m : Model.t), cmds) =
  if
    List.exists cmds ~f:(function
      | Command.Rpc { tag = Sessions; _ } -> true
      | _ -> false)
  then { m with sessions_asked = m.sessions_changes }, cmds
  else m, cmds
;;

(* While a job runs, the jobs are polled for the session card. *)
let poll_interval = Time_ns.Span.of_sec 2.
let transcript_timeout = Time_ns.Span.of_sec 20.

(* A fresh sequence even on reopening the same job: ids are local to
   their agent, and can be reused in another session. *)
let request_detail (m : Model.t) (d : Dialog.Inspector.t) =
  let seq = m.job_seq + 1 in
  let d = { d with seq; requested = now_of m; pending = true; error = None } in
  let params =
    ("id", str d.id)
    :: Option.to_list (Option.map d.agent_id ~f:(fun id -> "agent_id", str id))
  in
  ( { m with job_seq = seq; dialog = Some (Inspector d) }
  , [ rpc "job_detail" params ~tag:(Job_detail seq) ] )
;;

let inspect_job (m : Model.t) id =
  let d =
    { Dialog.Inspector.id
    ; agent_id = m.subagent_chat
    ; seq = 0
    ; requested = now_of m
    ; pending = true
    ; detail = None
    ; error = None
    }
  in
  let m, focus = open_dialog m (Inspector d) in
  let m, cmds = request_detail m d in
  m, focus @ cmds
;;

let poll_jobs (m : Model.t) now =
  let due at pending =
    let interval = if pending then transcript_timeout else poll_interval in
    Time_ns.Span.( >= ) (Time_ns.diff now at) interval
  in
  let m, cmds =
    match m.dialog with
    | Some (Inspector d)
      when Dialog.Inspector.live d && due d.requested d.pending ->
      request_detail m d
    | _ -> m, []
  in
  match m.subagent_chat, m.agent_poll with
  | None, _ -> m, cmds
  | Some _, Some (_, at, pending) when not (due at pending) -> m, cmds
  | Some id, _ when Model.poll_agent_jobs m ->
    let seq = m.job_seq + 1 in
    ( { m with job_seq = seq; agent_poll = Some (seq, now, true) }
    , rpc "list_jobs" [ "agent_id", str id ] ~tag:(Agent_jobs seq) :: cmds )
  | Some _, _ -> m, cmds
;;

let clock (m : Model.t) now =
  let m =
    { m with
      now = Some now
    ; agents = Agents.time_out_fetches m.agents ~now ~after:transcript_timeout
    }
  in
  let a = m.agents in
  let due =
    Option.value_map a.polled_at ~default:true ~f:(fun at ->
      Time_ns.Span.( >= ) (Time_ns.diff now at) poll_interval)
  in
  let m, jobs =
    if due && Agents.running_jobs a > 0
    then
      with_agents m ~f:(fun a -> { a with polled_at = Some now }), [ list_jobs ]
    else m, []
  in
  let m, more = poll_jobs m now in
  let jobs = jobs @ more in
  (* A session still loading whose transcript came older than the events
     since (its run goes on): asked for again each second rather than at the
     end of the run, which may be long, all that time on "Loading". *)
  match m.state with
  | Some state when m.pending.messages && m.pending.resync_at_end ->
    ( { m with pending = { m.pending with resync_at_end = false } }
    , jobs @ [ resync_rpc m state ] )
  | Some _ | None -> m, jobs
;;

let stop (m : Model.t) (item : Agents.Item.t) =
  let m =
    with_agents m ~f:(fun a -> { a with stopping = Set.add a.stopping item })
  in
  match item with
  | Agent id -> m, [ rpc "cancel_subagent" [ "agent_id", str id ] ]
  | Job id -> m, [ rpc "kill_job" [ "job_id", str id ] ]
;;

let with_item (m : Model.t) arg ~f =
  match Agents.resolve m.agents arg with
  | Some item -> f m item
  | None ->
    error
      m
      (match Agents.listed m.agents with
       | [] ->
         sprintf "No subagent or job %s: none has run in this session." arg
       | listed ->
         sprintf
           "No subagent or job %s: give its number (1-%d) or id; /agents lists \
            them."
           arg
           (List.length listed))
;;

(* [/agents] and [/jobs]: the session card, which lists them. *)
let show_session_card (m : Model.t) =
  ( { m with session_card = Session_card.apply m.session_card (Sheet true) }
  , [ list_subagents; list_jobs ] )
;;

(* [/agents cancel] and [/jobs kill]. *)
let stop_command (m : Model.t) item =
  if Agents.running m.agents item
  then stop m item
  else
    error
      m
      (match item with
       | Agent id -> sprintf "Subagent %s has already finished." id
       | Job id -> sprintf "Job %s has already finished." id)
;;

let no_job (m : Model.t) arg =
  error
    m
    (match m.agents.jobs with
     | [] ->
       sprintf
         "No job %s: none has run in this session (!&command starts one)."
         arg
     | jobs ->
       sprintf
         "No job %s: give its id (%s); /jobs lists them."
         arg
         (String.concat
            ~sep:", "
            (List.map jobs ~f:(fun (j : Agents.Job.t) -> j.info.id))))
;;

(* [/jobs kill id]: a job's id, or its number in [/agents]'s list. *)
let with_job (m : Model.t) arg ~f =
  match Agents.resolve m.agents arg with
  | Some (Job _ as item) -> f m item
  | Some (Agent _) | None -> no_job m arg
;;

(* ---- parity with the TUI's commands ------------------------------------ *)

let config (m : Model.t) = Option.value m.config ~default:Config.default

(* Only [fields] are sent: the backend keeps the others, which another client
   may have changed meanwhile. *)
let set_config ?(defaults_only = false) config ~fields ~tag =
  let changed =
    match Config.to_json config with
    | `Object all ->
      `Object
        (List.filter all ~f:(fun (name, _) ->
           List.mem fields name ~equal:String.equal))
    | json -> json
  in
  rpc
    "set_config"
    ([ "config", changed ]
     @ if defaults_only then [ "defaults_only", `True ] else [])
    ~tag
;;

let save_config (m : Model.t) config ~fields ~notice =
  ( { m with config = Some config }
  , [ set_config config ~fields ~tag:(Config_saved notice) ] )
;;

let with_config (m : Model.t) ~f =
  match m.config with
  | Some config -> f config
  | None -> error m "Not connected yet: wait for the backend."
;;

(* The models Ctrl+P cycles through: the scoped ones, else the logged-in
   ones, else all. *)
let scope (m : Model.t) =
  match m.config with
  | Some { scoped_models = _ :: _ as keys; _ } ->
    List.filter m.models ~f:(fun model ->
      List.mem keys model.key ~equal:String.equal)
  | _ ->
    (match
       List.filter m.models ~f:(fun model -> logged_in m model.provider)
     with
     | [] -> m.models
     | logged -> logged)
;;

let cycle_model (m : Model.t) step =
  current_state m ~f:(fun state ->
    match scope m with
    | [] -> error m "No models to cycle through: /login logs in to a provider."
    | [ only ] ->
      toast
        m
        (sprintf
           "%s is the only model in scope: /scoped-models picks more."
           only.name)
    | models ->
      let n = List.length models in
      let index =
        List.findi models ~f:(fun _ (model : Llm.t) ->
          String.equal model.key state.model.key)
        |> Option.value_map ~default:(if step > 0 then -1 else 0) ~f:fst
      in
      let next = List.nth_exn models ((((index + step) % n) + n) % n) in
      let m = { m with state = Some { state with model = next } } in
      let m, cmds =
        toast m ~replaces:[ "Model: " ] (sprintf "Model: %s" next.name)
      in
      ( { m with pending = { m.pending with model = Some next.key } }
      , cmds
        @ [ rpc
              "set_model"
              (("model", str next.key)
               :: Prigh_ui.Provider_logins.keep_pin
                    (Some state)
                    ~provider:next.provider)
              ~tag:Model_set
          ] ))
;;

let cycle_thinking (m : Model.t) =
  current_state m ~f:(fun state ->
    match Reasoning.rows state.model ~current:state.thinking with
    | [] -> no_thinking m state
    | first :: _ as rows ->
      let rec following = function
        | (r : Reasoning.Row.t) :: next :: _ when r.current -> next.id
        | _ :: rest -> following rest
        | [] -> first.id
      in
      let next = following rows in
      let m = { m with state = Some { state with thinking = next } } in
      let m, cmds =
        toast
          m
          ~replaces:[ "Thinking: " ]
          (sprintf "Thinking: %s" (Thinking.label next))
      in
      ( { m with pending = { m.pending with thinking = Some next } }
      , cmds @ [ rpc "set_thinking" [ "thinking", str next ] ~tag:Thinking_set ]
      ))
;;

let verbosity_detail : Prigh_ui.Verbosity.t -> string = function
  | Quiet -> "each run of steps folded into one line"
  | Normal -> "tool output and thinking folded"
  | Verbose -> "everything unfolded"
;;

let set_verbosity (m : Model.t) verbosity =
  let m, cmds =
    toast
      { m with verbosity; folds = String.Set.empty }
      ~replaces:[ "Transcript: " ]
      (sprintf
         "Transcript: %s, %s (Ctrl+O cycles)"
         (Prigh_ui.Verbosity.name verbosity)
         (verbosity_detail verbosity))
  in
  ( m
  , save_pref
      m
      Key.verbosity
      (Some (`String (Prigh_ui.Verbosity.name verbosity)))
    @ cmds )
;;

(* ---- the transcript filter (Filter_menu) *)

(* Kept in the session, so that each has its own. *)
let save_filter (m : Model.t) =
  match m.state with
  | None -> m, []
  | Some state ->
    ( { m with pending = { m.pending with filters = m.pending.filters + 1 } }
    , [ rpc
          "set_transcript_filter"
          [ ( "filter"
            , if Transcript_filter.is_all m.transcript_filter
              then `Null
              else str (Transcript_filter.to_string m.transcript_filter) )
          ]
          ~tag:(Filter_saved state.session_id)
      ] )
;;

(* [/filter ARGS]: acknowledged by a toast, as the transcript may not show
   the change where the user looks. *)
let set_filter (m : Model.t) filter =
  let m = { m with transcript_filter = filter } in
  let m, cmds =
    toast
      m
      ~replaces:[ "Transcript filter: " ]
      (match Transcript_filter.summary filter with
       | None -> "Transcript filter: showing everything"
       | Some summary ->
         "Transcript filter: " ^ summary ^ " (/filter all shows everything)")
  in
  let m, save = save_filter m in
  m, save @ cmds
;;

let open_filter (m : Model.t) =
  match m.dialog with
  | Some (Filter menu) ->
    let m, cmds = close_dialog m in
    let m, save =
      if Transcript_filter.equal m.transcript_filter menu.original
      then m, []
      else save_filter m
    in
    m, save @ cmds
  | _ ->
    let m, cmds =
      open_dialog m (Filter (Filter_menu.create m.transcript_filter))
    in
    m, cmds @ [ Command.Place_menu (Element Filter_menu.anchor) ]
;;

let filter_press (m : Model.t) row =
  match m.dialog with
  | Some (Filter menu) ->
    let row = Option.value row ~default:(Filter_menu.selected menu) in
    ( { m with
        dialog = Some (Filter (Filter_menu.select menu row))
      ; transcript_filter = Filter_menu.press row m.transcript_filter
      }
    , [] )
  | _ -> m, []
;;

let verbosity_list (m : Model.t) =
  Picker.create
    ~title:"Transcript verbosity (Ctrl+O cycles)"
    (List.map Prigh_ui.Verbosity.all ~f:(fun v ->
       Picker.Item.create
         ~id:(Prigh_ui.Verbosity.name v)
         ~detail:(verbosity_detail v)
         ~marked:(Prigh_ui.Verbosity.equal v m.verbosity)
         (String.capitalize (Prigh_ui.Verbosity.name v))))
;;

let verbosity_picker (m : Model.t) =
  Dialog.Picker { kind = Verbosity; picker = verbosity_list m }
;;

(* The default mode, which the backend also gives this session when the
   default changed. *)
let set_default_mode (m : Model.t) (mode : Default_mode.t) =
  let was = config m in
  let config = Default_mode.apply mode was in
  let default = Default_mode.session_mode config in
  let m =
    if Session_mode.equal (Default_mode.session_mode was) default
    then m
    else
      { m with
        state =
          Option.map m.state ~f:(fun s ->
            { s with approval_mode = config.approval_mode })
      }
  in
  save_config
    m
    config
    ~fields:(Default_mode.fields mode)
    ~notice:
      (sprintf
         "Mode %s, also for new sessions: %s"
         (Default_mode.summary config)
         (Session_mode.describe default))
;;

let set_confirm (m : Model.t) enabled =
  set_default_mode m (Approval (if enabled then Ask else Auto))
;;

let mode_text (mode : Session_mode.t) =
  sprintf "Mode: %s (%s)" (Session_mode.label mode) (Session_mode.describe mode)
;;

(* Shown at once; [set_mode]'s reply is the backend's state. *)
let set_mode (m : Model.t) (mode : Session_mode.t) =
  current_state m ~f:(fun s ->
    let m =
      { m with
        state = Some { s with approval_mode = mode }
      ; pending = { m.pending with mode = Some mode }
      }
    in
    ( m
    , [ rpc
          "set_mode"
          (Session_mode.params mode)
          ~tag:(Mode_set (mode_text mode))
      ] ))
;;

let cycle_mode (m : Model.t) =
  current_state m ~f:(fun s ->
    set_mode m (Web_mode.cycle (Session_mode.of_state s)))
;;

let modes_picker (state : State.t) =
  let current = Session_mode.of_state state in
  Picker.create
    ~title:"When tools ask first (Alt+M cycles)"
    (List.map Web_mode.choices ~f:(fun mode ->
       let name = Web_mode.label (Approval mode) in
       Picker.Item.create
         ~id:(Session_mode.label mode)
         ~detail:(Session_mode.describe mode)
         ~search:(Session_mode.label mode ^ " " ^ name)
         ~marked:(Session_mode.equal mode current)
         name))
;;

let mode_picker (m : Model.t) =
  current_state m ~f:(fun s ->
    open_picker m (Dialog.Picker { kind = Modes; picker = modes_picker s }))
;;

let hosts_picker (m : Model.t) =
  current_state m ~f:(fun state ->
    open_picker m (Picker { kind = Hosts; picker = hosts_list m state }))
;;

let chip_kind : Chip.t -> Dialog.Picker_kind.t = function
  | Model -> Models
  | Host -> Hosts
  | Attach -> Attach
;;

(* The composer's +: what can go with the message. *)
let attach_menu =
  Picker.create
    ~title:"Add to your message"
    [ Picker.Item.create
        ~id:"files"
        ~detail:"uploaded to the tool host; the agent gets their paths"
        ~search:"files attach upload"
        "Files…"
    ; Picker.Item.create
        ~id:"image"
        ~detail:"shown to the model; draw on it before sending"
        ~search:"image photo picture screenshot"
        "Images…"
    ]
;;

(* The chips that sit together, which Tab goes along: the host and the
   model; the paperclip stands alone. *)
let chip_row : Chip.t -> int = function
  | Model | Host -> 0
  | Attach -> 1
;;

(* ---- the model chip's menu: a rail of providers, their models, the
   reasoning levels and the access mode *)

let more_id = "more:"

(* The session's model, or the one it is switching to. *)
let menu_model_key (m : Model.t) =
  match m.pending.model with
  | Some key -> Some key
  | None -> Option.map m.state ~f:(fun (s : State.t) -> s.model.key)
;;

let current_preset (m : Model.t) =
  let matches =
    List.filter m.presets ~f:(fun p ->
      Option.exists (Preset_editor.model m.models p.model) ~f:(fun l ->
        Option.equal String.equal (menu_model_key m) (Some l.key)))
  in
  Option.first_some
    (Option.bind m.active_preset ~f:(Preset_editor.find matches))
    (Option.first_some
       (List.find matches ~f:(fun p ->
          Option.exists m.state ~f:(fun state ->
            String.equal state.thinking p.thinking)))
       (List.hd matches))
;;

let current_row m =
  match current_preset m with
  | Some p -> Some p.id
  | None -> menu_model_key m
;;

let offered_models (m : Model.t) =
  let models =
    Model_menu.offered m.models ~auth:m.auth ~current:(menu_model_key m)
  in
  Model_menu.project
    models
    ~presets:m.presets
    ~current:(menu_model_key m)
    ~favourites:m.favourite_models
;;

let preset_problem (m : Model.t) =
  Preset_editor.problem
    ~catalogue:m.catalogue
    ~models:m.models
    ~auth:m.auth
    ~deployed:(Option.map m.hello ~f:(fun h -> h.deployed))
    ~adapters:m.adapters
    ~state:m.state
;;

let apply_choice (m : Model.t) id =
  match Preset_editor.find m.presets id with
  | None -> set_model m id
  | Some p ->
    (match Preset_editor.model m.models p.model with
     | None -> error m "Model unavailable. Open … to choose a loaded model."
     | Some l ->
       let fields =
         let thinking =
           Option.value (Reasoning.resolve l p.thinking) ~default:p.thinking
         in
         match Model_preset.to_json { p with model = l.key; thinking } with
         | `Object fields -> fields
         | _ -> assert false
       in
       let params =
         fields @ Prigh_ui.Provider_logins.keep_pin m.state ~provider:l.provider
       in
       ( { m with pending = { m.pending with model = Some l.key } }
       , [ rpc "apply_model_preset" params ~tag:(Preset_set id) ] ))
;;

(* Search all providers by preset name and the underlying model's name. *)
let model_menu_picker ?(query = "") (m : Model.t) =
  let current = current_row m in
  let offered = offered_models m in
  let item (model : Llm.t) =
    Picker.Item.create
      ~id:model.key
      ~detail:model.provider
      ~search:
        (let source =
           Option.bind (Preset_editor.find m.presets model.key) ~f:(fun p ->
             Preset_editor.model m.models p.model)
         in
         String.concat
           ~sep:" "
           ([ model.name; model.provider; model.key ]
            @ Option.value_map source ~default:[] ~f:(fun l ->
              [ l.name; l.key ])))
      ~marked:(Option.equal String.equal current (Some model.key))
      model.name
  in
  if String.is_empty query
  then (
    let rows, more =
      Model_menu.rows
        ~previous:m.previous_presets
        ?current
        m.model_menu
        offered
        ~favourites:(Preset_editor.favourites m.presets m.favourite_models)
    in
    Picker.create
      ~title:"Model"
      (List.map rows ~f:item
       @
       if more > 0
       then
         [ Picker.Item.create
             ~id:more_id
             ~search:""
             (sprintf "Show %d more" more)
         ]
       else []))
  else
    Picker.create
      ~query
      ~title:"Model"
      (List.map (Model_menu.newest_first offered) ~f:item)
    |> Picker.group_by_detail
;;

let with_model_menu (m : Model.t) ?query model_menu =
  match m.dialog with
  | Some (Popover { chip = Model; picker }) ->
    let m = { m with model_menu } in
    let query = Option.value query ~default:(Picker.query picker) in
    ( { m with
        dialog =
          Some (Popover { chip = Model; picker = model_menu_picker ~query m })
      }
    , [] )
  | _ -> m, []
;;

let refresh_model_menu (before : Model.t) (m : Model.t) =
  match m.dialog with
  | Some (Picker { kind = Models; picker }) ->
    { m with dialog = Some (model_picker ~query:(Picker.query picker) m) }, []
  | Some (Popover { chip = Model; _ }) ->
    let offered = offered_models m in
    let menu =
      if
        (not (List.is_empty (offered_models before)))
        && List.mem
             (Model_menu.tabs offered)
             m.model_menu.tab
             ~equal:Model_menu.Tab.equal
      then m.model_menu
      else
        { m.model_menu with
          tab = (Model_menu.opening offered ~current:(current_row m)).tab
        }
    in
    with_model_menu m menu
  | _ -> m, []
;;

let toggle_favourite (m : Model.t) key =
  let stars = Preset_editor.favourites m.presets m.favourite_models in
  let favourite_models =
    if List.mem stars key ~equal:String.equal
    then List.filter stars ~f:(Fn.non (String.equal key))
    else stars @ [ key ]
  in
  let m = { m with favourite_models } in
  let m, cmds = with_model_menu m m.model_menu in
  ( m
  , cmds
    @ save_pref
        m
        Pref_sync.Key.favourite_models
        (Some (`Array (List.map favourite_models ~f:(fun k -> `String k)))) )
;;

let model_menu_nth (m : Model.t) n =
  match m.dialog with
  | Some (Popover { chip = Model; picker }) ->
    (match
       List.filter (Picker.visible picker) ~f:(fun (i : Picker.Item.t) ->
         not (String.equal i.id more_id))
       |> Fn.flip List.nth (n - 1)
     with
     | Some item ->
       let m, cmds = close_dialog m in
       let m, set = apply_choice m item.id in
       m, cmds @ set
     | None -> m, [])
  | _ -> m, []
;;

(* A chip's menu, over it; the same chip again closes it. *)
let open_chip (m : Model.t) (chip : Chip.t) =
  match m.dialog with
  | Some (Popover { chip = shown; _ }) when Chip.equal shown chip ->
    close_dialog m
  | _
    when Option.is_some (Model.shown_subagent m) && not (Chip.equal chip Attach)
    ->
    subagent_fixed
      m
      (match chip with
       | Host -> Host
       | Model | Attach -> Model)
  | _ ->
    current_state m ~f:(fun state ->
      let m, extra_cmds =
        match chip with
        | Model ->
          let mode = Engine_mode.of_engine state.engine in
          ( { m with
              model_menu =
                Model_menu.opening (offered_models m) ~current:(current_row m)
            ; context_card = false
            }
          , probe_host_if_needed m mode )
        | Host | Attach -> { m with context_card = false }, []
      in
      let picker =
        match chip with
        | Model -> model_menu_picker m
        | Host -> hosts_list m state
        | Attach -> attach_menu
      in
      let m, cmds =
        open_dialog
          m
          ~focus:
            (match chip with
             | Model | Host -> "popover-filter"
             | Attach -> "popover-list")
          (Popover { chip; picker })
      in
      m, cmds @ [ Command.Place_popover ] @ extra_cmds)
;;

(* A choice made in the model's menu keeps the keyboard in it: Esc still
   closes it, arrows still move (the clicked button is redrawn, leaving the
   focus nowhere). *)
let hub_keeps_focus (before : Model.t) ((m : Model.t), cmds) =
  match before.dialog with
  | Some (Popover { chip = Model; _ }) ->
    m, cmds @ [ Command.Focus "popover-filter" ]
  | _ -> m, cmds
;;

(* ← → and Tab: the neighbouring chip's menu, as in a menu bar. *)
let step_chip (m : Model.t) delta =
  match m.dialog, m.state with
  | Some (Popover { chip = Attach; _ }), _ -> m, []
  | Some (Popover { chip; _ }), Some _ ->
    let row = chip_row chip in
    open_chip m (Chip.step chip delta ~skip:(fun c -> chip_row c <> row))
  | _ -> m, []
;;

let annotate_dialog (m : Model.t) ~f =
  match m.dialog with
  | Some (Annotate a) ->
    let a, cmds = f a in
    { m with dialog = Some (Annotate a) }, cmds
  | _ -> m, []
;;

(* The drawing, saved: over the attachment it was made on, or attached. *)
let annotated (m : Model.t) (image : Image.t) =
  match m.dialog with
  | Some (Annotate { target; _ }) ->
    let images =
      match target with
      | Pending i when i < List.length m.images ->
        List.mapi m.images ~f:(fun j old -> if j = i then image else old)
      | Pending _ | New -> m.images @ [ image ]
    in
    { m with dialog = None; images }, [ focus_editor ]
  | _ -> m, []
;;

let mode_by_name (m : Model.t) name =
  let name = Web_mode.argument name in
  current_state m ~f:(fun _ ->
    match Session_mode.of_name name with
    | Some mode -> set_mode m mode
    | None ->
      error
        m
        (sprintf
           "Unknown mode “%s”: use %s (/mode picks one)."
           name
           "smart or auto (full access)"))
;;

let show_permissions (m : Model.t) =
  current_state m ~f:(fun s ->
    let rules title = function
      | [] -> []
      | rules -> [ title ^ ": " ^ String.concat ~sep:", " rules ]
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
      [ mode_text (Session_mode.of_state s) ]
      @ (match s.session_rules with
         | [] ->
           [ "Allowed this session: nothing yet (a confirmation's \"always\" \
              adds to it)"
           ]
         | r -> rules "Allowed this session" r)
      @ config
    in
    open_dialog
      m
      (Permissions
         { rules = String.concat ~sep:"\n" lines
         ; hint =
             "Rules are permissions in ~/.prigh/config.json, e.g. {\"allow\": \
              [\"bash(git status:*)\"], \"deny\": [\"bash(rm:*)\"]}.\n\
              /mode or Alt+M switches the mode."
         }))
;;

let forget_allowed_call (m : Model.t) which =
  let calls =
    Option.value_map m.state ~default:[] ~f:(fun (s : State.t) ->
      s.allowed_calls)
  in
  let notice =
    match which, calls with
    | Some _, _ -> "Forgot the remembered call: smart mode judges it again"
    | None, [ _ ] ->
      "Forgot the remembered call: smart mode judges it again, and other hosts \
       ask until you name them"
    | None, _ ->
      sprintf
        "Forgot %d remembered calls: smart mode judges them again, and other \
         hosts ask until you name them"
        (List.length calls)
  in
  m, [ call (Forget_allowed_call { call = which }) ~tag:(Notice notice) ]
;;

let confirm_picker (m : Model.t) =
  let current = Option.map m.config ~f:Default_mode.of_config in
  Dialog.Picker
    { kind = Confirm_tools
    ; picker =
        Picker.create
          ~title:"Mode, also for new sessions"
          (List.map Web_mode.defaults ~f:(fun mode ->
             Picker.Item.create
               ~id:(Default_mode.to_string mode)
               ~detail:(Default_mode.describe mode)
               ~marked:(Option.equal Default_mode.equal current (Some mode))
               (Web_mode.label mode)))
    }
;;

let scoped_models_dialog (m : Model.t) =
  let checked =
    match m.config with
    | Some { scoped_models = _ :: _ as keys; _ } -> String.Set.of_list keys
    | _ ->
      String.Set.of_list
        (List.filter_map m.models ~f:(fun model ->
           Option.some_if (logged_in m model.provider) model.key))
  in
  Dialog.Scoped_models
    { checked
    ; picker =
        Picker.create
          ~title:"Scoped models"
          (List.map m.models ~f:(fun (model : Llm.t) ->
             Picker.Item.create
               ~id:model.key
               ~detail:model.provider
               ~search:(model.name ^ " " ^ model.key)
               ~dimmed:(not (logged_in m model.provider))
               model.name))
    }
;;

let save_scoped (m : Model.t) checked =
  let scoped_models =
    List.filter_map m.models ~f:(fun model ->
      Option.some_if (Set.mem checked model.key) model.key)
  in
  save_config
    { m with dialog = None }
    { (config m) with scoped_models }
    ~fields:[ "scoped_models" ]
    ~notice:
      (match scoped_models with
       | [] -> "Scope cleared: Ctrl+P cycles through the logged-in models"
       | l ->
         sprintf
           "%d scoped model%s: Ctrl+P and Alt+P cycle through them"
           (List.length l)
           (if List.length l = 1 then "" else "s"))
;;

let fallback_summary (m : Model.t) (config : Config.t) =
  match config.fallback_models with
  | [] ->
    "No fallback models: /fallback MODEL [MODEL...] sets the chain that takes \
     over when a model's usage runs out"
  | keys ->
    sprintf
      "Fallback: %s%s"
      (String.concat ~sep:" → " keys)
      (Option.value_map m.state ~default:"" ~f:(fun s ->
         sprintf " (now on %s)" s.model.key))
;;

(* The backend resolves names and prefixes as /model does, and says which
   models come closest to one it doesn't know. *)
let set_fallback (m : Model.t) models =
  with_config m ~f:(fun config ->
    ( m
    , [ set_config
          { config with fallback_models = models }
          ~fields:[ "fallback_models" ]
          ~tag:Fallback_saved
      ] ))
;;

let fallback_saved (m : Model.t) (config : Config.t) =
  match config.fallback_models with
  | [] ->
    toast
      m
      "Fallback cleared: a model whose usage runs out stops the run (/fallback \
       MODEL... sets a chain)"
  | _ -> toast m (fallback_summary m config)
;;

let default_dir_summary (config : Config.t) =
  match config.default_cwd with
  | Some dir ->
    sprintf
      "Default directory: %s (new sessions start there; /default-dir off \
       clears it)"
      dir
  | None ->
    "No default directory: new sessions start in the backend's working \
     directory; /default-dir PATH sets one"
;;

(* The backend resolves [default_cwd] where it was started, which the user
   cannot see, so a relative path is taken from the directory completion
   listed: the backend host's. *)
let default_dir (m : Model.t) dir =
  let normalize path =
    String.split path ~on:'/'
    |> List.fold ~init:[] ~f:(fun parts part ->
      match part, parts with
      | ("" | "."), _ | "..", [] -> parts
      | "..", _ :: parent -> parent
      | part, _ -> part :: parts)
    |> List.rev
    |> String.concat ~sep:"/"
    |> ( ^ ) "/"
  in
  let backend_cwd (s : State.t) =
    if String.equal s.active_host Host.backend_id
    then Some s.cwd
    else
      List.find_map s.hosts ~f:(fun (h : Host.t) ->
        Option.some_if (String.equal h.id Host.backend_id) h.cwd)
  in
  if String.is_prefix dir ~prefix:"~"
  then Ok dir
  else if String.is_prefix dir ~prefix:"/"
  then Ok (normalize dir)
  else (
    match Option.bind m.state ~f:backend_cwd with
    | Some cwd -> Ok (normalize (cwd ^ "/" ^ dir))
    | None ->
      Error
        (sprintf
           "Relative to what? The backend's directory isn't known yet: give an \
            absolute path (/default-dir /path/to/%s)"
           dir))
;;

let set_default_dir (m : Model.t) dir =
  with_config m ~f:(fun config ->
    ( m
    , [ set_config
          { config with default_cwd = dir }
          ~fields:[ "default_cwd" ]
          ~tag:Default_dir_saved
      ] ))
;;

(* ---- the settings' New sessions *)

let known_hosts (m : Model.t) =
  Option.value_map m.state ~default:[] ~f:(fun (s : State.t) -> s.hosts)
;;

let model_display (m : Model.t) key =
  match
    List.find m.models ~f:(fun (model : Llm.t) -> String.equal model.key key)
  with
  | Some model -> model.name
  | None -> key
;;

let default_set_notice
      (m : Model.t)
      (change : New_default.t)
      (config : Config.t)
  =
  let next = " (open sessions keep theirs)" in
  match change with
  | Preset p -> sprintf "New sessions start with %s%s" p.name next
  | Model None -> "New sessions start with the backend's choice of model" ^ next
  | Model (Some key) ->
    sprintf "New sessions start with %s%s" (model_display m key) next
  | Thinking level ->
    let level = Option.value level ~default:New_default.builtin_thinking in
    let label, _ = New_default.thinking_choice m.models (Some config) level in
    sprintf "New sessions use %s reasoning%s" label next
  | Mode (Approval _ as mode) ->
    sprintf
      "New sessions start in %s mode%s"
      (String.capitalize (Default_mode.to_string mode))
      next
  | Host None -> "New sessions start where your session is" ^ next
  | Host (Some id) ->
    sprintf
      "New sessions start on %s%s"
      (Prigh_ui.Default_host_command.name ~hosts:(known_hosts m) id)
      next
  | Dir None -> "New sessions start in their host's working directory" ^ next
  | Dir (Some dir) -> sprintf "New sessions start in %s%s" dir next
  | Fallback _ -> fallback_summary m config
  | Budget _ ->
    String.capitalize (Prigh_ui.Default_budget_command.summary config)
;;

let default_set_failed (change : New_default.t) =
  match change with
  | Preset _ | Model _ -> "the default model"
  | Thinking _ -> "the default thinking level"
  | Mode _ -> "the default mode"
  | Host _ -> "the default host"
  | Dir _ -> "the default directory"
  | Fallback _ -> "the fallback models"
  | Budget _ -> "the default budget"
;;

let remember_on (m : Model.t) key ~was ~now =
  if Float.(now <= 0.)
  then { m with switched_off = Switched_off.remember m.switched_off key was }
  else m
;;

(* Shown at once; [set_config]'s [defaults_only] leaves this session's mode
   as it is. *)
let set_default (m : Model.t) (change : New_default.t) =
  with_config m ~f:(fun was ->
    let m =
      match change with
      | Budget now ->
        let usd = Option.value ~default:0. in
        remember_on m Budget ~was:(usd was.max_budget_usd) ~now:(usd now)
      | Preset _ | Model _ | Thinking _ | Mode _ | Host _ | Dir _ | Fallback _
        -> m
    in
    let config, fields = New_default.apply change was in
    ( { m with config = Some config }
    , [ set_config ~defaults_only:true config ~fields ~tag:(Default_set change)
      ] ))
;;

let default_models_picker (m : Model.t) (config : Config.t) ~fallback =
  if fallback
  then models_picker m ~title:"Add a fallback model" ~current:None
  else (
    let selected = New_default.selected m.presets m.models config in
    Picker.create
      ~title:"Default model"
      (List.map m.presets ~f:(fun p ->
         let lab = New_default.lab m.models p in
         Picker.Item.create
           ~id:p.id
           ~detail:lab
           ~search:(p.name ^ " " ^ lab)
           ~marked:(Option.exists selected ~f:(fun q -> String.equal p.id q.id))
           p.name)))
;;

let default_hosts_picker (m : Model.t) (config : Config.t) =
  Picker.create
    ~title:"New sessions' host"
    (Picker.Item.create
       ~id:"builtin"
       ~detail:"the host of the session you are on"
       ~search:"builtin default here where"
       ~marked:(Option.is_none config.default_host)
       "Where you are"
     :: List.map (known_hosts m) ~f:(fun (h : Host.t) ->
       Picker.Item.create
         ~id:h.id
         ~detail:
           (if String.equal h.id Host.backend_id
            then "the backend, in " ^ h.cwd
            else h.cwd)
         ~search:(h.name ^ " " ^ h.id)
         ~marked:(Option.equal String.equal config.default_host (Some h.id))
         h.name))
;;

let default_thinking_picker (m : Model.t) (config : Config.t) =
  let set = config.default_thinking in
  let current =
    Thinking.normalize (Option.value set ~default:New_default.builtin_thinking)
  in
  Picker.create
    ~title:"New sessions' thinking"
    (List.map Thinking.all ~f:(fun level ->
       let label, detail =
         New_default.thinking_choice m.models (Some config) level
       in
       Picker.Item.create
         ~id:level
         ~detail
         ~marked:(String.equal level current)
         label))
;;

let default_modes_picker (config : Config.t) =
  let current = Default_mode.of_config config in
  Picker.create
    ~title:"New sessions' mode"
    (List.map Web_mode.defaults ~f:(fun mode ->
       Picker.Item.create
         ~id:(Default_mode.to_string mode)
         ~detail:(Default_mode.describe mode)
         ~marked:(Default_mode.equal mode current)
         (Web_mode.label mode)))
;;

let default_picker (m : Model.t) (config : Config.t) : New_default.Picker.t -> _
  = function
  | Model -> default_models_picker m config ~fallback:false
  | Fallback -> default_models_picker m config ~fallback:true
  | Host -> default_hosts_picker m config
  | Thinking -> default_thinking_picker m config
  | Mode -> default_modes_picker config
;;

let pick_default (m : Model.t) (which : New_default.Picker.t) =
  with_config m ~f:(fun config ->
    let return_to_settings =
      match m.dialog with
      | Some Settings -> true
      | _ -> m.return_to_settings
    in
    let picker = default_picker m config which in
    let m, cmds = open_picker m (Picker { kind = Defaults which; picker }) in
    { m with return_to_settings }, cmds)
;;

let default_picked (m : Model.t) (which : New_default.Picker.t) id =
  let builtin = String.equal id "builtin" in
  match which with
  | Model ->
    (match Preset_editor.find m.presets id with
     | None -> error m "Choose a saved preset in Settings → Model creator."
     | Some p ->
       let model = Preset_editor.model m.models p.model in
       (match preset_problem m p.model model with
        | Some reason -> error m reason
        | None ->
          let model =
            Option.value_map model ~default:p.model ~f:(fun l -> l.key)
          in
          set_default m (Preset { p with model })))
  | Host -> set_default m (Host (Option.some_if (not builtin) id))
  | Thinking -> set_default m (Thinking (Some id))
  | Mode ->
    (match Default_mode.of_string id with
     | Some mode -> set_default m (Mode mode)
     | None -> m, [])
  | Fallback ->
    with_config m ~f:(fun config ->
      if List.mem config.fallback_models id ~equal:String.equal
      then toast m (sprintf "%s is in the chain already" (model_display m id))
      else set_default m (Fallback (config.fallback_models @ [ id ])))
;;

let commit_default_field (m : Model.t) (which : Default_fields.Which.t) =
  let default_fields, text = Default_fields.commit m.default_fields which in
  let refuse e =
    ( { m with
        default_fields =
          Default_fields.refuse
            default_fields
            which
            ~draft:(Option.value text ~default:"")
            e
      }
    , [] )
  in
  let m = { m with default_fields } in
  match which, text with
  | _, None -> m, []
  | Dir, Some ("" | "off") -> set_default m (Dir None)
  | Dir, Some dir ->
    (match default_dir m dir with
     | Ok dir -> set_default m (Dir (Some dir))
     | Error e -> refuse e)
  | Budget, Some "" -> set_default m (Budget None)
  | Budget, Some text ->
    (match Prigh_ui.Default_budget_command.parse text with
     | Set usd -> set_default m (Budget usd)
     | Show -> m, []
     | Error _ ->
       refuse
         (sprintf
            "“%s” isn't an amount of dollars: type one like 5 or 2.50, or \
             clear the field for no budget."
            text))
;;

let default_host_command (m : Model.t) rest =
  match Prigh_ui.Default_host_command.parse rest with
  | Show -> pick_default m Host
  | Error e -> error m (String.capitalize e)
  | Set None -> set_default m (Host None)
  | Set (Some name) ->
    (match
       List.find (known_hosts m) ~f:(fun (h : Host.t) ->
         String.equal h.id name || String.Caseless.equal h.name name)
     with
     | Some h -> set_default m (Host (Some h.id))
     | None ->
       error
         m
         (sprintf
            "No connected tool host is called “%s”: /default-host lists them."
            name))
;;

let default_budget_command (m : Model.t) rest =
  match Prigh_ui.Default_budget_command.parse rest with
  | Show ->
    with_config m ~f:(fun c ->
      toast m (String.capitalize (Prigh_ui.Default_budget_command.summary c)))
  | Error e -> error m (String.capitalize e)
  | Set usd -> set_default m (Budget usd)
;;

let compaction_summary (m : Model.t) config =
  String.capitalize (Prigh_ui.Compaction_command.summary ~state:m.state config)
;;

(* The backend resolves the model as /model does, and says which models
   come closest to one it doesn't know. *)
(* Off: what it was, for its switch to turn back on to. *)
let set_compaction (m : Model.t) action =
  with_config m ~f:(fun was ->
    let config = Prigh_ui.Compaction_command.apply action was in
    let m =
      remember_on
        m
        Compact_at
        ~was:(Float.of_int was.compact_at_tokens)
        ~now:(Float.of_int config.compact_at_tokens)
    in
    let compact_at =
      match action with
      | Set_at _ -> Compact_at.empty
      | Show | Set_model _ | Set_mask _ | Error _ -> m.compact_at
    in
    ( { m with config = Some config; compact_at }
    , [ set_config
          config
          ~fields:(List.map (Prigh_ui.Compaction_command.fields action) ~f:fst)
          ~tag:Compaction_saved
      ] ))
;;

let compaction_models_picker (m : Model.t) =
  with_config m ~f:(fun config ->
    open_picker
      m
      (Picker
         { kind = Compaction_models
         ; picker =
             models_picker
               m
               ~title:"Summary model"
               ~current:config.compaction_model
               ~leading:
                 [ Picker.Item.create
                     ~id:"off"
                     ~detail:"and its harness, for an external agent"
                     ~search:"off conversation session"
                     ~marked:(Option.is_none config.compaction_model)
                     "The conversation's model"
                 ]
         }))
;;

let compaction_command (m : Model.t) rest =
  if String.equal (String.strip rest) "model"
  then compaction_models_picker m
  else (
    match Prigh_ui.Compaction_command.parse rest with
    | Show -> with_config m ~f:(fun c -> toast m (compaction_summary m c))
    | Error e -> error m (String.capitalize e)
    | (Set_at _ | Set_model _ | Set_mask _) as action -> set_compaction m action)
;;

let adapter_logins_picker (m : Model.t) ~adapter =
  match Prigh_ui.Adapters_command.find_login m.adapters.logins ~adapter with
  | Error e -> error m (String.capitalize (Error.to_string_hum e))
  | Ok (l : Adapter_login.t) ->
    let current ref_ =
      Option.equal
        String.equal
        (Option.map l.login ~f:(fun (c : Adapter_login.Choice.t) -> c.ref_))
        ref_
    in
    let who = Session_engine.adapter_label l.adapter in
    open_picker
      m
      (Picker
         { kind = Adapter_logins l.adapter
         ; picker =
             Picker.create
               ~title:(who ^ " runs on")
               (Picker.Item.create
                  ~id:"own"
                  ~detail:"its login on the session's tool host"
                  ~search:"own"
                  ~marked:(current None)
                  (who ^ "'s own login")
                :: List.map l.choices ~f:(fun (c : Adapter_login.Choice.t) ->
                  Picker.Item.create
                    ~id:c.ref_
                    ~detail:"prigh's: its host gets short-lived tokens"
                    ~search:c.ref_
                    ~marked:(current (Some c.ref_))
                    c.label))
         })
;;

let set_adapter_login (m : Model.t) ~adapter login =
  ( m
  , [ call
        (Set_adapter_login
           { adapter
           ; login =
               (if String.Caseless.equal login "own" then None else Some login)
           })
        ~tag:(Adapter_login_saved adapter)
    ] )
;;

let adapters_command (m : Model.t) rest =
  match Prigh_ui.Adapters_command.parse rest with
  | Error e -> error m (String.capitalize (Error.to_string_hum e))
  | Ok Retry -> m, [ call Retry_models ]
  | Ok (List { refresh }) ->
    let m, cmds = open_settings ~section:Engines m in
    if refresh
    then (
      let m, more = fetch_adapters ~refresh m in
      m, cmds @ more)
    else m, cmds
  | Ok (Import _) when Option.is_some m.adapters.importing ->
    (* Still looking for the last one: a second click is not a second
       import. *)
    m, []
  | Ok (Import { adapter; host }) ->
    ( { m with adapters = Adapters_page.importing m.adapters (Some adapter) }
    , [ call
          (Import_adapter_login { adapter; host; confirm = false })
          ~tag:Adapter_import_found
      ] )
  | Ok (Login { adapter; login = Some login }) ->
    set_adapter_login m ~adapter:(Option.value adapter ~default:"codex") login
  | Ok (Login { adapter; login = None }) ->
    if List.is_empty m.adapters.logins
    then
      ( m
      , [ call
            (List_adapters { refresh = false })
            ~tag:(Adapter_logins_loaded adapter)
        ] )
    else adapter_logins_picker m ~adapter
;;

let generate_model_summary config =
  String.capitalize (Prigh_ui.Generate_model_command.summary config)
;;

let set_generate_model (m : Model.t) action =
  with_config m ~f:(fun config ->
    let config = Prigh_ui.Generate_model_command.apply action config in
    ( { m with config = Some config }
    , [ set_config
          config
          ~fields:
            (List.map (Prigh_ui.Generate_model_command.fields action) ~f:fst)
          ~tag:Generate_model_saved
      ] ))
;;

let generate_models_picker (m : Model.t) =
  with_config m ~f:(fun config ->
    open_picker
      m
      (Picker
         { kind = Generate_models
         ; picker =
             models_picker
               m
               ~title:"Drafting model"
               ~current:config.generate_model
               ~leading:
                 [ Picker.Item.create
                     ~id:"off"
                     ~detail:"the session's model"
                     ~search:"off default session"
                     ~marked:(Option.is_none config.generate_model)
                     "Default"
                 ]
         }))
;;

let generate_model_command (m : Model.t) rest =
  match Prigh_ui.Generate_model_command.parse rest with
  | Show -> generate_models_picker m
  | Error e -> error m (String.capitalize e)
  | Set_model _ as action -> set_generate_model m action
;;

let approval_model_summary config =
  String.capitalize (Prigh_ui.Approval_model_command.summary config)
;;

let set_approval_model (m : Model.t) action =
  with_config m ~f:(fun config ->
    let config = Prigh_ui.Approval_model_command.apply action config in
    ( { m with config = Some config }
    , [ set_config
          config
          ~fields:
            (List.map (Prigh_ui.Approval_model_command.fields action) ~f:fst)
          ~tag:Approval_model_saved
      ] ))
;;

let approval_models_picker (m : Model.t) =
  with_config m ~f:(fun config ->
    open_picker
      m
      (Picker
         { kind = Approval_models
         ; picker =
             models_picker
               m
               ~title:"Approval model"
               ~current:config.approval_model
               ~leading:
                 [ Picker.Item.create
                     ~id:"off"
                     ~detail:"the session's model"
                     ~search:"off default session"
                     ~marked:(Option.is_none config.approval_model)
                     "Default"
                 ]
         }))
;;

let approval_model_command (m : Model.t) rest =
  match Prigh_ui.Approval_model_command.parse rest with
  | Show -> approval_models_picker m
  | Error e -> error m (String.capitalize e)
  | Set_model _ as action -> set_approval_model m action
;;

let naming_summary config =
  String.capitalize (Prigh_ui.Naming_command.summary config)
;;

(* The backend resolves the model as /model does, and says which models
   come closest to one it doesn't know. *)
let set_naming (m : Model.t) action =
  with_config m ~f:(fun config ->
    ( { m with config = Some (Prigh_ui.Naming_command.apply action config) }
    , [ set_config
          (Prigh_ui.Naming_command.apply action config)
          ~fields:(List.map (Prigh_ui.Naming_command.fields action) ~f:fst)
          ~tag:Naming_saved
      ] ))
;;

let naming_models_picker (m : Model.t) =
  with_config m ~f:(fun config ->
    open_picker
      m
      (Picker
         { kind = Naming_models
         ; picker =
             models_picker
               m
               ~title:"Naming model"
               ~current:config.naming_model
               ~leading:
                 [ Picker.Item.create
                     ~id:"off"
                     ~detail:"the drafting model, else the session's"
                     ~search:"off default drafting generate session"
                     ~marked:(Option.is_none config.naming_model)
                     "Default"
                 ]
         }))
;;

let naming_command (m : Model.t) rest =
  match Prigh_ui.Naming_command.parse rest with
  | Error _ when String.equal (String.strip rest) "model" ->
    naming_models_picker m
  | Show -> with_config m ~f:(fun c -> toast m (naming_summary c))
  | Error e -> error m (String.capitalize e)
  | Set_model _ as action -> set_naming m action
;;

let auto_archive_summary config =
  String.capitalize (Prigh_ui.Auto_archive_command.summary config)
;;

(* The backend tells every client to list the sessions again. *)
let set_auto_archive (m : Model.t) action =
  with_config m ~f:(fun was ->
    let config = Prigh_ui.Auto_archive_command.apply action was in
    let m =
      remember_on
        m
        Archive_days
        ~was:was.archive_after_days
        ~now:config.archive_after_days
    in
    ( { m with config = Some config }
    , [ set_config
          config
          ~fields:
            (List.map (Prigh_ui.Auto_archive_command.fields action) ~f:fst)
          ~tag:Auto_archive_saved
      ] ))
;;

let auto_archive_command (m : Model.t) rest =
  match Prigh_ui.Auto_archive_command.parse rest with
  | Show -> with_config m ~f:(fun c -> toast m (auto_archive_summary c))
  | Error e -> error m (String.capitalize e)
  | Set _ as action -> set_auto_archive m action
;;

let resume_summary config =
  String.capitalize (Prigh_ui.Resume_command.summary config)
;;

(* The backend cancels a scheduled resume when it is turned off. *)
let set_resume (m : Model.t) action =
  with_config m ~f:(fun was ->
    let config = Prigh_ui.Resume_command.apply action was in
    save_config
      m
      config
      ~fields:(List.map (Prigh_ui.Resume_command.fields action) ~f:fst)
      ~notice:(resume_summary config))
;;

let resume_command (m : Model.t) rest =
  match Prigh_ui.Resume_command.parse rest with
  | Show ->
    current_state m ~f:(fun s ->
      toast
        m
        (String.capitalize
           (Prigh_ui.Loop_status.describe_resume s ~utc_offset:m.utc_offset
            ^ Option.value_map m.config ~default:"" ~f:(fun c ->
              "; " ^ Prigh_ui.Resume_command.summary c))))
  | Now -> m, [ rpc "resume_now" [] ~tag:(Notice "Resuming now") ]
  | Cancel ->
    ( m
    , [ rpc
          "cancel_resume"
          []
          ~tag:(Notice "Automatic resume cancelled: send a message to retry")
      ] )
  | Error e -> error m (String.capitalize e)
  | Set _ as action -> set_resume m action
;;

let save_about_you (m : Model.t) =
  match About_you.save m.about_you with
  | about_you, Some request ->
    { m with about_you }, [ call request ~tag:About_you_saved ]
  | about_you, None -> { m with about_you }, []
;;

let save_instruction (m : Model.t) =
  match Instruction_notes.save m.instructions with
  | instructions, Some request ->
    { m with instructions }, [ call request ~tag:Instruction_saved ]
  | instructions, None -> { m with instructions }, []
;;

let save_memory (m : Model.t) =
  match Memory_notes.save m.memory with
  | memory, Some request ->
    { m with memory }, [ call request ~tag:Memory_saved ]
  | memory, None -> { m with memory }, []
;;

(* The settings page's numbers behind a switch, as they are ([None]: the
   backend's settings not loaded yet). *)
let number (m : Model.t) (key : Switched_off.Key.t) =
  match key with
  | Archive_days -> Option.map m.config ~f:(fun c -> c.archive_after_days)
  | Compact_at ->
    Option.map m.config ~f:(fun c -> Float.of_int c.compact_at_tokens)
  | Budget ->
    Option.map m.config ~f:(fun c -> Option.value c.max_budget_usd ~default:0.)
;;

(* Sets one ([0]: off). *)
let set_number (m : Model.t) (key : Switched_off.Key.t) value =
  match key with
  | Archive_days ->
    set_auto_archive m (Prigh_ui.Auto_archive_command.Action.Set value)
  | Compact_at -> set_compaction m (Set_at (Float.iround_nearest_exn value))
  | Budget -> set_default m (Budget (Option.some_if Float.(value > 0.) value))
;;

let commit_compact_at (m : Model.t) =
  match Compact_at.commit m.compact_at with
  | compact_at, Some n ->
    set_number { m with compact_at } Compact_at (Float.of_int n)
  | compact_at, None -> { m with compact_at }, []
;;

let commit_archive_after (m : Model.t) =
  match Archive_after.commit m.archive_after with
  | archive_after, Some days ->
    set_number { m with archive_after } Archive_days days
  | archive_after, None -> { m with archive_after }, []
;;

let memory_limit_summary (config : Config.t) (field : Memory_limits.Field.t) =
  match field with
  | Note_max_bytes ->
    (match config.memory_note_max_bytes with
     | Some n -> sprintf "Max note size set to %d bytes" n
     | None ->
       sprintf
         "Max note size reset to default (%d bytes)"
         Memory_limits.default_note_max_bytes)
  | Max_notes ->
    (match config.memory_max_notes with
     | Some n -> sprintf "Max notes set to %d" n
     | None ->
       sprintf "Max notes reset to default (%d)" Memory_limits.default_max_notes)
;;

let set_memory_limit (m : Model.t) (field : Memory_limits.Field.t) value =
  with_config m ~f:(fun was ->
    let config =
      match field with
      | Note_max_bytes -> { was with memory_note_max_bytes = value }
      | Max_notes -> { was with memory_max_notes = value }
    in
    let memory_limits = Memory_limits.clear m.memory_limits field in
    ( { m with config = Some config; memory_limits }
    , [ set_config
          config
          ~fields:[ Memory_limits.Field.config_field field ]
          ~tag:(Memory_limits_saved field)
      ] ))
;;

let commit_memory_limit (m : Model.t) field =
  match Memory_limits.commit m.memory_limits field with
  | memory_limits, Some value ->
    set_memory_limit { m with memory_limits } field value
  | memory_limits, None -> { m with memory_limits }, []
;;

let set_computer_stop_on_input (m : Model.t) on =
  with_config m ~f:(fun config ->
    if Bool.equal config.computer_stop_on_input on
    then m, []
    else
      save_config
        m
        { config with computer_stop_on_input = on }
        ~fields:[ "computer_stop_on_input" ]
        ~notice:
          (if on
           then "Computer use stops on mouse or keyboard input"
           else "Computer use keeps running on mouse or keyboard input"))
;;

let set_computer_stop_keybind (m : Model.t) keybind =
  with_config m ~f:(fun config ->
    let m = { m with computer_keybind = Computer_keybind.empty } in
    if Option.equal String.equal config.computer_stop_keybind keybind
    then m, []
    else
      save_config
        m
        { config with computer_stop_keybind = keybind }
        ~fields:[ "computer_stop_keybind" ]
        ~notice:
          (match keybind with
           | Some kb -> sprintf "Computer use stop keybind: %s" kb
           | None -> "Computer use stop keybind disabled"))
;;

let commit_computer_stop_keybind (m : Model.t) =
  match Computer_keybind.commit m.computer_keybind with
  | computer_keybind, Unchanged -> { m with computer_keybind }, []
  | computer_keybind, Set keybind ->
    set_computer_stop_keybind { m with computer_keybind } keybind
;;

let set_computer_monitor (m : Model.t) monitor =
  let monitor =
    Option.bind monitor ~f:(fun s ->
      let trimmed = String.strip s in
      Option.some_if (not (String.is_empty trimmed)) trimmed)
  in
  with_config m ~f:(fun config ->
    let m = { m with computer_monitor_draft = None } in
    if Option.equal String.equal config.computer_monitor monitor
    then m, []
    else
      save_config
        m
        { config with computer_monitor = monitor }
        ~fields:[ "computer_monitor" ]
        ~notice:
          (match monitor with
           | Some name -> sprintf "Computer use monitor: %s" name
           | None -> "Computer use monitor: Auto"))
;;

let commit_computer_monitor (m : Model.t) =
  match m.computer_monitor_draft with
  | None -> m, []
  | Some raw -> set_computer_monitor m (Some raw)
;;

(* On: what it was before it was switched off, else its default. Whatever
   was typed in its field goes. *)
let switch_number (m : Model.t) (key : Switched_off.Key.t) on =
  match number m key with
  | None -> m, []
  | Some current when Bool.equal on Float.(current > 0.) -> m, []
  | Some _ ->
    let m =
      match key with
      | Archive_days -> { m with archive_after = Archive_after.empty }
      | Compact_at -> { m with compact_at = Compact_at.empty }
      | Budget ->
        { m with default_fields = Default_fields.clear m.default_fields Budget }
    in
    let default =
      match key with
      | Archive_days -> Config.default.archive_after_days
      | Compact_at -> 200_000.
      | Budget -> New_default.budget_usd
    in
    set_number
      m
      key
      (if on then Switched_off.value m.switched_off key ~default else 0.)
;;

let last_reply (m : Model.t) =
  List.rev (Chat.entries m.chat)
  |> List.find_map ~f:(fun (entry : Chat.Entry.t) ->
    match entry with
    | Assistant { message; _ } ->
      (match
         List.filter_map message.content ~f:(function
           | Text t when not (String.is_empty (String.strip t)) ->
             Some (String.strip t)
           | _ -> None)
       with
       | [] -> None
       | texts -> Some (String.concat ~sep:"\n\n" texts))
    | _ -> None)
;;

let copy_last (m : Model.t) =
  match last_reply m with
  | None -> error m "Nothing to copy yet: no reply in this session."
  | Some text ->
    ( m
    , [ Command.Copy { text; copied = "Copied the last reply to the clipboard" }
      ] )
;;

(* A newer question replaces (and cancels) the previous one. *)
let start_btw (m : Model.t) question =
  let id = sprintf "btw-%d" (m.btw_seq + 1) in
  ( { m with btw = Some (Btw.create ~id ~question); btw_seq = m.btw_seq + 1 }
  , cancel_btw m
    @ [ rpc "btw" [ "question", str question; "btw_id", str id ] ~tag:(Btw id) ]
  )
;;

let close_btw (m : Model.t) =
  { m with btw = None }, cancel_btw m @ [ focus_editor ]
;;

let update_btw (m : Model.t) id ~f =
  match m.btw with
  | Some btw when String.equal btw.id id -> { m with btw = Some (f btw) }
  | _ -> m
;;

let open_prompt (m : Model.t) prompt =
  let m, cmds = open_dialog m ~focus:"dialog-input" (Prompt prompt) in
  let method_, params =
    Prompt.listing
      prompt
      ~active_host:
        (Option.value_map m.state ~default:Host.backend_id ~f:(fun s ->
           s.active_host))
  in
  m, cmds @ [ rpc method_ params ~tag:(Prompt_paths prompt.input) ]
;;

(* The directory belongs to the host, so switching asks for the one to use
   there, prefilled with the current one. *)
let host_prompt (m : Model.t) (host : Host.t) =
  open_prompt
    m
    (Prompt.create
       ~input:(Option.value_map m.state ~default:host.cwd ~f:(fun s -> s.cwd))
       (Host_cwd { host = host.id; name = host_label m host }))
;;

let switch_host (m : Model.t) arg =
  current_state m ~f:(fun state ->
    let here (h : Host.t) =
      String.equal arg "here"
      && Option.exists m.hello ~f:(fun hello ->
        String.equal hello.client_id h.id)
    in
    match
      List.filter state.hosts ~f:(fun h ->
        String.equal h.id arg || String.equal h.name arg || here h)
    with
    | [ host ] -> host_prompt m host
    | [] ->
      error
        m
        (sprintf
           "No tool host “%s”: one of %s (/host picks one)."
           arg
           (String.concat ~sep:", " (List.map state.hosts ~f:(fun h -> h.name))))
    | _ -> hosts_picker m)
;;

let export (m : Model.t) path =
  let format =
    if String.is_suffix path ~suffix:".jsonl" then "jsonl" else "markdown"
  in
  rpc
    "export"
    (("format", str format)
     :: (if String.is_empty path then [] else [ "path", str path ]))
    ~tag:Exported
  |> fun cmd -> m, [ cmd ]
;;

let change_dir ?(if_missing = Dir_change.If_missing.Ask) ~target path =
  call (Change_dir { target; path; if_missing }) ~tag:(Dir_changed target)
;;

let submit_prompt (m : Model.t) (prompt : Prompt.t) =
  let path = String.strip prompt.input in
  let busy = { m with dialog = Some (Prompt { prompt with busy = true }) } in
  match prompt.action, path with
  | Export, path ->
    let m, cmds = export busy path in
    m, cmds
  | (Cd | Mkdir | Host_cwd _ | Import), "" ->
    ( { m with
        dialog =
          Some
            (Prompt { prompt with error = Some "Type a path (Esc cancels)." })
      }
    , [] )
  | Cd, path -> busy, [ change_dir ~target:Cwd path ]
  | Mkdir, path -> busy, [ change_dir ~if_missing:Create ~target:Cwd path ]
  | Host_cwd { host; name }, path ->
    busy, [ change_dir ~target:(Host { id = host; name }) path ]
  | Import, path -> busy, [ rpc "import" [ "path", str path ] ~tag:Imported ]
;;

let with_prompt (m : Model.t) ~f =
  match m.dialog with
  | Some (Prompt prompt) -> f prompt
  | _ -> m, []
;;

let prompt_input (m : Model.t) prompt =
  let m = { m with dialog = Some (Prompt prompt) } in
  let method_, params =
    Prompt.listing
      prompt
      ~active_host:
        (Option.value_map m.state ~default:Host.backend_id ~f:(fun s ->
           s.active_host))
  in
  m, [ rpc method_ params ~tag:(Prompt_paths prompt.input) ]
;;

(* An inline failure keeps the dialog open so that the answer can be fixed. *)
let prompt_failed (m : Model.t) e =
  match m.dialog with
  | Some (Prompt ({ busy = true; _ } as prompt)) ->
    ( { m with
        dialog = Some (Prompt { prompt with busy = false; error = Some e })
      }
    , [] )
  | _ -> error m (String.capitalize e)
;;

(* Answering a prompt or the create dialog, or [/cd PATH] typed. *)
let dir_change_failed (m : Model.t) e =
  match m.dialog with
  | Some (Create_dir ({ busy = true; _ } as d)) ->
    ( { m with
        dialog = Some (Create_dir { d with busy = false; error = Some e })
      }
    , [] )
  | _ -> prompt_failed m e
;;

let dir_changed (m : Model.t) (target : Dir_change.Target.t) outcome =
  let ours =
    match m.dialog with
    | None | Some (Prompt { busy = true; _ } | Create_dir { busy = true; _ }) ->
      true
    | Some _ -> false
  in
  match (outcome : Dir_change.Outcome.t) with
  | Missing path when ours ->
    open_dialog m (Create_dir { target; path; busy = false; error = None })
  | Missing path ->
    error
      m
      (match target with
       | Cwd -> sprintf "%s doesn't exist: /mkdir %s creates it." path path
       | Host { name; _ } ->
         sprintf "%s doesn't exist on %s: /host %s asks again." path name name)
  | Changed { cwd; created } ->
    let m, close =
      match m.dialog with
      | Some (Prompt { busy = true; _ } | Create_dir { busy = true; _ }) ->
        close_dialog m
      | _ -> m, []
    in
    let notice =
      match target, created, cwd with
      | Cwd, false, Some cwd -> "Working directory: " ^ cwd
      | Cwd, _, None -> "Working directory changed"
      | Cwd, true, Some cwd -> sprintf "Created %s and switched to it" cwd
      | Host { name; _ }, false, Some cwd ->
        sprintf "Tools run on %s, in %s" name cwd
      | Host { name; _ }, _, None -> "Tools run on " ^ name
      | Host { name; _ }, true, Some cwd ->
        sprintf "Created %s: tools run on %s, in it" cwd name
    in
    let m, cmds = toast m notice in
    m, close @ cmds
;;

let prompt_succeeded (m : Model.t) =
  match m.dialog with
  | Some (Prompt { busy = true; _ }) -> close_dialog m
  | _ -> m, []
;;

let help_command (m : Model.t) name =
  let name = String.chop_prefix_if_exists name ~prefix:"/" in
  match Slash.find ~superuser:(superuser m) name with
  | Some spec -> toast m (sprintf "%s: %s" (Slash.Spec.usage spec) spec.help)
  | None ->
    error
      m
      (match Slash.closest ~superuser:(superuser m) name with
       | Some spec -> sprintf "No command /%s. Did you mean /%s?" name spec.name
       | None -> sprintf "No command /%s: /help lists them." name)
;;

let retry_connection (m : Model.t) =
  match m.connection with
  | Connected -> toast m "The backend is connected."
  | Reconnecting { attempt; _ } ->
    let generation = m.generation + 1 in
    let m =
      { m with
        connection = Reconnecting { attempt; generation }
      ; generation
      ; drops = Drops.retry m.drops
      }
    in
    let m, cmds = toast m "Reconnecting now…" in
    ( m
    , cmds
      @ [ Command.Reconnect
            { generation
            ; delay_ms = 0
            ; session = Option.map m.state ~f:(fun s -> s.session_id)
            }
        ] )
;;

(* ---- notifications ----------------------------------------------------- *)

(* [/notify on] from a key press or a click: the browser asks for permission
   only in response to the user. *)
let set_notifications (m : Model.t) enabled =
  let m = { m with notifications = { m.notifications with enabled } } in
  let save =
    save_pref m Key.notify (Some (if enabled then `True else `False))
  in
  if not enabled
  then (
    let m, cmds = toast m "Notifications off: /notify on turns them on" in
    m, save @ cmds)
  else (
    match m.notifications.permission with
    | Default -> m, save @ [ Command.Request_notification_permission ]
    | Granted ->
      let m, cmds = toast m (Page_notify.describe m.notifications) in
      m, save @ cmds
    | Denied | Unsupported ->
      let m, cmds = error m (Page_notify.describe m.notifications) in
      m, save @ cmds)
;;

(* ---- accounts ---------------------------------------------------------- *)

let own_user (m : Model.t) = Option.bind m.hello ~f:(fun h -> h.user)

let account_menu (m : Model.t) =
  let others =
    List.filter_mapi m.accounts ~f:(fun i account ->
      if Option.exists m.account ~f:(Accounts.Account.same account)
      then None
      else
        Some
          (Picker.Item.create
             ~id:(sprintf "switch %d" i)
             ~detail:(Accounts.Account.host account)
             (Accounts.Account.name account)))
  in
  let acting = Option.bind m.hello ~f:Hello_reply.acting_as in
  let act =
    match m.users, acting, own_user m with
    | None, _, _ -> []
    | Some _, None, _ ->
      [ Picker.Item.create
          ~id:"act"
          ~detail:"see and work in another user's sessions"
          "Act as…"
      ]
    | Some _, Some other, own ->
      [ Picker.Item.create
          ~id:"act"
          ~detail:(sprintf "now acting as %s" other)
          "Act as…"
      ; Picker.Item.create
          ~id:"back"
          ~detail:"your own sessions"
          ("Back to " ^ Option.value own ~default:"yourself")
      ]
  in
  Dialog.Picker
    { kind = Accounts
    ; picker =
        Picker.create
          ~title:"Account"
          (others
           @ act
           @ [ Picker.Item.create
                 ~id:"add"
                 ~detail:"sign in as another user, or to another backend"
                 "Add account…"
             ; (if m.notifications.enabled
                then
                  Picker.Item.create
                    ~id:"notify off"
                    ~detail:
                      "stop telling you what happens while the tab is hidden"
                    "Turn notifications off"
                else
                  Picker.Item.create
                    ~id:"notify on"
                    ~detail:"when a turn ends or something waits for you"
                    "Turn notifications on")
             ; Picker.Item.create ~id:"settings" ~detail:"Ctrl+," "Settings"
             ; Picker.Item.create ~id:"help" ~detail:"/help" "Commands and keys"
             ; Picker.Item.create
                 ~id:"signout"
                 ~detail:"forget this account in this browser"
                 "Sign out"
             ]
           @
           if m.desktop
           then
             [ Picker.Item.create
                 ~id:"quit"
                 ~detail:"close the desktop app and its tool host (Ctrl+Q)"
                 "Quit prigh"
             ]
           else [])
    }
;;

let users_picker (m : Model.t) users =
  let namespace = Option.bind m.hello ~f:(fun h -> h.namespace) in
  let own = own_user m in
  open_picker
    { m with users = Some users }
    (Picker
       { kind = Users
       ; picker =
           Picker.create
             ~title:"Act as"
             (List.map users ~f:(fun user ->
                Picker.Item.create
                  ~id:user
                  ~detail:
                    (if Option.equal String.equal own (Some user)
                     then "you"
                     else "")
                  ~marked:(Option.equal String.equal namespace (Some user))
                  user))
       })
;;

let act_as (m : Model.t) user =
  m, [ rpc "set_user" [ "user", str user ] ~tag:User_switched ]
;;

(* Everything but the connection belongs to the user we were. *)
let user_switched (m : Model.t) (hello : Hello_reply.t) =
  let cancel = cancel_btw m @ cancel_generate m in
  let m =
    { m with
      hello = Some hello
    ; login_users = String.Map.empty
    ; models = []
    ; catalogue = Loading
    ; auth = []
    ; share_targets = []
    ; state = None
    ; chat = Chat.empty
    ; paging = Paging.all
    ; chat_cache = Chat_cache.empty
    ; jump = Jump.empty
    ; trimmed = Trimmed.empty
    ; sessions = []
    ; marks = Session_marks.empty
    ; session_hits = None
    ; archived_open = false
    ; confirms = []
    ; confirm_reason = None
    ; questions = []
    ; queue = Queued.empty
    ; agent_queues = []
    ; dialog = None
    ; return_to_settings = false
    ; theme_preview = None
    ; cancelled_login = None
    ; toasts = []
    ; field_menu = None
    ; draft = ""
    ; cursor = 0
    ; history = History.empty
    ; completion = None
    ; btw = None
    ; generate = Generate.empty
    ; downsizing = []
    ; git_bar = Git_bar.empty
    ; session_card = Session_card.default
    ; agent_jobs = []
    ; agent_poll = None
    ; subagent_chat = None
    ; images = []
    ; pasted = []
    ; paste_undo = None
    ; review_drawer = false
    ; status_tray = false
    ; context_card = false
    ; scrolled_up = false
    ; transcript_filter = Transcript_filter.all
    ; terminal = Terminal.closed
    ; files = Files.closed
    ; code = Code_editor.empty
    ; review = Code_review.empty
    ; review_memory = Review_memory.empty
    ; model_menu = Model_menu.init
    ; presets = Preset_editor.shipped
    ; previous_presets = Preset_editor.retired
    ; active_preset = None
    ; favourite_models = []
    ; skills = Skills.empty
    ; worktrees = Worktrees.reset m.worktrees
    ; repo_worktrees = Repo_listings.empty
    ; pending = In_flight.none
    ; session_gone = None
    ; want_temporary = None
    ; leaving = None
    ; leave_ok = false
    ; landing = false
    ; outputs_loading = String.Set.empty
    ; folds = String.Set.empty
    ; ui = Ui_state.empty
    ; agents = Agents.empty
    ; forges = Forges.empty
    ; backups = None
    ; backing_up = false
    ; nix_gc = { Nix_gc.empty with collecting = m.nix_gc.collecting }
    ; usage = Usage_page.empty
    ; adapters = Adapters_page.empty
    ; memory = Memory_notes.empty
    ; memory_limits = Memory_limits.empty
    ; instructions = Instruction_notes.empty
    ; about_you = About_you.empty
    ; mcp = Mcp_page.empty
    ; config = None
    ; compact_at = Compact_at.empty
    ; archive_after = Archive_after.empty
    ; computer_keybind = Computer_keybind.empty
    ; computer_monitor_draft = None
    ; default_fields = Default_fields.empty
    ; switched_off = Switched_off.empty
    }
  in
  let m, cmds =
    toast
      m
      (match Hello_reply.acting_as hello, hello.user with
       | Some other, _ -> sprintf "Acting as %s" other
       | None, Some own -> sprintf "Back to %s" own
       | None, None -> "Switched user")
  in
  m, cancel @ cmds @ session_focus m @ startup @ fetch_prefs m
;;

let account_chosen (m : Model.t) id =
  match String.lsplit2 id ~on:' ', id with
  | Some ("switch", i), _ ->
    (match Option.bind (Int.of_string_opt i) ~f:(List.nth m.accounts) with
     | Some account ->
       { m with pending = In_flight.none }, [ Command.Switch_account account ]
     | None -> m, [])
  | _, "act" -> loading m "Act as" [ rpc "list_users" [] ~tag:(Users Picker) ]
  | _, "back" ->
    (match own_user m with
     | Some own -> act_as m own
     | None -> m, [])
  | _, "add" -> m, [ Command.Add_account ]
  | _, "signout" -> m, [ Command.Sign_out ]
  | _, "quit" -> quit_desktop m
  | _, "settings" -> open_settings m
  | _, "help" -> open_dialog m Help
  | _, ("notify on" | "notify off") ->
    let m, close = close_dialog m in
    let m, cmds = set_notifications m (String.equal id "notify on") in
    m, close @ cmds
  | _ -> m, []
;;

let entries_picker (m : Model.t) (purpose : Entries_purpose.t) json =
  match Session_tree.of_json json with
  | Error e -> error m (Error.to_string_hum e)
  | Ok (head, entries) ->
    (match purpose with
     | Rewind ->
       (match Session_tree.user_items entries with
        | [] -> toast m "No messages yet: there is nothing to go back to."
        | items ->
          open_picker
            m
            (Picker
               { kind = Rewind entries
               ; picker = Picker.create ~title:"Rewind to" items
               }))
     | Tree ->
       (match Session_tree.tree_items entries ~head with
        | [] -> toast m "No messages yet: the tree is empty."
        | items ->
          (* The head may be a model change or a name: highlight the last
             message before it. *)
          let highlight =
            List.rev items
            |> List.find ~f:(fun (i : Picker.Item.t) -> i.marked)
            |> Option.map ~f:(fun (i : Picker.Item.t) -> i.id)
          in
          ignore (head : string option);
          open_picker
            m
            (Picker
               { kind = Tree
               ; picker = Picker.create ?highlight ~title:"Session tree" items
               })))
;;

let open_skills (m : Model.t) ~query =
  current_state m ~f:(fun state ->
    match Skills.place (Some state) with
    | None -> m, []
    | Some place ->
      loading
        m
        "Skills"
        [ call List_skills ~tag:(Skills { place; purpose = Picker query }) ])
;;

(* From the /mcp picker the sign-in has a dialog of its own; from the
   settings, the server's row offers the page. *)
let mcp_sign_in ~dialog (m : Model.t) ~source ~server =
  let m = { m with mcp = Mcp_page.signing_in m.mcp ~source ~name:server } in
  let m, cmds =
    if dialog
    then
      open_dialog m (Mcp_sign_in { source; server; url = None; error = None })
    else m, []
  in
  ( m
  , cmds
    @ [ call
          (Mcp_sign_in { source; server; redirect_base = m.origin })
          ~tag:(Mcp_sign_in_url { source; server })
      ] )
;;

let mcp_chosen (m : Model.t) (l : Mcp_list.t) id =
  match Mcp_servers.find l ~id with
  | None -> m, []
  | Some server ->
    (match server.status with
     | Ready -> open_dialog m (Mcp_tools server)
     | Needs_approval ->
       let m, cmds =
         toast m (sprintf "Approved %s: starting it…" server.name)
       in
       ( m
       , cmds
         @ [ call
               (Mcp_approve { source = server.source; server = server.name })
               ~tag:(Mcp (Refreshed id))
           ] )
     | Failed ->
       let m, cmds = toast m "Restarting the failed MCP servers…" in
       ( m
       , cmds
         @ [ call (List_mcp { reconnect = true }) ~tag:(Mcp (Refreshed id)) ] )
     | Needs_sign_in ->
       mcp_sign_in ~dialog:true m ~source:server.source ~server:server.name)
;;

let mcp_listed (m : Model.t) (purpose : Mcp_purpose.t) (l : Mcp_list.t) =
  let say (text, `Error error) = toast m ~error text in
  match purpose with
  | Picker ->
    if List.is_empty l.servers && List.is_empty l.problems
    then toast m Mcp_servers.none
    else open_picker m (Mcp_servers.picker l)
  | Reconnect -> say (Mcp_servers.summary l)
  | Sign_in_lookup name ->
    (match Prigh_ui.Mcp_command.find_server l name with
     | Error e -> error m (String.capitalize e ^ ": /mcp lists them.")
     | Ok s when Option.is_none s.url ->
       error
         m
         (sprintf "%s is not a remote (HTTP) server: it has no sign-in." name)
     | Ok s -> mcp_sign_in ~dialog:true m ~source:s.source ~server:s.name)
  | Sign_out_lookup name ->
    (match Prigh_ui.Mcp_command.find_server l name with
     | Error e -> error m (String.capitalize e ^ ": /mcp lists them.")
     | Ok s ->
       ( m
       , [ call
             (Mcp_sign_out { source = s.source; server = s.name })
             ~tag:(Mcp_signed_out s.name)
         ] ))
  | Auth_changed ->
    let m = { m with mcp = Mcp_page.host_listed m.mcp (Ok l) } in
    (match m.dialog with
     | Some (Mcp_sign_in { source; server; _ }) ->
       (match
          List.find l.servers ~f:(fun (s : Mcp_server.t) ->
            String.equal s.source source && String.equal s.name server)
        with
        | Some s when not (Mcp_server.Status.equal s.status Needs_sign_in) ->
          let m, cmds = close_dialog m in
          let text, `Error error =
            Mcp_servers.outcome l ~id:(Mcp_servers.id s)
          in
          let m, more = toast m ~error text in
          m, cmds @ more
        | _ -> m, [])
     | _ -> m, [])
  | Refreshed id ->
    let m, toast_cmds = say (Mcp_servers.outcome l ~id) in
    (* Back to the list, unless something else has been opened since. *)
    if Option.is_some m.dialog
    then m, toast_cmds
    else (
      let m, cmds = open_picker m (Mcp_servers.picker ~highlight:id l) in
      m, toast_cmds @ cmds)
;;

(* ---- snippets *)

let snippets (m : Model.t) = Option.map m.config ~f:(fun c -> c.snippets)

let last_prompt (m : Model.t) =
  List.rev (Chat.entries m.chat)
  |> List.find_map ~f:(function
    | Chat.Entry.User u ->
      let typed = Injected_note.typed u in
      Option.some_if (not (String.is_empty (String.strip typed))) typed
    | Assistant _ | Shell _ | Compaction _ -> None)
;;

(* At the caret: the editor's, or where the last edit left it. *)
let insert_snippet (m : Model.t) (snippet : Snippet.t) =
  let cursor = Int.clamp_exn m.cursor ~min:0 ~max:(String.length m.draft) in
  edit_at_caret
    m
    ~cursor:(cursor + String.length snippet.text)
    (String.prefix m.draft cursor
     ^ snippet.text
     ^ String.drop_prefix m.draft cursor)
;;

let snippet_action (m : Model.t) (action : Prigh_ui.Snippet_command.Action.t) =
  match action with
  | Pick snippets ->
    open_picker
      m
      (Picker
         { kind = Snippets
         ; picker =
             Picker.create
               ~title:"Snippets"
               (List.map snippets ~f:(fun (s : Snippet.t) ->
                  Picker.Item.create
                    ~id:s.name
                    ~detail:(Snippet.first_line s)
                    ~search:(s.name ^ " " ^ s.text)
                    s.name))
         })
  | Insert snippet -> insert_snippet m snippet
  | Save { snippets; notice } ->
    with_config m ~f:(fun config ->
      save_config m { config with snippets } ~fields:[ "snippets" ] ~notice)
  | Info text -> toast m text
  | Error text -> error m text
;;

(* ---- reminders *)

let reminders (m : Model.t) = Option.map m.state ~f:(fun s -> s.reminders)

(* A command that could not run, back in the editor to correct rather than
   retype, unless something else is being written there. *)
let back_in_editor (m : Model.t) command =
  if String.is_empty m.draft && List.is_empty m.images
  then set_draft m command
  else m
;;

let remind_action
      (m : Model.t)
      ~command
      (action : Prigh_ui.Remind_command.Action.t)
  =
  match action with
  | Pick reminders ->
    open_picker
      m
      (Picker
         { kind = Reminders
         ; picker =
             Picker.create
               ~title:"Reminders"
               (List.map reminders ~f:(fun (r : Reminder.t) ->
                  Picker.Item.create
                    ~id:r.name
                    ~detail:
                      (sprintf
                         "%s · %s"
                         (Reminder.Trigger.describe r.trigger)
                         (Reminder.first_line r))
                    ~search:(r.name ^ " " ^ r.text)
                    r.name))
         })
  | Info text -> toast m (String.capitalize text)
  | Error text -> error (back_in_editor m command) (String.capitalize text)
  | Add _ | Remove _ | Clear _ ->
    (match Prigh_ui.Remind_command.rpc action with
     | None -> m, []
     | Some (method_, params) ->
       let notice =
         match action with
         | Remove name -> Some (Prigh_ui.Remind_command.removed name)
         | Clear n -> Some (Prigh_ui.Remind_command.cleared n)
         | _ -> None
       in
       let m, focus =
         if Option.is_some m.dialog then close_dialog m else m, []
       in
       m, focus @ [ rpc method_ params ~tag:(Reminder { command; notice }) ])
;;

(* ---- worktrees *)

module Worktree_command = Prigh_ui.Worktree_command

let list_worktrees (m : Model.t) purpose =
  match Worktrees.place m.state with
  | Some place ->
    loading
      m
      "Worktrees"
      [ call (List_worktrees { cwd = None }) ~tag:(Worktrees { place; purpose })
      ]
  | None -> error m "No session yet: wait for it to load, then try again."
;;

let worktrees_picker (m : Model.t) (listing : Worktree.Listing.t) =
  let items =
    List.map listing.worktrees ~f:(fun w ->
      let label = Worktree.label w in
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
  in
  open_picker
    m
    (Picker
       { kind = Worktrees listing
       ; picker = Picker.create ~title:("Worktrees of " ^ listing.root) items
       })
;;

(* A new session starts there: it has nowhere to switch back to. *)
let enter_worktree ?(new_session = false) ~notice path =
  call
    (if new_session
     then Change_dir { target = Cwd; path; if_missing = Fail }
     else Enter_worktree path)
    ~tag:(Worktree_entered notice)
;;

let with_entering (m : Model.t) entering =
  { m with worktrees = Worktrees.set_entering m.worktrees entering }
;;

let open_worktree (m : Model.t) (w : Worktree.t) ~new_session =
  if w.prunable
  then
    error
      m
      (sprintf
         "The worktree %s is gone (%s was deleted): /worktree rm %s forgets it."
         (Worktree.label w)
         w.path
         (Worktree_command.target w))
  else (
    let where = sprintf "the worktree %s (%s)" (Worktree.label w) w.path in
    let m = with_entering m (Some w.path) in
    if new_session
    then
      ( { (starting m) with
          sidebar_open = m.sidebar_open && not m.narrow
        ; review_drawer = false
        }
      , [ rpc
            "new_session"
            []
            ~tag:
              (Worktree_session
                 { path = w.path; notice = "New session in " ^ where })
        ] )
    else m, [ enter_worktree ~notice:("Working in " ^ where) w.path ])
;;

let ask_remove_worktree (m : Model.t) (w : Worktree.t) ~force =
  match Worktree_command.cannot_remove w with
  | Some reason -> error m (String.capitalize reason ^ ".")
  | None ->
    open_dialog
      m
      (Remove_worktree
         { worktree = w; repo = None; force; busy = false; error = None })
;;

(* The worktree a sidebar row or the picker names, by its path. *)
let shown_worktree (m : Model.t) path =
  match m.dialog with
  | Some (Picker { kind = Worktrees listing; _ }) ->
    List.find listing.worktrees ~f:(fun w -> String.equal w.path path)
  | _ -> Worktrees.find m.worktrees path
;;

(* A worktree under a session in the sidebar that the session's listing
   does not have (another repository's, a subagent's): what is known of it,
   and its repository. *)
let session_worktree (m : Model.t) path =
  List.find_map m.sessions ~f:(fun s ->
    List.find s.worktrees ~f:(fun w -> String.equal w.path path))
  |> Option.map ~f:(fun (w : Session_worktree.t) ->
    let listed =
      List.find_map (worktree_listings m) ~f:(fun l ->
        List.find l.worktrees ~f:(fun lw -> String.equal lw.path path))
    in
    let worktree : Worktree.t =
      match listed with
      | Some listed -> listed
      | None ->
        { path = w.path
        ; branch = w.branch
        ; head = None
        ; main = false
        ; managed = true
        ; locked = false
        ; prunable = false
        ; changes = None
        ; upstream = None
        ; ahead = 0
        ; behind = 0
        ; current = false
        ; sessions = []
        }
    in
    worktree, w.root)
;;

(* From the sidebar: a worktree of any repository. *)
let ask_remove_session_worktree (m : Model.t) path =
  match shown_worktree m path, session_worktree m path with
  | Some w, _ -> ask_remove_worktree m w ~force:false
  | None, Some (w, repo) ->
    let here =
      Option.exists m.state ~f:(fun s ->
        String.equal s.cwd w.path
        || String.is_prefix s.cwd ~prefix:(w.path ^ "/"))
    in
    if here
    then
      error
        m
        (sprintf
           "This session works in %s: /cd out of it first (e.g. to %s)."
           w.path
           repo)
    else
      open_dialog
        m
        (Remove_worktree
           { worktree = w
           ; repo = Some repo
           ; force = false
           ; busy = false
           ; error = None
           })
  | None, None ->
    error m (sprintf "No worktree at %s any more: /worktree lists them." path)
;;

(* A new session working in [path]: a worktree. *)
let new_session_in (m : Model.t) path =
  ( { (starting (with_entering m (Some path))) with
      sidebar_open = m.sidebar_open && not m.narrow
    ; review_drawer = false
    }
  , [ rpc
        "new_session"
        []
        ~tag:(Worktree_session { path; notice = "New session in " ^ path })
    ] )
;;

let with_worktree (m : Model.t) path ~f =
  match shown_worktree m path with
  | Some w -> f w
  | None ->
    error m (sprintf "No worktree at %s any more: /worktree lists them." path)
;;

let remove_worktree (m : Model.t) ~force =
  match m.dialog with
  | Some (Remove_worktree ({ busy = false; worktree; _ } as d)) ->
    let force = force || d.force in
    ( { m with
        dialog =
          Some (Remove_worktree { d with force; busy = true; error = None })
      }
    , [ call
          (Remove_worktree { path = worktree.path; force; cwd = d.repo })
          ~tag:
            (Worktree_removed
               { target = Worktree_command.target worktree; force })
      ] )
  | _ -> m, []
;;

let remove_command ~force target =
  sprintf "/worktree rm %s%s" (if force then "-f " else "") target
;;

(* One with uncommitted changes is kept unless forced: say how. *)
let worktree_remove_failed (m : Model.t) ~target ~force e =
  let refused = (not force) && String.is_substring e ~substring:"force" in
  match m.dialog with
  | Some (Remove_worktree ({ busy = true; _ } as d)) ->
    let e =
      if refused
      then
        sprintf
          "%s: “%s” removes it anyway."
          (String.capitalize e)
          (Worktrees.force_label d.worktree)
      else String.capitalize e ^ "."
    in
    ( { m with
        dialog = Some (Remove_worktree { d with busy = false; error = Some e })
      }
    , [] )
  | _ ->
    let command = remove_command ~force:refused target in
    error
      (back_in_editor m command)
      (if refused
       then sprintf "%s: %s removes it anyway." (String.capitalize e) command
       else String.capitalize e ^ ".")
;;

let creating = "Creating the worktree "

let new_worktree_dialog (m : Model.t) =
  current_state m ~f:(fun state ->
    open_dialog
      m
      ~focus:(New_worktree.Field.id Branch)
      (New_worktree
         (New_worktree.create
            ~head:state.git_branch
            ~project_dir:
              (Option.map (Worktrees.listing m.worktrees) ~f:(fun l ->
                 l.project_dir))
            ())))
;;

let create_worktree (m : Model.t) (d : New_worktree.t) =
  if d.busy
  then m, []
  else (
    match New_worktree.request d with
    | Error e ->
      { m with dialog = Some (New_worktree { d with error = Some e }) }, []
    | Ok (branch, base) ->
      ( { m with
          dialog = Some (New_worktree { d with busy = true; error = None })
        }
      , [ call
            (Create_worktree { branch; base; cwd = None })
            ~tag:
              (Worktree_created { command = New_worktree.command ~branch ~base })
        ] ))
;;

let worktree_created (m : Model.t) (c : Worktree.Created.t) =
  let m, close =
    match m.dialog with
    | Some (New_worktree { busy = true; _ }) -> close_dialog m
    | _ -> m, []
  in
  let m =
    with_entering
      { m with
        worktrees = Worktrees.stale m.worktrees
      ; repo_worktrees = Repo_listings.stale m.repo_worktrees
      }
      (Some c.worktree.path)
  in
  let m, cmds =
    toast
      m
      ~replaces:[ creating ]
      (String.capitalize (Worktree_command.created c))
  in
  ( m
  , close
    @ cmds
    @ [ enter_worktree
          ~notice:
            (sprintf
               "Working in the worktree %s (%s)"
               (Worktree.label c.worktree)
               c.worktree.path)
          c.worktree.path
      ] )
;;

let worktree_create_failed (m : Model.t) ~command e =
  match m.dialog with
  | Some (New_worktree ({ busy = true; _ } as d)) ->
    ( { m with
        dialog =
          Some
            (New_worktree
               { d with busy = false; error = Some (String.capitalize e ^ ".") })
      }
    , [] )
  | _ ->
    toast
      (back_in_editor m command)
      ~error:true
      ~replaces:[ creating ]
      (sprintf "Couldn't create the worktree: %s." e)
;;

let worktree_target
      (m : Model.t)
      ~command
      (action : Worktree_command.Action.t)
      listing
  =
  let resolve target ~f =
    match Worktree_command.find listing target with
    | Error e -> error (back_in_editor m command) (String.capitalize e ^ ".")
    | Ok w -> f w
  in
  match action with
  | List | New _ | Back _ | Error _ -> m, []
  | Open { target; new_session } ->
    resolve target ~f:(open_worktree m ~new_session)
  | Remove { target; force } ->
    resolve target ~f:(fun w ->
      let m =
        if Option.is_some (Worktree_command.cannot_remove w)
        then back_in_editor m command
        else m
      in
      ask_remove_worktree m w ~force)
;;

(* ---- /review: the review page on a worktree, or the model's review *)

module Review_command = Prigh_ui.Review_command

(* A worktree or branch without a base named: compared as it was last. *)
let remembered (m : Model.t) (target : Code_review.Target.t) =
  match target.base with
  | Some _ -> target
  | None ->
    (match
       Option.bind
         (Review_memory.key ~own:m.review.own_root target.reviewed)
         ~f:(fun key -> Review_memory.compare m.review_memory ~key)
     with
     | Some c ->
       { target with base = c.base; direct = target.direct || c.direct }
     | None -> target)
;;

let review_show (m : Model.t) (target : Code_review.Target.t) =
  with_review m (Code_review.update m.review (Show (remembered m target)))
;;

(* What the page compares, once its diff is in: the next visit starts
   there. *)
let remember_review (m : Model.t) =
  match m.review.diff, m.review.open_ with
  | Some _, true ->
    let target = m.review.target in
    let memory =
      Review_memory.remember
        m.review_memory
        ~own:m.review.own_root
        target.reviewed
        { base = target.base; direct = target.direct }
    in
    if Review_memory.equal memory m.review_memory
    then m, []
    else
      ( { m with review_memory = memory }
      , save_pref m Key.review (Some (Review_memory.to_json memory)) )
  | _ -> m, []
;;

(* Opening the page on the session's worktree: where it was last. *)
let review_update (m : Model.t) (action : Code_review.Action.t) =
  let opening =
    match action with
    | Open None -> true
    | Toggle -> not m.review.open_
    | _ -> false
  in
  let last =
    Option.bind m.review.own_root ~f:(fun own ->
      Review_memory.last m.review_memory ~own)
  in
  match last with
  | Some reviewed
    when opening
         && Code_review.Target.equal m.review.target Code_review.Target.default
    -> review_show m { Code_review.Target.default with reviewed }
  | _ -> with_review m (Code_review.update m.review action)
;;

let review_worktree (m : Model.t) ~dir ~base =
  review_show m { reviewed = Dir dir; base; direct = false }
;;

let rec review_action (m : Model.t) ~command (action : Review_command.Action.t) =
  match action with
  | Show { target; base; direct } ->
    review_show m { reviewed = target; base; direct }
  | Named { name; base; direct; model } ->
    (match
       Option.map (Worktrees.listing m.worktrees) ~f:(fun l ->
         Worktree_command.find l name)
     with
     | Some (Ok w) ->
       review_show m { reviewed = Dir (Some w.path); base; direct }
     | Some (Error _) | None ->
       (match Worktrees.place m.state with
        | Some place ->
          ( m
          , [ call
                (List_worktrees { cwd = None })
                ~tag:
                  (Worktrees
                     { place
                     ; purpose =
                         Review_target { command; name; base; direct; model }
                     })
            ] )
        | None ->
          review_action
            m
            ~command
            (match model with
             | Some args -> Model args
             | None -> Error "no session yet: wait for it to load")))
  | Model args ->
    let m, cmds = toast m reading_review in
    ( m
    , cmds
      @ [ rpc
            "review"
            [ "args", str args ]
            ~tag:(Command_prompt (String.strip ("/review " ^ args)))
        ] )
  | Error e -> error (back_in_editor m command) (String.capitalize e ^ ".")
;;

let review_target (m : Model.t) ~command ~name ~base ~direct ~model listing =
  review_action
    m
    ~command
    (Review_command.resolve listing ~name ~base ~direct ~model)
;;

(* ---- the review page's pickers *)

let review_picker (m : Model.t) ?worktrees (which : Review_picker.Which.t) =
  match which, m.review.diff with
  | Target, Some d ->
    Some
      (Review_picker.targets
         ~worktrees:
           (match worktrees with
            | Some worktrees -> worktrees
            | None ->
              Option.value_map
                (Worktrees.listing m.worktrees)
                ~default:[]
                ~f:(fun l -> l.worktrees))
         ~reviewed:m.review.target.reviewed
         d)
  | Base, Some d -> Some (Review_picker.bases d)
  | (Target | Base), None -> None
  | Since path, _ ->
    Some
      (Review_action.picker
         m.review
         ~path
         ~me:(own_user m)
         ~time:(Model.message_time m))
;;

let open_review_pick (m : Model.t) (which : Review_picker.Which.t) =
  match m.dialog, review_picker m which with
  | Some (Review_pick p), _
    when Review_picker.Which.equal (Review_picker.which p) which ->
    close_dialog m
  | _, None -> toast m "The changes are still being read: try again."
  | _, Some p when List.is_empty (Review_picker.visible p) ->
    toast
      m
      "No review actions on this file yet: approve it or comment on it first."
  | _, Some p ->
    let m, cmds = open_dialog m ~focus:"review-pick-filter" (Review_pick p) in
    (* The worktrees as they are now: one may have been made since. *)
    ( m
    , cmds
      @
        (match which, Worktrees.place m.state with
        | Target, Some place ->
          [ call
              (List_worktrees { cwd = None })
              ~tag:(Worktrees { place; purpose = Review_pick })
          ]
        | Target, None | (Base | Since _), _ -> []) )
;;

(* The diff, the review or the worktrees changed under an open picker: its
   choices follow. *)
let refresh_review_pick ?worktrees (m : Model.t) =
  match m.dialog with
  | Some (Review_pick p) ->
    let worktrees =
      match worktrees, Review_picker.worktrees p with
      | Some w, _ -> Some w
      | None, [] -> None
      | None, w -> Some w
    in
    (match review_picker m ?worktrees (Review_picker.which p) with
     | Some fresh ->
       { m with dialog = Some (Review_pick (Review_picker.refresh p ~fresh)) }
     | None -> m)
  | _ -> m
;;

let review_picked (m : Model.t) (item : Review_picker.Item.t) =
  let m, _ = close_dialog m in
  let target = m.review.target in
  let m, cmds =
    match item.choice with
    | Review reviewed when Git_diff.Target.equal reviewed target.reviewed ->
      m, []
    | Review reviewed -> review_show m { reviewed; base = None; direct = false }
    | Base base ->
      review_show
        m
        { target with
          base = Some base
        ; direct = target.direct && not (String.equal base "HEAD")
        }
    | Since { path; index = None } -> review_update m (Follow_latest path)
    | Since { path; index = Some index } ->
      review_update m (Pick_since { path; index })
  in
  m, cmds
;;

let review_direct (m : Model.t) direct =
  let target = m.review.target in
  match m.review.diff with
  | Some d
    when not (Bool.equal d.direct direct && Bool.equal target.direct direct) ->
    (* The base the backend chose, named, so that it stays. *)
    review_show m { target with base = Some d.base; direct }
  | Some _ | None -> m, []
;;

(* A branch's name for [create_worktree]: a remote branch's local one. *)
let checkout_branch (d : Git_diff.t) rev =
  if List.mem d.branches rev ~equal:String.equal
  then Some rev
  else if List.mem d.remote_branches rev ~equal:String.equal
  then Option.map (String.lsplit2 rev ~on:'/') ~f:snd
  else None
;;

let review_checkout (m : Model.t) =
  match Code_review.read_only m.review, m.review.diff with
  | Some rev, Some d ->
    (match checkout_branch d rev with
     | None ->
       error
         m
         (sprintf
            "%s is not a branch: make one there first (/worktree new \
             BRANCH              --base %s)."
            rev
            rev)
     | Some branch ->
       let m, cmds = toast m (sprintf "%s%s…" creating branch) in
       ( m
       , cmds
         @ [ call
               (Create_worktree { branch; base = None; cwd = None })
               ~tag:
                 (Review_checked_out
                    { reviewed = Dir None
                    ; base = Some d.base
                    ; direct = d.direct
                    })
           ] ))
  | _ -> m, []
;;

let review_checked_out
      (m : Model.t)
      (target : Code_review.Target.t)
      (c : Worktree.Created.t)
  =
  let m =
    { m with
      worktrees = Worktrees.stale m.worktrees
    ; repo_worktrees = Repo_listings.stale m.repo_worktrees
    }
  in
  let m, toasts =
    toast
      m
      ~replaces:[ creating ]
      (sprintf
         "Checked out %s into %s: edit it there."
         (Worktree.label c.worktree)
         c.worktree.path)
  in
  let m, cmds =
    review_show m { target with reviewed = Dir (Some c.worktree.path) }
  in
  m, toasts @ cmds
;;

let worktree_command (m : Model.t) rest =
  let command = String.strip ("/worktree " ^ rest) in
  match Worktree_command.parse rest with
  | Error text -> error (back_in_editor m command) (String.capitalize text ^ ".")
  | List -> list_worktrees m Picker
  | New { branch; base } ->
    let m, cmds = toast m (sprintf "%s%s…" creating branch) in
    ( m
    , cmds
      @ [ call
            (Create_worktree { branch; base; cwd = None })
            ~tag:(Worktree_created { command })
        ] )
  | Back { main } ->
    (match m.state with
     | Some { home = None; _ } ->
       error
         (back_in_editor m command)
         (String.capitalize Worktree_command.no_home ^ ".")
     | Some { home; _ } ->
       ( m
       , [ call
             (Worktree_back { main })
             ~tag:(Worktree_went_back { command; home })
         ] )
     | None -> m, [])
  | (Open _ | Remove _) as action ->
    list_worktrees m (Target { command; action })
;;

(* ---- engines ------------------------------------------------------------ *)

(* [/new]'s choices, or [/engine]'s (the composer's adapters): this session's
   first. *)
let engine_choices (m : Model.t) ~switch =
  let deployed = deployed m in
  let choices =
    if switch
    then Deployed_engines.switch_targets deployed
    else Deployed_engines.choices deployed
  in
  match current_choice m with
  | Some c when List.mem choices c ~equal:Deployed_engines.Choice.equal ->
    c :: List.filter choices ~f:(Fn.non (Deployed_engines.Choice.equal c))
  | _ -> choices
;;

let engine_picker (m : Model.t) ~switch =
  let current = current_choice m in
  let items =
    List.map (engine_choices m ~switch) ~f:(fun c ->
      Picker.Item.create
        ~id:(Deployed_engines.Choice.key c)
        ~detail:(Deployed_engines.Choice.describe c)
        ~search:
          (Deployed_engines.Choice.key c ^ " " ^ Deployed_engines.Choice.label c)
        ~marked:(Option.equal Deployed_engines.Choice.equal current (Some c))
        (Deployed_engines.Choice.label c))
  in
  Dialog.Picker
    { kind = Engines { switch }
    ; picker =
        Picker.create
          ~title:(if switch then "Switch this session to" else "New session on")
          items
    }
;;

let switch_adapter (m : Model.t) (c : Deployed_engines.Choice.t) =
  let target = Option.value c.adapter ~default:c.engine in
  match c.adapter with
  | _
    when Option.equal Deployed_engines.Choice.equal (current_choice m) (Some c)
    -> toast m (sprintf "Already on %s" (Deployed_engines.Choice.label c))
  | Some _ | None ->
    let m, toast =
      toast m (sprintf "Switching to %s…" (Deployed_engines.Choice.label c))
    in
    m, call (Set_adapter { adapter = target }) :: toast
;;

let new_session ?engine ?temporary (m : Model.t) =
  let params =
    (match engine with
     | None -> []
     | Some choice -> Deployed_engines.Choice.params choice)
    @ Option.to_list
        (Option.map temporary ~f:(fun on -> "temporary", Json.bool on))
  in
  ( { (starting m) with
      sidebar_open = m.sidebar_open && not m.narrow
    ; review_drawer = false
    ; want_temporary = temporary
    }
  , rpc "new_session" params ~tag:Reload_state :: session_focus m )
;;

let temporary (m : Model.t) = Option.exists m.state ~f:(fun s -> s.temporary)

(* What leaving a temporary session would stop. *)
let temporary_working (m : Model.t) =
  match m.state with
  | Some s when s.temporary ->
    s.running
    || List.exists s.subagents ~f:(fun a -> a.running)
    || List.exists s.jobs ~f:(fun j -> j.running)
  | _ -> false
;;

let temporary_shown (m : Model.t) =
  Option.value m.want_temporary ~default:(temporary m)
;;

(* A new session with nothing in it yet: the new-session screen. *)
let fresh (m : Model.t) =
  match m.state with
  | Some s ->
    s.message_count = 0
    && List.is_empty (Chat.entries m.chat)
    && List.is_empty
         (In_flight.deliveries_for_session m.pending ~session_id:s.session_id)
  | None -> false
;;

let new_temporary_session (m : Model.t) ~temporary = new_session ~temporary m

(* The Temporary chip of the new-session screen: the empty session shown
   gives way to one of the other kind (an empty session leaves nothing). *)
let set_temporary (m : Model.t) on =
  if Bool.equal on (temporary_shown m)
  then m, session_focus m
  else new_temporary_session m ~temporary:on
;;

(* A new session on [c]. From the new-session screen the empty session shown
   gives way to it, staying temporary if it was (as the Temporary chip). *)
let new_session_on (m : Model.t) (c : Deployed_engines.Choice.t) =
  let temporary = Option.some_if (fresh m && temporary_shown m) true in
  new_session ~engine:c ?temporary m
;;

let engine_chosen (m : Model.t) ~switch arg =
  let deployed = deployed m in
  let choices =
    if switch
    then Deployed_engines.switch_targets deployed
    else Deployed_engines.choices deployed
  in
  match Deployed_engines.find_in choices arg with
  | Error e -> error m (Error.to_string_hum e)
  | Ok c
    when (not switch)
         && fresh m
         && [%equal: Deployed_engines.Choice.t option]
              (current_choice m)
              (Some c) -> m, session_focus m
  | Ok c -> if switch then switch_adapter m c else new_session_on m c
;;

let engine_command (m : Model.t) ~switch arg =
  let deployed = deployed m in
  match String.strip arg with
  | "" when switch && List.is_empty (Deployed_engines.switch_targets deployed)
    ->
    error
      m
      "This backend runs no composer adapters: start it with -engines \
       harness,composer -adapters codex,claude to switch between them."
  | "" when switch -> open_picker m (engine_picker m ~switch)
  | "" -> starting m, [ rpc "new_session" [] ~tag:Reload_state ]
  | _ when (not switch) && not (Deployed_engines.has_choice deployed) ->
    error
      m
      "This backend runs only the API engine: /new starts a session on it."
  | arg -> engine_chosen m ~switch arg
;;

(* ---- the model menu's engine ------------------------------------------- *)

module Engine_option = struct
  type t =
    { choice : Deployed_engines.Choice.t
    ; hint : string
    ; trouble : bool
    ; current : bool
    }
end

let engine_busy = "Switch after this turn (Esc stops it)"

(* The model menu's foot switches this session; a fresh one gives way to a
   new session. *)
let engine_options (m : Model.t) =
  let switch = not (fresh m) in
  let choices = engine_choices m ~switch in
  if List.length choices < 2
  then []
  else (
    let current = current_choice m in
    let host = Option.map m.state ~f:(fun (s : State.t) -> s.active_host) in
    let status adapter =
      let want_host =
        if String.is_prefix adapter ~prefix:"backend:"
        then Some Host.backend_id
        else host
      in
      match m.adapters.statuses with
      | Some (Ok statuses) ->
        List.find statuses ~f:(fun (s : Adapter_status.t) ->
          String.equal s.adapter adapter
          && Option.equal String.equal (Some s.host) want_host)
      | Some (Error _) | None -> None
    in
    List.map choices ~f:(fun (c : Deployed_engines.Choice.t) ->
      let hint, trouble =
        match Option.bind c.adapter ~f:status with
        | Some { problem = Some problem; _ } -> problem, true
        | Some s -> Adapter_status.summary s, false
        | None -> Deployed_engines.Choice.describe c, false
      in
      { Engine_option.choice = c
      ; hint
      ; trouble
      ; current = Option.equal Deployed_engines.Choice.equal current (Some c)
      }))
;;

let open_presets (m : Model.t) =
  let draft =
    Option.first_some
      (current_preset m)
      (Option.map m.state ~f:(fun state -> Preset_editor.from_model state.model))
  in
  let editor = Some (Preset_editor.create draft) in
  let m =
    { m with model_menu = { m.model_menu with editor; access_open = false } }
  in
  let m, cmds =
    if
      composer_engine m
      && Option.is_none m.adapters.statuses
      && not m.adapters.loading
    then fetch_adapters m
    else m, []
  in
  let focus =
    if Option.exists draft ~f:(fun p -> not (String.is_empty p.id))
    then "preset-selected"
    else "preset-close"
  in
  let m, probe = probe_preset_catalogue m in
  m, (Command.Focus focus :: cmds) @ probe
;;

let store_presets (m : Model.t) presets =
  let m = { m with presets } in
  let m, cmds =
    with_model_menu
      m
      ~query:""
      (Model_menu.opening (offered_models m) ~current:(current_row m))
  in
  ( m
  , cmds
    @ save_pref
        m
        Key.model_presets
        (Some (Preset_editor.encode presets m.previous_presets)) )
;;

let model_menu_engine_picker (m : Model.t) =
  if List.is_empty (engine_options m)
  then
    toast
      m
      "This backend runs one engine: start it with more (-engines, -adapters) \
       to switch here; /adapters shows them"
  else if Model.running m
  then toast m engine_busy
  else open_picker m (engine_picker m ~switch:(not (fresh m)))
;;

let keep_session (m : Model.t) =
  if not (temporary m)
  then m, []
  else (
    let m = { m with dialog = None } in
    let m, toast =
      toast m "Kept: this session is saved, and in your sessions"
    in
    m, (rpc "keep_session" [] ~tag:Reload_state :: toast) @ [ focus_editor ])
;;

(* The sidebar's listing follows the session, its directory and host, and
   the sessions' directories. *)
let follow_worktrees (before : Model.t) ((m : Model.t), cmds) =
  let moved =
    (not (phys_equal before.sessions m.sessions))
    && not
         ([%equal: (string * string) list]
            (List.map before.sessions ~f:(fun s -> s.id, s.cwd))
            (List.map m.sessions ~f:(fun s -> s.id, s.cwd)))
  in
  let m =
    if moved
    then { m with worktrees = Worktrees.sessions_moved m.worktrees }
    else m
  in
  (* A turn may have changed files, branches or worktrees. *)
  let turn_ended =
    Model.running before
    && (not (Model.running m))
    && Option.equal
         String.equal
         (Option.map before.state ~f:(fun s -> s.session_id))
         (Option.map m.state ~f:(fun s -> s.session_id))
  in
  (* The sessions' worktrees changed: their repositories are listed again,
     so that a new one is not taken for removed. *)
  let worktrees_changed =
    (not (phys_equal before.sessions m.sessions))
    && not
         ([%equal: (string * string list) list]
            (List.map before.sessions ~f:(fun s ->
               s.id, List.map s.worktrees ~f:(fun w -> w.path)))
            (List.map m.sessions ~f:(fun s ->
               s.id, List.map s.worktrees ~f:(fun w -> w.path))))
  in
  let m =
    if turn_ended
    then { m with worktrees = Worktrees.stale ~quiet:true m.worktrees }
    else if worktrees_changed
    then { m with worktrees = Worktrees.sessions_moved m.worktrees }
    else m
  in
  let m =
    if turn_ended || worktrees_changed
    then { m with repo_worktrees = Repo_listings.stale m.repo_worktrees }
    else m
  in
  let m =
    if phys_equal before.sessions m.sessions
    then m
    else (
      let own =
        Option.value_map
          (Worktrees.listing m.worktrees)
          ~default:[]
          ~f:(fun l -> [ l.root ])
      in
      { m with
        repo_worktrees =
          Repo_listings.keep
            m.repo_worktrees
            ~roots:
              (String.Set.of_list
                 (own @ Prigh_ui.Session_worktrees.roots m.sessions))
      })
  in
  match m.connection, m.state with
  | Connected, Some state when Option.is_none m.session_gone ->
    let m, own =
      match Worktrees.wanted m.worktrees m.state with
      | Some place ->
        let worktrees, seq = Worktrees.requested m.worktrees state in
        ( { m with worktrees }
        , [ call
              (List_worktrees { cwd = None })
              ~tag:(Worktrees { place; purpose = Sidebar seq })
          ] )
      | None -> m, []
    in
    (* Only the repositories on the session's tool host can be listed; its
       own repository's listing is the one above. *)
    let own_root =
      List.find_map m.sessions ~f:(fun s ->
        if String.equal s.id state.session_id
        then Option.map s.repo ~f:(fun r -> r.root)
        else None)
    in
    let roots =
      Prigh_ui.Session_worktrees.roots
        (List.filter m.sessions ~f:(fun s ->
           Option.for_all s.host ~f:(String.equal state.active_host)))
      |> List.filter ~f:(fun root ->
        not (Option.exists own_root ~f:(String.equal root)))
      |> Repo_listings.wanted m.repo_worktrees
    in
    ( { m with repo_worktrees = Repo_listings.requested m.repo_worktrees roots }
    , cmds
      @ own
      @ List.map roots ~f:(fun root ->
        call (List_worktrees { cwd = Some root }) ~tag:(Repo_worktrees root)) )
  | _ -> m, cmds
;;

let open_snippets (m : Model.t) ~cursor =
  let m =
    Option.value_map cursor ~default:m ~f:(fun cursor -> { m with cursor })
  in
  snippet_action m (Prigh_ui.Snippet_command.pick (snippets m))
;;

(* [/agents steer <n|id> TEXT], [/agents follow-up <n|id> TEXT]. *)
let agents_message (m : Model.t) rest =
  let split s =
    let s = String.lstrip s in
    match String.lfindi s ~f:(fun _ c -> Char.is_whitespace c) with
    | Some i -> String.prefix s i, String.strip (String.drop_prefix s i)
    | None -> s, ""
  in
  let verb, rest = split rest in
  let target, text = split rest in
  let usage =
    sprintf "Usage: /agents %s <n|id> <message> (/agents lists them)" verb
  in
  match target, text with
  | "", _ | _, "" -> error m usage
  | target, text ->
    let agent =
      match Agents.resolve m.agents target with
      | Some (Agent id) -> Ok id
      | Some (Job id) ->
        Error
          (sprintf
             "%s is a background job: it takes no messages (/agents lists the \
              subagents)."
             id)
      | None when Option.is_some (Int.of_string_opt target) ->
        Error
          (sprintf
             "No subagent %s: give its number (1-%d) or id; /agents lists them."
             target
             (List.length (Agents.listed m.agents)))
      (* The backend knows the subagents we have not listed yet. *)
      | None -> Ok target
    in
    (match agent with
     | Error e -> error m e
     | Ok agent ->
       message_agent
         m
         ~agent
         ~text
         ~follow_up:(String.equal verb "follow-up")
         ~draft:(String.strip ("/agents " ^ verb ^ " " ^ rest)))
;;

(* Undoing the trim before a message (its divider's Undo): that range, even
   when a trim after a message came later. *)

let trim_state (m : Model.t) = Option.bind m.state ~f:(fun s -> s.trim)

let hidden_state (m : Model.t) =
  Option.value_map m.state ~default:[] ~f:(fun (s : State.t) -> s.hidden)
;;

let untrim (m : Model.t) =
  match trim_state m with
  | None ->
    error
      m
      "Nothing is trimmed from the context: /trim picks a message to trim \
       before."
  | Some _ when m.trimmed.restoring -> m, []
  | Some _ ->
    let method_ : Request.Method.t =
      match
        List.find (hidden_state m) ~f:(fun (h : Hidden.t) ->
          Hidden.Kind.equal h.kind Trim_before)
      with
      | Some h -> Restore h
      | None -> Untrim
    in
    ( { m with trimmed = { m.trimmed with restoring = true } }
    , [ call method_ ~tag:Untrimmed ] )
;;

let untrimmed (m : Model.t) result =
  let m = { m with trimmed = { m.trimmed with restoring = false } } in
  match result with
  | Ok json ->
    decode m json Trim.Freed.of_json ~f:(fun (freed : Trim.Freed.t) ->
      context_toast
        m
        (sprintf
           "Back in the context: %d message%s (%s)"
           freed.messages
           (if freed.messages = 1 then "" else "s")
           (Trim.tokens_label freed.tokens)))
  | Error e -> error m (String.capitalize e)
;;

(* ---- deleting messages, trimming the context after a message *)

let running_error = function
  | `Delete ->
    "Cannot delete a message while a run is in progress: wait for the run to \
     end or abort it (Esc)."
  | `Trim ->
    "Cannot trim while a run is in progress: wait for the run to end or abort \
     it (Esc)."
  | `Undo_trim ->
    "Cannot undo a trim while a run is in progress: wait for the run to end or \
     abort it (Esc)."
  | `Undo_delete ->
    "Cannot undo a deletion while a run is in progress: wait for the run to \
     end or abort it (Esc)."
;;

let entry_at (m : Model.t) n =
  match List.nth (Chat.entries m.chat) (n - Chat.first m.chat) with
  | Some (User u) -> Some u.at
  | Some (Assistant { message; _ }) -> Some message.at
  | Some (Shell _ | Compaction _) | None -> None
;;

let not_in_context what =
  sprintf
    "That message is not in the model's context any more: %s lists those you \
     can %s."
    (match what with
     | `Delete -> "/delete"
     | `Trim -> "/trim after")
    (match what with
     | `Delete -> "delete"
     | `Trim -> "trim after")
;;

let undelete_entry (m : Model.t) entry =
  { m with
    trimmed =
      { m.trimmed with
        deleting = Option.fold entry ~init:m.trimmed.deleting ~f:Set.remove
      }
  }
;;

(* Hidden at once; the backend says where it is in the context. *)
let ask_delete_message (m : Model.t) n =
  match Message_index.span (Model.message_index m) n, entry_at m n with
  | None, _ | _, None -> m, []
  | Some _, Some _ when Model.running m -> error m (running_error `Delete)
  | Some span, Some at ->
    ( { m with
        trimmed = { m.trimmed with deleting = Set.add m.trimmed.deleting n }
      }
    , [ call
          Get_message_points
          ~tag:(Message_points (Delete { entry = n; index = span.first; at }))
      ] )
;;

let delete_point (m : Model.t) ~entry (point : Message_point.t) =
  let m =
    { m with
      trimmed =
        { m.trimmed with
          deleting = Option.fold entry ~init:m.trimmed.deleting ~f:Set.add
        }
    }
  in
  ( m
  , [ call (Delete_message { message = point.message }) ~tag:(Deleted { entry })
    ] )
;;

let delete_chosen (m : Model.t) (point : Message_point.t) =
  if Model.running m
  then error m (running_error `Delete)
  else
    delete_point
      m
      ~entry:(Message_index.entry_of_index (Model.message_index m) point.index)
      point
;;

(* Where the page goes once the transcript is reloaded without what this
   page took out. *)
let reveal_hidden (m : Model.t) =
  match m.trimmed.reveal_hidden, m.state with
  | Some (entry, target), Some state
    when List.exists state.hidden ~f:(fun h -> String.equal h.entry entry)
         && not (Chat_cache.loading m.chat_cache state.session_path) ->
    let m = { m with trimmed = { m.trimmed with reveal_hidden = None } } in
    (match target with
     | None -> m, [ Command.Scroll_to_hidden entry ]
     | Some index ->
       ( m
       , Option.to_list
           (Option.map
              (Message_index.entry_at (Model.message_index m) index)
              ~f:(fun n -> Command.Scroll_to_message n)) ))
  | _ -> m, []
;;

let deleted (m : Model.t) ~entry result =
  match result with
  | Ok json ->
    decode m json Hidden.of_json ~f:(fun (h : Hidden.t) ->
      let index =
        Option.bind entry ~f:(fun n ->
          Message_index.span (Model.message_index m) n)
        |> Option.map ~f:(fun (span : Message_index.Span.t) ->
          Int.max 0 (span.first - 1))
      in
      let m, cmds = toast m ~undo:h (Hidden.deleted_label h) in
      let m, reveal =
        reveal_hidden
          { m with
            trimmed =
              { m.trimmed with
                reveal_hidden = Option.map index ~f:(fun i -> h.entry, Some i)
              }
          }
      in
      m, cmds @ reveal)
  | Error e -> error (undelete_entry m entry) (String.capitalize e)
;;

let restore_hidden (m : Model.t) (h : Hidden.t) =
  if Model.running m
  then
    error
      m
      (running_error (if Hidden.is_trim h then `Undo_trim else `Undo_delete))
  else if Set.mem m.trimmed.restoring_ranges h.entry
  then m, []
  else
    ( { m with
        trimmed =
          { m.trimmed with
            restoring_ranges = Set.add m.trimmed.restoring_ranges h.entry
          }
      ; toasts =
          List.filter m.toasts ~f:(fun t ->
            not ([%equal: Hidden.t option] t.undo (Some h)))
      }
    , [ call (Restore h) ~tag:(Range_restored h.entry) ] )
;;

let restore_range (m : Model.t) entry =
  match
    List.find (hidden_state m) ~f:(fun (h : Hidden.t) ->
      String.equal h.entry entry)
  with
  | Some h -> restore_hidden m h
  | None ->
    error
      m
      "That is back in the context already: /trim undo brings back the latest \
       trim."
;;

let restored (m : Model.t) entry result =
  let m =
    { m with
      trimmed =
        { m.trimmed with
          restoring_ranges = Set.remove m.trimmed.restoring_ranges entry
        }
    }
  in
  match result with
  | Ok json ->
    decode m json Hidden.of_json ~f:(fun (h : Hidden.t) ->
      context_toast
        m
        (sprintf
           "Back in the context: %d message%s (%s)"
           h.messages
           (if h.messages = 1 then "" else "s")
           (Trim.tokens_label h.tokens)))
  | Error e -> error m (String.capitalize e)
;;

(* [/delete undo]. *)
let undelete (m : Model.t) =
  match
    List.rev (hidden_state m)
    |> List.find ~f:(fun (h : Hidden.t) -> Hidden.Kind.equal h.kind Deleted)
  with
  | None -> error m "Nothing is deleted: /delete picks a message to delete."
  | Some h -> restore_hidden m h
;;

(* [/trim undo]: the latest trim, before or after a message. *)
let untrim_latest (m : Model.t) =
  match List.rev (hidden_state m) |> List.find ~f:Hidden.is_trim with
  | Some ({ kind = Trim_after _; _ } as h) -> restore_hidden m h
  | Some { kind = Trim_before | Deleted; _ } | None -> untrim m
;;

let trim_after_title = "Trim the context after"

(* "Trim everything after this": after its tool calls' results too. *)
let ask_trim_after (m : Model.t) n =
  match Message_index.span (Model.message_index m) n, entry_at m n with
  | None, _ | _, None -> m, []
  | Some _, Some _ when Model.running m -> error m (running_error `Trim)
  | Some span, Some at ->
    loading
      m
      trim_after_title
      [ call
          Get_message_points
          ~tag:
            (Message_points
               (Trim_after { index = span.first; last = span.next - 1; at }))
      ]
;;

let message_picker (m : Model.t) ~title ~freed (points : Message_point.t list) =
  let times = Model.message_time m in
  Picker.create
    ~title
    (List.rev_map points ~f:(fun (p : Message_point.t) ->
       let text = Jump.headline p.text in
       let who =
         match p.role with
         | User -> "you"
         | Assistant -> "reply"
         | Tool_result -> "result"
       in
       Picker.Item.create
         ~id:p.message
         ~detail:
           (String.concat
              ~sep:"  "
              ([ who ]
               @ Option.to_list (Option.map p.at ~f:(Message_time.short times))
               @ Option.to_list
                   (Option.map (freed p) ~f:(fun (f : Trim.Freed.t) ->
                      sprintf
                        "%d message%s · %s"
                        f.messages
                        (if f.messages = 1 then "" else "s")
                        (Trim.tokens_label f.tokens)))))
         ~search:text
         (if String.is_empty text then "(an image)" else text)))
;;

let trim_after_confirm (m : Model.t) point =
  open_dialog m (Trim_after_confirm { point; busy = false; error = None })
;;

let same_time at (point : Message_point.t) =
  Option.is_none at
  || Option.is_none point.at
  || [%equal: Time_ns.t option] at point.at
;;

let message_points_arrived
      (m : Model.t)
      (purpose : Points_purpose.t)
      (points : Message_point.t list)
  =
  let at index =
    List.find points ~f:(fun (p : Message_point.t) -> p.index = index)
  in
  match purpose with
  | Delete_picker ->
    (match
       List.filter points ~f:(fun (p : Message_point.t) ->
         Option.is_some p.delete)
     with
     | [] -> toast m "Nothing to delete: the model's context has no messages."
     | points ->
       open_picker
         m
         (Picker
            { kind = Delete_message points
            ; picker =
                message_picker
                  m
                  ~title:"Delete a message"
                  ~freed:(fun p -> p.delete)
                  points
            }))
  | Trim_after_picker ->
    (match
       List.filter points ~f:(fun (p : Message_point.t) ->
         Option.is_some p.trim_after)
     with
     | [] ->
       toast
         m
         "Nothing to trim: no message of the model's context has anything \
          after it that can go."
     | points ->
       open_picker
         m
         (Picker
            { kind = Trim_after points
            ; picker =
                message_picker
                  m
                  ~title:"Trim the context after"
                  ~freed:(fun p -> p.trim_after)
                  points
            }))
  | Trim_before { index; at = time } ->
    (match at index with
     | Some ({ trim_before = Some freed; _ } as point) when same_time time point
       ->
       open_dialog
         m
         (Trim_confirm
            { point =
                { before = point.message
                ; index = point.index
                ; reply =
                    (match point.role with
                     | Assistant -> true
                     | User | Tool_result -> false)
                ; text = point.text
                ; at = point.at
                ; messages = freed.messages
                ; tokens = freed.tokens
                }
            ; busy = false
            ; error = None
            })
     | Some point when same_time time point ->
       error
         m
         (if List.exists points ~f:(fun p -> p.index < index)
          then
            "Trimming there would part a tool call from its result: /trim \
             lists where you can trim."
          else
            "That is the first message in the model's context: there is \
             nothing before it to trim.")
     | _ ->
       error
         m
         "That message is not in the model's context any more: /trim lists \
          those you can trim before.")
  | Delete { entry; index; at = time } ->
    (match at index with
     | Some point when same_time time point && Option.is_some point.delete ->
       delete_point m ~entry:(Some entry) point
     | _ -> error (undelete_entry m (Some entry)) (not_in_context `Delete))
  | Trim_after { index; last; at = time } ->
    (match at index, at last with
     | Some point, Some ({ trim_after = Some _; _ } as last)
       when same_time time point ->
       (* What it says is the message's; where it cuts, after its results. *)
       trim_after_confirm
         m
         { point with message = last.message; trim_after = last.trim_after }
     | Some point, Some _ when same_time time point ->
       error
         m
         (if List.for_all points ~f:(fun p -> p.index <= last)
          then
            "That is the newest message in the model's context: there is \
             nothing after it to trim."
          else
            "Trimming there would part a tool call from its result: /trim \
             after lists where you can trim.")
     | _ -> error m (not_in_context `Trim))
;;

let trim_after (m : Model.t) =
  match m.dialog with
  | Some (Trim_after_confirm ({ busy = false; point; _ } as d)) ->
    ( { m with
        dialog = Some (Trim_after_confirm { d with busy = true; error = None })
      }
    , [ call (Trim_after { after = point.message }) ~tag:Trimmed_after ] )
  | _ -> m, []
;;

let trimmed_after (m : Model.t) result =
  match result with
  | Ok json ->
    decode m json Hidden.of_json ~f:(fun (h : Hidden.t) ->
      let m, close =
        match m.dialog with
        | Some (Trim_after_confirm { busy = true; _ }) -> close_dialog m
        | _ -> m, []
      in
      let m, cmds =
        context_toast
          m
          (sprintf
             "Trimmed %d message%s (%s): Undo is on the divider"
             h.messages
             (if h.messages = 1 then "" else "s")
             (Trim.tokens_label h.tokens))
      in
      let m, reveal =
        reveal_hidden
          { m with
            trimmed = { m.trimmed with reveal_hidden = Some (h.entry, None) }
          }
      in
      m, close @ cmds @ reveal)
  | Error e ->
    (match m.dialog with
     | Some (Trim_after_confirm ({ busy = true; _ } as d)) ->
       ( { m with
           dialog =
             Some
               (Trim_after_confirm
                  { d with busy = false; error = Some (String.capitalize e) })
         }
       , [] )
     | _ -> error m (String.capitalize e))
;;

let show_hidden (m : Model.t) ~entry ~show =
  match session_path m, show, Trimmed.range m.trimmed entry with
  | Some path, true, Folded ->
    ( { m with
        trimmed =
          { m.trimmed with
            ranges = Map.set m.trimmed.ranges ~key:entry ~data:Loading
          }
      }
    , [ call (Get_hidden { entry }) ~tag:(Hidden_messages { path; entry }) ] )
  | _, false, _ ->
    ( { m with
        trimmed = { m.trimmed with ranges = Map.remove m.trimmed.ranges entry }
      }
    , [] )
  | _ -> m, []
;;

let hidden_messages (m : Model.t) ~path ~entry result =
  match Trimmed.range m.trimmed entry, result with
  | Loading, Ok json when is_current m path ->
    decode m json Trim.trimmed_of_json ~f:(fun messages ->
      ( { m with
          trimmed =
            { m.trimmed with
              ranges =
                Map.set
                  m.trimmed.ranges
                  ~key:entry
                  ~data:(Shown (Chat.of_messages messages))
            }
        }
      , [] ))
  | Loading, Error e when is_current m path ->
    error
      { m with
        trimmed = { m.trimmed with ranges = Map.remove m.trimmed.ranges entry }
      }
      (String.capitalize e)
  | _ -> m, []
;;

(* ---- a provider's logins ------------------------------------------------ *)

module Logins = Prigh_ui.Provider_logins

let logins_picker
      (m : Model.t)
      ?(query = "")
      ?(noun = "logins")
      ?note
      ~title
      rows
  =
  let items =
    List.map rows ~f:(fun (r : Logins.Row.t) ->
      Picker.Item.create ~id:r.id ~detail:r.detail ~marked:r.marked r.label)
  in
  open_picker
    m
    (Picker
       { kind = Logins { noun }
       ; picker = Picker.create ~query ?note ~title items
       })
;;

let logins_request (m : Model.t) ~command (r : Logins.Request.t) =
  ( m
  , [ rpc r.method_ r.params ~tag:(Logins_changed { command; notice = r.done_ })
    ] )
;;

(* What a login's picker or label dialog led to: from the settings page,
   back there once done. *)
let back_to_settings ~back ((m : Model.t), cmds) =
  if not back
  then m, cmds
  else (
    match m.dialog with
    | None ->
      ( { m with dialog = Some Settings; return_to_settings = false }
      , cmds @ [ Command.Focus "dialog" ] )
    | Some (Login _ | Login_label _ | Picker { kind = Logins _; _ }) ->
      { m with return_to_settings = true }, cmds
    | Some _ -> m, cmds)
;;

let login_label (m : Model.t) ~title ~command =
  open_dialog
    m
    ~focus:"dialog-input"
    (Login_label { title; command; input = ""; error = None })
;;

let start_login_as (m : Model.t) ~provider ~method_ ~label =
  let m, cmds = open_dialog m (Login (Login_flow.start provider)) in
  ( m
  , cmds
    @ [ rpc
          "login"
          (Logins.login_params m.auth ~provider ~method_ ~label:(Some label))
          ~tag:Login_started
      ] )
;;

let accounts_command (m : Model.t) rest =
  let command = String.strip ("/accounts " ^ rest) in
  match Logins.Command.parse rest with
  | Share { account; user = "" } ->
    (match Logins.shareable m.auth account, m.share_targets with
     | Error e, _ -> error m (String.capitalize e)
     | Ok _, [] -> error m "No other users on this server to share with."
     | Ok l, users ->
       logins_picker
         m
         ~noun:"users"
         ?note:(Logins.share_note l)
         ~title:(Logins.share_title l)
         (Logins.share_rows_for l users))
  | Pick query ->
    if List.is_empty (Logins.all m.auth)
    then error m "No logins yet: /login signs in to a provider."
    else
      logins_picker
        m
        ~query
        ~title:"Logins"
        (Logins.rows
           ?usage:(Option.bind m.usage.usage ~f:Result.ok)
           m.auth
           ~session:m.state)
  | Menu arg ->
    (match Logins.find m.auth arg with
     | Ok l ->
       logins_picker
         m
         ~noun:"actions"
         ~title:(Logins.title l)
         (Logins.menu l ~session:m.state)
     | Error e -> error m (String.capitalize e))
  | Remove arg ->
    (match Logins.find m.auth arg with
     | Ok l -> logins_request m ~command (Logins.logout l)
     | Error e -> error m (String.capitalize e))
  | Rename arg when not (String.is_substring arg ~substring:" to ") ->
    (match Logins.find m.auth (String.strip arg) with
     | Ok l ->
       login_label
         m
         ~title:(sprintf "Rename %s" (Logins.title l))
         ~command:(sprintf "/accounts rename %s to " l.account.ref_)
     | Error e -> error m (String.capitalize e))
  | c ->
    (match Logins.request m.auth c with
     | Ok r -> logins_request m ~command r
     | Error e -> error m (String.capitalize e))
;;

let account_command (m : Model.t) rest =
  current_state m ~f:(fun state ->
    match Logins.no_choice m.auth state with
    | Some why when String.is_empty rest -> error m (String.capitalize why ^ ".")
    | _ ->
      if String.is_empty rest
      then
        logins_picker
          m
          ~title:
            (sprintf
               "%s login for this session"
               (Logins.session_provider_name m.auth state))
          (Logins.session_rows m.auth state)
      else (
        match Logins.session_request m.auth state rest with
        | Ok r -> logins_request m ~command:("/account " ^ rest) r
        | Error e -> error m (String.capitalize e)))
;;

let run_command_unchecked (m : Model.t) ({ name; rest } : Slash.Parsed.t) =
  let none = "" in
  let words =
    String.split rest ~on:' ' |> List.filter ~f:(Fn.non String.is_empty)
  in
  match name, rest with
  | ("model" | "thinking" | "host" | "cd" | "worktree"), _
    when Option.is_some (Model.shown_subagent m) ->
    subagent_fixed
      m
      ~error:true
      (match name with
       | "host" -> Host
       | "cd" -> Folder
       | "worktree" -> Branch
       | _ -> Model)
  | "help", "" -> open_dialog m Help
  | "help", name -> help_command m name
  | "hotkeys", _ -> open_dialog m Hotkeys
  | "settings", "" -> open_settings m
  | "settings", arg -> settings_command m arg
  | "nix-gc", rest when superuser m -> nix_gc_command m rest
  | "user-info", "" -> open_settings ~section:About_you m
  | "user-info", _ ->
    error
      m
      "/user-info takes no argument here: it opens Settings, About you, where \
       you fill in the form."
  | "usage", "" -> open_settings ~section:Labs m
  | "usage", _ ->
    error m "/usage takes no argument: it opens Settings, Labs, with Refresh."
  | "memory", "" -> open_settings ~section:Memory m
  | "instructions", "" -> open_settings ~section:Custom_instructions m
  | "instructions", ("on" | "off") ->
    set_instructions_enabled m (String.equal rest "on")
  | "instructions", other ->
    error
      m
      (sprintf
         "/instructions takes on or off, not %S; /instructions alone opens \
          them in Settings, where you add, edit and remove them."
         other)
  | "memory", ("on" | "off") -> set_memory_enabled m (String.equal rest "on")
  | "memory", other ->
    error
      m
      (sprintf
         "/memory takes on or off, not %S; /memory alone shows the notes in \
          Settings."
         other)
  | "new", arg -> engine_command m ~switch:false arg
  | "engine", arg -> engine_command m ~switch:true arg
  | "temporary", _ when temporary m -> open_dialog m Temporary_menu
  | "temporary", _ -> new_temporary_session m ~temporary:true
  | "model", "" -> open_picker m (model_picker m)
  | "model", query ->
    let query, login = Prigh_ui.Model_match.split_account m.models query in
    (match Prigh_ui.Model_match.resolve m.models query with
     | Found model ->
       (match login with
        | None -> set_model m model.key
        | Some login ->
          (match Logins.find ~provider:model.provider m.auth login with
           | Ok l -> set_model ~login:(Some l) m model.key
           | Error e -> error m (String.capitalize e)))
     | Ambiguous _ -> open_picker m (model_picker ~query m)
     | Not_found suggestions ->
       error
         m
         (sprintf
            "No model matches “%s”.%s Ctrl+L lists them all."
            query
            (match suggestions with
             | [] -> none
             | l ->
               " Did you mean "
               ^ String.concat
                   ~sep:", "
                   (List.map l ~f:(fun (s : Llm.t) -> s.name))
               ^ "?")))
  | "scoped-models", _ ->
    if List.is_empty m.models
    then error m "No models yet: /login logs in to a provider."
    else open_picker m (scoped_models_dialog m)
  | "fallback", "" -> with_config m ~f:(fun c -> toast m (fallback_summary m c))
  | "fallback", "off" -> set_fallback m []
  | "fallback", _ -> set_fallback m words
  | "thinking", "" -> open_thinking_picker m
  | "thinking", level -> set_thinking m level
  | "change_default", _ -> m, [ rpc "change_default" [] ~tag:Default_saved ]
  | "theme", "" -> open_picker m (theme_picker m)
  | "theme", name -> theme_named m name
  | "accent", "" -> open_picker m (accent_picker m)
  | "accent", name -> accent_named m name
  | "corners", name -> corners_named m name
  | "font", name -> font_named m name
  | "code-font", name -> code_font_named m name
  | "filter", "" -> open_filter m
  | "filter", args ->
    (match Transcript_filter.parse m.transcript_filter args with
     | Ok filter -> set_filter m filter
     | Error e -> error m e)
  | "verbosity", "" -> open_picker m (verbosity_picker m)
  | "verbosity", name ->
    (match
       List.find Prigh_ui.Verbosity.all ~f:(fun v ->
         String.equal (Prigh_ui.Verbosity.name v) name)
     with
     | Some v -> set_verbosity m v
     | None ->
       error
         m
         (sprintf "Unknown verbosity “%s”: use quiet, normal or verbose." name))
  | "confirm", "" -> open_picker m (confirm_picker m)
  | "mode", "" -> mode_picker m
  | "mode", name -> mode_by_name m name
  | "permissions", _ -> show_permissions m
  | "confirm", ("on" | "true") -> set_confirm m true
  | "confirm", ("off" | "false") -> set_confirm m false
  | "confirm", other ->
    (match Default_mode.of_string (Web_mode.argument other) with
     | Some mode -> set_default_mode m mode
     | None ->
       error
         m
         (sprintf
            "Unknown setting “%s”: use smart or auto (full access)."
            other))
  | "budget", "" ->
    current_state m ~f:(fun s ->
      toast m (String.capitalize (Prigh_ui.Loop_status.describe_budget s)))
  | "budget", arg ->
    (match Prigh_ui.Loop_status.parse_budget arg with
     | Error e -> error m (String.capitalize e)
     | Ok usd ->
       ( m
       , [ rpc
             "set_budget"
             [ "usd", Option.value_map usd ~default:`Null ~f:Json.float ]
             ~tag:
               (Notice
                  (match usd with
                   | None -> "Budget removed: turns start whatever it costs"
                   | Some usd ->
                     sprintf
                       "Budget set to $%.2f: no turn starts once the session \
                        has cost that"
                       usd))
         ] ))
  | "resume", rest -> resume_command m rest
  | "downsize-images", _ ->
    ( m
    , [ rpc
          "downsize_images"
          []
          ~tag:(Notice "Images will be sent smaller; retrying a failed reply")
      ] )
  | "compact", instructions ->
    let m, cmds = toast m "Compacting the conversation…" in
    ( m
    , cmds
      @ [ rpc
            "compact"
            (if String.is_empty instructions
             then []
             else [ "instructions", str instructions ])
            ~tag:(Notice "Compacted the conversation")
        ] )
  | "diff", path ->
    let m, cmds = toast m reading_changes in
    ( m
    , cmds
      @ [ rpc
            "git_diff"
            (if String.is_empty path then [] else [ "path", str path ])
            ~tag:Git_diff
        ] )
  | "review", "" -> review_worktree m ~dir:None ~base:None
  | "review", args ->
    review_action
      m
      ~command:(String.strip ("/review " ^ args))
      (Review_command.parse args)
  | "init", _ -> m, [ rpc "init" [] ~tag:(Command_prompt "/init") ]
  | "notify", "" -> toast m (Page_notify.describe m.notifications)
  | "notify", "on" -> set_notifications m true
  | "notify", "off" -> set_notifications m false
  | "notify", other ->
    error
      m
      (sprintf
         "Unknown /notify argument “%s”: /notify on or /notify off (/notify \
          alone says what is on)"
         other)
  | "name", "" -> open_rename m
  | "name", name ->
    m, [ rpc "set_session_name" [ "name", str name ] ~tag:Refresh_sessions ]
  | "session", _ ->
    loading m "Session" [ rpc "session_stats" [] ~tag:Session_stats ]
  | "trace", _ -> loading m "Trace" [ rpc "trace" [] ~tag:Trace ]
  | (("hide" | "unhide") as verb), "" ->
    let hidden = String.equal verb "hide" in
    let notice =
      if hidden
      then "Child session hidden. Reopen it from /agents."
      else "Child session shown in the session list"
    in
    m, [ call (Set_hidden hidden) ~tag:(Notice notice) ]
  | (("hide" | "unhide") as verb), _ -> toast m ("Usage: /" ^ verb)
  | "sessions", _ | "switch", "" -> open_control m
  | (("archive" | "unarchive" | "pin" | "unpin") as name), key ->
    let session =
      if String.is_empty key
      then (
        let path =
          Option.value_map m.state ~default:"" ~f:(fun s -> s.session_path)
        in
        match find_session_by_path m path with
        | Some s -> Ok s
        | None -> Error "This session isn't saved yet: send a message first.")
      else find_session m key
    in
    (match session, name with
     | Ok s, "pin" -> set_pinned m s ~pinned:true
     | Ok s, "unpin" -> set_pinned m s ~pinned:false
     | Ok s, _ -> set_archived m s ~archived:(String.equal name "archive")
     | Error e, _ -> prompt_failed m e)
  | "delete", "" ->
    if Model.running m
    then error m (running_error `Delete)
    else
      loading
        m
        "Delete a message"
        [ call Get_message_points ~tag:(Message_points Delete_picker) ]
  | "delete", "undo" -> undelete m
  | "delete", keys ->
    (match
       String.split keys ~on:' '
       |> List.filter ~f:(Fn.non String.is_empty)
       |> List.map ~f:(find_session m)
       |> Result.all
     with
     | Ok sessions -> ask_delete m (List.map sessions ~f:(fun s -> s.path))
     | Error e -> prompt_failed m e)
  | "delete-archived", _ -> ask_delete_archived m
  | "switch", path -> switch_session m path
  | (("clone" | "fork") as method_), _ ->
    starting m, [ rpc method_ [] ~tag:Reload_state ]
  | "rewind", _ ->
    loading m "Rewind to" [ rpc "get_entries" [] ~tag:(Entries Rewind) ]
  | "trim", "" ->
    loading
      m
      "Trim the context"
      [ call Get_trim_points ~tag:(Trim_points Picker) ]
  | "trim", "undo" -> untrim_latest m
  | "trim", "after" ->
    if Model.running m
    then error m (running_error `Trim)
    else
      loading
        m
        trim_after_title
        [ call Get_message_points ~tag:(Message_points Trim_after_picker) ]
  | "trim", _ ->
    error
      m
      "Usage: /trim (pick the message to trim before), /trim after (pick the \
       message to trim after) or /trim undo"
  | "tree", _ ->
    loading
      m
      "Session tree"
      [ rpc "get_entries" [ "all", Json.bool true ] ~tag:(Entries Tree) ]
  | "cd", "" ->
    open_prompt
      m
      (Prompt.create
         ~input:(Option.value_map m.state ~default:"" ~f:(fun s -> s.cwd))
         Cd)
  | "cd", path -> m, [ change_dir ~target:Cwd path ]
  (* Typing names a folder in the working directory. *)
  | "mkdir", "" ->
    open_prompt
      m
      (Prompt.create
         ~input:
           (Option.value_map m.state ~default:"" ~f:(fun s ->
              if String.is_suffix s.cwd ~suffix:"/" then s.cwd else s.cwd ^ "/"))
         Mkdir)
  | "mkdir", path -> m, [ change_dir ~if_missing:Create ~target:Cwd path ]
  | "worktree", "new" -> new_worktree_dialog m
  | "worktree", rest -> worktree_command m rest
  | "default-dir", "" ->
    with_config m ~f:(fun c -> toast m (default_dir_summary c))
  | "default-dir", "off" -> set_default_dir m None
  | "default-host", rest -> default_host_command m rest
  | "default-budget", rest -> default_budget_command m rest
  | "default-dir", dir ->
    (match default_dir m dir with
     | Ok dir -> set_default_dir m (Some dir)
     | Error message -> error m message)
  | "compaction", rest -> compaction_command m rest
  | "generate-model", rest -> generate_model_command m rest
  | "adapters", rest -> adapters_command m rest
  | "approval-model", rest -> approval_model_command m rest
  | "naming", rest -> naming_command m rest
  | "auto-archive", rest -> auto_archive_command m rest
  | "host", "" -> hosts_picker m
  | "host", arg -> switch_host m arg
  | "export", "" -> open_prompt m (Prompt.create Export)
  | "export", path -> export m path
  | "import", "" -> open_prompt m (Prompt.create Import)
  | "import", path -> m, [ rpc "import" [ "path", str path ] ~tag:Imported ]
  | ("skills" | "skill:"), query -> open_skills m ~query
  | "remind", rest ->
    remind_action
      m
      ~command:(String.strip ("/remind " ^ rest))
      (Prigh_ui.Remind_command.run ~reminders:(reminders m) rest)
  | "snippet", rest ->
    snippet_action
      m
      (Prigh_ui.Snippet_command.run
         ~snippets:(snippets m)
         ~last_prompt:(last_prompt m)
         rest)
  | "mcp", rest ->
    (match Prigh_ui.Mcp_command.parse rest with
     | List ->
       loading
         m
         "MCP servers"
         [ call (List_mcp { reconnect = false }) ~tag:(Mcp Picker) ]
     | Reconnect ->
       let m, cmds = toast m "Restarting the failed MCP servers…" in
       m, cmds @ [ call (List_mcp { reconnect = true }) ~tag:(Mcp Reconnect) ]
     | Sign_in name ->
       ( m
       , [ call
             (List_mcp { reconnect = false })
             ~tag:(Mcp (Sign_in_lookup name))
         ] )
     | Sign_out name ->
       ( m
       , [ call
             (List_mcp { reconnect = false })
             ~tag:(Mcp (Sign_out_lookup name))
         ] )
     | Change { request; done_ } ->
       ( m
       , [ call
             request
             ~tag:
               (Mcp_command
                  { command = String.strip ("/mcp " ^ rest); notice = done_ })
         ] )
     | Error e ->
       error
         (back_in_editor m (String.strip ("/mcp " ^ rest)))
         (String.capitalize e))
  | "copy", _ -> copy_last m
  | "btw", "" -> error m "Usage: /btw <question> (asked aside; the run goes on)"
  | "btw", question -> start_btw m question
  | "abort", _ -> m, [ rpc "abort" [] ~tag:Restored ]
  | "files", "" -> with_files m (Files.update m.files (Open None))
  | "files", path -> with_files m (Files.update m.files (Open (Some path)))
  | "edit", path ->
    with_code
      m
      (Code_editor.update
         m.code
         (Enter (if String.is_empty path then None else Some path)))
  | "terminal", "" -> open_terminal (with_terminal_dir m None)
  | "terminal", dir -> open_terminal (with_terminal_dir m (Some dir))
  | "agents", "" -> show_session_card m
  | "agents", _ ->
    let children = child_sessions m in
    let target =
      match Int.of_string_opt rest with
      | Some n when n > 0 -> List.nth children (n - 1)
      | _ -> List.find children ~f:(fun node -> String.equal node.id rest)
    in
    (match target with
     | Some node -> switch_session m node.id
     | None ->
       (match words with
        | ("steer" | "follow-up") :: _ -> agents_message m rest
        | [ "cancel"; arg ] -> with_item m arg ~f:stop_command
        | [ "cancel" ] ->
          error m "Usage: /agents cancel <n|id> (/agents lists them)"
        | _ ->
          with_item m rest ~f:(fun m -> function
            | Agent id -> open_subagent_chat m id
            | Job id ->
              error
                m
                (sprintf
                   "%s is a background job: the session card lists it (/jobs), \
                    /jobs kill %s stops it."
                   id
                   id))))
  | "jobs", "" -> show_session_card m
  | "jobs", _ ->
    (match words with
     | [ "kill"; arg ] -> with_job m arg ~f:stop_command
     | _ -> error m "Usage: /jobs [kill <id>] (/jobs shows them)")
  | "login", "" ->
    loading m "Log in" [ rpc "auth_status" [] ~tag:(Auth_status Login_picker) ]
  | "login", _ when List.mem words "as" ~equal:String.equal ->
    (match Logins.split_as words with
     | provider :: rest, Some label ->
       start_login_as m ~provider ~method_:(List.hd rest) ~label
     | provider :: _, None when String.equal (List.last_exn words) "as" ->
       login_label
         m
         ~title:
           (sprintf "Add a %s login" (Logins.provider_name m.auth provider))
         ~command:(String.strip ("/login " ^ rest) ^ " ")
     | _ ->
       error
         m
         "/login PROVIDER [METHOD] as LABEL: type the login's label after as.")
  | "login", _ ->
    (match Forges.parse_login m.forges words with
     | Provider { provider; method_ } -> start_login m ~provider ~method_
     | Forge { host; kind; method_; again } ->
       forge_login m ~host ~kind ~method_ ~again
     | Ask_host -> forge_host_dialog m
     | Bad usage -> error m usage)
  | "logout", "" ->
    loading
      m
      "Log out"
      [ rpc "auth_status" [] ~tag:(Auth_status Logout_picker) ]
  | "logout", arg when Logins.names_login arg ->
    (match Logins.find m.auth arg with
     | Ok l -> logins_request m ~command:("/logout " ^ arg) (Logins.logout l)
     | Error e -> error m (String.capitalize e))
  | "accounts", _ -> accounts_command m rest
  | "account", _ -> account_command m rest
  | "logout", arg ->
    (match Forges.logout_host m.forges arg with
     | Some host -> forge_logout m host
     | None -> logout m arg)
  | "auth", _ ->
    let m, adapters = fetch_connections m in
    loading
      m
      "Providers"
      ([ rpc "auth_status" [] ~tag:(Auth_status Show)
       ; call Forge_status ~tag:(Forge Status)
       ]
       @ adapters)
  | "pr", rest -> pr_command m rest
  | "setusr", "" ->
    loading m "Act as" [ rpc "list_users" [] ~tag:(Users Picker) ]
  | "setusr", user ->
    (match words with
     | [ user ] -> act_as m user
     | _ -> error m (sprintf "Usage: /setusr [user] (not “%s”)" user))
  | "signout", _ -> m, [ Command.Sign_out ]
  | "retry-backend-connection", _ -> retry_connection m
  | "state", _ ->
    current_state m ~f:(fun state ->
      open_dialog
        m
        (Text
           { title = "Session state"
           ; text = Sexp.to_string_hum (State.sexp_of_t state)
           }))
  | "clear", _ ->
    toast
      { m with chat = Chat.empty; paging = Paging.all }
      "Cleared the view; the conversation is kept (a reload shows it, /new \
       starts afresh)"
  | "quit", _ -> quit_desktop m
  | name, _ ->
    error
      m
      (match Slash.closest ~superuser:(superuser m) name with
       | Some spec ->
         sprintf
           "Unknown command /%s. Did you mean /%s? (/help lists them)"
           name
           spec.name
       | None -> sprintf "Unknown command /%s: /help lists the commands." name)
;;

(* The feature a slash command needs of the session's engine: checked before
   any picker opens, so a refusal comes first. *)
let command_feature ({ name; rest } : Slash.Parsed.t)
  : Session_engine.Feature.t option
  =
  match name, String.strip rest with
  | ("fork" | "clone"), _ -> Some Fork
  | "rewind", _ -> Some Rewind
  | ("trim" | "untrim"), _ | "delete", ("" | "undo") -> Some Context_edit
  | "compact", _ -> Some Compact
  | "downsize-images", _ -> Some Downsize_images
  | "btw", q when not (String.is_empty q) -> Some Btw
  | _ -> None
;;

let run_command (m : Model.t) (parsed : Slash.Parsed.t) =
  match m.state, command_feature parsed with
  | Some s, Some feature when not (Session_engine.supports s.engine feature) ->
    error m (Session_engine.refusal s.engine feature)
  | _ -> run_command_unchecked m parsed
;;

(* What the agent waits on the user for: confirmations first, then the
   model's questions, one dialog at a time. What is shown or queued already
   is not added again ([get_pending] after the events). *)
let same_confirm (a : Pending.Confirm.t) (b : Pending.Confirm.t) =
  String.equal a.call_id b.call_id
  && Option.equal String.equal a.agent_id b.agent_id
;;

let focus_waiting (m : Model.t) =
  match m.confirms, m.questions with
  | _ :: _, _ ->
    Command.Focus
      (if Option.is_some m.confirm_reason then "confirm-reason" else "confirm")
  | [], q :: _ -> Command.Focus (Question_dialog.focus q)
  | [], [] ->
    (match m.dialog with
     | Some _ -> Command.Focus "dialog"
     | None -> focus_editor)
;;

let add_waiting (m : Model.t) ~confirms ~questions =
  let before = focus_waiting m in
  let m =
    { m with
      confirms =
        m.confirms
        @ List.filter confirms ~f:(fun c ->
          not (List.exists m.confirms ~f:(same_confirm c)))
    ; questions =
        m.questions
        @ List.filter_map questions ~f:(fun (q : Pending.Ask.t) ->
          if
            List.exists m.questions ~f:(fun (shown : Question_dialog.t) ->
              String.equal shown.call_id q.call_id)
          then None
          else Some (Question_dialog.create q))
    }
  in
  let after = focus_waiting m in
  m, if Command.equal before after then [] else [ after ]
;;

(* Answered (here, in another frontend) or withdrawn. *)
let remove_confirm (m : Model.t) ~call_id ~agent_id =
  let is_it (c : Pending.Confirm.t) =
    String.equal c.call_id call_id
    && Option.equal String.equal c.agent_id agent_id
  in
  match m.confirms with
  | first :: _ when is_it first ->
    let m =
      { m with
        confirms = List.filter m.confirms ~f:(Fn.non is_it)
      ; confirm_reason = None
      }
    in
    m, [ focus_waiting m ]
  | _ -> { m with confirms = List.filter m.confirms ~f:(Fn.non is_it) }, []
;;

let remove_question (m : Model.t) call_id =
  let is_it (q : Question_dialog.t) = String.equal q.call_id call_id in
  match m.questions with
  | first :: _ when is_it first && List.is_empty m.confirms ->
    let m = { m with questions = List.filter m.questions ~f:(Fn.non is_it) } in
    m, [ focus_waiting m ]
  | _ -> { m with questions = List.filter m.questions ~f:(Fn.non is_it) }, []
;;

let answer_confirm (m : Model.t) ~call_id ~agent_id answer ~reason =
  match
    List.find m.confirms ~f:(fun c ->
      String.equal c.call_id call_id
      && Option.equal String.equal c.agent_id agent_id)
  with
  | None -> m, []
  | Some c ->
    let m, focus = remove_confirm m ~call_id ~agent_id in
    let m, toast_cmds =
      toast m (String.capitalize (Confirm_prompt.acknowledgement c answer))
    in
    ( m
    , [ rpc
          "tool_confirm_respond"
          (Confirm_prompt.params c answer ~reason)
          ~tag:Answer
      ]
      @ focus
      @ toast_cmds )
;;

let question (m : Model.t) (action : Question_dialog.Action.t) =
  match m.confirms, m.questions with
  | [], q :: rest ->
    (match Question_dialog.update q action with
     | `Show shown ->
       let focus =
         if String.equal (Question_dialog.focus q) (Question_dialog.focus shown)
         then []
         else [ Command.Focus (Question_dialog.focus shown) ]
       in
       { m with questions = shown :: rest }, focus
     | `Answer answers ->
       let m = { m with questions = rest } in
       let m, toast_cmds = toast m "Answered" in
       ( m
       , [ rpc
             "ask_user_respond"
             (Question_dialog.answer_params q answers)
             ~tag:Answer
         ; focus_waiting m
         ]
         @ toast_cmds )
     | `Decline ->
       let m = { m with questions = rest } in
       let m, toast_cmds =
         toast m "Declined to answer: the model goes on without one"
       in
       ( m
       , [ rpc "ask_user_respond" (Question_dialog.decline_params q) ~tag:Answer
         ; focus_waiting m
         ]
         @ toast_cmds ))
  | _ -> m, []
;;

(* The subagent's chat says so, with a retry. *)
let transcript_failed (m : Model.t) id e =
  if Map.mem m.agents.fetches id
  then
    with_agents m ~f:(fun a ->
      { a with fetches = Map.set a.fetches ~key:id ~data:(Failed e) })
  else m
;;

(* A [get_subagent] reply. *)
let subagent_of_json json =
  Or_error.map (Subagent_detail.of_json json) ~f:(fun (d : Subagent_detail.t) ->
    ( { Chat.Subagent.agent_id = d.id
      ; task = d.task
      ; model = d.model
      ; host = d.host
      ; engine = d.engine
      ; forked = false
      ; chat = Chat.of_messages ~running:(Option.is_none d.result) d.messages
      ; turns = d.turns
      ; cost_usd = None
      ; result = d.result
      }
    , `Parent d.parent
    , `Call d.call_id ))
;;

(* ---- pages of the transcript, cached transcripts, whole outputs *)

let prefetch_next (m : Model.t) =
  let chat_cache, next = Chat_cache.next_prefetch m.chat_cache in
  ( { m with chat_cache }
  , Option.to_list (Option.map next ~f:(fun path -> page_rpc path ~before:None))
  )
;;

(* A cached transcript on show stays (with the older pages loaded and what
   events added since): a newer page than the cached one is merged into it
   like after reconnecting. *)
let newest_page (m : Model.t) path (page : Message_page.t) =
  let current = is_current m path in
  (* Not asked for by this page any more (e.g. by the user we were). *)
  if not (current || Chat_cache.loading m.chat_cache path)
  then m, []
  else (
    let chat_cache, entry, cached =
      Chat_cache.add_page
        (Chat_cache.set_loading m.chat_cache path false)
        path
        page
        ~running:(current && Model.running m)
    in
    let m, prefetch = prefetch_next { m with chat_cache } in
    let refreshing = m.pending.refreshing in
    let m =
      if current
      then { m with pending = { m.pending with refreshing = false } }
      else m
    in
    match current, m.state, cached with
    | false, _, _ | true, None, _ -> m, prefetch
    | true, Some _, `Unchanged when refreshing -> m, prefetch
    | true, Some state, `Changed when refreshing ->
      m, resync_rpc m state :: prefetch
    | true, Some _, _
      when phys_equal entry.chat m.chat && not m.pending.messages -> m, prefetch
    (* Events overtook the first page (a turn begun as it came): it may not
       have them, so it is not shown (that would wipe them) but asked for
       again, still loading; the answer is merged with what streamed. *)
    | true, Some state, _
      when m.pending.messages
           && (not (phys_equal entry.chat m.chat))
           && not (List.is_empty (Chat.entries m.chat)) ->
      m, resync_rpc m state :: prefetch
    | true, Some _, (`Unchanged | `Changed | `New) ->
      let m, shown =
        refetch_shown
          { m with
            chat = entry.chat
          ; paging = entry.paging
          ; scrolled_up = false
          ; pending = { m.pending with messages = false }
          ; trimmed = { m.trimmed with deleting = Int.Set.empty }
          }
      in
      ( m
      , (Command.Scroll_to_bottom
         :: List.map (Chat.subagents_to_load entry.chat) ~f:subagent_rpc)
        @ shown
        @ prefetch ))
;;

(* ---- jumping around the transcript *)

(* For the pages not loaded, whenever some are not. *)
let fetch_outline (m : Model.t) =
  match session_path m with
  | Some path
    when m.paging.older > 0
         && (not (Option.equal String.equal m.jump.fetching (Some path)))
         && not
              (Option.exists m.jump.outline ~f:(fun (of_, _) ->
                 String.equal of_ path)) ->
    ( { m with jump = { m.jump with fetching = Some path } }
    , [ call (Get_outline { session = path }) ~tag:(Outline path) ] )
  | _ -> m, []
;;

let jump_points (m : Model.t) =
  Jump.points
    ~deleting:m.trimmed.deleting
    m.jump
    ~path:(session_path m)
    ~paging:m.paging
    ~trim:(trim_state m)
    m.chat
;;

let no_jump (m : Model.t) = { m with jump = { m.jump with pending = None } }

(* A message not loaded: the pages from it down to those loaded, in one go,
   then there. While a page is on its way, once it is in. The divider of what
   is trimmed is above the first message. *)
let jump_to (m : Model.t) (target : Jump.Target.t) =
  let load ~index =
    match session_path m, m.paging.before with
    | Some path, Some before when index < m.paging.older ->
      let m = { m with jump = { m.jump with pending = Some target } } in
      if m.paging.loading
      then m, []
      else
        ( { m with paging = { m.paging with loading = true } }
        , [ call
              (Get_messages_page
                 { session = path
                 ; before = Some before
                 ; from = None
                 ; limit = m.paging.older - index
                 })
              ~tag:(Page { path; before = Some before })
          ] )
    | _ -> no_jump m, []
  in
  match target with
  | Entry n -> no_jump m, [ Command.Scroll_to_entry n ]
  | Message index -> load ~index
  | Trimmed when m.paging.older > 0 -> load ~index:0
  | Trimmed -> no_jump m, [ Command.Scroll_to_trimmed ]
;;

(* An older page is in: there, if it was what a jump waited for. *)
let continue_jump (m : Model.t) (page : Message_page.t) =
  match m.jump.pending with
  | None | Some (Entry _) -> m, []
  | Some (Message index) ->
    (match Jump.entry_of_index ~page ~first:(Chat.first m.chat) index with
     | Some n -> no_jump m, [ Command.Scroll_to_entry n ]
     | None -> jump_to m (Message index))
  | Some Trimmed -> jump_to m Trimmed
;;

let older_page (m : Model.t) path ~before (page : Message_page.t) =
  if
    is_current m path
    && m.paging.loading
    && Option.equal String.equal m.paging.before (Some before)
  then (
    let loaded = String.Set.of_list (Chat.subagents_to_load m.chat) in
    let chat = Chat.prepend m.chat page.messages in
    let m, jump =
      continue_jump { m with chat; paging = Paging.of_page page } page
    in
    ( m
    , (Command.Keep_scroll_position
       :: List.filter_map (Chat.subagents_to_load chat) ~f:(fun call_id ->
         Option.some_if (not (Set.mem loaded call_id)) (subagent_rpc call_id)))
      @ jump ))
  else m, []
;;

let load_older (m : Model.t) =
  match session_path m, Paging.next m.paging with
  | Some path, Some before ->
    ( { m with paging = { m.paging with loading = true } }
    , [ page_rpc path ~before:(Some before) ] )
  | _ -> m, []
;;

(* Ctrl+↑ above the first of the user's messages loaded: the one before it,
   loading it; without the outline, the page before. *)
let jump_older (m : Model.t) =
  match
    List.rev (jump_points m)
    |> List.find ~f:(fun (p : Jump.Point.t) ->
      match p.target, p.kind with
      | Message _, User -> true
      | _ -> false)
  with
  | Some p -> jump_to m p.target
  | None -> load_older m
;;

(* ---- trimming the context before a message *)

let trim_title = "Trim the context"

(* "Trim everything before this": the backend says what that drops. A
   message on the page is found by its place in the context; one in the
   outline, not loaded, by its place among the user's messages. *)
let first_in_context m =
  toast
    m
    "That is the first message in the model's context: there is nothing before \
     it to trim."
;;

let ask_trim (m : Model.t) (target : Jump.Target.t) =
  let points = jump_points m in
  let on_page =
    match target with
    | Entry n ->
      Option.both (Message_index.span (Model.message_index m) n) (entry_at m n)
    | Message _ | Trimmed -> None
  in
  match on_page with
  | Some ({ first = 0; _ }, _) -> first_in_context m
  | Some ((span : Message_index.Span.t), at) ->
    loading
      m
      trim_title
      [ call
          Get_message_points
          ~tag:(Message_points (Trim_before { index = span.first; at }))
      ]
  | None ->
    (match Jump.from_end points target with
     | Some (from_end, p) when Jump.trimmable ~paging:m.paging m.chat p ->
       loading
         m
         trim_title
         [ call
             Get_trim_points
             ~tag:(Trim_points (Before { from_end; at = p.at }))
         ]
     | Some _ -> first_in_context m
     | None -> m, [])
;;

let trim_picker (m : Model.t) (points : Trim.Point.t list) =
  let times = Model.message_time m in
  Picker.create
    ~title:"Trim the context before"
    (List.rev_map points ~f:(fun (p : Trim.Point.t) ->
       let text = Jump.headline p.text in
       Picker.Item.create
         ~id:p.before
         ~detail:
           (String.concat
              ~sep:"  "
              ([ (if p.reply then "reply" else "you") ]
               @ Option.to_list (Option.map p.at ~f:(Message_time.short times))
               @ [ Trim.label ~messages:p.messages ~tokens:p.tokens ]))
         ~search:text
         (if String.is_empty text then "(an image)" else text)))
;;

let trim_confirm (m : Model.t) point =
  open_dialog m (Trim_confirm { point; busy = false; error = None })
;;

let trim_points_arrived (m : Model.t) (purpose : Trim_purpose.t) points =
  match purpose, points with
  | Picker, [] ->
    toast
      m
      "Nothing to trim: the context has no message after its first. /trim \
       drops what comes before a later one."
  | Picker, points ->
    open_picker m (Picker { kind = Trim points; picker = trim_picker m points })
  | Before { from_end; at }, points ->
    (match
       List.nth
         (List.rev
            (List.filter points ~f:(fun (p : Trim.Point.t) -> not p.reply)))
         from_end
     with
     | Some (point : Trim.Point.t)
       when Option.is_none at
            || Option.is_none point.at
            || [%equal: Time_ns.t option] at point.at -> trim_confirm m point
     | _ ->
       error
         m
         "That message is not in the model's context any more: /trim lists \
          those you can trim before.")
;;

let trim (m : Model.t) =
  match m.dialog with
  | Some (Trim_confirm ({ busy = false; point; _ } as d)) ->
    ( { m with
        dialog = Some (Trim_confirm { d with busy = true; error = None })
      ; trimmed = { m.trimmed with reveal = Some point.before }
      }
    , [ call (Trim { before = point.before }) ~tag:Trimmed ] )
  | _ -> m, []
;;

let trimmed (m : Model.t) result =
  match result with
  | Ok json ->
    decode m json Trim.Freed.of_json ~f:(fun (freed : Trim.Freed.t) ->
      let m, close =
        match m.dialog with
        | Some (Trim_confirm { busy = true; _ }) -> close_dialog m
        | _ -> m, []
      in
      let m, cmds =
        context_toast
          m
          (sprintf
             "Trimmed %d message%s (%s): Undo is on the divider"
             freed.messages
             (if freed.messages = 1 then "" else "s")
             (Trim.tokens_label freed.tokens))
      in
      m, close @ cmds)
  | Error e ->
    let m = { m with trimmed = { m.trimmed with reveal = None } } in
    (match m.dialog with
     | Some (Trim_confirm ({ busy = true; _ } as d)) ->
       ( { m with
           dialog =
             Some
               (Trim_confirm
                  { d with busy = false; error = Some (String.capitalize e) })
         }
       , [] )
     | _ -> error m (String.capitalize e))
;;

let show_trimmed (m : Model.t) show =
  match session_path m, trim_state m, show, m.trimmed.shown with
  | Some path, Some _, true, Folded ->
    ( { m with trimmed = { m.trimmed with shown = Loading } }
    , [ call Get_trimmed ~tag:(Trimmed_messages path) ] )
  | _, _, false, _ -> { m with trimmed = { m.trimmed with shown = Folded } }, []
  | _ -> m, []
;;

let trimmed_messages (m : Model.t) path result =
  match m.trimmed.shown, result with
  | Loading, Ok json when is_current m path ->
    decode m json Trim.trimmed_of_json ~f:(fun messages ->
      ( { m with
          trimmed = { m.trimmed with shown = Shown (Chat.of_messages messages) }
        }
      , [ Command.Keep_scroll_position ] ))
  | Loading, Error e when is_current m path ->
    error
      { m with trimmed = { m.trimmed with shown = Folded } }
      (String.capitalize e)
  | _ -> m, []
;;

(* The transcript reloaded after this page trimmed the context: the divider
   it starts with, the trimmed message just below it. *)
let reveal_trimmed (m : Model.t) path =
  match m.trimmed.reveal, trim_state m with
  | Some before, Some trim
    when is_current m path && String.equal before trim.before ->
    jump_to { m with trimmed = { m.trimmed with reveal = None } } Trimmed
  | _ -> m, []
;;

let prefetch_session (m : Model.t) path =
  if is_current m path
  then m, []
  else (
    let chat_cache, fetch = Chat_cache.prefetch m.chat_cache path in
    ( { m with chat_cache }
    , Option.to_list
        (Option.map fetch ~f:(fun path -> page_rpc path ~before:None)) ))
;;

(* A fold's key is the call id, after the subagent's id and a slash in a
   subagent's transcript. *)
let output_key ~agent_id ~call_id =
  match agent_id with
  | None -> call_id
  | Some agent_id -> Fold.key (Fold.scoped Fold.default agent_id) call_id
;;

let load_output (m : Model.t) key =
  let agent_id, call_id =
    match String.rsplit2 key ~on:'/' with
    | Some (agent_id, call_id) -> Some agent_id, call_id
    | None -> None, key
  in
  match Chat.find_tool m.chat ~agent_id ~call_id with
  | Some { result = Some { elided = Some _; _ }; _ }
    when not (Set.mem m.outputs_loading key) ->
    ( { m with outputs_loading = Set.add m.outputs_loading key }
    , [ call
          (Get_tool_output { call_id; agent_id })
          ~tag:(Tool_output { agent_id; call_id })
      ] )
  | _ -> m, []
;;

let start_commands (m : Model.t) =
  let probe =
    (* Only superusers may list the users: the account menu offers them. *)
    match own_user m with
    | Some _ -> [ rpc "list_users" [] ~tag:(Users Probe) ]
    | None -> []
  in
  session_focus m @ startup @ fetch_prefs m @ probe
;;

(* The state of a session clicked before the one being opened (A, then B
   and C at once: B's arrives first). *)
let superseded (m : Model.t) (state : State.t) =
  match m.pending.session with
  | Some (Switching path) ->
    not
      (String.equal path state.session_id
       || (session_key path && String.is_prefix state.session_id ~prefix:path)
       || String.equal path state.session_path
       || is_current m state.session_path)
  | Some Starting | None -> false
;;

let supports_client_ids (m : Model.t) =
  Option.exists m.hello ~f:Hello_reply.client_message_id
;;

let is_local_send_error e =
  String.equal e "not connected"
  || String.equal e not_connected
  || String.equal e "websocket not open"
  || String.equal e "send failed"
  || String.is_prefix e ~prefix:"send failed: "
;;

let chat_confirmed_ids chat =
  List.filter_map (Chat.entries chat) ~f:(function
    | User u -> u.client_message_id
    | Assistant _ | Shell _ | Compaction _ -> None)
  |> String.Set.of_list
;;

(* The user's messages on show that match [d] (fallback for older servers
   that do not echo [client_message_id]). When [d.text] is empty (images or
   attachments only), do not match arbitrary non-empty user messages. *)
let user_messages_matching chat (d : In_flight.Delivery.t) =
  List.count (Chat.entries chat) ~f:(function
    | User u ->
      if String.is_empty d.text
      then String.is_empty u.text || not (List.is_empty u.images)
      else String.is_prefix u.text ~prefix:d.text
    | Assistant _ | Shell _ | Compaction _ -> false)
;;

let user_messages_count chat text =
  List.count (Chat.entries chat) ~f:(function
    | User u ->
      if String.is_empty text
      then String.is_empty u.text || not (List.is_empty u.images)
      else String.is_prefix u.text ~prefix:text
    | Assistant _ | Shell _ | Compaction _ -> false)
;;

let delivery_recipient (d : In_flight.Delivery.t) : Recipient.t =
  match d.kind with
  | Prompt | Steer | Follow_up -> Recipient.Main
  | Agent_steer { agent; _ } -> Recipient.Agent agent
;;

let composer_sending (m : Model.t) =
  let sid = session_id m in
  List.exists m.pending.deliveries ~f:(fun (d : In_flight.Delivery.t) ->
    String.equal sid d.session_id
    && Recipient.equal (delivery_recipient d) (Model.recipient m)
    &&
    match d.status with
    | Sending | Waiting_reconnect -> true
    | Confirmed | Unconfirmed _ | Failed _ -> false)
;;

let delivery_confirmed_in_reconcile
      (m : Model.t)
      (r : In_flight.Reconcile.t)
      ~chat_ids
      (d : In_flight.Delivery.t)
  =
  if d.sent_with_id
  then Set.mem chat_ids d.id || Set.mem r.confirmed_ids d.id
  else (
    match d.kind with
    | Prompt -> user_messages_matching m.chat d > d.seen
    | Steer ->
      List.mem r.steer_texts d.text ~equal:String.equal
      || user_messages_matching m.chat d > d.seen
    | Follow_up ->
      List.mem r.follow_up_texts d.text ~equal:String.equal
      || user_messages_matching m.chat d > d.seen
    | Agent_steer { agent; follow_up } ->
      List.exists r.agent_queues ~f:(fun (aq : Agent_queue.t) ->
        String.equal aq.agent_id agent
        && List.mem
             (if follow_up then aq.follow_up else aq.steer)
             d.text
             ~equal:String.equal))
;;

let finalize_reconcile (m : Model.t) =
  let sid = session_id m in
  if not (In_flight.has_for_session m.pending ~session_id:sid)
  then (
    let reconcile =
      match m.pending.reconcile with
      | Some r when String.equal r.session_id sid -> None
      | other -> other
    in
    { m with pending = { m.pending with reconcile } })
  else (
    let chat_ids = chat_confirmed_ids m.chat in
    let pending =
      In_flight.confirm_ids m.pending ~session_id:sid chat_ids
    in
    let server_supports_ids = supports_client_ids m in
    let pending =
      match pending.reconcile with
      | Some r
        when String.equal r.session_id sid
             && ((r.resync_done && r.pending_done)
                 || (r.pending_done
                     && pending.resync_at_end
                     && server_supports_ids
                     && In_flight.all_waiting_have_ids pending ~session_id:sid))
        ->
        let deliveries =
          List.filter_map pending.deliveries ~f:(fun (d : In_flight.Delivery.t) ->
            if not (String.equal d.session_id sid)
            then Some d
            else (
              let safe_retry = d.sent_with_id && server_supports_ids in
              match d.status with
              | Waiting_reconnect ->
                if delivery_confirmed_in_reconcile m r ~chat_ids d
                then None
                else Some { d with status = Unconfirmed { safe_retry } }
              | Confirmed ->
                if delivery_confirmed_in_reconcile m r ~chat_ids d
                then None
                else Some d
              | Sending | Unconfirmed _ | Failed _ ->
                if d.sent_with_id
                   && (Set.mem chat_ids d.id || Set.mem r.confirmed_ids d.id)
                then None
                else Some d))
        in
        { pending with deliveries; reconcile = None }
      | Some _ | None -> pending
    in
    { m with pending })
;;

let composer_empty (m : Model.t) =
  String.is_empty m.draft
  && List.is_empty m.images
  && List.is_empty m.files.attachments
  && List.is_empty m.pasted
;;

let restore_delivery_to_editor (m : Model.t) (d : In_flight.Delivery.t) =
  let m =
    { (set_draft m d.draft) with
      images = d.images
    ; files = Files.restore m.files d.attachments
    ; pasted = d.pasted @ m.pasted
    }
  in
  m
;;

let image_json (image : Image.t) =
  `Object [ "mime_type", str image.mime_type; "data", str image.data ]
;;

let send_delivery_rpc (m : Model.t) (d : In_flight.Delivery.t) =
  let id_params =
    if supports_client_ids m
    then [ "client_message_id", str d.id; "session", str d.session_id ]
    else []
  in
  match d.kind with
  | Agent_steer { agent; follow_up } ->
    let params =
      [ "agent_id", str agent; "text", str d.text ]
      @ (if follow_up then [ "mode", str "follow_up" ] else [])
      @ id_params
    in
    rpc
      "steer_agent"
      params
      ~tag:(Steered { agent; draft = d.draft; delivery_id = Some d.id })
  | Prompt | Steer | Follow_up ->
    let method_ =
      match d.kind with
      | Prompt -> "prompt"
      | Steer -> "steer"
      | Follow_up -> "follow_up"
      | Agent_steer _ -> assert false
    in
    let images =
      match d.images with
      | [] -> []
      | images -> [ "images", `Array (List.map images ~f:image_json) ]
    in
    let attachments =
      match
        Files.prompt_attachments { m.files with attachments = d.attachments }
      with
      | Ok (_ :: _ as paths) ->
        [ "attachments", `Array (List.map paths ~f:str) ]
      | Ok [] | Error _ -> []
    in
    let text_params =
      Prigh_ui.Pasted_text.params
        ~backend_takes:(Option.exists m.hello ~f:Hello_reply.pasted_text)
        ~text:d.text
        d.pasted
    in
    let tag : Reply_tag.t =
      if (not (List.is_empty d.attachments)) || not (List.is_empty d.pasted)
      then
        Sent_with_files
          { text = d.text
          ; images = d.images
          ; attachments = d.attachments
          ; pasted = d.pasted
          ; delivery_id = Some d.id
          }
      else Sent { text = d.text; images = d.images; delivery_id = Some d.id }
    in
    rpc method_ (((text_params @ images) @ attachments) @ id_params) ~tag
;;

let handle_delivery_ok (m : Model.t) delivery_id =
  match delivery_id with
  | None -> m
  | Some id ->
    (match In_flight.find_delivery m.pending id with
     | None -> m
     | Some d ->
       (match d.kind with
        | Prompt ->
          { m with pending = In_flight.confirm_delivery m.pending id }
        | Steer | Follow_up | Agent_steer _ ->
          { m with pending = In_flight.remove_delivery m.pending id }))
;;

let is_disconnect_error e =
  String.equal e "backend closed"
  || String.equal e "client disconnected"
  || String.equal e "timed out"
;;

let is_transport_drop_error e =
  is_disconnect_error e
  || String.equal e "websocket not open"
  || String.equal e "send failed"
  || String.is_prefix e ~prefix:"send failed: "
;;

let is_background_drop_error e =
  is_transport_drop_error e
  || String.equal e "not connected"
  || String.equal e not_connected
;;

let is_transient_auth_error e =
  String.equal e "unauthorised: send hello with the token first"
;;

let handle_delivery_error (m : Model.t) ~delivery_id ~fallback_text ~fallback_images ~agent e =
  if is_disconnect_error e
  then (
    match delivery_id with
    | Some id ->
      { m with pending = In_flight.mark_waiting_reconnect m.pending id }, []
    | None -> m, [])
  else if is_transient_auth_error e
  then (
    match delivery_id with
    | Some id ->
      let pending =
        match m.connection with
        | Reconnecting _ -> In_flight.mark_waiting_reconnect m.pending id
        | Connected ->
          In_flight.mark_failed
            m.pending
            id
            ~reason:"Connection still authenticating"
            ~safe_retry:true
      in
      { m with pending }, []
    | None ->
      error
        m
        "Connection is still authenticating: try sending your message again.")
  else if is_local_send_error e
  then (
    match delivery_id with
    | Some id ->
      ( { m with
          pending =
            In_flight.mark_failed
              m.pending
              id
              ~reason:"Not connected"
              ~safe_retry:true
        }
      , [] )
    | None -> error m "Not connected: your message was not sent.")
  else (
    let delivery = Option.bind delivery_id ~f:(In_flight.find_delivery m.pending) in
    let e_clean = String.chop_suffix e ~suffix:"." |> Option.value ~default:e in
    (* Never restore a delivery from a different session or recipient into the
       current composer: keep it marked failed on its own session instead. *)
    let same_destination =
      match delivery with
      | Some d ->
        String.equal d.session_id (session_id m)
        && Recipient.equal (delivery_recipient d) (Model.recipient m)
        && not (String.is_prefix e ~prefix:"session changed")
      | None ->
        (match agent with
         | Some a -> Recipient.equal (Recipient.Agent a) (Model.recipient m)
         | None -> Recipient.equal Recipient.Main (Model.recipient m))
    in
    if not same_destination
    then (
      match delivery_id with
      | Some id ->
        ( { m with
            pending =
              In_flight.mark_failed
                m.pending
                id
                ~reason:e_clean
                ~safe_retry:false
          }
        , [] )
      | None -> m, [])
    else (
      let m =
        match delivery_id with
        | Some id -> { m with pending = In_flight.remove_delivery m.pending id }
        | None -> m
      in
      if composer_empty m
      then (
        let m =
          match delivery with
          | Some d -> restore_delivery_to_editor m d
          | None -> set_draft { m with images = fallback_images } fallback_text
        in
        let msg =
          match agent with
          | Some agent ->
            sprintf
              "Couldn't send it to %s: %s. Your message is back in the editor."
              agent
              e_clean
          | None ->
            sprintf "Couldn't send: %s. Your message is back in the editor." e
        in
        error m msg)
      else (
        let m =
          match delivery with
          | Some d ->
            let pending =
              In_flight.add_delivery
                m.pending
                { d with status = Failed { reason = e_clean; safe_retry = false } }
            in
            { m with pending }
          | None -> m
        in
        let msg =
          match agent with
          | Some agent ->
            sprintf
              "Couldn't send it to %s: %s. ↑ brings your message back."
              agent
              e_clean
          | None ->
            sprintf "Couldn't send: %s. ↑ brings your message back." e
        in
        error m msg)))
;;

(* Back in touch with the backend. Nothing on show is rebuilt: the session's
   messages are fetched again and merged into the transcript (which keeps its
   place), the rest is asked for again. *)
module Rejoin = struct
  let refused e = String.is_prefix e ~prefix:"unauthorised"

  let refused_message e =
    sprintf
      "The backend no longer accepts this sign-in (%s): sign in again to go \
       back to the session."
      e
  ;;

  let connected (m : Model.t) json =
    let m = { m with connection = Connected } in
    match Hello_reply.of_json json with
    | Ok hello ->
      let identity_changed =
        match m.hello with
        | None -> false
        | Some prev ->
          (not ([%equal: string option] prev.user hello.user))
          || not ([%equal: string option] prev.namespace hello.namespace)
      in
      { m with
        hello = Some hello
      ; pending = if identity_changed then In_flight.none else m.pending
      }
    | Error _ -> m
  ;;

  (* "Reconnected" waits for the session to be back ([settle]). *)
  let rejoined (m : Model.t) json =
    let m = connected m json in
    let m =
      { m with
        drops = Drops.rejoined m.drops ~resyncing:(Option.is_some m.state)
      ; forges = { m.forges with signing_out = String.Set.empty }
      }
    in
    match m.state with
    | None -> m, start_commands m
    | Some state ->
      let pending =
        In_flight.start_reconcile m.pending ~session_id:state.session_id
      in
      let check_ids =
        if supports_client_ids m
        then In_flight.ids_to_check pending ~session_id:state.session_id
        else []
      in
      let pending_params =
        if List.is_empty check_ids
        then []
        else [ "client_message_ids", `Array (List.map check_ids ~f:str) ]
      in
      ( { m with pending }
      , startup
        @ fetch_prefs m
        @ [ resync_rpc m state
          ; rpc "get_pending" pending_params ~tag:Resync_pending
          ; rpc "list_sessions" [] ~tag:Sessions
          ; list_subagents
          ; list_jobs
          ] )
  ;;

  (* An empty session was never saved: the new one the backend gave us does
     as well. *)
  let gone (m : Model.t) json ~session =
    let m = connected m json in
    (* The banner says what became of the session: no "Reconnected". *)
    let m =
      { m with
        drops =
          { (Drops.rejoined m.drops ~resyncing:false) with rejoined = false }
      ; forges = { m.forges with signing_out = String.Set.empty }
      }
    in
    let waiting =
      In_flight.deliveries_for_session m.pending ~session_id:session
      |> List.filter ~f:(fun (d : In_flight.Delivery.t) ->
        match d.status with
        | Confirmed -> false
        | Sending | Waiting_reconnect | Unconfirmed _ | Failed _ -> true)
    in
    let restorable =
      if composer_empty m
      then
        List.find waiting ~f:(fun d ->
          Recipient.equal (delivery_recipient d) (Model.recipient m))
      else None
    in
    let pending =
      let without_restored =
        match restorable with
        | Some d -> In_flight.remove_delivery m.pending d.id
        | None -> m.pending
      in
      In_flight.mark_session_gone
        without_restored
        ~session_id:session
        ~reason:"Session is no longer available"
    in
    let m = { m with pending } in
    let m, restored =
      match restorable, waiting with
      | Some d, _ ->
        error
          (restore_delivery_to_editor m d)
          "The session is no longer available: your unsent message is back in \
           the editor."
      | None, _ :: _ ->
        error
          m
          "The session is no longer available: your unsent message could not \
           be delivered."
      | None, [] -> m, []
    in
    if List.is_empty (Chat.entries m.chat)
    then { m with state = None }, restored @ start_commands m
    else
      (* Nothing of it is live any more: what it waited for, queued, ran. *)
      ( { m with
          session_gone = Some session
        ; state =
            Option.map m.state ~f:(fun s ->
              { s with running = false; subagents = []; jobs = [] })
        ; chat = Chat.set_running m.chat false
        ; confirms = []
        ; confirm_reason = None
        ; questions = []
        ; queue = Queued.empty
        ; agent_queues = []
        ; dialog = Option.filter m.dialog ~f:(Fn.non Dialog.per_session)
        ; btw = None
        ; agents = Agents.empty
        ; subagent_chat = None
        ; agent_jobs = []
        ; agent_poll = None
        ; outputs_loading = String.Set.empty
        }
      , restored
        @ [ rpc "list_models" [] ~tag:Models
          ; rpc "auth_status" [] ~tag:(Auth_status Refresh)
          ; rpc "get_config" [] ~tag:Config
          ; rpc "list_sessions" [] ~tag:Sessions
          ] )
  ;;

  (* The network is back or the page is on show again: try now (the backoff
     starts over), or check that the socket still works. *)
  let now (m : Model.t) =
    match m.connection with
    | Connected -> m, [ Command.Probe_connection ]
    (* It said that it stopped: the user chooses. *)
    | Reconnecting _ when Drops.gave_up m.drops -> m, []
    | Reconnecting _ ->
      let generation = m.generation + 1 in
      ( { m with
          connection = Reconnecting { attempt = m.drops.lost; generation }
        ; generation
        }
      , [ Command.Reconnect
            { generation
            ; delay_ms = 0
            ; session = Option.map m.state ~f:(fun s -> s.session_id)
            }
        ] )
  ;;
end

(* The backend's word for a page cursor no longer in the session. *)
let gone_from_session = "is not in the session any more"

(* Git hosting's errors as the backend says them: they start with what
   failed (often a host name) and say what to do. *)
let said = function
  | "backend closed" ->
    "The connection went before the backend answered: try again once it is \
     back."
  | e -> e
;;

let with_forges (m : Model.t) ~f = { m with forges = f m.forges }

let forge_reply (m : Model.t) (tag : Forge_reply.t) result =
  let here session = String.equal session (session_id m) in
  match tag, result, m.dialog with
  | Status, Ok json, _ ->
    decode m json Forge_account.list_of_json ~f:(fun accounts ->
      with_forges m ~f:(fun f -> { f with accounts = Loaded accounts }), [])
  | Status, Error e, _ when is_background_drop_error e -> m, []
  | Status, Error e, _ ->
    ( with_forges m ~f:(fun f ->
        match f.accounts with
        | Loaded _ -> f
        | Loading | Failed _ -> { f with accounts = Failed e })
    , [] )
  | Logout host, Ok _, _ ->
    ( with_forges m ~f:(fun f ->
        { f with signing_out = Set.remove f.signing_out host })
    , [] )
  | Logout host, Error e, _ ->
    error
      (with_forges
         (drop_toast m (signing_out host))
         ~f:(fun f -> { f with signing_out = Set.remove f.signing_out host }))
      (said e)
  | List { session; filter }, result, Some (Pulls l)
    when here session && Pull_requests.Filter.equal l.filter filter ->
    let l =
      match result with
      | Ok json ->
        (match Pr_list.of_json json with
         | Ok list -> Pull_requests.loaded l list
         | Error e -> Pull_requests.failed l (Error.to_string_hum e))
      | Error e -> Pull_requests.failed l (said e)
    in
    { m with dialog = Some (Pulls l) }, []
  | View { session; number }, result, Some (Pull p)
    when here session && p.number = number ->
    let status : Pr_page.Status.t =
      match result with
      | Ok json ->
        (match Pr_detail.of_json json with
         | Ok d -> Loaded d
         | Error e -> Failed (Error.to_string_hum e))
      | Error e -> Failed (said e)
    in
    { m with dialog = Some (Pull { p with status }) }, []
  | Defaults session, result, Some (Pr_create f) when here session ->
    let f, focus =
      match result with
      | Ok json ->
        (match Pr_defaults.of_json json with
         | Ok d -> Pr_create.set_defaults f d, [ Command.Focus "pr-title" ]
         | Error e -> { f with failed = Some (Error.to_string_hum e) }, [])
      | Error e -> { f with failed = Some (said e) }, []
    in
    { m with dialog = Some (Pr_create f) }, focus
  | Created, Ok json, dialog ->
    (match Pr_detail.of_json json with
     | Ok d ->
       let m, cmds =
         match dialog with
         | Some (Pr_create { busy = true; back = Some l; _ }) ->
           list_prs
             m
             (Pull_requests.create ~query:(Picker.query l.picker) l.filter)
         | Some (Pr_create { busy = true; back = None; _ }) -> close_dialog m
         | _ -> m, []
       in
       let m, toast_cmds =
         toast m (sprintf "#%d created: %s" d.pr.number d.pr.url)
       in
       m, cmds @ toast_cmds
     | Error e ->
       (match dialog with
        | Some (Pr_create ({ busy = true; _ } as f)) ->
          ( { m with
              dialog =
                Some
                  (Pr_create
                     { f with
                       busy = false
                     ; error = Some (Error.to_string_hum e)
                     })
            }
          , [] )
        | _ -> error m (Error.to_string_hum e)))
  | Created, Error e, Some (Pr_create ({ busy = true; _ } as f)) ->
    ( { m with
        dialog = Some (Pr_create { f with busy = false; error = Some (said e) })
      }
    , [] )
  | Checkout { number; _ }, result, Some (Pull p) when p.number = number ->
    let checkout : Pr_page.Checkout.t =
      match result with
      | Ok json ->
        (match Pr_checkout.of_json json with
         | Ok c -> Done c
         | Error e -> Failed (Error.to_string_hum e))
      | Error e -> Failed (said e)
    in
    { m with dialog = Some (Pull { p with checkout }) }, []
  | Checkout { number; session }, Ok json, dialog ->
    decode m json Pr_checkout.of_json ~f:(fun checkout ->
      match dialog with
      | None when here session ->
        open_dialog m (Pr_checked_out { number; checkout })
      | _ ->
        toast
          m
          (sprintf
             "Checked out pull request #%d at %s: /cd %s works there"
             number
             checkout.path
             checkout.path))
  | (List _ | View _ | Defaults _), _, _ -> m, []
  | (Created | Checkout _), Error e, _ -> error m (said e)
;;

let is_current_path (m : Model.t) path =
  Option.exists m.state ~f:(fun s -> String.equal s.session_path path)
;;

(* A context menu's item, from the step the backend has reached: switch to
   the session, move it into the directory, then run the command. *)
let run_plan (m : Model.t) (plan : Context_menu.Plan.t) =
  match plan.switch with
  | Some path when not (is_current_path m path) ->
    let m, fetch = fetch_newest m path in
    ( { m with
        pending = { m.pending with session = Some (Switching path) }
      ; sidebar_open = m.sidebar_open && not m.narrow
      ; review_drawer = false
      }
    , rpc "switch_session" [ "path", str path ] ~tag:(Plan_switched plan)
      :: fetch )
  | _ ->
    let m = if m.narrow then { m with sidebar_open = false } else m in
    let here dir =
      Option.exists m.state ~f:(fun s ->
        String.equal s.cwd dir || String.is_prefix s.cwd ~prefix:(dir ^ "/"))
    in
    (match plan.enter, plan.run, plan.notice with
     | Some dir, _, _ when not (here dir) ->
       ( with_entering m (Some dir)
       , [ call
             (Enter_worktree dir)
             ~tag:(Plan_entered { plan with enter = None })
         ] )
     | _, Some command, _ ->
       (match Slash.parse command with
        | Some parsed -> run_command { m with dialog = None } parsed
        | None -> m, [])
     | _, None, Some notice -> toast m notice
     | _, None, None -> m, session_focus m)
;;

(* ---- drafting fields with the model (Generate) *)

(* The target's field, while it is on show: its text (a pull request's
   title and body). *)
let field_texts (m : Model.t) (target : Generate.Target.t) =
  match target, m.dialog with
  | Pr, Some (Pr_create f) -> Some [ f.title; f.body ]
  | Commit_message, _ -> Some [ m.git_bar.message ]
  | Worktree_branch, Some (New_worktree d) -> Some [ d.branch ]
  | Session_title, Some (Rename name) -> Some [ name ]
  | (Pr | Worktree_branch | Session_title), _ -> None
;;

let set_field_texts (m : Model.t) (target : Generate.Target.t) texts =
  match target, texts, m.dialog with
  | Pr, [ title; body ], Some (Pr_create f) ->
    { m with dialog = Some (Pr_create { f with title; body; error = None }) }
  | Commit_message, [ message ], _ ->
    { m with git_bar = { m.git_bar with message } }
  | Worktree_branch, [ branch ], Some (New_worktree d) ->
    { m with dialog = Some (New_worktree (New_worktree.set d Branch branch)) }
  | Session_title, [ name ], Some (Rename _) ->
    { m with dialog = Some (Rename name) }
  | _ -> m
;;

let streamed_texts (target : Generate.Target.t) text =
  match target with
  | Pr ->
    let title, body = Generated.split_pr text in
    [ title; body ]
  | Commit_message | Worktree_branch | Session_title -> [ text ]
;;

let generate_request (m : Model.t) (target : Generate.Target.t) ~gen_id
  : (Request.Method.t, string) Result.t
  =
  let kind = Generate.Target.kind target in
  let request ?dir ?base ?task () =
    Ok (Request.Method.Generate_text { gen_id; kind; dir; base; task })
  in
  match target, m.dialog with
  | Pr, Some (Pr_create { defaults = Some d; base; dir; _ }) ->
    let base = String.strip base in
    request ?dir ~base:(if String.is_empty base then d.base else base) ()
  | Pr, _ -> Error "Wait for the branch's details to load."
  | Commit_message, _ -> request ?dir:m.git_bar.dir ()
  | Worktree_branch, Some (New_worktree d) ->
    let task = String.strip d.branch in
    if String.is_empty task then request () else request ~task ()
  | Worktree_branch, _ | Session_title, _ -> request ()
;;

let start_generate (m : Model.t) (target : Generate.Target.t) =
  match field_texts m target with
  | None -> m, []
  | Some before ->
    let cancel = cancel_generate m in
    let generate, _ = Generate.stop m.generate in
    let generate, gen_id = Generate.start generate target ~before in
    (match generate_request m target ~gen_id with
     | Error e -> error m e
     | Ok method_ ->
       let m =
         match target, m.dialog with
         | Pr, Some (Pr_create f) ->
           { m with
             generate
           ; dialog = Some (Pr_create { f with error = None })
           }
         | Commit_message, _ ->
           { m with generate; git_bar = { m.git_bar with failure = None } }
         | _ -> { m with generate }
       in
       m, cancel @ [ call method_ ~tag:(Generated gen_id) ])
;;

let stop_generate (m : Model.t) =
  let cancel = cancel_generate m in
  let generate, _ = Generate.stop m.generate in
  { m with generate }, cancel
;;

let undo_generate (m : Model.t) target =
  match Generate.undo_for m.generate target with
  | None -> m, []
  | Some before ->
    let m = set_field_texts m target before in
    { m with generate = Generate.forget m.generate target }, []
;;

let generated (m : Model.t) id result =
  let generate, running = Generate.finish m.generate ~id in
  let m = { m with generate } in
  match running, result with
  | None, _ -> m, []
  | Some r, Error e ->
    let m =
      { (set_field_texts m r.target r.before) with
        generate = Generate.forget generate r.target
      }
    in
    if String.equal e "cancelled" then m, [] else error m e
  | Some r, Ok json ->
    (match Generated.of_json json with
     | Error e -> error m (Error.to_string_hum e)
     | Ok g ->
       let texts =
         match r.target, g.title, g.body with
         | Pr, Some title, Some body -> [ title; body ]
         | _ -> streamed_texts r.target g.text
       in
       set_field_texts m r.target texts, [])
;;

(* ---- the review page's git bar *)

let review_files (m : Model.t) =
  List.map m.review.files ~f:(fun f ->
    ( f.path
    , Prigh_ui.File_approval.Status.equal
        (Code_review.approval m.review f)
        Approved ))
;;

let git_out (m : Model.t) (outs : Git_bar.Out.t list) =
  List.fold outs ~init:(m, []) ~f:(fun (m, cmds) (out : Git_bar.Out.t) ->
    let m, more =
      match out with
      | Rpc { method_; reply } -> m, [ call method_ ~tag:(Git reply) ]
      | Draft_message -> start_generate m Commit_message
      | Changed -> with_review m (Code_review.refresh m.review)
      | Create_pr { dir } -> new_pr m ?dir ~title:""
    in
    m, cmds @ more)
;;

let with_git (m : Model.t) (git_bar, outs) = git_out { m with git_bar } outs

let git_action (m : Model.t) action =
  match Code_review.read_only m.review with
  | Some _ -> m, []
  | None -> with_git m (Git_bar.update m.git_bar action)
;;

(* Shift+C: the commit box, with the selected files, else the approved ones
   with changes, else the page's file. *)
let compose_commit (m : Model.t) =
  if Option.is_some (Code_review.read_only m.review)
  then m, []
  else (
    let paths =
      match Code_review.marked m.review with
      | _ :: _ as marked -> marked
      | [] ->
        (match Git_bar.approved_changes m.git_bar ~files:(review_files m) with
         | _ :: _ as approved -> approved
         | [] -> Option.to_list m.review.current)
    in
    let m, cmds = git_action m (Compose paths) in
    m, cmds @ [ Command.Focus "git-message" ])
;;

let review_files_menu (m : Model.t) paths : Context_menu.Files.t option =
  let paths =
    List.filter paths ~f:(fun p -> Option.is_some (Code_review.file m.review p))
  in
  if List.is_empty paths
  then None
  else (
    let stage p = Git_bar.stage m.git_bar p in
    Some
      { paths
      ; approved =
          List.count paths ~f:(fun p ->
            Option.exists (Code_review.file m.review p) ~f:(fun f ->
              Prigh_ui.File_approval.Status.equal
                (Code_review.approval m.review f)
                Approved))
      ; staged =
          List.count paths ~f:(fun p ->
            match stage p with
            | Staged | Partly -> true
            | Unstaged | Clean -> false)
      ; unstaged =
          List.count paths ~f:(fun p ->
            match stage p with
            | Unstaged | Partly -> true
            | Staged | Clean -> false)
      ; selected = List.for_all paths ~f:(Set.mem m.review.marked)
      ; composing = Option.is_some m.git_bar.commit
      ; git =
          (match Code_review.read_only m.review, m.git_bar.status with
           | Some rev, _ ->
             Some (sprintf "%s is not checked out: check it out to commit" rev)
           | None, None -> Some "No git status here"
           | None, Some _ -> None)
      })
;;

(* ---- render_ui components *)

(* A reply through a component goes like a message from the composer: a
   prompt, or a follow-up while the agent works. *)
let ui_send (m : Model.t) (a : Ui_action.t) =
  match m.state with
  | None -> error m "Not connected: wait for the backend, then send again"
  | Some state ->
    let method_ = if Model.running m then "follow_up" else "prompt" in
    ( { m with ui = Ui_state.send m.ui a }
    , [ Command.Scroll_to_bottom
      ; rpc
          method_
          [ "text", str ""; "ui_action", Ui_action.to_json a ]
          ~tag:
            (Ui_sent
               { session = state.session_id
               ; call_id = a.call_id
               ; component = a.component
               })
      ] )
;;

let ui_event (m : Model.t) (e : Ui_event.t) =
  match e with
  | Set { key; value } -> { m with ui = Ui_state.set m.ui ~key value }, []
  | Send a -> ui_send m a
;;

(* The images the transcript's [render_ui] calls show: asked for as they
   appear (each session afresh: the links expire). *)
let follow_ui_images (before : Model.t) ((m : Model.t), cmds) =
  if
    phys_equal before.ui m.ui
    && (phys_equal before.chat m.chat
        || Chat.only_streamed ~before:before.chat m.chat)
  then m, cmds
  else (
    match m.state with
    | None -> m, cmds
    | Some state ->
      let paths =
        List.concat_map (Chat.entries m.chat) ~f:(function
          | Assistant { message; _ } ->
            List.concat_map message.content ~f:(function
              | Tool_call call when String.equal call.name "render_ui" ->
                (match Chat.tool m.chat call.id with
                 | Some { result = Some { is_error = false; _ }; _ } ->
                   Option.value_map
                     (Ui_view.spec call)
                     ~default:[]
                     ~f:Ui_spec.image_paths
                 | _ -> [])
              | _ -> [])
          | User _ | Shell _ | Compaction _ -> [])
      in
      (match Ui_state.unasked m.ui paths with
       | [] -> m, cmds
       | paths ->
         let ui =
           List.fold paths ~init:m.ui ~f:(fun ui path ->
             Ui_state.set_image ui ~path Loading)
         in
         ( { m with ui }
         , cmds
           @ List.map paths ~f:(fun path ->
             rpc
               "fs_preview"
               [ "path", str path ]
               ~tag:(Ui_image { session = state.session_id; path })) )))
;;

let ui_image_reply (m : Model.t) ~path result =
  let image : Ui_state.Image.t =
    match
      Result.map_error result ~f:Error.of_string
      |> Result.bind ~f:File_preview.of_json
    with
    | Ok { content = Image { url = Some url; _ }; _ } ->
      Url (Files.link m.files url)
    | Ok { content = Image { url = None; _ }; _ } ->
      Failed "Too large to preview"
    | Ok { content = Text _ | Binary; _ } -> Failed "Not an image"
    | Error e -> Failed (Error.to_string_hum e)
  in
  { m with ui = Ui_state.set_image m.ui ~path image }, []
;;

(* The sidebar's list is now [sessions]; what belonged to sessions no longer
   in it goes. *)
let sessions_listed (m : Model.t) sessions =
  let paths = List.map sessions ~f:(fun (s : Session_summary.t) -> s.path) in
  { m with
    sessions
  ; marks = Session_marks.prune m.marks ~paths
  ; chat_cache =
      Chat_cache.retain m.chat_cache ~paths:(String.Set.of_list paths)
  }
;;

let queue_of_pending (pending : Pending.t) =
  fst
    (Queued.update
       Queued.empty
       ~steer:pending.steer_texts
       ~follow_up:pending.follow_up_texts
       ~interrupt_id:pending.interrupt_id)
;;

let rec reply_to (m : Model.t) (tag : Reply_tag.t) result =
  match tag, result with
  | Agent_jobs seq, result ->
    (match m.agent_poll with
     | Some (current, at, true) when seq = current ->
       let m = { m with agent_poll = Some (seq, at, false) } in
       (match result with
        | Error _ -> m, []
        | Ok json ->
          decode m json (Json.list ~f:Job_info.of_json) ~f:(fun jobs ->
            let seen_at = now_of m in
            let agent_jobs =
              List.map jobs ~f:(fun info -> { Agents.Job.info; seen_at })
            in
            { m with agent_jobs }, []))
     | _ -> m, [])
  | Automation_saved seq, result ->
    (match m.dialog with
     | Some (Automations d) when d.pending && d.seq = seq ->
       let d =
         match result with
         | Ok _ when d.review -> Automation_form.empty
         | Ok _ -> { d with pending = false; deleting = None }
         | Error e -> { d with pending = false; review = false; error = Some e }
       in
       { m with dialog = Some (Automations d) }, []
     | _ -> m, [])
  | Job_detail seq, result ->
    (match m.dialog with
     | Some (Inspector d) when d.pending && d.seq = seq ->
       let d = { d with pending = false } in
       let failed error = { d with error = Some error } in
       let d =
         match result with
         | Error e -> failed e
         | Ok json ->
           (match Job_detail.of_json json with
            | Ok detail
              when String.equal detail.job.id d.id
                   && Option.equal String.equal detail.agent_id d.agent_id ->
              { d with detail = Some detail }
            | Ok _ -> failed "The job changed."
            | Error e -> failed (Error.to_string_hum e))
       in
       { m with dialog = Some (Inspector d) }, []
     | _ -> m, [])
  | Reconnect generation, _ when generation <> m.generation -> m, []
  | Forge tag, result -> forge_reply m tag result
  | Generated id, result -> generated m id result
  | Git reply, result -> with_git m (Git_bar.reply m.git_bar reply result)
  | Files (Previewed path as reply), (Ok json as result) ->
    let m =
      match File_preview.of_json json with
      | Ok { content = Text { text; truncated = false; md5 }; _ } ->
        { m with
          review = Code_review.preview_text m.review ~abs:path ~text ~md5
        }
      | Ok _ | Error _ -> m
    in
    with_files m (Files.reply m.files reply result)
  | Files reply, result -> with_files m (Files.reply m.files reply result)
  | Code reply, result ->
    let m, cmds = with_code m (Code_editor.reply m.code reply result) in
    (match reply, m.completion with
     | Files _, Some c
       when Completion.Source.equal (Completion.source c) (Argument File) ->
       let m, more = refresh_completion m in
       m, cmds @ more
     | _ -> m, cmds)
  | Review reply, result ->
    let m, cmds = with_review m (Code_review.reply m.review reply result) in
    (match reply with
     | Diff ->
       let m, more = remember_review (refresh_review_pick m) in
       m, cmds @ more
     | _ -> m, cmds)
  | Sent_with_files { text; images; attachments; pasted; delivery_id }, result ->
    (match result with
     | Ok _ -> handle_delivery_ok m delivery_id, []
     | Error e ->
       (match delivery_id with
        | Some _ ->
          handle_delivery_error
            m
            ~delivery_id
            ~fallback_text:text
            ~fallback_images:images
            ~agent:None
            e
        | None ->
          let m, cmds =
            handle_delivery_error
              m
              ~delivery_id:None
              ~fallback_text:text
              ~fallback_images:images
              ~agent:None
              e
          in
          ( { m with
              files = Files.restore m.files attachments
            ; pasted = pasted @ m.pasted
            }
          , cmds )))
  | Reconnect _, Error e
    when Option.is_some (acting_as m) && String.is_prefix e ~prefix:"no user "
    -> m, [ Command.Auth_failed (e ^ ": sign in again as yourself.") ]
  | Reconnect _, Error e when Rejoin.refused e ->
    m, [ Command.Auth_failed (Rejoin.refused_message e) ]
  (* The banner says that we are reconnecting: a toast per attempt would
     pile up over the page. *)
  | Reconnect _, Error _ ->
    (match m.connection with
     | Connected -> m, []
     | Reconnecting { attempt; generation } ->
       let attempt = attempt + 1 in
       ( { m with connection = Reconnecting { attempt; generation } }
       , [ Command.Reconnect
             { generation
             ; delay_ms = Connection.delay_ms ~attempt
             ; session = Option.map m.state ~f:(fun s -> s.session_id)
             }
         ] ))
  | Session_gone { generation; _ }, _ when generation <> m.generation -> m, []
  | Session_gone { generation; _ }, Error e ->
    reply_to m (Reconnect generation) (Error e)
  | Reconnect _, Ok json -> Rejoin.rejoined m json
  | Session_gone { session; _ }, Ok json -> Rejoin.gone m json ~session
  | Resync { session; _ }, _ when not (String.equal session (session_id m)) ->
    m, []
  | Resync _, Error e when is_background_drop_error e -> m, []
  (* An older page arrived meanwhile. Replacing the chat from the old
     cursor (or falling back to newest on error) would discard that page. *)
  | Resync { from; _ }, _
    when not (Option.equal String.equal from (resync_from m)) ->
    m, Option.to_list (Option.map m.state ~f:(resync_rpc m))
  (* Events came since it was asked for: they may be newer than the page,
     which would wipe them (its answer comes after them). Again once the
     turn ends. *)
  | Resync { events; _ }, Ok _ when events <> m.transcript_events ->
    (match m.state with
     | Some state when not (Chat.running m.chat) -> m, [ resync_rpc m state ]
     | Some _ | None ->
       finalize_reconcile
         { m with pending = { m.pending with resync_at_end = true } }
       , [])
  | Resync { session; _ }, Ok json ->
    decode m json Message_page.of_json ~f:(fun page ->
      let chat =
        Chat.reconcile
          ~old:m.chat
          (Chat.of_messages ~running:(Model.running m) page.messages)
      in
      (* The session was still loading when the connection went. *)
      let loading = m.pending.messages in
      let m =
        finalize_reconcile
          { m with
            chat
          ; paging = Paging.of_page page
          ; pending =
              In_flight.reconcile_resync_done
                { m.pending with messages = false }
                ~session_id:session
          ; jump = Jump.empty
          }
      in
      let m, outline = fetch_outline m in
      ( m
      , (if loading then [ Command.Scroll_to_bottom ] else [])
        @ List.map (Chat.subagents_to_load chat) ~f:subagent_rpc
        @ outline ))
  (* What was on show is not in the session any more (rewound meanwhile):
     its newest page instead. *)
  | Resync _, Error _ ->
    (match session_path m with
     | Some path ->
       fetch_newest
         { m with chat_cache = Chat_cache.remove m.chat_cache path }
         path
     | None -> m, [])
  (* It is still waiting: shown again, from what the backend waits for. *)
  | Answer, Error e when not (is_transport_drop_error e) ->
    let m, cmds =
      error m (sprintf "Couldn't send your answer: %s. It is asked again." e)
    in
    m, cmds @ [ rpc "get_pending" [] ~tag:Pending ]
  | (Pending | Resync_pending), Error e when is_background_drop_error e -> m, []
  | (Pending | Resync_pending), Error e ->
    let sid = session_id m in
    let pending =
      In_flight.reconcile_pending_arrived
        m.pending
        ~session_id:sid
        ~confirmed_ids:[]
        ~steer_texts:[]
        ~follow_up_texts:[]
        ~agent_queues:[]
    in
    let m = finalize_reconcile { m with pending } in
    (match tag with
     | Pending -> error m (String.capitalize e)
     | _ -> m, [])
  | Resync_pending, Ok json ->
    decode m json Pending.of_json ~f:(fun pending ->
      (* The backend's word on each confirmation (e.g. the rules to always
         allow), in the order on show. *)
      let confirms =
        List.filter_map m.confirms ~f:(fun c ->
          List.find pending.confirms ~f:(same_confirm c))
      in
      let questions =
        List.filter m.questions ~f:(fun (q : Question_dialog.t) ->
          List.exists pending.questions ~f:(fun (p : Pending.Ask.t) ->
            String.equal p.call_id q.call_id))
      in
      let confirm_reason =
        match m.confirms, confirms with
        | first :: _, first' :: _ when same_confirm first first' ->
          m.confirm_reason
        | _ -> None
      in
      let sid = session_id m in
      let in_flight =
        In_flight.confirm_ids
          m.pending
          ~session_id:sid
          (String.Set.of_list pending.confirmed_client_message_ids)
        |> In_flight.reconcile_pending_arrived
             ~session_id:sid
             ~confirmed_ids:pending.confirmed_client_message_ids
             ~steer_texts:pending.steer_texts
             ~follow_up_texts:pending.follow_up_texts
             ~agent_queues:pending.agents
      in
      let m =
        finalize_reconcile
          { m with
            confirms
          ; questions
          ; confirm_reason
          ; pending = in_flight
          ; queue = queue_of_pending pending
          ; agent_queues = pending.agents
          }
      in
      add_waiting m ~confirms:pending.confirms ~questions:pending.questions)
  | Subagent id, Error e when Map.mem m.agents.fetches id ->
    transcript_failed m id e, []
  (* Subagents from before the backend restarted are gone: the report stays. *)
  | ( ( Ignore | Paths _
      | Auth_status Refresh
      | Share_targets
      | Login_users _
      | Subagent _
      | Subagents
      | Jobs
      | Config
      | Prompt_paths _
      | Users Probe )
    , Error _ ) -> m, []
  | Btw id, Error e -> update_btw m id ~f:(fun b -> Btw.fail b e), []
  (* Lost with the connection: listed again once back. *)
  | Worktrees { purpose = Sidebar _; _ }, Error e
    when is_background_drop_error e ->
    { m with worktrees = Worktrees.stale m.worktrees }, []
  (* Not a repository, say: the sidebar shows nothing. *)
  | Worktrees { purpose = Sidebar seq; _ }, Error _ ->
    { m with worktrees = Worktrees.failed m.worktrees ~seq }, []
  | Worktrees { purpose = Picker; _ }, Error e ->
    error m (sprintf "Couldn't list the worktrees: %s." e)
  | ( Worktrees { purpose = Review_target { command; model = Some args; _ }; _ }
    , Error _ ) ->
    (* Not a repository: no worktree by that name, the model reviews. *)
    review_action m ~command (Model args)
  | ( Worktrees
        { purpose = Target { command; _ } | Review_target { command; _ }; _ }
    , Error e ) ->
    error
      (back_in_editor m command)
      (sprintf "Couldn't list the worktrees: %s." e)
  | Review_checked_out _, Error e ->
    error m (sprintf "Couldn't check it out: %s." e)
  | Worktree_created { command; _ }, Error e ->
    worktree_create_failed m ~command e
  | Worktree_entered _, Error e ->
    error (with_entering m None) (sprintf "Couldn't open the worktree: %s." e)
  | Worktree_went_back { command; _ }, Error e ->
    error (back_in_editor m command) (sprintf "Couldn't switch back: %s." e)
  | Worktree_session _, Error e ->
    reply_to (with_entering m None) Reload_state (Error e)
  | Plan_switched _, Error e -> reply_to m Reload_state (Error e)
  | Plan_entered _, Error e ->
    error (with_entering m None) (sprintf "Couldn't move there: %s." e)
  | Repo_worktrees root, Error _ ->
    { m with repo_worktrees = Repo_listings.failed m.repo_worktrees ~root }, []
  | Worktree_removed { target; force }, Error e ->
    worktree_remove_failed m ~target ~force e
  (* A backend that keeps none: this browser keeps them. *)
  | Prefs, _ when Option.is_some (acting_as m) -> m, []
  | Prefs, Error _ -> { m with prefs = { m.prefs with remote = Local } }, []
  | Skills { place; purpose = Complete }, Error _ ->
    (* Complete nothing rather than ask again at every key. *)
    if Option.equal String.equal (Skills.place m.state) (Some place)
    then { m with skills = Skills.loaded ~place [] }, []
    else m, []
  | Skills { purpose = Picker _; _ }, Error e ->
    error m (sprintf "Couldn't list the skills: %s" e)
  | Mcp (Refreshed _), Error e ->
    error
      m
      (sprintf "Couldn't start the MCP server: %s. /mcp reconnect retries." e)
  | Mcp (Picker | Reconnect), Error e ->
    error m (sprintf "Couldn't list the MCP servers: %s" e)
  | (Exported | Imported), Error e -> prompt_failed m e
  | Dir_changed _, Error e -> dir_change_failed m e
  | Config_saved _, Error e ->
    (* The change shown at once did not happen: show the backend's. *)
    let m, cmds = error m (sprintf "Couldn't save the settings: %s" e) in
    m, cmds @ [ rpc "get_config" [] ~tag:Config ]
  | Fallback_saved, Error e ->
    error m (sprintf "Couldn't set the fallback models: %s" e)
  | Default_dir_saved, Error e ->
    error m (sprintf "Couldn't set the default directory: %s" e)
  | Default_set change, Error e ->
    (* Shown at once, it did not happen: show the backend's. *)
    let m, cmds =
      error m (sprintf "Couldn't set %s: %s" (default_set_failed change) e)
    in
    m, cmds @ [ rpc "get_config" [] ~tag:Config ]
  | Generate_model_saved, Error e ->
    let m, cmds =
      error
        m
        (sprintf
           "Couldn't set the drafting model: %s. Pick one with /generate-model"
           e)
    in
    m, cmds @ [ rpc "get_config" [] ~tag:Config ]
  | Approval_model_saved, Error e ->
    let m, cmds =
      error
        m
        (sprintf
           "Couldn't set the approval model: %s. Pick one with /approval-model"
           e)
    in
    m, cmds @ [ rpc "get_config" [] ~tag:Config ]
  | Naming_saved, Error e ->
    let m, cmds =
      error
        m
        (sprintf
           "Couldn't set the naming model: %s. Pick one with /naming model"
           e)
    in
    m, cmds @ [ rpc "get_config" [] ~tag:Config ]
  | Auto_archive_saved, Error e ->
    let m, cmds =
      error m (sprintf "Couldn't set when sessions are archived: %s" e)
    in
    m, cmds @ [ rpc "get_config" [] ~tag:Config ]
  | Compaction_saved, Error e ->
    (* The change shown at once did not happen: show the backend's. *)
    let m, cmds = error m (sprintf "Couldn't set compaction: %s" e) in
    m, cmds @ [ rpc "get_config" [] ~tag:Config ]
  | Memory_limits_saved _, Error e ->
    let m, cmds = error m (sprintf "Couldn't set memory limit: %s" e) in
    m, cmds @ [ rpc "get_config" [] ~tag:Config ]
  | Sessions_deleted, Error e -> error m (sprintf "Couldn't delete: %s" e)
  | Moved_and_deleted switch_to, Error e ->
    error (not_moving m switch_to) (sprintf "Couldn't delete: %s" e)
  | Pinned_set { title; pinned }, Error e ->
    let m, cmds =
      error
        m
        (sprintf
           "Couldn't %s “%s”: %s"
           (if pinned then "pin" else "unpin")
           title
           e)
    in
    m, cmds @ [ rpc "list_sessions" [] ~tag:Sessions ]
  | Archived_set { title; archived }, Error e ->
    let m, cmds =
      error
        m
        (sprintf
           "Couldn't %s “%s”: %s"
           (if archived then "archive" else "unarchive")
           title
           e)
    in
    m, cmds @ [ rpc "list_sessions" [] ~tag:Sessions ]
  | Login_started, Error e ->
    (match m.dialog with
     | Some (Login flow) ->
       { m with dialog = Some (Login { flow with failed = Some e }) }, []
     | _ -> error m e)
  | Interrupt_requested _, Error "backend closed" -> m, []
  | Interrupt_requested (session, id), Error e ->
    if String.equal session (session_id m)
    then error { m with queue = Queued.interrupt_failed m.queue id } e
    else m, []
  | Interrupt_requested _, Ok _ -> m, []
  | (Dequeued | Unqueued _), Error e ->
    (* Shown removed at once: the backend's queue is the truth. *)
    let m, cmds = error m (String.capitalize e) in
    m, cmds @ [ rpc "get_pending" [] ~tag:Pending ]
  | Mode_set _, Error e ->
    (* The mode shown at once was not taken (the draft stays). *)
    let m, cmds =
      error
        { m with pending = { m.pending with mode = None } }
        (sprintf "Couldn't set the mode: %s" e)
    in
    m, cmds @ [ rpc "get_state" [] ~tag:State ]
  | Reminder { command; _ }, Error e ->
    if String.is_empty m.draft && List.is_empty m.images
    then
      error
        (set_draft m command)
        (sprintf "%s. %s is back in the editor." (String.capitalize e) command)
    else error m (String.capitalize e)
  | Mcp_command { command; _ }, Error e ->
    if String.is_empty m.draft && List.is_empty m.images
    then
      error
        (set_draft m command)
        (sprintf "%s. %s is back in the editor." (String.capitalize e) command)
    else error m (String.capitalize e)
  | Mcp_command { notice; _ }, Ok _ -> toast m (String.capitalize notice)
  | Logins_changed { command; _ }, Error e ->
    if String.is_empty m.draft && List.is_empty m.images
    then
      error
        (set_draft m command)
        (sprintf "%s. %s is back in the editor." (String.capitalize e) command)
    else error m (String.capitalize e)
  | Logins_changed { notice; _ }, Ok _ -> toast m (String.capitalize notice)
  | Mcp_settings_loaded, result ->
    let result =
      Result.bind result ~f:(fun json ->
        Result.map_error (Mcp_settings.of_json json) ~f:Error.to_string_hum)
    in
    { m with mcp = Mcp_page.loaded m.mcp result }, []
  | Mcp_host_listed, result ->
    let result =
      Result.bind result ~f:(fun json ->
        Result.map_error (Mcp_list.of_json json) ~f:Error.to_string_hum)
    in
    { m with mcp = Mcp_page.host_listed m.mcp result }, []
  | Mcp_sign_in_url { source; server }, result ->
    let result =
      Result.bind result ~f:(fun json ->
        Result.map_error (Json.string_field json "url") ~f:Error.to_string_hum)
    in
    let m =
      { m with
        mcp = Mcp_page.sign_in_started m.mcp ~source ~name:server result
      }
    in
    (match m.dialog with
     | Some (Mcp_sign_in d)
       when String.equal d.source source && String.equal d.server server ->
       let d =
         match result with
         | Ok url -> Dialog.Mcp_sign_in { d with url = Some url; error = None }
         | Error e -> Mcp_sign_in { d with error = Some (String.capitalize e) }
       in
       { m with dialog = Some d }, []
     | _ -> m, [])
  | Mcp_signed_out server, result ->
    (match
       Result.bind result ~f:(fun json ->
         Result.map_error (Mcp_list.of_json json) ~f:Error.to_string_hum)
     with
     | Ok l ->
       toast
         { m with mcp = Mcp_page.host_listed m.mcp (Ok l) }
         (sprintf "Signed out of %s." server)
     | Error e -> error m (sprintf "Signing out of %s failed: %s" server e))
  | Mcp_draft_saved, result ->
    let mcp = Mcp_page.saved m.mcp (Result.map result ~f:ignore) in
    (match result with
     | Ok _ -> refresh_mcp { m with mcp }
     | Error _ -> { m with mcp }, [])
  | Mcp_pasted, result ->
    let mcp = Mcp_page.pasted m.mcp (Result.map result ~f:ignore) in
    (match result with
     | Ok _ -> refresh_mcp { m with mcp }
     | Error _ -> { m with mcp }, [])
  | Mcp_removed name, Ok _ ->
    let m, cmds = refresh_mcp m in
    let m, more = toast m (sprintf "Removed %s from your settings" name) in
    m, cmds @ more
  | Mcp_removed name, Error e ->
    ( { m with
        mcp = Mcp_page.failed m.mcp (sprintf "Couldn't remove %s: %s" name e)
      }
    , [] )
  | Mcp_toggled name, Ok _ ->
    refresh_mcp { m with mcp = Mcp_page.set_busy m.mcp name false }
  | Mcp_toggled name, Error e ->
    ( { m with
        mcp =
          Mcp_page.failed
            (Mcp_page.set_busy m.mcp name false)
            (sprintf "Couldn't switch %s: %s" name e)
      }
    , [] )
  | Reminder { notice; _ }, Ok json ->
    toast
      m
      (String.capitalize
         (match notice with
          | Some notice -> notice
          | None -> Prigh_ui.Remind_command.added json))
  | Command_prompt text, Error e ->
    let m = drop_toast m reading_review in
    if String.is_empty m.draft && List.is_empty m.images
    then
      error
        (set_draft m text)
        (sprintf "%s. %s is back in the editor." (String.capitalize e) text)
    else error m (String.capitalize e)
  | Command_prompt _, Ok _ ->
    let m = drop_toast m reading_review in
    if Model.running m
    then toast m "Queued: it starts when the current run ends"
    else m, []
  | Git_diff, Error e ->
    error (drop_toast m reading_changes) (String.capitalize e)
  | Git_diff, Ok json ->
    let m = drop_toast m reading_changes in
    decode m json Git_diff.of_json ~f:(fun diff ->
      if String.is_empty diff.diff
      then
        toast
          m
          (sprintf
             "No changes in %s against %s"
             diff.root
             (Prigh_ui.Diff_files.against diff))
      else open_dialog m (Diff diff))
  | Steered { agent; draft; delivery_id }, Error e ->
    handle_delivery_error
      m
      ~delivery_id
      ~fallback_text:draft
      ~fallback_images:[]
      ~agent:(Some agent)
      e
  | Steered { delivery_id; _ }, Ok _ -> handle_delivery_ok m delivery_id, []
  | (Ui_sent { session; _ } | Ui_image { session; _ }), _
    when not (String.equal session (session_id m)) -> m, []
  | Ui_sent _, Ok _ -> m, []
  | Ui_sent { call_id; component; _ }, Error e ->
    error
      { m with ui = Ui_state.unsend m.ui ~call_id ~component }
      (sprintf "Not sent: %s. Send it again" e)
  | Ui_image { path; _ }, result -> ui_image_reply m ~path result
  | Sent { text; images; delivery_id }, Error e ->
    handle_delivery_error
      m
      ~delivery_id
      ~fallback_text:text
      ~fallback_images:images
      ~agent:None
      e
  (* The backend may be on a session clicked before: its state says. *)
  | Reload_state, Error e ->
    let message =
      match m.pending.session with
      | Some (Switching id)
        when session_key id && String.is_prefix e ~prefix:"no session " ->
        (match
           Session_link.Known.find (Session_link.Known.create m.sessions) id
         with
         | Missing { closest } -> missing_link id closest
         | _ -> missing_link id None)
      | _ -> sprintf "Couldn't open the session: %s" e
    in
    let m, cmds =
      error { m with pending = { m.pending with session = None } } message
    in
    m, cmds @ [ rpc "get_state" [] ~tag:State ]
  (* Lost with the connection: the reconnect's [Resync] brings the messages
     (and older pages are asked for again on scrolling up). *)
  | Page { path; before = None }, Error e when is_background_drop_error e ->
    { m with chat_cache = Chat_cache.set_loading m.chat_cache path false }, []
  | Page { path; before = Some _ }, Error e
    when is_current m path && is_background_drop_error e ->
    no_jump { m with paging = { m.paging with loading = false } }, []
  | Page { path; before = None }, Error e ->
    let m =
      { m with chat_cache = Chat_cache.set_loading m.chat_cache path false }
    in
    if is_current m path
    then
      error
        { m with pending = { m.pending with messages = false } }
        (sprintf
           "Couldn't load the session's messages: %s. Reload the page to try \
            again."
           e)
    else prefetch_next m
  (* Compacted since: what is on show is not in the session any more, its
     newest page (after the summary) replaces it. *)
  | Page { path; before = Some _ }, Error e
    when is_current m path && String.is_substring e ~substring:gone_from_session
    ->
    let m, fetch =
      fetch_newest
        (no_jump
           { m with
             paging = { m.paging with loading = false }
           ; chat_cache = Chat_cache.remove m.chat_cache path
           })
        path
    in
    let m, toast_cmds =
      toast
        m
        "Earlier messages were compacted: showing the session from its summary"
    in
    m, fetch @ toast_cmds
  | Page { path; before = Some _ }, Error e when is_current m path ->
    error
      (no_jump { m with paging = { m.paging with loading = false } })
      (sprintf "Couldn't load earlier messages: %s. Scroll up to try again." e)
  | Tool_output { agent_id; call_id }, Error e ->
    error
      { m with
        outputs_loading =
          Set.remove m.outputs_loading (output_key ~agent_id ~call_id)
      }
      (sprintf "Couldn't load the whole output: %s. Load them tries again." e)
  | Filter_saved session_id, result ->
    if
      not
        (Option.exists m.state ~f:(fun (s : State.t) ->
           String.equal s.session_id session_id))
    then m, []
    else (
      let m =
        { m with
          pending = { m.pending with filters = max 0 (m.pending.filters - 1) }
        }
      in
      (* The backend has answered all ours: what it keeps is the filter. *)
      let m =
        match m.state with
        | Some state when m.pending.filters = 0 ->
          let filter = session_filter state in
          if Transcript_filter.equal filter m.transcript_filter
          then m
          else filter_changed m filter
        | _ -> m
      in
      match result with
      | Ok _ -> m, []
      | Error e -> error m (String.capitalize e))
  | Preset_set _, Error e | Model_set, Error e ->
    error
      { m with pending = { m.pending with model = None } }
      (String.capitalize e)
  | Thinking_set, Error e ->
    error
      { m with pending = { m.pending with thinking = None } }
      (String.capitalize e)
  (* The connection went with the call: the banner says so. *)
  (* Only the older pages' landmarks are missing (from an older backend
     too). *)
  | Outline path, Error _ ->
    ( (if Option.equal String.equal m.jump.fetching (Some path)
       then { m with jump = { m.jump with fetching = None } }
       else m)
    , [] )
  | Backup_finished, _ when not m.backing_up -> m, []
  | (Backups_loaded _ | Backup_finished), result ->
    if not (superuser m)
    then m, []
    else (
      let result =
        Result.bind result ~f:(fun json ->
          Result.map_error (Backup_status.of_json json) ~f:Error.to_string_hum)
      in
      match tag, result with
      | Backup_finished, Error message ->
        let m, cmds = error { m with backing_up = false } message in
        let m, refresh = fetch_section m Admin in
        m, cmds @ refresh
      | Backup_finished, Ok _ ->
        toast
          { m with backups = Some result; backing_up = false }
          "Backup complete"
      | Backups_loaded { saved = true }, Ok _ ->
        toast { m with backups = Some result } "Backup schedule saved"
      | _ -> { m with backups = Some result }, [])
  | Nix_status _, result ->
    let result =
      Result.bind result ~f:(fun json ->
        Result.map_error (Nix_store_status.of_json json) ~f:Error.to_string_hum)
    in
    let m = { m with nix_gc = Nix_gc.status m.nix_gc result } in
    (match tag, result with
     | Nix_status { open_settings = true }, Ok _ ->
       open_settings ~fetch:false ~section:Nix_store m
     | Nix_status { open_settings = true }, Error e ->
       error m (String.capitalize e)
     | _ -> m, [])
  | Adapters_loaded, result ->
    let result =
      Result.bind result ~f:(fun json ->
        Result.map_error
          (let open Or_error.Let_syntax in
           let%bind statuses = Adapter_status.list_of_json json in
           let%map logins = Adapter_login.list_of_json json in
           statuses, logins)
          ~f:Error.to_string_hum)
    in
    { m with adapters = Adapters_page.loaded m.adapters result }, []
  | Adapter_logins_loaded adapter, Ok json ->
    decode m json Adapter_login.list_of_json ~f:(fun logins ->
      adapter_logins_picker
        { m with adapters = Adapters_page.logins_changed m.adapters logins }
        ~adapter)
  | Adapter_login_saved adapter, Ok json ->
    decode m json Adapter_login.list_of_json ~f:(fun logins ->
      let m =
        { m with adapters = Adapters_page.logins_changed m.adapters logins }
      in
      match
        List.find logins ~f:(fun (l : Adapter_login.t) ->
          String.equal l.adapter adapter)
      with
      | Some l -> toast m (Prigh_ui.Adapters_command.changed l)
      | None -> m, [])
  | Adapter_import_found, Ok json ->
    let m = { m with adapters = Adapters_page.importing m.adapters None } in
    decode m json Adapter_login.Import.of_json ~f:(fun import ->
      let back =
        match m.dialog with
        | Some Settings -> true
        | _ -> m.return_to_settings
      in
      let m, cmds =
        open_dialog
          m
          (Import_login_confirm { import; busy = false; error = None })
      in
      { m with return_to_settings = back }, cmds)
  | Adapter_imported, Ok json ->
    decode m json Adapter_login.Import.of_json ~f:(fun import ->
      let m =
        { m with
          adapters = Adapters_page.logins_changed m.adapters import.logins
        }
      in
      let m, closed =
        match m.dialog with
        | Some (Import_login_confirm _) -> close_dialog m
        | _ -> m, []
      in
      let m, cmds = toast m (Adapter_login.Import.done_ import) in
      m, closed @ cmds)
  | Adapter_imported, Error e ->
    (match m.dialog with
     | Some (Import_login_confirm d) ->
       ( { m with
           dialog =
             Some (Import_login_confirm { d with busy = false; error = Some e })
         }
       , [] )
     | _ -> error m (String.capitalize e))
  | Adapter_import_found, Error e ->
    error
      { m with adapters = Adapters_page.importing m.adapters None }
      (String.capitalize e)
  | (Adapter_logins_loaded _ | Adapter_login_saved _), Error e ->
    error m (String.capitalize e)
  | Usage_loaded, result ->
    let result =
      Result.bind result ~f:(fun json ->
        Result.map_error
          (Subscription_usage.of_json json)
          ~f:Error.to_string_hum)
    in
    { m with usage = Usage_page.loaded m.usage result }, []
  | Memory_loaded, result ->
    let result =
      Result.bind result ~f:(fun json ->
        Result.map_error (Memory.of_json json) ~f:Error.to_string_hum)
    in
    { m with memory = Memory_notes.loaded m.memory result }, []
  | Memory_saved, result ->
    let result =
      Result.bind result ~f:(fun json ->
        Result.map_error (Memory.note_of_reply json) ~f:Error.to_string_hum)
    in
    { m with memory = Memory_notes.saved m.memory result }, []
  | Memory_forgot, result ->
    ( { m with
        memory = Memory_notes.forgotten m.memory (Result.map result ~f:ignore)
      }
    , [] )
  | About_you_loaded, result ->
    let result =
      Result.bind result ~f:(fun json ->
        Result.map_error (User_info.of_json json) ~f:Error.to_string_hum)
    in
    { m with about_you = About_you.loaded m.about_you result }, []
  | About_you_saved, result ->
    let result =
      Result.bind result ~f:(fun json ->
        Result.map_error (User_info.of_json json) ~f:Error.to_string_hum)
    in
    { m with about_you = About_you.was_saved m.about_you result }, []
  | Instructions_loaded, result ->
    let result =
      Result.bind result ~f:(fun json ->
        Result.map_error
          (Custom_instructions.of_json json)
          ~f:Error.to_string_hum)
    in
    { m with instructions = Instruction_notes.loaded m.instructions result }, []
  | Instruction_saved, result ->
    let result =
      Result.bind result ~f:(fun json ->
        Result.map_error
          (Custom_instructions.note_of_reply json)
          ~f:Error.to_string_hum)
    in
    { m with instructions = Instruction_notes.saved m.instructions result }, []
  | Instruction_removed, result ->
    ( { m with
        instructions =
          Instruction_notes.removed m.instructions (Result.map result ~f:ignore)
      }
    , [] )
  | Instructions_enabled, Ok _ -> m, []
  | Instructions_enabled, Error e ->
    let m, cmds = fetch_instructions m in
    let m, more = error m ("Custom instructions could not be switched: " ^ e) in
    m, cmds @ more
  | Memory_enabled, Ok _ -> m, []
  | Memory_enabled, Error e ->
    let m, cmds = fetch_memory m in
    let m, more = error m ("Memory could not be switched: " ^ e) in
    m, cmds @ more
  | Nix_collected, result ->
    let result =
      Result.bind result ~f:(fun json ->
        Result.map_error (Nix_gc_report.of_json json) ~f:Error.to_string_hum)
    in
    let m = { m with nix_gc = Nix_gc.finished m.nix_gc result } in
    let m, cmds =
      match result with
      | Ok report ->
        toast
          m
          ("Nix garbage collected: " ^ Prigh_ui.Nix_gc_command.report report)
      | Error e -> error m ("Nix garbage collection failed: " ^ e)
    in
    ( m
    , cmds
      @ [ call Nix_store_status ~tag:(Nix_status { open_settings = false }) ] )
  | Trimmed, result -> trimmed m result
  | Untrimmed, result -> untrimmed m result
  | Trimmed_messages path, result -> trimmed_messages m path result
  | Message_points purpose, Ok json ->
    decode
      m
      json
      Message_point.list_of_json
      ~f:(message_points_arrived m purpose)
  | Message_points (Delete { entry; _ }), Error e ->
    error (undelete_entry m (Some entry)) (String.capitalize e)
  | Deleted { entry }, result -> deleted m ~entry result
  | Trimmed_after, result -> trimmed_after m result
  | Range_restored entry, result -> restored m entry result
  | Hidden_messages { path; entry }, result ->
    hidden_messages m ~path ~entry result
  | Models, Error e ->
    let m = { m with catalogue = Failed } in
    if is_transport_drop_error e then m, [] else error m (String.capitalize e)
  | _, Error e when is_transport_drop_error e -> m, []
  (* A backend without content search: the titles still are. *)
  | Session_hits _, Error _ -> m, []
  | _, Error e -> error m (String.capitalize e)
  | Sent { delivery_id; _ }, Ok _ -> handle_delivery_ok m delivery_id, []
  | Preset_set id, Ok json ->
    decode m json State.of_json ~f:(fun state ->
      set_state
        { m with
          active_preset = Some id
        ; pending = { m.pending with model = None }
        }
        state)
  | Model_set, Ok _ -> { m with pending = { m.pending with model = None } }, []
  | Thinking_set, Ok _ ->
    { m with pending = { m.pending with thinking = None } }, []
  | (Ignore | Show_error | Login_started | Answer), Ok _ -> m, []
  | Notice text, Ok _ -> toast m text
  (* The state we asked for, also after switching session: what is shown
     next is up to date. *)
  | State, Ok json ->
    decode m json State.of_json ~f:(fun state ->
      if superseded m state
      then m, []
      else
        set_state { m with pending = { m.pending with session = None } } state)
  (* The backend answers a change of session with the new state; an older
     one only with [{}]. *)
  | Reload_state, Ok json ->
    (match field json "state" with
     | Some state ->
       decode m state State.of_json ~f:(fun state ->
         if superseded m state
         then m, []
         else (
           let m, cmds =
             set_state
               { m with pending = { m.pending with session = None } }
               state
           in
           match field json "temporary_key" with
           | Some (`String key) when state.temporary ->
             ( m
             , cmds
               @ [ Command.Remember_temporary (Some (state.session_id, key)) ] )
           | _ -> m, cmds))
     | None -> m, [ rpc "get_state" [] ~tag:State ])
  | Page { path; before = None }, Ok json ->
    decode m json Message_page.of_json ~f:(fun page ->
      let m, cmds = newest_page m path page in
      let m =
        if is_current m path
        then
          finalize_reconcile
            { m with
              pending =
                In_flight.reconcile_resync_done
                  m.pending
                  ~session_id:(session_id m)
            }
        else m
      in
      let m, outline = if is_current m path then fetch_outline m else m, [] in
      let m, reveal = reveal_trimmed m path in
      let m, hidden = if is_current m path then reveal_hidden m else m, [] in
      m, cmds @ outline @ reveal @ hidden)
  | Trim_points purpose, Ok json ->
    decode m json Trim.Point.list_of_json ~f:(trim_points_arrived m purpose)
  | Outline path, Ok json ->
    let m =
      if Option.equal String.equal m.jump.fetching (Some path)
      then { m with jump = { m.jump with fetching = None } }
      else m
    in
    if is_current m path
    then
      decode m json Outline.of_json ~f:(fun outline ->
        { m with jump = { m.jump with outline = Some (path, outline) } }, [])
    else m, []
  | Page { path; before = Some before }, Ok json ->
    decode m json Message_page.of_json ~f:(older_page m path ~before)
  | Tool_output { agent_id; call_id }, Ok json ->
    let m =
      { m with
        outputs_loading =
          Set.remove m.outputs_loading (output_key ~agent_id ~call_id)
      }
    in
    (match Json.string_field json "text" with
     | Ok text ->
       { m with chat = Chat.set_output m.chat ~agent_id ~call_id text }, []
     | Error e -> error m (Error.to_string_hum e))
  | Pending, Ok json ->
    decode m json Pending.of_json ~f:(fun pending ->
      let sid = session_id m in
      let in_flight =
        In_flight.confirm_ids
          m.pending
          ~session_id:sid
          (String.Set.of_list pending.confirmed_client_message_ids)
        |> In_flight.reconcile_pending_arrived
             ~session_id:sid
             ~confirmed_ids:pending.confirmed_client_message_ids
             ~steer_texts:pending.steer_texts
             ~follow_up_texts:pending.follow_up_texts
             ~agent_queues:pending.agents
      in
      let m =
        finalize_reconcile
          { m with
            pending = in_flight
          ; queue = queue_of_pending pending
          ; agent_queues = pending.agents
          }
      in
      add_waiting m ~confirms:pending.confirms ~questions:pending.questions)
  | Mode_set notice, Ok json ->
    decode m json State.of_json ~f:(fun state ->
      let m, cmds = set_state m state in
      let m, toast_cmds = toast m ~replaces:[ "Mode: " ] notice in
      m, cmds @ toast_cmds)
  | Job_started, Ok json ->
    (match Json.string_field json "job_id" with
     | Ok id ->
       toast
         m
         (sprintf
            "Started job %s: its result reaches the agent when it exits."
            id)
     | Error _ -> m, [])
  | Subagent id, Ok json ->
    (match subagent_of_json json with
     | Ok (subagent, `Parent parent, `Call call_id) ->
       ( { m with
           chat =
             Chat.set_nested_subagent
               m.chat
               ~parent
               ~call_id
               ~detach:(Map.mem m.agents.fetches id)
               subagent
         ; agents =
             { m.agents with
               fetches =
                 Map.remove (Map.remove m.agents.fetches id) subagent.agent_id
             }
         }
       , [] )
     | Error e -> transcript_failed m id (Error.to_string_hum e), [])
  | Subagents, Ok json ->
    decode m json (Json.list ~f:Agents.Agent.of_json) ~f:(fun agents ->
      with_agents m ~f:(fun a -> Agents.set_agents a agents), [])
  | Jobs, Ok json ->
    decode m json (Json.list ~f:Job_info.of_json) ~f:(fun jobs ->
      with_agents m ~f:(fun a -> Agents.set_jobs a ~now:(now_of m) jobs), [])
  | Sessions, Ok json ->
    if m.sessions_changes > m.sessions_asked
    then
      (* A change came after it was asked for, and may be missing from it:
         the client hands answers on after events that came after them. *)
      m, [ rpc "list_sessions" [] ~tag:Sessions ]
    else
      decode m json (Json.list ~f:Session_summary.of_json) ~f:(fun sessions ->
        sessions_listed m sessions, [])
  | Session_hits search, Ok json ->
    if search = m.session_search
    then
      decode m json Session_hits.of_json ~f:(fun hits ->
        { m with session_hits = Some hits }, [])
    else m, []
  | Subagent_finished, Ok _ ->
    m, [ rpc "get_state" [] ~tag:State; rpc "list_sessions" [] ~tag:Sessions ]
  | Refresh_sessions, Ok _ -> m, [ rpc "list_sessions" [] ~tag:Sessions ]
  | Models, Ok json ->
    decode
      { m with catalogue = Failed }
      json
      (Json.list ~f:Llm.of_json)
      ~f:(fun models ->
        refresh_model_menu m { m with models; catalogue = Loaded })
  | Auth_status purpose, Ok json ->
    decode m json (Json.list ~f:Auth_status.of_json) ~f:(fun auth ->
      let before = m in
      let m = { m with auth } in
      let targets =
        if
          List.exists auth ~f:(fun (p : Auth_status.t) ->
            List.exists p.accounts ~f:(fun a -> a.shareable))
        then [ rpc "account_share_targets" [] ~tag:Share_targets ]
        else []
      in
      let m, cmds =
        match purpose with
        | Refresh ->
          (match m.dialog with
           | Some (Auth _) -> { m with dialog = Some (Auth auth) }, []
           | _ -> refresh_model_menu before m)
        | Show -> open_dialog m (Auth auth)
        | Login_picker -> open_picker m (login_picker auth ~forges:m.forges)
        | Logout_picker ->
          (match logout_picker auth ~forges:m.forges with
           | Some dialog -> open_picker m dialog
           | None ->
             toast
               m
               "No provider or git host is logged in: /login logs in to one.")
      in
      m, cmds @ targets)
  | Login_users ref_, Ok json ->
    decode m json Login_usage.User.list_of_json ~f:(fun users ->
      { m with login_users = Map.set m.login_users ~key:ref_ ~data:users }, [])
  | Share_targets, Ok json ->
    decode m json strings ~f:(fun share_targets -> { m with share_targets }, [])
  | Paths prefix, Ok json ->
    (match m.completion, strings json with
     | Some c, Ok paths ->
       { m with completion = Some (Completion.set_results c ~prefix paths) }, []
     | _ -> m, [])
  | Restored, Ok json ->
    (match Option.map (field json "restored") ~f:strings with
     | Some (Ok (_ :: _ as texts)) ->
       let draft =
         String.concat
           ~sep:"\n\n"
           (texts @ List.filter [ m.draft ] ~f:(Fn.non String.is_empty))
       in
       let m = set_draft m draft in
       let m = { m with pasted = restored_pasted json @ m.pasted } in
       let m, cmds =
         toast
           m
           (sprintf
              "Stopped; %d queued message%s back in the editor"
              (List.length texts)
              (if List.length texts = 1 then "" else "s"))
       in
       m, cmds @ [ focus_editor ]
     | _ -> m, [])
  | Unqueued text, Ok _ ->
    toast m (sprintf "Removed from the queue: %s" (clamp text))
  | Dequeued, Ok json ->
    (match field json "text", field json "ui_action" with
     | _, Some (`Object _ as action) ->
       (* A component's answer is not given back to edit. *)
       let summary =
         match field action "summary" with
         | Some (`String s) -> s
         | _ -> "an answer"
       in
       toast m (sprintf "Taken out of the queue: %s" (clamp summary))
     | Some (`String text), _ ->
       let draft =
         if String.is_empty m.draft then text else text ^ "\n\n" ^ m.draft
       in
       let m = { m with pasted = restored_pasted json @ m.pasted } in
       set_draft m draft, [ focus_editor ]
     | _ -> toast m "Nothing is queued")
  | Moved_and_deleted switch_to, Ok json ->
    decode m json Delete_result.of_json ~f:(fun result ->
      let m, moved =
        match result.moved_to with
        | Some _ -> reply_to m Reload_state (Ok json)
        | None -> not_moving m switch_to, []
      in
      let m, deleted = reply_to m Sessions_deleted (Ok json) in
      m, moved @ deleted)
  | Sessions_deleted, Ok json ->
    decode m json Delete_result.of_json ~f:(fun result ->
      let gone =
        String.Set.of_list
          (List.map result.deleted ~f:(fun (d : Delete_result.Deleted.t) ->
             d.path))
      in
      let m =
        { m with
          sessions =
            List.filter m.sessions ~f:(fun s -> not (Set.mem gone s.path))
        ; chat_cache = Set.fold gone ~init:m.chat_cache ~f:Chat_cache.remove
        ; marks =
            (* What was kept (refused, or not asked for) stays selected. *)
            (let kept = Set.diff m.marks.marked gone in
             if Set.is_empty kept
             then Session_marks.empty
             else { m.marks with marked = kept })
        }
      in
      let m, cmds =
        toast
          m
          ~error:(not (List.is_empty result.refused))
          (Delete_result.summary result)
      in
      m, cmds @ [ rpc "list_sessions" [] ~tag:Sessions ])
  | Pinned_set { title; pinned }, Ok _ ->
    toast
      m
      (if pinned
       then sprintf "Pinned “%s” to the top" title
       else sprintf "Unpinned “%s”" title)
  | Archived_set { title; archived }, Ok _ ->
    toast
      m
      (if archived
       then sprintf "Archived “%s” (a new message unarchives it)" title
       else sprintf "Unarchived “%s”" title)
  | Config, Ok json ->
    decode m json Config.of_json ~f:(fun config ->
      { m with config = Some config }, [])
  | Config_saved notice, Ok json ->
    decode m json Config.of_json ~f:(fun config ->
      toast { m with config = Some config } notice)
  | Fallback_saved, Ok json ->
    decode m json Config.of_json ~f:(fun config ->
      fallback_saved { m with config = Some config } config)
  | Default_set change, Ok json ->
    decode m json Config.of_json ~f:(fun config ->
      toast
        { m with config = Some config }
        ~replaces:[ "New sessions " ]
        (default_set_notice m change config))
  | Default_dir_saved, Ok json ->
    decode m json Config.of_json ~f:(fun config ->
      toast
        { m with config = Some config }
        (match config.default_cwd with
         | Some _ -> default_dir_summary config
         | None ->
           "Default directory cleared: new sessions start in the backend's \
            working directory"))
  | Generate_model_saved, Ok json ->
    decode m json Config.of_json ~f:(fun config ->
      toast { m with config = Some config } (generate_model_summary config))
  | Approval_model_saved, Ok json ->
    decode m json Config.of_json ~f:(fun config ->
      toast { m with config = Some config } (approval_model_summary config))
  | Naming_saved, Ok json ->
    decode m json Config.of_json ~f:(fun config ->
      toast { m with config = Some config } (naming_summary config))
  | Auto_archive_saved, Ok json ->
    decode m json Config.of_json ~f:(fun config ->
      toast { m with config = Some config } (auto_archive_summary config))
  | Compaction_saved, Ok json ->
    decode m json Config.of_json ~f:(fun config ->
      toast { m with config = Some config } (compaction_summary m config))
  | Memory_limits_saved field, Ok json ->
    decode m json Config.of_json ~f:(fun config ->
      toast { m with config = Some config } (memory_limit_summary config field))
  | Default_saved, Ok json ->
    decode m json Config.of_json ~f:(fun config ->
      let show = Option.value ~default:"?" in
      toast
        { m with config = Some config }
        (sprintf
           "New sessions start with %s, thinking %s"
           (show config.default_model)
           (show config.default_thinking)))
  | Session_stats, Ok json ->
    decode m json Session_stats.of_json ~f:(fun stats ->
      open_dialog m (Session stats))
  | Trace, Ok json ->
    decode m json Trace_report.of_json ~f:(fun report ->
      open_dialog m (Text { title = "Trace"; text = report.summary }))
  | Entries purpose, Ok json -> entries_picker m purpose json
  | Reload_messages, Ok _ ->
    let m, fetch =
      match session_path m with
      | Some path ->
        fetch_newest
          { m with chat_cache = Chat_cache.remove m.chat_cache path }
          path
      | None -> m, []
    in
    m, rpc "get_state" [] ~tag:State :: fetch
  | Exported, Ok json ->
    (match Json.string_field json "path" with
     | Ok path ->
       let m, close = prompt_succeeded m in
       let m, cmds = toast m ("Exported to " ^ path) in
       m, close @ cmds
     | Error _ -> prompt_succeeded m)
  | Imported, Ok json ->
    let m, close = prompt_succeeded m in
    let m, cmds =
      match Json.string_field json "path" with
      | Ok path -> toast m ("Imported as " ^ path)
      | Error _ -> m, []
    in
    m, close @ cmds @ [ rpc "get_state" [] ~tag:State ]
  | Dir_changed target, Ok json ->
    (match Dir_change.Outcome.of_json json with
     | Ok outcome -> dir_changed m target outcome
     | Error e -> error m (Error.to_string_hum e))
  | Prompt_paths prefix, Ok json ->
    (match m.dialog, strings json with
     | Some (Prompt prompt), Ok paths ->
       ( { m with
           dialog = Some (Prompt (Prompt.set_suggestions prompt ~prefix paths))
         }
       , [] )
     | _ -> m, [])
  | Btw id, Ok json ->
    let answer =
      Json.string_field json "text" |> Result.ok |> Option.value ~default:""
    in
    update_btw m id ~f:(Btw.finish ~answer), []
  | Users Probe, Ok json ->
    (match strings json with
     | Ok users -> { m with users = Some users }, []
     | Error _ -> m, [])
  | Users Picker, Ok json ->
    decode m json strings ~f:(fun users -> users_picker m users)
  | Prefs, Ok json -> decode m json Prefs.of_reply ~f:(prefs_loaded m)
  | User_switched, Ok json ->
    decode m json Hello_reply.of_json ~f:(user_switched m)
  (* Listed for another session, directory or host. *)
  | Skills { place; _ }, Ok _
    when not (Option.equal String.equal (Skills.place m.state) (Some place)) ->
    m, []
  | Skills { place; purpose }, Ok json ->
    decode
      m
      json
      (fun json -> Json.list_field json "skills" ~f:Skill.of_json)
      ~f:(fun skills ->
        let m = { m with skills = Skills.loaded ~place skills } in
        match purpose, skills with
        | Complete, _ -> refresh_completion { m with completion = None }
        | Picker _, [] -> toast m Skills.none
        | Picker query, skills -> open_picker m (Skills.picker ~query skills))
  | Mcp purpose, Ok json ->
    decode m json Mcp_list.of_json ~f:(mcp_listed m purpose)
  | Worktrees { place; purpose }, Ok json ->
    decode m json Worktree.Listing.of_json ~f:(fun listing ->
      let seq =
        match purpose with
        | Sidebar seq -> Some seq
        | Picker | Review_pick | Target _ | Review_target _ -> None
      in
      let m =
        { m with worktrees = Worktrees.loaded m.worktrees ~place ?seq listing }
      in
      (* Kept for its repository's sessions' rows when the user leaves. *)
      let m =
        match Worktrees.listing m.worktrees with
        | Some shown when phys_equal shown listing ->
          { m with
            repo_worktrees =
              Repo_listings.loaded m.repo_worktrees ~root:listing.root listing
          }
        | Some _ | None -> m
      in
      match purpose with
      | Sidebar _ ->
        if String.is_prefix m.draft ~prefix:"/worktree "
        then refresh_completion { m with completion = None }
        else m, []
      | Picker -> worktrees_picker m listing
      | Review_pick -> refresh_review_pick m ~worktrees:listing.worktrees, []
      | Target { command; action } -> worktree_target m ~command action listing
      | Review_target { command; name; base; direct; model } ->
        review_target m ~command ~name ~base ~direct ~model listing)
  | Review_checked_out target, Ok json ->
    decode m json Worktree.Created.of_json ~f:(review_checked_out m target)
  | Worktree_created _, Ok json ->
    decode m json Worktree.Created.of_json ~f:(worktree_created m)
  | Worktree_entered notice, Ok json ->
    let m = with_entering m None in
    decode m json Dir_change.Outcome.of_json ~f:(function
      | Changed _ -> toast m notice
      | Missing path ->
        error m (sprintf "%s is gone: /worktree lists the others." path))
  | Worktree_went_back { home; _ }, Ok json ->
    decode m json Dir_change.Outcome.of_json ~f:(function
      | Changed { cwd; _ } ->
        toast
          m
          (String.capitalize
             (Worktree_command.back_notice
                home
                ~cwd
                ~tilde:
                  (Tilde.of_path
                     ?host_home:(Option.bind m.state ~f:Tilde.active_host_home))))
      | Missing path -> error m (sprintf "%s is gone." path))
  | Worktree_session { path; notice }, Ok json ->
    let m, cmds = reply_to m Reload_state (Ok json) in
    ( with_entering m (Some path)
    , cmds @ [ enter_worktree ~new_session:true ~notice path ] )
  | Plan_switched plan, Ok json ->
    let m, cmds = reply_to m Reload_state (Ok json) in
    (* Not if the user went on to another session meanwhile. *)
    (match plan.switch with
     | Some path when is_current_path m path ->
       let m, more = run_plan m plan in
       m, cmds @ more
     | Some _ | None -> m, cmds)
  | Plan_entered plan, Ok json ->
    let m = with_entering m None in
    decode m json Dir_change.Outcome.of_json ~f:(function
      | Changed _ -> run_plan m plan
      | Missing path ->
        error m (sprintf "%s is gone: /worktree lists the others." path))
  | Repo_worktrees root, Ok json ->
    decode m json Worktree.Listing.of_json ~f:(fun listing ->
      ( { m with
          repo_worktrees = Repo_listings.answered m.repo_worktrees ~root listing
        }
      , [] ))
  | Worktree_removed _, Ok json ->
    decode m json Worktree.removed_of_json ~f:(fun w ->
      let m, close =
        match m.dialog with
        | Some (Remove_worktree { busy = true; _ }) -> close_dialog m
        | _ -> m, []
      in
      let m, cmds =
        toast
          { m with
            worktrees = Worktrees.stale m.worktrees
          ; repo_worktrees = Repo_listings.stale m.repo_worktrees
          }
          (String.capitalize (Worktree_command.removed w))
      in
      m, close @ cmds)
;;

(* The replies that a [loading] dialog waits for. *)
let loads : Reply_tag.t -> bool = function
  | Auth_status (Login_picker | Logout_picker | Show)
  | Session_stats | Trace | Entries _
  | Users Picker
  | Skills { purpose = Picker _; _ }
  | Worktrees { purpose = Picker | Target _ | Review_target _; _ }
  | Mcp Picker
  | Trim_points _ -> true
  | Message_points
      (Delete_picker | Trim_after_picker | Trim_before _ | Trim_after _) -> true
  | _ -> false
;;

(* Back: a dialog's error from while it was down no longer applies. *)
let clear_not_connected (m : Model.t) =
  let stale = Option.equal String.equal (Some not_connected) in
  match m.dialog with
  | Some (Prompt p) when stale p.error ->
    { m with dialog = Some (Prompt { p with error = None }) }
  | Some (Create_dir d) when stale d.error ->
    { m with dialog = Some (Create_dir { d with error = None }) }
  | _ -> m
;;

let reply (m : Model.t) (tag : Reply_tag.t) result =
  let result =
    match result with
    | Error "not connected" -> Error not_connected
    | result -> result
  in
  let m =
    match tag, result with
    | Reconnect generation, Ok _ when generation = m.generation ->
      clear_not_connected m
    | _ -> m
  in
  if not (loads tag)
  then reply_to m tag result
  else (
    match m.dialog with
    | Some (Loading _) ->
      let m, cmds = reply_to { m with dialog = None } tag result in
      (* A toast instead, or an error: back to the editor. *)
      m, if Option.is_none m.dialog then cmds @ [ focus_editor ] else cmds
    (* Closed while it was loading. *)
    | _ -> m, [])
;;

let auth_event (m : Model.t) (e : Auth_event.t) =
  match e, m.dialog with
  | Done { provider; method_; account }, dialog ->
    let from_labs =
      m.return_to_settings
      && Settings_section.equal m.settings_section Labs
      &&
      match dialog with
      | Some (Login flow) ->
        String.equal flow.provider provider
        || String.equal flow.provider "custom"
      | _ -> false
    in
    let bind_chatgpt =
      from_labs
      && String.equal provider "openai-codex"
      && String.equal method_ "oauth"
      && (match dialog with
          | Some (Login { provider = "openai-codex"; _ }) -> true
          | _ -> false)
      && List.exists m.adapters.logins ~f:(fun l ->
        String.equal l.adapter "codex"
        && Option.is_none l.login
        && List.is_empty l.choices)
    in
    let custom =
      is_custom m.auth provider
      ||
      match dialog with
      | Some (Login { provider = "custom"; _ }) -> true
      | _ -> false
    in
    let m =
      match dialog with
      | Some (Login _) -> fst (close_dialog m)
      | _ -> m
    in
    let m, cmds =
      toast
        m
        (if custom
         then
           sprintf
             "Saved %s: /model lists its models as %s/<id>"
             provider
             provider
         else sprintf "Logged in to %s (%s)" provider method_)
    in
    let m, login =
      match account with
      | Some id when bind_chatgpt ->
        set_adapter_login m ~adapter:"codex" id
      | _ -> m, []
    in
    let m, refresh =
      if from_labs
      then fetch_logins_usage m
      else m, [ rpc "auth_status" [] ~tag:(Auth_status Refresh) ]
    in
    m, cmds @ login @ refresh @ [ rpc "list_models" [] ~tag:Models ]
  | Logged_out { provider; account = _ }, dialog ->
    let m =
      match dialog with
      | Some (Login { purpose = Logout; _ }) ->
        { m with dialog = None; return_to_settings = false }
      | _ -> m
    in
    let m, cmds = toast m (sprintf "Logged out of %s" provider) in
    ( m
    , cmds
      @ [ rpc "auth_status" [] ~tag:(Auth_status Refresh)
        ; rpc "list_models" [] ~tag:Models
        ] )
  | Forge_done { host; user; method_ }, dialog ->
    let m, close =
      match dialog with
      | Some (Login _) -> close_dialog m
      | _ -> m, []
    in
    let m, cmds =
      toast
        m
        (sprintf
           "Signed in to %s%s (%s)"
           host
           (Option.value_map user ~default:"" ~f:(fun u -> " as " ^ u))
           method_)
    in
    m, close @ cmds @ [ call Forge_status ~tag:(Forge Status) ]
  | Forge_logged_out host, _ ->
    let m =
      with_forges m ~f:(fun f ->
        { f with signing_out = Set.remove f.signing_out host })
    in
    let m, cmds =
      toast m ~replaces:[ "Signing out of " ] (sprintf "Signed out of %s" host)
    in
    m, cmds @ [ call Forge_status ~tag:(Forge Status) ]
  | Prompt { prompt = Secret _ | Text _ | Manual_code _; _ }, Some (Login flow)
    ->
    ( { m with dialog = Some (Login (Login_flow.apply flow e)) }
    , [ Command.Focus "dialog-input" ] )
  | _, Some (Login flow) ->
    { m with dialog = Some (Login (Login_flow.apply flow e)) }, []
  | Failed { provider; _ }, _
    when Option.equal String.equal m.cancelled_login (Some provider) ->
    { m with cancelled_login = None }, []
  | Failed { provider; error = e }, _ ->
    error m (sprintf "Login to %s failed: %s. /login tries again." provider e)
  | (Auth_url _ | Prompt _), _ ->
    open_dialog m (Login (Login_flow.apply (Login_flow.start "") e))
  | (Prompt_cancelled _ | Progress _), _ -> m, []
;;

(* A message the user sent a subagent ([steer_agent]), as its transcript has
   it: the note in front says so. *)
let user_steer (u : Message.User.t) =
  Option.bind u.origin ~f:(fun (o : Origin.t) ->
    List.find o.notes ~f:(fun n ->
      match n.kind with
      | Other "steer" -> String.is_prefix n.title ~prefix:"You"
      | _ -> false))
;;

let acknowledge_deliveries m delivered =
  List.fold delivered ~init:(m, []) ~f:(fun (m, cmds) (q : Queued.Message.t) ->
    match q.kind with
    | Steer -> m, cmds
    | Follow_up ->
      let m, more =
        toast
          m
          (sprintf
             "Follow-up delivered: %s"
             (clamp (Queued.Message.one_line q)))
      in
      m, cmds @ more)
;;

let main_event (m : Model.t) (event : Event.t) =
  match event with
  | State state when superseded m state -> m, []
  | State state -> set_state m state
  | Notice text -> toast m text
  | Masked { masked; tokens_saved } ->
    toast m (Event.masked_notice ~masked ~tokens_saved)
  | Queue_update { steer; follow_up; interrupt_id } ->
    let queue, delivered =
      Queued.update m.queue ~steer ~follow_up ~interrupt_id
    in
    acknowledge_deliveries { m with queue } delivered
  | Agent_queues agent_queues -> { m with agent_queues }, []
  | Subagent { agent_id; event = Message_start (User user); _ } ->
    (match user_steer user with
     | Some (note : Origin.Note.t)
       when String.is_substring note.title ~substring:"follow-up" ->
       toast
         m
         (sprintf
            "Follow-up delivered to %s: %s"
            agent_id
            (clamp
               (String.tr
                  ~target:'\n'
                  ~replacement:' '
                  (Message.User.body user))))
     | Some _ | None -> m, [])
  | Agent_end _ -> { m with queue = Queued.forget_delivering m.queue }, []
  | Message_start (User user) ->
    let queue, delivered =
      Queued.delivered m.queue ~text:(Injected_note.typed user)
    in
    acknowledge_deliveries { m with queue } (Option.to_list delivered)
  | Tool_confirm c -> add_waiting m ~confirms:[ c ] ~questions:[]
  | Tool_confirm_done { call_id; agent_id } ->
    if
      List.exists m.confirms ~f:(fun c ->
        String.equal c.call_id call_id
        && Option.equal String.equal c.agent_id agent_id)
    then (
      let m, cmds = remove_confirm m ~call_id ~agent_id in
      let m, toast_cmds = toast m "Confirmation answered elsewhere" in
      m, cmds @ toast_cmds)
    else m, []
  | Ask_user ask -> add_waiting m ~confirms:[] ~questions:[ ask ]
  | Ask_user_done { call_id; timed_out } ->
    if List.exists m.questions ~f:(fun q -> String.equal q.call_id call_id)
    then (
      let m, cmds = remove_question m call_id in
      (* On a timeout the backend's notice says so. *)
      if timed_out
      then m, cmds
      else (
        let m, toast_cmds =
          toast m "Question answered elsewhere, or the run stopped"
        in
        m, cmds @ toast_cmds))
    else m, []
  | Tool_end { call; _ } ->
    (* An older backend's way to say a confirmation is no longer waited for. *)
    remove_confirm m ~call_id:call.id ~agent_id:None
  | Accounts_changed -> m, [ rpc "auth_status" [] ~tag:(Auth_status Refresh) ]
  | Sessions_changed None -> m, [ rpc "list_sessions" [] ~tag:Sessions ]
  | Sessions_changed (Some change) ->
    ( sessions_listed
        { m with sessions_changes = m.sessions_changes + 1 }
        (Session_summary.Change.apply change m.sessions)
    , [] )
  | Temporary_ended { messages; kept; _ } ->
    let m, deleted =
      if messages > 0 then toast m "Temporary session deleted" else m, []
    in
    let m, kept =
      List.fold kept ~init:(m, []) ~f:(fun (m, cmds) (path, why) ->
        let text =
          if String.is_substring why ~substring:"uncommitted changes"
          then sprintf "Kept the worktree %s: it has uncommitted changes" path
          else sprintf "Couldn't delete %s: %s" path why
        in
        let m, more = toast m text in
        m, cmds @ more)
    in
    m, (Command.Remember_temporary None :: deleted) @ kept
  | Nix_gc_progress p -> { m with nix_gc = Nix_gc.progress m.nix_gc p }, []
  (* Saved, edited or forgotten here, elsewhere or by the model. *)
  | Custom_instructions_changed ci ->
    { m with instructions = Instruction_notes.changed m.instructions ci }, []
  | Adapters_changed statuses ->
    { m with adapters = Adapters_page.changed m.adapters statuses }, []
  | Models_changed ->
    let m, cmds =
      refresh_model_menu m { m with models = []; catalogue = Loading }
    in
    m, rpc "list_models" [] ~tag:Models :: cmds
  | Memory_changed memory ->
    { m with memory = Memory_notes.changed m.memory memory }, []
  | User_info_changed info ->
    { m with about_you = About_you.changed m.about_you info }, []
  | Mcp_auth_changed ->
    m, [ call (List_mcp { reconnect = false }) ~tag:(Mcp Auth_changed) ]
  | Mcp_settings_changed servers ->
    let m = { m with mcp = Mcp_page.changed m.mcp servers } in
    (* The host starts or stops them as it hears: ask it again, so a new
       server reads "checking", then its state, rather than "not running". *)
    (match m.dialog, m.settings_section with
     | Some Settings, Mcp ->
       ( { m with mcp = { m.mcp with host = None; host_error = None } }
       , [ call (List_mcp { reconnect = false }) ~tag:Mcp_host_listed ] )
     | _ -> m, [])
  (* Another of the user's frontends changed their preferences. *)
  | Prefs_changed _ when Option.is_some (acting_as m) -> m, []
  | Prefs_changed changes ->
    let m, cmds = refresh_model_menu m (apply_prefs m ~startup:false changes) in
    m, Command.Cache_prefs changes :: cmds
  (* Another client's /confirm, /scoped-models or defaults. *)
  | Config_changed config -> { m with config = Some config }, []
  | Review review -> with_review m (Code_review.set_review m.review review)
  | Auth e -> auth_event m e
  | Btw_delta { btw_id; delta } ->
    update_btw m btw_id ~f:(fun b -> Btw.append b delta), []
  | Generate_delta { gen_id; delta } ->
    (match Generate.delta m.generate ~id:gen_id delta with
     | generate, Some (target, text) ->
       ( set_field_texts { m with generate } target (streamed_texts target text)
       , [] )
     | generate, None -> { m with generate }, [])
  | _ -> m, []
;;

let event (m : Model.t) (e : Event.t) =
  let sid = session_id m in
  let pending =
    match e with
    | Message_start (User u) ->
      In_flight.confirm_user_message
        m.pending
        ~session_id:sid
        ~client_message_id:u.client_message_id
        ~text:u.text
        ~has_images:(not (List.is_empty u.images))
    | Agent_end _ -> In_flight.clear_confirmed m.pending ~session_id:sid
    | _ -> m.pending
  in
  let chat = Chat.apply m.chat e in
  let chat, ask_resync =
    if Chat.wants_resync chat
    then Chat.resync_asked chat, [ rpc "resync" [] ~tag:Ignore ]
    else chat, []
  in
  let m =
    { m with
      chat
    ; transcript_events =
        (if Chat.same_transcript m.chat chat
         then m.transcript_events
         else m.transcript_events + 1)
    ; agents = Agents.record m.agents ~now:(now_of m) e
    ; pending
    ; paging =
        (match e with
         (* The session starts at the summary now: nothing older to load. *)
         | Compacted _ -> Paging.all
         | _ -> m.paging)
    ; jump =
        (match e with
         | Compacted _ -> Jump.empty
         | _ -> m.jump)
    }
  in
  let m, resync =
    match e, m.state with
    | Agent_end _, Some state when m.pending.resync_at_end ->
      ( { m with pending = { m.pending with resync_at_end = false } }
      , [ resync_rpc m state ] )
    | _ -> m, []
  in
  let m, cmds = main_event m e in
  let m, review =
    if touches_files e
    then (
      let m, review =
        with_review
          m
          (Code_review.changed
             m.review
             ~watching:(m.files.open_ || m.code.open_))
      in
      let m, code = with_code m (Code_editor.changed m.code) in
      m, review @ code)
    else m, []
  in
  ( m
  , ask_resync
    @ resync
    @ cmds
    @ review
    @ if Agents.starts_or_ends e then [ list_subagents ] else [] )
;;

(* [!cmd] runs a command and adds it and its output to the context, [!!cmd]
   only shows it, [!&cmd] starts a background job (also while running). *)
let shell (m : Model.t) text =
  let run ~prefix =
    String.strip (String.drop_prefix text (String.length prefix))
  in
  if String.is_prefix text ~prefix:"!&"
  then (
    match run ~prefix:"!&" with
    | "" -> error m "Type a command after !& to start it as a background job."
    | command ->
      ( m
      , [ rpc
            "shell"
            [ "command", str command; "background", Json.bool true ]
            ~tag:Job_started
        ] ))
  else if Model.running m
  then
    error
      m
      "Wait for the agent to finish (or Esc to stop it) before running \
       !commands; !&command starts a background job now."
  else (
    let add_to_context = not (String.is_prefix text ~prefix:"!!") in
    match run ~prefix:(if add_to_context then "!" else "!!") with
    | "" -> error m "Type a command after ! to run it."
    | command ->
      ( m
      , [ rpc
            "shell"
            [ "command", str command
            ; "add_to_context", Json.bool add_to_context
            ]
        ] ))
;;

(* [/skill:NAME args] is a prompt: the backend expands it. *)
let invokes_skill ({ name; _ } : Slash.Parsed.t) =
  match String.chop_prefix name ~prefix:"skill:" with
  | Some skill -> not (String.is_empty skill)
  | None -> false
;;

(* Ctrl+Z puts them back. *)
let set_pasted (m : Model.t) pasted =
  { m with
    pasted
  ; paste_undo =
      Some (Paste_undo.record ~before:m.pasted ~after:pasted ~draft:m.draft)
  }
;;

let undo_paste (m : Model.t) ~redo =
  match
    Option.bind m.paste_undo ~f:(fun u ->
      (if redo then Paste_undo.redo else Paste_undo.undo)
        u
        ~pasted:m.pasted
        ~draft:m.draft)
  with
  | Some (pasted, u) -> { m with pasted; paste_undo = Some u }, [ focus_editor ]
  | None -> m, []
;;

(* Long pastes are chips: the composer never holds them, so it stays quick. *)
let paste_text (m : Model.t) text =
  match Prigh_ui.Pasted_text.too_large text with
  | Some e -> error m e
  | None -> set_pasted m (m.pasted @ [ text ]), [ focus_editor ]
;;

let remove_pasted (m : Model.t) i =
  let m = set_pasted m (List.filteri m.pasted ~f:(fun j _ -> j <> i)) in
  match m.dialog with
  | Some (Pasted _) -> close_dialog m
  | _ -> m, [ focus_editor ]
;;

(* At the caret, as if pasted into the box. *)
let insert_pasted (m : Model.t) i =
  match List.nth m.pasted i with
  | None -> m, []
  | Some text ->
    let m, closed = remove_pasted m i in
    let cursor = Int.min m.cursor (String.length m.draft) in
    let draft =
      String.prefix m.draft cursor ^ text ^ String.drop_prefix m.draft cursor
    in
    let m, cmds = edit_at_caret m ~cursor:(cursor + String.length text) draft in
    m, closed @ cmds
;;

(* "No tool host connected", from the backend's reason. *)
let no_host_headline reason =
  String.capitalize
    (String.strip
       (Option.value_map (String.lsplit2 reason ~on:':') ~default:reason ~f:fst))
;;

(* Why a message cannot start a run: no tool host, keep the draft. *)
let no_host (m : Model.t) =
  match m.state with
  | Some s -> s.no_host
  | None -> None
;;

let send_draft (m : Model.t) ~follow_up =
  let text = String.strip m.draft in
  (* The errors were about what was sent before. *)
  let m = { m with toasts = List.filter m.toasts ~f:(fun t -> not t.error) } in
  let sent (m : Model.t) =
    let m = { m with landing = m.landing || fresh m } in
    if temporary m
    then { (set_draft m "") with completion = None }, []
    else (
      let history = History.add m.history text in
      let m = { (set_draft m "") with history; completion = None } in
      (* The backend's is the one that counts: once it has answered, ours
       waits for the next page load. *)
      ( m
      , (match m.prefs.remote, acting_as m with
         | Kept, None -> []
         | (Unknown | Local), _ | Kept, Some _ ->
           [ Command.Cache_prefs
               [ { key = Key.history
                 ; value =
                     Some
                       (`Array
                           (List.map (History.to_list history) ~f:(fun s ->
                              `String s)))
                 }
               ]
           ])
        @
        if saves_prefs m
        then
          [ rpc
              "push_pref"
              (Prefs.push_params
                 ~key:Key.history
                 (`String text)
                 ~max:Pref_sync.history_max)
              ~tag:Ignore
          ]
        else [] ))
  in
  let attached = not (List.is_empty m.files.attachments) in
  let pasted = not (List.is_empty m.pasted) in
  match Slash.parse text with
  | _
    when String.is_prefix text ~prefix:"!"
         && List.is_empty m.images
         && (not attached)
         && not pasted ->
    let m, save = sent m in
    let m, cmds = shell m text in
    m, save @ (Command.Scroll_to_bottom :: cmds)
  | Some parsed
    when List.is_empty m.images
         && (not attached)
         && (not pasted)
         && not (invokes_skill parsed) ->
    let first_toast = m.next_toast in
    let m, save = sent m in
    let m, cmds = run_command m parsed in
    (* A command refused without doing anything stays to be corrected. *)
    let refused =
      List.exists m.toasts ~f:(fun t -> t.error && t.id >= first_toast)
      && List.for_all cmds ~f:(function
        | Expire_toast _ -> true
        | _ -> false)
    in
    (if refused then set_draft m text else m), save @ cmds
  | _ when Option.is_some m.session_gone ->
    error
      m
      "This session is no longer on the backend: start a new one (/new) or \
       pick another in the sidebar. Your message stays here."
  | _ when not (Connection.equal m.connection Connected) ->
    error
      m
      "Not connected to the backend: your message stays here until it is back \
       (/retry-backend-connection tries now)."
  | _ when not (Recipient.equal (Model.recipient m) Recipient.Main) ->
    (match Model.recipient m with
     | Main -> m, []
     | Agent agent when attached || not (List.is_empty m.images) ->
       error
         m
         (sprintf
            "%s takes text only: remove the images and files, or Esc to send \
             them to the main agent."
            agent)
     | Agent _ when String.is_empty text && not pasted -> m, []
     | Agent agent when Option.is_some (Recipient.refusal m.agents agent) ->
       error m (Option.value_exn (Recipient.refusal m.agents agent))
     | Agent agent ->
       (* A subagent takes text only: the pasted texts go in it. *)
       let full = Prigh_ui.Pasted_text.inline ~text m.pasted in
       let m, save = sent { m with pasted = []; paste_undo = None } in
       let m, cmds = message_agent m ~agent ~text:full ~follow_up ~draft:full in
       m, save @ cmds)
  | _ when Option.is_some (no_host m) && not (Model.running m) ->
    error
      m
      (sprintf
         "%s: your message stays here. Connect a tool host and pick it (/host)."
         (no_host_headline (Option.value_exn (no_host m))))
  | _ when attached && Or_error.is_error (Files.prompt_attachments m.files) ->
    (match Files.prompt_attachments m.files with
     | Error e -> error m (Error.to_string_hum e)
     | Ok _ -> m, [])
  | _ ->
    if
      String.is_empty text
      && List.is_empty m.images
      && (not attached)
      && not pasted
    then m, []
    else (
      let kind : In_flight.Delivery.Kind.t =
        if follow_up
        then Follow_up
        else if Model.running m
        then Steer
        else Prompt
      in
      let m, save =
        if String.is_empty text
        then { m with completion = None }, []
        else sent m
      in
      let prompt =
        match kind with
        | Prompt -> true
        | Steer | Follow_up | Agent_steer _ -> false
      in
      let agents = if prompt then Agents.prompt_sent m.agents else m.agents in
      let sid = session_id m in
      let client_id =
        Option.value_map m.hello ~default:"web" ~f:(fun h -> h.client_id)
      in
      let pending, delivery_id =
        In_flight.next_id m.pending ~client_id ~now:m.now
      in
      let sent_with_id = supports_client_ids m in
      let delivery : In_flight.Delivery.t =
        { id = delivery_id
        ; session_id = sid
        ; kind
        ; text
        ; draft = text
        ; images = m.images
        ; attachments = m.files.attachments
        ; pasted = m.pasted
        ; sent_with_id
        ; seen = (if sent_with_id then 0 else user_messages_count m.chat text)
        ; status = Sending
        ; retried = false
        }
      in
      let pending = In_flight.add_delivery pending delivery in
      let rpc_cmd = send_delivery_rpc m delivery in
      ( { m with
          images = []
        ; pasted = []
        ; paste_undo = None
        ; agents
        ; pending
        ; files = Files.sent m.files
        }
      , save @ [ Command.Scroll_to_bottom; rpc_cmd ] ))
;;

(* The editor's chip goes with a prompt: its place in the text, the code as
   a pasted text. *)
let send (m : Model.t) ~follow_up =
  let text = String.strip m.draft in
  match m.code.chip with
  | Some chip
    when (not (String.is_empty text))
         && not
              (String.is_prefix text ~prefix:"/"
               || String.is_prefix text ~prefix:"!") ->
    let text, pasted = Code_editor.Chip.prompt chip text in
    send_draft
      { m with
        draft = text
      ; pasted = pasted @ m.pasted
      ; code = Code_editor.sent m.code
      }
      ~follow_up
  | Some _ | None -> send_draft m ~follow_up
;;

let accept_completion (m : Model.t) ~run =
  match Model.popup m with
  | None -> m, []
  (* Model keys complete word by word; Enter before another one is typed or
     picked sends the command as it is. *)
  | Some c
    when run
         && Completion.Source.equal (Completion.source c) (Argument Models)
         && String.is_empty (Completion.prefix c)
         && Completion.selected c = 0 -> send m ~follow_up:false
  | Some c when Completion.Source.equal (Completion.source c) Snippet ->
    (match
       Option.bind (Completion.selected_item c) ~f:(fun item ->
         Snippet.find (Option.value (snippets m) ~default:[]) item.id)
     with
     | Some snippet ->
       let draft, cursor = Completion.insert_snippet c ~text:m.draft snippet in
       edit_at_caret m ~cursor draft
     | None -> m, [])
  | Some c ->
    let draft, cursor = Completion.accept c ~text:m.draft in
    let runs =
      run
      &&
      match Completion.source c, Completion.selected_item c with
      | Command, Some item ->
        (* Optional free text (e.g. /compact's instructions) can be left out;
           an argument with completions is offered next. *)
        (match Slash.find ~superuser:(superuser m) item.id with
         | Some { args; argument = None; _ } ->
           String.is_empty args || String.is_prefix args ~prefix:"["
         (* [/review] alone is the common case: it runs at once. *)
         | Some { argument = Some Review; _ } -> true
         | Some { argument = Some _; _ } | None -> false)
      | Argument (Directory | Backend_directory | Path | Skill), _ -> false
      (* Their number comes next. *)
      | Argument Pr, Some { id = "view" | "checkout"; _ } -> false
      | Argument (Worktree | Review), _ when Completion.takes_more c -> false
      | Argument _, _ -> true
      | (Command | Path | Snippet), _ -> false
    in
    if runs
    then send (set_draft m (String.strip draft)) ~follow_up:false
    else edit_at_caret m ~cursor draft
;;

let message_gone =
  "That message is not in the model's context any more: /trim and /delete list \
   those that are."
;;

(* A message's menu's item: what its trim and delete do from /trim, /trim
   after and /delete. *)
let message_chosen (m : Model.t) n (item : Context_menu.Item.t) =
  match item, Model.message_menu m n with
  | _, None -> error m message_gone
  | Copy_message, Some msg ->
    ( m
    , [ Command.Copy
          { text = msg.text
          ; copied =
              (if msg.reply
               then "Copied the reply to the clipboard"
               else "Copied the message to the clipboard")
          }
      ] )
  | Select_text, Some _ -> m, [ Command.Select_message n ]
  | Trim_before, Some _ -> ask_trim m (Entry n)
  | Trim_after, Some _ -> ask_trim_after m n
  | Delete, Some _ -> ask_delete_message m n
  | ( ( Open
      | Open_window
      | Rename
      | Fork
      | New_worktree
      | Switch_back
      | Switch_here
      | New_session_here
      | Review
      | Files
      | Terminal
      | Create_pr
      | Copy_path
      | Copy_id
      | Archive
      | Unarchive
      | Pin
      | Unpin
      | Remove
      | Approve_files
      | Unapprove_files
      | Stage_files
      | Unstage_files
      | Commit_files
      | Select_files
      | Unselect_files
      | Copy_paths
      | Show_archived
      | Hide_archived
      | Delete_archived )
    , Some _ ) -> m, []
;;

(* A review files' menu's item, on the files it was opened on. *)
let review_files_chosen (m : Model.t) paths (item : Context_menu.Item.t) =
  let m, cmds =
    match item with
    | Approve_files -> review_update m (Approve_files { paths; approve = true })
    | Unapprove_files ->
      review_update m (Approve_files { paths; approve = false })
    | Stage_files -> git_action m (Stage paths)
    | Unstage_files -> git_action m (Unstage paths)
    | Commit_files -> git_action m (Compose paths)
    | Select_files | Unselect_files ->
      let select = Context_menu.Item.equal item Select_files in
      let marked =
        if select
        then List.fold paths ~init:m.review.marked ~f:Set.add
        else List.fold paths ~init:m.review.marked ~f:Set.remove
      in
      { m with review = { m.review with marked } }, []
    | Copy_paths ->
      let text = String.concat ~sep:"\n" paths in
      let copied =
        match paths with
        | [ path ] -> "Copied the path: " ^ path
        | _ -> sprintf "Copied %d paths" (List.length paths)
      in
      m, [ Command.Copy { text; copied } ]
    | Open
    | Open_window
    | Rename
    | Fork
    | New_worktree
    | Switch_back
    | Switch_here
    | New_session_here
    | Review
    | Files
    | Terminal
    | Create_pr
    | Copy_path
    | Copy_id
    | Archive
    | Unarchive
    | Pin
    | Unpin
    | Delete
    | Remove
    | Copy_message
    | Select_text
    | Trim_before
    | Trim_after
    | Show_archived
    | Hide_archived
    | Delete_archived -> m, []
  in
  m, cmds @ [ Command.Focus "review-page" ]
;;

(* A context menu's item: on the message, session or worktree it was opened
   on, switching to that session first when it is not the one on show. *)
let menu_chosen (m : Model.t) (menu : Context_menu.t) id =
  match
    ( menu.target
    , Option.bind (Context_menu.session menu) ~f:(find_session_by_path m)
    , Context_menu.Item.of_id id )
  with
  | _, _, None -> m, []
  | Archive, _, Some Show_archived -> { m with archived_open = true }, []
  | Archive, _, Some Hide_archived -> { m with archived_open = false }, []
  | Archive, _, Some Delete_archived -> ask_delete_archived m
  | Archive, _, Some _ -> m, []
  | Message n, _, Some item -> message_chosen m n item
  | Review_files paths, _, Some item -> review_files_chosen m paths item
  | (Session _ | Worktree _), None, _ ->
    error m "That session is gone: the sidebar lists the others."
  | (Session _ | Worktree _), Some s, Some item ->
    let worktree = Context_menu.worktree menu in
    let cwd =
      match m.state with
      | Some state when String.equal state.session_path s.path -> state.cwd
      | _ -> s.cwd
    in
    let dir = Option.value worktree ~default:cwd in
    let plan ?enter ?run ?notice () =
      run_plan m { switch = Some s.path; enter; run; notice }
    in
    let copy what text =
      m, [ Command.Copy { text; copied = sprintf "Copied %s: %s" what text } ]
    in
    (match item with
     | Open -> switch_session m s.path
     | Open_window -> m, [ Command.Open_window s.id ]
     | Rename -> plan ~run:"/name" ()
     | Fork -> plan ~run:"/fork" ()
     | New_worktree -> plan ~run:"/worktree new" ()
     | Switch_back -> plan ~run:"/worktree back" ()
     | Switch_here ->
       let label =
         List.find s.worktrees ~f:(fun w -> String.equal w.path dir)
         |> Option.value_map
              ~default:(Filename.basename dir)
              ~f:Session_worktree.label
       in
       plan
         ~enter:dir
         ~notice:(sprintf "Working in the worktree %s (%s)" label dir)
         ()
     | New_session_here -> new_session_in m dir
     | Review ->
       plan ~run:(Prigh_ui.Review_command.command ~target:(Dir worktree) ()) ()
     | Files -> plan ~run:("/files " ^ dir) ()
     | Terminal ->
       plan
         ~run:
           (Option.value_map worktree ~default:"/terminal" ~f:(fun w ->
              "/terminal " ^ w))
         ()
     | Create_pr -> plan ?enter:worktree ~run:"/pr new" ()
     | Copy_path -> copy "the path" dir
     | Copy_id -> copy "the session id" s.id
     | Archive -> set_archived m s ~archived:true
     | Unarchive -> set_archived m s ~archived:false
     | Pin -> set_pinned m s ~pinned:true
     | Unpin -> set_pinned m s ~pinned:false
     | Delete -> ask_delete m [ s.path ]
     | Remove -> ask_remove_session_worktree m dir
     | Copy_message
     | Select_text
     | Trim_before
     | Trim_after
     | Approve_files
     | Unapprove_files
     | Stage_files
     | Unstage_files
     | Commit_files
     | Select_files
     | Unselect_files
     | Copy_paths
     | Show_archived
     | Hide_archived
     | Delete_archived -> m, [])
;;

let picker_accepted (m : Model.t) ~kind (item : Picker.Item.t) =
  let m = { m with dialog = None } in
  let m, cmds =
    match (kind : Dialog.Picker_kind.t) with
    | Models -> apply_choice m item.id
    | Thinking -> set_thinking m item.id
    | Attach ->
      (match item.id with
       | "image" -> m, [ Command.Pick_images ]
       | _ -> with_files m (Files.update m.files (Pick Chat)))
    | Login ->
      (match String.chop_prefix item.id ~prefix:"forge ", item.id with
       | Some host, _ -> forge_account_login m host
       | None, "forge-host" -> forge_host_dialog m
       | None, _ ->
         (match String.lsplit2 item.id ~on:' ' with
          | Some (provider, method_) ->
            start_login m ~provider ~method_:(Some method_)
          | None -> start_login m ~provider:item.id ~method_:None))
    | Logout ->
      (match String.chop_prefix item.id ~prefix:"forge " with
       | Some host -> forge_logout m host
       | None -> logout m item.id)
    | Engines { switch } -> engine_chosen m ~switch item.id
    | Verbosity ->
      (match
         List.find Prigh_ui.Verbosity.all ~f:(fun v ->
           String.equal (Prigh_ui.Verbosity.name v) item.id)
       with
       | Some v -> set_verbosity m v
       | None -> m, [])
    | Confirm_tools ->
      (match Default_mode.of_string item.id with
       | Some mode -> set_default_mode m mode
       | None -> m, [])
    | Themes -> theme_named m item.id
    | Accents -> accent_named m item.id
    | Compaction_models ->
      let m, cmds =
        set_compaction
          m
          (Set_model (Option.some_if (not (String.equal item.id "off")) item.id))
      in
      if m.return_to_settings
      then
        ( { m with dialog = Some Settings; return_to_settings = false }
        , Command.Focus "dialog" :: cmds )
      else m, cmds
    | Generate_models ->
      let m, cmds =
        set_generate_model
          m
          (Set_model (Option.some_if (not (String.equal item.id "off")) item.id))
      in
      if m.return_to_settings
      then
        ( { m with dialog = Some Settings; return_to_settings = false }
        , Command.Focus "dialog" :: cmds )
      else m, cmds
    | Approval_models ->
      let m, cmds =
        set_approval_model
          m
          (Set_model (Option.some_if (not (String.equal item.id "off")) item.id))
      in
      if m.return_to_settings
      then
        ( { m with dialog = Some Settings; return_to_settings = false }
        , Command.Focus "dialog" :: cmds )
      else m, cmds
    | Naming_models ->
      let m, cmds =
        set_naming
          m
          (Set_model (Option.some_if (not (String.equal item.id "off")) item.id))
      in
      if m.return_to_settings
      then
        ( { m with dialog = Some Settings; return_to_settings = false }
        , Command.Focus "dialog" :: cmds )
      else m, cmds
    | Defaults which ->
      let m, cmds = default_picked m which item.id in
      if m.return_to_settings
      then
        ( { m with dialog = Some Settings; return_to_settings = false }
        , Command.Focus "dialog" :: cmds )
      else m, cmds
    | Modes -> mode_by_name m item.id
    | Rewind entries ->
      open_dialog
        m
        (Rewind_confirm
           { id = item.id
           ; text =
               Option.value
                 (Session_tree.user_text entries item.id)
                 ~default:item.label
           })
    | Tree -> m, [ rpc "rewind" [ "to", str item.id ] ~tag:Reload_messages ]
    | Hosts ->
      (match
         Option.bind m.state ~f:(fun s ->
           List.find s.hosts ~f:(fun h -> String.equal h.id item.id))
       with
       | Some host -> host_prompt m host
       | None ->
         error
           m
           (if item.dimmed
            then
              sprintf
                "%s is offline: pick another host, or run prigh tool-host \
                 -connect there to bring it back."
                item.label
            else sprintf "Tool host %s has gone: /host lists them." item.label))
    | Users -> act_as m item.id
    | Accounts -> account_chosen m item.id
    | Skills -> edit m ("/skill:" ^ item.id ^ " ")
    | Snippets ->
      (match Snippet.find (Option.value (snippets m) ~default:[]) item.id with
       | Some snippet -> insert_snippet m snippet
       | None ->
         error
           m
           (sprintf "Snippet %s has gone: /snippet lists the others." item.id))
    | Reminders ->
      (match Reminder.find (Option.value (reminders m) ~default:[]) item.id with
       | Some r ->
         toast
           m
           (sprintf
              "%s (%s): %s · /remind rm %s removes it"
              r.name
              (Reminder.Trigger.describe r.trigger)
              r.text
              r.name)
       | None ->
         error
           m
           (sprintf "Reminder %s has gone: /remind lists the others." item.id))
    | Mcp l -> mcp_chosen m l item.id
    | Jump ->
      (match Jump.Target.of_string item.id with
       | Some target -> jump_to m target
       | None -> m, [])
    | Trim points ->
      (match
         List.find points ~f:(fun (p : Trim.Point.t) ->
           String.equal p.before item.id)
       with
       | Some point -> trim_confirm m point
       | None -> m, [])
    | Delete_message points ->
      (match
         List.find points ~f:(fun (p : Message_point.t) ->
           String.equal p.message item.id)
       with
       | Some point -> delete_chosen m point
       | None -> m, [])
    | Trim_after points ->
      (match
         List.find points ~f:(fun (p : Message_point.t) ->
           String.equal p.message item.id)
       with
       | Some _ when Model.running m -> error m (running_error `Trim)
       | Some point -> trim_after_confirm m point
       | None -> m, [])
    | Worktrees listing ->
      (match
         List.find listing.worktrees ~f:(fun w -> String.equal w.path item.id)
       with
       | Some w -> open_worktree m w ~new_session:false
       | None -> m, [])
    | Adapter_logins adapter ->
      back_to_settings
        ~back:m.return_to_settings
        (set_adapter_login { m with dialog = None } ~adapter item.id)
    | Logins _ ->
      back_to_settings
        ~back:m.return_to_settings
        (match String.chop_suffix item.id ~suffix:" to " with
         | Some rename ->
           accounts_command
             m
             (String.chop_prefix_if_exists rename ~prefix:"/accounts ")
         | None when Logins.asks item.id ->
           login_label m ~title:item.label ~command:item.id
         | None ->
           (match Slash.parse item.id with
            | Some parsed -> run_command m parsed
            | None -> m, []))
    | Menu menu -> menu_chosen m menu item.id
  in
  let refocus =
    match kind with
    | Menu { target = Review_files _; _ } -> false
    (* A phone's keyboard would come up over what was long-pressed. *)
    | Menu _ when m.narrow -> false
    | _ when m.narrow && Option.is_some m.pending.session -> false
    | _ -> Option.is_none m.dialog
  in
  m, (if refocus then [ focus_editor ] else []) @ cmds
;;

let picker_accept (m : Model.t) ~kind (item : Picker.Item.t) =
  match (kind : Dialog.Picker_kind.t) with
  (* Disabled: the menu stays, saying why. *)
  | Menu _ when item.dimmed -> m, []
  | _ -> picker_accepted m ~kind item
;;

let with_picker (m : Model.t) ~f =
  match m.dialog with
  | Some (Picker { kind; picker }) ->
    { m with dialog = Some (Picker { kind; picker = f picker }) }, []
  | Some (Popover { chip; picker }) ->
    { m with dialog = Some (Popover { chip; picker = f picker }) }, []
  | Some (Scoped_models { picker; checked }) ->
    { m with dialog = Some (Scoped_models { picker = f picker; checked }) }, []
  | Some (Pulls l) ->
    { m with dialog = Some (Pulls { l with picker = f l.picker }) }, []
  | _ -> m, []
;;

(* The control centre (Ctrl+K): a setting opens what its own control opens
   (a chip's menu, a default's picker, the settings page); a menu becomes
   the control centre's own level, so that a choice there sets it just as
   the menu would. *)
let setting_opener (m : Model.t) (setting : Control_setting.t) =
  let model_picker f = with_config m ~f:(fun _ -> f m) in
  match setting with
  | Model -> open_chip m Model
  | Thinking -> open_thinking_picker m
  | Verbosity -> open_picker m (verbosity_picker m)
  | Host -> open_chip m Host
  | Mode -> mode_picker m
  | Context -> run_command m { name = "session"; rest = "" }
  | Default_model -> pick_default m Model
  | Default_thinking -> pick_default m Thinking
  | Default_mode -> pick_default m Mode
  | Default_host -> pick_default m Host
  | Fallback_models -> pick_default m Fallback
  | Theme -> open_picker m (theme_picker m)
  | Accent -> open_picker m (accent_picker m)
  | Summary_model -> model_picker compaction_models_picker
  | Drafting_model -> model_picker generate_models_picker
  | Approval_model -> model_picker approval_models_picker
  | Naming_model -> model_picker naming_models_picker
  | Corners
  | Font
  | Code_font
  | Default_directory
  | Budget
  | Archive_after
  | Notifications
  | Computer_stop_on_input
  | Computer_stop_keybind
  | Computer_monitor
  | Providers
  | Compact_at
  | Mask
  | Auto_resume
  | Memory
  | Memory_note_limit
  | Memory_total_limit
  | Memory_notes
  | About_you
  | Instructions_by_model
  | Instructions
  | Mcp
  | Git_hosts
  | Engines
  | Model_creator
  | Nix_store
  | Admin
  | Account ->
    (match Control_setting.page setting with
     | Some (section, _) -> open_settings ~section m
     | None -> m, [])
;;

(* The setting's values, when its control opens a menu of them. *)
let setting_options (m : Model.t) setting =
  let opened, cmds = setting_opener { m with dialog = None } setting in
  let options =
    match opened.dialog with
    | Some (Picker { kind; picker }) ->
      Some { Dialog.Control_options.setting; kind; picker }
    (* The model's menu is more than a list: the control centre lists them
       all. *)
    | Some (Popover { chip = Model; _ }) ->
      Some { setting; kind = Models; picker = models_picker opened }
    | Some (Popover { chip; picker }) ->
      Some { setting; kind = chip_kind chip; picker }
    | _ -> None
  in
  options, (opened, cmds)
;;

let session_value (m : Model.t) (setting : Control_setting.t) =
  match m.state with
  | None -> ""
  | Some state ->
    (match setting with
     | Model ->
       Session_engine.model_label
         state.engine
         ~model:(Llm.display_name state.model)
     | Thinking ->
       Option.value
         (Reasoning.chip_label state.model ~current:state.thinking)
         ~default:""
     | Verbosity -> Prigh_ui.Verbosity.name m.verbosity
     | Host ->
       (match Active_host.of_state state with
        | Connected { name; _ } -> name
        | Disconnected { name; _ } -> name ^ " (offline)"
        | Unset -> "none")
     | Mode -> Session_mode.label (Session_mode.of_state state)
     | Context ->
       let cost = Prigh_ui.Loop_status.cost state in
       if state.model.context_window <= 0
       then cost
       else
         sprintf
           "%.0f%% · %s"
           (100.
            *. Float.of_int state.context_tokens
            /. Float.of_int state.model.context_window)
           cost
     | _ -> "")
;;

let config_value (m : Model.t) (config : Config.t) (setting : Control_setting.t)
  =
  let model = Option.value_map ~f:(model_display m) in
  match setting with
  | Default_model -> Some (New_default.label m.presets m.models config)
  | Default_thinking ->
    let level =
      Option.value config.default_thinking ~default:New_default.builtin_thinking
    in
    let label, _ =
      New_default.thinking_choice
        m.models
        (Some config)
        (Thinking.normalize level)
    in
    Some label
  | Default_mode -> Some (Default_mode.summary config)
  | Default_host ->
    Some (Option.value config.default_host ~default:"where you are")
  | Default_directory ->
    Some (Option.value config.default_cwd ~default:"the host's")
  | Fallback_models ->
    Some
      (match config.fallback_models with
       | [] -> "none"
       | models ->
         String.concat ~sep:", " (List.map models ~f:(model_display m)))
  | Budget ->
    Some
      (Option.value_map
         config.max_budget_usd
         ~default:"none"
         ~f:(sprintf "$%.2f"))
  | Notifications -> Some config.notify
  | Summary_model ->
    Some (model config.compaction_model ~default:"the conversation's")
  | Drafting_model ->
    Some (model config.generate_model ~default:"the session's")
  | Approval_model ->
    Some (model config.approval_model ~default:"the session's")
  | Naming_model -> Some (model config.naming_model ~default:"the drafting one")
  | Compact_at ->
    if config.compact_at_tokens > 0
    then Some (sprintf "%d tokens" config.compact_at_tokens)
    else Some "Off"
  | Memory_note_limit ->
    Some
      (sprintf
         "%d bytes"
         (Option.value
            config.memory_note_max_bytes
            ~default:Memory_limits.default_note_max_bytes))
  | Memory_total_limit ->
    Some
      (sprintf
         "%d notes"
         (Option.value
            config.memory_max_notes
            ~default:Memory_limits.default_max_notes))
  | Mask -> Some (if config.mask_observations then "on" else "off")
  | Auto_resume -> Some (if config.resume_on_limit_reset then "on" else "off")
  | Archive_after ->
    Some
      (if Float.(config.archive_after_days <= 0.)
       then "never"
       else sprintf "%g days" config.archive_after_days)
  | Computer_stop_on_input ->
    Some (if config.computer_stop_on_input then "on" else "off")
  | Computer_stop_keybind ->
    Some (Option.value config.computer_stop_keybind ~default:"off")
  | Computer_monitor ->
    Some (Option.value config.computer_monitor ~default:"auto")
  | _ -> None
;;

let setting_value (m : Model.t) (setting : Control_setting.t) =
  let value =
    match setting with
    | Theme -> Some (Theme.Name.to_string m.theme.name)
    | Accent -> Some (Theme.Accent.to_string m.theme.accent)
    | Corners -> Some (Theme.Radius.to_string m.theme.radius)
    | Font -> Some (Theme.Sans.to_string m.theme.sans)
    | Code_font -> Some (Theme.Mono.to_string m.theme.mono)
    | _ when Control_setting.session setting -> Some (session_value m setting)
    | _ -> Option.bind m.config ~f:(fun c -> config_value m c setting)
  in
  match value, Control_setting.page setting with
  | Some value, _ -> value
  | None, Some (section, _) -> "Settings › " ^ Settings_section.name section
  | None, None -> ""
;;

let control_settings (m : Model.t) =
  List.filter_map Control_setting.all ~f:(fun setting ->
    if
      (Control_setting.superuser_only setting && not (superuser m))
      || (Control_setting.composer_only setting && not (composer_engine m))
    then None
    else
      Some
        { Control_centre.Setting_entry.setting
        ; value = setting_value m setting
        ; values =
            (if Control_setting.direct setting
             then (
               match fst (setting_options m setting) with
               | Some o -> o.picker |> Picker.visible
               | None -> [])
             else [])
        })
;;

let describe_session (m : Model.t) (s : Session_summary.t) =
  let where =
    Tilde.of_path ?host_home:(Tilde.session_host_home m.state s) s.cwd
  in
  match
    m.now, Rel_time.parse (Option.value s.updated_at ~default:s.created_at)
  with
  | Some now, Some time -> sprintf "%s · %s" (Rel_time.ago ~now time) where
  | _ -> where
;;

let control_rows (m : Model.t) (root : Control_centre.t) =
  Control_centre.rows
    root
    ~settings:(control_settings m)
    ~sessions:m.sessions
    ?content:
      (Option.filter m.session_hits ~f:(fun h ->
         String.equal h.query (String.strip root.query)))
    ~current:(Option.map m.state ~f:(fun s -> s.session_path))
    ~describe:(describe_session m)
    ~commands:(Slash.all ~superuser:(superuser m))
    ()
;;

let control_query (m : Model.t) query =
  match m.dialog with
  | Some (Control { root; options = Some o }) ->
    ( { m with
        dialog =
          Some
            (Control
               { root
               ; options =
                   Some { o with picker = Picker.set_query o.picker query }
               })
      }
    , [] )
  | Some (Control { root; options = None }) ->
    let m =
      { m with
        dialog =
          Some
            (Control
               { root = Control_centre.set_query root query; options = None })
      }
    in
    (* Titles match at once; the messages, searched by the backend, once the
       typing pauses. *)
    let search = m.session_search + 1 in
    let m = { m with session_search = search } in
    if List.is_empty (Prigh_ui.Session_search.words query)
    then { m with session_hits = None }, []
    else m, [ Command.Search_sessions_later { search; after_ms = 150 } ]
  | _ -> m, []
;;

let control_move (m : Model.t) delta =
  match m.dialog with
  | Some (Control { root; options = Some o }) ->
    ( { m with
        dialog =
          Some
            (Control
               { root
               ; options = Some { o with picker = Picker.move o.picker delta }
               })
      }
    , [] )
  | Some (Control { root; options = None }) ->
    let count = List.length (control_rows m root) in
    ( { m with
        dialog =
          Some
            (Control
               { root = Control_centre.move root delta ~count; options = None })
      }
    , [] )
  | _ -> m, []
;;

let control_back (m : Model.t) =
  match m.dialog with
  | Some (Control { root; options = Some _ }) ->
    ( { m with dialog = Some (Control { root; options = None }) }
    , [ Command.Focus "control-input" ] )
  | _ -> m, []
;;

(* Done: the palette goes, and what the choice did says so itself (a
   toast, the chip). *)
let control_apply
      (m : Model.t)
      (options : Dialog.Control_options.t)
      (item : Picker.Item.t)
  =
  let m =
    { m with
      dialog = Some (Picker { kind = options.kind; picker = options.picker })
    }
  in
  picker_accept m ~kind:options.kind item
;;

let control_open_setting (m : Model.t) ~root setting =
  match setting_options m setting with
  | Some options, _ ->
    ( { m with dialog = Some (Control { root; options = Some options }) }
    , [ Command.Focus "control-input" ] )
  | None, (opened, cmds) -> opened, cmds
;;

let control_target (m : Model.t) ~root (target : Control_centre.Target.t) =
  match target with
  | Setting setting -> control_open_setting m ~root setting
  | Value { setting; id } ->
    (match setting_options m setting with
     | Some options, _ ->
       (match
          List.find (Picker.visible options.picker) ~f:(fun i ->
            String.equal i.id id)
        with
        | Some item -> control_apply m options item
        | None -> m, [])
     | None, _ -> m, [])
  | Session path ->
    let m, cmds = close_dialog m in
    let m, switch = switch_session m path in
    m, (if m.narrow then [] else cmds) @ switch
  | Command name ->
    let m, cmds = close_dialog m in
    (match Slash.find ~superuser:(superuser m) name with
     | Some { args; _ }
       when String.is_empty args || String.is_prefix args ~prefix:"[" ->
       let m, run = run_command m { name; rest = "" } in
       let cmds =
         if m.narrow && Option.is_some m.pending.session then [] else cmds
       in
       m, cmds @ run
     | Some _ | None ->
       let m = set_draft m ("/" ^ name ^ " ") in
       m, cmds @ [ focus_editor ])
;;

let control_accept ?index (m : Model.t) =
  match m.dialog with
  | Some (Control { options = Some o; _ }) ->
    let item =
      match index with
      | Some i -> List.nth (Picker.visible o.picker) i
      | None -> Picker.selected_item o.picker
    in
    (match item with
     | Some item -> control_apply m o item
     | None -> m, [])
  | Some (Control { root; options = None }) ->
    (match
       List.nth
         (control_rows m root)
         (Option.value index ~default:root.selected)
     with
     | Some row -> control_target m ~root row.target
     | None -> m, [])
  | _ -> m, []
;;

let toggle_scoped (m : Model.t) key =
  match m.dialog with
  | Some (Scoped_models { picker; checked }) ->
    let checked =
      if Set.mem checked key
      then Set.remove checked key
      else Set.add checked key
    in
    { m with dialog = Some (Scoped_models { picker; checked }) }, []
  | _ -> m, []
;;

let respond_login (m : Model.t) (flow : Login_flow.t) =
  match Login_flow.answer flow with
  | None -> m, []
  | Some (id, value) ->
    let respond = rpc "auth_respond" [ "id", str id; "value", str value ] in
    (match flow.purpose with
     | Login ->
       ( { m with dialog = Some (Login { flow with prompt = None; input = "" }) }
       , [ respond ] )
     (* Its one question answered, a logout ends with [Logged_out] or
        nothing (kept). *)
     | Logout ->
       let m, cmds = close_dialog m in
       m, cmds @ [ respond ])
;;

let settings_showing (m : Model.t) section =
  (not (m.narrow && m.settings_home))
  && Settings_section.equal m.settings_section section
;;

let dialog_accept (m : Model.t) =
  match m.dialog with
  | None -> m, []
  | Some (Control _) -> control_accept m
  | Some Temporary_menu -> keep_session m
  (* [update] has it *)
  | Some Leave_temporary -> m, []
  | Some (Picker { kind = Accents; picker })
    when Option.is_some (Theme.Accent.of_string (Picker.query picker)) ->
    accent_named { m with dialog = None } (Picker.query picker)
    |> fun (m, cmds) -> m, focus_editor :: cmds
  | Some (Picker { kind; picker }) ->
    (match Picker.selected_item picker with
     | Some item -> picker_accept m ~kind item
     | None -> m, [])
  | Some (Popover { chip = Model; picker })
    when Option.exists (Picker.selected_item picker) ~f:(fun i ->
           String.equal i.id more_id) ->
    with_model_menu m { m.model_menu with more = true }
  | Some (Popover { chip; picker }) ->
    (match Picker.selected_item picker with
     | Some item -> picker_accept m ~kind:(chip_kind chip) item
     | None -> m, [])
  | Some (Review_pick p) ->
    (match Review_picker.selected_item p with
     | Some item -> review_picked m item
     | None -> m, [])
  | Some (Filter _) -> open_filter m
  | Some (Rename name) ->
    let name = String.strip name in
    if String.is_empty name
    then error m "Type a name for the session (Esc keeps the current one)."
    else (
      let m, cmds = close_dialog m in
      ( m
      , cmds
        @ [ rpc "set_session_name" [ "name", str name ] ~tag:Refresh_sessions ]
      ))
  | Some (Delete target) ->
    let paths = List.map (Model.to_delete m target) ~f:(fun s -> s.path) in
    let switch_to = Model.moving_to m target in
    let m, cmds = close_dialog m in
    let request : Request.Method.t option =
      match target, paths with
      | Sessions _, [] -> None
      | Sessions _, paths -> Some (Delete_sessions { paths; switch_to })
      | Archived, _ -> Some (Delete_archived { switch_to })
    in
    (match request, switch_to with
     | None, _ -> m, cmds
     | Some request, None -> m, cmds @ [ call request ~tag:Sessions_deleted ]
     | Some request, Some switch_to ->
       let m, move = moving_for_deletion m switch_to in
       m, cmds @ (call request ~tag:(Moved_and_deleted switch_to) :: move))
  | Some (Login flow) ->
    (match flow.failed, flow.prompt with
     | None, Some _ -> respond_login m flow
     | Some _, _ -> close_dialog m
     | None, None -> m, [])
  | Some Settings
    when settings_showing m Memory && Option.is_some m.memory.draft ->
    save_memory m
  | Some Settings
    when settings_showing m Custom_instructions
         && Option.is_some m.instructions.draft -> save_instruction m
  | Some Settings when settings_showing m Mcp && Option.is_some m.mcp.removing
    -> mcp_remove m
  | Some Settings when settings_showing m Mcp && Option.is_some m.mcp.paste ->
    mcp_paste_save m
  | Some Settings when settings_showing m Mcp && Option.is_some m.mcp.draft ->
    mcp_save m
  | Some Settings
    when settings_showing m About_you && About_you.dirty m.about_you ->
    save_about_you m
  | Some Settings
    when settings_showing m Models
         && Option.is_some (Compact_at.draft m.compact_at) ->
    commit_compact_at m
  | Some Settings
    when settings_showing m Sessions
         && not (List.is_empty (Default_fields.drafted m.default_fields)) ->
    List.fold
      (Default_fields.drafted m.default_fields)
      ~init:(m, [])
      ~f:(fun (m, cmds) which ->
        let m, more = commit_default_field m which in
        m, cmds @ more)
  | Some Settings
    when settings_showing m Sessions
         && Option.is_some (Archive_after.draft m.archive_after) ->
    commit_archive_after m
  | Some Settings
    when settings_showing m Memory
         && Option.is_none m.memory.draft
         && not (List.is_empty (Memory_limits.drafted m.memory_limits)) ->
    List.fold
      (Memory_limits.drafted m.memory_limits)
      ~init:(m, [])
      ~f:(fun (m, cmds) field ->
        let m, more = commit_memory_limit m field in
        m, cmds @ more)
  | Some Settings
    when settings_showing m Tools
         && Option.is_some (Computer_keybind.draft m.computer_keybind) ->
    commit_computer_stop_keybind m
  | Some Settings
    when settings_showing m Tools && Option.is_some m.computer_monitor_draft ->
    commit_computer_monitor m
  | Some
      ( Help
      | Hotkeys
      | Settings
      | Auth _
      | Session _
      | Text _
      | Permissions _
      | Mcp_tools _
      | Mcp_sign_in _
      | Diff _ ) -> close_dialog m
  | Some (Pasted _ | Inspector _) -> close_dialog m
  | Some (Automations _) -> m, []
  | Some (Loading _) -> m, []
  | Some (Scoped_models { checked; _ }) ->
    let m, cmds = save_scoped m checked in
    m, focus_editor :: cmds
  | Some (Prompt prompt) -> submit_prompt m prompt
  | Some (Create_dir { busy = true; _ }) -> m, []
  | Some (Create_dir ({ target; path; _ } as d)) ->
    ( { m with dialog = Some (Create_dir { d with busy = true; error = None }) }
    , [ change_dir ~if_missing:Create ~target path ] )
  | Some (New_worktree d) -> create_worktree m d
  | Some (Remove_worktree _) -> remove_worktree m ~force:false
  | Some (Import_login_confirm { busy = true; _ }) -> m, []
  | Some (Import_login_confirm ({ import; _ } as d)) ->
    ( { m with
        dialog =
          Some (Import_login_confirm { d with busy = true; error = None })
      }
    , [ call
          (Import_adapter_login
             { adapter = import.adapter
             ; host = Some import.host
             ; confirm = true
             })
          ~tag:Adapter_imported
      ] )
  | Some (Nix_gc_confirm generations) ->
    let m, cmds = close_dialog m in
    let m, start = start_nix_gc m (Some generations) in
    m, cmds @ start
  | Some (Trim_confirm _) -> trim m
  | Some (Trim_after_confirm _) -> trim_after m
  | Some (Rewind_confirm { id; _ }) ->
    let m, cmds = close_dialog m in
    let m, toast_cmds = toast m "Rewound: later messages stay in /tree" in
    ( m
    , cmds @ toast_cmds @ [ rpc "rewind" [ "to", str id ] ~tag:Reload_messages ]
    )
  | Some (Pulls l) ->
    (match Pull_requests.selected l with
     | Some pr -> open_pr ~back:l m pr.number
     | None -> m, [])
  | Some (Pull _) -> close_dialog m
  | Some (Pr_create { busy = true; _ }) -> m, []
  | Some (Pr_create f) ->
    (match Pr_create.request f with
     | Error e ->
       { m with dialog = Some (Pr_create { f with error = Some e }) }, []
     | Ok request ->
       ( { m with
           dialog = Some (Pr_create { f with busy = true; error = None })
         }
       , [ call request ~tag:(Forge Created) ] ))
  | Some (Pr_checked_out { checkout; _ }) ->
    let m, cmds = close_dialog m in
    m, cmds @ [ call (Enter_worktree checkout.path) ~tag:(Dir_changed Cwd) ]
  | Some (Forge_host { input; _ }) ->
    (match Forges.normalize_host input with
     | "" ->
       ( { m with
           dialog =
             Some
               (Forge_host
                  { input
                  ; error =
                      Some "Type the host, e.g. codeberg.org (Esc cancels)."
                  })
         }
       , [] )
     | host ->
       let back = m.return_to_settings in
       let m, cmds =
         forge_login
           m
           ~host
           ~kind:(Some "forgejo")
           ~method_:None
           ~again:("forgejo " ^ host)
       in
       { m with return_to_settings = back }, cmds)
  | Some (Login_label ({ command; input; _ } as l)) ->
    (match String.strip input with
     | "" ->
       ( { m with
           dialog =
             Some
               (Login_label
                  { l with
                    error = Some "Type a label, e.g. Work (Esc cancels)."
                  })
         }
       , [] )
     | label ->
       let back = m.return_to_settings in
       let m = { m with dialog = None; return_to_settings = false } in
       (match Slash.parse (command ^ label) with
        | Some parsed -> back_to_settings ~back (run_command m parsed)
        | None -> m, []))
  | Some (Annotate a) ->
    if a.strokes > 0 then m, [ Command.Annotate_export ] else m, []
;;

(* Following new output again): the jump button, or sending something. *)
let to_bottom (m : Model.t) =
  { m with scrolled_up = false }, [ Command.Scroll_to_bottom ]
;;

(* Sending something goes back to the end of the chat. *)
let sent_to_bottom ((m : Model.t), cmds) =
  if List.mem cmds Command.Scroll_to_bottom ~equal:Command.equal
  then { m with scrolled_up = false }, cmds
  else m, cmds
;;

let update_connected (m : Model.t) (action : Action.t) =
  match action with
  | Start -> m, start_commands m
  | Hello hello ->
    ( { m with
        hello = Some hello
      ; backups = None
      ; backing_up = false
      ; nix_gc = Nix_gc.empty
      }
    , [] )
  | Saved_login -> { m with saved_login = true }, []
  (* What another session does is not this one's. *)
  | Event e
    when Option.is_some m.session_gone
         &&
         match e with
         | Sessions_changed _ | Nix_gc_progress _ | Accounts_changed -> false
         | _ -> true -> m, []
  | Event e ->
    let m, cmds = event m e in
    let notifications, notification =
      Page_notify.on_event
        m.notifications
        e
        ~where:(Prigh_ui.Notify.where m.state)
    in
    ( { m with notifications }
    , cmds
      @ (if Page_notify.equal notifications m.notifications
         then []
         else [ Command.Set_title (Page_notify.title notifications) ])
      (* the system keeps them: a temporary session leaves none *)
      @ Option.value_map
          (Option.filter notification ~f:(fun _ -> not (temporary m)))
          ~default:[]
          ~f:(fun n -> [ Command.Notify n ]) )
  | Page_hidden hidden ->
    let notifications = Page_notify.set_hidden m.notifications hidden in
    let title =
      if notifications.unseen = m.notifications.unseen
      then []
      else [ Command.Set_title (Page_notify.title notifications) ]
    in
    let m = { m with notifications } in
    let m, reconnect = if hidden then m, [] else Rejoin.now m in
    m, title @ reconnect
  | Network true -> Rejoin.now m
  | Network false ->
    (match m.connection with
     | Connected -> m, [ Command.Drop_connection ]
     | Reconnecting _ -> m, [])
  | Restore_prefs { prefs; legacy } ->
    let m = apply_prefs m ~startup:true prefs in
    ( { m with
        prefs =
          { m.prefs with legacy = (if legacy then prefs else m.prefs.legacy) }
      }
    , [ Command.Apply_theme (Model.look m) ] )
  | Set_notification_permission permission ->
    ( { m with
        notifications =
          { m.notifications with
            permission = Page_notify.Permission.of_string permission
          }
      }
    , [] )
  | Notification_permission permission ->
    let permission = Page_notify.Permission.of_string permission in
    let m = { m with notifications = { m.notifications with permission } } in
    (match permission with
     | Granted | Default -> toast m (Page_notify.describe m.notifications)
     | Denied | Unsupported -> error m (Page_notify.describe m.notifications))
  | Copied text -> toast m text
  | Copy_failed { secure } ->
    error
      m
      (if secure
       then
         "Couldn't copy: the browser refused the clipboard; select the text \
          and copy it (Ctrl+C)"
       else
         "Couldn't copy: the browser blocks the clipboard on this http \
          address; use the backend's https address, or select the text and \
          copy it (Ctrl+C)")
  | Protocol_error e -> error m ("Protocol error: " ^ e)
  | Backend_closed ->
    (match m.connection with
     | Reconnecting _ -> m, []
     | Connected ->
       let generation = m.generation + 1 in
       (* Lost before the session came back: waiting longer each time, then
          stopping, rather than reconnecting at once over and over. *)
       let drops = Drops.lost m.drops in
       let attempt = drops.lost in
       (* Everything on show stays, also what the agent waits for: once back,
          [get_pending] says what still does. *)
       let m =
         { m with
           connection = Reconnecting { attempt; generation }
         ; generation
         ; drops
         ; chat = Chat.missed_output m.chat
         ; pending = In_flight.backend_closed m.pending
         }
       in
       if Drops.gave_up drops
       then m, []
       else
         ( m
         , [ Command.Reconnect
               { generation
               ; delay_ms = Connection.delay_ms ~attempt
               ; session = Option.map m.state ~f:(fun s -> s.session_id)
               }
           ] ))
  | Reply ((Resync _ as tag), result) ->
    reply { m with drops = Drops.resynced m.drops } tag result
  | Reply (tag, result) -> reply m tag result
  (* The ages in the sidebar; the list itself follows [sessions_changed]. *)
  | Tick now -> { m with now = Some now }, []
  | Set_utc_offset utc_offset -> { m with utc_offset }, []
  | Set_browser_time_zone zone -> { m with browser_time_zone = Some zone }, []
  | Set_desktop desktop -> { m with desktop }, []
  | Set_origin origin -> { m with origin = Some origin }, []
  | Set_browser_shell browser_shell -> { m with browser_shell }, []
  | Open_field_menu { field; anchor } ->
    (match Field_menu.decide ~browser_shell:m.browser_shell (Some field) with
     | Native | Suppress -> m, []
     | Open field ->
       ( { m with field_menu = Some (Field_menu.create field ~anchor) }
       , [ Command.Place_field_menu anchor ] ))
  | Field_menu_move delta ->
    ( { m with
        field_menu =
          Option.map m.field_menu ~f:(fun f -> Field_menu.move f delta)
      }
    , [] )
  | Field_menu_select item ->
    (match Option.bind m.field_menu ~f:(fun f -> Field_menu.select f item) with
     | None -> m, []
     | Some f -> { m with field_menu = Some f }, [])
  | Field_menu_choose item ->
    (match m.field_menu with
     | None -> m, []
     | Some f ->
       let item = Option.value item ~default:(Field_menu.selected f) in
       if Field_menu.enabled f item
       then { m with field_menu = None }, [ Command.Edit_field (Some item) ]
       else m, [])
  | Close_field_menu ->
    (match m.field_menu with
     | None -> m, []
     | Some _ -> { m with field_menu = None }, [ Command.Edit_field None ])
  | Quit_desktop -> quit_desktop m
  | Set_narrow narrow ->
    if Bool.equal narrow m.narrow
    then m, []
    else
      ( { m with
          narrow
        ; session_card = Session_card.dismiss m.session_card
        ; sidebar_open = not narrow
        ; review_drawer = false
        ; review = { m.review with narrow; display_open = false }
        }
      , [] )
  | Code_size by ->
    let code_size = Code_size.step m.code_size by in
    let m, cmds =
      toast
        { m with code_size }
        ~replaces:[ "Code size: " ]
        (sprintf "Code size: %s (+ and - change it)" (Code_size.name code_size))
    in
    ( m
    , save_pref m Key.code_size (Some (`String (Code_size.name code_size)))
      @ cmds )
  | Set_draft draft -> edit { m with paste_undo = None } draft
  | Edit { text; cursor } ->
    let m =
      if String.equal text m.draft then m else { m with paste_undo = None }
    in
    edit m ~cursor text
  | Send -> sent_to_bottom (send m ~follow_up:false)
  | Send_follow_up -> sent_to_bottom (send m ~follow_up:true)
  | Retry_delivery id ->
    (match In_flight.find_delivery m.pending id with
     | None -> m, []
     | Some d ->
       if not (String.equal d.session_id (session_id m))
       then m, []
       else if Option.is_some m.session_gone
       then
         error
           m
           "This session is no longer available: edit or dismiss the message \
            instead."
       else if not (Connection.equal m.connection Connected)
       then
         toast
           m
           ~error:true
           "Not connected to the backend: your message stays here until it is \
            back"
       else (
         let pending =
           In_flight.mark_retrying
             m.pending
             id
             ~sent_with_id:(supports_client_ids m)
         in
         let d =
           Option.value (In_flight.find_delivery pending id) ~default:d
         in
         { m with pending }, [ send_delivery_rpc m d ]))
  | Edit_delivery id ->
    (match In_flight.find_delivery m.pending id with
     | None -> m, []
     | Some d ->
       if not (String.equal d.session_id (session_id m))
       then m, []
       else if not (Recipient.equal (delivery_recipient d) (Model.recipient m))
       then
         toast
           m
           ~error:true
           "Switch back to that message's recipient before editing it."
       else if not (composer_empty m)
       then
         toast
           m
           ~error:true
           "Clear or send your current draft before editing this message."
       else (
         let m =
           restore_delivery_to_editor
             { m with pending = In_flight.remove_delivery m.pending id }
             d
         in
         m, [ focus_editor ]))
  | Dismiss_delivery id ->
    { m with pending = In_flight.remove_delivery m.pending id }, []
  | Abort -> m, [ rpc "abort" [] ~tag:Restored ]
  | History_older ->
    (match History.older m.history ~draft:m.draft with
     | None -> m, []
     | Some (history, text) -> edit { m with history } ~cursor:0 text)
  | History_newer ->
    (match History.newer m.history with
     | None -> m, []
     | Some (history, text) -> edit { m with history } text)
  | Complete_move delta ->
    ( { m with
        completion =
          Option.map m.completion ~f:(fun c -> Completion.move c delta)
      }
    , [] )
  | Complete_accept { run } -> accept_completion m ~run
  | Complete_choose i ->
    (match m.completion with
     | None -> m, []
     | Some c ->
       let c = Completion.move c (i - Completion.selected c) in
       accept_completion { m with completion = Some c } ~run:true)
  | Complete_close -> { m with completion = None }, []
  | New_session -> new_session m
  | Set_temporary on -> set_temporary m on
  | New_temporary when fresh m -> set_temporary m (not (temporary_shown m))
  | New_temporary -> new_temporary_session m ~temporary:true
  | Temporary_menu ->
    if temporary m then open_dialog m Temporary_menu else m, []
  | Keep_session -> keep_session m
  | Delete_temporary ->
    new_temporary_session { m with dialog = None } ~temporary:false
  (* [update] has them *)
  | Leave_keep | Leave_delete -> m, []
  | Switch_session path ->
    switch_session
      { m with session_card = Session_card.apply m.session_card (Sheet false) }
      path
  | Open_session_window id -> m, [ Command.Open_window id ]
  | Follow_session_link { id; new_window } ->
    follow_session_link m ~id ~new_window
  | Ask_delete path ->
    if Set.mem m.marks.marked path
    then
      ask_delete
        m
        (List.map (Session_marks.marked m.marks m.sessions) ~f:(fun s -> s.path))
    else ask_delete m [ path ]
  | Select_sessions on ->
    ( { m with
        marks = (if on then Session_marks.start else Session_marks.empty)
      }
    , [] )
  | Mark_session { path; range } ->
    (* Starting with a range: from the session on show. *)
    let marks =
      if m.marks.selecting
      then m.marks
      else
        { Session_marks.start with
          anchor = Option.map m.state ~f:(fun st -> st.session_path)
        }
    in
    ( { m with
        marks = Session_marks.click marks ~path ~range ~order:(session_order m)
      }
    , [] )
  | Archive_marked archived ->
    let marked = Session_marks.marked m.marks m.sessions in
    let m, cmds =
      List.fold marked ~init:(m, []) ~f:(fun (m, cmds) s ->
        if Bool.equal s.archived archived
        then m, cmds
        else (
          let m, more = set_archived m s ~archived in
          m, cmds @ more))
    in
    { m with marks = Session_marks.empty }, cmds
  | Delete_marked ->
    ask_delete
      m
      (List.map (Session_marks.marked m.marks m.sessions) ~f:(fun s -> s.path))
  | Ask_delete_archived -> ask_delete_archived m
  | Set_archived { path; archived } ->
    (match find_session_by_path m path with
     | Some s -> set_archived m s ~archived
     | None -> m, [])
  | Set_pinned { path; pinned } ->
    (match find_session_by_path m path with
     | Some s -> set_pinned m s ~pinned
     | None -> m, [])
  | Search_sessions search ->
    (match m.dialog with
     | Some (Control { root; options = _ }) when search = m.session_search ->
       ( m
       , [ rpc
             "search_sessions"
             (Session_hits.params ~query:(String.strip root.query) ~limit:50)
             ~tag:(Session_hits search)
         ] )
     | _ -> m, [])
  | Toggle_archived -> { m with archived_open = not m.archived_open }, []
  | Open_control -> open_control m
  | Control_query query -> control_query m query
  | Control_back -> control_back m
  | Control_choose index -> control_accept m ~index
  | Session_nav { from; by } -> session_nav m ~from ~by
  | Leave_sidebar ->
    ( { m with
        sidebar_open = m.sidebar_open && not m.narrow
      ; review_drawer = false
      }
    , session_focus m )
  | Set_model key -> set_model m key
  | Set_thinking level ->
    (* On a restored session several forks can name the same model. Keep
       the preset we showed even if this level matches a different fork. *)
    let active_preset = Option.map (current_preset m) ~f:(fun p -> p.id) in
    hub_keeps_focus m (set_thinking { m with active_preset } level)
  | Set_mode mode -> hub_keeps_focus m (set_mode m mode)
  | Open_chip chip -> open_chip m chip
  | Open_filter -> open_filter m
  | Filter_press row -> filter_press m row
  | Chip_step delta -> step_chip m delta
  | Model_menu_tab tab ->
    hub_keeps_focus
      m
      (with_model_menu m ~query:"" (Model_menu.set_tab m.model_menu tab))
  | Model_menu_step delta ->
    with_model_menu m (Model_menu.step m.model_menu (offered_models m) delta)
  | Model_menu_more ->
    hub_keeps_focus m (with_model_menu m { m.model_menu with more = true })
  | Model_menu_access ->
    ( { m with
        model_menu =
          { m.model_menu with access_open = not m.model_menu.access_open }
      }
    , [] )
  | Open_presets -> open_presets m
  | Edit_preset editor ->
    let focus =
      if
        m.narrow
        || Option.exists m.model_menu.editor ~f:(fun old ->
          Bool.equal old.catalogue editor.catalogue)
      then []
      else
        [ Command.Focus
            (if editor.catalogue then "preset-search" else "preset-name")
        ]
    in
    { m with model_menu = { m.model_menu with editor = Some editor } }, focus
  | Use_preset id
    when Option.exists (Preset_editor.find m.presets id) ~f:(fun p ->
           Option.is_some
             (preset_problem m p.model (Preset_editor.model m.models p.model)))
    -> m, []
  | Use_preset id ->
    let m, close = close_dialog m in
    let m, apply = apply_choice m id in
    m, close @ apply
  | Save_preset draft
    when Preset_editor.builtin draft
         || Option.is_some
              (preset_problem
                 m
                 draft.model
                 (Preset_editor.model m.models draft.model)) -> m, []
  | Save_preset draft ->
    let presets, p = Preset_editor.save m.presets draft in
    let previous_presets =
      match Option.bind m.model_menu.editor ~f:(fun t -> t.replacing) with
      | None -> m.previous_presets
      | Some id
        when Option.is_none (Preset_editor.find Preset_editor.shipped id) ->
        id :: m.previous_presets
      | Some _ -> m.previous_presets
    in
    let m, save = store_presets { m with previous_presets } presets in
    let m, close = close_dialog m in
    let m, apply = apply_choice m p.id in
    m, save @ close @ apply
  | Remove_preset id
    when Option.is_some (Preset_editor.find Preset_editor.shipped id) -> m, []
  | Remove_preset id ->
    let m =
      { m with
        previous_presets =
          List.filter m.previous_presets ~f:(Fn.non (String.equal id))
      }
    in
    let presets =
      List.filter m.presets ~f:(fun p -> not (String.equal p.id id))
    in
    let saved, cmds = store_presets m presets in
    if settings_showing m Model_creator
    then
      ( { saved with
          model_menu =
            { saved.model_menu with
              editor = Some (Preset_editor.create (List.hd presets))
            }
        }
      , cmds )
    else hub_keeps_focus m (saved, cmds)
  | Model_menu_engine_picker -> model_menu_engine_picker m
  | Model_menu_nth n -> model_menu_nth m n
  | Toggle_favourite key ->
    let key =
      match key, m.dialog with
      | Some key, _ -> Some key
      | None, Some (Popover { chip = Model; picker }) ->
        Option.map (Picker.selected_item picker) ~f:(fun i -> i.id)
        |> Option.filter ~f:(Fn.non (String.equal more_id))
      | None, _ -> None
    in
    (match key with
     | Some key -> hub_keeps_focus m (toggle_favourite m key)
     | None -> m, [])
  | Open_snippets cursor -> open_snippets m ~cursor
  | Open_help -> open_dialog m Help
  | Open_settings -> open_settings m
  | Backup_now ->
    if superuser m && not m.backing_up
    then { m with backing_up = true }, [ call Backup_now ~tag:Backup_finished ]
    else m, []
  | Backup_save { enabled; time } ->
    if superuser m
    then
      ( { m with backups = None }
      , [ call
            (Set_backup_schedule { enabled; time })
            ~tag:(Backups_loaded { saved = true })
        ] )
    else m, []
  | Usage_refresh -> fetch_logins_usage m
  | Adapters_refresh -> fetch_adapters ~refresh:true m
  | Copy_text { text; copied } -> m, [ Command.Copy { text; copied } ]
  | Settings_section section ->
    (match m.dialog with
     | Some Settings ->
       let m = { m with settings_section = section; settings_home = false } in
       fetch_section m section
     | _ -> open_settings ~section m)
  | Settings_home -> { m with settings_home = true }, []
  | Settings_move move ->
    let section =
      Settings_section.move
        ~composer:(composer_engine m)
        m.settings_section
        move
        ~superuser:(superuser m)
    in
    let m, cmds =
      if Settings_section.equal m.settings_section section
      then m, []
      else fetch_section { m with settings_section = section } section
    in
    m, Command.Focus (Settings_section.tab_id section) :: cmds
  | Compact_at_input text ->
    { m with compact_at = Compact_at.input m.compact_at text }, []
  | Compact_at_commit -> commit_compact_at m
  | Archive_after_input text ->
    { m with archive_after = Archive_after.input m.archive_after text }, []
  | Archive_after_commit -> commit_archive_after m
  | Set_computer_stop_on_input on -> set_computer_stop_on_input m on
  | Computer_stop_keybind_input text ->
    ( { m with
        computer_keybind = Computer_keybind.input m.computer_keybind text
      }
    , [] )
  | Computer_stop_keybind_commit -> commit_computer_stop_keybind m
  | Computer_stop_keybind_reset ->
    set_computer_stop_keybind m Config.default.computer_stop_keybind
  | Computer_monitor_input text ->
    { m with computer_monitor_draft = Some text }, []
  | Computer_monitor_commit -> commit_computer_monitor m
  | Set_computer_monitor monitor -> set_computer_monitor m monitor
  | Set_default change -> set_default m change
  | Pick_default which -> pick_default m which
  | Default_field_input (which, text) ->
    ( { m with
        default_fields = Default_fields.input m.default_fields which text
      }
    , [] )
  | Default_field_commit which -> commit_default_field m which
  | Switch_number (key, on) -> switch_number m key on
  | Memory_limit_input (field, text) ->
    ( { m with memory_limits = Memory_limits.input m.memory_limits field text }
    , [] )
  | Memory_limit_commit field -> commit_memory_limit m field
  | Memory_limit_reset field -> set_memory_limit m field None
  | Memory_filter text ->
    { m with memory = Memory_notes.set_filter m.memory text }, []
  | Memory_edit id ->
    ( { m with memory = Memory_notes.edit m.memory id }
    , [ Command.Focus "memory-text" ] )
  | Memory_title text ->
    { m with memory = Memory_notes.set_title m.memory text }, []
  | Memory_text text ->
    { m with memory = Memory_notes.set_text m.memory text }, []
  | Memory_save -> save_memory m
  | Memory_cancel -> { m with memory = Memory_notes.cancel m.memory }, []
  | Memory_forget id ->
    ( { m with memory = Memory_notes.ask_forget m.memory id }
    , [ Command.Focus "memory-forget-yes" ] )
  | Memory_forget_confirm ->
    (match Memory_notes.forget m.memory with
     | memory, Some request ->
       { m with memory }, [ call request ~tag:Memory_forgot ]
     | memory, None -> { m with memory }, [])
  | Instruction_edit id ->
    ( { m with instructions = Instruction_notes.edit m.instructions id }
    , [ Command.Focus "instruction-text" ] )
  | Instruction_title text ->
    ( { m with instructions = Instruction_notes.set_title m.instructions text }
    , [] )
  | Instruction_text text ->
    { m with instructions = Instruction_notes.set_text m.instructions text }, []
  | Instruction_save -> save_instruction m
  | Instruction_cancel ->
    { m with instructions = Instruction_notes.cancel m.instructions }, []
  | Instruction_remove id ->
    ( { m with instructions = Instruction_notes.ask_remove m.instructions id }
    , [ Command.Focus "instruction-remove-yes" ] )
  | Instruction_remove_confirm ->
    (match Instruction_notes.remove m.instructions with
     | instructions, Some request ->
       { m with instructions }, [ call request ~tag:Instruction_removed ]
     | instructions, None -> { m with instructions }, [])
  | Instruction_remove_cancel ->
    { m with instructions = Instruction_notes.cancel_remove m.instructions }, []
  | Memory_forget_cancel ->
    { m with memory = Memory_notes.cancel_forget m.memory }, []
  | Mcp_edit name ->
    { m with mcp = Mcp_page.edit m.mcp name }, [ Command.Focus "mcp-name" ]
  | Mcp_field field -> { m with mcp = Mcp_page.set m.mcp field }, []
  | Mcp_save -> mcp_save m
  | Mcp_cancel -> { m with mcp = Mcp_page.cancel m.mcp }, []
  | Mcp_paste ->
    ( { m with mcp = Mcp_page.open_paste m.mcp }
    , [ Command.Focus "mcp-paste-text" ] )
  | Mcp_remove name ->
    ( { m with mcp = Mcp_page.ask_remove m.mcp name }
    , [ Command.Focus "mcp-remove-yes" ] )
  | Mcp_paste_text text -> { m with mcp = Mcp_page.set_paste m.mcp text }, []
  | Mcp_paste_save -> mcp_paste_save m
  | Mcp_remove_confirm -> mcp_remove m
  | Mcp_remove_cancel -> { m with mcp = Mcp_page.cancel_remove m.mcp }, []
  | Mcp_toggle name ->
    let mcp, request = Mcp_page.toggle_enabled m.mcp name in
    ( { m with mcp }
    , Option.to_list
        (Option.map request ~f:(fun r -> call r ~tag:(Mcp_toggled name))) )
  | Mcp_show_tools name -> { m with mcp = Mcp_page.toggle_tools m.mcp name }, []
  | Mcp_reconnect ->
    ( { m with mcp = { m.mcp with host = None } }
    , [ call (List_mcp { reconnect = true }) ~tag:Mcp_host_listed ] )
  | Mcp_approve { source; server } ->
    ( { m with mcp = Mcp_page.set_busy m.mcp server true }
    , [ call (Mcp_approve { source; server }) ~tag:Mcp_host_listed ] )
  | Mcp_sign_in { source; server } ->
    mcp_sign_in ~dialog:false m ~source ~server
  | Mcp_sign_out { source; server } ->
    ( { m with mcp = Mcp_page.set_busy m.mcp server true }
    , [ call (Mcp_sign_out { source; server }) ~tag:Mcp_host_listed ] )
  | About_you_field (field, value) ->
    { m with about_you = About_you.set m.about_you field value }, []
  | About_you_save -> save_about_you m
  | About_you_revert ->
    ( { m with about_you = About_you.revert m.about_you }
    , [ Command.Focus "about-you-name" ] )
  | Open_rename -> open_rename m
  | Open_subagent_n n -> open_subagent_n m n
  | Clock now -> clock m now
  | Picker_query query ->
    (match m.dialog with
     | Some (Popover { chip = Model; _ }) ->
       with_model_menu m ~query m.model_menu
     | _ -> with_picker m ~f:(fun p -> Picker.set_query p query))
  | Picker_move delta -> with_picker m ~f:(fun p -> Picker.move p delta)
  | Picker_accept -> dialog_accept m
  | Picker_choose id ->
    (match m.dialog with
     | Some (Pulls l) ->
       (match Int.of_string_opt id with
        | Some number -> open_pr ~back:l m number
        | None -> m, [])
     | Some (Picker { kind; picker }) ->
       (match
          List.find (Picker.visible picker) ~f:(fun i -> String.equal i.id id)
        with
        | Some item -> picker_accept m ~kind item
        | None -> m, [])
     | Some (Popover { chip; picker }) ->
       (match
          List.find (Picker.visible picker) ~f:(fun i -> String.equal i.id id)
        with
        | Some item -> picker_accept m ~kind:(chip_kind chip) item
        | None -> m, [])
     | Some (Review_pick p) ->
       (match Review_picker.find p ~id with
        | Some item -> review_picked m item
        | None -> m, [])
     | _ -> m, [])
  | Dialog_input text ->
    (match m.dialog with
     | Some (Rename _) -> { m with dialog = Some (Rename text) }, []
     | Some (Login flow) ->
       { m with dialog = Some (Login { flow with input = text }) }, []
     | Some (Popover { chip = Model; _ }) ->
       with_model_menu m ~query:text m.model_menu
     | Some (Picker _ | Popover _ | Scoped_models _) ->
       with_picker m ~f:(fun p -> Picker.set_query p text)
     | Some (Prompt prompt) -> prompt_input m (Prompt.set_input prompt text)
     | Some (Forge_host _) ->
       { m with dialog = Some (Forge_host { input = text; error = None }) }, []
     | Some (Login_label l) ->
       ( { m with
           dialog = Some (Login_label { l with input = text; error = None })
         }
       , [] )
     | Some (Pulls _) -> with_picker m ~f:(fun p -> Picker.set_query p text)
     | Some (Review_pick p) ->
       ( { m with dialog = Some (Review_pick (Review_picker.set_query p text)) }
       , [] )
     | _ -> m, [])
  | Dialog_move delta ->
    (match m.dialog with
     | Some (Review_pick p) ->
       { m with dialog = Some (Review_pick (Review_picker.move p delta)) }, []
     | Some (Login flow) ->
       { m with dialog = Some (Login (Login_flow.move flow delta)) }, []
     | Some (Filter menu) ->
       { m with dialog = Some (Filter (Filter_menu.move menu delta)) }, []
     | Some (Picker _ | Popover _ | Scoped_models _ | Pulls _) ->
       with_picker m ~f:(fun p -> Picker.move p delta)
     | Some (Control _) -> control_move m delta
     | Some (Prompt prompt) ->
       { m with dialog = Some (Prompt (Prompt.move prompt delta)) }, []
     | _ -> m, [])
  | Dialog_accept -> dialog_accept m
  | Close_dialog ->
    (match m.dialog, m.generate.running with
     (* Esc stops a draft streaming into the dialog before closing it. *)
     | Some (Pr_create _), Some { target = Pr; _ }
     | Some (New_worktree _), Some { target = Worktree_branch; _ }
     | Some (Rename _), Some { target = Session_title; _ } -> stop_generate m
     (* Esc leaves the note being written, or the deletion asked about,
        before the page. *)
     | Some Settings, _
       when settings_showing m Memory && Option.is_some m.memory.draft ->
       { m with memory = Memory_notes.cancel m.memory }, []
     | Some Settings, _
       when settings_showing m Memory && Option.is_some m.memory.forgetting ->
       { m with memory = Memory_notes.cancel_forget m.memory }, []
     | Some Settings, _
       when settings_showing m Custom_instructions
            && Option.is_some m.instructions.draft ->
       { m with instructions = Instruction_notes.cancel m.instructions }, []
     | Some Settings, _
       when settings_showing m Custom_instructions
            && Option.is_some m.instructions.removing ->
       ( { m with instructions = Instruction_notes.cancel_remove m.instructions }
       , [] )
     | Some Settings, _
       when settings_showing m Mcp && Option.is_some (Mcp_page.escape m.mcp) ->
       { m with mcp = Option.value_exn (Mcp_page.escape m.mcp) }, []
     | Some (Popover { chip = Model; _ }), _ when m.model_menu.access_open ->
       { m with model_menu = { m.model_menu with access_open = false } }, []
     | Some (Popover { chip = Model; _ }), _
       when Option.is_some m.model_menu.editor ->
       hub_keeps_focus
         m
         ( { m with model_menu = { m.model_menu with editor = None } }
         , [ Command.Place_popover ] )
     | _ ->
       (match m.dialog with
        | Some (Login { failed = None; provider; _ }) ->
          let m, cmds =
            close_dialog { m with cancelled_login = Some provider }
          in
          m, cmds @ [ rpc "auth_cancel" [] ]
        | Some (Pull { back = Some l; _ } | Pr_create { back = Some l; _ }) ->
          open_picker m (Pulls l)
        | Some (Filter menu) ->
          close_dialog { m with transcript_filter = menu.original }
        | Some _ -> close_dialog m
        | None -> m, []))
  | Login_choose i ->
    (match m.dialog with
     | Some (Login flow) ->
       let flow = Login_flow.move flow (i - flow.selected) in
       respond_login m flow
     | _ -> m, [])
  | Start_login provider ->
    let opened, cmds = start_login m ~provider ~method_:None in
    ( { opened with
        return_to_settings =
          (match m.dialog with
           | Some Settings -> true
           | _ -> false)
      }
    , cmds )
  | Logout provider -> logout m provider
  | Cancel_subagent id -> stop m (Agent id)
  | Finish_subagent id ->
    if
      Option.is_none m.subagent_chat
      && List.exists (child_sessions m) ~f:(fun node ->
        String.equal node.id id && String.equal node.status "Blocked")
    then m, [ call (Subagent_finish id) ~tag:Subagent_finished ]
    else error m "This child is no longer blocked. Check session activity."
  | Retry_subagent id ->
    (match Agents.find_agent m.agents id with
     | Some { status = Failed; _ } ->
       ( m
       , [ rpc
             "steer_agent"
             [ "agent_id", str id; "text", str "Retry your last task." ]
             ~tag:(Notice "Retry requested")
         ] )
     | _ -> error m "This subagent is no longer failed. Check session activity.")
  | Kill_job id -> stop m (Job id)
  | Inspect_job id -> inspect_job m id
  | Open_automations -> open_dialog m (Automations Automation_form.empty)
  | Automation_edit action ->
    (match m.state, m.dialog with
     | Some state, Some (Automations d) ->
       let d, request =
         Automation_form.update d ~now:(Automation_form.now ()) action
       in
       (match request with
        | None -> { m with dialog = Some (Automations d) }, []
        | Some fields ->
          let seq = m.job_seq + 1 in
          ( { m with job_seq = seq; dialog = Some (Automations { d with seq }) }
          , [ rpc
                "automation"
                (("session", str state.session_id) :: fields)
                ~tag:(Automation_saved seq)
            ] ))
     | _ -> m, [])
  | Dequeue ->
    ( m
    , [ (match Model.recipient m with
         | Main -> rpc "dequeue" [] ~tag:Dequeued
         | Agent agent ->
           rpc "dequeue_agent" [ "agent_id", str agent ] ~tag:Dequeued)
      ] )
  | Edit_queued (recipient, q) -> unqueue m recipient q ~tag:Dequeued
  | Remove_reminder name ->
    remind_action
      m
      ~command:("/remind rm " ^ name)
      (Prigh_ui.Remind_command.Action.Remove name)
  | New_session_in path -> new_session_in m path
  | Generate Commit_message -> git_action m Draft
  | Generate target -> start_generate m target
  | Generate_stop -> stop_generate m
  | Generate_undo target -> undo_generate m target
  | Git action -> git_action m action
  | New_worktree -> new_worktree_dialog m
  | New_worktree_input { field; text } ->
    (match m.dialog with
     | Some (New_worktree d) ->
       ( { m with dialog = Some (New_worktree (New_worktree.set d field text)) }
       , [] )
     | _ -> m, [])
  | Open_worktree { path; new_session } ->
    with_worktree m path ~f:(fun w ->
      let m = { m with dialog = None } in
      let m, cmds = open_worktree m w ~new_session in
      m, (if Option.is_none m.dialog then session_focus m else []) @ cmds)
  | Ask_remove_worktree path -> ask_remove_session_worktree m path
  | Remove_worktree { force } -> remove_worktree m ~force
  | Open_menu ({ target = Message n; _ } as menu) ->
    (match Model.message_menu m n with
     | None -> error m message_gone
     | Some msg ->
       let m, cmds =
         open_dialog
           m
           (Picker
              { kind = Menu menu; picker = Context_menu.message_picker msg })
       in
       m, cmds @ [ Command.Place_menu menu.anchor ])
  | Open_menu ({ target = Review_files paths; _ } as menu) ->
    (match review_files_menu m paths with
     | None -> m, []
     | Some info ->
       let m, cmds =
         open_dialog
           m
           (Picker { kind = Menu menu; picker = Context_menu.files_picker info })
       in
       m, cmds @ [ Command.Place_menu menu.anchor ])
  | Open_menu ({ target = Archive; _ } as menu) ->
    let m, cmds =
      open_dialog
        m
        (Picker
           { kind = Menu menu
           ; picker =
               Context_menu.archive_picker
                 ~count:(List.count m.sessions ~f:(fun s -> s.archived))
                 ~shown:m.archived_open
           })
    in
    m, cmds @ [ Command.Place_menu menu.anchor ]
  | Open_menu menu ->
    (match
       Option.bind (Context_menu.session menu) ~f:(find_session_by_path m)
     with
     | None -> m, []
     | Some s ->
       let m, cmds =
         open_dialog
           m
           (Picker
              { kind = Menu menu
              ; picker =
                  Context_menu.picker
                    ?host_home:(Tilde.session_host_home m.state s)
                    menu.target
                    (match m.state with
                     | Some state when is_current_path m s.path ->
                       { s with home = state.home }
                     | _ -> s)
                    ~current:(is_current_path m s.path)
              })
       in
       m, cmds @ [ Command.Place_menu menu.anchor ])
  | Interrupt (session, id) ->
    (match Model.interrupt_target m with
     | Some (current, token)
       when String.equal current session && String.equal token id ->
       ( { m with queue = Queued.interrupt m.queue }
       , [ rpc
             "interrupt"
             [ "session_id", str session; "interrupt_id", str id ]
             ~tag:(Interrupt_requested (session, id))
         ] )
     | _ -> m, [])
  | Remove_queued (recipient, q) -> unqueue m recipient q ~tag:(Unqueued q.text)
  | Toggle_sidebar when Model.focused m ->
    { m with review_drawer = not m.review_drawer }, []
  | Toggle_sidebar -> { m with sidebar_open = not m.sidebar_open }, []
  | Toggle_status_tray -> { m with status_tray = not m.status_tray }, []
  | Toggle_context_card ->
    let m = { m with context_card = not m.context_card } in
    (* The card shows the session's login's limits. *)
    if m.context_card && Option.is_none m.usage.usage && not m.usage.loading
    then fetch_usage m
    else m, []
  | Toggle_session_card -> toggle_session_card m
  | Session_card action ->
    { m with session_card = Session_card.apply m.session_card action }, []
  | Open_subagent_chat id -> open_subagent_chat m id
  | Close_subagent_chat -> close_subagent_chat m
  | Subagent_back -> subagent_back m
  | Subagent_fixed what -> subagent_fixed m what
  | Answer_confirm { call_id; agent_id; answer = Deny_with_reason } ->
    (match m.confirms with
     | first :: _
       when String.equal first.call_id call_id
            && Option.equal String.equal first.agent_id agent_id ->
       { m with confirm_reason = Some "" }, [ Command.Focus "confirm-reason" ]
     | _ -> m, [])
  | Answer_confirm { call_id; agent_id; answer } ->
    answer_confirm m ~call_id ~agent_id answer ~reason:None
  | Confirm_reason_input text ->
    (match m.confirm_reason with
     | Some _ -> { m with confirm_reason = Some text }, []
     | None -> m, [])
  | Send_confirm_reason ->
    (match m.confirms, m.confirm_reason with
     | c :: _, Some reason ->
       answer_confirm
         m
         ~call_id:c.call_id
         ~agent_id:c.agent_id
         Deny_with_reason
         ~reason:(Some reason)
     | _ -> m, [])
  | Cancel_confirm_reason ->
    { m with confirm_reason = None }, [ Command.Focus "confirm" ]
  | Question action -> question m action
  | Cycle_mode -> cycle_mode m
  | Add_image image -> { m with images = m.images @ [ image ] }, []
  | Annotate { image; target } ->
    let m, cmds = open_dialog m (Annotate (Annotate.create image target)) in
    m, cmds @ [ Command.Annotate_setup ]
  | Annotate_color color -> annotate_dialog m ~f:(fun a -> { a with color }, [])
  | Annotate_size size -> annotate_dialog m ~f:(fun a -> { a with size }, [])
  | Annotate_strokes strokes ->
    annotate_dialog m ~f:(fun a -> { a with strokes }, [])
  | Annotate_undo ->
    annotate_dialog m ~f:(fun a -> a, [ Command.Annotate_undo ])
  | Annotate_clear ->
    annotate_dialog m ~f:(fun a -> a, [ Command.Annotate_clear ])
  | Annotate_save ->
    annotate_dialog m ~f:(fun a -> a, [ Command.Annotate_export ])
  | Annotated image -> annotated m image
  | Downsize_image i ->
    (match List.nth m.images i with
     | Some image when not (List.mem m.downsizing image ~equal:phys_equal) ->
       (match Image_size.target (Model.image_limit m) image with
        | Some target ->
          ( { m with downsizing = image :: m.downsizing }
          , [ Command.Downsize_image { image; target } ] )
        | None -> m, [])
     | Some _ | None -> m, [])
  | Downsized { original; image } ->
    let downsizing =
      List.filter m.downsizing ~f:(fun i -> not (phys_equal i original))
    in
    let images =
      List.map m.images ~f:(fun i -> if phys_equal i original then image else i)
    in
    let m = { m with downsizing; images } in
    toast
      m
      (sprintf
         "Downsized the image: %s → %s"
         (Image_size.size_hum original.bytes)
         (Image_size.size_hum image.bytes))
  | Downsize_failed { original; reason } ->
    let downsizing =
      List.filter m.downsizing ~f:(fun i -> not (phys_equal i original))
    in
    toast
      { m with downsizing }
      ~error:true
      ("Could not downsize the image: " ^ reason)
  | Remove_image i ->
    { m with images = List.filteri m.images ~f:(fun j _ -> j <> i) }, []
  | Paste_text text -> paste_text m text
  | Forget_allowed_call call -> forget_allowed_call m call
  | Remove_pasted i -> remove_pasted m i
  | Undo_paste -> undo_paste m ~redo:false
  | Redo_paste -> undo_paste m ~redo:true
  | Insert_pasted i -> insert_pasted m i
  | View_pasted i ->
    if i < List.length m.pasted then open_dialog m (Pasted i) else m, []
  | Show_toast { text; error } -> toast m ~error text
  | Dismiss_toast id ->
    { m with toasts = List.filter m.toasts ~f:(fun t -> t.id <> id) }, []
  | Update_ready -> { m with update_ready = true }, []
  | Apply_update -> { m with update_ready = false }, [ Command.Apply_update ]
  | Dismiss_update -> { m with update_ready = false }, []
  | Sign_out -> { m with pending = In_flight.none }, [ Command.Sign_out ]
  | Set_accounts { accounts; current } ->
    { m with accounts; account = current }, []
  | Open_accounts -> open_dialog m (account_menu m)
  | Cycle_verbosity -> set_verbosity m (Prigh_ui.Verbosity.next m.verbosity)
  | Ui e -> ui_event m e
  | Toggle_fold key ->
    let folds =
      if Set.mem m.folds key
      then Set.remove m.folds key
      else Set.add m.folds key
    in
    let m = { m with folds } in
    if Fold.expanded (Model.fold m) key then load_output m key else m, []
  | Load_output key -> load_output m key
  | Load_older -> load_older m
  | Prefetch_session path -> prefetch_session m path
  | Cycle_model step -> cycle_model m step
  | Cycle_thinking -> cycle_thinking m
  | Copy_last -> copy_last m
  | Close_btw -> close_btw m
  | Dialog_toggle ->
    (match m.dialog with
     | Some (Scoped_models { picker; _ }) ->
       (match Picker.selected_item picker with
        | Some item -> toggle_scoped m item.id
        | None -> m, [])
     | _ -> m, [])
  | Toggle_scoped key -> toggle_scoped m key
  | Dialog_complete ->
    with_prompt m ~f:(fun prompt -> prompt_input m (Prompt.complete prompt))
  | Choose_suggestion i ->
    with_prompt m ~f:(fun prompt ->
      let prompt = { prompt with selected = Some i } in
      prompt_input m (Prompt.complete prompt))
  | Retry_connection -> retry_connection m
  | Reload_page { keep_session } -> m, [ Command.Reload_page { keep_session } ]
  | Scroll_chat pages -> m, [ Command.Scroll_chat pages ]
  | Chat_scrolled { at_bottom } -> { m with scrolled_up = not at_bottom }, []
  | Jump_to_bottom -> to_bottom m
  | Jump_to_user_message dir -> m, [ Command.Jump_to_user_message dir ]
  | Jump_to target -> jump_to m target
  | Jump_older -> jump_older m
  | Ask_trim target -> ask_trim m target
  | Show_trimmed show -> show_trimmed m show
  | Untrim -> untrim m
  | Ask_delete_message n -> ask_delete_message m n
  | Ask_trim_after n -> ask_trim_after m n
  | Restore_hidden h -> restore_hidden m h
  | Restore_range entry -> restore_range m entry
  | Show_hidden { entry; show } -> show_hidden m ~entry ~show
  | Open_jump_list ->
    (match jump_points m with
     | points
       when List.exists points ~f:(fun (p : Jump.Point.t) ->
              Jump.Kind.equal p.kind User) ->
       open_picker
         m
         (Picker
            { kind = Jump
            ; picker = Jump.picker points ~times:(Model.message_time m)
            })
     | _ -> toast m "No messages of yours to jump to yet: send one first")
  | Run command ->
    (match Slash.parse command with
     | Some parsed ->
       let m', cmds = run_command { m with dialog = None } parsed in
       (* A setting changed from the settings page leaves it open. *)
       (match m.dialog, m'.dialog with
        | Some (Settings | Auth _), None -> { m' with dialog = m.dialog }, cmds
        | ( Some Settings
          , Some
              ( Login _
              | Forge_host _
              | Nix_gc_confirm _
              | Import_login_confirm _
              | Login_label _
              | Picker
                  { kind =
                      ( Compaction_models
                      | Generate_models
                      | Approval_models
                      | Naming_models
                      | Adapter_logins _
                      | Logins _
                      | Defaults _ )
                  ; _
                  } ) ) -> { m' with return_to_settings = true }, cmds
        | _ -> m', cmds)
     | None -> m, [])
  | Toggle_terminal ->
    if m.terminal.open_ then close_terminal m else open_terminal m
  | Close_terminal -> close_terminal m
  | New_shell -> new_shell m
  | Terminal_status { key; status } ->
    with_terminal m ~f:(fun t -> { t with status = Some (key, status) }), []
  | Files action -> with_files m (Files.update m.files action)
  | Code action ->
    let code, outs = Code_editor.update m.code action in
    let m, cmds = with_code m (code, outs) in
    (* The ask box's prompt goes as a plain prompt with its lines as the chip,
       without taking the composer's draft, attachments or slash parsing. *)
    List.fold outs ~init:(m, cmds) ~f:(fun (m, cmds) -> function
      | Send { chip; text } ->
        let text = String.strip text in
        if String.is_empty text
        then m, cmds
        else (
          let draft = m.draft in
          let cursor = m.cursor in
          let completion = m.completion in
          let images = m.images in
          let pasted = m.pasted in
          let paste_undo = m.paste_undo in
          let attachments = m.files.attachments in
          let old_chip = m.code.chip in
          let prompt_text, chip_pasted = Code_editor.Chip.prompt chip text in
          let m', more =
            send_draft
              { (set_draft m prompt_text) with
                images = []
              ; pasted = chip_pasted
              ; paste_undo = None
              ; files = { m.files with attachments = [] }
              }
              ~follow_up:false
          in
          let m' =
            { (set_draft m' draft) with
              cursor
            ; completion
            ; images
            ; pasted
            ; paste_undo
            ; files = { m'.files with attachments }
            ; code = { m'.code with chip = old_chip }
            }
          in
          m', cmds @ more)
      | _ -> m, cmds)
  | Review action -> review_update m action
  | Review_pick which -> open_review_pick m which
  | Review_direct direct -> review_direct m direct
  | Compose_commit -> compose_commit m
  | Review_checkout -> review_checkout m
  | Review_worktree { path; base } ->
    let m, close =
      match m.dialog with
      | Some (Picker { kind = Worktrees _; _ }) -> close_dialog m
      | _ -> m, []
    in
    let m, cmds = review_worktree m ~dir:(Some path) ~base in
    m, close @ cmds
  | Resize action ->
    let layout, saves = Resize.update m.layout (Model.shown m) action in
    ( { m with layout }
    , save_prefs
        m
        (List.map saves ~f:(fun ({ key; value } : Resize.Save.t) ->
           { Prefs.Change.key; value = Option.map value ~f:Json.int })) )
  | Pr_filter filter ->
    let query =
      match m.dialog with
      | Some (Pulls l) -> Picker.query l.picker
      | _ -> ""
    in
    list_prs m (Pull_requests.create ~query filter)
  | Pr_open number ->
    (match m.dialog with
     | Some (Pulls l) -> open_pr ~back:l m number
     | _ -> open_pr m number)
  | Pr_checkout number -> checkout_pr m number
  | New_pr ->
    (match m.dialog with
     | Some (Pulls l) -> new_pr ~back:l m ~title:""
     | _ -> new_pr m ~title:"")
  | Pr_form action ->
    (match m.dialog with
     | Some (Pr_create f) when not f.busy ->
       { m with dialog = Some (Pr_create (Pr_create.update f action)) }, []
     | _ -> m, [])
  | Preview_accent colour ->
    (match Theme.Accent.of_string colour with
     | Some accent ->
       { m with theme_preview = Some { m.theme with accent } }, []
     | None -> m, [])
;;

(* Once a connection has brought the session back (its state and messages),
   it counts as working again. *)
let settle (m : Model.t) cmds =
  match m.connection, m.state with
  | Connected, Some _
    when m.drops.settling && (not m.drops.resyncing) && not m.pending.messages
    ->
    let rejoined = m.drops.rejoined in
    let m = { m with drops = Drops.settled m.drops } in
    if rejoined
    then (
      let m, toast_cmds = toast m "Reconnected" in
      m, cmds @ toast_cmds)
    else m, cmds
  | _ -> m, cmds
;;

(* What the session's engine cannot do is refused here, in the backend's
   words, rather than sent; any optimistic state the action set for the
   refused call is rolled back so drafts and busy spinners are not lost or
   stuck. *)
let block_engine_refused ~before (m : Model.t) cmds =
  match m.state with
  | None -> m, cmds
  | Some (s : State.t) ->
    let reasons =
      List.filter_map cmds ~f:(function
        | Command.Rpc { method_; _ } -> Session_engine.refuse s.engine ~method_
        | _ -> None)
    in
    (match reasons with
     | [] -> m, cmds
     | _ ->
       let m, toasts =
         List.fold reasons ~init:(before, []) ~f:(fun (m, acc) why ->
           let m, toast = error m why in
           m, List.rev_append toast acc)
       in
       m, List.rev toasts)
;;

(* What leaves the session (for another, or another user). *)
let leaves cmds =
  List.exists cmds ~f:(function
    | Command.Rpc { method_ = "new_session" | "switch_session" | "set_user"; _ }
    | Switch_account _ | Sign_out -> true
    | _ -> false)
;;

(* Leaving a temporary session deletes it: while it works, the user says
   so first ([Leave_temporary]). *)
let rec update (m : Model.t) (action : Action.t) =
  match action, m.leaving with
  (* Stay: what would have left is dropped, the command typed too. *)
  | Close_dialog, Some leaving ->
    let m = { m with leaving = None; dialog = None } in
    (match leaving with
     | Send | Send_follow_up ->
       { (set_draft m "") with completion = None }, [ focus_editor ]
     | _ -> m, [ focus_editor ])
  | Dialog_accept, _
    when [%equal: Dialog.t option] m.dialog (Some Leave_temporary) ->
    update m Leave_delete
  | (Leave_keep | Leave_delete), None -> close_dialog m
  | (Leave_keep | Leave_delete), Some leaving ->
    let m = { m with leaving = None; dialog = None; leave_ok = true } in
    let m, keep =
      match action with
      | Leave_keep ->
        let m, toast =
          toast m "Kept: this session is saved, and in your sessions"
        in
        m, rpc "keep_session" [] ~tag:Ignore :: toast
      | _ -> m, []
    in
    let m, cmds = update m leaving in
    { m with leave_ok = false }, keep @ cmds
  | _ ->
    let m', cmds = update_unguarded m action in
    (match action with
     | Delete_temporary -> m', cmds
     | _ when temporary_working m && (not m.leave_ok) && leaves cmds ->
       ( { m with leaving = Some action; dialog = Some Leave_temporary }
       , [ Command.Focus "dialog" ] )
     | _ -> m', cmds)

and update_unguarded (m : Model.t) (action : Action.t) =
  let m', cmds = update_connected m action in
  let m', cmds = block_engine_refused ~before:m m' cmds in
  (* The drawer over the review or code editor goes with it. *)
  let m' =
    if m'.review_drawer && not (Model.focused m')
    then { m' with review_drawer = false }
    else m'
  in
  let m', cmds = follow_worktrees m (m', cmds) in
  let m', cmds = follow_ui_images m (m', cmds) in
  let m', cmds = settle m' cmds in
  let m', cmds = note_sessions_asked (m', cmds) in
  let look = Model.look m' in
  if
    Theme.equal look (Model.look m)
    || List.mem cmds (Command.Apply_theme look) ~equal:Command.equal
  then m', cmds
  else m', cmds @ [ Command.Apply_theme look ]
;;
