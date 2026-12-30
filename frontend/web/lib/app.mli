open! Core
open! Import

(** prigh-web as a pure state machine: [update] performs no I/O, it returns
    [Command.t]s for the page to execute, whose results come back as
    [Action.Reply]. *)

module Auth_purpose : sig
  (** Why we asked for [auth_status]. *)
  type t =
    | Refresh
    | Login_picker
    | Logout_picker
    | Show
  [@@deriving sexp_of, equal]
end

module Entries_purpose : sig
  (** Why we asked for [get_entries]. *)
  type t =
    | Fork
    | Rewind
    | Tree
  [@@deriving sexp_of, equal]
end

module Users_purpose : sig
  type t =
    | Probe (** at startup: only superusers may list them *)
    | Picker
  [@@deriving sexp_of, equal]
end

module Skills_purpose : sig
  (** Why we asked for [list_skills]. *)
  type t =
    | Complete (** [/skill:] in the editor *)
    | Picker of string (** [/skills], filtered by this *)
  [@@deriving sexp_of, equal]
end

module Mcp_purpose : sig
  (** Why we asked for [list_mcp] or [mcp_approve]. *)
  type t =
    | Picker (** [/mcp] *)
    | Reconnect (** [/mcp reconnect]: report it *)
    | Refreshed of string
    (** a server ([Mcp_servers.id]) approved or restarted from the picker *)
    | Sign_in_lookup of string (** [/mcp signin NAME]: find its source *)
    | Sign_out_lookup of string (** [/mcp signout NAME] *)
    | Auth_changed (** [mcp_auth_changed]: the sign-ins changed *)
  [@@deriving sexp_of, equal]
end

module Forge_reply : sig
  (** Git hosting's replies. [session]s are ids: replies for another
      session are ignored. *)
  type t =
    | Status (** [forge_status] *)
    | Logout of string (** the host *)
    | List of
        { session : string
        ; filter : Pull_requests.Filter.t
        } (** [pr_list], for the [/pr] dialog *)
    | View of
        { session : string
        ; number : int
        }
    | Defaults of string (** [pr_defaults], for the create dialog *)
    | Created (** [pr_create]: said whatever is on show by then *)
    | Checkout of
        { session : string
        ; number : int
        }
  [@@deriving sexp_of, equal]
end

module Worktrees_purpose : sig
  (** Why we asked for [list_worktrees]. *)
  type t =
    | Sidebar of int (** the [Worktrees] request's number *)
    | Picker (** [/worktree] *)
    | Review_pick (** the review page's picker of what to review *)
    | Target of
        { command : string (** as typed: back to the editor if it fails *)
        ; action : Prigh_ui.Worktree_command.Action.t
        } (** [/worktree open] or [rm]: the worktree it names *)
    | Review_target of
        { command : string
        ; name : string
        ; base : string option
        ; direct : bool
        ; model : string option
        } (** [/review NAME]: the worktree it names, if any *)
  [@@deriving sexp_of, equal]
end

module Trim_purpose : sig
  (** Why we asked for [get_trim_points]. *)
  type t =
    | Picker (** [/trim] *)
    | Before of
        { from_end : int
        (** the user's message, from the newest ({!Jump.from_end}) *)
        ; at : Time_ns.Alternate_sexp.t option
        (** when it was sent: the point found must be the same *)
        } (** its "Trim everything before this" *)
  [@@deriving sexp_of, equal]
end

module Points_purpose : sig
  (** Why we asked for [get_message_points]. *)
  type t =
    | Delete_picker (** [/delete] *)
    | Trim_after_picker (** [/trim after] *)
    | Trim_before of
        { index : int (** its message ({!Message_index.Span.first}) *)
        ; at : Time_ns.Alternate_sexp.t option
        (** when it was sent: the point found must be the same *)
        } (** a message's "Trim everything before this" *)
    | Delete of
        { entry : int (** the transcript's entry, hidden meanwhile *)
        ; index : int (** its message ({!Message_index.Span.first}) *)
        ; at : Time_ns.Alternate_sexp.t option
        (** when it was sent: the point found must be the same *)
        } (** a message's "Delete" *)
    | Trim_after of
        { index : int (** the entry's message *)
        ; last : int (** its last ({!Message_index.Span.next} - 1): the
                         trim is after it, after the entry's tool results *)
        ; at : Time_ns.Alternate_sexp.t option
        } (** a message's "Trim everything after this" *)
  [@@deriving sexp_of, equal]
end

module Reply_tag : sig
  type t =
    | Ignore
    | Show_error (** only failures are shown *)
    | State
    | Page of
        { path : string
        ; before : string option (** [None]: the newest page *)
        }
    | Tool_output of
        { agent_id : string option
        ; call_id : string
        }
    | Outline of string (** [get_outline] of this session's path *)
    | Pending
    | Sent of
        { text : string
        ; images : Image.t list
        ; delivery_id : string option
        } (** a prompt, steer or follow-up: tracked in [pending.deliveries] *)
    | Steered of
        { agent : string
        ; draft : string (** what was sent, as typed *)
        ; delivery_id : string option
        } (** [steer_agent]: tracked in [pending.deliveries] *)
    | Sessions
    | Session_hits of int
    (** [search_sessions] for this search of the sidebar's; stale ones are
        ignored *)
    | Models
    | Reload_state (** the client's session changed: fetch its state *)
    | Subagent of string
    (** [get_subagent] for this [subagent] call or agent id *)
    | Subagents (** [list_subagents], for the session card and subagent chats *)
    | Jobs (** [list_jobs] *)
    | Agent_jobs of int
    | Job_detail of int
    | Automation_saved of int
    | Job_started (** [!&command]: the job's id *)
    | Auth_status of Auth_purpose.t
    | Paths of string (** the completion prefix listed *)
    | Restored (** [abort]: queued prompts back to the editor *)
    | Dequeued (** [dequeue], or [remove_queued] to edit it *)
    | Interrupt_requested of string * string
    | Unqueued of string (** [remove_queued]: its text *)
    | Sessions_deleted (** [delete_sessions] or [delete_archived] *)
    | Moved_and_deleted of Switch_to.t
    (** the same, moving from the session we are in to that one first *)
    | Archived_set of
        { title : string
        ; archived : bool
        }
    | Pinned_set of
        { title : string
        ; pinned : bool
        }
    | Refresh_sessions (** on success, list the sessions again *)
    | Login_started
    | Notice of string (** shown on success *)
    | Reminder of
        { command : string (** back into the editor if refused *)
        ; notice : string option
          (** shown on success; [None]: the reminder added, by its name *)
        }
    | Mcp_command of
        { command : string (** back into the editor if refused *)
        ; notice : string (** shown on success *)
        }
    | Share_targets
    | Login_users of string (** [account_usage] of the login with this ref *)
    | Logins_changed of
        { command : string (** back into the editor if refused *)
        ; notice : string (** shown on success *)
        } (** a change to a provider's logins ([/accounts], [/account]) *)
    | Mcp_settings_loaded (** [get_mcp_settings] *)
    | Mcp_host_listed
    (** [list_mcp], [mcp_approve] or [mcp_signout], for the settings *)
    | Mcp_sign_in_url of
        { source : string
        ; server : string
        } (** [mcp_signin]: the page to open *)
    | Mcp_signed_out of string (** [/mcp signout NAME] *)
    | Mcp_draft_saved
    | Mcp_pasted
    | Mcp_removed of string
    | Mcp_toggled of string
    | Reconnect of int (** generation; stale replies are ignored *)
    | Config (** [get_config] *)
    | Config_saved of string (** the new config; the notice is shown *)
    | Fallback_saved (** the new config; its chain is shown *)
    | Default_dir_saved
    | Default_set of New_default.t
    (** the new config: the settings' New sessions changed a default *)
    | Compaction_saved (** the new config; its settings are shown *)
    | Memory_limits_saved of Memory_limits.Field.t
    (** the new config; the memory limit is shown *)
    | Generate_model_saved (** the new config; the drafting model is shown *)
    | Approval_model_saved (** the new config; the approval model is shown *)
    | Naming_saved (** the new config; the naming model is shown *)
    | Auto_archive_saved (** the new config; the age is shown *)
    | Default_saved
    | Session_stats
    | Trace (** [trace]: its summary in a dialog *)
    | Entries of Entries_purpose.t
    | Reload_messages (** the head moved: fetch state and messages *)
    | Exported
    | Imported
    | Dir_changed of Dir_change.Target.t
    (** [Missing] asks to create it; the prompt or dialog closes once changed *)
    (** closes the prompt dialog with this notice; failures show in it *)
    | Prompt_paths of string (** the prompt's input listed *)
    | Btw of string (** the side question's id *)
    | Users of Users_purpose.t
    | User_switched (** [set_user]'s reply, like [hello]'s *)
    | Skills of
        { place : string (** [Skills.place]: stale replies are ignored *)
        ; purpose : Skills_purpose.t
        }
    | Mcp of Mcp_purpose.t
    | Worktrees of
        { place : string (** [Worktrees.place] *)
        ; purpose : Worktrees_purpose.t
        }
    | Worktree_created of { command : string (** as typed *) }
    | Review_checked_out of Code_review.Target.t
    (** [create_worktree] of the branch the review page shows read-only:
        then the page reviews the new worktree, compared the same way *)
    (** [create_worktree]: the session moves there *)
    | Worktree_entered of string
    (** [set_cwd] into a worktree: the notice shown once there *)
    | Worktree_went_back of
        { command : string (** as typed *)
        ; home : Session_home.t option
        } (** [worktree_back], from that home *)
    | Worktree_session of
        { path : string
        ; notice : string
        } (** [new_session] to work in the worktree at [path] *)
    | Worktree_removed of
        { target : string
        ; force : bool
        }
    | Repo_worktrees of string
    (** [list_worktrees] of this repository (its root), for its worktrees
        under sessions in the sidebar *)
    | Plan_switched of Context_menu.Plan.t
    (** [switch_session] for a context menu's item: the plan's next steps
        follow *)
    | Plan_entered of Context_menu.Plan.t (** [set_cwd], likewise *)
    | Mode_set of string (** [set_mode]: the new state; the notice is shown *)
    | Preset_set of string
    | Model_set (** [set_model]: the choice is no longer pending *)
    | Filter_saved of string
    (** [set_transcript_filter] in this session: one fewer pending *)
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
        ; delivery_id : string option
        } (** [Sent] with attachments or pasted texts: tracked in
          [pending.deliveries] *)
    | Resync of
        { session : string (** its id *)
        ; from : string option
        ; events : int (** [transcript_events] when it was asked for *)
        }
    (** the session's messages after reconnecting, from the first one on show
        ([from], when older ones are not loaded): merged into the transcript
        on show *)
    | Ui_sent of
        { session : string
        ; call_id : string
        ; component : string
        }
    (** a reply through a [render_ui] component: it can send again if this
        fails *)
    | Ui_image of
        { session : string
        ; path : string
        }
    (** [fs_preview] for an image a [render_ui] call shows *)
    | Resync_pending
    | Answer
    (** to a confirmation or a question: asked again when it does not
        reach the agent *)
    (** [get_pending] after reconnecting: what is no longer waited for
        closes, the rest stays as it was *)
    | Session_gone of
        { generation : int
        ; session : string
        }
    (** like [Reconnect generation], but the backend no longer has [session]
        (it restarted before saving it): we are on another one *)
    | Forge of Forge_reply.t
    | Prefs (** [get_prefs]: the user's preferences ({!Pref_sync}) *)
    | Generated of string (** [generate_text]: the draft's id *)
    | Git of Git_bar.Reply.t (** the review's git bar *)
    | Backups_loaded of { saved : bool }
    | Nix_status of { open_settings : bool }
    (** [nix_store_status]; [/nix-gc] opens Settings once it is in *)
    | Nix_collected (** [nix_store_gc] *)
    | Memory_loaded (** [get_memory] *)
    | Usage_loaded (** [usage_limits] *)
    | Adapters_loaded (** [list_adapters] *)
    | Adapter_logins_loaded of string option
    (** [list_adapters] for [/adapters login]: the adapter whose picker opens *)
    | Adapter_login_saved of string (** [set_adapter_login]: the adapter *)
    | Adapter_import_found (** [import_adapter_login] without [confirm] *)
    | Adapter_imported
    | Instructions_loaded (** [get_custom_instructions] *)
    | Instruction_saved
    (** [save_custom_instruction]: the draft closes, or says why not *)
    | Instruction_removed
    | Instructions_enabled (** [set_custom_instructions_enabled] *)
    | Memory_saved (** [save_memory]: the draft closes, or says why not *)
    | Memory_forgot
    | Memory_enabled (** [set_memory_enabled] *)
    | About_you_loaded (** [get_user_info] *)
    | About_you_saved (** [set_user_info]: saved, or says why not *)
    | Trim_points of Trim_purpose.t
    | Trimmed (** [trim]: the confirmation closes, or says why not *)
    | Untrimmed
    | Trimmed_messages of string (** [get_trimmed] of this session's path *)
    | Message_points of Points_purpose.t
    | Deleted of { entry : int option }
    (** [delete]: the entry hidden meanwhile, shown again if it fails *)
    | Trimmed_after (** [trim_after]: the confirmation closes, or says why not *)
    | Range_restored of string (** [restore] of this {!Hidden.entry} *)
    | Hidden_messages of
        { path : string
        ; entry : string
        } (** [get_hidden] of this session's range ({!Hidden.entry}) *)
  [@@deriving sexp_of, equal]
end

module Command : sig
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
    (** After [delay_ms], connect again and send [hello] (rejoining [session]);
        answered by [Reply (Reconnect generation, hello reply)], or by
        [Reply (Session_gone _, hello reply)]. Without a [session], the one
        in the page's URL. *)
    | Set_url_session of string
    (** the page's [?session=], so a reload rejoins *)
    | Expire_toast of
        { id : int
        ; after_ms : int
        } (** [Dismiss_toast id] after [after_ms] *)
    | Search_sessions_later of
        { search : int
        ; after_ms : int
        } (** [Search_sessions search] after [after_ms]: typing debounced *)
    | Focus of string (** the element with this id, once rendered *)
    | Clear_text_selection (** the page's selected text, unselected *)
    | Place_popover
    (** a chip's menu, once rendered: above the composer, or below its chip
        when only there is room; inside the composer sideways *)
    | Pick_images (** the composer's image picker *)
    | Downsize_image of
        { image : Image.t
        ; target : Image_size.Target.t
        }
    (** re-encoded smaller on a canvas, as {!Action.Downsized} (or
        [Downsize_failed]) *)
    | Annotate_setup (** the drawing's canvas, once rendered *)
    | Annotate_undo
    | Annotate_clear
    | Annotate_export
    (** the image with the drawing on it, as {!Action.Annotated} *)
    | Place_menu of Context_menu.Anchor.t
    (** the context menu, once rendered: at the anchor, kept in the
        window *)
    | Place_field_menu of Context_menu.Anchor.t
    (** the field's menu ({!Field_menu}), likewise *)
    | Edit_field of Field_menu.Item.t option
    (** the field whose menu closed, focused again (its selection as it
        was), with the item done to it: Cut and Copy through the clipboard,
        Paste from it at the caret, as typing would (its input event) *)
    | Open_window of string
    (** a session (its id) in a new window: a new tab in a browser, another
        window of the desktop app (sharing its tool host) *)
    | Set_caret of int
    (** the editor's caret, at this byte offset of the draft, once rendered
        (and focused): after text was put in at the caret *)
    | Sign_out (** forget this account's saved login and reload *)
    | Quit_desktop
    (** stop [prigh desktop] (the desktop app: its window, site and tool
        host) *)
    | Scroll_change of int
    (** the review page's next (1) or previous (-1) change from what is in
        view; past the file's last (first), [Review (Step 1)] ([-1]) *)
    | Copy of
        { text : string
        ; copied : string (** the toast once it is there *)
        }
    (** to the clipboard, answered by [Copied] or [Copy_failed] *)
    | Select_message of int
    (** the text of the message of this entry, selected and left
        selectable (a phone's long press opens its menu instead) *)
    | Switch_account of Accounts.Account.t (** reload signed in as it *)
    | Add_account (** the sign-in form, keeping the saved accounts *)
    | Scroll_chat of int (** by pages *)
    | Jump_to_user_message of int
    (** the previous ([-1]) or next ([1]) user message in view *)
    | Scroll_to_entry of int
    (** the main chat to this entry ([Jump.Target.Entry]), once rendered,
        marking it for a moment *)
    | Scroll_to_bottom (** and follow new output again *)
    | Scroll_to_trimmed
    (** the main chat to the divider of what is trimmed from the context,
        once rendered, marking it for a moment *)
    | Scroll_to_hidden of string
    (** the main chat to the divider of what this trim after a message
        ({!Hidden.entry}) keeps out of the context, once rendered *)
    | Scroll_to_message of int
    (** the main chat to this entry (any message, {!Chat_view.message_attribute}),
        once rendered *)
    | Focus_terminal (** the terminal panel's shell, once mounted *)
    | Notify of Prigh_ui.Notify.t (** a browser notification *)
    | Request_notification_permission
    (** answered by [Notification_permission] *)
    | Set_title of string (** the tab's, with the count of unseen events *)
    | Files of Files.Page.t
    | Code_editor of Code_editor.Command.t
    (** done to the editor mode's editor, once it has loaded *)
    | Cache_prefs of Prefs.Change.t list
    (** the user's preferences ({!Pref_sync}) as they are now, kept in the
        browser for the next page load (its first paint, or a backend that
        keeps none) *)
    | Apply_theme of Theme.t
    (** on the document, now (and for the next page load's first paint) *)
    | Keep_scroll_position
    (** older messages are being added above: what shows stays in place *)
    | Probe_connection
    (** the socket may have died unnoticed (a suspended page, a new network):
        drop it ([Backend_closed]) unless the backend answers soon *)
    | Drop_connection (** the network went away: [Backend_closed] follows *)
    | Reload_page of { keep_session : bool }
    (** the connection keeps dropping: load the page again, in this session
        or without one *)
    | Auth_failed of string
    (** the backend refused the saved sign-in: the sign-in page, saying
        this, keeping the session to return to *)
    | Apply_update
    (** the new build's service worker takes over, and the page reloads into
        it *)
    | Remember_temporary of (string * string) option
    (** the temporary session this page is in, and its key ([hello]'s
        [temporary_key]), for this page only: sessionStorage; [None]: it
        left it *)
  [@@deriving sexp_of, equal]
end

module Connection : sig
  type t =
    | Connected
    | Reconnecting of
        { attempt : int
        ; generation : int
        }
  [@@deriving sexp_of, equal]

  (** 250ms doubling, capped at 10s. *)
  val delay_ms : attempt:int -> int
end

module Toast = Toast
module Drops = Drops

module Action : sig
  type t =
    | Start (** the initial requests, after [hello] *)
    | Hello of Hello_reply.t
    | Saved_login (** we signed in with a saved user name or token *)
    | Event of Event.t
    | Protocol_error of string
    | Backend_closed
    | Reply of Reply_tag.t * (Json.t, string) Result.t
    | Tick of Time_ns.t (** the clock, for ages; also refreshes the sessions *)
    | Set_utc_offset of Time_ns.Span.t
    (** the browser's time zone, for messages' times *)
    | Set_browser_time_zone of string
    (** the browser's IANA time zone, offered in About you *)
    | Set_narrow of bool (** a phone-sized window: the sidebar is a drawer *)
    | Code_size of int
    (** code in diffs one size bigger (1) or smaller (-1): {!Code_size} *)
    | Set_desktop of bool (** the page runs under [prigh desktop] *)
    | Set_origin of string
    (** the page's [location.origin]: where MCP sign-ins come back to *)
    | Set_browser_shell of bool
    (** the page is in the desktop app's browser window
        ({!Desktop_link.browser_shell_of_hash}): text fields have
        {!Field_menu} *)
    | Quit_desktop (** Quit prigh: only under [prigh desktop] *)
    | Page_hidden of bool
    (** the tab was hidden or shown again (reconnect now, or check the socket) *)
    | Restore_prefs of
        { prefs : Prefs.Change.t list
        ; legacy : bool
        (** kept by a page from before the backend kept them: uploaded
            unless the backend has its own *)
        }
    (** at startup: the preferences the browser cached
        ([Command.Cache_prefs]), until the backend's arrive *)
    | Set_notification_permission of string
    (** at startup: [Notification.permission] *)
    | Notification_permission of string
    (** the browser's answer to [Request_notification_permission] *)
    | Copied of string (** [Command.Copy] worked: its [copied] *)
    | Copy_failed of { secure : bool }
    (** [Command.Copy] did not: the page a secure context or not *)
    | Set_draft of string (** the caret at the end *)
    | Edit of
        { text : string
        ; cursor : int
        }
    | Send (** prompt, or steer while running; slash commands run *)
    | Send_follow_up (** after the run, or now when idle *)
    | Retry_delivery of string
    (** re-send an unconfirmed or failed delivery by its [client_message_id] *)
    | Edit_delivery of string
    (** move an unconfirmed or failed delivery (with attachments/images/pasted)
        back into the composer *)
    | Dismiss_delivery of string
    (** remove an unconfirmed or failed delivery from the pending echoes *)
    | Abort
    | History_older
    | History_newer
    | Complete_move of int
    | Complete_accept of { run : bool }
    (** [run]: a command without arguments, or an argument, runs at once *)
    | Complete_choose of int (** clicked *)
    | Complete_close
    | New_session
    | Set_temporary of bool
    (** the new-session screen's Temporary chip: a new session of that
        kind, unless the empty one shown is already *)
    | New_temporary
    (** Ctrl+Shift+O: a new temporary session; on the new-session screen,
        the Temporary chip *)
    | Temporary_menu (** the pill of a temporary session *)
    | Keep_session (** a temporary session becomes a saved one *)
    | Delete_temporary (** leave it, to a new session *)
    | Leave_keep (** leaving while it works: keep it, then leave *)
    | Leave_delete (** leaving while it works: delete it *)
    | Switch_session of string (** path *)
    | Open_session_window of string
    (** a session (its id) in a new window ({!Command.Open_window}): a
        Ctrl or Cmd click or a middle click on it in the sidebar *)
    | Follow_session_link of
        { id : string (** or a prefix of it *)
        ; new_window : bool
        }
    (** a click on a session link ({!Session_link_view}): the session it
        names, in place or (a modifier or middle click) in a new window;
        a toast says when the user has no such session *)
    | Ask_delete of string
    (** path; the marked sessions instead when it is one of them *)
    | Select_sessions of bool (** the sidebar's selection mode, on or off *)
    | Mark_session of
        { path : string
        ; range : bool (** shift-click: from the last one clicked *)
        }
    | Delete_marked
    | Archive_marked of bool
    (** the marked sessions archived ([true]) or unarchived, then the
        selection ends *)
    | Ask_delete_archived
    | Set_archived of
        { path : string
        ; archived : bool
        }
    | Set_pinned of
        { path : string
        ; pinned : bool
        }
    | Toggle_archived (** fold or unfold the sidebar's archived sessions *)
    | Open_control
    (** the control centre (Ctrl+K, the sidebar's Search): again closes it *)
    | Control_query of string (** typed in the control centre's filter *)
    | Control_back
    (** from a setting's values back to the control centre's root (⌫ on an
        empty filter, its breadcrumb) *)
    | Control_choose of int (** a row of the control centre's, clicked *)
    | Session_nav of
        { from : string (** a session's id *)
        ; by : int
        } (** the focus to another of the sidebar's sessions (above the
            first: the Search button) *)
    | Leave_sidebar (** back to the editor *)
    | Set_model of string (** [provider/id] *)
    | Set_thinking of string
    | Set_mode of Session_mode.t
    | Open_chip of Chip.t
    | Open_filter (** the transcript filter's menu; again: closes it *)
    | Filter_press of Filter_menu.Row.t option
    (** a row of the filter's menu (by click), or the one selected (Space) *)
    (** its menu over the composer (Ctrl+L: the model's); again closes it *)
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
    (** the next ([1]) or previous ([-1]) chip's menu, from the open one *)
    | Open_snippets of int option
    (** Alt+N: pick a snippet to insert at this caret (else the last edit's) *)
    | Open_help
    | Open_settings (** the gear, Ctrl+, *)
    | Backup_save of { enabled : bool; time : string }
    | Usage_refresh (** Settings → Usage's Refresh *)
    | Adapters_refresh (** Settings → Engines' Refresh: checks the hosts again *)
    | Copy_text of
        { text : string
        ; copied : string (** the toast once it is there *)
        } (** to the clipboard *)
    | Settings_section of Settings_section.t
    | Settings_home
    (** a section of the settings page, from its list; opens the page there
        when it is closed *)
    | Settings_move of Settings_section.Move.t
    (** the arrows, Home and End on the settings page's list: shows that
        section and focuses its tab *)
    | Compact_at_input of string (** the settings page's "Compact at" *)
    | Compact_at_commit (** applies it (leaving the field; Enter accepts) *)
    | Archive_after_input of string (** the settings page's "Archive after" *)
    | Archive_after_commit
    (** applies it (leaving the field; Enter accepts) *)
    | Set_computer_stop_on_input of bool
    (** the settings page's "Stop on mouse or keyboard input" *)
    | Computer_stop_keybind_input of string
    (** the settings page's "Stop keybind" *)
    | Computer_stop_keybind_commit
    (** applies it (leaving the field; Enter accepts) *)
    | Computer_stop_keybind_reset
    (** restores the default stop keybind (Ctrl+Shift+Escape) *)
    | Computer_monitor_input of string (** the settings page's "Monitor" *)
    | Computer_monitor_commit
    (** applies it (leaving the field; Enter accepts) *)
    | Set_computer_monitor of string option
    (** sets the computer-use monitor ([None] for Auto) *)
    | Set_default of New_default.t
    (** the settings' New sessions: saves a default, for new sessions only *)
    | Pick_default of New_default.Picker.t
    (** the settings' New sessions: opens a picker, back to the settings
        after it *)
    | Default_field_input of Default_fields.Which.t * string
    (** the settings' New sessions: its directory and budget fields *)
    | Default_field_commit of Default_fields.Which.t
    (** applies one (leaving the field; Enter accepts) *)
    | Switch_number of Switched_off.Key.t * bool
    (** a settings number's On/Off switch: on restores what it was before
        it was switched off, else its default *)
    | Memory_filter of string (** the settings page's Memory: its filter *)
    | Memory_limit_input of Memory_limits.Field.t * string
    (** the settings page's Memory: its per-note or total limit field *)
    | Memory_limit_commit of Memory_limits.Field.t
    (** applies it (leaving the field; Enter accepts) *)
    | Memory_limit_reset of Memory_limits.Field.t
    (** clears a custom memory limit back to the backend default *)
    | Memory_edit of string option
    (** edits this note, or writes a new one ([None]) *)
    | Memory_title of string
    | Memory_text of string
    | Memory_save (** Enter in the title, Ctrl+Enter in the text *)
    | Memory_cancel (** Esc *)
    | Memory_forget of string (** asks first *)
    | Memory_forget_confirm
    | Memory_forget_cancel
    | Instruction_edit of string option
    (** the settings page's Custom instructions: edit one, or write a new
        one ([None]) *)
    | Instruction_title of string
    | Instruction_text of string
    | Instruction_save (** Enter in the title, Ctrl+Enter in the text *)
    | Instruction_cancel (** Esc *)
    | Instruction_remove of string (** asks first *)
    | Instruction_remove_confirm
    | Instruction_remove_cancel
    | About_you_field of About_you.Field.t * string
    (** the settings page's About you: a field typed in or chosen *)
    | About_you_save (** Ctrl+Enter *)
    | About_you_revert (** back to what the backend has *)
    | Mcp_edit of string option
    (** the settings' MCP servers: add one ([None]) or edit one *)
    | Mcp_field of Mcp_page.Field.t
    | Mcp_save
    | Mcp_cancel
    | Mcp_paste (** add servers from pasted [mcpServers] JSON *)
    | Mcp_paste_text of string
    | Mcp_paste_save
    | Mcp_remove of string (** asks first *)
    | Mcp_remove_confirm
    | Mcp_remove_cancel
    | Mcp_toggle of string (** enables or disables it *)
    | Mcp_show_tools of string (** shows or hides its tools *)
    | Mcp_reconnect (** restarts the failed servers on the session's host *)
    | Mcp_approve of
        { source : string
        ; server : string
        } (** a project's server *)
    | Mcp_sign_in of
        { source : string
        ; server : string
        } (** asks for its sign-in page *)
    | Mcp_sign_out of
        { source : string
        ; server : string
        }
    | Open_rename
    | Open_subagent_n of int
    (** Alt+1…9: the chat of the [n]th subagent (from 1) of the chat on
        show *)
    | Clock of Time_ns.t
    (** every second while [Model.ticking]: elapsed times, polling jobs *)
    | Picker_query of string
    | Picker_move of int
    | Picker_accept
    | Picker_choose of string (** an item's id, clicked *)
    | Dialog_input of string (** rename, login answers *)
    | Dialog_move of int (** login select options *)
    | Dialog_accept
    | Close_dialog (** no side effects, except cancelling a login *)
    | Login_choose of int (** a login select option, clicked *)
    | Start_login of string (** provider, with its default method *)
    | Logout of string (** provider *)
    | Cancel_subagent of string (** agent id *)
    | Retry_subagent of string
    | Kill_job of string (** job id *)
    | Inspect_job of string
    | Open_automations
    | Automation_edit of Automation_form.Action.t
    | Dequeue
    (** the last message queued for the composer's recipient back into the
        editor *)
    | Edit_queued of Recipient.t * Queued.Message.t (** back into the editor *)
    | Interrupt of string * string
    | Remove_queued of Recipient.t * Queued.Message.t
    | Remove_reminder of string (** by name, from the [/remind] picker *)
    | New_session_in of string
    (** a new session working in this directory (a worktree) *)
    | New_worktree (** its dialog: the session moves into the worktree *)
    | New_worktree_input of
        { field : New_worktree.Field.t
        ; text : string
        }
    | Open_worktree of
        { path : string
        ; new_session : bool
        } (** the session moves there, or a new one starts there *)
    | Ask_remove_worktree of string (** its path: confirmed first *)
    | Remove_worktree of { force : bool }
    (** the confirmation's answer; [force]: with uncommitted changes *)
    | Open_menu of Context_menu.t
    (** a session's or worktree's context menu (right-click, Shift+F10, the
        context menu key, a long press, the row's ⋯) *)
    | Open_field_menu of
        { field : Field_menu.Field.t
        ; anchor : Context_menu.Anchor.t
        }
    (** a text field's right-click: its menu, in the browser shell only *)
    | Field_menu_move of int (** ↑↓ in it *)
    | Field_menu_select of Field_menu.Item.t (** the pointer on an item *)
    | Field_menu_choose of Field_menu.Item.t option
    (** clicked, or Enter on the highlighted one ([None]); not disabled *)
    | Close_field_menu (** Esc, or a click outside: nothing done *)
    | Toggle_sidebar
    | Toggle_status_tray
    | Toggle_context_card
    (** the context ring's card: context, cost, compacting (tap; Esc
        closes) *)
    (** a phone's header: the tray with the thinking level, the mode, the
        status and the panels' toggles, under the header *)
    | Toggle_session_card
    (** the activity popover or the phone sheet *)
    | Session_card of Session_card.Action.t
    | Open_subagent_chat of string
    (** a subagent's chat (by agent id) in the session's place: its
        transcript, live, and the composer writes to it *)
    | Close_subagent_chat (** back to the session's own chat *)
    | Subagent_back
    | Subagent_fixed of Subagent_state.Fixed.t
    (** a subagent's chip or folder: says why it cannot change *)
    (** from a subagent's chat to its parent's (the session's for a
        top-level one) *)
    | Answer_confirm of
        { call_id : string
        ; agent_id : string option
        ; answer : Confirm_prompt.Answer.t
        } (** [Deny_with_reason] opens the reason's field *)
    | Confirm_reason_input of string
    | Send_confirm_reason (** deny with the reason typed *)
    | Cancel_confirm_reason (** back to the answers, nothing sent *)
    | Question of Question_dialog.Action.t (** the oldest [ask_user] dialog *)
    | Cycle_mode (** Alt+M: smart → full access *)
    | Add_image of Image.t
    | Remove_image of int
    | Paste_text of string
      (** a long paste into the composer ({!Prigh_ui.Pasted_text.is_long}):
          a chip *)
    | Forget_allowed_call of string option
    (** a line of the state's [allowed_calls], or all of them: smart mode
        judges it again *)
    | Remove_pasted of int
    | Undo_paste (** Ctrl+Z: the chips before the last came or went *)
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
    | Annotate_strokes of int (** the page's count, after each stroke *)
    | Annotate_undo
    | Annotate_clear
    | Annotate_save
    | Annotated of Image.t (** the image with the drawing on it *)
    | Show_toast of
        { text : string
        ; error : bool
        }
    | Dismiss_toast of int
    | Search_sessions of int
    (** the control centre's [Search_sessions_later] scheduled: the backend
        searches the messages unless the filter changed since *)
    | Update_ready
    (** from the page: a new build's service worker is installed, waiting for
        the page to reload into it *)
    | Apply_update (** the update notice's Reload *)
    | Dismiss_update (** the update notice's close: until the next page load *)
    | Sign_out
    | Set_accounts of
        { accounts : Accounts.Account.t list
        ; current : Accounts.Account.t option
        } (** the saved sign-ins, from the page *)
    | Open_accounts (** the account menu *)
    | Cycle_verbosity
    | Ui of Ui_event.t (** to a [render_ui] component *)
    | Toggle_fold of string
    (** a tool output's [Fold.key], clicked: shown in full, or folded again *)
    | Cycle_model of int (** through the scoped models, forwards or back *)
    | Cycle_thinking
    | Copy_last (** the last reply, to the clipboard *)
    | Close_btw
    | Dialog_toggle (** check or uncheck the highlighted scoped model *)
    | Toggle_scoped of string (** a model key, clicked *)
    | Dialog_complete (** a prompt's highlighted completion *)
    | Choose_suggestion of int (** a prompt's completion, clicked *)
    | Retry_connection
    | Reload_page of { keep_session : bool }
    | Scroll_chat of int
    | Jump_to_user_message of int
    | Jump_to of Jump.Target.t
    (** a landmark of the transcript (the rail or the jump list), loading the
        pages down to it first when it is not loaded *)
    | Jump_older
    (** from the page: Ctrl+↑ found none of the user's messages above, the
        previous one is not loaded *)
    | Open_jump_list (** Ctrl+J: the user's messages, a picker *)
    | Ask_trim of Jump.Target.t
    (** trim the context before this message of the user's (its "Trim
        everything before this", or Delete in the jump list): confirmed
        first *)
    | Show_trimmed of bool
    (** the messages trimmed from the context, above the divider, or folded
        again *)
    | Untrim
    (** the divider's Undo: what is trimmed before a message back ([/trim
        undo] brings back the latest trim, before or after a message) *)
    | Ask_delete_message of int
    (** this entry's "Delete": its message (a reply with its tool calls'
        results) out of the transcript and the context, at once *)
    | Ask_trim_after of int
    (** this entry's "Trim everything after this": confirmed first *)
    | Restore_hidden of Hidden.t
    (** back into the context: a deletion's toast's Undo *)
    | Restore_range of string
    (** a trim after a message's divider's Undo: the range of
        [State.hidden] with this {!Hidden.entry} *)
    | Show_hidden of
        { entry : string (** {!Hidden.entry} *)
        ; show : bool
        } (** a trim after a message's divider's Show (or Hide) *)
    | Chat_scrolled of { at_bottom : bool }
    (** from the page: the user scrolled the chat away from (or back to) its
        end *)
    | Jump_to_bottom
    | Run of string (** a slash command, e.g. from a button *)
    | Toggle_terminal
    | Close_terminal
    | New_shell (** after the shell exited or failed to start *)
    | Terminal_status of
        { key : string (** the [Terminal.Target.key] it is about *)
        ; status : Terminal.Status.t
        } (** from the page's widget *)
    | Files of Files.Action.t (** the file browser and the attachments *)
    | Code of Code_editor.Action.t (** the editor mode *)
    | Review of Code_review.Action.t
    (** the review page, comments and approvals *)
    | Review_pick of Review_picker.Which.t
    (** the review page's menu of what to review or compare with (again
        closes it) *)
    | Review_direct of bool
    | Compose_commit
    (** the review's commit box, with its selected files, else the approved
        ones with changes, else its file *)
    (** compare with the base itself ([true]) or since the merge base *)
    | Review_checkout
    (** check the branch reviewed read-only out into a worktree, recorded
        on the session (as [/worktree new] does), and review it there *)
    | Review_worktree of
        { path : string
        ; base : string option
        }
    (** the review page on the worktree at [path] (any worktree of any
        repository on the tool host), against [base] (default: its own, see
        [git_diff]); the slash form is [/review PATH [--base REV]]. For the
        sidebar's and the pickers' "Review changes" *)
    | Resize of Resize.Action.t
    (** a panel's handle dragged or moved with the keys, the window resized,
        the sizes kept in the browser *)
    | Load_older (** the page of the transcript before those loaded *)
    | Prefetch_session of string
    (** a session's path: the pointer rests on it in the sidebar *)
    | Load_output of string (** a [Fold] key: the whole of an elided output *)
    | Network of bool
    (** the browser's [online] (reconnect now) and [offline] events *)
    | Pr_filter of Pull_requests.Filter.t (** the [/pr] list's state *)
    | Pr_open of int (** a pull request, from the list *)
    | Pr_checkout of int
    | New_pr (** the create dialog, from the list (Esc goes back to it) *)
    | Pr_form of Pr_create.Action.t (** typed or toggled in it *)
    | Preview_accent of string
    (** a colour, while the settings' colour input is being dragged: shown,
        not saved ([Run "/accent #hex"] saves it) *)
    | Generate of Generate.Target.t
    (** ✦ Generate (Alt+G): the model drafts the field's text *)
    | Generate_stop (** Stop, or Esc while it drafts: what came stays *)
    | Generate_undo of Generate.Target.t
    (** the field's text from before its last draft *)
    | Git of Git_bar.Action.t (** the review page's git bar *)
  [@@deriving sexp_of]
end

module Model : sig
  type t =
    { connection : Connection.t
    ; generation : int
    ; drops : Drops.t
    ; hello : Hello_reply.t option
    ; saved_login : bool (** so signing out means something *)
    ; state : State.t option
    ; chat : Chat.t
    ; sessions : Session_summary.t list
    ; sessions_changes : int
      (** [sessions_changed] events with the changed entries applied *)
    ; sessions_asked : int
      (** [sessions_changes] when [list_sessions] was last sent: an answer
          to it is stale if a change came after *)
    ; models : Llm.t list
    ; auth : Auth_status.t list
    ; share_targets : string list
      (** the other users the user's logins can be shared with *)
    ; login_users : Login_usage.User.t list String.Map.t
      (** by login ref: who used the logins the user shares ([account_usage]) *)
    ; now : Time_ns.t option
    ; utc_offset : Time_ns.Span.t (** local time minus UTC *)
    ; browser_time_zone : string option (** IANA, once the page said *)
    ; narrow : bool
    ; desktop : bool
    (** under [prigh desktop], the desktop app: Quit prigh is offered *)
    ; origin : string option (** the page's, once known *)
    ; browser_shell : bool
    (** in the desktop app's browser window: the browser's context menus
        are hidden *)
    ; field_menu : Field_menu.t option
    (** a text field's context menu, over everything else *)
    ; draft : string
    ; cursor : int (** the caret's byte offset in [draft] *)
    ; completion : Completion.t option
    ; history : History.t
    ; images : Image.t list (** attached to the next prompt *)
    ; pasted : string list
      (** long texts pasted, sent with the next prompt as pasted texts
          ({!Prigh_ui.Pasted_text}): chips, not in [draft] *)
    ; paste_undo : Paste_undo.t option
      (** Ctrl+Z after a chip came or went ({!Paste_undo}) *)
    ; downsizing : Image.t list (** of [images], being made smaller *)
    ; queue : Queued.t
    ; agent_queues : Agent_queue.t list
      (** the background subagents' queues, those not empty *)
    ; confirms : Pending.Confirm.t list
    ; confirm_reason : string option
      (** the oldest confirmation's reason, while typing it ([r]) *)
    ; questions : Question_dialog.t list (** [ask_user] calls, oldest first *)
    ; dialog : Dialog.t option
    ; cancelled_login : string option
      (** the provider whose login we cancelled: its failure is expected *)
    ; toasts : Toast.t list
    ; next_toast : int
    ; update_ready : bool
      (** a new build is waiting ([Update_ready]): the notice offering to
          reload into it *)
    ; sidebar_open : bool
      (** the sessions sidebar beside the chat (a drawer on a phone); while
          reviewing it is hidden, and [review_drawer] shows it *)
    ; review_drawer : bool
      (** while reviewing on a wide page, the sessions sidebar shows as a
          drawer over the page (Ctrl+B); it goes when the review closes *)
    ; status_tray : bool
    ; context_card : bool (** tapped open: the context ring's card *)
      (** on a phone, the chat's "more" menu is open (the panels' toggles
          and the settings: {!Action.Toggle_status_tray}) *)
    ; scrolled_up : bool (** the chat is not following new output *)
    ; session_hits : Session_hits.t option
      (** the backend's search of the messages for the control centre's
          filter *)
    ; session_search : int (** counts the searches typed *)
    ; archived_open : bool (** the sidebar shows the archived sessions *)
    ; agents : Agents.t (** the subagents and jobs, per session *)
    ; verbosity : Prigh_ui.Verbosity.t
    ; folds : String.Set.t
      (** tool outputs ([Fold.key]s) toggled from how [verbosity] shows them *)
    ; ui : Ui_state.t (** the [render_ui] components', per session *)
    ; transcript_filter : Transcript_filter.t
      (** [/filter]: the kinds on show, a preference of this browser's *)
    ; config : Config.t option
    ; btw : Btw.t option
    ; btw_seq : int
    ; accounts : Accounts.Account.t list (** saved in this browser *)
    ; account : Accounts.Account.t option (** the one signed in *)
    ; users : string list option
      (** the users we may act as: [Some] for superusers *)
    ; terminal : Terminal.t
    ; skills : Skills.t (** for [/skill:]'s completion *)
    ; worktrees : Worktrees.t (** the session's, [/worktree]'s completion *)
    ; repo_worktrees : Repo_listings.t
      (** the repositories of the worktrees under the sidebar's sessions *)
    ; pending : In_flight.t (** what we wait on the backend for, on show *)
    ; marks : Session_marks.t (** the sidebar's selection *)
    ; notifications : Page_notify.t
    ; files : Files.t
    ; code : Code_editor.t
    ; review : Code_review.t
    ; review_memory : Review_memory.t
      (** what the review page compared last, per worktree (a
          preference) *)
    ; code_size : Code_size.t (** how large code shows in diffs (a preference) *)
    ; model_menu : Model_menu.t
      (** the model chip's menu: its tab, "Show more", the access menu *)
    ; presets : Model_preset.t list
    ; previous_presets : string list
    ; active_preset : string option
    ; favourite_models : string list
      (** starred in the model menu, oldest first (a preference) *)
    ; layout : Resize.t (** the panels' sizes *)
    ; paging : Paging.t (** how much of the transcript is loaded *)
    ; transcript_events : int
      (** events that changed the transcript: a page asked for before one
          of them may not have it *)
    ; chat_cache : Chat_cache.t
    ; jump : Jump.t
    ; trimmed : Trimmed.t
    ; outputs_loading : String.Set.t
    (** [Fold] keys of elided outputs being fetched whole *)
    ; session_gone : string option
    (** reconnected to a backend that no longer has this session: its
        transcript stays on show, read-only, until another is chosen *)
    ; want_temporary : bool option
    (** the Temporary chip, pressed: what it shows until the session is
        there *)
    ; leaving : Action.t option
    (** what would leave a temporary session that is still working: it
        waits for the [Leave_temporary] dialog *)
    ; leave_ok : bool (** while that action runs *)
    ; landing : bool
    (** the first message of a new session was just sent: the composer
        goes down to its place *)
    ; forges : Forges.t (** the user's git hosts *)
    ; backups : (Backup_status.t, string) Result.t option
    ; nix_gc : Nix_gc.t (** superusers': the Nix store *)
    ; usage : Usage_page.t (** the settings page's Usage *)
    ; adapters : Adapters_page.t (** the settings page's Engines *)
    ; memory : Memory_notes.t (** the settings page's Memory *)
    ; memory_limits : Memory_limits.t
      (** the settings page's Memory limit fields *)
    ; instructions : Instruction_notes.t
    (** the settings page's Custom instructions *)
    ; about_you : About_you.t (** the settings page's About you *)
    ; mcp : Mcp_page.t (** the settings page's MCP servers *)
    ; compact_at : Compact_at.t (** the settings page's "Compact at" *)
    ; archive_after : Archive_after.t (** the settings page's "Archive after" *)
    ; computer_keybind : Computer_keybind.t
      (** the settings page's "Stop keybind" *)
    ; computer_monitor_draft : string option
      (** the settings page's "Monitor" field while editing *)
    ; default_fields : Default_fields.t
      (** the settings page's New sessions fields *)
    ; switched_off : Switched_off.t
      (** what the settings' numbers were when switched off *)
    ; settings_section : Settings_section.t
    (* A phone's settings show the list of sections, not one of them. *)
    ; settings_home : bool
    (** the section the settings page shows (kept while the page is shut) *)
    ; return_to_settings : bool
    (** the login dialog showing was opened from the settings page: closing
        it goes back there *)
    ; theme : Theme.t (** the user's ([/theme], [/accent]) *)
    ; theme_preview : Theme.t option
      (** an accent being picked in the settings, shown but not saved *)
    ; prefs : Pref_sync.t
    ; generate : Generate.t (** the field being drafted by the model *)
    ; git_bar : Git_bar.t (** the review page's *)
    ; session_card : Session_card.t
    ; job_seq : int
    ; agent_jobs : Agents.Job.t list
    ; agent_poll : (int * Time_ns.t * bool) option
    ; subagent_chat : string option
      (** a subagent's transcript (its agent id) shows in the chat's place,
          read-only; per session *)
    }
  [@@deriving sexp_of]

  (** Only the composer's text, caret and completion and the time ([now])
      differ (each other field is the same value): the rest of the page
      looks the same at the same time. *)
  val same_but_composer : t -> t -> bool

  (** Only those and the transcript ([chat], [transcript_events],
      [chat_cache]) differ: what shows neither looks the same. *)
  val same_but_composer_and_transcript : t -> t -> bool

  (** The session's turn runs. *)
  val running : t -> bool

  (** The review is open on a wide page: focused on it and the chat beside
      it, without the sessions sidebar (Ctrl+B shows it as a drawer). *)
  val focused : t -> bool

  (** The sidebar is open beside the chat (not a drawer): it shows the
      session's status, which the header over the chat shows otherwise. *)
  val docked : t -> bool

  (** The sidebar is open as a drawer over the page: on a phone, or while
      [focused]. *)
  val drawer : t -> bool

  (** The sidebar is on screen, docked or as a drawer. *)
  val sidebar_shown : t -> bool

  (** A tool confirmation or an [ask_user] question is showing: it owns the
      keyboard, above any dialog. *)
  val waiting : t -> bool

  (** What the session's agent is doing ({!Chat.activity}), or that it
      waits for the user to approve a call or answer. *)
  val activity : t -> Prigh_ui.Activity.t

  (** {!activity} in the chat on show ({!shown_chat}): a subagent's in its
      chat. *)
  val shown_activity : t -> Prigh_ui.Activity.t

  (** The turn or background subagents or jobs run: the session is busy. *)
  val active : t -> bool

  (** A subagent or job is running, a transcript is being fetched, or a
      session still loading waits to ask for its transcript again: the page
      sends [Clock] every second. *)
  val ticking : t -> bool

  (** Who the composer writes to: the subagent whose chat is on show, else
      the main agent. *)
  val recipient : t -> Recipient.t
  val interrupt_target : t -> (string * string) option

  (** Names for transcript models, from the catalog and the states on show. *)
  val model_names : t -> string String.Map.t

  (** The subagent whose chat is on show. *)
  val shown_subagent : t -> Agents.Agent.t option

  (** The state of the chat on show: the session's, or in a subagent's chat
      the subagent's ({!Subagent_state}), which the chrome around the chat
      shows. *)
  val shown_state : t -> State.t option

  (** The transcript on show: the session's, or the subagent's (empty until
      it is fetched). *)
  val shown_chat : t -> Chat.t

  (** How messages' times read: in [utc_offset], relative to [now]'s day. *)
  val message_time : t -> Message_time.t

  (** What the model images go to (switched to, or the session's) accepts
      per image ({!Image_size.default_limit} when the backend does not say). *)
  val image_limit : t -> Llm.Image_limit.t

  (** Whether each of [images] fits {!image_limit}: checked again as the
      model changes. *)
  val image_verdicts : t -> Image_size.Verdict.t list

  (** The completion popup when it has something to show. *)
  val popup : t -> Completion.t option

  (** How tool outputs fold in the transcripts. *)
  val fold : t -> Fold.t

  (** Where the transcript's entries are in the context. *)
  val message_index : t -> Message_index.t

  (** The entry the context starts with, of those loaded: nothing before it
      to trim. *)
  val context_start : t -> int

  (** What entry [n]'s context menu offers: the user's messages and the
      replies that are messages of the context (not deliveries, notes or a
      reply still streaming). *)
  val message_menu : t -> int -> Context_menu.Message.t option

  (** What the panels' sizes depend on. *)
  val shown : t -> Resize.Shown.t

  (** The theme on show: the one highlighted in the [/theme] or [/accent]
      picker, or being previewed, else the user's. *)
  val look : t -> Theme.t

  (** Why the backend keeps a session asked to be deleted, if it does. *)
  val kept_from_deletion : t -> Session_summary.t -> string option

  (** The sessions that confirming the deletion of [target] deletes: those
      the backend keeps are not asked for. *)
  val to_delete : t -> Dialog.Delete_target.t -> Session_summary.t list

  (** Where deleting [target] moves us when it deletes the session we are in:
      the next session down the sidebar not being deleted, else the nearest
      above, else a new session. *)
  val moving_to : t -> Dialog.Delete_target.t -> Switch_to.t option
end

(** The session model's thinking settings ([Thinking.all] before the state
    comes). *)
val thinking_options : Model.t -> string list

(** A picker's detail for a setting: for the provider's default, the level
    the provider picks when the model says. *)
val thinking_detail : Llm.t option -> string -> string

(** A token count in a few characters: [200k], [1.2M]. *)
val compact_tokens : int -> string

(** The model menu's "Show more" row's id. *)
val more_id : string

(** The models the model menu offers ({!Model_menu.offered}). *)
val current_preset : Model.t -> Model_preset.t option
val offered_models : Model.t -> Llm.t list

(** Whether the user signed in as a superuser. *)
val superuser : Model.t -> bool
val reconnect_fields : Model.t -> (string * Json.t) list

(** The backend deploys the composer engine ([hello]'s [engines] feature):
    Settings shows Engines. *)
val composer_engine : Model.t -> bool

(** Whether the session is temporary ([State.temporary]). *)
val temporary : Model.t -> bool

(** A session with nothing in it yet: the new-session screen. *)
val fresh : Model.t -> bool

(** A send for the visible chat still awaits a reply or reconciliation. *)
val composer_sending : Model.t -> bool

(** What new sessions can run on ([hello]'s engines and adapters). *)
val deployed : Model.t -> Deployed_engines.t

(** The session's engine and adapter, as a choice of [/new]. *)
val current_choice : Model.t -> Deployed_engines.Choice.t option

(** A choice of the model menu's engine menu: [hint] is its health on the
    session's host (from Settings → Engines' [list_adapters]) or what it is;
    [trouble] when that says it cannot run. *)
module Engine_option : sig
  type t =
    { choice : Deployed_engines.Choice.t
    ; hint : string
    ; trouble : bool
    ; current : bool
    }
end

(** The model menu's engine menu: what this session can switch to (a fresh
    one: what a new session can run on), this one's first; none when there
    is nothing else. *)
val engine_options : Model.t -> Engine_option.t list

(** Why the engine cannot change while a run goes on. *)
val engine_busy : string

(** What the Temporary chip shows: the session's kind, or the one asked
    for. *)
val temporary_shown : Model.t -> bool

val child_sessions : Model.t -> State.Session_node.t list
val init : Model.t
val update : Model.t -> Action.t -> Model.t * Command.t list

(** The first clause of the state's [no_host], capitalised: "No tool host
    connected". *)
val no_host_headline : string -> string

(** The control centre's root rows for its filter, as it lists them. *)
val control_rows : Model.t -> Control_centre.t -> Control_centre.Row.t list
