open! Core

module Target = struct
  type t =
    | Editor of { cursor : int }
    | Field
    | Multiline
    | Control
    | Session of string
    | Worktree of
        { session : string
        ; path : string
        }
    | Terminal
    | Files
    | Review
    | Code
    | Resize of Resize.Handle.t
    | Settings_tab
    | Message of int
    | Page
  [@@deriving sexp_of]
end

type t =
  { key : string
  ; code : string
  ; shift : bool
  ; alt : bool
  ; ctrl : bool
  ; meta : bool
  ; selection : bool
  ; target : Target.t
  }
[@@deriving sexp_of]

let help =
  [ "Enter", "send; while running, steer the agent"
  ; ( "Ctrl+Enter / ⌘+Enter"
    , "send exactly what is typed, ignoring the completion popup" )
  ; "Alt+Enter", "queue a follow-up for after the run"
  ; "Shift+Enter", "new line"
  ; "Esc", "stop the run; close a dialog, popup or side answer"
  ; "↑ ↓", "earlier prompts (in an empty editor or its first line)"
  ; "Alt+↑", "take the last queued message back into the editor"
  ; "Tab", "complete a /command, its argument, an @path or a #snippet"
  ; ( "!cmd"
    , "run a shell command (!!cmd: not added to the context; !&cmd: as a \
       background job)" )
  ; ( "Ctrl+L"
    , "the model chip's menu: models by provider, their reasoning and the \
       access mode" )
  ; ( "← → / ↑ ↓ (in the model menu)"
    , "← → the previous or next provider (or the favourites); ↑ ↓ the models; \
       Enter switches, Esc closes" )
  ; "Alt+1…9 (in the model menu)", "switch to the list's Nth model"
  ; "Alt+F (in the model menu)", "star or unstar the highlighted model"
  ; ( "Alt+E (in the model menu)"
    , "pick the session's engine (Codex, Claude Code, …), as its foot's engine \
       menu does" )
  ; ( "↑ ↓ / Enter / Esc (a chip's menu)"
    , "move / choose / close it; type to filter the models or hosts" )
  ; ( "Tab (a chip's menu; ← → in the host's)"
    , "the next chip's menu (host, model)" )
  ; "Ctrl+P / Alt+P", "next / previous scoped model (/scoped-models)"
  ; "Alt+T", "cycle the thinking level"
  ; "Alt+M", "cycle the mode: smart → full access (/mode)"
  ; "Alt+N", "insert a snippet at the caret: a list to filter (/snippet)"
  ; "Ctrl+O", "cycle the transcript verbosity"
  ; ( "↑ ↓ / Space / Enter / Esc (transcript filter)"
    , "the filter's menu (/filter, Ctrl+K, a phone's ⋯): choose a kind, show \
       or hide it, keep the filter, or put back the one it opened with" )
  ; "Ctrl+X", "copy the last reply (when nothing is selected)"
  ; ( "Ctrl+↑ / Ctrl+↓"
    , "previous / next of your messages in the transcript (loading earlier \
       ones)" )
  ; ( "Ctrl+J"
    , "jump to one of your messages: a list to filter (or the marks at the \
       transcript's left edge)" )
  ; ( "Delete (in the jump list)"
    , "trim the model's context before the highlighted message (confirmed \
       first; /trim undo brings it back)" )
  ; "PageUp / PageDown", "scroll the transcript"
  ; ( "Ctrl+K"
    , "the control centre (also the sidebar's Search): search the sessions \
       (their titles and messages), the settings, their values and the \
       commands" )
  ; ( "↑ ↓ / Enter / Backspace / Esc (the control centre)"
    , "move / open the session or setting, or set the value / back from a \
       setting's values to the list (in an empty filter) / close it" )
  ; ( "Alt+Enter / Alt+R / Delete (/worktree)"
    , "start a new session in the highlighted worktree / review its changes / \
       remove it" )
  ; ( "A (on a session)"
    , "archive or unarchive it (archived sessions are listed last, muted)" )
  ; ( "Alt+E"
    , "the editor mode: edit the session's files beside the chat (also /edit \
       [path], the file browser's Edit)" )
  ; "Ctrl+S / ⌘+S (editor)", "save the file"
  ; ( "Ctrl+P / ⌘+P (editor)"
    , "go to file: fuzzy search over every file under the session's directory" )
  ; "Ctrl+F / ⌘+F (editor)", "find (and replace) in the file"
  ; "Ctrl+G (editor)", "go to line"
  ; ( "Ctrl+L / ⌘+L (in the editor's text)"
    , "ask about the selection: attach it to the composer as path:L1–L2" )
  ; ( "Ctrl+I / ⌘+I (in the editor's text)"
    , "ask about the selection in a box under its lines (Enter sends, Esc \
       closes)" )
  ; "Swipe left / right (editor, a phone)", "the next or previous open file"
  ; "Ctrl+B / ⌘+B (editor, wide window)", "show or hide the file tree"
  ; "Alt+C (editor, wide window)", "show or hide the chat beside the editor"
  ; "Alt+PageDown / Alt+PageUp (editor)", "the next or previous open file"
  ; "Alt+W (editor)", "close the file"
  ; "Esc (editor, outside the text)", "back to the chat"
  ; ( "P (on a session)"
    , "pin it to the top of the sidebar, or unpin it (pinned sessions are \
       never archived for being idle)" )
  ; ( "Shift+F10 / ContextMenu (on a session or worktree)"
    , "its menu: open, rename, fork, new worktree, review, files, terminal, \
       pull request, copy, delete or remove (also right-click, a long press or \
       its ⋯)" )
  ; ( "Shift+F10 / ContextMenu (on a message)"
    , "its menu: copy, trim everything before or after it, delete it (also \
       right-click or a long press, at the pointer; with text selected, \
       right-click is the browser's, to copy it; on a phone, its Select text \
       selects its words)" )
  ; ( "Shift+F10 / ContextMenu (in a text field, the desktop app's browser \
       window)"
    , "its menu: cut, copy, paste, select all (also right-click; ↑ ↓ move, \
       Enter chooses, Esc closes); the browser's own menus are hidden there" )
  ; ( "Shift+F10 / ContextMenu (in the terminal, the desktop app's browser \
       window)"
    , "its menu: copy the selection, paste, select all (also right-click)" )
  ; ( "Ctrl+click / ⌘+click, Shift+click (a session)"
    , "select it, or the range from the last one (from the session on show at \
       first); the bar under the list archives or deletes them; a middle click \
       opens it in a new window" )
  ; ( "Space (selecting)"
    , "mark a session (Shift: the range from the last one); Delete deletes the \
       marked ones, Esc stops selecting" )
  ; ( "Ctrl+Q / ⌘+Q (desktop app)"
    , "quit prigh: its window and this machine's tool host (/quit)" )
  ; "Ctrl+B", "show or hide the sidebar (while reviewing, over the review)"
  ; ( "Ctrl+,"
    , "settings: notifications, transcript detail, your account (/settings)" )
  ; ( "← → / ↑ ↓ (on a panel's edge)"
    , "resize the panel (Shift: faster; Home / End: smallest / largest; Enter: \
       the default size); or drag the edge, double-click to reset" )
  ; ( "Esc (the context ring's card open)"
    , "close the card (the ring by the paperclip: context, cost, Compact)" )
  ; ( "Alt+1…9"
    , "open the chat of subagent N of this chat (the session card lists them)" )
  ; ( "Enter / Alt+Enter (in a subagent's chat)"
    , "write to it: at its next step / when it ends its turn while it runs; \
       once it has finished, it carries on with your message (/agents steer N \
       TEXT sends one from anywhere)" )
  ; "Alt+↑ (in a subagent's chat)", "take its last queued message back"
  ; "Esc (in a subagent's chat)", "back to its parent's chat"
  ; ( "Ctrl+Z / ⌘+Z (in the message box)"
    , "right after a long paste became a chip, or a chip was removed: undo \
       that (otherwise the box's own undo); Ctrl+Shift+Z, ⌘+Shift+Z or Ctrl+Y \
       redoes it" )
  ; ( "Ctrl+Shift+V / ⌘+Shift+V (in the message box)"
    , "paste a long text into the box as text; a plain paste of over 2,000 \
       characters or 40 lines becomes a Pasted text chip, sent whole with the \
       message (its dialog: Insert as text, Remove)" )
  ; ( "Ctrl+Shift+O"
    , "a new temporary session (/temporary): not saved or listed, deleted when \
       you leave it; on the new-session screen, its Temporary chip" )
  ; ( "Ctrl+Shift+F"
    , "open or close the file browser (/files): ↑↓ select, Enter opens, \
       Backspace goes up, F2 renames, Delete deletes, Esc closes" )
  ; ( "Alt+R"
    , "open or close the review page (/review): the changes file by file, \
       beside the chat" )
  ; "→ / ← (reviewing; also ] [, n p, j k)", "the next / previous changed file"
  ; ( "Space (reviewing)"
    , "approve the file and go on to the next one not approved (also a); on an \
       approved file, take the approval back" )
  ; ( "x / Shift+X (reviewing)"
    , "select the file in the list, or unselect it; select every file from the \
       last selected (also Ctrl+click, Shift+click)" )
  ; ( "Shift+F10 / Shift+C (reviewing)"
    , "the menu of the selected files (else the file): approve, stage, commit, \
       copy; commit them (else the approved files)" )
  ; ( "c / e / v / s (reviewing)"
    , "comment on the code selected (drag across it, in the review or a \
       changed file's preview); edit or comment; the whole file or the \
       changes; send the new comments to prigh" )
  ; ( "r / b / d (reviewing)"
    , "choose what to review (a worktree, or a branch read-only); what to \
       compare it with (a branch, tag, commit or any revision typed); since \
       the merge base or directly" )
  ; ( "l / Shift+L (reviewing)"
    , "what changed since your latest action on the file (or the hunks again); \
       choose the action it compares with: Latest follows your newest" )
  ; ( "Shift+J / Shift+K (reviewing)"
    , "the next / previous change, past the file's last or first: the next / \
       previous file (on a phone, the bar's ↓ ↑)" )
  ; ( "w / + / - (reviewing)"
    , "wrap the file's long lines (continuing under their indent) or scroll \
       them sideways; code in diffs bigger / smaller (on a phone: the file's \
       Aa)" )
  ; ( "Esc (reviewing)"
    , "close the display options, drop the comment, the selected code, the \
       selected files, then close the review" )
  ; ( "Enter / Ctrl+S (reviewing)"
    , "add the comment or reply (Shift+Enter: a new line); save the file being \
       edited" )
  ; ( "Ctrl+`"
    , "open or close the terminal (/terminal); in it, every other key goes to \
       the shell but Ctrl+Shift+C (copy the selection) and Ctrl+Shift+V \
       (paste). On a touch screen a bar over the keyboard has Esc, Tab, Ctrl \
       and Alt (tap: the next key; double-tap: locked), the arrows (held: \
       repeat), | ~ / - and Home, End, PgUp, PgDn" )
  ; ( "Esc (in a pull request)"
    , "back to the list it was opened from (/pr); Enter closes it" )
  ; ( "Alt+G (a pull request, commit message, branch or session name)"
    , "✦ Generate: the model drafts it from the changes, the commits and the \
       session (Esc stops, keeping what came; Undo puts the text back)" )
  ; ( "Ctrl+Enter / Esc (the review's commit message)"
    , "commit the files listed above it; close the commit, keeping the message"
    )
  ; ( "Ctrl+Enter (in a dialog's text box)"
    , "accept the dialog, e.g. create the pull request (Enter is a new line)" )
  ; "Tab (in /scoped-models)", "check or uncheck the highlighted model"
  ; ( "↑↓ ←→ Home End (settings' sections)"
    , "show the previous / next section, or the first / last (/settings \
       SECTION opens at one)" )
  ; ( "Middle click (a session in the sidebar)"
    , "open it in a new window (its menu's Open in new window)" )
  ; "Delete (in /remind's list)", "remove the highlighted reminder"
  ; ( "y / a / n / r (confirmation)"
    , "allow once, always allow (its rules, this session), deny, deny saying \
       why; Enter allows, Esc denies" )
  ; ( "↑↓ Space ←→ (question)"
    , "choose, pick, previous / next question; type for your own answer; Enter \
       accepts, Esc declines" )
  ]
;;

let browser =
  [ ( "Ctrl+C / Ctrl+V / Ctrl+Z"
    , "copy, paste, undo: the browser's (Esc stops a run)" )
  ; "Ctrl+F", "find in the page, which has the whole transcript"
  ; ( "Ctrl+T / Ctrl+N / Ctrl+W"
    , "the browser's tabs and windows: Alt+T cycles thinking" )
  ; "Ctrl+R", "reload: the session comes back (?session=); Tab completes @paths"
  ; "Ctrl+G", "no $EDITOR in a browser: edit here (Shift+Enter for new lines)"
  ]
;;

let plain t = not (t.shift || t.alt || t.ctrl || t.meta)
let command t = (t.ctrl || t.meta) && not (t.alt || t.shift)
let ctrl_only t = t.ctrl && not (t.alt || t.shift || t.meta)
let alt_only t = t.alt && not (t.ctrl || t.shift || t.meta)

(* Option+letter types a symbol on a Mac: match the physical key. *)
let alt_letter t letter =
  alt_only t && String.equal t.code ("Key" ^ String.uppercase letter)
;;

let on_control t =
  match t.target with
  | Control | Settings_tab -> true
  | Editor _
  | Field
  | Multiline
  | Session _
  | Worktree _
  | Terminal
  | Files
  | Review
  | Code
  | Resize _
  | Message _
  | Page -> false
;;

let on_settings_tab t =
  match t.target with
  | Settings_tab -> true
  | _ -> false
;;

(* Ctrl+` by the key's position, whatever the layout types there. *)
let terminal_toggle t = ctrl_only t && String.equal t.code "Backquote"

let menu_key t =
  String.equal t.key "ContextMenu"
  || (String.equal t.key "F10" && t.shift && not (t.ctrl || t.alt || t.meta))
;;

(* The review page's keys; [r], [b] and [d] choose what it compares, [L]
   what its file's since-view does. *)
let review_key (m : App.Model.t) t : App.Action.t option =
  match t.key with
  | "r" when plain t -> Some (Review_pick Target)
  | "b" when plain t -> Some (Review_pick Base)
  | "L" when t.shift && not (t.alt || t.ctrl || t.meta) ->
    Option.map m.review.current ~f:(fun path ->
      App.Action.Review_pick (Since path))
  | "d" when plain t ->
    Option.map m.review.diff ~f:(fun d ->
      App.Action.Review_direct (not d.direct))
  | "C" when t.shift && not (t.alt || t.ctrl || t.meta) -> Some Compose_commit
  | ("+" | "=") when not (t.alt || t.ctrl || t.meta) -> Some (Code_size 1)
  | "-" when plain t -> Some (Code_size (-1))
  | _ when menu_key t ->
    let paths =
      match Code_review.marked m.review with
      | [] -> Option.to_list m.review.current
      | marked -> marked
    in
    Option.map (List.hd paths) ~f:(fun first ->
      App.Action.Open_menu
        { target = Review_files paths
        ; anchor = Element (Code_review.file_dom_id first)
        })
  | _ ->
    Code_review.key m.review ~key:t.key ~shift:t.shift ~ctrl:t.ctrl ~alt:t.alt
    |> Option.map ~f:(fun a -> App.Action.Review a)
;;

let field_menu_key t : App.Action.t option =
  match t.key with
  | "Escape" | "Tab" -> Some Close_field_menu
  | "ArrowUp" -> Some (Field_menu_move (-1))
  | "ArrowDown" -> Some (Field_menu_move 1)
  | "Enter" | " " -> Some (Field_menu_choose None)
  | _ -> None
;;

let dialog_key (dialog : Dialog.t) t : App.Action.t option =
  match t.key, dialog with
  | "Escape", _ -> Some Close_dialog
  | ("ArrowUp" | "ArrowLeft"), Settings when plain t && on_settings_tab t ->
    Some (Settings_move Prev)
  | ("ArrowDown" | "ArrowRight"), Settings when plain t && on_settings_tab t ->
    Some (Settings_move Next)
  | "Home", Settings when plain t && on_settings_tab t ->
    Some (Settings_move First)
  | "End", Settings when plain t && on_settings_tab t ->
    Some (Settings_move Last)
  | " ", Filter _ when plain t -> Some (Filter_press None)
  | "Backspace", Control { options = Some o; _ }
    when plain t && String.is_empty (Picker.query o.picker) -> Some Control_back
  | ("k" | "K"), Control _ when command t -> Some Close_dialog
  | ( "ArrowUp"
    , ( Picker _
      | Filter _
      | Popover _
      | Review_pick _
      | Login _
      | Scoped_models _
      | Prompt _
      | Pulls _
      | Control _ ) ) -> Some (Dialog_move (-1))
  | ( "ArrowDown"
    , ( Picker _
      | Filter _
      | Popover _
      | Review_pick _
      | Login _
      | Scoped_models _
      | Prompt _
      | Pulls _
      | Control _ ) ) -> Some (Dialog_move 1)
  | ( "PageUp"
    , ( Picker _
      | Popover _
      | Review_pick _
      | Scoped_models _
      | Pulls _
      | Control _ ) ) -> Some (Dialog_move (-8))
  | ( "PageDown"
    , ( Picker _
      | Popover _
      | Review_pick _
      | Scoped_models _
      | Pulls _
      | Control _ ) ) -> Some (Dialog_move 8)
  (* In the model's menu ← → go along the rail of providers, Alt+1…9 picks
     the list's Nth, Alt+F stars the highlighted; Option+digit types a
     symbol on a Mac, so the physical key. *)
  | ("ArrowLeft" | "ArrowRight"), Popover { chip = Model; picker }
    when plain t && String.is_empty (Picker.query picker) ->
    Some (Model_menu_step (if String.equal t.key "ArrowLeft" then -1 else 1))
  | _, Popover { chip = Model; _ }
    when alt_only t
         && String.is_prefix t.code ~prefix:"Digit"
         && not (String.equal t.code "Digit0") ->
    Option.map
      (Int.of_string_opt (String.drop_prefix t.code 5))
      ~f:(fun n -> App.Action.Model_menu_nth n)
  | _, Popover { chip = Model; _ } when alt_letter t "f" ->
    Some (Toggle_favourite None)
  | _, Popover { chip = Model; _ } when alt_letter t "e" ->
    Some Model_menu_engine_picker
  (* In the model's filter ← → move the caret once something is typed. *)
  | ("ArrowLeft" | "ArrowRight"), Popover { picker; _ }
    when plain t && String.is_empty (Picker.query picker) ->
    Some (Chip_step (if String.equal t.key "ArrowLeft" then -1 else 1))
  | ("l" | "L"), Popover _ when command t -> Some (Open_chip Model)
  | "Tab", Popover _ when not (t.alt || t.ctrl || t.meta) ->
    Some (Chip_step (if t.shift then -1 else 1))
  | "Delete", Picker { kind = Reminders; picker } when plain t ->
    Option.map (Picker.selected_item picker) ~f:(fun (item : Picker.Item.t) ->
      App.Action.Remove_reminder item.id)
  | "Delete", Picker { kind = Jump; picker } when plain t ->
    Option.bind (Picker.selected_item picker) ~f:(fun (item : Picker.Item.t) ->
      match Jump.Target.of_string item.id with
      | Some ((Entry _ | Message _) as target) ->
        Some (App.Action.Ask_trim target)
      | Some Trimmed | None -> None)
  | "Delete", Picker { kind = Worktrees _; picker } when plain t ->
    Option.map (Picker.selected_item picker) ~f:(fun (item : Picker.Item.t) ->
      App.Action.Ask_remove_worktree item.id)
  | _, Picker { kind = Worktrees _; picker } when alt_letter t "r" ->
    Option.map (Picker.selected_item picker) ~f:(fun (item : Picker.Item.t) ->
      App.Action.Review_worktree { path = item.id; base = None })
  | "Enter", Picker { kind = Worktrees _; picker } when alt_only t ->
    Option.map (Picker.selected_item picker) ~f:(fun (item : Picker.Item.t) ->
      App.Action.Open_worktree { path = item.id; new_session = true })
  | _, Pr_create _ when alt_letter t "g" -> Some (Generate Pr)
  | _, New_worktree _ when alt_letter t "g" -> Some (Generate Worktree_branch)
  | _, Rename _ when alt_letter t "g" -> Some (Generate Session_title)
  | "Tab", Scoped_models _ when not t.shift -> Some Dialog_toggle
  | "Tab", Prompt { suggestions = _ :: _; _ } when not t.shift ->
    Some Dialog_complete
  | "Enter", _
    when (match t.target with
          | Multiline -> t.ctrl || t.meta
          | _ -> not t.shift)
         && not (on_control t) -> Some Dialog_accept
  | _ -> None
;;

let first_line text ~cursor = not (String.mem (String.prefix text cursor) '\n')

let last_line text ~cursor =
  not (String.mem (String.drop_prefix text cursor) '\n')
;;

(* Only right after a chip came or went: otherwise the textarea's own undo. *)
let paste_step (m : App.Model.t) t : App.Action.t option =
  let shortcut = (t.ctrl || t.meta) && not t.alt in
  let can step =
    Option.exists m.paste_undo ~f:(fun u ->
      Option.is_some (step u ~pasted:m.pasted ~draft:m.draft))
  in
  match String.lowercase t.key with
  | "z" when shortcut && (not t.shift) && can Paste_undo.undo -> Some Undo_paste
  | "z" when shortcut && t.shift && can Paste_undo.redo -> Some Redo_paste
  | "y" when t.ctrl && (not (t.shift || t.alt || t.meta)) && can Paste_undo.redo
    -> Some Redo_paste
  | _ -> None
;;

let editor_key (m : App.Model.t) t ~cursor : App.Action.t option =
  match t.key, App.Model.popup m with
  | _ when Option.is_some (paste_step m t) -> paste_step m t
  | "ArrowUp", Some _ when plain t -> Some (Complete_move (-1))
  | "ArrowDown", Some _ when plain t -> Some (Complete_move 1)
  | "Tab", Some _ when plain t -> Some (Complete_accept { run = false })
  | "Enter", Some _ when plain t -> Some (Complete_accept { run = true })
  | "Escape", Some _ -> Some Complete_close
  | "Enter", _ when command t -> Some Send
  | "Enter", _ when t.shift || t.ctrl || t.meta -> None
  | "Enter", _ when t.alt -> Some Send_follow_up
  | "Enter", _ -> Some Send
  | "Escape", _ when m.context_card -> Some Toggle_context_card
  | "Escape", _ when Option.is_some m.btw -> Some Close_btw
  | "Escape", _ when App.Model.running m -> Some Abort
  | "ArrowUp", None
    when plain t
         && first_line m.draft ~cursor
         && Option.is_some (History.older m.history ~draft:m.draft) ->
    Some History_older
  | "ArrowDown", None
    when plain t && History.browsing m.history && last_line m.draft ~cursor ->
    Some History_newer
  | "PageUp", None when plain t -> Some (Scroll_chat (-1))
  | "PageDown", None when plain t -> Some (Scroll_chat 1)
  | _ -> None
;;

(* Alt+digit: a subagent's chat (the TUI's keys). Only Alt alone: AltGr is
   Ctrl+Alt on Windows, and macOS's Option types characters, which are left
   to it. *)
let agents_key (m : App.Model.t) t : App.Action.t option =
  let alt = t.alt && not (t.ctrl || t.meta || t.shift) in
  match t.key with
  | ("1" | "2" | "3" | "4" | "5" | "6" | "7" | "8" | "9") when alt ->
    let n = Int.of_string t.key in
    Option.some_if
      (n <= List.length (App.child_sessions m)
       || n <= List.length (Agents.children m.agents m.subagent_chat))
      (App.Action.Open_subagent_n n)
  | _ -> None
;;

(* On a panel's edge: the arrows along it move it (Shift: four times as
   far). *)
let resize_key h t : Resize.Action.t option =
  let module H = Resize.Handle in
  let steps = if t.shift then 4 else 1 in
  let move by = Some (Resize.Action.Nudge (h, by * steps * H.grows h)) in
  if t.ctrl || t.alt || t.meta
  then None
  else (
    match t.key, H.vertical h with
    | "ArrowLeft", true | "ArrowUp", false -> move (-1)
    | "ArrowRight", true | "ArrowDown", false -> move 1
    | "Home", _ -> Some (Smallest h)
    | "End", _ -> Some (Largest h)
    | "Enter", _ -> Some (Reset h)
    | _ -> None)
;;

let session_key (m : App.Model.t) t id : App.Action.t option =
  let session f =
    List.find m.sessions ~f:(fun s -> String.equal s.id id) |> Option.map ~f
  in
  match t.key with
  | _ when menu_key t ->
    session (fun s ->
      App.Action.Open_menu
        { target = Session s.path; anchor = Element (Session_list.dom_id s.id) })
  | "ArrowDown" when plain t -> Some (Session_nav { from = id; by = 1 })
  | "ArrowUp" when plain t -> Some (Session_nav { from = id; by = -1 })
  (* Space clicks the row's button, as Enter would. *)
  | "Enter" when m.marks.selecting && not (t.ctrl || t.alt || t.meta) ->
    session (fun s ->
      App.Action.Mark_session { path = s.path; range = t.shift })
  | "Enter" when plain t -> session (fun s -> App.Action.Switch_session s.path)
  | ("Delete" | "Backspace") when plain t ->
    session (fun s -> App.Action.Ask_delete s.path)
  | ("a" | "A") when not (t.ctrl || t.alt || t.meta) ->
    session (fun s ->
      App.Action.Set_archived { path = s.path; archived = not s.archived })
  | ("p" | "P") when not (t.ctrl || t.alt || t.meta) ->
    session (fun s ->
      App.Action.Set_pinned
        { path = s.path; pinned = not (Session_list.is_pinned s) })
  | "Escape" when m.marks.selecting -> Some (Select_sessions false)
  | "Escape" -> Some Leave_sidebar
  | _ -> None
;;

(* A worktree's row: its menu; ↑↓ go on through the sessions. *)
let worktree_key (m : App.Model.t) t ~session ~path : App.Action.t option =
  match List.find m.sessions ~f:(fun s -> String.equal s.id session) with
  | None -> None
  | Some s ->
    (match t.key with
     | _ when menu_key t ->
       Some
         (Open_menu
            { target = Worktree { session = s.path; path }
            ; anchor = Element (Context_menu.worktree_dom_id ~session path)
            })
     | "ArrowDown" when plain t -> Some (Session_nav { from = session; by = 1 })
     | "ArrowUp" when plain t -> Some (Session_nav { from = session; by = 0 })
     | ("Delete" | "Backspace") when plain t -> Some (Ask_remove_worktree path)
     | "Escape" -> Some Leave_sidebar
     | _ -> None)
;;

(* y/Enter allow, a always (when offered), n/Esc deny, r a reason; while
   typing the reason, Enter sends it and Esc goes back. *)
let confirm_key (m : App.Model.t) (c : Prigh_protocol.Pending.Confirm.t) t
  : App.Action.t option
  =
  let answer answer =
    Some
      (App.Action.Answer_confirm
         { call_id = c.call_id; agent_id = c.agent_id; answer })
  in
  let letter = not (t.ctrl || t.meta || t.alt) in
  let offered answer =
    List.exists (Prigh_ui.Confirm_prompt.answers c) ~f:(fun (a, _, _) ->
      Prigh_ui.Confirm_prompt.Answer.equal a answer)
  in
  match m.confirm_reason, t.key with
  | Some _, "Enter" when plain t && not (on_control t) ->
    Some Send_confirm_reason
  | Some _, "Escape" -> Some Cancel_confirm_reason
  | Some _, _ -> None
  | None, "Enter" when plain t && not (on_control t) -> answer Allow
  | None, "Escape" -> answer Deny
  | None, ("y" | "Y") when letter -> answer Allow
  | None, ("a" | "A") when letter && offered Always -> answer Always
  | None, ("n" | "N") when letter -> answer Deny
  | None, ("r" | "R") when letter -> answer Deny_with_reason
  | None, _ -> None
;;

(* A character, not a named key like [ArrowUp]. *)
let typed key =
  String.length key = 1
  || ((not (String.is_empty key)) && Char.to_int key.[0] >= 0x80)
;;

(* ↑↓ rows, ←→ questions, Space picks, typing goes to the own answer (its
   field, once focused, types itself), Enter accepts, Esc declines. *)
let question_key t : Question_dialog.Action.t option =
  let field =
    match t.target with
    | Field | Multiline -> true
    | Editor _
    | Control
    | Settings_tab
    | Session _
    | Worktree _
    | Terminal
    | Files
    | Review
    | Code
    | Resize _
    | Message _
    | Page -> false
  in
  match t.key with
  | "Escape" -> Some Decline
  | "Enter" when plain t && not (on_control t) -> Some Accept
  | "ArrowUp" when plain t -> Some Up
  | "ArrowDown" when plain t -> Some Down
  | "ArrowLeft" when plain t && not field -> Some Prev
  | "ArrowRight" when plain t && not field -> Some Next
  | _ when field || on_control t || t.ctrl || t.meta || t.alt -> None
  | " " -> Some Toggle
  | "Backspace" -> Some Backspace
  | key when typed key -> Some (Insert key)
  | _ -> None
;;

(* Code is selected and no field has the keys. *)
let commenting (m : App.Model.t) t =
  Option.is_some m.review.selection
  && Option.is_none m.review.draft
  &&
  match t.target with
  | Page | Message _ | Files | Review -> true
  | Editor _
  | Field
  | Multiline
  | Settings_tab
  | Control
  | Session _
  | Worktree _
  | Terminal
  | Code
  | Resize _ -> false
;;

(* The editor mode's keys, from anywhere on its page (the editor's own keys
   are CodeMirror's). *)
let code_key (m : App.Model.t) t : App.Action.t option =
  let code a = Some (App.Action.Code a) in
  match t.key with
  | ("s" | "S") when command t -> code Save
  | ("p" | "P") when command t -> code Find_file
  | ("g" | "G") when ctrl_only t -> code Goto_open
  | ("l" | "L") when command t && not t.shift ->
    (match t.target with
     | Code -> code Ask
     | _ -> None)
  | ("i" | "I") when command t && not t.shift ->
    (match t.target with
     | Code -> code Ask_inline
     | _ -> None)
  | ("b" | "B") when command t && not m.narrow -> code Toggle_tree
  | _ when alt_letter t "c" && not m.narrow -> code Toggle_chat
  | _ when alt_letter t "w" ->
    Option.bind m.code.current ~f:(fun p -> code (Close p))
  | "PageDown" when alt_only t -> code (Step 1)
  | "PageUp" when alt_only t -> code (Step (-1))
  | "Escape" when m.code.menu -> code Toggle_menu
  | "Escape" when Option.is_some m.code.goto -> code Goto_cancel
  | "Escape" when m.narrow && m.code.drawer -> code Toggle_drawer
  | "Escape"
    when m.narrow
         && m.code.sheet
         && Option.is_none (App.Model.popup m)
         && (not m.context_card)
         && Option.is_none m.btw
         && (not m.status_tray)
         && (not m.files.open_)
         && (not m.session_card.sheet)
         && not (App.Model.drawer m) -> code Toggle_sheet
  | ("f" | "F") when command t && Poly.equal t.target Page ->
    code (Command Find)
  | "Escape"
    when Poly.equal t.target Page
         && (not (App.Model.drawer m))
         && (not (m.narrow && m.status_tray))
         && (not m.context_card)
         && (not m.marks.selecting)
         && (not (m.narrow && m.files.open_))
         && not m.session_card.sheet -> code Leave
  | _ -> None
;;

let preset_key (m : App.Model.t) t : App.Action.t option =
  match t.key, t.target, m.model_menu.editor with
  | "Escape", _, _ -> Some Close_dialog
  | "Enter", Field, Some editor when plain t ->
    let available (l : Prigh_protocol.Model.t) =
      Option.is_none (App.preset_problem m l.key (Some l))
    in
    if editor.catalogue
    then
      List.find (Preset_editor.visible editor m.models) ~f:available
      |> Option.map ~f:(fun l ->
        App.Action.Edit_preset (Preset_editor.choose editor l))
    else
      Option.bind editor.draft ~f:(fun p ->
        Option.some_if
          ((not (String.is_empty (String.strip p.name)))
           && Option.exists (Preset_editor.model m.models p.model) ~f:available
          )
          (App.Action.Save_preset p))
  | _ -> None
;;

let handle (m : App.Model.t) t : App.Action.t option =
  match t.target, m.confirms, m.questions, m.dialog with
  | _ when Option.is_some m.field_menu -> field_menu_key t
  (* Inside the terminal every key but Ctrl+` is the shell's, Esc and Enter
     included, even with a dialog or a confirmation showing. *)
  | Terminal, _, _, _ ->
    Option.some_if (terminal_toggle t) App.Action.Toggle_terminal
  | _, c :: _, _, _ -> confirm_key m c t
  | _, [], _ :: _, _ ->
    Option.map (question_key t) ~f:(fun a -> App.Action.Question a)
  | Field, [], [], Some Settings
    when Settings_section.equal m.settings_section Model_creator
         && not m.settings_home -> preset_key m t
  | _, [], [], Some (Popover { chip = Model; _ })
    when Option.is_some m.model_menu.editor -> preset_key m t
  | _, [], [], Some dialog -> dialog_key dialog t
  | _, [], [], None when Files.asking m.files ->
    Files.key m.files ~key:t.key ~shift:t.shift ~ctrl:t.ctrl ~alt:t.alt
    |> Option.map ~f:(fun a -> App.Action.Files a)
  | _, [], [], None ->
    (match t.key with
     | _ when terminal_toggle t -> Some Toggle_terminal
     | _ when alt_letter t "e" ->
       Some (Code (if m.code.open_ then Leave else Enter None))
     | _ when m.code.open_ && Option.is_some (code_key m t) -> code_key m t
     | _
       when Files.toggle_key
              ~code:t.code
              ~shift:t.shift
              ~ctrl:t.ctrl
              ~alt:t.alt
              ~meta:t.meta -> Some (Files Toggle)
     | _
       when (t.ctrl || t.meta)
            && t.shift
            && (not t.alt)
            && String.equal t.code "KeyO" -> Some New_temporary
     | _
       when Code_review.toggle_key
              ~code:t.code
              ~shift:t.shift
              ~ctrl:t.ctrl
              ~alt:t.alt
              ~meta:t.meta -> Some (Review Toggle)
     | ("l" | "L") when command t -> Some (Open_chip Model)
     | ("k" | "K") when command t -> Some Open_control
     | ("b" | "B") when command t -> Some Toggle_sidebar
     | ("q" | "Q") when command t && m.desktop -> Some Quit_desktop
     | "," when ctrl_only t -> Some Open_settings
     | ("j" | "J") when ctrl_only t -> Some Open_jump_list
     | ("o" | "O") when ctrl_only t -> Some Cycle_verbosity
     | ("p" | "P") when ctrl_only t -> Some (Cycle_model 1)
     | _ when alt_letter t "p" -> Some (Cycle_model (-1))
     | _ when alt_letter t "t" -> Some Cycle_thinking
     | _ when alt_letter t "m" -> Some Cycle_mode
     | _ when alt_letter t "n" ->
       Some
         (Open_snippets
            (match t.target with
             | Editor { cursor } -> Some cursor
             | _ -> None))
     | ("x" | "X") when ctrl_only t && not t.selection -> Some Copy_last
     | ("g" | "G") when ctrl_only t ->
       Some
         (Show_toast
            { text =
                "There is no $EDITOR in a browser: edit here (Shift+Enter for \
                 new lines)."
            ; error = false
            })
     | "ArrowUp" when alt_only t -> Some Dequeue
     | "ArrowUp" when ctrl_only t -> Some (Jump_to_user_message (-1))
     | "ArrowDown" when ctrl_only t -> Some (Jump_to_user_message 1)
     | "Escape" when m.narrow && m.status_tray && Option.is_none m.dialog ->
       Some Toggle_status_tray
     | "Escape" when m.context_card && Option.is_none m.dialog ->
       Some Toggle_context_card
     (* On a phone the file browser is a sheet: Esc closes it from anywhere. *)
     | "Escape" when m.narrow && m.files.open_ && not (Files.asking m.files) ->
       Some (Files Close)
     | "Escape" when m.session_card.sheet && Option.is_none m.dialog ->
       Some (Session_card (Sheet false))
     (* Sessions selected (a Ctrl or Shift click leaves the focus where it
        was): Esc ends it from anywhere, before closing the drawer. *)
     | "Escape" when m.marks.selecting && Option.is_none m.dialog ->
       Some (Select_sessions false)
     | "Escape" when App.Model.drawer m -> Some Toggle_sidebar
     (* A subagent's chat: back to its parent's. *)
     | "Escape"
       when Option.is_some m.subagent_chat
            && Option.is_none (App.Model.popup m)
            && Option.is_none m.dialog -> Some Subagent_back
     (* Code selected in the review or a preview: comment on it. *)
     | "c" when plain t && commenting m t -> Some (Review Start_comment)
     | _ ->
       (match agents_key m t, t.target with
        | Some action, _ -> Some action
        | None, Editor { cursor } -> editor_key m t ~cursor
        | None, Session id -> session_key m t id
        | None, Worktree { session; path } -> worktree_key m t ~session ~path
        | None, Files ->
          Files.key m.files ~key:t.key ~shift:t.shift ~ctrl:t.ctrl ~alt:t.alt
          |> Option.map ~f:(fun a -> App.Action.Files a)
        | None, Message n when menu_key t ->
          Some
            (Open_menu
               { target = Message n; anchor = Element (Chat_view.message_id n) })
        | None, (Page | Message _) when m.review.open_ -> review_key m t
        | None, Review -> review_key m t
        | None, Resize h ->
          resize_key h t |> Option.map ~f:(fun a -> App.Action.Resize a)
        | ( None
          , ( Field
            | Multiline
            | Control
            | Settings_tab
            | Terminal
            | Code
            | Page
            | Message _ ) ) -> None))
;;
