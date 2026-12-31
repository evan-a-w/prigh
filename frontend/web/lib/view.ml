open! Core
open! Import
open Html
module Model = App.Model
module Action = App.Action

(* While the chat is scrolled up: back to the end (and following again).
   Inside the chat, stuck to its bottom edge, so the wheel over it still
   scrolls the chat. *)
let jump_to_bottom (m : Model.t) ~inject =
  if not m.scrolled_up
  then Node.none
  else
    Node.div
      ~attrs:[ Attr.class_ "jump-anchor" ]
      [ Node.button
          ~attrs:
            [ Attr.class_ "jump-to-bottom"
            ; Attr.title "Jump to the latest"
            ; Attr.on_click (fun _ -> inject Action.Jump_to_bottom)
            ]
          [ icon Arrow_down ]
      ]
;;

(* Over the top of the chat: the transcript does not move. A loon Alert,
   floating at the top of the column. *)
let banner (m : Model.t) ~inject =
  let over banner = div ~cls:"banner-anchor" [ banner ] in
  let alert ?(variant = Loon.Alert.Variant.Default) ~cls ~role children =
    Node.div
      ~attrs:
        [ Attr.create "data-slot" "alert"
        ; Attr.role role
        ; Attr.class_
            (Loon.Alert.classes
               ~variant
               ~class_:
                 (cls
                  ^ " loon mx-auto mt-2 flex w-fit \
                     max-w-[min(760px,calc(100%-24px))] flex-wrap items-center \
                     justify-center gap-x-2 gap-y-1.5 text-center \
                     text-[12.5px] shadow-sm")
               ())
        ]
      children
  in
  let action ~title ~on_click text =
    button
      ~cls:"banner-action narrow:h-11"
      ~variant:Outline
      ~size:Xs
      ~title
      ~on_click
      [ Node.text text ]
  in
  match m.connection, m.session_gone with
  | Connected, None -> Node.none
  | Connected, Some _ ->
    over
    @@ alert
         ~cls:"banner gone"
         ~role:"alert"
         [ Node.span
             [ Node.text
                 "This session is no longer on the backend (it restarted \
                  before saving it): what it showed stays here, read-only."
             ]
         ; action
             ~title:"/new"
             ~on_click:(inject Action.New_session)
             "New session"
         ; action
             ~title:"Ctrl+K"
             ~on_click:(inject Action.Open_control)
             "Sessions"
         ]
  | Reconnecting _, _ when App.Drops.gave_up m.drops ->
    over
    @@ alert
         ~variant:Destructive
         ~cls:"banner gave-up"
         ~role:"alert"
         [ Node.span
             [ Node.text
                 "The backend keeps dropping the connection while loading this \
                  session: open another session, or reload."
             ]
         ; action
             ~title:"/retry-backend-connection"
             ~on_click:(inject Action.Retry_connection)
             "Retry now"
         ; action
             ~title:"Reload the page without this session"
             ~on_click:(inject (Action.Reload_page { keep_session = false }))
             "Another session"
         ; action
             ~title:"Reload the page"
             ~on_click:(inject (Action.Reload_page { keep_session = true }))
             "Reload"
         ]
  | Reconnecting { attempt; _ }, _ ->
    over
    @@ alert
         ~cls:"banner"
         ~role:"status"
         [ Html.lamp ()
         ; Node.span
             [ Node.text
                 (if attempt = 0
                  then "Connection lost: reconnecting…"
                  else
                    sprintf
                      "Connection lost: reconnecting (attempt %d, next in \
                       %.1fs)…"
                      (attempt + 1)
                      (Float.of_int (App.Connection.delay_ms ~attempt) /. 1000.))
             ]
         ; action
             ~title:"/retry-backend-connection"
             ~on_click:(inject Action.Retry_connection)
             "Retry now"
         ]
;;

let empty (m : Model.t) = div ~cls:"empty" [ Temporary_view.hero m ]

(* Until the backend has answered: what we wait for, over the shape of a
   transcript. *)
let placeholder text =
  Node.div
    ~attrs:[ Attr.class_ "chat-loading"; Attr.role "status" ]
    [ div ~cls:"loading-label" [ Html.lamp (); Node.text text ]
    ; div
        ~cls:"skeleton"
        (List.map
           [ "user"; "line"; "line short"; "line"; "user"; "line" ]
           ~f:(fun cls -> div ~cls:("bone " ^ cls) []))
    ]
;;

let loading (m : Model.t) =
  match m.state, m.connection, m.pending with
  | None, Connected, _ -> Some "Connecting to the backend…"
  | None, Reconnecting _, _ -> Some "Reconnecting…"
  (* The new-session screen stays while another empty session replaces it
     (the Temporary chip). *)
  | Some _, _, { session = Some Starting; _ } when App.fresh m -> None
  | Some s, _, { session = None; messages = true; _ } when s.message_count = 0
    -> None
  | Some _, _, { session = Some Starting; _ } -> Some "Starting a session…"
  | Some _, _, { session = Some (Switching _); _ }
  | Some _, _, { messages = true; _ } -> Some "Loading the session…"
  | Some _, _, { session = None; messages = false; _ } -> None
;;

(* Deliveries sent that the transcript does not show yet. *)
let delivery_echo ~inject (d : In_flight.Delivery.t) =
  let status_cls, status_text, actions =
    match d.status with
    | Sending | Confirmed -> "", "Sending…", Node.none
    | Waiting_reconnect -> " delivery-waiting", "Reconnecting…", Node.none
    | Unconfirmed { safe_retry } ->
      let label =
        if safe_retry
        then "Not confirmed"
        else "Not confirmed — check chat before retrying"
      in
      let retry_label = if safe_retry then "Retry" else "Retry anyway" in
      ( " delivery-unconfirmed"
      , label
      , div
          ~cls:"delivery-actions"
          [ button
              ~cls:"delivery-action primary"
              ~on_click:(inject (Action.Retry_delivery d.id))
              [ Node.text retry_label ]
          ; button
              ~cls:"delivery-action"
              ~on_click:(inject (Action.Edit_delivery d.id))
              [ Node.text "Edit" ]
          ; button
              ~cls:"delivery-action"
              ~on_click:(inject (Action.Dismiss_delivery d.id))
              [ Node.text "Dismiss" ]
          ] )
    | Failed { reason; safe_retry } ->
      ( " delivery-failed"
      , reason
      , div
          ~cls:"delivery-actions"
          ((if safe_retry
            then
              [ button
                  ~cls:"delivery-action primary"
                  ~on_click:(inject (Action.Retry_delivery d.id))
                  [ Node.text "Retry" ]
              ]
            else [])
           @ [ button
                 ~cls:"delivery-action"
                 ~on_click:(inject (Action.Edit_delivery d.id))
                 [ Node.text "Edit" ]
             ; button
                 ~cls:"delivery-action"
                 ~on_click:(inject (Action.Dismiss_delivery d.id))
                 [ Node.text "Dismiss" ]
             ]) )
  in
  let kind_badge =
    match d.kind with
    | Prompt -> Node.none
    | Steer -> span ~cls:"delivery-kind" "Steer"
    | Follow_up -> span ~cls:"delivery-kind" "Follow-up"
    | Agent_steer { follow_up; _ } ->
      span ~cls:"delivery-kind" (if follow_up then "Follow-up" else "Steer")
  in
  let meta =
    let chips =
      List.map d.attachments ~f:(fun (a : Files.Attachment.t) ->
        span ~cls:"delivery-chip" a.name)
      @
      match List.length d.pasted with
      | 0 -> []
      | 1 -> [ span ~cls:"delivery-chip" "Pasted snippet" ]
      | n -> [ span ~cls:"delivery-chip" (sprintf "%d pasted snippets" n) ]
    in
    if List.is_empty chips then Node.none else div ~cls:"delivery-meta" chips
  in
  div
    ~cls:("msg user sending" ^ status_cls)
    ~attrs:[ Attr.create "data-delivery-id" d.id ]
    [ Image_view.thumbs d.images
    ; meta
    ; (if String.is_empty (String.strip d.text)
       then Node.none
       else
         div
           ~cls:"bubble"
           ~attrs:[ Attr.create "dir" "auto" ]
           [ Node.text d.text ])
    ; div
        ~cls:"delivery-foot"
        [ kind_badge; span ~cls:"time delivery-status" status_text; actions ]
    ]
;;

let main_deliveries (m : Model.t) =
  let sid = Option.value_map m.state ~default:"" ~f:(fun s -> s.session_id) in
  In_flight.deliveries_for_session m.pending ~session_id:sid
  |> List.filter ~f:(fun (d : In_flight.Delivery.t) ->
    match d.kind with
    | Prompt | Steer | Follow_up -> true
    | Agent_steer _ -> false)
;;

let agent_deliveries (m : Model.t) agent_id =
  let sid = Option.value_map m.state ~default:"" ~f:(fun s -> s.session_id) in
  In_flight.deliveries_for_session m.pending ~session_id:sid
  |> List.filter ~f:(fun (d : In_flight.Delivery.t) ->
    match d.kind with
    | Agent_steer { agent; _ } -> String.equal agent agent_id
    | Prompt | Steer | Follow_up -> false)
;;

let echoes ~inject deliveries =
  match deliveries with
  | [] -> Node.none
  | deliveries ->
    div
      ~cls:"entries echoes"
      (List.map deliveries ~f:(delivery_echo ~inject))
;;

(* The components' [inject], the same closure while [inject] is: the chat's
   view cache keeps a component's handlers until it changes. *)
let ui_inject =
  let last = ref None in
  fun inject ->
    match !last with
    | Some (i, ui) when phys_equal i inject -> ui
    | _ ->
      let ui e = inject (Action.Ui e) in
      last := Some (inject, ui);
      ui
;;

(* What is loaded of the transcript, after how much is not. *)
let transcript (m : Model.t) ~inject =
  let index = Model.message_index m in
  let dividers =
    Option.value_map m.state ~default:[] ~f:(fun s ->
      Hidden.trims_after s.hidden)
    |> List.filter_map ~f:(fun (hidden : Hidden.t) ->
      Option.bind hidden.divider ~f:(fun divider ->
        Option.map (Message_index.after index ~divider) ~f:(fun after ->
          { Chat_view.Divider.after
          ; hidden
          ; shown = Trimmed.range m.trimmed hidden.entry
          ; restoring = Set.mem m.trimmed.restoring_ranges hidden.entry
          })))
  in
  Node.fragment
    (Filter_view.note m ~inject
     @ [ Paging.view m.paging ~load:(inject Action.Load_older) ]
     @ (match Option.bind m.state ~f:(fun s -> s.trim) with
        | Some _ -> [ Trim_view.view m ~inject ]
        | None -> [])
     @ [ Chat_view.view
           ~ui:{ state = m.ui; inject = ui_inject inject; sent = [] }
           ~fold:(Model.fold m)
           ~names:(Model.model_names m)
           ?menu:
             (match m.dialog with
              | Some
                  (Picker { kind = Menu { target = Message entry; _ }; picker })
                ->
                Some
                  { Chat_view.Menu.entry
                  ; highlighted =
                      Option.bind (Picker.selected_item picker) ~f:(fun item ->
                        if item.dimmed
                        then None
                        else Context_menu.Item.of_id item.id)
                  }
              | _ -> None)
           ~index
           ~deleting:m.trimmed.deleting
           ~dividers
           (Model.message_time m)
           m.chat
       ])
;;

(* The parts of the page, each made again only when what it shows may have
   changed: a key typed remakes the composer alone, a streamed delta the
   parts that show the transcript (not the sidebar, the review, the files or
   the terminal). Each part's [inert] is inside it: a part is the same node
   only if made by the same [View_memo]. *)
module Part = struct
  (* The time as a part shows it: what changes at most once a minute
     ("3m ago", "14:32") by the minute, messages' times by the day ("Today",
     "Yesterday"). *)
  module Clock = struct
    type t =
      | Minute of Int63.t option
      | Day of Message_time.t
    [@@deriving equal]

    let minute (m : Model.t) =
      Minute
        (Option.map m.now ~f:(fun now ->
           Int63.( / )
             (Time_ns.to_int63_ns_since_epoch now)
             (Int63.of_int64_exn 60_000_000_000L)))
    ;;
  end

  let same ~outside (m, clock, inject) (m', clock', inject') =
    phys_equal inject inject' && Clock.equal clock clock' && outside m m'
  ;;

  (* What does not show the composer's text. *)
  let outside_composer = same ~outside:Model.same_but_composer

  (* What shows neither it nor the transcript. *)
  let outside_transcript = same ~outside:Model.same_but_composer_and_transcript

  let make ?(clock = Clock.minute) name ~equal =
    let memo = View_memo.create name in
    fun (m : Model.t) ~inject f ->
      View_memo.find memo ~deps:(m, clock m, inject) ~equal ~f:(fun () -> f m)
  ;;

  (* The current session's row says what its agent is doing, which its
     transcript's events tell. *)
  let sidebar =
    make "sidebar" ~equal:(fun ((m, _, _) as a) ((m', _, _) as b) ->
      outside_transcript a b
      && Option.equal
           String.equal
           (Sidebar_view.current_activity m)
           (Sidebar_view.current_activity m'))
  ;;

  let review = make "review" ~equal:outside_transcript

  let chrome =
    make "chrome" ~equal:(fun ((m, _, _) as a) ((m', _, _) as b) ->
      outside_composer a b
      && (phys_equal m.now m'.now
          || not
               ((not m.narrow)
                && m.session_card.sheet
                && Session_card_view.has_running_activity m)))
  ;;

  (* The new-session screen lists sessions with their ages. *)
  let chat =
    make "chat" ~equal:outside_composer ~clock:(fun m ->
      if List.is_empty (Chat.entries m.chat)
      then Clock.minute m
      else Day (Model.message_time m))
  ;;

  let btw = make "btw" ~equal:outside_transcript
  let terminal = make "terminal" ~equal:outside_transcript
  let files = make "files" ~equal:outside_transcript
  let dialogs = make "dialogs" ~equal:outside_composer

  let session_card =
    make "session_card" ~equal:(fun ((m, _, _) as a) ((m', _, _) as b) ->
      outside_composer a b
      && (phys_equal m.now m'.now || not (Session_card_view.has_running_job m)))
  ;;
end

(* The terminal's widget is one function of its target for the page's
   life, so that it is not among what [Part.terminal] depends on. *)
let view (m : Model.t) ~inject ~terminal ~code_editor =
  Session_link_view.set m.sessions;
  (* Each layer over a part makes it inert once: the attribute twice would
     not combine. *)
  let inert_if covered = if covered then inert else Fn.id in
  let modal =
    Option.is_some m.dialog || Model.waiting m || Files.asking m.files
  in
  (* A chip's menu is in the composer or the header (thinking, mode), which
     stay live under it: the menu's backdrop covers the rest of them. *)
  let modal_composer =
    match m.dialog with
    | Some (Popover _) when not (Model.waiting m || Files.asking m.files) ->
      false
    | _ -> modal
  in
  (* On a phone the file browser and the session card are sheets over the
     page: they have the keyboard while open. *)
  let sheet =
    m.narrow
    && (m.files.open_
        || (m.session_card.sheet
            && (not m.session_card.pinned)
            && Session_card_view.something m))
  in
  (* So is the drawer, over the page. *)
  let drawer = Model.drawer m in
  let layered covered = inert_if (covered || sheet || drawer) in
  let under_sheet = inert_if (modal || sheet) in
  let under_drawer = layered modal in
  (* The panels beside the review are under its drawer; a phone's sheets
     are over its drawer. *)
  let panel = inert_if (modal || (Model.focused m && drawer)) in
  let chat (m : Model.t) =
    let deliveries = main_deliveries m in
    match loading m, Chat.entries m.chat, deliveries with
    | Some text, _, _ -> placeholder text
    | None, [], [] -> empty m
    | None, [], _ -> echoes ~inject deliveries
    | None, _, [] -> transcript m ~inject
    | None, _, _ -> Node.fragment [ transcript m ~inject; echoes ~inject deliveries ]
  in
  let chat (m : Model.t) =
    match m.subagent_chat with
    | Some id ->
      Node.fragment
        [ Subagent_chat_view.view
            ~ui:{ state = m.ui; inject = ui_inject inject; sent = [] }
            m
            ~inject
            id
        ; echoes ~inject (agent_deliveries m id)
        ]
    | None -> chat m
  in
  Node.div
    ~attrs:
      [ classes
          [ "app" ]
          ([ "sidebar-open", Model.sidebar_shown m
           ; "sidebar-drawer", drawer
           ; "narrow", m.narrow
           ; "terminal-open", m.terminal.open_
           ; ( "offline"
             , match m.connection with
               | Reconnecting _ -> true
               | Connected -> false )
           ; "files-open", m.files.open_
           ; "reviewing", m.review.open_
           ; "editing", m.code.open_
           ; ( "code-chat"
             , m.code.open_ && if m.narrow then m.code.sheet else m.code.chat )
           ]
           @ List.map Code_size.all ~f:(fun s ->
             ( "code-" ^ Code_size.name s
             , Code_size.equal s m.code_size
               && not (Code_size.equal s Code_size.default) )))
      ; Resize_view.vars m
      ]
    [ (* A closed drawer is only out of sight. *)
      Part.sidebar m ~inject (fun m ->
        (if (m.narrow || Model.focused m) && not (Model.sidebar_shown m)
         then inert
         else under_sheet)
          (Sidebar_view.view m ~inject))
    ; (if Model.docked m
       then Resize_view.handle m ~inject Sidebar
       else Node.none)
    ; (if drawer
       then
         Node.div
           ~attrs:
             [ Attr.class_ "scrim"
             ; Attr.on_click (fun _ -> inject Action.Toggle_sidebar)
             ]
           []
       else Node.none)
    ; (* The review page, the chat and the terminal: a grid that the review
         rearranges (review.css), each keeping its place in the tree, so that
         the terminal's widget stays mounted. *)
      div
        ~cls:"desk"
        [ (* Its pickers are on the page, which keeps them live (the page
             makes the rest of itself inert). *)
          Part.review m ~inject (fun m ->
            (match m.dialog with
             | Some (Review_pick _)
               when not (Model.waiting m || Files.asking m.files) ->
               layered false
             | _ -> under_drawer)
              (Review_page_view.view m ~inject))
        ; (if m.code.open_
           then
             under_drawer (Code_editor_view.view m ~inject ~widget:code_editor)
           else Node.none)
        ; (if m.review.open_ || (m.code.open_ && m.code.chat)
           then Resize_view.handle m ~inject Review_chat
           else Node.none)
        ; Node.main
            ~attrs:
              [ classes
                  [ "main" ]
                  [ ( "fresh"
                    , App.fresh m
                      && Option.is_none (loading m)
                      && Option.is_none m.subagent_chat )
                  ; "temporary", App.temporary_shown m
                  ; "landing", m.landing
                  ]
              ]
            [ Part.chrome m ~inject (fun m ->
                layered modal_composer (Session_view.chrome m ~inject))
            ; (if m.narrow && m.session_card.pinned
               then
                 Part.session_card m ~inject (fun m ->
                   under_drawer (Session_card_view.view m ~inject))
               else Node.none)
            ; under_drawer (banner m ~inject)
            ; Part.chat m ~inject (fun m ->
                under_drawer
                @@ div
                     ~cls:"chat-frame"
                     [ Node.div
                         ~attrs:
                           [ Attr.classes
                               [ "chat"
                               ; "verbosity-"
                                 ^ Prigh_ui.Verbosity.name m.verbosity
                               ]
                           ; Attr.id "chat"
                           ; Attr.role "region"
                           ; Attr.create "aria-label" "Transcript"
                           ; Attr.tabindex 0
                           ; (if Option.is_some (loading m)
                              then Attr.create "aria-busy" "true"
                              else Attr.empty)
                           ]
                         [ chat m; jump_to_bottom m ~inject ]
                     ; (match loading m, m.subagent_chat with
                        | Some _, _ | _, Some _ -> Node.none
                        | None, None -> Jump_view.view m ~inject)
                     ])
            ; Toast_view.view m ~inject
            ; (match m.subagent_chat with
               | Some _ -> Node.none
               | None ->
                 Part.btw m ~inject (fun m ->
                   under_drawer (Btw_view.view m ~inject)))
            ; layered modal_composer (Composer_view.view m ~inject)
            ]
        ; Part.terminal m ~inject (fun m ->
            under_drawer (Terminal_view.view m ~inject ~widget:terminal))
        ]
    ; Part.files m ~inject (fun m -> panel (Files_view.view m ~inject))
    ; (if m.narrow && not m.session_card.pinned
       then
         Part.session_card m ~inject (fun m ->
           inert_if modal (Session_card_view.view m ~inject))
       else Node.none)
    ; Part.dialogs m ~inject (fun m -> Dialog_view.view m ~inject)
    ; Files_view.dialog m ~inject
    ; Files_view.pickers
    ; Field_menu_view.view m ~inject
    ]
;;
