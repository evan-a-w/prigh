open! Core
open! Import
open Html
module Form = Automation_form

let entries (m : App.Model.t) =
  if App.fresh m || Option.is_some m.subagent_chat
  then None
  else Option.bind m.state ~f:(fun s -> s.automations)
;;

let row m ~inject ~cls =
  match entries m with
  | None -> Node.none
  | Some schedules ->
    let count = List.count schedules ~f:(fun a -> Option.is_some a.next) in
    Node.button
      ~attrs:
        [ Attr.type_ "button"
        ; Attr.class_ ("session-card-automations " ^ cls)
        ; Attr.create "aria-haspopup" "dialog"
        ; Attr.on_click (fun _ -> inject App.Action.Open_automations)
        ]
      [ Loon.Icon.view Clock
      ; span ~cls:"min-w-0 flex-1 truncate" "Automations"
      ; (if count = 0
         then Node.none
         else
           span
             ~cls:"text-[11px] tabular-nums text-muted-foreground"
             (Int.to_string count))
      ; Loon.Icon.view Chevron_right
      ]
;;

let view m (d : Form.t) ~inject =
  let now = Form.now () in
  let act action = inject (App.Action.Automation_edit action) in
  let control ?(cls = "") ?(attrs = []) ?(disabled = false) action text =
    button
      ~cls
      ~attrs
      ~disabled:(disabled || d.pending)
      ~on_click:(act action)
      [ Node.text text ]
  in
  let choice selected =
    control
      ~cls:(if selected then "small" else "small ghost")
      ~attrs:[ Attr.create "aria-pressed" (Bool.to_string selected) ]
  in
  let field label kind value action =
    Node.input
      ~attrs:
        [ Attr.type_ kind
        ; Attr.class_ "text-input"
        ; Attr.create "aria-label" label
        ; Attr.value value
        ; (if d.pending then Attr.disabled else Attr.empty)
        ; (if String.equal kind "number"
           then Attr.create "min" "1"
           else Attr.empty)
        ; Attr.on_input (fun _ text -> act (action text))
        ]
      ()
  in
  let row children = div ~cls:"flex flex-wrap items-center gap-2" children in
  let item (a : Automation.t) =
    let interval =
      if a.minutes mod 60 = 0
      then sprintf "%d h" (a.minutes / 60)
      else sprintf "%d min" a.minutes
    in
    let end_ =
      Option.value_map a.until ~default:"until stopped" ~f:(fun at ->
        "until " ^ Form.local at)
    in
    let next =
      match a.next with
      | None -> a.status
      | Some at -> sprintf "Next: %s · %s" (Form.local at) a.status
    in
    let can_resume =
      Option.for_all a.until ~f:(fun at ->
        Float.(now +. (of_int a.minutes *. 60.) <= at))
    in
    Node.div
      ~key:a.id
      ~attrs:
        [ Attr.class_ "grid gap-1 border-b pb-3"
        ; Attr.role "group"
        ; Attr.create "aria-label" a.message
        ]
      [ div
          ~cls:"whitespace-pre-wrap [overflow-wrap:anywhere]"
          [ Node.text a.message ]
      ; span ~cls:"text-muted-foreground" (sprintf "Every %s %s" interval end_)
      ; span ~cls:"tabular-nums" next
      ; (if Option.equal String.equal d.deleting (Some a.id)
         then
           row
             [ control ~cls:"danger small" (Delete a.id) "Confirm delete"
             ; control ~cls:"ghost small" Cancel "Cancel"
             ]
         else
           row
             [ (match a.next with
                | Some _ -> control ~cls:"small" (Pause a.id) "Pause"
                | None when can_resume ->
                  control ~cls:"small" (Resume a.id) "Resume"
                | None -> Node.none)
             ; control ~cls:"ghost small" (Remove a.id) "Delete"
             ])
      ]
  in
  let schedules = Option.value (entries m) ~default:[] in
  let preview =
    match Form.schedule d ~now with
    | Ok (text, _) -> text
    | Error e -> Error.to_string_hum e
  in
  let ending mode = choice (Form.Ending.equal mode d.ending) (Ending mode) in
  let editor =
    [ Node.label
        ~attrs:[ Attr.class_ "grid gap-2 font-medium" ]
        [ Node.text "Message to this session"
        ; Node.textarea
            ~attrs:
              [ Attr.class_ "text-input w-full resize-y"
              ; Attr.create "rows" "3"
              ; Attr.placeholder
                  "Check the test results and summarise any failures."
              ; Attr.string_property "value" d.message
              ; (if d.pending then Attr.disabled else Attr.empty)
              ; Attr.on_input (fun _ s -> act (Message s))
              ]
            []
        ]
    ; row
        [ Node.text "Every"
        ; field "Interval" "number" d.count (fun s -> Count s)
        ; choice (not d.hours) (Hours false) "Minutes"
        ; choice d.hours (Hours true) "Hours"
        ]
    ; row
        [ ending Duration "For"
        ; ending Until "Until"
        ; ending Forever "Until stopped"
        ]
    ; (match d.ending with
       | Duration ->
         row
           [ field "Duration in hours" "number" d.duration (fun s -> Duration s)
           ; Node.text "hours"
           ]
       | Until ->
         row
           [ field "End in local time" "datetime-local" d.until (fun s ->
               Until s)
           ; Node.text "Local time"
           ]
       | Forever -> Node.none)
    ; div
        ~cls:"tabular-nums"
        ~attrs:[ Attr.role "status" ]
        [ Node.text preview ]
    ; span
        ~cls:"text-muted-foreground"
        "Runs on the backend even when you close this tab. Busy or missed runs \
         are skipped. Pausing or deleting won’t cancel a turn already sent."
    ; (match d.error with
       | Some error ->
         div
           ~cls:"dialog-error"
           ~attrs:[ Attr.role "alert" ]
           [ Node.text error ]
       | None -> Node.none)
    ]
  in
  let body =
    if d.review
    then
      [ div
          ~attrs:[ Attr.role "alert" ]
          [ Node.text
              "Each send can incur charges and use tools with this session’s \
               current permissions, even after you close this tab. No extra \
               spending limit applies."
          ]
      ; div
          ~cls:"whitespace-pre-wrap [overflow-wrap:anywhere]"
          [ Node.text d.message ]
      ; span
          (sprintf
             "Every %s %s. %s"
             d.count
             (if d.hours then "h" else "min")
             preview)
      ]
    else List.map schedules ~f:item @ editor
  in
  let footer =
    if d.review
    then
      [ control Cancel "Back"
      ; control ~cls:"primary" Create "Confirm schedule"
      ]
    else [ control ~cls:"primary" Review "Review schedule" ]
  in
  Modal.view
    ~cls:"automation-dialog phone-page"
    ~title:"Automations"
    ~on_close:(inject App.Action.Close_dialog)
    ~footer
    [ div ~cls:"grid min-w-0 gap-3" body ]
;;
