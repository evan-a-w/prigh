open! Core
open! Import
open Html
module Action = App.Action

let tokens = Prigh_ui.Token_count.to_string ~style:Status

let context_percent (state : State.t) =
  if state.model.context_window <= 0
  then None
  else
    Some
      (100.
       *. Float.of_int state.context_tokens
       /. Float.of_int state.model.context_window)
;;

let context_level percent =
  if Float.(percent >= 85.)
  then "hot"
  else if Float.(percent >= 60.)
  then "warm"
  else ""
;;

let busy (m : App.Model.t) =
  match App.Model.shown_state m, m.connection with
  | Some state, Connected -> state.running || m.pending.sending > 0
  | None, Connected -> true
  (* Offline: nothing is at work here (the composer says it is offline). *)
  | _, Reconnecting _ -> false
;;

type doing =
  | Idle
  | Working of string
  | Retrying of string
  | Connecting of string
  | Offline of string

let doing (m : App.Model.t) =
  match App.Model.shown_state m, m.connection with
  | None, Connected -> Connecting "Connecting…"
  | _, Reconnecting _ when App.Drops.gave_up m.drops ->
    Offline "Stopped reconnecting"
  | _, Reconnecting _ -> Offline "Reconnecting…"
  | Some state, Connected ->
    if m.pending.sending > 0 && not state.running
    then Working "Sending…"
    else if state.running
    then (
      let doing = App.Model.shown_activity m in
      let text =
        String.capitalize
          (Option.value (Prigh_ui.Activity.label doing) ~default:"working")
      in
      match doing with
      | Retrying _ -> Retrying text
      | _ -> Working text)
    else Idle
;;

let activity_word m =
  match doing m with
  | Idle -> "Ready"
  | Working w | Retrying w | Connecting w | Offline w -> w
;;

let level_class : Prigh_ui.Loop_status.Level.t -> string = function
  | Normal -> ""
  | Warn -> "warm"
  | Over -> "hot"
;;

let cost (state : State.t) ~inject =
  match Prigh_ui.Loop_status.budget_part state with
  | None ->
    Node.span
      ~attrs:
        [ Attr.class_ "status-item cost"
        ; Attr.title (sprintf "Session cost: $%.4f" state.cost_usd)
        ]
      [ Node.text (Prigh_ui.Loop_status.cost state) ]
  | Some (text, level) ->
    Node.button
      ~attrs:
        [ Attr.class_ ("status-item link cost budget " ^ level_class level)
        ; Attr.type_ "button"
        ; Attr.title
            "Session cost and budget: no turn starts once it is spent (/budget)"
        ; Attr.on_click (fun _ -> inject (Action.Run "/budget"))
        ]
      [ Node.text text ]
;;

let fill percent =
  Css_gen.width
    (`Percent
        (Percent.of_percentage (Float.clamp_exn percent ~min:0. ~max:100.)))
;;

let meter percent =
  Node.span
    ~attrs:
      [ Attr.class_ (String.strip ("meter " ^ context_level percent))
      ; Attr.create "aria-hidden" "true"
      ]
    [ Node.span
        ~attrs:[ Attr.class_ "meter-fill"; Attr.style (fill percent) ]
        []
    ]
;;

(* {2 Notes: what applies, shown only while it does} *)

let text_ text = span ~cls:"status-text" text

let note_classes cls =
  Loon.Badge.classes
    ~variant:Outline
    ~class_:
      (String.concat
         ~sep:" "
         [ "status-item link loon cursor-pointer max-w-[24ch] hover:bg-muted \
            hover:text-foreground narrow:h-11 narrow:text-sm"
         ; cls
         ])
    ()
;;

let chip ~cls ~title ~command ~inject children =
  Node.button
    ~attrs:
      [ Attr.class_ (note_classes cls)
      ; Attr.type_ "button"
      ; Attr.title title
      ; Attr.on_click (fun _ -> inject (Action.Run command))
      ]
    children
;;

let reminders (state : State.t) ~inject =
  match state.reminders with
  | [] -> Node.none
  | reminders ->
    chip
      ~cls:"reminders text-muted-foreground"
      ~title:
        (String.concat
           ~sep:"\n"
           (sprintf
              "Reminders (/remind lists them, /remind rm NAME removes one):"
            :: List.map reminders ~f:Prigh_ui.Remind_command.describe))
      ~command:"/remind"
      ~inject
      [ icon Restart; text_ (sprintf "Remind %d" (List.length reminders)) ]
;;

let resume (m : App.Model.t) (state : State.t) ~inject =
  match state.resume_at with
  | None -> Node.none
  | Some at ->
    chip
      ~cls:"resume warm text-primary border-primary/40"
      ~title:
        "Stopped at a usage limit: resumes then (/resume now, /resume cancel)"
      ~command:"/resume"
      ~inject
      [ icon Clock
      ; text_
          (String.capitalize
             (Prigh_ui.Loop_status.resume_part at ~utc_offset:m.utc_offset))
      ]
;;

let nix_gc (m : App.Model.t) ~inject =
  match m.nix_gc.collecting with
  | Some p when App.superuser m ->
    let text =
      "Collecting Nix garbage: " ^ Prigh_ui.Nix_gc_command.deleted_so_far p
    in
    Node.button
      ~attrs:
        [ Attr.class_ (note_classes "nix-gc active text-muted-foreground")
        ; Attr.type_ "button"
        ; Attr.title (String.capitalize text ^ " (Settings shows the store)")
        ; Attr.on_click (fun _ -> inject Action.Open_settings)
        ]
      [ Html.lamp (); text_ "Nix GC" ]
  | Some _ | None -> Node.none
;;

let transfers (m : App.Model.t) =
  match Files.transfers m.files with
  | None -> Node.none
  | Some text ->
    Node.span
      ~attrs:
        [ Attr.class_
            (Loon.Badge.classes
               ~variant:Outline
               ~class_:"status-item transfers max-w-[32ch] text-primary"
               ())
        ; Attr.title text
        ]
      [ Html.lamp (); Node.text text ]
;;

let notes (m : App.Model.t) ~inject =
  match m.state, m.connection with
  | Some state, Connected ->
    let items =
      [ reminders state ~inject
      ; resume m state ~inject
      ; nix_gc m ~inject
      ; transfers m
      ]
    in
    div ~cls:"status-notes" items
  | _ -> Node.none
;;

(* {2 In the composer's row} *)
