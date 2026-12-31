open! Core
open! Import
open Html
module Model = App.Model
module Action = App.Action
module Icon = Loon.Icon

(* The chat on show's own subagents: the session's, or the subagent's. *)
let agents (m : Model.t) =
  Agents.children m.agents m.subagent_chat |> List.map ~f:(fun a -> a, 0)
;;

(* In a subagent's chat, the chats above it: the session's, then its
   ancestors, the nearest last. *)
let parents (m : Model.t) =
  match m.subagent_chat with
  | None -> []
  | Some id ->
    (match List.rev (Agents.lineage m.agents id) with
     | [] | [ _ ] -> []
     | _ :: ancestors -> List.rev ancestors)
;;

(* The worktrees that matter to the session (the ones the sidebar showed
   under it): where it works, its subagents', its pull requests'. *)
let worktrees (m : Model.t) =
  match m.state with
  | None -> []
  | Some state ->
    (match
       List.find m.sessions ~f:(fun s -> String.equal s.id state.session_id)
     with
     | None -> []
     | Some s ->
       List.map (Session_worktree_nodes.of_session m s) ~f:(fun n -> s, n))
;;

let jobs (m : Model.t) =
  if Option.is_some m.subagent_chat then m.agent_jobs else m.agents.jobs
;;

let has_running_job m =
  List.exists (jobs m) ~f:(fun (j : Agents.Job.t) -> j.info.running)
;;

let related (m : Model.t) =
  match m.state, m.subagent_chat with
  | Some state, None -> state.session_tree
  | _ -> []
;;

let child_sessions m =
  match related m with
  | [] -> []
  | self :: rest ->
    List.filter rest ~f:(fun node ->
      Option.equal String.equal node.parent (Some self.id))
;;

let working (node : State.Session_node.t) =
  match node.status with
  | "Working" | "Partially blocked" -> true
  | _ -> false
;;

let active_children m = List.count (child_sessions m) ~f:working

let family_row ~inject ~parent (node : State.Session_node.t) =
  let label = if parent then "↑ Parent · " ^ node.name else node.name in
  let finished_child = (not parent) && String.equal node.status "Done" in
  let tone =
    match node.status with
    | "Blocked" -> "text-destructive"
    | "Working" | "Partially blocked" -> "text-primary"
    | _ -> "text-muted-foreground"
  in
  let content =
    [ div
        ~cls:"flex gap-2 items-baseline"
        [ span ~cls:"flex-1 text-left truncate text-foreground" label
        ; (if finished_child then Node.none else span ~cls:tone node.status)
        ]
    ; (if String.is_empty node.reason
       then Node.none
       else
         span
           ~cls:"block text-left text-muted-foreground text-xs break-words"
           node.reason)
    ]
  in
  Node.button
    ~attrs:
      [ Attr.class_
          "related-session min-w-0 w-full rounded-md px-2 py-1 min-h-11 \
           hover:bg-muted"
      ; Attr.type_ "button"
      ; Attr.title node.name
      ; (if finished_child
         then
           Attr.create
             "aria-label"
             (String.concat
                ~sep:", "
                (List.filter
                   [ label; node.status; node.reason ]
                   ~f:(Fn.non String.is_empty)))
         else Attr.empty)
      ; Attr.on_click (fun _ -> inject (Action.Switch_session node.id))
      ]
    content
;;

let child_rows m ~inject ~f =
  child_sessions m
  |> List.filter ~f
  |> List.map ~f:(fun node ->
    let row = family_row ~inject ~parent:false node in
    if String.equal node.status "Blocked"
    then
      div
        ~cls:"flex items-center"
        [ row
        ; button
            ~variant:Ghost
            ~size:Icon_sm
            ~cls:"min-h-11 min-w-11 shrink-0 text-muted-foreground"
            ~title:"Move to history"
            ~label:"Move to history"
            ~on_click:(inject (Action.Finish_subagent node.id))
            [ Icon.view Archive ]
        ]
    else row)
;;

let active_rows m ~inject =
  child_rows m ~inject ~f:(fun node ->
    working node || String.equal node.status "Blocked")
;;

let finished_rows m ~inject =
  child_rows m ~inject ~f:(fun node -> String.equal node.status "Done")
;;

let family_rows m ~inject =
  match related m with
  | [] -> []
  | self :: rest ->
    let parents =
      List.filter rest ~f:(fun node ->
        Option.equal String.equal self.parent (Some node.id))
    in
    List.map parents ~f:(family_row ~inject ~parent:true)
;;

let has_relatives m =
  match related m with
  | _ :: _ :: _ -> true
  | _ -> false
;;

let something (m : Model.t) =
  has_relatives m
  || Option.is_some m.subagent_chat
  || Option.is_some (Automation_view.entries m)
  || not
       (List.is_empty (agents m)
        && List.is_empty (jobs m)
        && List.is_empty (worktrees m))
;;

let running_agent ((a : Agents.Agent.t), _) =
  Agents.Status.equal a.status Running
;;

let has_running_activity m =
  has_running_job m || List.exists (agents m) ~f:running_agent
;;

let heading =
  "flex h-7 w-full items-center gap-2 rounded-md px-2 text-left text-[12.5px] \
   text-foreground/90 hover:bg-accent narrow:h-11 [&_svg]:size-3.5 \
   [&_svg]:shrink-0 [&_svg]:text-muted-foreground"
;;

let section
      (m : Model.t)
      ~inject
      ~(which : Session_card.Section.t)
      ~count
      ~glyph
      ~name
      items
  =
  let open_ = Session_card.is_open m.session_card which in
  let id =
    match which with
    | History -> "session-card-history"
    | Finished | Failed -> assert false
    | Parents -> "session-card-parents"
    | Subagents -> "session-card-subagents"
    | Ended -> "session-card-ended"
    | Jobs -> "session-card-jobs"
    | Ended_jobs -> "session-card-jobs-ended"
    | Worktrees -> "session-card-worktrees"
  in
  Loon.Collapsible.view
    ~id
    ~class_:"session-card-section"
    ~open_
    ~on_change:(fun _ -> inject (Action.Session_card (Fold which)))
    (fun c ->
       [ Loon.Collapsible.trigger
           c
           ~class_:heading
           [ Icon.view glyph
           ; Node.span
               ~attrs:[ Attr.class_ "min-w-0 flex-1 truncate" ]
               [ Node.text name ]
           ; Node.span
               ~attrs:
                 [ Attr.class_
                     "flex items-center gap-1 text-[11px] tabular-nums \
                      text-muted-foreground"
                 ]
               [ (match count with
                  | Some n -> Node.text (Int.to_string n)
                  | None -> Node.none)
               ; Icon.view
                   ~class_:
                     (if open_
                      then "rotate-90 transition-transform"
                      else "transition-transform")
                   Chevron_right
               ]
           ]
       ; Loon.Collapsible.content
           c
           ~class_:"flex flex-col pb-0.5 pl-5.5"
           (if open_ then items else [])
       ])
;;

let subagent_row (m : Model.t) ~inject ((a : Agents.Agent.t), depth) =
  let now = Option.value m.now ~default:Time_ns.epoch in
  let activity = Session_card.Activity.of_agent a ~now in
  let failed =
    match activity with
    | Finished { failed; _ } -> failed
    | Thinking | Working -> false
  in
  Node.button
    ~attrs:
      [ Attr.type_ "button"
      ; Attr.classes
          ([ "session-card-agent"
           ; "group/sub flex h-7 w-full items-center gap-1.5 rounded-md px-2 \
              text-left text-[12px] text-foreground/85 hover:bg-accent \
              hover:text-foreground narrow:h-11"
           ]
           @
           if Session_card.Activity.running activity then [ "running" ] else []
          )
      ; Attr.title (String.strip a.task)
      ; (if depth = 0
         then Attr.empty
         else Attr.style (Css_gen.padding_left (`Px (8 + (12 * depth)))))
      ; Attr.on_click (fun _ -> inject (Action.Open_subagent_chat a.id))
      ]
    [ Node.span
        ~attrs:[ Attr.class_ "min-w-0 truncate" ]
        [ Node.text (Agents.Agent.title a) ]
    ; Icon.view
        ~class_:
          "size-3! shrink-0 text-muted-foreground opacity-0 \
           group-hover/sub:opacity-100 group-focus-visible/sub:opacity-100"
        Arrow_up_right
    ; Node.span
        ~attrs:
          [ Attr.class_
              (if failed
               then "ml-auto shrink-0 text-[11px] text-destructive"
               else "ml-auto shrink-0 text-[11px] text-muted-foreground")
          ]
        [ Node.text (Session_card.Activity.to_string activity) ]
    ]
;;

(* What ended, folded into one row by default: "24 finished · 3 failed";
   unfolded, they follow it, the latest first. [counts] are (how many, what,
   its class), those of none left out. *)
let ended_row
      (m : Model.t)
      ~inject
      ~(which : Session_card.Section.t)
      ~cls
      counts
  =
  let open_ = Session_card.is_open m.session_card which in
  let parts =
    List.filter_map counts ~f:(fun (n, what, cls) ->
      Option.some_if
        (n > 0)
        (Node.span
           ~attrs:[ Attr.class_ cls ]
           [ Node.text (sprintf "%d %s" n what) ]))
    |> List.intersperse ~sep:(Node.span [ Node.text " · " ])
  in
  Node.button
    ~attrs:
      [ Attr.type_ "button"
      ; Attr.class_
          (cls
           ^ " flex h-7 w-full items-center gap-1.5 rounded-md px-2 text-left \
              text-[12px] text-muted-foreground hover:bg-accent \
              hover:text-foreground narrow:h-11")
      ; Attr.create "aria-expanded" (Bool.to_string open_)
      ; Attr.on_click (fun _ -> inject (Action.Session_card (Fold which)))
      ]
    [ Node.span ~attrs:[ Attr.class_ "min-w-0 truncate" ] parts
    ; Icon.view
        ~class_:
          (if open_
           then "ml-auto size-3! shrink-0 rotate-90 transition-transform"
           else "ml-auto size-3! shrink-0 transition-transform")
        Chevron_right
    ]
;;

(* For equal timestamps the backend lists older entries first. Older
   servers omit job timestamps, so preserve reverse launch order there. *)
let newest_first items ~at =
  List.rev items
  |> List.stable_sort ~compare:(fun a b ->
    Option.compare Time_ns.compare (at b) (at a))
;;

let agent_time ((a : Agents.Agent.t), _) =
  Some (Option.value a.ended_at ~default:a.started_at)
;;

let job_time (j : Agents.Job.t) =
  Option.first_some j.info.ended_at j.info.started_at
;;

let ended_agents (m : Model.t) ~inject ended =
  match ended with
  | [] -> []
  | ended ->
    let failed =
      List.count ended ~f:(fun ((a : Agents.Agent.t), _) ->
        Agents.Status.equal a.status Failed)
    in
    ended_row
      m
      ~inject
      ~which:Ended
      ~cls:"session-card-ended"
      [ List.length ended - failed, "finished", ""
      ; failed, "failed", "text-destructive"
      ]
    ::
    (if Session_card.is_open m.session_card Ended
     then
       List.map (newest_first ended ~at:agent_time) ~f:(subagent_row m ~inject)
     else [])
;;

(* A job: its command, then its id and last line of output, with how it
   stands; a running one has a button that kills it. *)
let job_row (m : Model.t) ~inject (j : Agents.Job.t) =
  let now = Option.value m.now ~default:Time_ns.epoch in
  let state = Session_card.Job_state.of_job j in
  let elapsed = Agents.job_elapsed j ~now in
  let id = j.info.id in
  let last_line = Option.value j.info.last_line ~default:"" in
  let state_cls =
    match state with
    | Failed _ -> "ml-auto shrink-0 tabular-nums text-destructive"
    | Running | Done | Killed -> "ml-auto shrink-0 tabular-nums"
  in
  let kill =
    match state with
    | Done | Killed | Failed _ -> Node.none
    | Running when Option.is_some m.subagent_chat -> Node.none
    | Running ->
      let stopping = Set.mem m.agents.stopping (Job id) in
      Loon.Button.view
        ~variant:Ghost
        ~size:Icon_xs
        ~class_:
          "session-card-kill shrink-0 text-muted-foreground \
           hover:text-destructive narrow:size-11"
        ~disabled:stopping
        ~attrs:
          [ Attr.title
              (if stopping
               then sprintf "Killing %s…" id
               else sprintf "Kill %s (/jobs kill %s)" id id)
          ; Attr.create "aria-label" (sprintf "Kill %s" id)
          ]
        ~on_click:
          (if stopping then Effect.Ignore else inject (Action.Kill_job id))
        [ Icon.view (if stopping then Loader_circle else Square) ]
  in
  Node.div
    ~attrs:
      [ Attr.classes
          ([ "session-card-job"
           ; "flex w-full items-center gap-1 rounded-md py-1 pr-1 pl-2 \
              text-[12px] hover:bg-accent narrow:min-h-11"
           ]
           @
           match state with
           | Running -> [ "running" ]
           | Done | Killed | Failed _ -> [])
      ; Attr.title
          (String.concat
             ~sep:"\n"
             (List.filter_opt
                [ Some (String.strip j.info.command)
                ; Option.some_if (not (String.is_empty last_line)) last_line
                ]))
      ; Attr.create "data-job" id
      ]
    [ Node.button
        ~attrs:
          [ Attr.type_ "button"
          ; Attr.class_
              "flex min-w-0 flex-1 cursor-pointer flex-col justify-center \
               text-left narrow:min-h-11"
          ; Attr.create
              "aria-label"
              ("Inspect job " ^ id ^ ": " ^ Chat_html.first_line j.info.command)
          ; Attr.on_click (fun _ -> inject (Action.Inspect_job id))
          ]
        [ Node.span
            ~attrs:
              [ Attr.class_ "min-w-0 truncate font-mono text-foreground/85" ]
            [ Node.text (Chat_html.first_line j.info.command) ]
        ; Node.span
            ~attrs:
              [ Attr.class_
                  "flex min-w-0 items-center gap-1.5 text-[11px] \
                   text-muted-foreground"
              ]
            [ Node.span
                ~attrs:[ Attr.class_ "shrink-0 tabular-nums" ]
                [ Node.text id ]
            ; Node.span
                ~attrs:[ Attr.class_ "min-w-0 truncate font-mono" ]
                [ Node.text last_line ]
            ; Node.span
                ~attrs:[ Attr.class_ state_cls ]
                [ (match state with
                   | Running ->
                     Node.span
                       ~attrs:[ Attr.class_ "sr-only" ]
                       [ Node.text "running " ]
                   | Done | Killed | Failed _ -> Node.none)
                ; Node.text (Session_card.Job_state.to_string state ~elapsed)
                ]
            ]
        ]
    ; kill
    ]
;;

let ended_jobs (m : Model.t) ~inject ended =
  let count f =
    List.count ended ~f:(fun j -> f (Session_card.Job_state.of_job j))
  in
  match ended with
  | [] -> []
  | ended ->
    ended_row
      m
      ~inject
      ~which:Ended_jobs
      ~cls:"session-card-jobs-ended"
      [ ( count (function
            | Done -> true
            | _ -> false)
        , "finished"
        , "" )
      ; ( count (function
            | Killed -> true
            | _ -> false)
        , "killed"
        , "" )
      ; ( count (function
            | Failed _ -> true
            | _ -> false)
        , "failed"
        , "text-destructive" )
      ]
    ::
    (if Session_card.is_open m.session_card Ended_jobs
     then List.map (newest_first ended ~at:job_time) ~f:(job_row m ~inject)
     else [])
;;

(* A chat above the one on show: the session's ([None]) or a subagent's. *)
let parent_row ~inject ~label ~title (target : string option) =
  Node.button
    ~attrs:
      [ Attr.type_ "button"
      ; Attr.class_
          "session-card-parent flex h-7 w-full items-center gap-1.5 rounded-md \
           px-2 text-left text-[12px] text-foreground/85 hover:bg-accent \
           hover:text-foreground narrow:h-11"
      ; Attr.title title
      ; Attr.on_click (fun _ ->
          inject
            (match target with
             | None -> Action.Close_subagent_chat
             | Some id -> Action.Open_subagent_chat id))
      ]
    [ Node.span ~attrs:[ Attr.class_ "min-w-0 truncate" ] [ Node.text label ] ]
;;

(* A click (or a right-click) opens the worktree's menu: open it here or in
   a new session, its pull request, remove it. *)
let worktree_row
      (m : Model.t)
      ~inject
      ((s : Session_summary.t), (n : Prigh_ui.Session_worktrees.Node.t))
  =
  let w = n.worktree in
  let id = Context_menu.worktree_dom_id ~session:s.id w.path in
  let target =
    Context_menu.Target.Worktree { session = s.path; path = w.path }
  in
  let opening =
    Option.equal String.equal (Worktrees.entering m.worktrees) (Some w.path)
  in
  let menu_at (ev : Js_of_ocaml.Dom_html.mouseEvent Js_of_ocaml.Js.t) =
    let x = Float.to_int (Js_of_ocaml.Js.to_float ev##.clientX)
    and y = Float.to_int (Js_of_ocaml.Js.to_float ev##.clientY) in
    let anchor : Context_menu.Anchor.t =
      (* The desktop row disappears when its popover closes. *)
      if x = 0 && y = 0
      then Element (if m.narrow then id else "quick-look-trigger")
      else Point { x; y }
    in
    Js_of_ocaml.Dom.preventDefault ev;
    Effect.Many
      [ Effect.Stop_propagation; inject (Action.Open_menu { target; anchor }) ]
  in
  let changes =
    Option.bind n.listed ~f:(fun l -> l.changes)
    |> Option.filter ~f:(fun c -> c > 0)
  in
  Node.button
    ~attrs:
      [ Attr.type_ "button"
      ; Attr.classes
          ([ "session-card-worktree"
           ; "flex h-7 w-full items-center gap-2 rounded-md px-2 text-left \
              text-[12px] hover:bg-accent narrow:h-11"
           ]
           @ (if n.here then [ "current" ] else [])
           @ if opening then [ "opening" ] else [])
      ; Attr.id id
      ; Attr.create "data-worktree" w.path
      ; Attr.create "data-owner" s.id
      ; Attr.create "aria-haspopup" "menu"
      ; Attr.title
          (Tilde.of_path ?host_home:(Tilde.session_host_home m.state s) w.path)
      ; (if n.here then Attr.create "aria-current" "true" else Attr.empty)
      ; Attr.on_click
          (if m.narrow
           then
             fun _ -> inject (Action.Open_menu { target; anchor = Element id })
           else menu_at)
      ; Attr.on_contextmenu menu_at
      ]
    [ (if m.narrow
       then Node.none
       else if n.here
       then Icon.view ~class_:"shrink-0 text-primary" Check
       else Icon.view ~class_:"shrink-0 text-muted-foreground" Git_branch)
    ; Node.span
        ~attrs:
          [ Attr.class_
              (if n.here
               then "min-w-0 truncate font-mono text-foreground"
               else "min-w-0 truncate font-mono text-foreground/85")
          ]
        [ Node.text (Prigh_ui.Session_worktrees.Node.label n) ]
    ; (match changes with
       | Some c ->
         Node.span
           ~attrs:
             [ Attr.class_
                 "ml-auto shrink-0 text-[11px] tabular-nums \
                  text-muted-foreground"
             ; Attr.title
                 (sprintf "%d changed file%s" c (if c = 1 then "" else "s"))
             ]
           [ Node.text (sprintf "%d changed" c) ]
       | None -> Node.none)
    ]
;;

let sections (m : Model.t) ~inject =
  let active, ended = List.partition_tf (agents m) ~f:running_agent in
  let children = active_rows m ~inject in
  let running, past =
    List.partition_tf (jobs m) ~f:(fun (j : Agents.Job.t) -> j.info.running)
  in
  let finished = finished_rows m ~inject in
  let count = List.length finished + List.length ended + List.length past in
  let worktrees = worktrees m in
  let in_subagent = Option.is_some m.subagent_chat in
  let session =
    Option.value_map
      m.state
      ~default:"The session's own chat"
      ~f:(Session_title.of_state m)
  in
  family_rows m ~inject
  @ [ (if not in_subagent
       then Node.none
       else (
         let rows =
           parent_row ~inject ~label:"Root" ~title:session None
           :: List.map (parents m) ~f:(fun (a : Agents.Agent.t) ->
             parent_row
               ~inject
               ~label:(Agents.Agent.title a)
               ~title:(String.strip a.task)
               (Some a.id))
         in
         section
           m
           ~inject
           ~which:Parents
           ~count:(Some (List.length rows))
           ~glyph:Arrow_up
           ~name:"Parents"
           rows))
    ; (if List.is_empty active && List.is_empty children
       then Node.none
       else
         section
           m
           ~inject
           ~which:Subagents
           ~glyph:Bot
           ~name:"Subagents"
           ~count:(Some (List.length active + List.length children))
           (children
            @ List.map
                (newest_first active ~at:agent_time)
                ~f:(subagent_row m ~inject)))
    ; (if List.is_empty running
       then Node.none
       else
         section
           m
           ~inject
           ~which:Jobs
           ~glyph:Square_terminal
           ~name:"Jobs"
           ~count:(Some (List.length running))
           (List.map (newest_first running ~at:job_time) ~f:(job_row m ~inject)))
    ; (if count = 0
       then Node.none
       else
         section
           m
           ~inject
           ~which:History
           ~glyph:Rotate_ccw
           ~name:"History"
           ~count:(Some count)
           (finished @ ended_agents m ~inject ended @ ended_jobs m ~inject past))
    ; Automation_view.row m ~inject ~cls:heading
    ; (if List.is_empty worktrees || in_subagent
       then Node.none
       else
         section
           m
           ~inject
           ~which:Worktrees
           ~count:(Some (List.length worktrees))
           ~glyph:Git_branch
           ~name:"Worktrees"
           (List.map worktrees ~f:(worktree_row m ~inject)))
    ]
;;

let quick_row ~cls ~attrs ~on_click ~icon ~label ~time ~running =
  button
    ~variant:Ghost
    ~cls:(cls ^ " quick-row" ^ if running then " running" else "")
    ~attrs
    ~on_click
    [ (if running then Node.none else Icon.view icon)
    ; span ~cls:"min-w-0 flex-1 truncate" label
    ; span ~cls:"shrink-0 text-xs tabular-nums text-muted-foreground" time
    ; Icon.view Chevron_right
    ]
;;

let quick_agent (m : Model.t) ~inject ~now ((a : Agents.Agent.t), _) =
  let running = Agents.Status.equal a.status Running in
  let row =
    quick_row
      ~cls:"session-card-agent"
      ~attrs:[ Attr.title (String.strip a.task) ]
      ~on_click:(inject (Action.Open_subagent_chat a.id))
      ~icon:Bot
      ~label:(Agents.Agent.title a)
      ~running
      ~time:
        (if running
         then Agents.format_span (Agents.agent_elapsed a ~now)
         else
           Session_card.Activity.to_string
             (Session_card.Activity.of_agent a ~now))
  in
  if
    Agents.Status.equal a.status Failed
    && Option.is_none m.subagent_chat
    && Option.exists m.state ~f:(fun s ->
      Session_engine.supports s.engine Steer_subagent)
  then
    div
      ~cls:"flex items-center"
      [ row
      ; button
          ~variant:Ghost
          ~size:Sm
          ~cls:"quick-look-retry text-primary"
          ~title:"Ask this subagent to retry its last task"
          ~label:("Retry " ^ Agents.Agent.title a)
          ~on_click:(inject (Action.Retry_subagent a.id))
          [ Node.text "Retry"; Icon.view Rotate_ccw ]
      ]
  else row
;;

let quick_job ~inject ~now (j : Agents.Job.t) =
  let id = j.info.id in
  let label = Chat_html.first_line j.info.command in
  quick_row
    ~cls:"session-card-job"
    ~attrs:
      [ Attr.create "data-job" id
      ; Attr.create "aria-label" ("Inspect job " ^ id ^ ": " ^ label)
      ; Attr.title
          (String.concat
             ~sep:"\n"
             (id
              :: String.strip j.info.command
              :: Option.to_list j.info.last_line))
      ]
    ~on_click:(inject (Action.Inspect_job id))
    ~icon:Square_terminal
    ~label
    ~running:j.info.running
    ~time:
      (Session_card.Job_state.to_string
         (Session_card.Job_state.of_job j)
         ~elapsed:(Agents.job_elapsed j ~now))
;;

let pin (m : Model.t) ~inject =
  let pinned = m.session_card.pinned in
  button
    ~variant:Ghost
    ~size:Icon_sm
    ~cls:
      "activity-pin narrow:size-11 text-muted-foreground aria-pressed:bg-muted \
       aria-pressed:text-foreground"
    ~attrs:[ Attr.create "aria-pressed" (Bool.to_string pinned) ]
    ~title:(if pinned then "Unpin activity" else "Keep activity open")
    ~label:"Pin activity"
    ~on_click:(inject (Action.Session_card Toggle_pin))
    [ Html.icon (if pinned then Pin_off else Pin) ]
;;

let phone_header m ~inject =
  [ pin m ~inject
  ; button
      ~variant:Ghost
      ~size:Icon_sm
      ~cls:"narrow:size-11"
      ~label:"Close session activity"
      ~on_click:(inject (Action.Session_card (Sheet false)))
      [ Icon.view X ]
  ]
;;

let quick_content (m : Model.t) ~inject ~change ~active ~running =
  let now = Option.value m.now ~default:Time_ns.epoch in
  let agent = quick_agent m ~inject ~now in
  let job = quick_job ~inject ~now in
  let history_rows agents jobs =
    List.map agents ~f:(fun a -> agent_time a, agent a)
    @ List.map jobs ~f:(fun j -> job_time j, job j)
    |> newest_first ~at:fst
    |> List.map ~f:snd
  in
  let fold which = inject (Action.Session_card (Fold which)) in
  let history = Session_card.is_open m.session_card History in
  let children = active_rows m ~inject in
  let idle =
    List.is_empty active && List.is_empty running && active_children m = 0
  in
  let header =
    div
      ~cls:"flex items-center gap-1"
      [ (if history
         then
           button
             ~variant:Ghost
             ~size:Icon_sm
             ~cls:"quick-back"
             ~label:"Back to activity"
             ~on_click:(fold History)
             [ Icon.view Chevron_left ]
         else Node.none)
      ; span
          ~cls:"mr-auto px-1 font-semibold text-sm"
          (if history
           then "History"
           else if idle
           then "Session activity"
           else "Running now")
      ; pin m ~inject
      ; button
          ~variant:Ghost
          ~size:Icon_sm
          ~label:"Close session activity"
          ~on_click:(change false)
          [ Icon.view X ]
      ]
  in
  if history
  then (
    let failed_agents, finished_agents =
      agents m
      |> List.filter ~f:(fun ((a : Agents.Agent.t), _) ->
        not (Agents.Status.equal a.status Running))
      |> List.partition_tf ~f:(fun ((a : Agents.Agent.t), _) ->
        Agents.Status.equal a.status Failed)
    in
    let failed_jobs, finished_jobs =
      jobs m
      |> List.filter ~f:(fun (j : Agents.Job.t) -> not j.info.running)
      |> List.partition_tf ~f:(fun j ->
        match Session_card.Job_state.of_job j with
        | Failed _ -> true
        | Killed | Done | Running -> false)
    in
    let group which cls label agents jobs children =
      let count =
        List.length agents + List.length jobs + List.length children
      in
      let expanded = Session_card.is_open m.session_card which in
      if count = 0
      then []
      else
        button
          ~variant:Ghost
          ~cls:(cls ^ " quick-row")
          ~attrs:[ Attr.create "aria-expanded" (Bool.to_string expanded) ]
          ~on_click:(fold which)
          [ span ~cls:"mr-auto" label
          ; Node.text (Int.to_string count)
          ; Icon.view (if expanded then Chevron_down else Chevron_right)
          ]
        :: (if expanded then history_rows agents jobs @ children else [])
    in
    let groups =
      group Failed "quick-failed" "Failed" failed_agents failed_jobs []
      @ group
          Finished
          "quick-finished"
          "Finished"
          finished_agents
          finished_jobs
          (finished_rows m ~inject)
    in
    [ header ]
    @
    if List.is_empty groups
    then [ span ~cls:"quick-empty" "No past activity" ]
    else groups)
  else (
    let trees = if Option.is_some m.subagent_chat then [] else worktrees m in
    let expanded = Session_card.is_open m.session_card Worktrees in
    let footer =
      div
        ~cls:"quick-footer"
        [ button
            ~variant:Ghost
            ~size:Sm
            ~cls:"quick-history"
            ~on_click:(fold History)
            [ Icon.view Rotate_ccw; Node.text "History" ]
        ; Automation_view.row m ~inject ~cls:"flex items-center gap-1.5"
        ; (if List.is_empty trees
           then Node.none
           else
             button
               ~variant:Ghost
               ~size:Sm
               ~cls:"quick-worktrees ml-auto"
               ~label:"Worktrees"
               ~title:"Worktrees"
               ~attrs:
                 [ Attr.create "aria-controls" "session-card-worktrees-content"
                 ; Attr.create "aria-expanded" (Bool.to_string expanded)
                 ]
               ~on_click:(fold Worktrees)
               [ Icon.view Git_branch
               ; Node.text (Int.to_string (List.length trees))
               ; Icon.view (if expanded then Chevron_up else Chevron_down)
               ])
        ]
    in
    [ header ]
    @ family_rows m ~inject
    @ (match
         children @ List.map (newest_first active ~at:agent_time) ~f:agent
       with
       | [] -> []
       | rows ->
         [ section
             m
             ~inject
             ~which:Subagents
             ~glyph:Bot
             ~name:"Subagents"
             ~count:None
             rows
         ])
    @ (match running with
       | [] -> []
       | rows ->
         [ section
             m
             ~inject
             ~which:Jobs
             ~glyph:Square_terminal
             ~name:"Jobs"
             ~count:None
             (List.map (newest_first rows ~at:job_time) ~f:job)
         ])
    @ (if idle && List.is_empty children
       then [ span ~cls:"quick-empty" "Nothing running" ]
       else [])
    @ [ footer
      ; (if List.is_empty trees
         then Node.none
         else
           div
             ~attrs:
               [ Attr.id "session-card-worktrees-content"
               ; Attr.class_ "quick-tree-list"
               ; Attr.create "aria-hidden" (Bool.to_string (not expanded))
               ]
             (if expanded
              then List.map trees ~f:(worktree_row m ~inject)
              else []))
      ])
;;

let quick_look (m : Model.t) ~inject =
  if m.narrow
  then Node.none
  else (
    let open_ =
      m.session_card.sheet && (m.session_card.pinned || Option.is_none m.dialog)
    in
    let change show = inject (Action.Session_card (Sheet show)) in
    let active = List.filter (agents m) ~f:running_agent in
    let running =
      List.filter (jobs m) ~f:(fun (j : Agents.Job.t) -> j.info.running)
    in
    let counts =
      List.filter_map
        [ List.length active + active_children m, "agent"
        ; List.length running, "job"
        ]
        ~f:(fun (n, noun) ->
          if n = 0
          then None
          else Some (sprintf "%d %s%s" n noun (if n = 1 then "" else "s")))
      |> String.concat ~sep:" · "
    in
    let title =
      if String.is_empty counts
      then "Session activity"
      else "Session activity: " ^ counts
    in
    Loon.Popover.view ~id:"quick-look" ~open_ ~on_open_change:change (fun p ->
      [ Loon.Popover.trigger
          p
          (Loon.Button.view
             ~variant:Ghost
             ~size:(if String.is_empty counts then Icon_sm else Sm)
             ~class_:"quick-trigger text-muted-foreground hover:text-foreground"
             ~attrs:[ Attr.title title; Attr.create "aria-label" title ]
             [ Icon.view Activity
             ; (if String.is_empty counts then Node.none else span counts)
             ])
      ; Loon.Popover.content
          ~align:End
          ~dismiss_on_focus_outside:false
          ~pinned:m.session_card.pinned
          ~side_offset:8.
          ~attrs:[ Attr.create "aria-label" "Session activity" ]
          ~class_:
            (if m.session_card.pinned
             then "loon quick-popover session-card activity-pinned"
             else "loon quick-popover session-card")
          p
          (if open_
           then quick_content m ~inject ~change ~active ~running
           else [])
      ]))
;;

let view (m : Model.t) ~inject =
  if not m.narrow
  then Node.none
  else if m.session_card.pinned
  then
    div
      ~cls:"loon session-card activity-pinned"
      ~attrs:[ Attr.role "region"; Attr.create "aria-label" "Session activity" ]
      [ div
          ~cls:"flex items-center gap-1 px-3"
          (span ~cls:"mr-auto text-sm font-semibold" "Activity"
           :: phone_header m ~inject)
      ; div
          ~cls:
            "activity-pinned-body flex min-h-0 flex-col gap-1 overflow-y-auto \
             overscroll-contain px-3"
          (sections m ~inject)
      ]
  else if not (something m)
  then Node.none
  else
    Loon.Drawer.view
      ~id:"session-card-sheet"
      ~open_:m.session_card.sheet
      ~on_open_change:(fun open_ -> inject (Action.Session_card (Sheet open_)))
      (fun d ->
         [ Loon.Drawer.content
             d
             ~class_:"loon session-card sheet"
             [ Loon.Drawer.header
                 ~class_:"flex flex-row items-center gap-1"
                 (Loon.Drawer.title d ~class_:"mr-auto" [ Node.text "Activity" ]
                  :: phone_header m ~inject)
             ; div
                 ~cls:
                   "flex min-h-0 flex-1 flex-col gap-1 overflow-y-auto \
                    overscroll-contain px-3 \
                    pb-[max(12px,env(safe-area-inset-bottom))]"
                 (sections m ~inject)
             ]
         ])
;;
