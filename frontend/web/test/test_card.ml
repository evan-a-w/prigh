open! Core
module H = Harness
open Agent_events

(* The session's status at the composer's right: the context ring (what
   the agent is doing, for screen readers; turning while it works) and its
   card (the context, the cost, the activity, the branch); what applies at
   the right of the chrome, when anything does. Where tools run is the
   composer's chip. Each [card] prints the lines as the user reads them,
   then what is lit (by its class). *)

let plan =
  {|{"steps":[{"step":"Look","status":"completed"},{"step":"Final nix GC","status":"in_progress"}]}|}
;;

let backend_only = {|[{"id":"backend","name":"container","cwd":"/work"}]|}

let fields
      ?(hosts = backend_only)
      ?(active_host = "backend")
      ?branch
      ?plan
      ?(running = false)
      ()
  =
  [ "cwd", `String "/work"
  ; ("running", if running then `True else `False)
  ; "context_tokens", `Number "10000"
  ; "cost_usd", `Number "1.3021"
  ; ( "usage"
    , Jsonaf.of_string {|{"input":1600000,"output":21000,"cache_read":0}|} )
  ; "hosts", Jsonaf.of_string hosts
  ; "active_host", `String active_host
  ]
  @ [ ( "git_branch"
      , Option.value_map branch ~default:`Null ~f:(fun b -> `String b) )
    ]
  @ Option.value_map plan ~default:[] ~f:(fun p ->
    [ "plan", Jsonaf.of_string p ])
;;

let state h ?hosts ?active_host ?branch ?plan ?running () =
  H.event
    h
    (sprintf
       {|{"type":"event","event":"state","state":%s}|}
       (H.state_json
          ~fields:(fields ?hosts ?active_host ?branch ?plan ?running ())
          ()))
;;

let thinking h =
  H.event h {|{"type":"event","event":"agent_start"}|};
  H.event
    h
    {|{"type":"event","event":"message_update","partial":{"role":"assistant","content":[{"type":"thinking","text":""}],"stop_reason":{"type":"end_turn"},"usage":{"input":0,"output":0,"cache_read":0},"model":"m"},"delta":{"type":"thinking_delta","text":""}}|}
;;

(* The status as it stands. *)
let card h =
  print_endline "now:";
  H.text h ~selector:".context-ring-anchor .sr-only";
  print_endline "applies:";
  H.text h ~selector:".chrome-tools .status-notes";
  print_endline "context:";
  H.names h ~selector:".context-ring";
  H.text h ~selector:".context-card .context-card-sub";
  print_endline "where:";
  H.text h ~selector:".context-card .branch-line";
  print_endline "lit:";
  List.iter [ "lamp"; "warm"; "hot" ] ~f:(fun cls ->
    H.elements h ~selector:(".composer ." ^ cls))
;;

let%expect_test
    "the status idle, thinking, with a subagent and a quiet transcript"
  =
  let h = H.create ~state:(H.state_json ~fields:(fields ()) ()) () in
  (* Idle, out of git, the backend the only host: two lines, nothing lit. *)
  card h;
  [%expect
    {|
    now:
    Ready
    applies:
    context:
    button "Context 5% full, $1.30: details"
    5% used · compacts at 160k (80%)
    where:
    lit:
    |}];
  (* The card: the context, the cost to the cent, the tokens. *)
  H.text h ~selector:".context-card";
  [%expect
    {|
    Context 10k / 200k
    5% used · compacts at 160k (80%)
    This session $1.30
    Cache hits 0%
    Tokens 1.6M in · 21k out
    Status Ready
    Reasoning Medium
    Mode Auto: never asks
    Model Claude Opus 5.5
    /compact to free context (Details)
    |}];
  (* Thinking: the activity is the one thing lit. *)
  state h ~running:true ();
  thinking h;
  card h;
  [%expect
    {|
    now:
    Thinking
    applies:
    context:
    button "Context 5% full, $1.30: details"
    5% used · compacts at 160k (80%)
    where:
    lit:
    |}];
  (* The agent runs a subagent in the background (the agents' toggle
     counts it; the status does not), and the transcript is quiet: a note. *)
  List.iter
    ~f:(H.event h)
    [ call ~id:"s1" ~name:"subagent" {|{"task":"Survey"}|}
    ; tool_start ~id:"s1" ~name:"subagent" {|{"task":"Survey"}|}
    ; start ~call:"s1" ~agent:"a1" "Survey"
    ; inner ~call:"s1" ~agent:"a1" {|{"event":"agent_start"}|}
    ; tool_end ~id:"s1" ~name:"subagent" "started agent a1 (Survey)"
    ];
  H.quiet h (fun () -> H.act h (Run "/verbosity quiet"));
  card h;
  [%expect
    {|
    (Rpc (method_ list_subagents) (params ()) (tag Subagents))
    now:
    Running tools
    applies:
    context:
    button "Context 5% full, $1.30: details"
    5% used · compacts at 160k (80%)
    where:
    lit:
    |}];
  (* The agent done: nothing is lit but the note. *)
  state h ();
  card h;
  [%expect
    {|
    (Rpc (method_ list_worktrees) (params ())
     (tag (Worktrees (place  "s1\
                            \nbackend\
                            \n/work") (purpose (Sidebar 2)))))
    now:
    Ready
    applies:
    context:
    button "Context 5% full, $1.30: details"
    5% used · compacts at 160k (80%)
    where:
    lit:
    |}];
  (* Clicking the ring opens its card; Details there, the session's. *)
  H.click h ~selector:".context-ring";
  H.elements h ~selector:".context-ring-anchor";
  H.click h ~selector:".context-card .context-details";
  [%expect
    {|
    Toggle_context_card
    (Rpc (method_ usage_limits) (params ()) (tag Usage_loaded))
    <div class="context-ring-anchor flex open relative shrink-0 z-(--z-menu-anchor)">
    Toggle_context_card
    (Run /session)
    (Focus dialog)
    (Rpc (method_ session_stats) (params ()) (tag Session_stats))
    |}]
;;

let%expect_test
    "the branch in the details; the host in the composer, the plan a note"
  =
  let others =
    {|[{"id":"backend","name":"container","cwd":"/work"},{"id":"c7","name":"build-runner-eu-west-a-long-hostname","cwd":"/srv/work"}]|}
  in
  let branch = "feature/a-rather-long-branch-for-the-sidebar-card" in
  let h =
    H.create ~state:(H.state_json ~fields:(fields ~branch ~plan ()) ()) ()
  in
  (* A branch: a line of the details, whatever the hosts; the plan is a
     note at the right of the chrome. *)
  H.elements h ~selector:".chat-chrome > *";
  H.elements h ~selector:".chrome-tools > *";
  H.text h ~selector:".context-card .branch-line";
  H.elements h ~selector:".status-notes .plan";
  state h ~branch ~plan ~hosts:others ~active_host:"c7" ();
  H.text h ~selector:".context-card .branch-line";
  H.names h ~selector:".composer .host-chip";
  [%expect
    {|
    <Vdom.Node.none-widget class="">
    <div class="chrome-center flex items-center min-w-0">
    <div class="chrome-tools flex gap-0.5 items-center ml-auto">
    <div class="status-notes">
    <button class="[&_svg:not([class*='size-'])]:size-4 [&_svg]:pointer-events-none [&_svg]:shrink-0 active:not-aria-[haspopup]:translate-y-px aria-expanded:bg-muted aria-expanded:text-foreground aria-invalid:border-destructive aria-invalid:ring-3 aria-invalid:ring-destructive/20 bg-clip-padding border border-transparent dark:aria-invalid:border-destructive/50 dark:aria-invalid:ring-destructive/40 dark:hover:bg-muted/50 disabled:opacity-50 disabled:pointer-events-none focus-visible:border-ring focus-visible:ring-3 focus-visible:ring-ring/50 font-medium group/button hover:bg-muted hover:text-foreground in-data-[slot=button-group]:rounded-lg inline-flex items-center justify-center outline-none quick-trigger rounded-[min(var(--radius-md),12px)] rounded-lg select-none shrink-0 size-7 text-muted-foreground text-sm transition-all whitespace-nowrap">
    <Vdom.Node.none-widget class="">
    <div class="flex gap-0.5 items-center panel-toggles">
    <Vdom.Node.none-widget class="">
    Branch feature/a-rather-long-branch-for-the-sidebar-card
    <button class="[&>svg]:pointer-events-none [&>svg]:size-3! [a]:hover:bg-muted [a]:hover:text-muted-foreground aria-invalid:border-destructive aria-invalid:ring-destructive/20 border border-border cursor-pointer dark:aria-invalid:ring-destructive/40 focus-visible:border-ring focus-visible:ring-[3px] focus-visible:ring-ring/50 font-medium gap-1 group/badge h-5 has-data-[icon=inline-end]:pr-1.5 has-data-[icon=inline-start]:pl-1.5 hover:bg-muted hover:text-foreground inline-flex items-center justify-start link loon max-w-[36ch] mode narrow:h-11 narrow:max-w-full narrow:text-sm overflow-hidden plan px-2 py-0.5 rounded-4xl shrink-0 status-item text-muted-foreground text-xs transition-all w-fit whitespace-nowrap">
    (Rpc (method_ list_worktrees) (params ())
     (tag (Worktrees (place  "s1\
                            \nc7\
                            \n/work") (purpose (Sidebar 2)))))
    Branch feature/a-rather-long-branch-for-the-sidebar-card
    button "build-runner-eu-west-a-long-hostname" -- Tools run on build-runner-eu-west-a-long-hostname, in /srv/work (/host switches)
    |}];
  (* No host at all: the chip says so, lit, and the card has nothing lit. *)
  state h ~hosts:"[]" ~active_host:"" ();
  card h;
  H.elements h ~selector:".composer .warm";
  [%expect
    {|
    (Rpc (method_ list_worktrees) (params ())
     (tag (Worktrees (place  "s1\
                            \n\
                            \n/work") (purpose (Sidebar 3)))))
    now:
    Ready
    applies:
    context:
    button "Context 5% full, $1.30: details"
    5% used · compacts at 160k (80%)
    where:
    lit:
    <button class="btn chip-button host-chip warm">
    <button class="btn chip-button host-chip warm">
    |}];
  (* Out of git: no branch line. *)
  state h ();
  H.elements h ~selector:".context-card .branch-line";
  [%expect
    {|
    (Rpc (method_ list_worktrees) (params ())
     (tag (Worktrees (place  "s1\
                            \nbackend\
                            \n/work") (purpose (Sidebar 4)))))
    |}];
  (* Without the sidebar the chrome has its toggle and the settings, the
     plan opens /todos; the host stays the composer's alone. *)
  state h ~branch ~plan ~hosts:others ~active_host:"c7" ();
  H.quiet h (fun () -> H.act h Toggle_sidebar);
  H.text h ~selector:".chat-chrome";
  H.elements h ~selector:".chat-chrome .host-chip";
  H.click h ~selector:".status-notes .plan";
  [%expect
    {|
    (Rpc (method_ list_worktrees) (params ())
     (tag (Worktrees (place  "s1\
                            \nc7\
                            \n/work") (purpose (Sidebar 5)))))
    (Sessions (Ctrl+B))
    New session
    (Plan: Final nix GC)
    (Session activity)
    (Files (Ctrl+Shift+F)) (Terminal (Ctrl+`)) (Review changes (Alt+R))
    (Settings (Ctrl+, or /settings))
    (Run /todos)
    (Focus dialog)
    |}]
;;

let%expect_test "an agent's model of unknown window: its tokens, no percentage" =
  let fields =
    List.Assoc.add
      (fields ())
      ~equal:String.equal
      "model"
      (Jsonaf.of_string
         {|{"id":"neon","provider":"acp:antigravity","key":"acp:antigravity/neon","name":"Neon","context_window":0,"max_output":0,"supports_thinking":false,"cost":{"input":0,"output":0,"cache_read":0}}|})
  in
  let h = H.create ~state:(H.state_json ~fields ()) () in
  H.names h ~selector:".context-ring";
  H.text h ~selector:".context-card .context-card-head";
  H.text h ~selector:".context-card .context-card-sub";
  [%expect
    {|
    button "Context and cost ($1.30): details"
    Context 10k
    Window unknown: no automatic compaction
    |}]
;;
