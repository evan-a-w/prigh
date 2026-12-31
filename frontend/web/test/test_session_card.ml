open! Core
module H = Harness
open Agent_events

(* Desktop Quick look and the phone activity sheet. *)

let events h = List.iter ~f:(H.event h)

let worktrees =
  {|{"root":"/work","project_dir":"/home/ada/.prigh/worktrees/work","worktrees":[
     {"path":"/work","branch":"main","head":"abc1234","main":true,"current":true,"changes":0},
     {"path":"/home/ada/.prigh/worktrees/work/feat-ui","branch":"feat/ui","head":"def5678","managed":true,"changes":3},
     {"path":"/home/ada/.prigh/worktrees/work/fix-chips","branch":"fix/chips","head":"9876fed","managed":true}]}|}
;;

(* Two subagents: a1 in a tool, a2 between them; then a1 finishes. *)
let two_agents h =
  H.quiet h (fun () ->
    events
      h
      [ {|{"event":"agent_start"}|}
      ; call ~id:"s1" ~name:"subagent" {|{"task":"Fix the touch targets"}|}
      ; tool_start
          ~id:"s1"
          ~name:"subagent"
          {|{"task":"Fix the touch targets"}|}
      ; start ~call:"s1" ~agent:"a1" "Fix the touch targets"
      ; inner ~call:"s1" ~agent:"a1" {|{"event":"agent_start"}|}
      ; inner
          ~call:"s1"
          ~agent:"a1"
          (call ~id:"b1" ~name:"bash" {|{"command":"dune build"}|})
      ; inner
          ~call:"s1"
          ~agent:"a1"
          (tool_start ~id:"b1" ~name:"bash" {|{"command":"dune build"}|})
      ; call ~id:"s2" ~name:"subagent" {|{"task":"Review the phone layout"}|}
      ; tool_start
          ~id:"s2"
          ~name:"subagent"
          {|{"task":"Review the phone layout"}|}
      ; start ~call:"s2" ~agent:"a2" "Review the phone layout"
      ; inner ~call:"s2" ~agent:"a2" {|{"event":"agent_start"}|}
      ])
;;

(* Session s1, in /work, with two worktrees of its own: one it made, one a
   subagent's. *)
let with_worktrees () =
  H.create
    ~sessions:
      (sprintf
         "[%s]"
         (H.session_json
            ~cwd:"/work"
            ~repo:("/work", "/work", Some "main")
            ~worktrees:
              [ ( "/home/ada/.prigh/worktrees/work/feat-ui"
                , Some "feat/ui"
                , "/work"
                , "created" )
              ; ( "/home/ada/.prigh/worktrees/work/fix-chips"
                , Some "fix/chips"
                , "/work"
                , "agent:a1:Fix the touch targets" )
              ]
            "s1"))
    ~state:
      (H.state_json
         ~fields:[ "session_id", `String "s1"; "cwd", `String "/work" ]
         ())
    ()
;;

let open_phone_sheet h =
  H.quiet h (fun () ->
    H.act h (Set_narrow true);
    H.act h Toggle_session_card)
;;

let open_activity h =
  H.quiet h (fun () -> H.click h ~selector:"#quick-look-trigger")
;;

let%expect_test "activity opens worktrees without moving the transcript" =
  let h = with_worktrees () in
  two_agents h;
  H.reply h "list_worktrees" worktrees;
  H.names h ~selector:"#quick-look-trigger";
  open_activity h;
  H.text h ~selector:".quick-popover";
  H.elements h ~selector:".main";
  H.click h ~selector:".quick-worktrees";
  H.names h ~selector:".session-card-worktree";
  H.right_click h ~nth:1 ~selector:".session-card-worktree";
  [%expect
    {|
    button "Session activity: 2 agents"
    (Session_card (Sheet true))
    Running now (Keep activity open) ()
    (Subagents)
    (Review the phone layout 0s) (Fix the touch targets 0s)
    (History) (2)
    <main class="main">
    (Session_card (Fold Worktrees))
    button "feat/ui 3 changed" -- ~/.prigh/worktrees/work/feat-ui
    button "fix/chips" -- ~/.prigh/worktrees/work/fix-chips
    (Open_menu
     ((target
       (Worktree (session /sessions/s1.jsonl)
        (path /home/ada/.prigh/worktrees/work/fix-chips)))
      (anchor (Element quick-look-trigger))))
    (Focus dialog)
    (Place_menu (Element quick-look-trigger))
    |}]
;;

let%expect_test "a subagent finishes: how long ago, then failed" =
  let h = H.create () in
  two_agents h;
  H.quiet h (fun () ->
    events
      h
      [ end_ ~call:"s1" ~agent:"a1" ~turns:2 "Done: 44px everywhere."
      ; end_ ~error:true ~call:"s2" ~agent:"a2" ~turns:1 "The phone died."
      ]);
  open_phone_sheet h;
  H.click h ~selector:"[aria-controls=session-card-history-content]";
  H.text h ~selector:".session-card";
  H.click h ~selector:".session-card-ended";
  H.texts h ~selector:".session-card-agent" |> List.iter ~f:print_endline;
  H.quiet h (fun () ->
    H.act h (Tick (Time_ns.add H.now (Time_ns.Span.of_min 12.))));
  H.texts h ~selector:".session-card-agent" |> List.iter ~f:print_endline;
  [%expect
    {|
    (Session_card (Fold History))
    Activity
    (Keep activity open) ()
    (History 2)
    (1 finished · 1 failed)
    (Session_card (Fold Ended))
    Review the phone layout failed now
    Fix the touch targets now
    Review the phone layout failed 12m
    Fix the touch targets 12m
    |}]
;;

let%expect_test "a subagent's chat in the session's place; Esc goes back" =
  let h = H.create () in
  two_agents h;
  open_activity h;
  H.click ~nth:1 h ~selector:".session-card-agent";
  [%expect
    {|
    (Session_card (Sheet true))
    (Open_subagent_chat a1)
    (Focus editor)
    |}];
  H.key h "Escape" ~target:Page;
  H.text h ~selector:"#chat";
  H.elements h ~selector:".main > *";
  [%expect
    {|
    (Session_card (Sheet false))
    bash dune build
    <div class="chrome-anchor loon">
    <Vdom.Node.none-widget class="">
    <Vdom.Node.none-widget class="">
    <div class="chat-frame">
    <div class="toast-anchor">
    <Vdom.Node.none-widget class="">
    <footer class="busy composer">
    |}];
  H.key h "Escape" ~target:Page;
  H.elements h ~selector:".subagent-chat";
  H.elements h ~selector:".main > footer";
  [%expect
    {|
    Subagent_back
    (Focus editor)
    <footer class="composer">
    |}]
;;

let%expect_test "a transcript not loaded is fetched, and can be asked for again"
  =
  let h = H.create () in
  H.reply
    h
    "list_subagents"
    {|[{"id":"a1","call_id":"s1","parent":null,"task":"Count the modules","model":"deepseek-flash","state":"complete","started_at_ms":1791187201000,"updated_at_ms":0,"ended_at_ms":1791187231000,"turns":2,"tool_calls":1,"current_tool":null,"current_tool_started_at_ms":null,"message_count":3,"stale":false,"result":{"text":"42 modules","is_error":false}}]|};
  H.act h (Open_subagent_chat "a1");
  H.text h ~selector:"#chat";
  H.fail h "get_subagent" "gone";
  H.text h ~selector:".subagent-chat-note";
  H.click h ~selector:".subagent-chat-note button";
  H.reply
    h
    "get_subagent"
    {|{"subagent":{"id":"a1","call_id":"s1","parent":null,"task":"Count the modules","model":"deepseek-flash","state":"complete","turns":2,"result":{"text":"42 modules","is_error":false}},
       "messages":[{"role":"user","text":"Count the modules"},
                   {"role":"assistant","content":[{"type":"text","text":"There are 42 modules."}],"stop_reason":{"type":"end_turn"},"usage":{"input":0,"output":0,"cache_read":0},"model":"deepseek-flash"}]}|};
  H.text h ~selector:"#chat";
  [%expect
    {|
    (Rpc (method_ get_subagent) (params ((id a1) (elide true)))
     (tag (Subagent a1)))
    (Focus editor)
    Loading the transcript…
    Report
    42 modules
    Couldn't load the transcript: gone. (Retry)
    (Open_subagent_chat a1)
    (Rpc (method_ get_subagent) (params ((id a1) (elide true)))
     (tag (Subagent a1)))
    (Focus editor)
    Count the modules
    There are 42 modules.
    |}];
  H.click h ~selector:".session-crumbs button.chrome-title-text";
  print_s [%sexp ((H.model h).subagent_chat : string option)];
  [%expect
    {|
    Close_subagent_chat
    (Focus editor)
    ()
    |}]
;;

let%expect_test "the subagent's chat closes when the new state arrives" =
  let h = H.create () in
  two_agents h;
  H.quiet h (fun () ->
    H.act h (Open_subagent_chat "a2");
    H.act h New_session);
  print_s [%sexp ((H.model h).subagent_chat : string option)];
  H.quiet h (fun () ->
    H.event
      h
      (sprintf
         {|{"event":"state","state":%s}|}
         (H.state_json ~fields:[ "session_id", `String "s2" ] ())));
  print_s [%sexp ((H.model h).subagent_chat : string option)];
  [%expect
    {|
    (a2)
    ()
    |}]
;;

let%expect_test
    "on a phone: no card beside the chat; the ⋯ sheet opens it as a sheet from \
     the bottom, Esc closes it"
  =
  let h = H.create () in
  H.quiet h (fun () -> H.act h (Set_narrow true));
  two_agents h;
  H.elements h ~selector:".session-card-anchor";
  H.elements h ~selector:".main";
  H.quiet h (fun () -> H.act h Toggle_status_tray);
  H.click h ~selector:".session-card-row";
  H.text h ~selector:".session-card";
  H.key h "Escape" ~target:Page;
  H.elements h ~selector:".session-card";
  [%expect
    {|
    <main class="main">
    Toggle_status_tray
    Toggle_session_card
    Activity
    (Keep activity open) ()
    (Subagents 2)
    (Review the phone layout thinking…) (Fix the touch targets working…)
    (Session_card (Sheet false))
    |}]
;;

let%expect_test
    "the running subagents listed; those that ended folded into one row, \
     unfolded again for another session"
  =
  let h = H.create () in
  two_agents h;
  H.quiet h (fun () ->
    events h [ end_ ~call:"s1" ~agent:"a1" ~turns:2 "Done: 44px everywhere." ]);
  open_phone_sheet h;
  H.text h ~selector:".session-card";
  H.click h ~selector:"[aria-controls=session-card-history-content]";
  H.names h ~selector:".session-card-ended";
  H.quiet h (fun () ->
    events
      h
      [ end_ ~error:true ~call:"s2" ~agent:"a2" ~turns:1 "The phone died." ]);
  H.text h ~selector:".session-card";
  H.click h ~selector:".session-card-ended";
  H.text h ~selector:".session-card";
  H.click h ~selector:".session-card-ended";
  H.text h ~selector:".session-card";
  H.click h ~selector:".session-card-ended";
  H.quiet h (fun () ->
    H.event
      h
      (sprintf
         {|{"event":"state","state":%s}|}
         (H.state_json ~fields:[ "session_id", `String "s2" ] ())));
  print_s [%sexp ((H.model h).session_card : Prigh_web.Session_card.t)];
  [%expect
    {|
    Activity
    (Keep activity open) ()
    (Subagents 1)
    (Review the phone layout thinking…)
    (History 1)
    (Session_card (Fold History))
    button "1 finished"
    Activity
    (Keep activity open) ()
    (History 2)
    (1 finished · 1 failed)
    (Session_card (Fold Ended))
    Activity
    (Keep activity open) ()
    (History 2)
    (1 finished · 1 failed) (Review the phone layout failed now) (Fix the touch targets now)
    (Session_card (Fold Ended))
    Activity
    (Keep activity open) ()
    (History 2)
    (1 finished · 1 failed)
    (Session_card (Fold Ended))
    ((subagents_open true) (ended_open false) (jobs_open true)
     (ended_jobs_open false) (worktrees_open false) (history_open false)
     (failed_open false) (finished_open false) (sheet false) (pinned false))
    |}]
;;

(* The session's background jobs ([list_jobs]): j1 runs; j2 exited 0, j3
   was killed, j4 exited 2. *)
let jobs =
  {|[{"id":"j1","command":"npm run dev\n--port 3000","running":true,"exit":null,"delivered":false,"elapsed":75.0,"bytes":2048,"last_line":"ready on :3000"},
     {"id":"j2","command":"dune build","running":false,"exit":"exited 0","delivered":true,"elapsed":3.2,"bytes":0,"last_line":null},
     {"id":"j3","command":"sleep 600","running":false,"exit":"killed","delivered":true,"elapsed":0.4,"bytes":0,"last_line":null},
     {"id":"j4","command":"cat missing.txt","running":false,"exit":"exited 2","delivered":false,"elapsed":12.0,"bytes":40,"last_line":"cat: missing.txt: No such file or directory"}]|}
;;

let%expect_test
    "jobs: below the subagents, above the worktrees; the running listed, those \
     that ended folded into one row"
  =
  let h = with_worktrees () in
  two_agents h;
  H.reply h "list_worktrees" worktrees;
  H.reply h "list_jobs" jobs;
  open_phone_sheet h;
  H.text h ~selector:".session-card";
  [%expect
    {|
    Activity
    (Keep activity open) ()
    (Subagents 2)
    (Review the phone layout thinking…) (Fix the touch targets working…)
    (Jobs 1)
    (npm run dev j1 ready on :3000 running 1m 15s) (Kill j1 (/jobs kill j1))
    (History 3)
    (Worktrees 2)
    |}];
  (* Its elapsed time goes on with the clock. *)
  H.quiet h (fun () ->
    H.act h (Tick (Time_ns.add H.now (Time_ns.Span.of_sec 10.))));
  H.texts h ~selector:".session-card-job" |> List.iter ~f:print_endline;
  [%expect {| npm run dev j1 ready on :3000 running 1m 25s |}];
  (* Unfolded, the latest first: how each ended, and for how long it ran
     (not under a second); a failure in the destructive colour. *)
  H.click h ~selector:"[aria-controls=session-card-history-content]";
  H.click h ~selector:".session-card-jobs-ended";
  H.texts h ~selector:".session-card-job" |> List.iter ~f:print_endline;
  H.elements h ~selector:".session-card-job .text-destructive";
  [%expect
    {|
    (Session_card (Fold History))
    (Session_card (Fold Ended_jobs))
    npm run dev j1 ready on :3000 running 1m 25s
    cat missing.txt j4 cat: missing.txt: No such file or directory exit 2 12s
    sleep 600 j3 killed
    dune build j2 done 3s
    <span class="ml-auto shrink-0 tabular-nums text-destructive">
    |}];
  H.names h ~selector:".session-card-job";
  [%expect
    {|
    div "npm run dev j1 ready on :3000 running 1m 25s" -- npm run dev
    --port 3000
    ready on :3000
    div "cat missing.txt j4 cat: missing.txt: No such file or directory exit 2 12s" -- cat missing.txt
    cat: missing.txt: No such file or directory
    div "sleep 600 j3 killed" -- sleep 600
    div "dune build j2 done 3s" -- dune build
    |}];
  (* Folding the section away. *)
  H.click h ~selector:"[aria-controls=session-card-jobs-content]";
  H.text h ~selector:".session-card";
  [%expect
    {|
    (Session_card (Fold Jobs))
    Activity
    (Keep activity open) ()
    (Subagents 2)
    (Review the phone layout thinking…) (Fix the touch targets working…)
    (Jobs 1)
    (History 3)
    (1 finished · 1 killed · 1 failed)
    (cat missing.txt j4 cat: missing.txt: No such file or directory exit 2 12s)
    (sleep 600 j3 killed)
    (dune build j2 done 3s)
    (Worktrees 2)
    |}]
;;

let%expect_test "a running job's button kills it: acknowledged at once" =
  let h = H.create () in
  H.reply h "list_jobs" jobs;
  open_phone_sheet h;
  H.names h ~selector:".session-card-kill";
  H.click h ~selector:".session-card-kill";
  H.names h ~selector:".session-card-kill";
  H.elements h ~selector:".session-card-kill[disabled]";
  (* It is killed: the next poll of the jobs has it among those that ended. *)
  H.act h (Clock (Time_ns.add H.now (Time_ns.Span.of_sec 3.)));
  H.reply
    h
    "list_jobs"
    {|[{"id":"j1","command":"npm run dev","running":false,"exit":"killed","delivered":false,"elapsed":80.0,"bytes":2048,"last_line":"ready on :3000"}]|};
  H.text h ~selector:".session-card";
  [%expect
    {|
    button "Kill j1" -- Kill j1 (/jobs kill j1)
    (Kill_job j1)
    (Rpc (method_ kill_job) (params ((job_id j1))) (tag Show_error))
    button "Kill j1" -- Killing j1…
    <button class="[&_svg:not([class*='size-'])]:size-3 [&_svg]:pointer-events-none [&_svg]:shrink-0 active:not-aria-[haspopup]:translate-y-px aria-expanded:bg-muted aria-expanded:text-foreground aria-invalid:border-destructive aria-invalid:ring-3 aria-invalid:ring-destructive/20 bg-clip-padding border border-transparent dark:aria-invalid:border-destructive/50 dark:aria-invalid:ring-destructive/40 dark:hover:bg-muted/50 disabled:opacity-50 disabled:pointer-events-none focus-visible:border-ring focus-visible:ring-3 focus-visible:ring-ring/50 font-medium group/button hover:bg-muted hover:text-destructive in-data-[slot=button-group]:rounded-lg inline-flex items-center justify-center narrow:size-11 outline-none rounded-[min(var(--radius-md),10px)] rounded-lg select-none session-card-kill shrink-0 size-6 text-muted-foreground text-sm transition-all whitespace-nowrap">
    (Rpc (method_ list_jobs) (params ()) (tag Jobs))
    Activity
    (Keep activity open) ()
    (History 1)
    |}]
;;

let%expect_test
    "jobs are the session's: not in a subagent's chat; the ended ones fold \
     again for another session"
  =
  let h = H.create () in
  two_agents h;
  H.reply h "list_jobs" jobs;
  open_phone_sheet h;
  H.quiet h (fun () ->
    H.click h ~selector:"[aria-controls=session-card-history-content]";
    H.click h ~selector:".session-card-jobs-ended");
  H.quiet h (fun () -> H.act h (Open_subagent_chat "a1"));
  H.elements h ~selector:".session-card-job";
  H.text h ~selector:".session-card";
  H.quiet h (fun () -> H.act h Subagent_back);
  H.elements h ~selector:".session-card-job";
  H.quiet h (fun () ->
    H.event
      h
      (sprintf
         {|{"event":"state","state":%s}|}
         (H.state_json ~fields:[ "session_id", `String "s2" ] ())));
  print_s [%sexp ((H.model h).session_card : Prigh_web.Session_card.t)];
  [%expect
    {|
    (Session_card (Fold History))
    (Session_card (Fold Ended_jobs))
    ((subagents_open true) (ended_open false) (jobs_open true)
     (ended_jobs_open false) (worktrees_open false) (history_open false)
     (failed_open false) (finished_open false) (sheet false) (pinned false))
    |}]
;;

let detail ~running =
  sprintf
    {|{"job":{"id":"j1","command":"npm run dev","running":%b,"exit":%s,"delivered":false,"elapsed":75.0,"bytes":2048,"last_line":"ready"},"agent_id":null,"tail":"ready\nwarning","merged":true,"truncated":true}|}
    running
    (if running then "null" else {|"exited 2"|})
;;

let%expect_test "phone job inspector: refresh until exit, ignore closed replies"
  =
  let h = H.create () in
  H.quiet h (fun () ->
    H.reply h "list_jobs" jobs;
    H.act h (Set_narrow true);
    H.act h Toggle_session_card);
  H.click h ~selector:".session-card-job button";
  H.reply h "job_detail" (detail ~running:true);
  H.text h ~selector:".job-progress";
  H.text h ~selector:".job-streams";
  H.text h ~selector:"#job-tail";
  [%expect
    {|
    (Inspect_job j1)
    (Focus dialog)
    (Rpc (method_ job_detail) (params ((id j1))) (tag (Job_detail 1)))
    Running 1m 15s 2048 bytes
    stdout + stderr (last lines only)
    ready
    warning
    |}];
  let tick seconds =
    H.quiet h (fun () ->
      H.act h (Clock (Time_ns.add H.now (Time_ns.Span.of_sec seconds))))
  in
  tick 3.;
  H.reply h "job_detail" (detail ~running:false);
  H.text h ~selector:".job-progress";
  tick 6.;
  printf "%d\n" (H.model h).job_seq;
  [%expect
    {|
    Finished: exited 2 1m 15s 2048 bytes
    2
    |}];
  H.quiet h (fun () ->
    H.act h Close_dialog;
    H.act h (Inspect_job "j1");
    H.act h Close_dialog;
    H.act h (Inspect_job "j1");
    H.act h (Reply (Job_detail 3, Ok (Jsonaf.of_string (detail ~running:true)))));
  H.text h ~selector:".job-inspector .modal-body";
  [%expect {| Loading output… |}]
;;

let%expect_test
    "Quick look links directly to output and stop is in the inspector"
  =
  let h = H.create () in
  two_agents h;
  H.reply h "list_jobs" jobs;
  H.names h ~selector:"#quick-look-trigger";
  open_activity h;
  H.text h ~selector:".quick-popover";
  H.click h ~selector:".session-card-job";
  H.elements h ~selector:".quick-popover";
  H.reply h "job_detail" (detail ~running:true);
  H.text h ~selector:"#job-tail";
  H.click h ~selector:".job-stop";
  H.text h ~selector:".job-stop[disabled]";
  H.quiet h (fun () -> H.act h Close_dialog);
  H.text h ~selector:".quick-popover .quick-history";
  [%expect
    {|
    button "Session activity: 2 agents \194\183 1 job"
    (Session_card (Sheet true))
    Running now (Keep activity open) ()
    (Subagents)
    (Review the phone layout 0s) (Fix the touch targets 0s)
    (Jobs)
    (npm run dev 1m 15s)
    (History)
    (Inspect_job j1)
    (Focus dialog)
    (Rpc (method_ job_detail) (params ((id j1))) (tag (Job_detail 1)))
    ready
    warning
    (Kill_job j1)
    (Rpc (method_ kill_job) (params ((job_id j1))) (tag Show_error))
    (Stopping…)
    (History)
    |}]
;;

let%expect_test "subagent job list and inspection use the active owner" =
  let h = H.create () in
  two_agents h;
  H.quiet h (fun () ->
    H.act h (Open_subagent_chat "a1");
    H.act h (Clock H.now);
    H.act h (Reply (Agent_jobs 1, Ok (Jsonaf.of_string jobs))));
  open_activity h;
  H.click h ~selector:".session-card-job";
  H.reply h "job_detail" (detail ~running:true);
  H.elements h ~selector:".job-stop";
  [%expect
    {|
    (Session_card (Sheet true))
    (Inspect_job j1)
    (Focus dialog)
    (Rpc (method_ job_detail) (params ((id j1) (agent_id a1)))
     (tag (Job_detail 2)))
    |}]
;;

let%expect_test
    "Quick look hides failures until requested and retry preserves the draft"
  =
  let h = H.create () in
  two_agents h;
  H.quiet h (fun () ->
    H.type_ h "keep this";
    events
      h
      [ end_ ~call:"s1" ~agent:"a1" ~turns:2 "Done."
      ; end_ ~error:true ~call:"s2" ~agent:"a2" ~turns:1 "The phone died."
      ]);
  H.text h ~selector:"#quick-look-trigger";
  H.click h ~selector:"#quick-look-trigger";
  H.text h ~selector:".quick-popover";
  H.click h ~selector:".quick-history";
  H.text h ~selector:".quick-popover";
  H.click h ~selector:".quick-failed";
  H.text h ~selector:".quick-popover";
  H.click h ~selector:".quick-look-retry";
  print_endline (H.model h).draft;
  H.quiet h (fun () ->
    H.act h (Session_card (Sheet false));
    H.act h (Session_card (Sheet true)));
  H.text h ~selector:".quick-popover";
  [%expect
    {|
    (Session activity)
    (Session_card (Sheet true))
    Session activity (Keep activity open) ()
    Nothing running
    (History)
    (Session_card (Fold History))
    () History (Keep activity open) ()
    (Failed 1) (Finished 1)
    (Session_card (Fold Failed))
    () History (Keep activity open) ()
    (Failed 1)
    (Review the phone layout failed now) (Retry)
    (Finished 1)
    (Retry_subagent a2)
    (Rpc (method_ steer_agent)
     (params ((agent_id a2) (text "Retry your last task.")))
     (tag (Notice "Retry requested")))
    keep this
    Session activity (Keep activity open) ()
    Nothing running
    (History)
    |}]
;;

let two_jobs =
  {|[{"id":"j2","command":"newer","running":true,"delivered":false,"started_at_ms":1791194399000,"elapsed":1,"bytes":0},
       {"id":"j1","command":"older","running":true,"delivered":false,"started_at_ms":1791194398000,"elapsed":2,"bytes":0}]|}
;;

let%expect_test "toolbar shows only active counts beside the pulse" =
  let session status children =
    let tree =
      Jsonaf.of_string
        (sprintf
           {|[{"id":"s1","name":"Parent","parent":null,"status":%S,"reason":""}%s]|}
           status
           children)
    in
    H.create ~state:(H.state_json ~fields:[ "session_tree", tree ] ()) ()
  in
  let show h =
    let label = List.hd_exn (H.texts h ~selector:"#quick-look-trigger") in
    printf "[%s]\n" label
  in
  let set_jobs h json =
    H.quiet h (fun () -> H.act h (Reply (Jobs, Ok (Jsonaf.of_string json))))
  in
  let h = session "Done" "" in
  show h;
  set_jobs h jobs;
  show h;
  set_jobs h two_jobs;
  show h;
  let h =
    session
      "Partially blocked"
      {|,{"id":"child","name":"Review","parent":"s1","status":"Blocked","reason":"Need input"}|}
  in
  show h;
  two_agents h;
  show h;
  set_jobs h two_jobs;
  show h;
  [%expect
    {|
    []
    [1 job]
    [2 jobs]
    []
    [2 agents]
    [2 agents · 2 jobs]
    |}]
;;

let%expect_test "children move from activity to blocked to history" =
  let state status =
    let tree =
      Jsonaf.of_string
        (sprintf
           {|[{"id":"s1","name":"Parent","parent":null,"status":"Working","reason":""},
      {"id":"child","name":"Review","parent":"s1","status":%S,"reason":%S}]|}
           status
           (if String.equal status "Blocked" then "Need input" else ""))
    in
    H.state_json ~fields:[ "session_tree", tree ] ()
  in
  let h = H.create ~state:(state "Working") () in
  open_activity h;
  let show () =
    let text selector = H.texts h ~selector |> String.concat ~sep:" " in
    printf "[%s] %s\n" (text "#quick-look-trigger") (text ".quick-popover")
  in
  show ();
  List.iter [ "Partially blocked"; "Blocked" ] ~f:(fun status ->
    H.quiet h (fun () ->
      H.act h (Reply (State, Ok (Jsonaf.of_string (state status)))));
    show ());
  let selector = "[aria-label='Move to history']" in
  H.names h ~selector;
  H.click h ~selector;
  H.fail h "subagent_finish" "Child has queued work. Try again later.";
  show ();
  H.click h ~selector;
  H.reply h "subagent_finish" "{}";
  H.quiet h (fun () -> H.reply h "get_state" (state "Done"));
  show ();
  H.quiet h (fun () ->
    H.click h ~selector:".quick-history";
    H.click h ~selector:".quick-finished");
  show ();
  [%expect
    {|
    (Session_card (Sheet true))
    [1 agent] Running now Subagents Review Working History
    [1 agent] Running now Subagents Review Partially blocked History
    [] Session activity Subagents Review Blocked Need input History
    button "Move to history"
    (Finish_subagent child)
    (Rpc (method_ subagent_finish) (params ((id child))) (tag Subagent_finished))
    [] Session activity Subagents Review Blocked Need input History
    (Finish_subagent child)
    (Rpc (method_ subagent_finish) (params ((id child))) (tag Subagent_finished))
    (Rpc (method_ get_state) (params ()) (tag State))
    (Rpc (method_ list_sessions) (params ()) (tag Sessions))
    [] Session activity Nothing running History
    (Session_card (Fold History))
    (Session_card (Fold Finished))
    [] History Finished 1 Review
    |}]
;;

let%expect_test "jobs and subagents fold independently" =
  let h = H.create () in
  H.reply h "list_jobs" two_jobs;
  open_activity h;
  let show () = H.text h ~selector:".quick-popover" in
  let toggle name =
    H.click h ~selector:("[aria-controls=session-card-" ^ name ^ "-content]");
    show ()
  in
  show ();
  toggle "jobs";
  two_agents h;
  show ();
  toggle "jobs";
  toggle "subagents";
  [%expect {|
    (Session_card (Sheet true))
    Running now (Keep activity open) ()
    (Jobs)
    (newer 1s) (older 2s)
    (History)
    (Session_card (Fold Jobs))
    Running now (Keep activity open) ()
    (Jobs)
    (History)
    Running now (Keep activity open) ()
    (Subagents)
    (Review the phone layout 0s) (Fix the touch targets 0s)
    (Jobs)
    (History)
    (Session_card (Fold Jobs))
    Running now (Keep activity open) ()
    (Subagents)
    (Review the phone layout 0s) (Fix the touch targets 0s)
    (Jobs)
    (newer 1s) (older 2s)
    (History)
    (Session_card (Fold Subagents))
    Running now (Keep activity open) ()
    (Subagents)
    (Jobs)
    (newer 1s) (older 2s)
    (History)
    |}]
;;

let%expect_test
    "activity groups live work by type and mixes history by end time"
  =
  let h = H.create () in
  two_agents h;
  H.reply h "list_jobs" two_jobs;
  open_activity h;
  H.text h ~selector:".quick-popover";
  H.quiet h (fun () ->
    H.act h (Tick H.now);
    H.event h (end_ ~call:"s1" ~agent:"a1" ~turns:1 "Done.");
    H.act
      h
      (Reply
         ( Jobs
         , Ok
             (Jsonaf.of_string
                {|[{"id":"j1","command":"last","running":false,"exit":"exited 0","delivered":true,"started_at_ms":1791194398000,"ended_at_ms":1791194401000,"elapsed":3,"bytes":0},
         {"id":"j2","command":"first","running":false,"exit":"exited 0","delivered":true,"started_at_ms":1791194399000,"ended_at_ms":1791194399500,"elapsed":0.5,"bytes":0}]|})
         ));
    H.click h ~selector:".quick-history";
    H.click h ~selector:".quick-finished");
  H.text h ~selector:".quick-popover";
  [%expect
    {|
    (Session_card (Sheet true))
    Running now (Keep activity open) ()
    (Subagents)
    (Review the phone layout 0s) (Fix the touch targets 0s)
    (Jobs)
    (newer 1s) (older 2s)
    (History)
    (Session_card (Fold History))
    (Session_card (Fold Finished))
    () History (Keep activity open) ()
    (Finished 3) (last done 3s) (Fix the touch targets now) (first done)
    |}]
;;
