open! Core
module H = Harness

(* Approval modes, plan mode, the plan, tool confirmations with rules and
   reasons, and the model's questions. *)

let run h command =
  H.type_ h command;
  H.act h Send
;;

let status h =
  H.text h ~selector:".context-card .mode-line";
  H.text h ~selector:".status-notes"
;;

let modal h = H.text h ~selector:".modal"
let toasts h = H.text h ~selector:".toast"

let state
      ?(mode = "auto")
      ?(plan_mode = false)
      ?plan
      ?(rules = [])
      ?(allowed_calls = [])
      ()
  =
  H.state_json
    ~fields:
      ([ "approval_mode", `String mode
       ; ("plan_mode", if plan_mode then `True else `False)
       ; "session_rules", `Array (List.map rules ~f:(fun r -> `String r))
       ; ( "allowed_calls"
         , `Array (List.map allowed_calls ~f:(fun c -> `String c)) )
       ]
       @ Option.value_map plan ~default:[] ~f:(fun p ->
         [ "plan", Jsonaf.of_string p ]))
    ()
;;

let plan =
  {|{"explanation":"first pass","steps":[{"step":"read the code","status":"completed"},{"step":"change it","status":"in_progress"},{"step":"test","status":"pending"}]}|}
;;

(* The mode, as the context card names it (the pending one at once). *)
let mode_line h = H.text h ~selector:".context-card .mode-line"

let%expect_test "the mode chip, Alt+M, and set_mode's reply or failure" =
  let h = H.create () in
  (* Always shown beside the model, [auto] too, saying what asks first. *)
  mode_line h;
  [%expect {| Mode Auto: never asks |}];
  (* Shown at once, waiting on the backend. *)
  H.key h "m" ~alt:true;
  mode_line h;
  [%expect
    {|
    Cycle_mode
    (Rpc (method_ set_mode)
     (params ((approval_mode auto) (plan_mode true) (chat_mode false)))
     (tag
      (Mode_set
       "Mode: plan (read-only planning, until you leave it (/plan off or Alt+M): no file edits; bash, job_input and MCP tools ask first)")))
    Mode Plan mode
    |}];
  H.reply h "set_mode" (state ~mode:"auto" ~plan_mode:true ());
  mode_line h;
  toasts h;
  [%expect
    {|
    (Expire_toast (id 0) (after_ms 6000))
    Mode Plan mode
    Mode: plan (read-only planning, until you leave it (/plan off or Alt+M): no file edits; bash, job_input and MCP tools ask first)
    |}];
  (* Option+M types a symbol on a Mac: the physical key counts. *)
  H.key h "µ" ~alt:true ~code:"KeyM";
  mode_line h;
  toasts h;
  [%expect
    {|
    Cycle_mode
    (Rpc (method_ set_mode)
     (params ((approval_mode auto) (plan_mode true) (chat_mode true)))
     (tag
      (Mode_set
       "Mode: chat (a chat without the tool host: no files, commands or project, only the web and other host-free tools, until you leave it (/chat off or Alt+M))")))
    Mode Chat: no tool host
    Mode: plan (read-only planning, until you leave it (/plan off or Alt+M): no file edits; bash, job_input and MCP tools ask first)
    |}];
  (* Not taken: said, and the backend's state shown again. *)
  H.fail h "set_mode" "no session";
  H.reply h "get_state" (state ~mode:"auto" ~plan_mode:true ());
  mode_line h;
  toasts h;
  [%expect
    {|
    (Rpc (method_ get_state) (params ()) (tag State))
    (Rpc (method_ list_worktrees) (params ())
     (tag (Worktrees (place  "s1\
                            \nbackend\
                            \n/work") (purpose (Sidebar 2)))))
    Mode Plan mode
    Mode: plan (read-only planning, until you leave it (/plan off or Alt+M): no file edits; bash, job_input and MCP tools ask first)
    Couldn't set the mode: no session (Dismiss)
    |}];
  (* The model menu's foot opens the modes: what each asks first. *)
  H.quiet h (fun () -> H.click h ~selector:".model-chip");
  H.click h ~selector:".model-access-button";
  H.text h ~selector:".model-access-menu";
  [%expect
    {|
    (Open_chip Model)
    Model_menu_access
    (Ask first Asks: edits & commands) (Auto-edit Asks: commands) (Smart Smart: a model decides) (Full access Auto: never asks) (Plan Plan mode ✓) (Chat Chat: no tool host)
    |}];
  H.click h ~selector:".model-access-item" ~nth:1;
  mode_line h;
  [%expect
    {|
    Model_menu_access
    (Set_mode ((approval Auto_edit) (plan false) (chat false)))
    (Rpc (method_ set_mode)
     (params ((approval_mode auto-edit) (plan_mode false) (chat_mode false)))
     (tag
      (Mode_set
       "Mode: auto-edit (file edits run; bash, job_input and MCP tools ask first)")))
    (Focus popover-filter)
    Mode Asks: commands
    |}];
  (* The card names the mode too. *)
  status h;
  [%expect {| Mode Asks: commands |}]
;;

let%expect_test "/mode NAME, /plan, /confirm" =
  let h = H.create ~state:(state ~mode:"ask" ()) () in
  mode_line h;
  [%expect {| Mode Asks: edits & commands |}];
  run h "/mode bogus";
  toasts h;
  print_s [%sexp ((H.model h).draft : string)];
  [%expect
    {|
    (Rpc (method_ push_pref)
     (params ((key history) (value "/mode bogus") (max 500))) (tag Ignore))
    Unknown mode “bogus”: use ask, auto-edit, smart, auto, plan, chat (/mode picks one). (Dismiss)
    "/mode bogus"
    |}];
  run h "/mode auto";
  mode_line h;
  [%expect
    {|
    (Rpc (method_ push_pref)
     (params ((key history) (value "/mode auto") (max 500))) (tag Ignore))
    (Rpc (method_ set_mode)
     (params ((approval_mode auto) (plan_mode false) (chat_mode false)))
     (tag (Mode_set "Mode: auto (tools run without asking)")))
    Mode Auto: never asks
    |}];
  (* /plan toggles, keeping the approval mode to go back to. *)
  run h "/plan";
  mode_line h;
  run h "/plan";
  mode_line h;
  run h "/plan on";
  run h "/plan off";
  run h "/plan maybe";
  toasts h;
  [%expect
    {|
    (Rpc (method_ push_pref) (params ((key history) (value /plan) (max 500)))
     (tag Ignore))
    (Rpc (method_ set_mode)
     (params ((approval_mode auto) (plan_mode true) (chat_mode false)))
     (tag
      (Mode_set
       "Mode: plan (read-only planning, until you leave it (/plan off or Alt+M): no file edits; bash, job_input and MCP tools ask first)")))
    Mode Plan mode
    (Rpc (method_ push_pref) (params ((key history) (value /plan) (max 500)))
     (tag Ignore))
    (Rpc (method_ set_mode)
     (params ((approval_mode auto) (plan_mode false) (chat_mode false)))
     (tag (Mode_set "Mode: auto (tools run without asking)")))
    Mode Auto: never asks
    (Rpc (method_ push_pref)
     (params ((key history) (value "/plan on") (max 500))) (tag Ignore))
    (Rpc (method_ set_mode)
     (params ((approval_mode auto) (plan_mode true) (chat_mode false)))
     (tag
      (Mode_set
       "Mode: plan (read-only planning, until you leave it (/plan off or Alt+M): no file edits; bash, job_input and MCP tools ask first)")))
    (Rpc (method_ push_pref)
     (params ((key history) (value "/plan off") (max 500))) (tag Ignore))
    (Rpc (method_ set_mode)
     (params ((approval_mode auto) (plan_mode false) (chat_mode false)))
     (tag (Mode_set "Mode: auto (tools run without asking)")))
    (Rpc (method_ push_pref)
     (params ((key history) (value "/plan maybe") (max 500))) (tag Ignore))
    Unknown argument “maybe”: use /plan on, /plan off, or /plan to toggle. (Dismiss)
    |}];
  (* /confirm sets the default for new sessions, which is this one's too. *)
  run h "/confirm on";
  mode_line h;
  [%expect
    {|
    (Rpc (method_ push_pref)
     (params ((key history) (value "/confirm on") (max 500))) (tag Ignore))
    (Rpc (method_ set_config)
     (params ((config ((approval_mode ask) (default_chat_mode false)))))
     (tag
      (Config_saved
       "Mode ask, also for new sessions: bash, job_input, edits and MCP tools ask first")))
    Mode Auto: never asks
    |}];
  (* The arguments complete. *)
  H.type_ h "/mode ";
  H.text h ~selector:".popup";
  H.type_ h "/plan ";
  H.text h ~selector:".popup";
  [%expect
    {|
    Modes ↑↓ Tab Enter Esc   Ctrl+Enter as typed
    ask bash, job_input, edits and MCP tools ask first
    auto-edit file edits run; bash, job_input and MCP tools ask first
    smart edits in the project run; the approval model lets other calls run or asks you, saying why (/approval-model)
    auto tools run without asking
    plan read-only planning, until you leave it (/plan off or Alt+M): no file edits; bash, job_input and MCP tools ask first
    chat a chat without the tool host: no files, commands or project, only the web and other host-free tools, until you leave it (/chat off or Alt+M)
    Plan mode ↑↓ Tab Enter Esc   Ctrl+Enter as typed
    on read-only planning until you turn it off
    off leave plan mode
    |}]
;;

let%expect_test "the plan: its chip in the chrome, /todos" =
  let h = H.create () in
  run h "/todos";
  toasts h;
  [%expect
    {|
    (Rpc (method_ push_pref) (params ((key history) (value /todos) (max 500)))
     (tag Ignore))
    (Expire_toast (id 0) (after_ms 4220))
    No plan: the model has not made one (it makes one with update_plan).
    |}];
  H.event h (sprintf {|{"event":"state","state":%s}|} (state ~plan ()));
  (* The plan's chip is a note at the chrome's right (in the ⋯ menu on a
     phone). *)
  H.elements h ~selector:".status-notes .plan";
  [%expect
    {| <button class="[&>svg]:pointer-events-none [&>svg]:size-3! [a]:hover:bg-muted [a]:hover:text-muted-foreground aria-invalid:border-destructive aria-invalid:ring-destructive/20 border border-border cursor-pointer dark:aria-invalid:ring-destructive/40 focus-visible:border-ring focus-visible:ring-[3px] focus-visible:ring-ring/50 font-medium gap-1 group/badge h-5 has-data-[icon=inline-end]:pr-1.5 has-data-[icon=inline-start]:pl-1.5 hover:bg-muted hover:text-foreground inline-flex items-center justify-start link loon max-w-[36ch] mode narrow:h-11 narrow:max-w-full narrow:text-sm overflow-hidden plan px-2 py-0.5 rounded-4xl shrink-0 status-item text-muted-foreground text-xs transition-all w-fit whitespace-nowrap"> |}];
  H.quiet h (fun () -> H.act h Toggle_sidebar);
  status h;
  [%expect
    {|
    Mode Auto: never asks
    (Plan: change it)
    |}];
  H.click h ~selector:".status-notes .plan";
  modal h;
  [%expect
    {|
    (Run /todos)
    (Focus dialog)
    Plan 1/3
    (Close (Esc))
    first pass
    ✓ read the code
    ▸ change it
    ○ test
    (Done)
    |}];
  (* Done: no chip, the plan is still there. *)
  H.act h Close_dialog;
  H.event
    h
    (sprintf
       {|{"event":"state","state":%s}|}
       (state
          ~plan:
            {|{"steps":[{"step":"read the code","status":"completed"},{"step":"test","status":"completed"}]}|}
          ()));
  status h;
  run h "/todos";
  modal h;
  [%expect
    {|
    (Focus editor)
    Mode Auto: never asks
    (Rpc (method_ push_pref) (params ((key history) (value /todos) (max 500)))
     (tag Ignore))
    (Focus dialog)
    Plan 2/2
    (Close (Esc))
    ✓ read the code
    ✓ test
    (Done)
    |}]
;;

(* A long step: [Plan:], then the step from its start (cut at its end by
   [truncate], with an ellipsis), then the count; the whole plan in its
   title. *)
let%expect_test "the plan's chip: Plan:, the step's start, the count" =
  let h = H.create () in
  H.event
    h
    (sprintf
       {|{"event":"state","state":%s}|}
       (state
          ~plan:
            {|{"steps":[{"step":"Move the store behind the interface, no behaviour change","status":"in_progress"},{"step":"test","status":"in_progress"},{"step":"ship","status":"pending"}]}|}
          ()));
  H.show h ~selector:".status-notes .plan";
  H.names h ~selector:".status-notes .plan";
  [%expect
    {|
    <button type="button"
            title="Plan 0/3 (/todos)
    ▸ Move the store behind the interface, no behaviour change
    ▸ test
    ○ ship"
            class="[&>svg]:pointer-events-none [&>svg]:size-3! [a]:hover:bg-muted [a]:hover:text-muted-foreground aria-invalid:border-destructive aria-invalid:ring-destructive/20 border border-border cursor-pointer dark:aria-invalid:ring-destructive/40 focus-visible:border-ring focus-visible:ring-[3px] focus-visible:ring-ring/50 font-medium gap-1 group/badge h-5 has-data-[icon=inline-end]:pr-1.5 has-data-[icon=inline-start]:pl-1.5 hover:bg-muted hover:text-foreground inline-flex items-center justify-start link loon max-w-[36ch] mode narrow:h-11 narrow:max-w-full narrow:text-sm overflow-hidden plan px-2 py-0.5 rounded-4xl shrink-0 status-item text-muted-foreground text-xs transition-all w-fit whitespace-nowrap"
            @on_click>
      <span class="min-w-0 plan-text truncate">
        <span class="font-semibold plan-label"> Plan: </span>
         Move the store behind the interface, no behaviour change (+1 running)
      </span>
    </button>
    button "Plan: Move the store behind the interface, no behaviour change (+1 running)" -- Plan 0/3 (/todos)
    ▸ Move the store behind the interface, no behaviour change
    ▸ test
    ○ ship
    |}]
;;

let%expect_test "/permissions" =
  let h =
    H.create
      ~state:
        (state
           ~mode:"auto-edit"
           ~rules:[ "bash(make:*)" ]
           ~allowed_calls:
             [ {|bash {"command":"git push"} on laptop in /work (by you)|} ]
           ())
      ()
  in
  run h "/permissions";
  modal h;
  H.act h Close_dialog;
  H.act
    h
    (Reply
       ( Config
       , Ok
           (Jsonaf.of_string
              {|{"scoped_models":[],"approval_mode":"ask","permissions":{"allow":["bash(git status:*)"],"ask":[],"deny":["bash(rm:*)","write(/etc/**)"]}}|})
       ));
  H.event
    h
    (sprintf {|{"event":"state","state":%s}|} (state ~plan_mode:true ()));
  run h "/permissions";
  modal h;
  [%expect
    {|
    (Rpc (method_ push_pref)
     (params ((key history) (value /permissions) (max 500))) (tag Ignore))
    (Focus dialog)
    Permissions
    (Close (Esc))
    Mode: auto-edit (file edits run; bash, job_input and MCP tools ask first)
    Allowed this session: bash(make:*)
    Exact calls allowed this session: smart mode does not judge them again until you forget them. Forgetting one you let run on another host takes that host back: its calls ask again. Forget all takes back every other host until you name it again.
    bash {"command":"git push"} on laptop in /work (by you) (Forget)
    Rules are permissions in ~/.prigh/config.json, e.g. {"allow": ["bash(git status:*)"], "deny": ["bash(rm:*)"]}.
    /mode or Alt+M switches the mode.
    (Forget all) (Done)
    (Focus editor)
    (Rpc (method_ push_pref)
     (params ((key history) (value /permissions) (max 500))) (tag Ignore))
    (Focus dialog)
    Permissions
    (Close (Esc))
    Mode: plan (read-only planning, until you leave it (/plan off or Alt+M): no file edits; bash, job_input and MCP tools ask first)
    Allowed this session: nothing yet (a confirmation's "always" adds to it)
    allow (config): bash(git status:*)
    deny (config): bash(rm:*), write(/etc/**)
    Rules are permissions in ~/.prigh/config.json, e.g. {"allow": ["bash(git status:*)"], "deny": ["bash(rm:*)"]}.
    /mode or Alt+M switches the mode.
    (Done)
    |}]
;;

let%expect_test "/permissions: forget a remembered call, or all of them" =
  let make =
    {|bash {"command":"make"} on laptop in /work (by deepseek/deepseek-flash)|}
  in
  let push = {|bash {"command":"git push"} on laptop in /work (by you)|} in
  let h =
    H.create ~state:(state ~mode:"smart" ~allowed_calls:[ push; make ] ()) ()
  in
  run h "/permissions";
  H.names h ~selector:".modal button";
  H.click h ~selector:".allowed-call .forget" ~nth:1;
  print_endline "--- the backend's state follows";
  H.event
    h
    (sprintf
       {|{"event":"state","state":%s}|}
       (state ~mode:"smart" ~allowed_calls:[ push ] ()));
  H.reply h "forget_allowed_call" "{}";
  modal h;
  toasts h;
  H.click h ~selector:".modal .forget-all";
  H.event h (sprintf {|{"event":"state","state":%s}|} (state ~mode:"smart" ()));
  modal h;
  [%expect
    {|
    (Rpc (method_ push_pref)
     (params ((key history) (value /permissions) (max 500))) (tag Ignore))
    (Focus dialog)
    button "Close" -- Close (Esc)
    button "Forget bash {\"command\":\"git push\"} on laptop in /work (by you)" -- Forget it: smart mode judges it again
    button "Forget bash {\"command\":\"make\"} on laptop in /work (by deepseek/deepseek-flash)" -- Forget it: smart mode judges it again
    button "Forget all" -- Smart mode judges every one of these calls again, and other hosts ask until you name them
    button "Done"
    (Forget_allowed_call
     ("bash {\"command\":\"make\"} on laptop in /work (by deepseek/deepseek-flash)"))
    (Rpc (method_ forget_allowed_call)
     (params
      ((call
        "bash {\"command\":\"make\"} on laptop in /work (by deepseek/deepseek-flash)")))
     (tag (Notice "Forgot the remembered call: smart mode judges it again")))
    --- the backend's state follows
    (Expire_toast (id 0) (after_ms 3660))
    Permissions
    (Close (Esc))
    Mode: smart (edits in the project run; the approval model lets other calls run or asks you, saying why (/approval-model))
    Allowed this session: nothing yet (a confirmation's "always" adds to it)
    Exact calls allowed this session: smart mode does not judge them again until you forget them. Forgetting one you let run on another host takes that host back: its calls ask again. Forget all takes back every other host until you name it again.
    bash {"command":"git push"} on laptop in /work (by you) (Forget)
    Rules are permissions in ~/.prigh/config.json, e.g. {"allow": ["bash(git status:*)"], "deny": ["bash(rm:*)"]}.
    /mode or Alt+M switches the mode.
    (Forget all) (Done)
    Forgot the remembered call: smart mode judges it again
    (Forget_allowed_call ())
    (Rpc (method_ forget_allowed_call) (params ((all true)))
     (tag
      (Notice
       "Forgot the remembered call: smart mode judges it again, and other hosts ask until you name them")))
    Permissions
    (Close (Esc))
    Mode: smart (edits in the project run; the approval model lets other calls run or asks you, saying why (/approval-model))
    Allowed this session: nothing yet (a confirmation's "always" adds to it)
    Rules are permissions in ~/.prigh/config.json, e.g. {"allow": ["bash(git status:*)"], "deny": ["bash(rm:*)"]}.
    /mode or Alt+M switches the mode.
    (Done)
    |}]
;;

let confirm ?agent ?(rules = []) ?(name = "bash") id summary =
  sprintf
    {|{"event":"tool_confirm","call_id":"%s","agent_id":%s,"name":"%s","summary":%s,"rules":[%s]}|}
    id
    (Option.value_map agent ~default:"null" ~f:(sprintf "%S"))
    name
    (Jsonaf.to_string (`String summary))
    (String.concat ~sep:"," (List.map rules ~f:(sprintf "%S")))
;;

let computer_consent ?agent id =
  sprintf
    {|{"event":"tool_confirm","call_id":"%s","agent_id":%s,"name":"computer","summary":"first: click (10, 20)","rules":[],"kind":"computer_use","host":"laptop"}|}
    id
    (Option.value_map agent ~default:"null" ~f:(sprintf "%S"))
;;

let%expect_test
    "computer use: its own dialog, no always; Enter allows, Esc denies"
  =
  let h = H.create () in
  H.event h (computer_consent "c1");
  modal h;
  [%expect
    {|
    (Focus confirm)
    Computer use
    (Close (Esc))
    Let prigh control laptop's screen, mouse and keyboard?
    first: click (10, 20). Until you move the mouse or press a key there, press Stop, or the agent finishes: then it asks again.
    (y Allow) (n Deny) (r Deny, saying why)
    |}];
  H.names h ~selector:".computer-consent button";
  [%expect
    {|
    button "Close" -- Close (Esc)
    button "Allow" -- y or Enter
    button "Deny" -- n or Esc
    button "Deny, saying why" -- r
    |}];
  H.key h "Enter";
  toasts h;
  [%expect
    {|
    (Answer_confirm (call_id c1) (agent_id ()) (answer Allow))
    (Rpc (method_ tool_confirm_respond) (params ((call_id c1) (allow true)))
     (tag Answer))
    (Focus editor)
    (Expire_toast (id 0) (after_ms 2700))
    Allowed computer use on laptop
    |}];
  H.event h {|{"event":"tool_confirm_done","call_id":"c1","agent_id":null}|};
  H.event h (computer_consent ~agent:"a1" "s1");
  modal h;
  [%expect
    {|
    (Focus confirm)
    Computer use
    (Close (Esc))
    [a1] Let prigh control laptop's screen, mouse and keyboard?
    first: click (10, 20). Until you move the mouse or press a key there, press Stop, or the agent finishes: then it asks again.
    (y Allow) (n Deny) (r Deny, saying why)
    |}];
  H.key h "Escape";
  toasts h;
  [%expect
    {|
    (Answer_confirm (call_id s1) (agent_id (a1)) (answer Deny))
    (Rpc (method_ tool_confirm_respond)
     (params ((call_id s1) (allow false) (agent_id a1))) (tag Answer))
    (Focus editor)
    (Expire_toast (id 1) (after_ms 2660))
    Allowed computer use on laptop
    Denied computer use on laptop
    |}];
  H.event h {|{"event":"tool_confirm_done","call_id":"s1","agent_id":"a1"}|};
  modal h;
  [%expect {| |}]
;;

let%expect_test "a confirmation: allow once, always, deny, deny with a reason" =
  let h = H.create () in
  H.event h (confirm ~rules:[ "bash(make:*)" ] "c1" "make test");
  H.event h (confirm "c2" "rm -rf build");
  H.event
    h
    (confirm ~agent:"a1" ~name:"write" ~rules:[ "edit" ] "c3" "notes.md");
  modal h;
  [%expect
    {|
    (Focus confirm)
    Confirm
    (Close (Esc))
    Run bash: make test?
    (y Allow once) (a Always allow bash(make:*) this session) (n Deny) (r Deny, saying why)
    2 more waiting
    |}];
  H.show h ~selector:".confirm-answers";
  [%expect
    {|
    <div class="confirm-answers flex flex-col gap-1.5">
      <button type="button"
              title="y or Enter"
              aria-label="Allow once"
              aria-keyshortcuts="y"
              class="[&_svg:not([class*='size-'])]:size-4 [&_svg]:pointer-events-none [&_svg]:shrink-0 active:not-aria-[haspopup]:translate-y-px allow aria-invalid:border-destructive aria-invalid:ring-3 aria-invalid:ring-destructive/20 bg-clip-padding bg-primary border border-transparent break-words confirm-answer dark:aria-invalid:border-destructive/50 dark:aria-invalid:ring-destructive/40 disabled:opacity-50 disabled:pointer-events-none focus-visible:border-ring focus-visible:ring-3 focus-visible:ring-ring/50 font-medium gap-2.5 group/button h-auto has-data-[icon=inline-end]:pr-2 has-data-[icon=inline-start]:pl-2 hover:bg-primary/80 inline-flex items-center justify-start min-h-8 narrow:min-h-11 narrow:text-[15px] outline-none px-2.5 py-1.5 rounded-lg select-none shrink-0 text-left text-primary-foreground text-sm transition-all whitespace-normal"
              @on_click>
        <kbd data-slot="kbd"
             class="[&_svg:not([class*='size-'])]:size-3 bg-muted dark:in-data-[slot=tooltip-content]:bg-background/10 font-medium font-sans gap-1 h-5 in-[.allow]:bg-primary-foreground/20 in-[.allow]:text-primary-foreground in-data-[slot=tooltip-content]:bg-background/20 in-data-[slot=tooltip-content]:text-background inline-flex items-center justify-center min-w-5 pointer-events-none px-1 rounded-sm select-none shrink-0 text-muted-foreground text-xs w-fit"> y </kbd>
        Allow once
      </button>
      <button type="button"
              title="a"
              aria-label="Always allow bash(make:*) this session"
              aria-keyshortcuts="a"
              class="[&_svg:not([class*='size-'])]:size-4 [&_svg]:pointer-events-none [&_svg]:shrink-0 active:not-aria-[haspopup]:translate-y-px always aria-expanded:bg-muted aria-expanded:text-foreground aria-invalid:border-destructive aria-invalid:ring-3 aria-invalid:ring-destructive/20 bg-background bg-clip-padding border border-primary/40 break-words confirm-answer dark:aria-invalid:border-destructive/50 dark:aria-invalid:ring-destructive/40 dark:bg-input/30 dark:border-input dark:hover:bg-input/50 disabled:opacity-50 disabled:pointer-events-none focus-visible:border-ring focus-visible:ring-3 focus-visible:ring-ring/50 font-medium gap-2.5 group/button h-auto has-data-[icon=inline-end]:pr-2 has-data-[icon=inline-start]:pl-2 hover:bg-muted hover:text-foreground inline-flex items-center justify-start min-h-8 narrow:min-h-11 narrow:text-[15px] outline-none px-2.5 py-1.5 rounded-lg select-none shrink-0 text-left text-sm transition-all whitespace-normal"
              @on_click>
        <kbd data-slot="kbd"
             class="[&_svg:not([class*='size-'])]:size-3 bg-muted dark:in-data-[slot=tooltip-content]:bg-background/10 font-medium font-sans gap-1 h-5 in-[.allow]:bg-primary-foreground/20 in-[.allow]:text-primary-foreground in-data-[slot=tooltip-content]:bg-background/20 in-data-[slot=tooltip-content]:text-background inline-flex items-center justify-center min-w-5 pointer-events-none px-1 rounded-sm select-none shrink-0 text-muted-foreground text-xs w-fit"> a </kbd>
        Always allow bash(make:*) this session
      </button>
      <button type="button"
              title="n or Esc"
              aria-label="Deny"
              aria-keyshortcuts="n"
              class="[&_svg:not([class*='size-'])]:size-4 [&_svg]:pointer-events-none [&_svg]:shrink-0 active:not-aria-[haspopup]:translate-y-px aria-expanded:bg-muted aria-expanded:text-foreground aria-invalid:border-destructive aria-invalid:ring-3 aria-invalid:ring-destructive/20 bg-background bg-clip-padding border border-border break-words confirm-answer dark:aria-invalid:border-destructive/50 dark:aria-invalid:ring-destructive/40 dark:bg-input/30 dark:border-input dark:hover:bg-input/50 deny disabled:opacity-50 disabled:pointer-events-none focus-visible:border-ring focus-visible:ring-3 focus-visible:ring-ring/50 font-medium gap-2.5 group/button h-auto has-data-[icon=inline-end]:pr-2 has-data-[icon=inline-start]:pl-2 hover:bg-muted hover:text-foreground inline-flex items-center justify-start min-h-8 narrow:min-h-11 narrow:text-[15px] outline-none px-2.5 py-1.5 rounded-lg select-none shrink-0 text-left text-sm transition-all whitespace-normal"
              @on_click>
        <kbd data-slot="kbd"
             class="[&_svg:not([class*='size-'])]:size-3 bg-muted dark:in-data-[slot=tooltip-content]:bg-background/10 font-medium font-sans gap-1 h-5 in-[.allow]:bg-primary-foreground/20 in-[.allow]:text-primary-foreground in-data-[slot=tooltip-content]:bg-background/20 in-data-[slot=tooltip-content]:text-background inline-flex items-center justify-center min-w-5 pointer-events-none px-1 rounded-sm select-none shrink-0 text-muted-foreground text-xs w-fit"> n </kbd>
        Deny
      </button>
      <button type="button"
              title="r"
              aria-label="Deny, saying why"
              aria-keyshortcuts="r"
              class="[&_svg:not([class*='size-'])]:size-4 [&_svg]:pointer-events-none [&_svg]:shrink-0 active:not-aria-[haspopup]:translate-y-px aria-expanded:bg-muted aria-expanded:text-foreground aria-invalid:border-destructive aria-invalid:ring-3 aria-invalid:ring-destructive/20 bg-background bg-clip-padding border border-border break-words confirm-answer dark:aria-invalid:border-destructive/50 dark:aria-invalid:ring-destructive/40 dark:bg-input/30 dark:border-input dark:hover:bg-input/50 disabled:opacity-50 disabled:pointer-events-none focus-visible:border-ring focus-visible:ring-3 focus-visible:ring-ring/50 font-medium gap-2.5 group/button h-auto has-data-[icon=inline-end]:pr-2 has-data-[icon=inline-start]:pl-2 hover:bg-muted hover:text-foreground inline-flex items-center justify-start min-h-8 narrow:min-h-11 narrow:text-[15px] outline-none px-2.5 py-1.5 reason rounded-lg select-none shrink-0 text-left text-sm transition-all whitespace-normal"
              @on_click>
        <kbd data-slot="kbd"
             class="[&_svg:not([class*='size-'])]:size-3 bg-muted dark:in-data-[slot=tooltip-content]:bg-background/10 font-medium font-sans gap-1 h-5 in-[.allow]:bg-primary-foreground/20 in-[.allow]:text-primary-foreground in-data-[slot=tooltip-content]:bg-background/20 in-data-[slot=tooltip-content]:text-background inline-flex items-center justify-center min-w-5 pointer-events-none px-1 rounded-sm select-none shrink-0 text-muted-foreground text-xs w-fit"> r </kbd>
        Deny, saying why
      </button>
    </div>
    |}];
  (* Always: the rules for the rest of the session. *)
  H.key h "a";
  toasts h;
  modal h;
  [%expect
    {|
    (Answer_confirm (call_id c1) (agent_id ()) (answer Always))
    (Rpc (method_ tool_confirm_respond)
     (params ((call_id c1) (allow true) (always true))) (tag Answer))
    (Focus confirm)
    (Expire_toast (id 0) (after_ms 2860))
    Allowed bash; always: bash(make:*)
    Confirm
    (Close (Esc))
    Run bash: rm -rf build?
    (y Allow once) (n Deny) (r Deny, saying why)
    1 more waiting
    |}];
  (* No rules, no always. *)
  H.key h "a";
  H.key h "r";
  modal h;
  [%expect
    {|
    (browser default)
    (Answer_confirm (call_id c2) (agent_id ()) (answer Deny_with_reason))
    (Focus confirm-reason)
    Confirm
    (Close (Esc))
    Run bash: rm -rf build?
    Why not? (the model sees it)
    []
    1 more waiting (Back) (Deny)
    |}];
  H.input h ~selector:"#confirm-reason" "it deletes the cache";
  (* Esc goes back to the answers, nothing sent; the reason starts afresh. *)
  H.key h "Escape" ~target:Field;
  modal h;
  [%expect
    {|
    (Confirm_reason_input "it deletes the cache")
    Cancel_confirm_reason
    (Focus confirm)
    Confirm
    (Close (Esc))
    Run bash: rm -rf build?
    (y Allow once) (n Deny) (r Deny, saying why)
    1 more waiting
    |}];
  H.click h ~selector:".confirm-answer.reason";
  H.input h ~selector:"#confirm-reason" "it deletes the cache";
  H.key h "Enter" ~target:Field;
  toasts h;
  modal h;
  [%expect
    {|
    (Answer_confirm (call_id c2) (agent_id ()) (answer Deny_with_reason))
    (Focus confirm-reason)
    (Confirm_reason_input "it deletes the cache")
    Send_confirm_reason
    (Rpc (method_ tool_confirm_respond)
     (params ((call_id c2) (allow false) (reason "it deletes the cache")))
     (tag Answer))
    (Focus confirm)
    (Expire_toast (id 1) (after_ms 2500))
    Allowed bash; always: bash(make:*)
    Denied bash
    Confirm
    (Close (Esc))
    [a1] Write notes.md?
    (y Allow once) (a Always allow edit this session) (n Deny) (r Deny, saying why)
    |}];
  (* A subagent's: its id is sent back. *)
  H.click h ~selector:".confirm-answer.allow";
  modal h;
  [%expect
    {|
    (Answer_confirm (call_id c3) (agent_id (a1)) (answer Allow))
    (Rpc (method_ tool_confirm_respond)
     (params ((call_id c3) (allow true) (agent_id a1))) (tag Answer))
    (Focus editor)
    (Expire_toast (id 2) (after_ms 2500))
    |}]
;;

let%expect_test "plan mode: the composer says how to leave it" =
  let placeholder h = H.show h ~selector:"#editor" in
  let h = H.create ~state:(state ~plan_mode:true ()) () in
  placeholder h;
  H.quiet h (fun () -> H.act h (Set_narrow true));
  placeholder h;
  H.event h (sprintf {|{"event":"state","state":%s}|} (state ()));
  placeholder h;
  [%expect
    {|
    <textarea id="editor"
              data-slot="input-group-control"
              placeholder="Plan mode: /plan off or Alt+M to implement"
              aria-label="Message"
              dir="auto"
              rows="1"
              autocomplete="off"
              enterkeyhint="send"
              class="editor"
              #value=""
              @on_input> </textarea>
    <textarea id="editor"
              data-slot="input-group-control"
              placeholder="Plan mode: /plan off to implement"
              aria-label="Message"
              dir="auto"
              rows="1"
              autocomplete="off"
              enterkeyhint="send"
              class="editor"
              #value=""
              @on_input> </textarea>
    <textarea id="editor"
              data-slot="input-group-control"
              placeholder="Ask prigh…  / commands"
              aria-label="Message"
              dir="auto"
              rows="1"
              autocomplete="off"
              enterkeyhint="send"
              class="editor"
              #value=""
              @on_input> </textarea>
    |}]
;;

let%expect_test "a confirmation answered elsewhere, or withdrawn, closes" =
  let h = H.create () in
  H.event h (confirm "c1" "make");
  H.event h (confirm ~agent:"a1" "c1" "make");
  H.key h "r";
  H.input h ~selector:"#confirm-reason" "half typed";
  (* Another agent's call with the same id is another confirmation. *)
  H.event h {|{"event":"tool_confirm_done","call_id":"c1","agent_id":"a1"}|};
  modal h;
  [%expect
    {|
    (Focus confirm)
    (Answer_confirm (call_id c1) (agent_id ()) (answer Deny_with_reason))
    (Focus confirm-reason)
    (Confirm_reason_input "half typed")
    (Expire_toast (id 0) (after_ms 2740))
    Confirm
    (Close (Esc))
    Run bash: make?
    Why not? (the model sees it)
    [half typed]
    (Back) (Deny)
    |}];
  H.event h {|{"event":"tool_confirm_done","call_id":"c1","agent_id":null}|};
  modal h;
  toasts h;
  [%expect
    {|
    (Focus editor)
    (Expire_toast (id 1) (after_ms 2740))
    Confirmation answered elsewhere ×2
    |}];
  (* Answered here: the backend's word that it is done changes nothing. *)
  H.event h (confirm "c2" "make");
  H.key h "y";
  H.event h {|{"event":"tool_confirm_done","call_id":"c2","agent_id":null}|};
  toasts h;
  [%expect
    {|
    (Focus confirm)
    (Answer_confirm (call_id c2) (agent_id ()) (answer Allow))
    (Rpc (method_ tool_confirm_respond) (params ((call_id c2) (allow true)))
     (tag Answer))
    (Focus editor)
    (Expire_toast (id 2) (after_ms 2500))
    Confirmation answered elsewhere ×2
    Allowed bash
    |}]
;;

let ask id questions =
  sprintf {|{"event":"ask_user","call_id":"%s","questions":%s}|} id questions
;;

let questions =
  {|[{"question":"Which database?","header":"Storage","options":[{"label":"Postgres","description":"the one in prod"},{"label":"SQLite"}]},
     {"question":"Which checks?","options":[{"label":"lint"},{"label":"tests"},{"label":"bench"}],"multiple":true},
     {"question":"Anything else?"}]|}
;;

let%expect_test "a question dialog: keys" =
  let h = H.create () in
  H.event h (ask "q1" questions);
  modal h;
  H.elements h ~selector:"[inert]";
  [%expect
    {|
    (Focus question)
    Storage (1/3)
    (Close (Esc))
    Which database?
    ○ Postgres the one in prod
    ○ SQLite
    Other:
    []
    Space or a click picks, ↑↓ choose, Enter accepts, Esc declines (Decline) (Next)
    <aside class="bg-sidebar loon sidebar text-sidebar-foreground text-sm">
    <div class="chrome-anchor loon">
    <div class="chat-frame">
    <footer class="composer">
    |}];
  H.show h ~selector:".question-choices";
  [%expect
    {|
    <div role="radiogroup" class="flex flex-col gap-0.5 mb-2 question-choices">
      <div role="radio"
           aria-checked="false"
           class="[&>.check]:self-center bg-accent cursor-pointer flex gap-2 hover:bg-accent items-baseline narrow:items-center narrow:min-h-11 px-2.5 py-1.5 question-choice rounded-md selected shadow-[inset_2px_0_0_var(--primary)]"
           @on_click>
        <span aria-hidden="true"
              class="border border-input check dark:bg-input/30 flex items-center justify-center radio rounded-full shrink-0 size-4"> </span>
        <span class="min-w-0 question-label"> Postgres </span>
        <span class="question-detail text-muted-foreground text-xs"> the one in prod </span>
      </div>
      <div role="radio"
           aria-checked="false"
           class="[&>.check]:self-center cursor-pointer flex gap-2 hover:bg-accent items-baseline narrow:items-center narrow:min-h-11 px-2.5 py-1.5 question-choice rounded-md"
           @on_click>
        <span aria-hidden="true"
              class="border border-input check dark:bg-input/30 flex items-center justify-center radio rounded-full shrink-0 size-4"> </span>
        <span class="min-w-0 question-label"> SQLite </span>
        <Vdom.Node.none-widget> </Vdom.Node.none-widget>
      </div>
    </div>
    |}];
  (* ↓ to SQLite, Enter takes it. *)
  H.key h "ArrowDown" ~target:Page;
  H.key h "Enter" ~target:Page;
  modal h;
  [%expect
    {|
    (Question Down)
    (Question Accept)
    Question 2/3
    (Close (Esc))
    Which checks?
    ☐ lint
    ☐ tests
    ☐ bench
    Other:
    []
    Space toggles, ↑↓ choose, Enter accepts, Esc declines (Decline) (Back) (Next)
    |}];
  (* Several: Space toggles; typing goes to the own answer. *)
  H.key h " " ~target:Page;
  H.key h "ArrowDown" ~target:Page;
  H.key h "ArrowDown" ~target:Page;
  H.key h " " ~target:Page;
  H.key h "x" ~target:Page;
  H.key h "Backspace" ~target:Page;
  H.key h "f" ~target:Page;
  H.input h ~selector:"#question-own" "fuzz";
  (* In its field, ← → move the caret and Space types. *)
  H.key h "ArrowLeft" ~target:Field;
  H.key h " " ~target:Field;
  modal h;
  [%expect
    {|
    (Question Toggle)
    (Question Down)
    (Question Down)
    (Question Toggle)
    (Question (Insert x))
    (Focus question-own)
    (Question Backspace)
    (Question (Insert f))
    (Question (Set_own fuzz))
    (browser default)
    (browser default)
    Question 2/3
    (Close (Esc))
    Which checks?
    ☑ lint
    ☐ tests
    ☑ bench
    Other:
    [fuzz]
    Space toggles, ↑↓ choose, Enter accepts, Esc declines (Decline) (Back) (Next)
    |}];
  (* ← back to the first question: its answer is kept. *)
  H.key h "ArrowUp" ~target:Field;
  H.key h "ArrowLeft" ~target:Page;
  modal h;
  H.key h "ArrowRight" ~target:Page;
  H.key h "Enter" ~target:Page;
  modal h;
  [%expect
    {|
    (Question Up)
    (Focus question)
    (Question Prev)
    Storage (1/3)
    (Close (Esc))
    Which database?
    ○ Postgres the one in prod
    ◉ SQLite
    Other:
    []
    Space or a click picks, ↑↓ choose, Enter accepts, Esc declines (Decline) (Next)
    (Question Next)
    (Question Accept)
    (Focus question-own)
    Question 3/3
    (Close (Esc))
    Anything else?
    []
    type your answer, ↑↓ choose, Enter accepts, Esc declines (Decline) (Back) (Send)
    |}];
  (* The last question has no choices: only the own answer. *)
  H.key h "n" ~target:Page;
  H.input h ~selector:"#question-own" "no";
  H.key h "Enter" ~target:Field;
  modal h;
  toasts h;
  [%expect
    {|
    (Question (Insert n))
    (Question (Set_own no))
    (Question Accept)
    (Rpc (method_ ask_user_respond)
     (params ((call_id q1) (answers ((SQLite) (lint bench fuzz) (no)))))
     (tag Answer))
    (Focus editor)
    (Expire_toast (id 0) (after_ms 2500))
    Answered
    |}]
;;

let%expect_test "a question dialog: clicks" =
  let h = H.create () in
  H.event h (ask "q1" questions);
  H.click h ~selector:".question-choice" ~nth:1;
  H.click h ~selector:".modal-buttons .primary";
  H.click h ~selector:".question-choice" ~nth:0;
  H.click h ~selector:".question-choice" ~nth:2;
  H.click h ~selector:".question-choice" ~nth:0;
  H.show h ~selector:".question-choices";
  H.click h ~selector:"#question-own";
  H.click h ~selector:".modal-buttons .primary";
  [%expect
    {|
    (Focus question)
    (Question (Choose 1))
    (Question Accept)
    (Question (Choose 0))
    (Question (Choose 2))
    (Question (Choose 0))
    <div role="group" class="flex flex-col gap-0.5 mb-2 question-choices">
      <div role="checkbox"
           aria-checked="false"
           class="[&>.check]:self-center bg-accent cursor-pointer flex gap-2 hover:bg-accent items-baseline narrow:items-center narrow:min-h-11 px-2.5 py-1.5 question-choice rounded-md selected shadow-[inset_2px_0_0_var(--primary)]"
           @on_click>
        <span aria-hidden="true"
              class="border border-input check dark:bg-input/30 flex items-center justify-center rounded-[4px] shrink-0 size-4"> </span>
        <span class="min-w-0 question-label"> lint </span>
        <Vdom.Node.none-widget> </Vdom.Node.none-widget>
      </div>
      <div role="checkbox"
           aria-checked="false"
           class="[&>.check]:self-center cursor-pointer flex gap-2 hover:bg-accent items-baseline narrow:items-center narrow:min-h-11 px-2.5 py-1.5 question-choice rounded-md"
           @on_click>
        <span aria-hidden="true"
              class="border border-input check dark:bg-input/30 flex items-center justify-center rounded-[4px] shrink-0 size-4"> </span>
        <span class="min-w-0 question-label"> tests </span>
        <Vdom.Node.none-widget> </Vdom.Node.none-widget>
      </div>
      <div role="checkbox"
           aria-checked="true"
           class="[&>.check]:self-center [&>.question-label]:font-semibold cursor-pointer flex gap-2 hover:bg-accent items-baseline narrow:items-center narrow:min-h-11 picked px-2.5 py-1.5 question-choice rounded-md"
           @on_click>
        <span aria-hidden="true"
              class="bg-primary border border-primary check flex items-center justify-center on rounded-[4px] shrink-0 size-4 text-primary-foreground">
          <icon class="check"> </icon>
        </span>
        <span class="min-w-0 question-label"> bench </span>
        <Vdom.Node.none-widget> </Vdom.Node.none-widget>
      </div>
    </div>
    (Question (Row 3))
    (Focus question-own)
    (Question Accept)
    |}];
  H.click h ~selector:".modal-buttons button" ~nth:1;
  modal h;
  [%expect
    {|
    (Question Prev)
    (Focus question)
    Question 2/3
    (Close (Esc))
    Which checks?
    ☐ lint
    ☐ tests
    ☑ bench
    Other:
    []
    Space toggles, ↑↓ choose, Enter accepts, Esc declines (Decline) (Back) (Next)
    |}];
  H.click h ~selector:".modal-buttons .primary";
  H.input h ~selector:"#question-own" "ship it";
  H.click h ~selector:".modal-buttons .primary";
  [%expect
    {|
    (Question Accept)
    (Focus question-own)
    (Question (Set_own "ship it"))
    (Question Accept)
    (Rpc (method_ ask_user_respond)
     (params ((call_id q1) (answers ((SQLite) (bench) ("ship it")))))
     (tag Answer))
    (Focus editor)
    (Expire_toast (id 0) (after_ms 2500))
    |}]
;;

let%expect_test
    "questions: decline, answered elsewhere, queued behind confirmations"
  =
  let h = H.create () in
  H.event h (ask "q1" {|[{"question":"Ready?"}]|});
  H.event h (confirm "c1" "make");
  H.event h (ask "q2" {|[{"question":"Sure?"}]|});
  (* The confirmation first, then the questions in turn. *)
  modal h;
  [%expect
    {|
    (Focus question-own)
    (Focus confirm)
    Confirm
    (Close (Esc))
    Run bash: make?
    (y Allow once) (n Deny) (r Deny, saying why)
    |}];
  H.key h "y";
  modal h;
  [%expect
    {|
    (Answer_confirm (call_id c1) (agent_id ()) (answer Allow))
    (Rpc (method_ tool_confirm_respond) (params ((call_id c1) (allow true)))
     (tag Answer))
    (Focus question-own)
    (Expire_toast (id 0) (after_ms 2500))
    Question
    (Close (Esc))
    Ready?
    []
    type your answer, ↑↓ choose, Enter accepts, Esc declines 1 more waiting (Decline) (Send)
    |}];
  H.key h "Escape" ~target:Page;
  modal h;
  toasts h;
  [%expect
    {|
    (Question Decline)
    (Rpc (method_ ask_user_respond) (params ((call_id q1) (decline true)))
     (tag Answer))
    (Focus question-own)
    (Expire_toast (id 1) (after_ms 3460))
    Question
    (Close (Esc))
    Sure?
    []
    type your answer, ↑↓ choose, Enter accepts, Esc declines (Decline) (Send)
    Allowed bash
    Declined to answer: the model goes on without one
    |}];
  (* Answered in another tab, or the run stopped. *)
  H.event h {|{"event":"ask_user_done","call_id":"q2"}|};
  modal h;
  toasts h;
  H.elements h ~selector:"[inert]";
  [%expect
    {|
    (Focus editor)
    (Expire_toast (id 2) (after_ms 3380))
    Declined to answer: the model goes on without one
    Question answered elsewhere, or the run stopped
    |}];
  (* Esc after the question: the editor's again. *)
  H.key h "Escape";
  [%expect {| (browser default) |}]
;;

let%expect_test
    "while reconnecting the confirmation stays; get_pending then says what is \
     waiting"
  =
  let h = H.create () in
  H.event h (confirm "c1" "make");
  H.act h Backend_closed;
  modal h;
  H.act h (Reply (Reconnect 1, Ok (Jsonaf.of_string "{}")));
  H.reply h "get_state" (state ());
  H.reply
    h
    "get_pending"
    {|{"steer_texts":[],"follow_up_texts":["later"],
       "confirms":[{"call_id":"c1","agent_id":null,"name":"bash","summary":"make","rules":["bash(make:*)"]},
                   {"call_id":"c2","agent_id":"a1","name":"write","summary":"x","rules":["edit"]}],
       "questions":[{"call_id":"q3","questions":[{"question":"Sure?","options":[{"label":"yes"}]}]}]}|};
  modal h;
  status h;
  [%expect
    {|
    (Focus confirm)
    (Reconnect (generation 1) (delay_ms 0) (session (s1)))
    Confirm
    (Close (Esc))
    Run bash: make?
    (y Allow once) (n Deny) (r Deny, saying why)
    (Rpc (method_ get_state) (params ()) (tag State))
    (Rpc (method_ list_models) (params ()) (tag Models))
    (Rpc (method_ auth_status) (params ()) (tag (Auth_status Refresh)))
    (Rpc (method_ get_config) (params ()) (tag Config))
    (Rpc (method_ forge_status) (params ()) (tag (Forge Status)))
    (Rpc (method_ get_prefs)
     (params
      ((keys
        (web.theme web.accent web.radius web.font web.code-font web.notify
         web.verbosity web.terminal-open web.review web.code-size
         favourite-models history web.migrated web.sidebar-width web.files-width
         web.files-preview-width web.terminal-height web.review-chat-width
         web.review-files-width web.review-margin-width web.editor-tree-width))))
     (tag Prefs))
    (Rpc (method_ get_messages_page)
     (params ((session /sessions/s1.jsonl) (limit 1000000)))
     (tag (Resync (session s1) (from ()) (events 0))))
    (Rpc (method_ get_pending) (params ()) (tag Resync_pending))
    (Rpc (method_ list_sessions) (params ()) (tag Sessions))
    (Rpc (method_ list_subagents) (params ()) (tag Subagents))
    (Rpc (method_ list_jobs) (params ()) (tag Jobs))
    Confirm
    (Close (Esc))
    Run bash: make?
    (y Allow once) (a Always allow bash(make:*) this session) (n Deny) (r Deny, saying why)
    1 more waiting
    Mode Auto: never asks
    |}];
  (* Already shown ones are not added twice. *)
  H.event h (confirm ~rules:[ "bash(make:*)" ] "c1" "make");
  H.event h (ask "q3" {|[{"question":"Sure?"}]|});
  let m = H.model h in
  print_s
    [%message
      ""
        ~confirms:(List.length m.confirms : int)
        ~questions:(List.length m.questions : int)];
  [%expect {| ((confirms 2) (questions 1)) |}];
  H.key h "a";
  H.key h "n";
  H.key h "Enter" ~target:Page;
  [%expect
    {|
    (Answer_confirm (call_id c1) (agent_id ()) (answer Always))
    (Rpc (method_ tool_confirm_respond)
     (params ((call_id c1) (allow true) (always true))) (tag Answer))
    (Focus confirm)
    (Expire_toast (id 0) (after_ms 2860))
    (Answer_confirm (call_id c2) (agent_id (a1)) (answer Deny))
    (Rpc (method_ tool_confirm_respond)
     (params ((call_id c2) (allow false) (agent_id a1))) (tag Answer))
    (Focus question)
    (Expire_toast (id 1) (after_ms 2500))
    (Question Accept)
    (Rpc (method_ ask_user_respond) (params ((call_id q3) (answers ((yes)))))
     (tag Answer))
    (Focus editor)
    (Expire_toast (id 2) (after_ms 2500))
    |}]
;;

let%expect_test "switching session drops what the old one waited for" =
  let h = H.create () in
  H.event h (confirm "c1" "make");
  H.event h (ask "q1" {|[{"question":"Ready?"}]|});
  H.key h "r";
  H.event
    h
    (sprintf
       {|{"event":"state","state":%s}|}
       (H.state_json ~fields:[ "session_id", `String "s2" ] ()));
  modal h;
  let m = H.model h in
  print_s
    [%message
      ""
        ~confirms:(List.length m.confirms : int)
        ~reason:(m.confirm_reason : string option)
        ~questions:(List.length m.questions : int)];
  [%expect
    {|
    (Focus confirm)
    (Answer_confirm (call_id c1) (agent_id ()) (answer Deny_with_reason))
    (Focus confirm-reason)
    (Set_url_session s2)
    (Rpc (method_ get_messages_page)
     (params ((session /sessions/s2.jsonl) (limit 60)))
     (tag (Page (path /sessions/s2.jsonl) (before ()))))
    (Rpc (method_ get_pending) (params ()) (tag Pending))
    (Rpc (method_ list_sessions) (params ()) (tag Sessions))
    (Rpc (method_ list_subagents) (params ()) (tag Subagents))
    (Rpc (method_ list_jobs) (params ()) (tag Jobs))
    (Rpc (method_ get_review) (params ()) (tag (Review Review)))
    (Rpc (method_ list_worktrees) (params ())
     (tag (Worktrees (place  "s2\
                            \nbackend\
                            \n/work") (purpose (Sidebar 2)))))
    ((confirms 0) (reason ()) (questions 0))
    |}]
;;

let tool ?result ?(is_error = false) name id arguments =
  let call =
    sprintf
      {|{"id":"%s","name":"%s","arguments":%s}|}
      id
      name
      (Jsonaf.to_string (`String arguments))
  in
  sprintf {|{"event":"tool_start","call":%s}|} call
  :: Option.value_map result ~default:[] ~f:(fun text ->
    [ sprintf
        {|{"event":"tool_end","call":%s,"result":{"tool_call_id":"%s","tool_name":"%s","text":%s,"is_error":%b}}|}
        call
        id
        name
        (Jsonaf.to_string (`String text))
        is_error
    ])
;;

let%expect_test "update_plan and ask_user in the transcript" =
  let chat =
    Chat_harness.chat
      ~running:true
      (tool
         "update_plan"
         "t1"
         {|{"explanation":"first pass","plan":[{"step":"read the code","status":"completed"},{"step":"change it","status":"in_progress"},{"step":"test","status":"pending"}]}|}
         ~result:"Plan updated (1 of 3 steps completed)"
       @ tool
           "ask_user"
           "t2"
           {|{"questions":[{"question":"Which database?"}]}|}
           ~result:"The user answered:\nQ: Which database?\nA: Postgres\n"
       @ tool
           "ask_user"
           "t3"
           {|{"questions":[{"question":"Ready?"}]}|}
           ~is_error:true
           ~result:"The user declined to answer."
       @ tool
           "ask_user"
           "t6"
           {|{"questions":[{"question":"Ready?"},{"question":"Sure?"}]}|})
  in
  Chat_harness.text chat;
  [%expect
    {|
    ✓ update_plan test 1/3 done first pass ✓ read the code ▸ change it ○ test ✓ ask_user answered Q: Which database?
    A: Postgres ✕ ask_user no answer The user declined to answer. ask_user waiting for your answer Ready? Sure?
    |}];
  Chat_harness.show ~selector:".tool-update_plan" chat;
  [%expect
    {|
    <div data-slot="collapsible" data-state="open" class="ok open tool tool-update_plan">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="t1#open"
              aria-expanded="true"
              class="tool-head">
        <span title="Done" role="img" aria-label="Done" class="done mark">
          <icon class="check"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="toc"> </icon>
        </span>
        <span class="name"> update_plan </span>
        <span class="arg step"> test </span>
        <span class="chip"> 1/3 done </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div class="plan">
          <p class="plan-explanation"> first pass </p>
          <ul class="plan-steps">
            <li class="plan-step step-done">
              <span title="Done" role="img" aria-label="Done" class="done mark">
                <icon class="check"> </icon>
              </span>
              read the code
            </li>
            <li class="plan-step step-now">
              <span title="In progress" role="img" aria-label="In progress" class="mark now">
                <icon class="next"> </icon>
              </span>
              change it
            </li>
            <li class="plan-step step-todo">
              <span title="To do" role="img" aria-label="To do" class="mark todo">
                <icon class="ring"> </icon>
              </span>
              test
            </li>
          </ul>
        </div>
      </div>
    </div>
    |}]
;;

let%expect_test "plan mode notes are margin notes, not the user's words" =
  let chat =
    Chat_harness.chat
      [ {|{"event":"message_start","message":{"role":"user","text":"[Plan mode is on: investigate, do not edit files.]\n\nfix the build","origin":{"body":"fix the build","notes":[{"kind":"plan_mode","title":"Plan mode on: the model was told to plan, not change files","text":"[Plan mode is on: investigate, do not edit files.]"}]}}}|}
      ; {|{"event":"message_start","message":{"role":"user","text":"[Plan mode is off: you may edit files now.]","origin":{"body":"","notes":[{"kind":"plan_mode","title":"Plan mode off: the model was told it can change files","text":"[Plan mode is off: you may edit files now.]"}]}}}|}
      ]
  in
  Chat_harness.text chat;
  Chat_harness.show ~selector:".entries" chat;
  [%expect
    {|
    ◇ Plan mode on: the model was told to plan, not change files [Plan mode is on: investigate, do not edit files.] fix the build ◇ Plan mode off: the model was told it can change files [Plan mode is off: you may edit files now.]
    <div class="entries">
      <div data-entry="0" class="msg noted">
        <details data-kind="plan_mode" class="note">
          <summary>
            <span aria-hidden="true" class="glyph"> ◇ </span>
            <span class="title"> Plan mode on: the model was told to plan, not change files </span>
          </summary>
          <pre class="note-text"> [Plan mode is on: investigate, do not edit files.] </pre>
        </details>
        <div class="msg user">
          <div dir="auto" class="bubble"> fix the build </div>
        </div>
      </div>
      <div class="msg noted">
        <details data-kind="plan_mode" class="note">
          <summary>
            <span aria-hidden="true" class="glyph"> ◇ </span>
            <span class="title"> Plan mode off: the model was told it can change files </span>
          </summary>
          <pre class="note-text"> [Plan mode is off: you may edit files now.] </pre>
        </details>
      </div>
    </div>
    |}];
  let h = H.create () in
  run h "/fork";
  H.reply
    h
    "get_entries"
    {|{"head":"e2","entries":[
      {"id":"e1","parent":null,"kind":"message","message":{"role":"user","text":"[Plan mode is on: investigate.]\n\nfix the build","origin":{"body":"fix the build","notes":[{"kind":"plan_mode","title":"Plan mode on: the model was told to plan, not change files","text":"[Plan mode is on: investigate.]"}]}}},
      {"id":"e2","parent":"e1","kind":"message","message":{"role":"user","text":"[Plan mode is off: go.]","origin":{"body":"","notes":[{"kind":"plan_mode","title":"Plan mode off: the model was told it can change files","text":"[Plan mode is off: go.]"}]}}}]}|};
  H.text h ~selector:".picker-items";
  H.key h "Enter" ~target:Field;
  print_s [%sexp ((H.model h).draft : string)];
  [%expect
    {|
    (Rpc (method_ push_pref) (params ((key history) (value /fork) (max 500)))
     (tag Ignore))
    (Focus dialog)
    (Rpc (method_ get_entries) (params ()) (tag (Entries Fork)))
    (Focus picker-input)
    fix the build #1
    ◇ Plan mode off: the model was told it can change files #2 ✓
    Dialog_accept
    (Focus editor)
    (Expire_toast (id 0) (after_ms 3700))
    (Rpc (method_ fork) (params ((at e2))) (tag Reload_state))
    ""
    |}]
;;

(* An answer the backend did not take (e.g. the run was busy elsewhere):
   what is still waiting is shown again, rather than lost. *)
let%expect_test "an answer that fails is asked again" =
  let h = H.create () in
  H.quiet h (fun () -> H.event h (confirm "c1" "make test"));
  H.quiet h (fun () -> H.key h "y");
  H.fail h "tool_confirm_respond" "no such confirmation pending yet";
  H.reply
    h
    "get_pending"
    (sprintf
       {|{"confirms":[%s],"questions":[],"steer_texts":[],"follow_up_texts":[]}|}
       {|{"call_id":"c1","agent_id":null,"name":"bash","summary":"make test","rules":[]}|});
  toasts h;
  modal h;
  [%expect
    {|
    (Answer_confirm (call_id c1) (agent_id ()) (answer Allow))
    (Rpc (method_ get_pending) (params ()) (tag Pending))
    (Focus confirm)
    Allowed bash
    Couldn't send your answer: no such confirmation pending yet. It is asked again. (Dismiss)
    Confirm
    (Close (Esc))
    Run bash: make test?
    (y Allow once) (n Deny) (r Deny, saying why)
    |}]
;;

let%expect_test
    "a question dialog says when the agent carries on; a timeout closes it \
     quietly, the backend's notice says why"
  =
  let h = H.create () in
  H.act h (Set_utc_offset (Time_ns.Span.of_hr 2.));
  H.event
    h
    {|{"event":"ask_user","call_id":"q1","questions":[{"question":"Sure?"}],"deadline_ms":1760191500000}|};
  modal h;
  H.show h ~selector:".question-deadline";
  [%expect
    {|
    (Focus question-own)
    Question
    (Close (Esc))
    Sure?
    []
    unanswered, the agent carries on by itself at 16:05
    type your answer, ↑↓ choose, Enter accepts, Esc declines (Decline) (Send)
    <p class="mt-2 question-deadline text-muted-foreground text-xs"> unanswered, the agent carries on by itself at 16:05 </p>
    |}];
  H.event h {|{"event":"ask_user_done","call_id":"q1","timed_out":true}|};
  H.event
    h
    {|{"event":"notice","text":"the question was not answered within 10m; the agent carries on without it"}|};
  modal h;
  toasts h;
  [%expect
    {|
    (Focus editor)
    (Expire_toast (id 0) (after_ms 4420))
    the question was not answered within 10m; the agent carries on without it
    |}];
  (* Without a deadline, no note. *)
  H.event h (ask "q2" {|[{"question":"Sure?"}]|});
  H.show h ~selector:".question-deadline";
  [%expect {| (Focus question-own) |}]
;;
