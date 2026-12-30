open! Core
open Prigh_web
module H = Harness

(* The model and the host along the strip under the composer's box: always
   shown, each opening the picker its command opens (the thinking level and
   the approval mode are set from the keyboard and their commands). The session's status is in the docked
   sidebar's card, with the panels' toggles over the chat's corner, else in
   a slim bar over the chat. *)

let controls h = H.text h ~selector:".composer-controls"

let%expect_test
    "the model chip names the level; the model menu's reasoning column sets it"
  =
  let h = H.create () in
  controls h;
  H.show h ~selector:".model-chip";
  [%expect
    {|
    (backend)
    ·
    (Opus 5.5)
    <button type="button"
            title="Claude Opus 5.5, reasoning Medium: models, reasoning and access (Ctrl+L)"
            aria-label="Model: Claude Opus 5.5, Medium"
            aria-haspopup="dialog"
            aria-expanded="false"
            class="btn chip-button model-chip"
            @on_click>
      <icon class="anthropic"> </icon>
      <span class="chip-label"> Opus 5.5 </span>
    </button>
    |}];
  (* The menu's reasoning column: the current model's levels, the current
     one checked. Not the command's dialog. *)
  H.click h ~selector:".model-chip";
  H.text h ~selector:".model-reasoning";
  H.elements h ~selector:".modal";
  [%expect
    {|
    (Open_chip Model)
    (Focus popover-filter)
    Place_popover
    Reasoning
    (Low) (Medium · default ✓) (High) (Extra High) (Max)
    |}];
  (* Choosing a level: shown at once, waiting on the backend. *)
  H.click h ~selector:".reasoning-row" ~nth:3;
  H.text h ~selector:".model-reasoning";
  H.key h "Escape" ~target:Field;
  controls h;
  [%expect
    {|
    (Set_thinking xhigh)
    (Rpc (method_ set_thinking) (params ((thinking xhigh))) (tag Thinking_set))
    (Focus popover-filter)
    Reasoning
    (Low) (Medium · default) (High) (Extra High ✓) (Max)
    Close_dialog
    (Focus editor)
    (backend)
    ·
    (Opus 5.5)
    |}];
  H.reply h "set_thinking" "{}";
  H.event
    h
    (sprintf
       {|{"event":"state","state":%s}|}
       (H.state_json ~fields:[ "thinking", `String "high" ] ()));
  controls h;
  (* Alt+T: the next level, the same way. *)
  H.key h "t" ~alt:true;
  controls h;
  [%expect
    {|
    (backend)
    ·
    (Opus 5.5)
    Cycle_thinking
    (Expire_toast (id 0) (after_ms 2500))
    (Rpc (method_ set_thinking) (params ((thinking xhigh))) (tag Thinking_set))
    (backend)
    ·
    (Opus 5.5)
    |}]
;;

let%expect_test
    "a model without thinking: no level on the chip, and the menu says so"
  =
  let deepseek =
    Jsonaf.of_string
      (H.model_json
         ~thinking:false
         ~provider:"deepseek"
         ~id:"deepseek-chat"
         ~name:"DeepSeek Chat"
         ())
  in
  let h =
    H.create
      ~state:
        (H.state_json
           ~fields:[ "model", deepseek; "thinking", `String "off" ]
           ())
      ()
  in
  controls h;
  [%expect
    {|
    (backend)
    ·
    (DeepSeek Chat)
    |}];
  H.quiet h (fun () -> H.click h ~selector:".model-chip");
  H.text h ~selector:".model-reasoning";
  [%expect
    {|
    (Open_chip Model)
    Reasoning
    This model does not reason.
    |}]
;;

let%expect_test
    "the host's chip names where tools run and opens a filterable host picker"
  =
  let hosts =
    {|[{"id":"backend","name":"desktop","cwd":"/work"},{"id":"c7","name":"laptop","cwd":"/home/ann/work","session_id":"s1","session_name":null},{"id":"c9","name":"build-runner","cwd":"/srv"}]|}
  in
  let h =
    H.create
      ~state:(H.state_json ~fields:[ "hosts", Jsonaf.of_string hosts ] ())
      ()
  in
  H.show h ~selector:".host-chip";
  H.show h ~selector:".composer-controls > span";
  [%expect
    {|
    <button type="button"
            title="Tools run on desktop, in /work (/host switches)"
            aria-label="desktop"
            aria-haspopup="dialog"
            aria-expanded="false"
            class="btn chip-button host-chip"
            @on_click>
      <icon class="server"> </icon>
      <span class="chip-label"> desktop </span>
    </button>
    <span aria-hidden="true" class="select-none text-muted-foreground"> · </span>
    |}];
  (* Its menu: the hosts, the current one checked, with /host's choices and
     a filter to type in. *)
  H.click h ~selector:".host-chip";
  H.text h ~selector:"#chip-popover";
  H.elements h ~selector:".popover-hint";
  let clicked = (H.model h).dialog in
  H.quiet h (fun () -> H.key h "Escape" ~target:Field);
  H.quiet h (fun () -> H.act h (Run "/host"));
  let items = function
    | Some (Dialog.Picker { picker; _ } | Popover { picker; _ }) ->
      Some (List.map (Picker.visible picker) ~f:(fun i -> i.id))
    | _ -> None
  in
  print_s
    [%sexp
      ([%equal: string list option] (items clicked) (items (H.model h).dialog)
       : bool)];
  H.quiet h (fun () -> H.key h "Escape" ~target:Field);
  [%expect
    {|
    (Open_chip Host)
    (Focus popover-filter)
    Place_popover
    [] /host
    ✓ desktop /work
    laptop /home/ann/work
    build-runner /srv
    Enter chooses, ← → the next setting, Esc closes
    Close_dialog
    true
    Close_dialog
    |}];
  (* Typing filters, fuzzily; Enter asks in which directory, at once. *)
  H.click h ~selector:".host-chip";
  H.input h ~selector:"#popover-filter" "bldr";
  H.text h ~selector:".popover-items";
  H.input h ~selector:"#popover-filter" "zzz";
  H.text h ~selector:".chip-popover";
  H.input h ~selector:"#popover-filter" "lap";
  H.key h "Enter" ~target:Field;
  H.elements h ~selector:"#chip-popover";
  H.text h ~selector:".modal";
  [%expect
    {|
    (Open_chip Host)
    (Focus popover-filter)
    Place_popover
    (Picker_query bldr)
    build-runner /srv
    (Picker_query zzz)
    [zzz] /host
    Nothing matches “zzz”: Backspace widens the search.
    Enter chooses, ← → the next setting, Esc closes
    (Picker_query lap)
    Dialog_accept
    (Focus dialog-input)
    (Rpc (method_ list_dirs) (params ((prefix /work) (host c7)))
     (tag (Prompt_paths /work)))
    Run tools on laptop
    (Close (Esc))
    Working directory there [/work]
    Tab completes, ↑↓ choose (Cancel) (Switch)
    |}];
  H.key h "Escape" ~target:Field;
  (* On another host the chip names it; a host that has gone is lit. *)
  H.event
    h
    (sprintf
       {|{"event":"state","state":%s}|}
       (H.state_json
          ~fields:
            [ "hosts", Jsonaf.of_string hosts; "active_host", `String "c7" ]
          ()));
  H.names h ~selector:".host-chip";
  (* Disconnected, it is still named (by its name, not its id), struck
     through and said to be offline, with what to do in its title; an older
     backend that does not say its name leaves the id. *)
  H.event
    h
    (sprintf
       {|{"event":"state","state":%s}|}
       (H.state_json
          ~fields:
            [ "hosts", `Array []
            ; "active_host", `String "c7"
            ; "active_host_name", `String "laptop"
            ]
          ()));
  H.names h ~selector:".host-chip";
  H.elements h ~selector:".host-chip";
  H.elements h ~selector:".host-chip > *";
  H.event
    h
    (sprintf
       {|{"event":"state","state":%s}|}
       (H.state_json
          ~fields:[ "hosts", `Array []; "active_host", `String "c7" ]
          ()));
  H.names h ~selector:".host-chip";
  H.event
    h
    (sprintf
       {|{"event":"state","state":%s}|}
       (H.state_json
          ~fields:[ "hosts", `Array []; "active_host", `String "" ]
          ()));
  H.names h ~selector:".host-chip";
  H.elements h ~selector:".host-chip";
  [%expect
    {|
    Close_dialog
    (Focus editor)
    (Rpc (method_ list_worktrees) (params ())
     (tag (Worktrees (place  "s1\
                            \nc7\
                            \n/work") (purpose (Sidebar 2)))))
    button "laptop" -- Tools run on laptop, in /home/ann/work (/host switches)
    button "laptop, disconnected" -- Tools wait for laptop to reconnect: run prigh tool-host -connect (or a TUI) there, or /host picks another
    <button class="btn chip-button host-chip offline">
    <icon class="server_off">
    <span class="chip-label">
    <span class="chip-state">
    button "c7, disconnected" -- Tools wait for c7 to reconnect: run prigh tool-host -connect (or a TUI) there, or /host picks another
    (Rpc (method_ list_worktrees) (params ())
     (tag (Worktrees (place  "s1\
                            \n\
                            \n/work") (purpose (Sidebar 3)))))
    button "No tool host" -- No host runs the tools: /host picks one
    <button class="btn chip-button host-chip warm">
    |}];
  (* No host at all: the menu says how to add one. *)
  H.click h ~selector:".host-chip";
  H.text h ~selector:"#chip-popover";
  [%expect
    {|
    (Open_chip Host)
    (Focus popover-filter)
    Place_popover
    [] /host
    No tool host is connected: run prigh tool-host -connect SERVER on a machine, or a prigh TUI connected to this backend, to add one.
    Enter chooses, ← → the next setting, Esc closes
    |}]
;;

(* The session's host stopped answering and the backend gave up on it: the
   chip says it is offline, and the menu still lists it, dimmed and marked,
   with the others to pick instead; choosing it says why not, at once. *)
let%expect_test
    "an offline host stays in the menu, dimmed; choosing it says why"
  =
  let h =
    H.create
      ~state:
        (H.state_json
           ~fields:
             [ ( "hosts"
               , Jsonaf.of_string
                   {|[{"id":"backend","name":"container","cwd":"/work"}]|} )
             ; "active_host", `String "host-laptop"
             ; "active_host_name", `String "server-laptop"
             ]
           ())
      ()
  in
  H.names h ~selector:".host-chip";
  H.click h ~selector:".host-chip";
  H.text h ~selector:"#chip-popover";
  H.elements h ~selector:"#chip-popover .popover-item";
  [%expect
    {|
    button "server-laptop, disconnected" -- Tools wait for server-laptop to reconnect: run prigh tool-host -connect (or a TUI) there, or /host picks another
    (Open_chip Host)
    (Focus popover-filter)
    Place_popover
    [] /host
    container /work
    ✓ server-laptop offline: waiting for it to reconnect
    The only host: run prigh tool-host -connect SERVER on a machine, or a prigh TUI connected to this backend, to add one.
    Enter chooses, ← → the next setting, Esc closes
    <div class="[&>.icon]:shrink-0 [&>.icon]:size-4 [&>.icon]:text-muted-foreground aria-disabled:*:opacity-50 aria-disabled:hover:bg-transparent aria-disabled:hover:text-inherit cursor-default data-[variant=destructive]:[&>.icon]:text-destructive data-[variant=destructive]:data-highlighted:bg-destructive/10 data-[variant=destructive]:data-highlighted:text-destructive data-[variant=destructive]:hover:bg-destructive/10 data-[variant=destructive]:hover:text-destructive data-[variant=destructive]:text-destructive data-highlighted:[&>.icon]:text-accent-foreground data-highlighted:bg-accent data-highlighted:text-accent-foreground flex gap-1.5 gap-2 group/dropdown-menu-item hover:[&>.icon]:text-accent-foreground hover:bg-accent hover:text-accent-foreground items-center max-[760px]:py-2.5 menu-item narrow:min-h-11 outline-hidden popover-item px-1.5 px-2 py-1 py-1.5 relative rounded-md select-none text-sm">
    <div class="[&>.icon]:shrink-0 [&>.icon]:size-4 [&>.icon]:text-muted-foreground [&_.menu-text]:opacity-55 aria-disabled:*:opacity-50 aria-disabled:hover:bg-transparent aria-disabled:hover:text-inherit cursor-default data-[variant=destructive]:[&>.icon]:text-destructive data-[variant=destructive]:data-highlighted:bg-destructive/10 data-[variant=destructive]:data-highlighted:text-destructive data-[variant=destructive]:hover:bg-destructive/10 data-[variant=destructive]:hover:text-destructive data-[variant=destructive]:text-destructive data-highlighted:[&>.icon]:text-accent-foreground data-highlighted:bg-accent data-highlighted:text-accent-foreground dimmed flex gap-1.5 gap-2 group/dropdown-menu-item hover:[&>.icon]:text-accent-foreground hover:bg-accent hover:text-accent-foreground items-center marked max-[760px]:py-2.5 menu-item narrow:min-h-11 outline-hidden popover-item px-1.5 px-2 py-1 py-1.5 relative rounded-md select-none selected text-sm">
    |}];
  H.key h "Enter" ~target:Field;
  H.text h ~selector:".toast";
  [%expect
    {|
    Dialog_accept
    (Focus editor)
    server-laptop is offline: pick another host, or run prigh tool-host -connect there to bring it back. (Dismiss)
    |}];
  (* It reconnects: listed as any other, the chip lit again. *)
  H.event
    h
    (sprintf
       {|{"event":"state","state":%s}|}
       (H.state_json
          ~fields:
            [ ( "hosts"
              , Jsonaf.of_string
                  {|[{"id":"backend","name":"container","cwd":"/work"},{"id":"host-laptop","name":"server-laptop","cwd":"/home/me"}]|}
              )
            ; "active_host", `String "host-laptop"
            ; "active_host_name", `String "server-laptop"
            ]
          ()));
  H.names h ~selector:".host-chip";
  H.click h ~selector:".host-chip";
  H.text h ~selector:"#chip-popover";
  [%expect
    {|
    button "server-laptop" -- Tools run on server-laptop, in /home/me (/host switches)
    (Open_chip Host)
    (Focus popover-filter)
    Place_popover
    [] /host
    container /work
    ✓ server-laptop /home/me
    Enter chooses, ← → the next setting, Esc closes
    |}]
;;

let%expect_test "with one host the chip still names it, and says how to add one"
  =
  let h =
    H.create
      ~state:
        (H.state_json
           ~fields:
             [ ( "hosts"
               , Jsonaf.of_string
                   {|[{"id":"backend","name":"container","cwd":"/work"}]|} )
             ]
           ())
      ()
  in
  controls h;
  H.click h ~selector:".host-chip";
  H.text h ~selector:"#chip-popover";
  H.key h "Enter" ~target:Field;
  [%expect
    {|
    (container)
    ·
    (Opus 5.5)
    (Open_chip Host)
    (Focus popover-filter)
    Place_popover
    [] /host
    ✓ container /work
    The only host: run prigh tool-host -connect SERVER on a machine, or a prigh TUI connected to this backend, to add one.
    Enter chooses, ← → the next setting, Esc closes
    Dialog_accept
    (Focus dialog-input)
    (Rpc (method_ list_dirs) (params ((prefix /work) (host backend)))
     (tag (Prompt_paths /work)))
    |}];
  (* Another host joins while the menu is open: the menu lists it, keeping
     what is typed, and has nothing more to say about adding one. *)
  H.key h "Escape" ~target:Field;
  H.click h ~selector:".host-chip";
  H.input h ~selector:"#popover-filter" "build";
  H.event
    h
    (sprintf
       {|{"event":"state","state":%s}|}
       (H.state_json
          ~fields:
            [ ( "hosts"
              , Jsonaf.of_string
                  {|[{"id":"backend","name":"container","cwd":"/work"},{"id":"c9","name":"build-runner","cwd":"/srv"}]|}
              )
            ]
          ()));
  H.text h ~selector:"#chip-popover";
  [%expect
    {|
    Close_dialog
    (Focus editor)
    (Open_chip Host)
    (Focus popover-filter)
    Place_popover
    (Picker_query build)
    [build] /host
    build-runner /srv
    Enter chooses, ← → the next setting, Esc closes
    |}];
  (* The card and the chrome do not name it: the chip does. *)
  H.key h "Escape" ~target:Field;
  H.elements h ~selector:".composer .host-chip";
  H.quiet h (fun () -> H.act h Toggle_sidebar);
  H.elements h ~selector:".chat-chrome .host";
  H.text h ~selector:".chat-chrome";
  [%expect
    {|
    Close_dialog
    (Focus editor)
    <button class="btn chip-button host-chip">
    (Sessions (Ctrl+B))
    New session
    (Session activity)
    (Files (Ctrl+Shift+F)) (Terminal (Ctrl+`)) (Review changes (Alt+R))
    (Settings (Ctrl+, or /settings))
    |}]
;;

let%expect_test "the context ring: idle, running, and what applies" =
  let h =
    H.create
      ~state:
        (H.state_json
           ~fields:
             [ "context_tokens", `Number "130000"
             ; "cost_usd", `Number "0.42"
             ; ( "usage"
               , Jsonaf.of_string
                   {|{"input":120000,"output":9000,"cache_read":0}|} )
             ]
           ())
      ()
  in
  let status () =
    H.names h ~selector:".context-ring";
    H.elements h ~selector:".context-ring-anchor";
    H.elements h ~selector:".context-ring";
    H.text h ~selector:".context-ring-anchor .sr-only"
  in
  status ();
  [%expect
    {|
    button "Context 65% full, $0.42: details"
    <div class="context-ring-anchor flex relative shrink-0">
    <button class="-my-1 [&.hot]:text-destructive [&.warm]:text-(--accent-orange) context-ring cursor-pointer flex focus-visible:ring-2 focus-visible:ring-ring h-9 hover:bg-accent in-[.open]:bg-accent narrow:-mx-0.5 narrow:-my-1.5 narrow:h-11 outline-none place-items-center relative rounded-full text-primary warm">
    Ready
    |}];
  H.event
    h
    (sprintf
       {|{"event":"state","state":%s}|}
       (H.state_json
          ~fields:
            [ "running", `True
            ; "context_tokens", `Number "180000"
            ; ( "goal"
              , Jsonaf.of_string
                  {|{"text":"all tests pass","status":"active","continuations":2,"max_continuations":20}|}
              )
            ]
          ()));
  H.event
    h
    {|{"event":"queue_update","steer":0,"follow_up":1,"steer_texts":[],"follow_up_texts":["and the docs"]}|};
  (* The context nearly full: the ring is hot and turns; the goal is a
     note. *)
  status ();
  H.text h ~selector:".status-notes";
  [%expect
    {|
    button "Context 90% full, $0.00: details"
    <div class="context-ring-anchor flex relative shrink-0">
    <button class="-my-1 [&.hot]:text-destructive [&.warm]:text-(--accent-orange) context-ring cursor-pointer flex focus-visible:ring-2 focus-visible:ring-ring h-9 hot hover:bg-accent in-[.open]:bg-accent narrow:-mx-0.5 narrow:-my-1.5 narrow:h-11 outline-none place-items-center relative rounded-full text-primary">
    Working
    (Goal 2/20)
    |}];
  (* The ring opens its card, Esc closes it; Details opens the session's. *)
  H.click h ~selector:".context-ring";
  H.text h ~selector:".context-card";
  H.key h "Escape";
  H.elements h ~selector:".context-ring-anchor";
  H.click h ~selector:".context-card .context-details";
  [%expect
    {|
    Toggle_context_card
    (Rpc (method_ usage_limits) (params ()) (tag Usage_loaded))
    Context 180k / 200k
    90% used · compacts at 160k (80%)
    This session $0.00
    Tokens 0 in · 0 out
    Status Working
    Reasoning Medium
    Mode Auto: never asks
    Model Claude Opus 5.5
    Branch main
    (Compact) (Details)
    Toggle_context_card
    <div class="context-ring-anchor flex relative shrink-0">
    Toggle_context_card
    (Run /session)
    (Focus dialog)
    (Rpc (method_ session_stats) (params ()) (tag Session_stats))
    |}];
  (* Waiting for the backend, the card says so; no ring yet. *)
  let h = H.connecting () in
  H.text h ~selector:".session-card";
  H.quiet h (fun () -> H.act h Toggle_sidebar);
  H.text h ~selector:".chat-chrome";
  [%expect
    {|
    (Sessions (Ctrl+B))
    (Session activity)
    (Files (Ctrl+Shift+F)) (Terminal (Ctrl+`)) (Review changes (Alt+R))
    (Settings (Ctrl+, or /settings))
    |}]
;;

(* From the host's menu ← → go along the composer's chips to the model's;
   in the model's menu they go along its rail of providers instead, and Tab
   goes on to the next chip, round to the host. *)
let%expect_test "← → and Tab go along the chips; ← → the model menu's rail" =
  let h = H.create () in
  let shown () =
    H.elements h ~selector:"#chip-popover";
    H.elements h ~selector:".model-rail-tab.on"
  in
  H.quiet h (fun () -> H.click h ~selector:".host-chip");
  H.quiet h (fun () -> H.key h "ArrowRight" ~target:Field);
  shown ();
  H.quiet h (fun () -> H.key h "ArrowRight" ~target:Field);
  shown ();
  H.quiet h (fun () -> H.key h "Tab" ~target:Field);
  shown ();
  [%expect
    {|
    (Open_chip Host)
    (Chip_step 1)
    <div class="bg-popover chip-popover loon menu-surface model-menu ring-1 ring-foreground/10 rounded-lg shadow-md text-popover-foreground">
    <button class="model-rail-tab on">
    (Model_menu_step 1)
    <div class="bg-popover chip-popover loon menu-surface model-menu ring-1 ring-foreground/10 rounded-lg shadow-md text-popover-foreground">
    <button class="favourites model-rail-tab on">
    (Chip_step 1)
    <div class="bg-popover chip-popover loon menu-surface ring-1 ring-foreground/10 rounded-lg shadow-md text-popover-foreground">
    |}]
;;
