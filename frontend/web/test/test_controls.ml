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
    Reasoning Opus 5.5
    (Low) (Medium Default ✓) (High) (Extra High) (Max)
    |}];
  (* Choosing a level: shown at once, waiting on the backend. *)
  H.click h ~selector:".reasoning-row" ~nth:3;
  H.key h "Escape" ~target:Field;
  controls h;
  [%expect
    {|
    (Set_thinking xhigh)
    (Rpc (method_ set_thinking) (params ((thinking xhigh))) (tag Thinking_set))
    (Focus popover-filter)
    Close_dialog
    (Focus editor)
    (backend)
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
    (Opus 5.5)
    Cycle_thinking
    (Expire_toast (id 0) (after_ms 2500))
    (Rpc (method_ set_thinking) (params ((thinking xhigh))) (tag Thinking_set))
    (backend)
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
    (DeepSeek Chat)
    |}];
  H.quiet h (fun () -> H.click h ~selector:".model-chip");
  H.text h ~selector:".model-reasoning";
  [%expect
    {|
    (Open_chip Model)
    Reasoning DeepSeek Chat
    This model does not reason.
    |}]
;;

let%expect_test
    "every approval mode, as the model menu's foot and the card name it"
  =
  List.iter
    [ "ask", false; "auto-edit", false; "auto", false; "ask", true ]
    ~f:(fun (mode, plan) ->
      let h =
        H.create
          ~state:
            (H.state_json
               ~fields:
                 [ "approval_mode", `String mode
                 ; ("plan_mode", if plan then `True else `False)
                 ]
               ())
          ()
      in
      H.text h ~selector:".context-card .mode-line";
      H.quiet h (fun () -> H.click h ~selector:".model-chip");
      H.elements h ~selector:".model-access-button";
      H.text h ~selector:".model-access-button");
  [%expect
    {|
    Mode Asks: edits & commands
    (Open_chip Model)
    <button class="model-access-button">
    (Ask first)
    Mode Asks: commands
    (Open_chip Model)
    <button class="model-access-button">
    (Auto-edit)
    Mode Auto: never asks
    (Open_chip Model)
    <button class="model-access-button never-asks">
    (Full access)
    Mode Plan mode
    (Open_chip Model)
    <button class="model-access-button">
    (Plan)
    |}]
;;

let%expect_test
    "the docked sidebar's card: status, host and branch; the panels' toggles \
     over the chat"
  =
  let h =
    H.create
      ~state:
        (H.state_json
           ~fields:
             [ "cwd", `String "/home/ada/projects/prigh/tui"
             ; "git_branch", `String "feature/narrow-top-bar"
             ; "plan_mode", `True
             ; "active_host", `String "backend"
             ; ( "hosts"
               , Jsonaf.of_string
                   {|[{"id":"backend","name":"desktop","cwd":"/home/ada/projects/prigh/tui"}]|}
               )
             ]
           ())
      ()
  in
  (* Above the account, at the foot of the sidebar; over the chat only the
     panels' toggles. *)
  H.elements h ~selector:".sidebar > *";
  H.elements h ~selector:".main > *";
  H.show h ~selector:".chat-frame > .chat-tools";
  [%expect
    {|
    <div class="flex gap-1 h-12 items-center narrow:h-14 px-2 shrink-0 sidebar-head">
    <div class="flex gap-0.5 items-center px-2 shrink-0 sidebar-actions">
    <div role="group" aria-label="Start a session" class="bg-background border border-border flex mx-2 my-1 rounded-lg session-start shrink-0">
    <Vdom.Node.none-widget class="">
    <div class="flex flex-1 flex-col gap-0.5 min-h-0 overflow-y-auto pb-2 px-2 sessions">
    <Vdom.Node.none-widget class="">
    <div class="flex flex-col gap-1 pb-2 px-2 sidebar-footer">
    <div class="chrome-anchor loon">
    <Vdom.Node.none-widget class="">
    <Vdom.Node.none-widget class="">
    <div class="chat-frame">
    <div class="toast-anchor">
    <Vdom.Node.none-widget class="">
    <footer class="composer">
    |}];
  H.show h ~selector:".session-card";
  [%expect {| |}];
  H.text h ~selector:".session-card";
  [%expect {| |}]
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
      <icon class="chevron"> </icon>
    </button>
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
    <icon class="chevron">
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
    (Files (Ctrl+Shift+F)) (Terminal (Ctrl+`)) (Review changes (Alt+R))
    (Settings (Ctrl+, or /settings))
    |}]
;;

let%expect_test "without the docked sidebar, the chrome floats over the chat" =
  let h =
    H.create
      ~state:
        (H.state_json
           ~fields:
             [ "cwd", `String "/home/ada/projects/prigh/tui"
             ; "git_branch", `String "main"
             ]
           ())
      ()
  in
  H.key h "b" ~ctrl:true;
  H.elements h ~selector:".session-card";
  H.elements h ~selector:".chat-tools";
  H.elements h ~selector:".main > *";
  H.show h ~selector:".chat-chrome";
  [%expect
    {|
    Toggle_sidebar
    <div class="chrome-anchor loon">
    <Vdom.Node.none-widget class="">
    <Vdom.Node.none-widget class="">
    <div class="chat-frame">
    <div class="toast-anchor">
    <Vdom.Node.none-widget class="">
    <footer class="composer">
    <div class="chat-chrome flex gap-2 h-12 items-center px-3 text-foreground">
      <button type="button"
              data-slot="button"
              data-variant="ghost"
              data-size="icon-sm"
              title="Sessions (Ctrl+B)"
              aria-label="Sessions"
              class="[&_svg:not([class*='size-'])]:size-4 [&_svg]:pointer-events-none [&_svg]:shrink-0 active:not-aria-[haspopup]:translate-y-px aria-expanded:bg-muted aria-expanded:text-foreground aria-invalid:border-destructive aria-invalid:ring-3 aria-invalid:ring-destructive/20 bg-clip-padding border border-transparent chrome-button dark:aria-invalid:border-destructive/50 dark:aria-invalid:ring-destructive/40 dark:hover:bg-muted/50 disabled:opacity-50 disabled:pointer-events-none focus-visible:border-ring focus-visible:ring-3 focus-visible:ring-ring/50 font-medium group/button hover:bg-muted hover:text-foreground in-data-[slot=button-group]:rounded-lg inline-flex items-center justify-center outline-none rounded-[min(var(--radius-md),12px)] rounded-lg select-none shrink-0 size-7 text-muted-foreground text-sm toggle-sidebar transition-all whitespace-nowrap"
              @on_click>
        <icon class="sidebar"> </icon>
      </button>
      <div class="chrome-center flex items-center min-w-0">
        <nav aria-label="breadcrumb" data-slot="breadcrumb" class="min-w-0 session-crumbs">
          <ol data-slot="breadcrumb-list"
              class="flex flex-nowrap gap-1.5 items-center text-muted-foreground text-sm wrap-break-word">
            <li data-slot="breadcrumb-item" class="gap-1 inline-flex items-center min-w-0">
              <span data-slot="breadcrumb-page"
                    role="link"
                    aria-disabled="true"
                    aria-current="page"
                    class="chrome-title-text font-normal text-foreground truncate"> New session </span>
            </li>
          </ol>
        </nav>
      </div>
      <div class="chrome-tools flex gap-2 items-center ml-auto">
        <div class="status-notes">
          <Vdom.Node.none-widget> </Vdom.Node.none-widget>
          <Vdom.Node.none-widget> </Vdom.Node.none-widget>
          <Vdom.Node.none-widget> </Vdom.Node.none-widget>
          <Vdom.Node.none-widget> </Vdom.Node.none-widget>
          <Vdom.Node.none-widget> </Vdom.Node.none-widget>
          <Vdom.Node.none-widget> </Vdom.Node.none-widget>
        </div>
        <div id="filter-anchor" class="flex gap-0.5 items-center panel-toggles">
          <button type="button"
                  data-slot="button"
                  data-variant="ghost"
                  data-size="icon-sm"
                  title="Files (Ctrl+Shift+F)"
                  aria-label="Files"
                  aria-expanded="false"
                  class="[&_svg:not([class*='size-'])]:size-4 [&_svg]:pointer-events-none [&_svg]:shrink-0 active:not-aria-[haspopup]:translate-y-px aria-expanded:bg-muted aria-expanded:text-foreground aria-invalid:border-destructive aria-invalid:ring-3 aria-invalid:ring-destructive/20 bg-clip-padding border border-transparent dark:aria-invalid:border-destructive/50 dark:aria-invalid:ring-destructive/40 dark:hover:bg-muted/50 disabled:opacity-50 disabled:pointer-events-none files-toggle focus-visible:border-ring focus-visible:ring-3 focus-visible:ring-ring/50 font-medium group/button hover:bg-muted hover:text-foreground in-data-[slot=button-group]:rounded-lg inline-flex items-center justify-center outline-none rounded-[min(var(--radius-md),12px)] rounded-lg select-none shrink-0 size-7 text-muted-foreground text-sm transition-all whitespace-nowrap"
                  @on_click>
            <icon class="folder"> </icon>
          </button>
          <button type="button"
                  data-slot="button"
                  data-variant="ghost"
                  data-size="icon-sm"
                  title="Terminal (Ctrl+`)"
                  aria-label="Terminal"
                  aria-expanded="false"
                  class="[&_svg:not([class*='size-'])]:size-4 [&_svg]:pointer-events-none [&_svg]:shrink-0 active:not-aria-[haspopup]:translate-y-px aria-expanded:bg-muted aria-expanded:text-foreground aria-invalid:border-destructive aria-invalid:ring-3 aria-invalid:ring-destructive/20 bg-clip-padding border border-transparent dark:aria-invalid:border-destructive/50 dark:aria-invalid:ring-destructive/40 dark:hover:bg-muted/50 disabled:opacity-50 disabled:pointer-events-none focus-visible:border-ring focus-visible:ring-3 focus-visible:ring-ring/50 font-medium group/button hover:bg-muted hover:text-foreground in-data-[slot=button-group]:rounded-lg inline-flex items-center justify-center outline-none rounded-[min(var(--radius-md),12px)] rounded-lg select-none shrink-0 size-7 terminal-toggle text-muted-foreground text-sm transition-all whitespace-nowrap"
                  @on_click>
            <icon class="panel_bottom"> </icon>
          </button>
          <button type="button"
                  data-slot="button"
                  data-variant="ghost"
                  data-size="icon-sm"
                  title="Review changes (Alt+R)"
                  aria-label="Review changes"
                  aria-expanded="false"
                  class="[&_svg:not([class*='size-'])]:size-4 [&_svg]:pointer-events-none [&_svg]:shrink-0 active:not-aria-[haspopup]:translate-y-px aria-expanded:bg-muted aria-expanded:text-foreground aria-invalid:border-destructive aria-invalid:ring-3 aria-invalid:ring-destructive/20 bg-clip-padding border border-transparent dark:aria-invalid:border-destructive/50 dark:aria-invalid:ring-destructive/40 dark:hover:bg-muted/50 disabled:opacity-50 disabled:pointer-events-none focus-visible:border-ring focus-visible:ring-3 focus-visible:ring-ring/50 font-medium group/button hover:bg-muted hover:text-foreground in-data-[slot=button-group]:rounded-lg inline-flex items-center justify-center outline-none review-toggle rounded-[min(var(--radius-md),12px)] rounded-lg select-none shrink-0 size-7 text-muted-foreground text-sm transition-all whitespace-nowrap"
                  @on_click>
            <icon class="review"> </icon>
          </button>
          <Vdom.Node.none-widget> </Vdom.Node.none-widget>
        </div>
        <button type="button"
                data-slot="button"
                data-variant="ghost"
                data-size="icon-sm"
                title="Settings (Ctrl+, or /settings)"
                aria-label="Settings"
                aria-haspopup="dialog"
                class="[&_svg:not([class*='size-'])]:size-4 [&_svg]:pointer-events-none [&_svg]:shrink-0 active:not-aria-[haspopup]:translate-y-px aria-expanded:bg-muted aria-expanded:text-foreground aria-invalid:border-destructive aria-invalid:ring-3 aria-invalid:ring-destructive/20 bg-clip-padding border border-transparent dark:aria-invalid:border-destructive/50 dark:aria-invalid:ring-destructive/40 dark:hover:bg-muted/50 disabled:opacity-50 disabled:pointer-events-none focus-visible:border-ring focus-visible:ring-3 focus-visible:ring-ring/50 font-medium group/button hover:bg-muted hover:text-foreground in-data-[slot=button-group]:rounded-lg inline-flex items-center justify-center narrow:size-11 outline-none rounded-[min(var(--radius-md),12px)] rounded-lg select-none settings-toggle shrink-0 size-7 text-muted-foreground text-sm transition-all whitespace-nowrap"
                @on_click>
          <icon class="gear"> </icon>
        </button>
      </div>
    </div>
    |}];
  H.text h ~selector:".chat-chrome";
  [%expect
    {|
    (Sessions (Ctrl+B))
    New session
    (Files (Ctrl+Shift+F)) (Terminal (Ctrl+`)) (Review changes (Alt+R))
    (Settings (Ctrl+, or /settings))
    |}];
  (* Its toggle brings the sidebar back, and the card with it. *)
  H.click h ~selector:".chat-chrome .toggle-sidebar";
  H.elements h ~selector:".chat-chrome";
  H.elements h ~selector:".session-card";
  [%expect
    {|
    Toggle_sidebar
    <div class="chat-chrome docked flex gap-2 h-12 items-center px-3 text-foreground">
    |}];
  (* A phone: the sidebar is a drawer, the chrome stays (under the drawer). *)
  H.quiet h (fun () -> H.act h (Set_narrow true));
  H.elements h ~selector:".chat-chrome";
  H.elements h ~selector:".session-card";
  H.quiet h (fun () -> H.act h Toggle_sidebar);
  H.elements h ~selector:".chat-chrome";
  H.elements h ~selector:".session-card";
  H.elements h ~selector:".main > [inert]";
  [%expect
    {|
    <div class="chat-chrome strip">
    <div class="chat-chrome strip">
    <div class="chrome-anchor">
    <div class="chat-frame">
    <footer class="composer">
    |}]
;;

let%expect_test
    "the composer in two tiers: the box with + and send; the chips under it"
  =
  let h = H.create () in
  H.elements h ~selector:".composer-stack > *";
  H.elements h ~selector:".composer-box > *";
  H.names h ~selector:".composer-row .btn";
  H.names h ~selector:".composer-tier .chip-button";
  [%expect
    {|
    <Vdom.Node.none-widget class="">
    <div class="composer-box">
    <Vdom.Node.none-widget class="">
    <Vdom.Node.none-widget class="">
    <Vdom.Node.none-widget class="">
    <Vdom.Node.none-widget class="">
    <div class="editor-wrap">
    <div class="composer-row">
    button "Add files or images" -- Add files or images (or paste, or drop them here)
    button "backend" -- Tools run on the backend (/host switches)
    button "Model: Claude Opus 5.5, Medium" -- Claude Opus 5.5, reasoning Medium: models, reasoning and access (Ctrl+L)
    button "Send" -- Send (Enter)
    |}];
  (* The +: a menu of what can go with the message. *)
  H.click h ~selector:".composer-plus .plus";
  H.text h ~selector:"#chip-popover";
  [%expect
    {|
    (Open_chip Attach)
    (Focus popover-list)
    Place_popover
    Add to your message or paste, or drop
    Files… uploaded to the tool host; the agent gets their paths
    Images… shown to the model; draw on it before sending
    Enter chooses, Esc closes
    |}];
  H.key h "ArrowDown" ~target:Field;
  H.key h "Enter" ~target:Field;
  [%expect
    {|
    (Dialog_move 1)
    Dialog_accept
    (Focus editor)
    Pick_images
    |}];
  H.click h ~selector:".composer-plus .plus";
  H.quiet h (fun () -> H.key h "Enter" ~target:Field);
  [%expect
    {|
    (Open_chip Attach)
    (Focus popover-list)
    Place_popover
    Dialog_accept
    |}];
  (* The model's chip opens its menu. *)
  H.click h ~selector:".model-chip";
  H.text h ~selector:"#chip-popover .popover-search";
  H.key h "Escape" ~target:Field;
  [%expect
    {|
    (Open_chip Model)
    (Focus popover-filter)
    Place_popover
    []
    Close_dialog
    (Focus editor)
    |}];
  (* Running with nothing typed: the disc stops; typing, it steers. *)
  H.event
    h
    (sprintf
       {|{"event":"state","state":%s}|}
       (H.state_json ~fields:[ "running", `True ] ()));
  H.names h ~selector:".composer-row .send";
  H.type_ h "also this";
  H.names h ~selector:".composer-row .btn";
  [%expect
    {|
    button "Add files or images" -- Add files or images (or paste, or drop them here)
    button "backend" -- Tools run on the backend (/host switches)
    button "Model: Claude Opus 5.5, Medium" -- Claude Opus 5.5, reasoning Medium: models, reasoning and access (Ctrl+L)
    button "Stop" -- Stop (Esc)
    button "Steer" -- Steer (Enter)
    |}];
  (* Nothing else is left under the box. *)
  H.elements h ~selector:".composer .status";
  H.elements h ~selector:".composer .notify";
  [%expect {| |}]
;;

let%expect_test
    "each chip's menu has its command's choices, and owns the keyboard"
  =
  let h = H.create () in
  List.iter
    [ ".model-chip", "/model"; ".host-chip", "/host" ]
    ~f:(fun (chip, command) ->
      H.quiet h (fun () -> H.click h ~selector:chip);
      let clicked = (H.model h).dialog in
      H.quiet h (fun () -> H.key h "Escape" ~target:Field);
      H.quiet h (fun () -> H.act h (Run command));
      let items = function
        | Some (Dialog.Picker { picker; _ } | Popover { picker; _ }) ->
          Some (List.map (Picker.visible picker) ~f:(fun i -> i.id))
        | _ -> None
      in
      (* The model's menu leaves out the legacy models /model still has. *)
      printf
        "%s: %s, of the choices of %s: %b\n"
        chip
        (match clicked with
         | Some (Popover { chip; _ }) ->
           Sexp.to_string [%sexp (chip : Chip.t)] ^ "'s menu"
         | _ -> "no menu")
        command
        (match items clicked, items (H.model h).dialog with
         | Some menu, Some all ->
           List.for_all menu ~f:(fun id ->
             String.equal id App.more_id || List.mem all id ~equal:String.equal)
         | _ -> false);
      H.quiet h (fun () -> H.key h "Escape" ~target:Field));
  [%expect
    {|
    (Open_chip Model)
    Close_dialog
    .model-chip: Model's menu, of the choices of /model: true
    Close_dialog
    (Open_chip Host)
    Close_dialog
    .host-chip: Host's menu, of the choices of /host: true
    Close_dialog
    |}];
  (* Typing filters the models (fuzzily), Enter takes the choice, Esc leaves
     it as it was. *)
  H.click h ~selector:".model-chip";
  H.input h ~selector:"#popover-filter" "sonet";
  H.text h ~selector:".popover-items";
  H.key h "Enter" ~target:Field;
  H.elements h ~selector:"#chip-popover";
  controls h;
  [%expect
    {|
    (Open_chip Model)
    (Focus popover-filter)
    Place_popover
    (Picker_query sonet)
    Claude Sonnet 5 Anthropic Alt+1 (Star: into the favourites (Alt+F))
    Dialog_accept
    (Focus editor)
    (Rpc (method_ set_model) (params ((model anthropic/claude-sonnet-5)))
     (tag Model_set))
    (backend)
    (Sonnet 5)
    |}];
  (* Until the backend has it the chip waits, not opening. *)
  H.click h ~selector:".model-chip";
  H.show h ~selector:".model-chip";
  [%expect
    {|
    <button type="button"
            title="Switching to Sonnet 5…"
            disabled=""
            aria-busy="true"
            class="awaiting btn chip-button model-chip"
            @on_click>
      <span aria-hidden="true" class="lamp"> </span>
      <span class="chip-label"> Sonnet 5 </span>
    </button>
    |}];
  (* The access mode is in the model menu's foot: its own menu. Esc closes
     that, then the model's, unchanged. *)
  let h = H.create () in
  H.click h ~selector:".model-chip";
  H.click h ~selector:".model-access-button";
  H.text h ~selector:".model-access-menu";
  H.key h "Escape" ~target:Page;
  H.elements h ~selector:".model-access-menu";
  H.elements h ~selector:"#chip-popover";
  H.key h "Escape" ~target:Page;
  H.elements h ~selector:"#chip-popover";
  H.text h ~selector:".context-card .mode-line";
  [%expect
    {|
    (Open_chip Model)
    (Focus popover-filter)
    Place_popover
    Model_menu_access
    (Ask first Asks: edits & commands) (Auto-edit Asks: commands) (Smart Smart: a model decides) (Full access Auto: never asks ✓) (Plan Plan mode) (Chat Chat: no tool host)
    Close_dialog
    <div class="bg-popover chip-popover loon menu-surface model-menu ring-1 ring-foreground/10 rounded-lg shadow-md text-popover-foreground">
    Close_dialog
    (Focus editor)
    Mode Auto: never asks
    |}];
  (* Clicking a mode takes it. *)
  H.click h ~selector:".model-chip";
  H.click h ~selector:".model-access-button";
  H.click h ~selector:".model-access-item" ~nth:1;
  H.text h ~selector:".model-access-button";
  [%expect
    {|
    (Open_chip Model)
    (Focus popover-filter)
    Place_popover
    Model_menu_access
    Model_menu_access
    (Set_mode ((approval Auto_edit) (plan false) (chat false)))
    (Rpc (method_ set_mode)
     (params ((approval_mode auto-edit) (plan_mode false) (chat_mode false)))
     (tag
      (Mode_set
       "Mode: auto-edit (file edits run; bash, job_input and MCP tools ask first)")))
    (Focus popover-filter)
    (Auto-edit)
    |}]
;;

let%expect_test
    "the model's menu: under each provider, the context window; filtered, best \
     first"
  =
  let h = H.create () in
  H.key h "l" ~ctrl:true;
  H.text h ~selector:"#chip-popover";
  H.show h ~selector:".popover-item.selected";
  [%expect
    {|
    (Open_chip Model)
    (Focus popover-filter)
    Place_popover
    (Favourites)
    (Anthropic)
    []
    Anthropic
    Claude Opus 5.5 Alt+1 (Star: into the favourites (Alt+F)) ✓
    Claude Sonnet 5 Alt+2 (Star: into the favourites (Alt+F))
    Reasoning Opus 5.5
    (Low) (Medium Default ✓) (High) (Extra High) (Max)
    ↑ ↓ models · ← → providers · Enter switches · Esc closes
    (Full access)
    |}];
  H.input h ~selector:"#popover-filter" "chat";
  H.text h ~selector:".popover-items";
  [%expect
    {|
    (Picker_query chat)
    Claude Opus 5.5 Anthropic Alt+1 (Star: into the favourites (Alt+F)) ✓
    Claude Sonnet 5 Anthropic Alt+2 (Star: into the favourites (Alt+F))
    |}];
  H.input h ~selector:"#popover-filter" "zz";
  H.text h ~selector:".popover-empty";
  [%expect
    {|
    (Picker_query zz)
    Nothing matches “zz”: Backspace widens the search.
    |}];
  (* Emptied, the highlight is back on the current model. *)
  H.input h ~selector:"#popover-filter" "";
  H.text h ~selector:".popover-item.selected";
  [%expect {| (Picker_query "") |}];
  (* Ctrl+L again closes it. *)
  H.key h "l" ~ctrl:true ~target:Field;
  H.elements h ~selector:"#chip-popover";
  [%expect
    {|
    (Open_chip Model)
    (Focus editor)
    |}]
;;

let%expect_test
    "one chip's menu at a time: ← → and Tab go along the chips, a click on \
     another opens its, on the same one or beside the menu closes it"
  =
  let h = H.create () in
  let shown () =
    match (H.model h).dialog with
    | Some (Popover { chip; _ }) -> print_s [%sexp (chip : Chip.t)]
    | Some _ -> print_endline "another dialog"
    | None -> print_endline "closed"
  in
  H.click h ~selector:".model-chip";
  H.key h "ArrowRight" ~target:Field;
  shown ();
  H.key h "ArrowRight" ~target:Page;
  shown ();
  H.key h "ArrowRight" ~target:Page;
  shown ();
  H.key h "ArrowLeft" ~target:Field;
  shown ();
  H.key h "Tab" ~target:Page;
  shown ();
  H.key h "Tab" ~shift:true ~target:Page;
  shown ();
  H.key h "Tab" ~target:Page;
  H.key h "Tab" ~target:Page;
  shown ();
  [%expect
    {|
    (Open_chip Model)
    (Focus popover-filter)
    Place_popover
    (Model_menu_step 1)
    Model
    (Model_menu_step 1)
    Model
    (Model_menu_step 1)
    Model
    (Model_menu_step -1)
    Model
    (Chip_step 1)
    (Focus popover-filter)
    Place_popover
    Host
    (Chip_step -1)
    (Focus popover-filter)
    Place_popover
    Model
    (Chip_step 1)
    (Focus popover-filter)
    Place_popover
    (Chip_step 1)
    (Focus popover-filter)
    Place_popover
    Model
    |}];
  (* In the model's filter, once something is typed, ← → move the caret. *)
  H.key h "Escape" ~target:Field;
  H.click h ~selector:".model-chip";
  H.input h ~selector:"#popover-filter" "gp";
  H.key h "ArrowLeft" ~target:Field;
  shown ();
  [%expect
    {|
    Close_dialog
    (Focus editor)
    (Open_chip Model)
    (Focus popover-filter)
    Place_popover
    (Picker_query gp)
    (browser default)
    Model
    |}];
  (* Only the open chip says so; the other chips stay live, the rest of the
     composer is inert, under the menu. The chips are lifted over the
     menu's backdrop (menu-open) only while it is open: the rest of the
     time, what covers the page covers them too. *)
  H.names h ~selector:".chip-button[aria-expanded=true]";
  H.elements h ~selector:".composer [inert]";
  H.elements h ~selector:".composer-controls";
  H.elements h ~selector:".chip-anchor";
  [%expect
    {|
    button "Model: Claude Opus 5.5, Medium" -- Claude Opus 5.5, reasoning Medium: models, reasoning and access (Ctrl+L)
    <div class="editor-wrap">
    <div class="context-ring-anchor flex relative shrink-0">
    <div class="composer-buttons">
    <div class="flex gap-0.5 in-[.app:not(.narrow)]:-mt-1.5 in-[.app:not(.narrow)]:bg-card/50 in-[.app:not(.narrow)]:border in-[.app:not(.narrow)]:border-border in-[.app:not(.narrow)]:border-t-0 in-[.app:not(.narrow)]:min-h-[34px] in-[.app:not(.narrow)]:mx-3.5 in-[.app:not(.narrow)]:pl-2 in-[.app:not(.narrow)]:pr-1.5 in-[.app:not(.narrow)]:py-0.5 in-[.app:not(.narrow)]:relative in-[.app:not(.narrow)]:rounded-b-[14px] items-center min-h-11 min-w-0 narrow:in-[.fresh]:order-first narrow:in-[.fresh]:pb-1 narrow:in-[.fresh]:px-0.5 text-[13px] text-muted-foreground tray">
    <div class="composer-controls menu-open">
    <div class="attach-menu chip-anchor">
    <div class="chip-anchor host">
    <div class="chip-anchor model open">
    |}];
  H.click h ~selector:".host-chip";
  shown ();
  H.click h ~selector:".host-chip";
  shown ();
  H.click h ~selector:".model-chip";
  H.click h ~selector:".popover-backdrop";
  shown ();
  H.elements h ~selector:".composer-controls";
  [%expect
    {|
    (Open_chip Host)
    (Focus popover-filter)
    Place_popover
    Host
    (Open_chip Host)
    (Focus editor)
    closed
    (Open_chip Model)
    (Focus popover-filter)
    Place_popover
    Close_dialog
    (Focus editor)
    closed
    <div class="composer-controls">
    |}];
  ()
;;

(* A phone: the menu is as wide as the composer (style.css); what it shows
   is the same. *)
let%expect_test "narrow: the same menu" =
  let h = H.create () in
  H.quiet h (fun () -> H.act h (Set_narrow true));
  H.click h ~selector:".composer-plus .plus";
  H.text h ~selector:"#chip-popover";
  H.names h ~selector:"#chip-popover";
  H.names h ~selector:"#chip-popover [role]";
  [%expect
    {|
    (Open_chip Attach)
    (Focus popover-list)
    Place_popover
    Add to your message or paste, or drop
    Files… uploaded to the tool host; the agent gets their paths
    Images… shown to the model; draw on it before sending
    Enter chooses, Esc closes
    [dialog] div "Add to your message"
    [listbox] div "Add to your message"
    [option] div "Files\226\128\166 uploaded to the tool host; the agent gets their paths"
    [option] div "Images\226\128\166 shown to the model; draw on it before sending"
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
    <button class="-my-1 [&.hot]:text-destructive [&.warm]:text-(--accent-orange) context-ring cursor-pointer focus-visible:ring-2 focus-visible:ring-ring grid hover:bg-accent in-[.open]:bg-accent narrow:-mx-0.5 narrow:-my-1.5 narrow:size-11 outline-none place-items-center relative rounded-full size-9 text-primary warm">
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
    <button class="-my-1 [&.hot]:text-destructive [&.warm]:text-(--accent-orange) context-ring cursor-pointer focus-visible:ring-2 focus-visible:ring-ring grid hot hover:bg-accent in-[.open]:bg-accent narrow:-mx-0.5 narrow:-my-1.5 narrow:size-11 outline-none place-items-center relative rounded-full size-9 text-primary">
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
    (Files (Ctrl+Shift+F)) (Terminal (Ctrl+`)) (Review changes (Alt+R))
    (Settings (Ctrl+, or /settings))
    |}]
;;

(* A phone: the same chips, with the short names CSS shows (style.css's
   container queries), and the status beside the title. *)
let%expect_test
    "narrow: the chips' short names, the placeholder without a tooltip"
  =
  let h = H.create () in
  H.quiet h (fun () -> H.act h (Set_narrow true));
  H.elements h ~selector:".app";
  H.show h ~selector:".model-chip";
  H.show h ~selector:"#editor";
  [%expect
    {|
    <div class="app narrow">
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
