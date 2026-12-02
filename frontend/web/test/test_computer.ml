open! Core
module H = Harness

(* The [computer] tool: the agent driving the user's screen. Its card says
   what it did and shows the screen after, the point marked; while a run
   drives the screen, a strip over the composer says whose, with Stop. *)

let png = "iVBORw0KGgo="

let call ?(id = "c1") arguments =
  sprintf
    {|{"id":"%s","name":"computer","arguments":%s}|}
    id
    (Jsonaf.to_string (`String arguments))
;;

let tool_end ?id ?(is_error = false) ?(images = true) arguments text =
  sprintf
    {|{"type":"event","event":"tool_end","call":%s,"result":{"role":"tool_result","tool_call_id":"%s","tool_name":"computer","text":%s,"is_error":%b%s}}|}
    (call ?id arguments)
    (Option.value id ~default:"c1")
    (Jsonaf.to_string (`String text))
    is_error
    (if images
     then sprintf {|,"images":[{"mime_type":"image/png","data":"%s"}]|} png
     else "")
;;

let shot action = sprintf "%s\ncursor at (640, 312)\nscreenshot 1280×800" action

let%expect_test
    "the card: the action, the screen after it with the point marked"
  =
  Chat_harness.show
    ~selector:".tool"
    (Chat_harness.chat
       [ tool_end
           {|{"action":"click","x":640,"y":312}|}
           (shot "click (640, 312) → (1280, 624) on the screen")
       ; tool_end
           ~id:"c2"
           {|{"action":"type","text":"hello"}|}
           (shot "typed 5 characters")
       ; tool_end
           ~id:"c3"
           ~images:false
           {|{"action":"wait","seconds":2}|}
           "waited 2s"
       ; tool_end
           ~id:"c4"
           ~is_error:true
           ~images:false
           {|{"action":"key","combo":"ctrl+t"}|}
           "[interrupted] you moved the mouse: stopped (computer use paused \
            until the next prompt)"
       ]);
  [%expect
    {|
    <div data-slot="collapsible" data-state="open" class="ok open tool tool-computer">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c1#open"
              aria-expanded="true"
              class="tool-head">
        <span title="Done" role="img" aria-label="Done" class="done mark">
          <icon class="check"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="target"> </icon>
        </span>
        <span class="name"> computer </span>
        <span class="arg"> click (640, 312) </span>
        <span class="chip"> 1280×800 </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div data-viewer-group="" class="screen">
          <button type="button"
                  title="[image: image/png, 8 B]"
                  aria-label="View the screenshot, [image: image/png, 8 B]"
                  data-viewer=""
                  class="image screen-shot">
            <img src="data:image/png;base64,iVBORw0KGgo="
                 alt="the screen after the action"
                 class="thumb"/>
            <span aria-hidden="true" class="screen-mark" style={ top: 39.000%; left: 50.000%; }> </span>
          </button>
        </div>
        <span class="caption"> click (640, 312) → (1280, 624) on the screen
    cursor at (640, 312) </span>
      </div>
    </div>
    <div data-slot="collapsible" data-state="open" class="ok open tool tool-computer">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c2#open"
              aria-expanded="true"
              class="tool-head">
        <span title="Done" role="img" aria-label="Done" class="done mark">
          <icon class="check"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="target"> </icon>
        </span>
        <span class="name"> computer </span>
        <span class="arg"> type “hello” </span>
        <span class="chip"> 1280×800 </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div data-viewer-group="" class="screen">
          <button type="button"
                  title="[image: image/png, 8 B]"
                  aria-label="View the screenshot, [image: image/png, 8 B]"
                  data-viewer=""
                  class="image screen-shot">
            <img src="data:image/png;base64,iVBORw0KGgo="
                 alt="the screen after the action"
                 class="thumb"/>
          </button>
        </div>
        <span class="caption"> typed 5 characters
    cursor at (640, 312) </span>
      </div>
    </div>
    <div data-slot="collapsible" data-state="open" class="ok open tool tool-computer">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c3#open"
              aria-expanded="true"
              class="tool-head">
        <span title="Done" role="img" aria-label="Done" class="done mark">
          <icon class="check"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="target"> </icon>
        </span>
        <span class="name"> computer </span>
        <span class="arg"> wait 2s </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <span class="caption"> waited 2s </span>
      </div>
    </div>
    <div data-slot="collapsible" data-state="open" class="error open tool tool-computer">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c4#open"
              aria-expanded="true"
              class="tool-head">
        <span title="Failed" role="img" aria-label="Failed" class="failed mark">
          <icon class="cross"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="target"> </icon>
        </span>
        <span class="name"> computer </span>
        <span class="arg"> key ctrl+t </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div class="error output">
          <pre>
            [interrupted] you moved the mouse: stopped (computer use paused until the next prompt)
          </pre>
        </div>
      </div>
    </div>
    |}]
;;

let%expect_test "while streaming: the action so far, running" =
  Chat_harness.show
    ~selector:".tool"
    (Chat_harness.chat
       ~running:true
       [ {|{"type":"event","event":"tool_start","call":{"id":"c1","name":"computer","arguments":"{\"action\":\"scroll\",\"x\":10,\"y\":20,\"dy\":3}"}}|}
       ]);
  [%expect
    {|
    <div class="running tool tool-computer">
      <div class="tool-head">
        <span aria-hidden="true" class="lamp"> </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="target"> </icon>
        </span>
        <span class="name"> computer </span>
        <span class="arg"> scroll ↓3 at (10, 20) </span>
      </div>
    </div>
    |}]
;;

let running = sprintf {|{"event":"state","state":%s}|}

let state ?(control = true) ~running () =
  H.state_json
    ~fields:
      [ ("running", if running then `True else `False)
      ; ("computer_control", if control then `String "laptop" else `Null)
      ; "active_host", `String "host-1"
      ; ( "hosts"
        , Jsonaf.of_string
            {|[{"id":"host-1","name":"laptop","cwd":"/work","session_id":"s1","session_name":null,"computer":{"backend":"wlroots","detail":"Hyprland","platform":"linux","width":2560,"height":1600,"scale":2.0,"scaled_width":1280,"scaled_height":800}}]|}
        )
      ]
    ()
;;

let%expect_test
    "the banner: while the user allows prigh to control the screen; Stop \
     aborts the run"
  =
  let h = H.create () in
  let banner () = H.text h ~selector:".computer-banner" in
  (* Running, still asking (or never asked): no banner. *)
  H.quiet h (fun () ->
    H.event h (running (state ~control:false ~running:true ()));
    H.event
      h
      {|{"event":"message_end","message":{"role":"assistant","content":[{"type":"tool_call","id":"c1","name":"computer","arguments":"{\"action\":\"key\",\"combo\":\"ctrl+t\"}"}],"stop_reason":{"type":"tool_use"},"usage":{"input":0,"output":0,"cache_read":0},"model":"m"}}|});
  banner ();
  [%expect {| |}];
  (* Allowed. *)
  H.quiet h (fun () -> H.event h (running (state ~running:true ())));
  banner ();
  [%expect {| prigh is controlling laptop (Stop) |}];
  H.names h ~selector:".computer-banner button";
  [%expect {| button "Stop" -- Stop the agent (Esc) |}];
  H.click h ~selector:".computer-banner-stop";
  [%expect
    {|
    Abort
    (Rpc (method_ abort) (params ()) (tag Restored))
    |}];
  (* The run ended, and with it control. *)
  H.quiet h (fun () ->
    H.event h (running (state ~control:false ~running:false ())));
  banner ();
  [%expect {| |}];
  (* A stale grant on an idle session shows nothing either. *)
  H.quiet h (fun () -> H.event h (running (state ~running:false ())));
  banner ();
  [%expect {| |}]
;;

let config_json ?(monitor = None) ~stop_on_input ~stop_keybind () =
  Jsonaf.to_string
    (`Object
        [ "scoped_models", `Array []
        ; ("computer_stop_on_input", if stop_on_input then `True else `False)
        ; ( "computer_stop_keybind"
          , Option.value_map stop_keybind ~default:`Null ~f:(fun s -> `String s)
          )
        ; ( "computer_monitor"
          , Option.value_map monitor ~default:`Null ~f:(fun s -> `String s) )
        ])
;;

let%expect_test
    "Settings -> Sessions -> Computer use: toggle, keybind validation, clear, \
     reset"
  =
  let h = H.create () in
  H.quiet h (fun () ->
    H.act h Open_settings;
    H.act h (Settings_section Sessions));
  let show_rows () =
    H.text h ~selector:".setting.computer-stop-on-input";
    H.text h ~selector:".setting.computer-stop-keybind"
  in
  show_rows ();
  H.elements h ~selector:"#computer-stop-keybind";
  H.elements h ~selector:".computer-stop-keybind-reset";
  [%expect
    {|
    Stop on mouse or keyboard input
    Pause computer use if you move the mouse or press a key. Turn off to let it keep going while you use your machine.
    (Keep computer use running while you use your machine)
    Stop keybind
    Global keybind that always stops computer use, even when stop-on-input is off.
    [Ctrl+Shift+Escape] (Reset)
    <input class="aria-invalid:border-destructive aria-invalid:ring-3 aria-invalid:ring-destructive/20 bg-transparent border border-input computer-stop-keybind-input dark:aria-invalid:border-destructive/50 dark:aria-invalid:ring-destructive/40 dark:bg-input/30 dark:disabled:bg-input/80 disabled:bg-input/50 disabled:cursor-not-allowed disabled:opacity-50 disabled:pointer-events-none file:bg-transparent file:border-0 file:font-medium file:h-6 file:inline-flex file:text-foreground file:text-sm focus-visible:border-ring focus-visible:ring-3 focus-visible:ring-ring/50 font-mono h-8 md:text-sm min-w-0 narrow:h-11 narrow:min-h-11 narrow:text-base outline-none placeholder:text-muted-foreground px-2.5 py-1 rounded-lg text-[13px] transition-colors w-[200px]">
    <button class="btn computer-stop-keybind-reset ghost narrow:min-h-11 narrow:min-w-11 small">
    |}];
  (* Toggle stop-on-input off. *)
  H.click h ~selector:".setting.computer-stop-on-input .switch";
  H.reply
    h
    "set_config"
    (config_json
       ~stop_on_input:false
       ~stop_keybind:(Some "Ctrl+Shift+Escape")
       ());
  H.text h ~selector:".setting.computer-stop-on-input";
  [%expect
    {|
    (Set_computer_stop_on_input false)
    (Rpc (method_ set_config)
     (params ((config ((computer_stop_on_input false)))))
     (tag (Config_saved "Computer use keeps running on mouse or keyboard input")))
    (Expire_toast (id 0) (after_ms 3620))
    Stop on mouse or keyboard input
    Pause computer use if you move the mouse or press a key. Turn off to let it keep going while you use your machine.
    (Pause computer use on mouse or keyboard input)
    |}];
  (* Type a valid keybind (lowercase/alias) -> canonicalised and saved. *)
  H.input h ~selector:"#computer-stop-keybind" "alt+f12";
  H.reply
    h
    "set_config"
    (config_json ~stop_on_input:false ~stop_keybind:(Some "Alt+F12") ());
  H.text h ~selector:".setting.computer-stop-keybind";
  [%expect
    {|
    (Computer_stop_keybind_input alt+f12)
    Computer_stop_keybind_commit
    (Rpc (method_ set_config)
     (params ((config ((computer_stop_keybind Alt+F12)))))
     (tag (Config_saved "Computer use stop keybind: Alt+F12")))
    (Expire_toast (id 1) (after_ms 2860))
    Stop keybind
    Global keybind that always stops computer use, even when stop-on-input is off.
    [Alt+F12] (Reset)
    |}];
  (* Type an invalid keybind -> inline error, no RPC. *)
  H.input h ~selector:"#computer-stop-keybind" "Ctrl+Bogus";
  H.text h ~selector:".setting.computer-stop-keybind";
  H.elements h ~selector:"#computer-stop-keybind[aria-invalid='true']";
  [%expect
    {|
    (Computer_stop_keybind_input Ctrl+Bogus)
    Computer_stop_keybind_commit
    Stop keybind
    Global keybind that always stops computer use, even when stop-on-input is off. Unknown key “Bogus”: use modifiers (Ctrl, Shift, Alt, Super) and a key (A–Z, 0–9, Escape, F1–F12, Space, Tab, Enter, Backspace, Pause, Break, End, Home, Delete, Insert, ScrollLock).
    [Ctrl+Bogus] (Reset)
    <input class="aria-invalid:border-destructive aria-invalid:ring-3 aria-invalid:ring-destructive/20 bg-transparent border border-input computer-stop-keybind-input dark:aria-invalid:border-destructive/50 dark:aria-invalid:ring-destructive/40 dark:bg-input/30 dark:disabled:bg-input/80 disabled:bg-input/50 disabled:cursor-not-allowed disabled:opacity-50 disabled:pointer-events-none file:bg-transparent file:border-0 file:font-medium file:h-6 file:inline-flex file:text-foreground file:text-sm focus-visible:border-ring focus-visible:ring-3 focus-visible:ring-ring/50 font-mono h-8 md:text-sm min-w-0 narrow:h-11 narrow:min-h-11 narrow:text-base outline-none placeholder:text-muted-foreground px-2.5 py-1 rounded-lg text-[13px] transition-colors w-[200px]">
    |}];
  (* Clear the input -> disables keybind (sends null). *)
  H.input h ~selector:"#computer-stop-keybind" "";
  H.reply
    h
    "set_config"
    (config_json ~stop_on_input:false ~stop_keybind:None ());
  H.text h ~selector:".setting.computer-stop-keybind";
  [%expect
    {|
    (Computer_stop_keybind_input "")
    Computer_stop_keybind_commit
    (Rpc (method_ set_config) (params ((config ((computer_stop_keybind null)))))
     (tag (Config_saved "Computer use stop keybind disabled")))
    (Expire_toast (id 2) (after_ms 2860))
    Stop keybind
    Global keybind that always stops computer use, even when stop-on-input is off. Off: no stop keybind. Type one like Ctrl+Shift+Escape, or reset to restore the default.
    [] (Reset)
    |}];
  (* Click Reset -> restores Ctrl+Shift+Escape. *)
  H.click h ~selector:".computer-stop-keybind-reset";
  H.reply
    h
    "set_config"
    (config_json
       ~stop_on_input:false
       ~stop_keybind:(Some "Ctrl+Shift+Escape")
       ());
  H.text h ~selector:".setting.computer-stop-keybind";
  [%expect
    {|
    Computer_stop_keybind_reset
    (Rpc (method_ set_config)
     (params ((config ((computer_stop_keybind Ctrl+Shift+Escape)))))
     (tag (Config_saved "Computer use stop keybind: Ctrl+Shift+Escape")))
    (Expire_toast (id 3) (after_ms 3260))
    Stop keybind
    Global keybind that always stops computer use, even when stop-on-input is off.
    [Ctrl+Shift+Escape] (Reset)
    |}]
;;

let%expect_test
    "Settings -> Sessions -> Computer use -> Monitor: input, quick-pick chips, \
     PipeWire ask, reset"
  =
  let h = H.create () in
  H.quiet h (fun () ->
    H.event
      h
      (running
         (H.state_json
            ~fields:
              [ "active_host", `String "host-1"
              ; ( "hosts"
                , Jsonaf.of_string
                    {|[{"id":"host-1","name":"laptop","cwd":"/work","session_id":"s1","session_name":null,"computer":{"backend":"wlroots","detail":"Hyprland","platform":"linux","width":2560,"height":1440,"scale":2.0,"scaled_width":1280,"scaled_height":720,"monitors":[{"name":"DP-1","width":2560,"height":1440,"scale":2.0,"primary":true},{"name":"HDMI-A-1","width":1920,"height":1080,"scale":1.0,"primary":false}]}}]|}
                )
              ]
            ()));
    H.act h Open_settings;
    H.act h (Settings_section Sessions));
  H.text h ~selector:".setting.computer-monitor";
  H.elements h ~selector:"#computer-monitor";
  H.elements h ~selector:".computer-monitor-chip";
  [%expect
    {|
    Monitor
    Which monitor computer use controls: output name (e.g. DP-1), 1-based index (e.g. 2), or "ask" for the PipeWire picker. Leave blank for auto.
    [] (Reset)
    (Auto) (DP-1 (2560×1440, primary)) (HDMI-A-1 (1920×1080)) (Pick via PipeWire (ask))
    <input class="aria-invalid:border-destructive aria-invalid:ring-3 aria-invalid:ring-destructive/20 bg-transparent border border-input computer-monitor-input dark:aria-invalid:border-destructive/50 dark:aria-invalid:ring-destructive/40 dark:bg-input/30 dark:disabled:bg-input/80 disabled:bg-input/50 disabled:cursor-not-allowed disabled:opacity-50 disabled:pointer-events-none file:bg-transparent file:border-0 file:font-medium file:h-6 file:inline-flex file:text-foreground file:text-sm focus-visible:border-ring focus-visible:ring-3 focus-visible:ring-ring/50 font-mono h-8 md:text-sm min-w-0 narrow:h-11 narrow:min-h-11 narrow:text-base outline-none placeholder:text-muted-foreground px-2.5 py-1 rounded-lg text-[13px] transition-colors w-[200px]">
    <button class="btn chip-button computer-monitor-chip computer-monitor-chip-auto narrow:min-h-11 primary small">
    <button class="btn chip-button computer-monitor-chip computer-monitor-chip-output ghost narrow:min-h-11 small">
    <button class="btn chip-button computer-monitor-chip computer-monitor-chip-output ghost narrow:min-h-11 small">
    <button class="btn chip-button computer-monitor-chip computer-monitor-chip-ask ghost narrow:min-h-11 small">
    |}];
  (* Click advertised monitor chip DP-1. *)
  H.click h ~selector:".computer-monitor-chip-output";
  H.reply
    h
    "set_config"
    (config_json
       ~stop_on_input:true
       ~stop_keybind:(Some "Ctrl+Shift+Escape")
       ~monitor:(Some "DP-1")
       ());
  H.text h ~selector:".setting.computer-monitor";
  [%expect
    {|
    (Set_computer_monitor (DP-1))
    (Rpc (method_ set_config) (params ((config ((computer_monitor DP-1)))))
     (tag (Config_saved "Computer use monitor: DP-1")))
    (Expire_toast (id 0) (after_ms 2540))
    Monitor
    Which monitor computer use controls: output name (e.g. DP-1), 1-based index (e.g. 2), or "ask" for the PipeWire picker. Leave blank for auto.
    [DP-1] (Reset)
    (Auto) (DP-1 (2560×1440, primary)) (HDMI-A-1 (1920×1080)) (Pick via PipeWire (ask))
    |}];
  (* Click PipeWire (ask) chip. *)
  H.click h ~selector:".computer-monitor-chip-ask";
  H.reply
    h
    "set_config"
    (config_json
       ~stop_on_input:true
       ~stop_keybind:(Some "Ctrl+Shift+Escape")
       ~monitor:(Some "ask")
       ());
  H.text h ~selector:".setting.computer-monitor";
  [%expect
    {|
    (Set_computer_monitor (ask))
    (Rpc (method_ set_config) (params ((config ((computer_monitor ask)))))
     (tag (Config_saved "Computer use monitor: ask")))
    (Expire_toast (id 1) (after_ms 2500))
    Monitor
    Which monitor computer use controls: output name (e.g. DP-1), 1-based index (e.g. 2), or "ask" for the PipeWire picker. Leave blank for auto.
    [ask] (Reset)
    (Auto) (DP-1 (2560×1440, primary)) (HDMI-A-1 (1920×1080)) (Pick via PipeWire (ask))
    |}];
  (* Type a custom 1-based index into the text input. *)
  H.input h ~selector:"#computer-monitor" " 2 ";
  H.reply
    h
    "set_config"
    (config_json
       ~stop_on_input:true
       ~stop_keybind:(Some "Ctrl+Shift+Escape")
       ~monitor:(Some "2")
       ());
  H.text h ~selector:".setting.computer-monitor";
  [%expect
    {|
    (Computer_monitor_input " 2 ")
    Computer_monitor_commit
    (Rpc (method_ set_config) (params ((config ((computer_monitor 2)))))
     (tag (Config_saved "Computer use monitor: 2")))
    (Expire_toast (id 2) (after_ms 2500))
    Monitor
    Which monitor computer use controls: output name (e.g. DP-1), 1-based index (e.g. 2), or "ask" for the PipeWire picker. Leave blank for auto.
    [2] (Reset)
    (Auto) (DP-1 (2560×1440, primary)) (HDMI-A-1 (1920×1080)) (Pick via PipeWire (ask))
    |}];
  (* Click Reset -> restores Auto (null). *)
  H.click h ~selector:".computer-monitor-reset";
  H.reply
    h
    "set_config"
    (config_json
       ~stop_on_input:true
       ~stop_keybind:(Some "Ctrl+Shift+Escape")
       ~monitor:None
       ());
  H.text h ~selector:".setting.computer-monitor";
  [%expect
    {|
    (Set_computer_monitor ())
    (Rpc (method_ set_config) (params ((config ((computer_monitor null)))))
     (tag (Config_saved "Computer use monitor: Auto")))
    (Expire_toast (id 3) (after_ms 2540))
    Monitor
    Which monitor computer use controls: output name (e.g. DP-1), 1-based index (e.g. 2), or "ask" for the PipeWire picker. Leave blank for auto.
    [] (Reset)
    (Auto) (DP-1 (2560×1440, primary)) (HDMI-A-1 (1920×1080)) (Pick via PipeWire (ask))
    |}]
;;
