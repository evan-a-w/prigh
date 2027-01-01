open! Core
open! Prigh_web
module H = Harness

(* Sessions on the composer engine (Codex, Claude Code, ...): the model chip
   names the adapter, /new and the new-session screen pick the engine,
   /engine switches the adapter, what the engine cannot do is refused (or
   disabled) in the backend's words, and a session that cannot run here
   says why. *)

let deployed : Prigh_protocol.Deployed_engines.t =
  { engines = [ "harness"; "composer" ]; adapters = [ "codex"; "claude" ] }
;;

let hello ?(deployed = deployed) h =
  H.act
    h
    (Hello
       { client_id = "c1"
       ; namespace = None
       ; user = None
       ; superuser = false
       ; features = [ "engines" ]
       ; deployed
       })
;;

let codex_capabilities =
  Jsonaf.of_string
    {|{"fork":"by_handoff","rewind":"unsupported","context_edit":false,"compact":"auto_only","steer":"between_turns","btw":false,"subagents":"observe"}|}
;;

let codex_fields ?unavailable () =
  [ "engine", `String "composer"
  ; "adapter", `String "codex"
  ; "capabilities", codex_capabilities
  ]
  @ Option.value_map unavailable ~default:[] ~f:(fun u ->
    [ "unavailable", `String u ])
;;

let session ?deployed ?unavailable ?(fields = []) () =
  let h =
    H.create
      ~state:(H.state_json ~fields:(codex_fields ?unavailable () @ fields) ())
      ()
  in
  H.quiet h (fun () -> hello ?deployed h);
  h
;;

let toasts h = H.text h ~selector:".toast"

let%expect_test "new sessions use the default from a Codex session" =
  let start narrow action =
    let h = session () in
    H.quiet h (fun () -> H.act h (Set_narrow narrow));
    H.act h action
  in
  start true New_session;
  start false New_session;
  [%expect
    {|
    (Rpc (method_ new_session) (params ()) (tag Reload_state))
    (Rpc (method_ new_session) (params ()) (tag Reload_state))
    (Focus editor)
    |}]
;;

let%expect_test "/new uses the configured default unless an engine is explicit" =
  let h = session () in
  H.type_ h "/new";
  H.act h Send;
  H.type_ h "/new claude";
  H.act h Send;
  H.type_ h "/new harness";
  H.act h Send;
  H.type_ h "/new gemini";
  H.act h Send;
  toasts h;
  [%expect
    {|
    (Rpc (method_ push_pref) (params ((key history) (value /new) (max 500)))
     (tag Ignore))
    (Rpc (method_ new_session) (params ()) (tag Reload_state))
    (Rpc (method_ push_pref)
     (params ((key history) (value "/new claude") (max 500))) (tag Ignore))
    (Rpc (method_ new_session) (params ((engine composer) (adapter claude)))
     (tag Reload_state))
    (Focus editor)
    (Rpc (method_ push_pref)
     (params ((key history) (value "/new harness") (max 500))) (tag Ignore))
    (Rpc (method_ new_session) (params ((engine harness))) (tag Reload_state))
    (Focus editor)
    (Rpc (method_ push_pref)
     (params ((key history) (value "/new gemini") (max 500))) (tag Ignore))
    no engine "gemini" here: this backend runs API, codex, claude (Dismiss)
    |}]
;;

let%expect_test "/new on a harness-only backend: as before" =
  let h = H.create () in
  H.quiet h (fun () ->
    hello ~deployed:Prigh_protocol.Deployed_engines.harness_only h);
  H.type_ h "/new";
  H.act h Send;
  H.type_ h "/new codex";
  H.act h Send;
  H.type_ h "/engine";
  H.act h Send;
  toasts h;
  [%expect
    {|
    (Rpc (method_ push_pref) (params ((key history) (value /new) (max 500)))
     (tag Ignore))
    (Rpc (method_ new_session) (params ()) (tag Reload_state))
    (Rpc (method_ push_pref)
     (params ((key history) (value "/new codex") (max 500))) (tag Ignore))
    (Rpc (method_ push_pref) (params ((key history) (value /engine) (max 500)))
     (tag Ignore))
    This backend runs no composer adapters: start it with -engines harness,composer -adapters codex,claude to switch between them. (Dismiss)
    |}]
;;

let%expect_test "the model menu still picks an engine on a fresh session" =
  let h = session ~fields:[ "message_count", `Number "0" ] () in
  H.names h ~selector:".tray-engine";
  H.act h Model_menu_engine_picker;
  H.text h ~selector:".modal";
  H.act h (Picker_query "claude");
  H.act h Dialog_accept;
  [%expect
    {|
    (Focus picker-input)
    New session on
    (Close (Esc))
    []
    Codex OpenAI's Codex CLI on the session's tool host ✓
    API Prigh calls the model API directly
    Claude Code Anthropic's Claude Code CLI on the session's tool host
    ↑↓ to move, Enter to choose, Esc to close
    (Focus editor)
    (Rpc (method_ new_session) (params ((engine composer) (adapter claude)))
     (tag Reload_state))
    (Focus editor)
    |}]
;;

let%expect_test "/engine switches the adapter (set_adapter)" =
  let h = session () in
  H.type_ h "/engine";
  H.act h Send;
  H.text h ~selector:".modal";
  H.act h Dialog_accept;
  H.type_ h "/engine claude";
  H.act h Send;
  toasts h;
  [%expect
    {|
    (Rpc (method_ push_pref) (params ((key history) (value /engine) (max 500)))
     (tag Ignore))
    (Focus picker-input)
    Switch this session to
    (Close (Esc))
    []
    Codex OpenAI's Codex CLI on the session's tool host ✓
    API Prigh calls the model API directly
    Claude Code Anthropic's Claude Code CLI on the session's tool host
    ↑↓ to move, Enter to choose, Esc to close
    (Focus editor)
    (Expire_toast (id 0) (after_ms 2500))
    (Rpc (method_ push_pref)
     (params ((key history) (value "/engine claude") (max 500))) (tag Ignore))
    (Rpc (method_ set_adapter) (params ((adapter claude))) (tag Show_error))
    (Expire_toast (id 1) (after_ms 2580))
    Already on Codex
    Switching to Claude Code…
    |}]
;;

let%expect_test "what the engine cannot do is refused before anything opens" =
  let h = session () in
  H.quiet h (fun () ->
    List.iter
      [ "/rewind"; "/fork"; "/compact"; "/trim"; "/btw why?" ]
      ~f:(fun c ->
        H.type_ h c;
        H.act h Send;
        printf "%s: " c;
        toasts h;
        H.act h Close_dialog));
  [%expect
    {|
    /rewind: Codex sessions can't rewind in place: copy the current session (/fork) (Dismiss)
    /fork: /compact: Codex compacts its context by itself when it fills: /compact isn't available (Dismiss)
    /trim: Codex sessions can't trim or delete messages, the agent keeps its own context: start a new session (/new) for a fresh one (Dismiss)
    /btw why?: Codex sessions have no side questions (/btw): ask in the session instead (Dismiss)
    |}]
;;

let%expect_test "a message's menu: trim and delete disabled, with why" =
  let h = session () in
  H.quiet h (fun () ->
    H.act
      h
      (Reply
         ( H.newest "s1"
         , Ok
             (Jsonaf.of_string
                (H.page
                   {|[{"role":"user","text":"question"},{"role":"assistant","content":[{"type":"text","text":"answer"}],"stop_reason":{"type":"end_turn"},"usage":{"input":0,"output":0,"cache_read":0},"model":"m"}]|}))
         )));
  H.act
    h
    (Open_menu { target = Message 1; anchor = Point { x = 300; y = 120 } });
  H.names h ~selector:".context-menu [role=menuitem]";
  [%expect
    {|
    (Focus dialog)
    (Place_menu (Point (x 300) (y 120)))
    [menuitem] div "Copy"
    [menuitem] div "Trim everything before this Codex sessions can't trim or delete messages, the agent keeps its own context: start a new session (/new) for a fresh one"
    [menuitem] div "Trim everything after this Codex sessions can't trim or delete messages, the agent keeps its own context: start a new session (/new) for a fresh one"
    [menuitem] div "Delete Codex sessions can't trim or delete messages, the agent keeps its own context: start a new session (/new) for a fresh one"
    |}]
;;

let%expect_test "the approval modes available in a Codex session" =
  let h = session () in
  H.type_ h "/mode";
  H.act h Send;
  H.text h ~selector:".modal";
  [%expect
    {|
    (Rpc (method_ push_pref) (params ((key history) (value /mode) (max 500)))
     (tag Ignore))
    (Focus picker-input)
    When tools ask first (Alt+M cycles)
    (Close (Esc))
    []
    Smart edits in the project run; the approval model lets other calls run or asks you, saying why (/approval-model)
    Full access tools run without asking ✓
    ↑↓ to move, Enter to choose, Esc to close
    |}]
;;

let%expect_test
    "a session that cannot run here: the banner says why; Send is off"
  =
  let h =
    session
      ~unavailable:
        "Codex is not installed on srv: install it there (npm i -g \
         @openai/codex), then retry"
      ()
  in
  H.text h ~selector:".engine-banner";
  H.type_ h "hello";
  H.names h ~selector:".send";
  H.act h Send;
  let m = H.model h in
  print_s
    [%message
      ""
        ~draft:(m.draft : string)
        ~sending:(m.pending.sending : int)
        ~prompts:(List.length m.pending.deliveries : int)];
  toasts h;
  H.click h ~selector:".engine-banner-new";
  [%expect
    {|
    Codex is not installed on srv: install it there (npm i -g @openai/codex), then retry (New session)
    button "Send" -- This session can't run here: see above
    icon "(no name)"
    ((draft hello) (sending 0) (prompts 0))
    Codex is not installed on srv: install it there (npm i -g @openai/codex), then retry (Dismiss)
    New_session
    (Rpc (method_ new_session) (params ()) (tag Reload_state))
    (Focus editor)
    |}]
;;

let%expect_test "a Codex session that reported no cost runs on a subscription" =
  let show h = H.names h ~selector:".context-ring-anchor > button" in
  show (session ());
  show (session ~fields:[ "cost_usd", `Number "0.5" ] ());
  show (H.create ());
  [%expect
    {|
    button "Context 0% full, subscription: details"
    button "Context 0% full, $0.50: details"
    button "Context 0% full, $0.00: details"
    |}]
;;

let%expect_test "the picker lists what the CLI's login offers, when it says" =
  let h = session () in
  let codex ~id ~name = H.model_json ~provider:"codex" ~id ~name () in
  (* Before Codex has said: its placeholder. *)
  H.quiet h (fun () ->
    H.event h {|{"type":"event","event":"models_changed"}|};
    H.reply
      h
      "list_models"
      (sprintf "[%s]" (codex ~id:"default" ~name:"loading models…")));
  H.key h "l" ~ctrl:true;
  H.names h ~selector:".model-rail-tab";
  H.text h ~selector:".model-list";
  [%expect
    {|
    (Open_chip Model)
    (Focus popover-filter)
    Place_popover
    (Rpc (method_ list_models) (params ((probe_host true))) (tag Models))
    [tab] button "Favourites"
    |}];
  (* Codex listed its models (prigh has no OpenAI login): asked again, the
     open menu shows them. *)
  H.event h {|{"type":"event","event":"models_changed"}|};
  H.reply
    h
    "list_models"
    (sprintf
       "[%s,%s,%s]"
       (codex ~id:"gpt-6.2-sol" ~name:"GPT-6.2-Sol")
       (codex ~id:"gpt-6.2-mini" ~name:"GPT-6.2-Mini")
       (codex ~id:"gpt-6.2-max" ~name:"GPT-6.2-Max"));
  H.text h ~selector:".model-list";
  [%expect {| (Rpc (method_ list_models) (params ()) (tag Models)) |}]
;;

let%expect_test "picking a CLI's model asks for no prigh login" =
  let h = session () in
  H.quiet h (fun () ->
    H.event h {|{"type":"event","event":"models_changed"}|};
    H.reply
      h
      "list_models"
      (H.model_json ~provider:"codex" ~id:"gpt-6.2-sol" ~name:"GPT-6.2-Sol" ()
       |> sprintf "[%s]"));
  H.act h (Run "/model");
  H.act h (Picker_choose "codex/gpt-6.2-sol");
  H.text h ~selector:".toast";
  [%expect
    {|
    (Focus picker-input)
    (Focus editor)
    (Rpc (method_ set_model) (params ((model codex/gpt-6.2-sol)))
     (tag Model_set))
    |}]
;;

let%expect_test
    "the picker follows the engine: Antigravity's models, then Codex's"
  =
  let agy_fields =
    [ "engine", `String "composer"
    ; "adapter", `String "acp:antigravity"
    ; "capabilities", codex_capabilities
    ; "message_count", `Number "0"
    ; ( "model"
      , Jsonaf.of_string
          (H.model_json
             ~thinking:false
             ~provider:"acp:antigravity"
             ~id:"flash"
             ~name:"Gemini 3.8 Flash"
             ()) )
    ]
  in
  let h = H.create ~state:(H.state_json ~fields:agy_fields ()) () in
  H.quiet h (fun () ->
    hello
      ~deployed:
        { engines = [ "harness"; "composer" ]
        ; adapters = [ "acp:antigravity"; "codex" ]
        }
      h;
    H.event h {|{"type":"event","event":"models_changed"}|};
    H.reply
      h
      "list_models"
      (sprintf
         "[%s,%s,%s]"
         (H.model_json
            ~thinking:false
            ~provider:"acp:antigravity"
            ~id:"flash"
            ~name:"Gemini 3.8 Flash"
            ())
         (H.model_json
            ~thinking:false
            ~provider:"acp:antigravity"
            ~id:"gpt-oss"
            ~name:"GPT-OSS 120B (Medium)"
            ())
         (H.model_json
            ~thinking:false
            ~provider:"acp:antigravity"
            ~id:"sonnet"
            ~name:"Claude Sonnet 4.6 (Thinking)"
            ())));
  let picker () =
    H.quiet h (fun () -> H.key h "l" ~ctrl:true);
    H.names h ~selector:".model-rail-tab";
    H.text h ~selector:".model-list";
    H.text h ~selector:".model-reasoning";
    H.quiet h (fun () -> H.key h "Escape")
  in
  picker ();
  [%expect
    {|
    (Open_chip Model)
    [tab] button "Favourites"
    [tab] button "Google"
    Gemini 3.8 Flash (Star: into the favourites (Alt+F)) ✓
    Reasoning
    Antigravity chooses how much it reasons.
    Close_dialog
    |}];
  (* The model menu starts a new session on Codex: none of Antigravity's
     models are offered meanwhile, and Codex's are asked. *)
  H.quiet h (fun () ->
    H.act h Model_menu_engine_picker;
    H.act h (Picker_query "codex");
    H.act h Dialog_accept);
  H.reply
    h
    "new_session"
    (sprintf
       {|{"state":%s}|}
       (H.state_json
          ~fields:
            (codex_fields ()
             @ [ "session_id", `String "s2"
               ; "message_count", `Number "0"
               ; ( "model"
                 , Jsonaf.of_string
                     (H.model_json
                        ~provider:"codex"
                        ~id:"gpt-6.2-sol"
                        ~name:"GPT-6.2-Sol"
                        ()) )
               ])
          ()));
  picker ();
  H.reply
    h
    "list_models"
    (sprintf
       "[%s]"
       (H.model_json ~provider:"codex" ~id:"gpt-6.2-sol" ~name:"GPT-6.2-Sol" ()));
  picker ();
  [%expect
    {|
    (Set_url_session s2)
    (Rpc (method_ get_messages_page)
     (params ((session /sessions/s2.jsonl) (limit 60)))
     (tag (Page (path /sessions/s2.jsonl) (before ()))))
    (Rpc (method_ get_pending) (params ()) (tag Pending))
    (Rpc (method_ list_sessions) (params ()) (tag Sessions))
    (Rpc (method_ list_subagents) (params ()) (tag Subagents))
    (Rpc (method_ list_jobs) (params ()) (tag Jobs))
    (Rpc (method_ list_models) (params ()) (tag Models))
    (Rpc (method_ get_review) (params ()) (tag (Review Review)))
    (Rpc (method_ list_worktrees) (params ())
     (tag (Worktrees (place  "s2\
                            \nbackend\
                            \n/work") (purpose (Sidebar 2)))))
    (Open_chip Model)
    [tab] button "Favourites"
    Reasoning
    (Off) (Minimal) (Low) (Medium · default ✓) (High) (Extra High) (Max)
    Close_dialog
    (Open_chip Model)
    [tab] button "Favourites"
    [tab] button "OpenAI"
    GPT-6.2-Sol (Star: into the favourites (Alt+F)) ✓
    Reasoning
    (Off) (Minimal) (Low) (Medium · default ✓) (High) (Extra High) (Max)
    Close_dialog
    |}]
;;

let%expect_test "mid-run the engine waits for the turn" =
  let h =
    session ~fields:[ "message_count", `Number "4"; "running", `True ] ()
  in
  H.quiet h (fun () -> H.key h "l" ~ctrl:true);
  H.key h "e" ~alt:true;
  toasts h;
  [%expect
    {|
    (Open_chip Model)
    Model_menu_engine_picker
    (Expire_toast (id 0) (after_ms 2980))
    Switch after this turn (Esc stops it)
    |}]
;;

let%expect_test "Alt+E with one engine says how to have more" =
  let h = H.create () in
  H.quiet h (fun () ->
    hello ~deployed:Prigh_protocol.Deployed_engines.harness_only h;
    H.key h "l" ~ctrl:true);
  H.key h "e" ~alt:true;
  toasts h;
  [%expect
    {|
    (Open_chip Model)
    Model_menu_engine_picker
    (Expire_toast (id 0) (after_ms 5780))
    This backend runs one engine: start it with more (-engines, -adapters) to switch here; /adapters shows them
    |}]
;;

let%expect_test "turn footers name API, Bridge and Host models" =
  let h =
    session
      ~fields:
        [ "adapter", `String "acp:antigravity"
        ; ( "model"
          , Jsonaf.of_string
              (H.model_json
                 ~thinking:false
                 ~provider:"acp:antigravity"
                 ~id:"flash"
                 ~name:"Gemini 3.8 Flash"
                 ()) )
        ]
      ()
  in
  H.quiet h (fun () ->
    H.event h {|{"type":"event","event":"models_changed"}|};
    H.reply
      h
      "list_models"
      (sprintf
         "[%s,%s,%s,%s]"
         (H.model_json
            ~thinking:false
            ~provider:"acp:antigravity"
            ~id:"flash"
            ~name:"Gemini 3.8 Flash"
            ())
         (H.model_json
            ~thinking:false
            ~provider:"acp:antigravity"
            ~id:"sonnet"
            ~name:"Claude Sonnet 4.6 (Thinking)"
            ())
         (H.model_json
            ~provider:"openai-codex"
            ~id:"gpt-6.2-sol"
            ~name:"GPT-6.2 Sol"
            ())
         (H.model_json
            ~provider:"backend:acp:antigravity"
            ~id:"neon"
            ~name:"Gemini 4 Neon"
            ())));
  let reply model =
    H.quiet h (fun () ->
      H.event
        h
        (sprintf
           {|{"type":"event","event":"message_end","message":{"role":"assistant","content":[{"type":"text","text":"No."}],"stop_reason":{"type":"end_turn"},"usage":{"input":1200,"output":30,"cache_read":0},"model":"%s"}}|}
           model))
  in
  reply "openai-codex/gpt-6.2-sol";
  reply "gpt-6.2-sol";
  reply "backend:acp:antigravity/neon";
  reply "acp:antigravity/flash";
  reply "acp:antigravity/sonnet";
  reply "backend:acp:antigravity/gemini-4-gone";
  reply "codex/gpt-6.2-mini";
  reply "openai/gpt-5.5-pro";
  reply "Custom Lab / v3";
  H.text h ~selector:".meta";
  [%expect
    {|
    GPT 6.2 Sol 1.2k in 30 out
    GPT 6.2 Sol 1.2k in 30 out
    Gemini 4 Neon 1.2k in 30 out
    Gemini 3.8 Flash 1.2k in 30 out
    Claude Sonnet 4.6 (Thinking) 1.2k in 30 out
    Gemini 4 Gone 1.2k in 30 out
    GPT 6.2 Mini 1.2k in 30 out
    GPT 5.5 Pro 1.2k in 30 out
    Custom Lab / v3 1.2k in 30 out
    |}]
;;

let%expect_test
    "a CLI that cannot list its models: the chip says why, the menu what to do"
  =
  let codex ~id ~name =
    Jsonaf.of_string (H.model_json ~provider:"codex" ~id ~name ())
  in
  let state ?status model =
    H.state_json
      ~fields:
        (codex_fields ()
         @ [ "model", model ]
         @ Option.value_map status ~default:[] ~f:(fun s ->
           [ "harness_models", Jsonaf.of_string s ]))
      ()
  in
  let placeholder = codex ~id:"default" ~name:"loading models…" in
  let h =
    H.create ~state:(state ~status:{|{"state":"loading"}|} placeholder) ()
  in
  H.quiet h (fun () -> hello h);
  let set_state ?status model =
    H.event
      h
      (sprintf
         {|{"type":"event","event":"state","state":%s}|}
         (state ?status model))
  in
  H.names h ~selector:".model-chip";
  [%expect
    {| button "Model: Codex \194\183 loading models\226\128\166, Medium" -- Codex · loading models…, reasoning Medium: models, reasoning and access (Ctrl+L) |}];
  set_state
    ~status:
      {|{"state":"failed","problem":"not_logged_in","summary":"not logged in on desktop","message":"Codex on desktop could not list its models: Codex is not logged in. Check that it is installed and logged in there (Engine diagnostics).","fixes":[{"kind":"engines"},{"kind":"retry"}]}|}
    placeholder;
  H.names h ~selector:".model-chip";
  H.text h ~selector:".model-chip";
  H.names h ~selector:".model-chip.trouble";
  [%expect
    {|
    button "Model: Codex: not logged in on desktop, Medium" -- Codex: not logged in on desktop, reasoning Medium: models, reasoning and access (Ctrl+L)
    (Codex: not logged in on desktop)
    button "Model: Codex: not logged in on desktop, Medium" -- Codex: not logged in on desktop, reasoning Medium: models, reasoning and access (Ctrl+L)
    |}];
  H.quiet h (fun () -> H.click h ~selector:".model-chip");
  H.text h ~selector:".model-trouble";
  H.names h ~selector:".model-trouble-fix";
  [%expect
    {|
    (Open_chip Model)
    Codex on desktop could not list its models: Codex is not logged in. Check that it is installed and logged in there (Engine diagnostics).
    (Engine diagnostics) (Retry)
    button "Engine diagnostics" -- /adapters refresh
    button "Retry" -- /adapters retry
    |}];
  H.click h ~selector:".model-trouble-fix" ~nth:1;
  [%expect
    {|
    (Run "/adapters retry")
    (Rpc (method_ retry_models) (params ()) (tag Show_error))
    |}];
  (* Asked again, it lists them: the chip names the model. *)
  set_state ~status:{|{"state":"loading"}|} placeholder;
  H.text h ~selector:".model-chip";
  set_state (codex ~id:"gpt-6.2-sol" ~name:"GPT-6.2-Sol");
  H.text h ~selector:".model-chip";
  H.names h ~selector:".model-trouble";
  [%expect
    {|
    (loading models…)
    (GPT 6.2 Sol)
    |}]
;;

let%expect_test
    "reasoning defaults follow supported levels and explicit choices"
  =
  let module M = Prigh_protocol.Model in
  let module R = Prigh_web.Reasoning in
  let base =
    H.model_json ~provider:"backend:codex" ~id:"test" ~name:"Test" ()
    |> Jsonaf.of_string
    |> M.of_json
    |> Or_error.ok_exn
  in
  let show ?thinking_default thinking_options =
    let model = { base with thinking_options; thinking_default } in
    let chip current =
      Option.value (R.chip_label model ~current) ~default:"hidden"
    in
    printf "%s / %s\n" (chip "default") (chip "low")
  in
  show ~thinking_default:"high" [ "low"; "medium"; "high" ];
  show ~thinking_default:"max" [ "default"; "low"; "medium" ];
  show [ "off"; "high"; "low" ];
  show [ "default" ];
  [%expect
    {|
    High / Low
    Medium / Low
    High / Low
    hidden / hidden
    |}]
;;

let%expect_test "Family presets across engines, older models and search" =
  let h = H.create () in
  let model provider id name =
    let id = if String.equal id "gemini-4-neon" then "agent-42" else id in
    let json = Jsonaf.of_string (H.model_json ~provider ~id ~name ()) in
    match json with
    | `Object fields when String.equal id "agent-42" ->
      `Object
        (("thinking_default", `String "high")
         :: ( "thinking_options"
            , `Array [ `String "default"; `String "medium"; `String "high" ] )
         :: fields)
    | _ -> json
  in
  let models =
    List.map Prigh_protocol.Model_preset.defaults ~f:(fun p ->
      let provider, id = String.lsplit2_exn p.model ~on:'/' in
      model provider id p.name)
    @ [ model "gemini" "models/gemini-helium" "Gemini Helium"
      ; model "gemini" "models/gemini-2" "Gemini 2"
      ; model "codex" "gpt-6.3-astra" "GPT-6.3-Astra"
      ; model "backend:codex" "gpt-5" "GPT-5"
      ]
  in
  H.quiet h (fun () ->
    H.act h (Reply (Models, Ok (`Array models)));
    H.key h "l" ~ctrl:true);
  let show action =
    H.quiet h (fun () -> H.act h action);
    H.text h ~selector:".model-list"
  in
  show (Model_menu_tab (Provider "anthropic"));
  show (Model_menu_tab (Provider "google"));
  show (Picker_query "gemini-2");
  H.text h ~selector:".popover-empty";
  H.quiet h (fun () ->
    H.act
      h
      (Reply
         ( Models
         , Ok
             (`Array
                 (model "backend:acp:antigravity" "other" "Gemini 4 Neon"
                  :: models)) )));
  show (Picker_query "Gemini 4 Neon");
  H.text h ~selector:".popover-empty";
  show (Model_menu_tab (Provider "openai"));
  show (Picker_query "GPT-5");
  H.text h ~selector:".popover-empty";
  [%expect
    {|
    (Open_chip Model)
    Opus 5.6 (Star: into the favourites (Alt+F))
    Opus 5.5 (Star: into the favourites (Alt+F))
    Sonnet 5.6 (Star: into the favourites (Alt+F))
    Fable 5.2 (Star: into the favourites (Alt+F))
    Haiku 5.5 (Star: into the favourites (Alt+F))
    Gemini Helium (Star: into the favourites (Alt+F))
    Gemini 4 Hydrogen (Star: into the favourites (Alt+F))
    Gemini 4 Neon (Star: into the favourites (Alt+F))
    Gemini 4 Carbon (Star: into the favourites (Alt+F))
    Gemini 4 Argon (Star: into the favourites (Alt+F))
    Google
    Gemini 4 Neon (Star: into the favourites (Alt+F))
    Google
    Gemini 4 Argon (Star: into the favourites (Alt+F))
    Gemini 4 Carbon (Star: into the favourites (Alt+F))
    Gemini 4 Hydrogen (Star: into the favourites (Alt+F))
    GPT-6.3-Astra (Star: into the favourites (Alt+F))
    GPT-6.2-Sol (Star: into the favourites (Alt+F))
    GPT-6.1 Terra (Star: into the favourites (Alt+F))
    GPT-6 Luna (Star: into the favourites (Alt+F))
    Nothing matches “GPT-5”: Backspace widens the search.
    |}];
  H.quiet h (fun () -> H.act h (Picker_query ""));
  H.click h ~selector:".model-row";
  [%expect
    {|
    (Picker_choose builtin:astra)
    (Focus editor)
    (Rpc (method_ apply_model_preset)
     (params
      ((id builtin:astra) (name GPT-6.3-Astra)
       (model backend:codex/gpt-6.3-astra) (thinking medium) (compaction 80)
       (access auto)))
     (tag (Preset_set builtin:astra)))
    |}]
;;

let%expect_test
    "Retired presets keep custom settings on reload and new defaults merge"
  =
  let module E = Prigh_web.Preset_editor in
  let module P = Prigh_protocol.Model_preset in
  let ids = List.map (P.defaults @ P.previous) ~f:(fun p -> p.id) in
  print_s [%sexp (List.contains_dup ids ~compare:String.compare : bool)];
  print_s
    [%sexp
      (List.for_all P.defaults ~f:(fun p ->
         Option.equal String.equal p.access (Some "auto")
         && String.equal p.thinking "default"
         && Option.equal Int.equal p.compaction (Some 80))
       : bool)];
  let original = List.hd_exn P.defaults in
  let edited =
    { original with
      thinking = "high"
    ; access = Some "smart"
    ; compaction = Some 54
    }
  in
  let _, fork =
    E.save [ edited ] { edited with id = ""; name = "Fast"; thinking = "low" }
  in
  let restored, older =
    E.restore
      (Some
         (`Array
             [ P.to_json edited
             ; P.to_json
                 { (List.nth_exn P.defaults 2) with compaction = Some 60 }
             ; P.to_json fork
             ; P.to_json (List.nth_exn P.defaults 1)
             ]))
  in
  let restored, older = E.restore (Some (E.encode restored older)) in
  print_s
    [%sexp
      (List.length restored : int)
    , (older : string list)
    , (E.find restored edited.id : P.t option)
    , (E.find restored ("custom:migrated:" ^ edited.id) : P.t option)
    , (E.find restored fork.id : P.t option)];
  [%expect
    {|
    false
    true
    (18 ()
     (((id builtin:astra) (name GPT-6.3-Astra)
       (model backend:codex/gpt-6.3-astra) (thinking default) (compaction (80))
       (access (auto))))
     (((id custom:migrated:builtin:astra) (name GPT-6.3-Astra)
       (model backend:codex/gpt-6.3-astra) (thinking high) (compaction (54))
       (access (smart))))
     (((id custom:1) (name Fast) (model backend:codex/gpt-6.3-astra)
       (thinking low) (compaction (54)) (access (smart)))))
    |}]
;;

let%expect_test
    "Replacing a preset keeps its predecessor behind Show more after reload"
  =
  let module E = Prigh_web.Preset_editor in
  let models =
    List.map [ "gpt-6.3-astra"; "gpt-7" ] ~f:(fun id ->
      Jsonaf.of_string (H.model_json ~provider:"backend:codex" ~id ~name:id ()))
  in
  let start value =
    let h = H.create () in
    H.quiet h (fun () ->
      H.act
        h
        (Restore_prefs
           { prefs = [ { key = "web.model-presets"; value } ]; legacy = false });
      H.act h (Reply (Models, Ok (`Array models)));
      H.key h "l" ~ctrl:true;
      H.act h (Model_menu_tab (Provider "openai")));
    h
  in
  let custom =
    { (List.hd_exn E.shipped) with
      id = "custom:original"
    ; name = "Mine"
    ; thinking = "low"
    }
  in
  let h = start (Some (E.encode [ custom ] [])) in
  H.quiet h (fun () ->
    H.click h ~selector:".preset-open";
    H.click h ~selector:".pe-rail .pe-row" ~nth:(List.length E.shipped);
    H.click h ~selector:".pe-replace";
    H.click h ~selector:".pe-catalogue .pe-row" ~nth:1;
    H.click h ~selector:".pe-save");
  let m = H.model h in
  let h = start (Some (E.encode m.presets m.previous_presets)) in
  H.text h ~selector:".model-list";
  H.click h ~selector:".model-more";
  H.text h ~selector:".model-list";
  [%expect
    {|
    (Open_chip Model)
    Open_presets
    (Edit_preset
     ((draft
       (((id custom:original) (name Mine) (model backend:codex/gpt-6.3-astra)
         (thinking low) (compaction (80)) (access (auto)))))
      (replacing ()) (catalogue false) (query "") (mode ())))
    (Edit_preset
     ((draft ()) (replacing (custom:original)) (catalogue true) (query "")
      (mode ())))
    (Edit_preset
     ((draft
       (((id "") (name gpt-7) (model backend:codex/gpt-7) (thinking default)
         (compaction (80)) (access ()))))
      (replacing (custom:original)) (catalogue false) (query "") (mode ())))
    (Save_preset
     ((id "") (name gpt-7) (model backend:codex/gpt-7) (thinking default)
      (compaction (80)) (access ())))
    (Open_chip Model)
    GPT-6.3-Astra (Star: into the favourites (Alt+F))
    gpt-7 (Star: into the favourites (Alt+F))
    Show 1 more
    Model_menu_more
    (Focus popover-filter)
    GPT-6.3-Astra (Star: into the favourites (Alt+F))
    gpt-7 (Star: into the favourites (Alt+F))
    Mine (Star: into the favourites (Alt+F))
    |}]
;;

let%expect_test
    "An open menu follows API login availability and preserves a disabled \
     catalogue row"
  =
  let h = H.create () in
  let json =
    H.model_json
      ~provider:"deepseek"
      ~id:"deepseek-flash"
      ~name:"DeepSeek Flash"
      ()
  in
  H.quiet h (fun () ->
    H.act h (Reply (Models, Ok (`Array [ Jsonaf.of_string json ])));
    H.key h "l" ~ctrl:true);
  H.text h ~selector:".popover-empty";
  let auth payload =
    H.quiet h (fun () ->
      H.act h (Reply (Auth_status Refresh, Ok (Jsonaf.of_string payload))))
  in
  auth
    (String.substr_replace_all
       H.auth_json
       ~pattern:{|"configured":null|}
       ~with_:{|"configured":{"method":"api_key","source":"env"}|});
  H.text h ~selector:".model-list";
  auth H.auth_json;
  H.text h ~selector:".popover-empty";
  H.quiet h (fun () -> H.click h ~selector:".popover-empty button");
  H.text h ~selector:".pe-catalogue .pe-row[disabled]";
  H.key h "Enter" ~target:Field;
  H.text h ~selector:".pe-catalogue .pe-row[disabled]";
  [%expect
    {|
    (Open_chip Model)
    No presets available. (Add from catalogue)
    DeepSeek Flash (Star: into the favourites (Alt+F))
    No presets available. (Add from catalogue)
    (Edit_preset
     ((draft ()) (replacing ()) (catalogue true) (query "") (mode ())))
    (DeepSeek Flash deepseek/deepseek-flash Sign in to DeepSeek in Settings → Labs. API)
    (browser default)
    (DeepSeek Flash deepseek/deepseek-flash Sign in to DeepSeek in Settings → Labs. API)
    |}]
;;

let%expect_test
    "Built-ins can only be forked, and a session override keeps the saved \
     default"
  =
  let module E = Prigh_web.Preset_editor in
  let original = List.hd_exn E.shipped in
  let custom =
    { original with id = "custom:1"; name = "Fast"; thinking = "low" }
  in
  let h = H.create () in
  H.quiet h (fun () ->
    H.act
      h
      (Restore_prefs
         { prefs =
             [ { key = "web.model-presets"
               ; value = Some (E.encode [ custom ] [])
               }
             ]
         ; legacy = false
         });
    H.act
      h
      (Reply
         ( Models
         , Ok
             (`Array
                 [ Jsonaf.of_string
                     (H.model_json
                        ~provider:"backend:codex"
                        ~id:"gpt-6.3-astra"
                        ~name:original.name
                        ())
                 ]) ));
    H.key h "l" ~ctrl:true;
    H.click h ~selector:".preset-open";
    H.click h ~selector:".pe-rail .pe-row" ~nth:0);
  H.text h ~selector:".pe-summary";
  H.elements h ~selector:".pe-settings input";
  H.text h ~selector:"#preset-selected";
  printf
    "personal: %d\n"
    (List.length (H.texts h ~selector:".pe-rail .preset-kind"));
  H.click h ~selector:".pe-fork";
  List.iter (H.texts h ~selector:".pe-settings .pe-detail") ~f:print_endline;
  H.text h ~selector:".pe-percent";
  H.text h ~selector:".pe-foot";
  H.quiet h (fun () ->
    H.key h "Escape";
    H.act h (Model_menu_tab (Provider "openai")));
  H.text h ~selector:".model-list";
  H.quiet h (fun () ->
    H.act h (Picker_choose custom.id);
    H.reply
      h
      "apply_model_preset"
      (H.state_json
         ~fields:
           [ ( "model"
             , Jsonaf.of_string
                 (H.model_json
                    ~provider:"backend:codex"
                    ~id:"gpt-6.3-astra"
                    ~name:original.name
                    ()) )
           ; "thinking", `String "low"
           ]
         ());
    H.key h "l" ~ctrl:true);
  H.text h ~selector:".model-reasoning";
  H.act h (Set_thinking "high");
  H.text h ~selector:".model-reasoning";
  [%expect
    {|
    (Open_chip Model)
    Open_presets
    (Edit_preset
     ((draft
       (((id builtin:astra) (name GPT-6.3-Astra)
         (model backend:codex/gpt-6.3-astra) (thinking default) (compaction (80))
         (access (auto)))))
      (replacing ()) (catalogue false) (query "") (mode ())))
    GPT-6.3-Astra Built-in
    Engine Codex Bridge
    Reasoning Medium · default
    Context window 200,000 tokens
    Auto-compaction 80%
    Access Full access
    (Fork preset)
    (GPT-6.3-Astra)
    personal: 1
    (Edit_preset
     ((draft
       (((id "") (name "GPT-6.3-Astra copy") (model backend:codex/gpt-6.3-astra)
         (thinking default) (compaction (80)) (access (auto)))))
      (replacing ()) (catalogue false) (query "") (mode ())))
    Engine Codex Bridge
    Context window 200,000 tokens
    80%
    New preset (Save and use)
    Close_dialog
    GPT-6.3-Astra (Star: into the favourites (Alt+F))
    Fast (Star: into the favourites (Alt+F))
    (Open_chip Model)
    Reasoning
    (Off) (Minimal) (Low · default ✓) (Medium) (High) (Extra High) (Max)
    (Rpc (method_ set_thinking) (params ((thinking high))) (tag Thinking_set))
    (Focus popover-filter)
    Reasoning
    (Off) (Minimal) (Low · default) (Medium) (High ✓) (Extra High) (Max)
    |}]
;;

let%expect_test
    "API accepts the old mode and engine aliases without changing wire values"
  =
  let module M = Prigh_protocol.Engine_mode in
  let module D = Prigh_protocol.Deployed_engines in
  let choices = D.choices D.harness_only in
  List.iter [ "API"; "native" ] ~f:(fun arg ->
    let mode = Option.value_exn (M.of_string arg) in
    printf "%s: %s (%s)\n" arg (M.label mode) (M.to_string mode));
  List.iter [ "api"; "native"; "harness"; "prigh harness" ] ~f:(fun arg ->
    let choice = Or_error.ok_exn (D.find_in choices arg) in
    printf "%s: %s (%s)\n" arg (D.Choice.label choice) (D.Choice.key choice));
  [%expect
    {|
    API: API (native)
    native: API (native)
    api: API (harness)
    native: API (harness)
    harness: API (harness)
    prigh harness: API (harness)
    |}]
;;

let%expect_test
    "Catalogue filters use model keys even when deployment omits Bridge"
  =
  let h = H.create () in
  let models providers =
    let rows =
      List.map providers ~f:(fun provider ->
        Jsonaf.of_string (H.model_json ~provider ~id:"astra" ~name:"Astra" ()))
    in
    H.act h (Reply (Models, Ok (`Array rows)))
  in
  H.quiet h (fun () ->
    hello
      ~deployed:{ engines = [ "harness"; "composer" ]; adapters = [ "codex" ] }
      h;
    models [ "openai"; "backend:codex"; "codex" ];
    H.key h "l" ~ctrl:true;
    H.click h ~selector:".preset-open";
    H.click h ~selector:".pe-add");
  let select nth =
    H.quiet h (fun () ->
      H.click h ~nth ~selector:".pe-catalogue .pe-options button");
    H.text h ~selector:".pe-catalogue .pe-list"
  in
  List.iter [ 1; 2; 3; 0 ] ~f:select;
  H.quiet h (fun () -> H.input h ~selector:"#preset-search" "backend:codex");
  select 2;
  select 3;
  H.quiet h (fun () ->
    H.input h ~selector:"#preset-search" "";
    models [ "openai" ]);
  select 2;
  [%expect
    {|
    (Open_chip Model)
    Open_presets
    (Edit_preset
     ((draft ()) (replacing ()) (catalogue true) (query "") (mode ())))
    (Edit_preset
     ((draft ()) (replacing ()) (catalogue true) (query "") (mode (Native))))
    (Astra openai/astra Sign in to OpenAI API in Settings → Labs. API)
    (Edit_preset
     ((draft ()) (replacing ()) (catalogue true) (query "") (mode (Bridge))))
    (Astra backend:codex/astra Codex Bridge)
    (Edit_preset
     ((draft ()) (replacing ()) (catalogue true) (query "") (mode (Host))))
    (Astra codex/astra Codex Host)
    (Edit_preset
     ((draft ()) (replacing ()) (catalogue true) (query "") (mode ())))
    (Astra openai/astra Sign in to OpenAI API in Settings → Labs. API) (Astra backend:codex/astra Codex Bridge) (Astra codex/astra Codex Host)
    (Edit_preset
     ((draft ()) (replacing ()) (catalogue true) (query backend:codex) (mode ())))
    (Edit_preset
     ((draft ()) (replacing ()) (catalogue true) (query backend:codex)
      (mode (Bridge))))
    (Astra backend:codex/astra Codex Bridge)
    (Edit_preset
     ((draft ()) (replacing ()) (catalogue true) (query backend:codex)
      (mode (Host))))
    No matches. Try a shorter search or choose All engines.
    (Edit_preset
     ((draft ()) (replacing ()) (catalogue true) (query "") (mode (Host))))
    (Edit_preset
     ((draft ()) (replacing ()) (catalogue true) (query "") (mode (Bridge))))
    No Bridge models available. Choose All engines or check Settings.
    |}]
;;

let%expect_test "Every shipped preset shows reasoning without a catalogue" =
  List.iter Preset_editor.shipped ~f:(fun p ->
    printf "%s %s\n" p.name (Option.value_exn (Preset_editor.effort None p)));
  [%expect
    {|
    GPT-6.3-Astra Medium
    GPT-6.2-Sol Low
    GPT-6.1 Terra Low
    GPT-6 Luna Medium
    Opus 5.6 Medium
    Opus 5.5 Medium
    Sonnet 5.6 Medium
    Fable 5.2 Medium
    Haiku 5.5 Medium
    Gemini Helium High
    Gemini 4 Hydrogen Medium
    Gemini 4 Neon High
    Gemini 4 Carbon Medium
    Gemini 4 Argon Medium
    DeepSeek V4 Pro High
    DeepSeek Flash High
    |}]
;;

let%expect_test "Missing Helium keeps its identity and documented default" =
  let h = H.create () in
  let p =
    Option.value_exn (Preset_editor.find Preset_editor.shipped "builtin:helium")
  in
  H.quiet h (fun () ->
    hello h;
    H.key h "l" ~ctrl:true;
    H.act h (Edit_preset (Preset_editor.create (Some p))));
  H.text h ~selector:".pe-summary";
  H.text h ~selector:".pe-save[disabled]";
  [%expect
    {|
    (Open_chip Model)
    Gemini Helium Built-in
    Antigravity Bridge isn’t enabled on this server. Choose another engine or ask the administrator to enable it.
    Engine Antigravity Bridge
    Reasoning High · default
    Context window Unknown
    Auto-compaction 80%
    Access Full access
    (Fork preset)
    (Use preset)
    |}]
;;

let%expect_test
    "Bridge checks the server, not another host or a guessed entitlement"
  =
  let module E = Preset_editor in
  let provider = "backend:acp:antigravity" in
  let key = provider ^ "/gemini-helium" in
  let model id =
    H.model_json ~provider ~id ~name:id ()
    |> Jsonaf.of_string
    |> Prigh_protocol.Model.of_json
    |> Or_error.ok_exn
  in
  let status host =
    sprintf
      {|{"adapter":%S,"host":%S,"installed":true,"auth":"logged_out","problem":"Sign in on %s."}|}
      provider
      host
      host
    |> Jsonaf.of_string
    |> Prigh_protocol.Adapter_status.of_json
    |> Or_error.ok_exn
  in
  let show ?state catalogue models hosts =
    let adapters =
      Adapters_page.changed Adapters_page.empty (List.map hosts ~f:status)
    in
    E.problem
      ~catalogue
      ~models
      ~auth:[]
      ~deployed:(Some { deployed with adapters = [ provider ] })
      ~adapters
      ~state
      key
      (E.model models key)
    |> Option.value ~default:"Available"
    |> print_endline
  in
  show Loading [] [];
  show Failed [] [];
  show Loaded [ model "default" ] [ "other" ];
  show Loaded [ model "gemini-4-neon" ] [];
  show Loaded [ model "gemini-helium" ] [ "other"; "backend" ];
  show Loaded [ model "gemini-helium" ] [ "other" ];
  let pinned adapter =
    let fields =
      [ "engine", `String "composer"
      ; "adapter", `String adapter
      ; "adapter_login_pin", `String "~ana/main"
      ]
    in
    (H.model (H.create ~state:(H.state_json ~fields ()) ())).state
  in
  let check adapter models =
    show ?state:(pinned adapter) Loaded models [ "backend" ]
  in
  check provider [ model "gemini-helium" ];
  check provider [ model "default" ];
  check "acp:antigravity" [ model "gemini-helium" ];
  [%expect
    {|
    Loading models…
    Couldn’t load models. Reload the page to try again.
    Couldn’t load the Antigravity Bridge catalogue. Check installation and sign-in in Settings → Labs, then refresh.
    Antigravity Bridge didn’t list this model. Check Settings → Labs or choose another model.
    Sign in to Google in Settings → Labs. Choose a login for Antigravity if needed.
    Available
    Available
    Sign in to Google in Settings → Labs. Choose a login for Antigravity if needed.
    Sign in to Google in Settings → Labs. Choose a login for Antigravity if needed.
    |}]
;;

let%expect_test "Gemini presets resolve only on Bridge, even with a host login" =
  let provider = "backend:acp:antigravity" in
  let model provider name =
    H.model_json ~provider ~id:("opaque-" ^ name) ~name ()
    |> Jsonaf.of_string
    |> Prigh_protocol.Model.of_json
    |> Or_error.ok_exn
  in
  List.iter Prigh_protocol.Model_preset.defaults ~f:(fun p ->
    if String.is_prefix p.name ~prefix:"Gemini"
    then (
      let host = model "acp:antigravity" p.name in
      let bridge = model provider p.name in
      let resolve models =
        Preset_editor.model models p.model
        |> Option.value_map ~default:"missing" ~f:(fun l -> l.provider)
      in
      printf "%s %s %s\n" p.name (resolve [ host ]) (resolve [ host; bridge ])));
  [%expect
    {|
    Gemini Helium missing backend:acp:antigravity
    Gemini 4 Hydrogen missing backend:acp:antigravity
    Gemini 4 Neon missing backend:acp:antigravity
    Gemini 4 Carbon missing backend:acp:antigravity
    Gemini 4 Argon missing backend:acp:antigravity
    |}]
;;

let%expect_test
    "An open model picker follows a login change and keeps its query"
  =
  let h = H.create () in
  let load name =
    H.event h {|{"type":"event","event":"models_changed"}|};
    H.reply
      h
      "list_models"
      (sprintf
         "[%s]"
         (H.model_json ~provider:"backend:acp:antigravity" ~id:name ~name ()))
  in
  let show () =
    match (H.model h).dialog with
    | Some (Picker { picker; _ } | Popover { picker; _ }) ->
      print_s
        [%sexp
          (Picker.query picker : string)
        , (List.map (Picker.visible picker) ~f:(fun i -> i.id) : string list)]
    | _ -> print_endline "closed"
  in
  H.quiet h (fun () ->
    load "Gemini Helium";
    H.act h (Run "/model");
    H.act h (Picker_query "gemini"));
  show ();
  H.quiet h (fun () -> load "Gemini 4 Neon");
  show ();
  H.quiet h (fun () ->
    H.key h "Escape" ~target:Field;
    H.act h (Open_chip Model);
    H.act h (Picker_query "gemini"));
  show ();
  H.quiet h (fun () -> load "Gemini Helium");
  show ();
  H.quiet h (fun () -> H.event h {|{"type":"event","event":"models_changed"}|});
  show ();
  [%expect
    {|
    (gemini ("backend:acp:antigravity/Gemini Helium"))
    (gemini ("backend:acp:antigravity/Gemini 4 Neon"))
    Close_dialog
    (gemini (builtin:neon))
    (gemini (builtin:helium))
    (gemini ())
    |}]
;;

let%expect_test "Advanced catalogue probes the host" =
  let h = H.create () in
  H.quiet h (fun () ->
    hello
      ~deployed:{ engines = [ "harness"; "composer" ]; adapters = [ "codex" ] }
      h;
    H.act
      h
      (Reply
         ( Models
         , Ok
             (`Array
                 (List.map [ "default"; "gpt-6.3-astra" ] ~f:(fun id ->
                    Jsonaf.of_string
                      (H.model_json ~provider:"codex" ~id ~name:id ())))) ));
    H.key h "l" ~ctrl:true);
  H.click h ~selector:".preset-open";
  H.quiet h (fun () -> H.click h ~selector:".pe-add");
  H.text h ~selector:".pe-catalogue";
  H.key h "Enter" ~target:Field;
  H.text h ~selector:".pe-settings .pe-row";
  H.key h "Escape";
  [%expect
    {|
    (Open_chip Model)
    Open_presets
    (Focus preset-close)
    (Rpc (method_ list_adapters) (params ()) (tag Adapters_loaded))
    (Rpc (method_ list_models) (params ((probe_host true))) (tag Models))
    (Edit_preset
     ((draft ()) (replacing ()) (catalogue true) (query "") (mode ())))
    []
    (All engines) (API) (Bridge) (Host)
    (default codex/default Checking models on the active host… Codex Host) (gpt-6.3-astra codex/gpt-6.3-astra Codex Host)
    (Edit_preset
     ((draft
       (((id "") (name gpt-6.3-astra) (model codex/gpt-6.3-astra)
         (thinking default) (compaction (80)) (access ()))))
      (replacing ()) (catalogue false) (query "") (mode ())))
    (Focus preset-name)
    (gpt-6.3-astra Change)
    Close_dialog
    Place_popover
    (Focus popover-filter)
    |}];
  H.quiet h (fun () -> H.act h (Settings_section Sessions));
  H.act h (Settings_section Model_creator);
  [%expect
    {| (Rpc (method_ list_models) (params ((probe_host true))) (tag Models)) |}]
;;

let%expect_test
    "Settings shows preset names and labs, retaining the engine in the saved \
     key"
  =
  let h = H.create () in
  let models =
    [ Jsonaf.of_string
        (H.model_json
           ~provider:"google"
           ~id:"gemini-4-neon"
           ~name:"Gemini 4 Neon"
           ())
    ; Jsonaf.of_string
        (H.model_json
           ~provider:"backend:acp:antigravity"
           ~id:"gemini-4-neon"
           ~name:"Gemini 4 Neon"
           ())
    ; Jsonaf.of_string
        (H.model_json
           ~provider:"acp:antigravity"
           ~id:"gemini-4-neon"
           ~name:"Gemini 4 Neon"
           ())
    ; Jsonaf.of_string
        (H.model_json
           ~provider:"codex"
           ~id:"default"
           ~name:"loading models…"
           ())
    ]
  in
  H.quiet h (fun () ->
    hello
      ~deployed:
        { engines = [ "harness"; "composer" ]
        ; adapters = [ "backend:acp:antigravity"; "acp:antigravity"; "codex" ]
        }
      h;
    H.act h (Reply (Models, Ok (`Array models)));
    H.act h Open_settings;
    H.act h (Settings_section Sessions);
    H.act
      h
      (Reply
         ( Config
         , Ok
             (Jsonaf.of_string
                {|{"approval_mode":"auto","default_model":"backend:acp:antigravity/gemini-4-neon","fallback_models":["codex/gpt-6.2-sol"]}|})
         )));
  H.text h ~selector:".setting.default-model";
  H.text h ~selector:".setting.default-fallback";
  H.click h ~selector:".default-model-choice";
  H.text h ~selector:".modal";
  [%expect
    {|
    Model
    The preset sets the engine, reasoning and access for new sessions.
    (Gemini 4 Neon · Google) (Back to the built-in: Auto)
    Fallback models
    When a model's usage runs out, the next in this list takes over the conversation. Every session follows it, open ones too.
    1 GPT 6.2 Sol @ host (Take GPT 6.2 Sol @ host out of the chain)
    (Add) (Back to the built-in: none)
    (Pick_default Model)
    (Focus picker-input)
    Default model
    (Close (Esc))
    []
    GPT-6.3-Astra OpenAI
    GPT-6.2-Sol OpenAI
    GPT-6.1 Terra OpenAI
    GPT-6 Luna OpenAI
    Opus 5.6 Anthropic
    Opus 5.5 Anthropic
    Sonnet 5.6 Anthropic
    Fable 5.2 Anthropic
    Haiku 5.5 Anthropic
    Gemini Helium Google
    Gemini 4 Hydrogen Google
    Gemini 4 Neon Google ✓
    Gemini 4 Carbon Google
    Gemini 4 Argon Google
    DeepSeek V4 Pro DeepSeek
    DeepSeek Flash DeepSeek
    ↑↓ to move, Enter to choose, Esc to close
    |}]
;;
