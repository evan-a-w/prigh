open! Core
module H = Harness

(* The composer's row, the model's chip and menu, and the context ring. *)

let menu h =
  H.elements h ~selector:".model-rail-tab.on";
  H.text h ~selector:".model-list"
;;

(* Eight Anthropic models (one legacy) and GPT-6, OpenAI signed in too. *)
let many () =
  let h = H.create () in
  let models =
    List.map
      [ "claude-opus-5-5", "Claude Opus 5.5", false
      ; "claude-sonnet-5", "Claude Sonnet 5", false
      ; "claude-haiku-5", "Claude Haiku 5", false
      ; "claude-opus-5", "Claude Opus 5", false
      ; "claude-sonnet-4-5", "Claude Sonnet 4.5", false
      ; "claude-haiku-4-5", "Claude Haiku 4.5", false
      ; "claude-opus-4-1", "Claude Opus 4.1", false
      ; "claude-sonnet-3-7", "Claude Sonnet 3.7", true
      ]
      ~f:(fun (id, name, legacy) ->
        match
          Jsonaf.of_string (H.model_json ~provider:"anthropic" ~id ~name ())
        with
        | `Object fields ->
          `Object (("legacy", if legacy then `True else `False) :: fields)
        | json -> json)
    @ [ Jsonaf.of_string
          (H.model_json ~provider:"openai" ~id:"gpt-6" ~name:"GPT-6" ())
      ]
  in
  let presets =
    List.filter_map models ~f:(fun json ->
      let l = Prigh_protocol.Model.of_json json |> Or_error.ok_exn in
      Option.some_if
        (not l.legacy)
        { (Prigh_web.Preset_editor.from_model l) with id = l.key })
  in
  let value =
    Prigh_web.Preset_editor.encode presets [ "anthropic/claude-opus-4-1" ]
  in
  H.quiet h (fun () ->
    H.act h (Reply (Models, Ok (`Array models)));
    H.act
      h
      (Restore_prefs
         { prefs = [ { key = "web.model-presets"; value = Some value } ]
         ; legacy = false
         }));
  let auth =
    String.substr_replace_first
      H.auth_json
      ~pattern:{|"configured":null|}
      ~with_:{|"configured":{"method":"api_key","source":"env"}|}
  in
  H.quiet h (fun () ->
    H.act h (Reply (Auth_status Refresh, Ok (Jsonaf.of_string auth))));
  h
;;

let%expect_test "the model menu: the rail, Alt+N labels, Show more, ← →" =
  let h = many () in
  H.key h "l" ~ctrl:true;
  H.names h ~selector:".model-rail-tab";
  H.text h ~selector:".model-list-head";
  menu h;
  [%expect
    {|
    (Open_chip Model)
    (Focus popover-filter)
    Place_popover
    [tab] button "Favourites"
    [tab] button "Anthropic"
    [tab] button "OpenAI"
    Anthropic
    <button class="model-rail-tab on">
    Claude Opus 5.5 (Star: into the favourites (Alt+F)) ✓
    Claude Sonnet 5 (Star: into the favourites (Alt+F))
    Claude Haiku 5 (Star: into the favourites (Alt+F))
    Claude Opus 5 (Star: into the favourites (Alt+F))
    Claude Sonnet 4.5 (Star: into the favourites (Alt+F))
    Claude Haiku 4.5 (Star: into the favourites (Alt+F))
    Show 1 more
    |}];
  (* Show more: the older ones, the legacy one left out. *)
  H.click h ~selector:".model-more";
  menu h;
  [%expect
    {|
    Model_menu_more
    (Focus popover-filter)
    <button class="model-rail-tab on">
    Claude Opus 5.5 (Star: into the favourites (Alt+F)) ✓
    Claude Sonnet 5 (Star: into the favourites (Alt+F))
    Claude Haiku 5 (Star: into the favourites (Alt+F))
    Claude Opus 5 (Star: into the favourites (Alt+F))
    Claude Sonnet 4.5 (Star: into the favourites (Alt+F))
    Claude Haiku 4.5 (Star: into the favourites (Alt+F))
    Claude Opus 4.1 (Star: into the favourites (Alt+F))
    |}];
  (* ← → go along the rail, round. *)
  H.key h "ArrowRight" ~target:Field;
  menu h;
  H.key h "ArrowRight" ~target:Field;
  menu h;
  H.key h "ArrowLeft" ~target:Field;
  menu h;
  [%expect
    {|
    (Model_menu_step 1)
    <button class="model-rail-tab on">
    GPT-6 (Star: into the favourites (Alt+F))
    (Model_menu_step 1)
    <button class="favourites model-rail-tab on">
    (Model_menu_step -1)
    <button class="model-rail-tab on">
    GPT-6 (Star: into the favourites (Alt+F))
    |}];
  (* A provider's tab by click. *)
  H.click h ~selector:".model-rail-tab" ~nth:2;
  menu h;
  [%expect
    {|
    (Model_menu_tab (Provider openai))
    (Focus popover-filter)
    <button class="model-rail-tab on">
    GPT-6 (Star: into the favourites (Alt+F))
    |}]
;;

let%expect_test "Alt+F stars into the favourites; Alt+N switches" =
  let h = many () in
  H.key h "l" ~ctrl:true;
  (* The highlighted one, the current model: starred, saved as a pref. *)
  H.key h "f" ~alt:true ~target:Field;
  H.elements h ~selector:".model-row.starred";
  [%expect
    {|
    (Open_chip Model)
    (Focus popover-filter)
    Place_popover
    (Toggle_favourite ())
    (Cache_prefs
     (((key favourite-models) (value ((anthropic/claude-opus-5-5))))))
    (Rpc (method_ set_prefs)
     (params ((prefs ((favourite-models (anthropic/claude-opus-5-5))))))
     (tag Show_error))
    (Focus popover-filter)
    <div class="marked model-row selected starred">
    |}];
  (* A star by click, too. *)
  H.click h ~selector:".model-star" ~nth:1;
  H.click h ~selector:".model-rail-tab.favourites";
  printf
    "favourites: %d personal presets\n"
    (List.length (H.texts h ~selector:".model-row .preset-kind"));
  menu h;
  [%expect
    {|
    (Toggle_favourite (anthropic/claude-sonnet-5))
    (Cache_prefs
     (((key favourite-models)
       (value ((anthropic/claude-opus-5-5 anthropic/claude-sonnet-5))))))
    (Rpc (method_ set_prefs)
     (params
      ((prefs
        ((favourite-models (anthropic/claude-opus-5-5 anthropic/claude-sonnet-5))))))
     (tag Show_error))
    (Focus popover-filter)
    (Model_menu_tab Favourites)
    (Focus popover-filter)
    favourites: 2 personal presets
    <button class="favourites model-rail-tab on">
    Claude Opus 5.5 (Unstar: out of the favourites (Alt+F)) ✓
    Claude Sonnet 5 (Unstar: out of the favourites (Alt+F))
    |}];
  (* Alt+2: the list's second, at once. *)
  H.key h "2" ~alt:true ~code:"Digit2" ~target:Field;
  H.elements h ~selector:"#chip-popover";
  H.text h ~selector:".model-chip";
  [%expect
    {|
    (Model_menu_nth 2)
    (Focus editor)
    (Rpc (method_ apply_model_preset)
     (params
      ((id anthropic/claude-sonnet-5) (name "Claude Sonnet 5")
       (model anthropic/claude-sonnet-5) (thinking medium) (compaction 60)
       (access null)))
     (tag (Preset_set anthropic/claude-sonnet-5)))
    (Sonnet 5)
    |}]
;;

let%expect_test "the default button sets the checked concrete level" =
  let h = H.create () in
  H.quiet h (fun () -> H.key h "l" ~ctrl:true);
  H.click h ~selector:".reasoning-row.on";
  [%expect
    {|
    (Open_chip Model)
    (Set_thinking medium)
    (Rpc (method_ set_thinking) (params ((thinking medium))) (tag Thinking_set))
    (Focus popover-filter)
    |}]
;;

let%expect_test "searching finds models across the providers" =
  let h = many () in
  H.key h "l" ~ctrl:true;
  H.input h ~selector:"#popover-filter" "6";
  H.text h ~selector:".model-list";
  [%expect
    {|
    (Open_chip Model)
    (Focus popover-filter)
    Place_popover
    (Picker_query 6)
    OpenAI
    GPT-6 (Star: into the favourites (Alt+F))
    |}];
  H.quiet h (fun () -> H.input h ~selector:"#popover-filter" "a");
  let headings =
    H.texts h ~selector:".model-list-head" |> List.sort ~compare:String.compare
  in
  print_s [%sexp (headings : string list)];
  [%expect
    {|
    (Picker_query a)
    (Anthropic OpenAI)
    |}];
  H.input h ~selector:"#popover-filter" "zzzz";
  H.text h ~selector:"#chip-popover .model-menu-main";
  [%expect
    {|
    (Picker_query zzzz)
    [zzzz]
    All providers
    Nothing matches “zzzz”: Backspace widens the search.
    |}]
;;

let big =
  {|{"id":"claude-fable-5-1","provider":"anthropic","key":"anthropic/claude-fable-5-1","name":"Claude Fable 5.1","context_window":1000000,"max_output":128000,"supports_thinking":true,"thinking_options":["default","low","medium","high"],"thinking_default":"high","cost":{"input":10,"output":50,"cache_read":0.25}}|}
;;

let ring h =
  H.names h ~selector:".context-ring";
  H.elements h ~selector:".context-ring-fill";
  H.text h ~selector:".context-card .context-card-sub"
;;

let%expect_test "the ring: compaction against the window, the fill from 0" =
  (* A 200k window: 60% without a token limit. *)
  let h = H.create () in
  ring h;
  [%expect
    {|
    button "Context 0% full, $0.00: details"
    0% used · compacts at 120k (60%)
    |}];
  (* Half full: the fill is drawn. *)
  H.event
    h
    (sprintf
       {|{"event":"state","state":%s}|}
       (H.state_json ~fields:[ "context_tokens", `Number "100000" ] ()));
  ring h;
  H.show h ~selector:".context-ring-fill";
  [%expect
    {|
    button "Context 50% full, $0.00: details"
    <circle class="context-ring-fill">
    50% used · compacts at 120k (60%)
    <circle class="context-ring-fill"
            cx="15"
            cy="15"
            r="12"
            stroke-dasharray="37.7 75.4"
            transform="rotate(-90 15 15)"> </circle>
    |}];
  (* A 1M window: the default still scales with the model. *)
  let h =
    H.create
      ~state:(H.state_json ~fields:[ "model", Jsonaf.of_string big ] ())
      ()
  in
  ring h;
  [%expect
    {|
    button "Context 0% full, $0.00: details"
    0% used · compacts at 600k (60%)
    |}]
;;

let%expect_test "the ring honours token and session overrides" =
  let show ?(model = big) ?percent tokens =
    let fields =
      ("model", Jsonaf.of_string model)
      :: Option.to_list
           (Option.map percent ~f:(fun n ->
              "compact_percent", `Number (Int.to_string n)))
    in
    let h = H.create ~state:(H.state_json ~fields ()) () in
    H.quiet h (fun () ->
      H.event
        h
        (sprintf
           {|{"event":"config_changed","config":{"scoped_models":[],"compact_at_tokens":%d}}|}
           tokens));
    H.text h ~selector:".context-card .context-card-sub"
  in
  show 200_000;
  show 750_000;
  show 900_000;
  show ~percent:70 0;
  show ~percent:45 750_000;
  show ~percent:45 200_000;
  let model = String.substr_replace_all big ~pattern:"1000000" ~with_:"0" in
  show ~model ~percent:45 0;
  show ~model ~percent:45 200_000;
  [%expect
    {|
    0% used · compacts at 200k (20%)
    0% used · compacts at 750k (75%)
    0% used · compacts at 800k (80%)
    0% used · compacts at 700k (70%)
    0% used · compacts at 450k (45%)
    0% used · compacts at 200k (20%)
    Window unknown: no automatic compaction
    Window unknown: compacts at 200k
    |}]
;;

let%expect_test "the session's model is listed even when it is an old one" =
  let h = many () in
  H.event
    h
    (sprintf
       {|{"event":"state","state":%s}|}
       (H.state_json
          ~fields:
            [ ( "model"
              , Jsonaf.of_string
                  (H.model_json
                     ~provider:"anthropic"
                     ~id:"claude-opus-4-1"
                     ~name:"Claude Opus 4.1"
                     ()) )
            ]
          ()));
  H.key h "l" ~ctrl:true;
  menu h;
  [%expect
    {|
    (Open_chip Model)
    (Focus popover-filter)
    Place_popover
    <button class="model-rail-tab on">
    Claude Opus 5.5 (Star: into the favourites (Alt+F))
    Claude Sonnet 5 (Star: into the favourites (Alt+F))
    Claude Haiku 5 (Star: into the favourites (Alt+F))
    Claude Opus 5 (Star: into the favourites (Alt+F))
    Claude Sonnet 4.5 (Star: into the favourites (Alt+F))
    Claude Haiku 4.5 (Star: into the favourites (Alt+F))
    Claude Opus 4.1 (Star: into the favourites (Alt+F)) ✓
    |}]
;;

let%expect_test "short names: only a maker's name goes" =
  List.iter
    [ "Claude Opus 4.6"
    ; "Claude Opus 4.6 (Thinking)"
    ; "GPT-6.2 Sol"
    ; "GPT-6.2-Sol"
    ; "GPT-OSS 120B (Medium)"
    ; "Gemini 3.8 Flash"
    ; "Opus 5.5 (1M context)"
    ; "DeepSeek V4 Pro"
    ; "Default"
    ]
    ~f:(fun name ->
      printf "%s -> %s\n" name (Prigh_web.Model_menu.short_name name));
  [%expect
    {|
    Claude Opus 4.6 -> Opus 4.6
    Claude Opus 4.6 (Thinking) -> Opus 4.6 (Thinking)
    GPT-6.2 Sol -> 6.2 Sol
    GPT-6.2-Sol -> GPT-6.2-Sol
    GPT-OSS 120B (Medium) -> GPT-OSS 120B (Medium)
    Gemini 3.8 Flash -> Gemini 3.8 Flash
    Opus 5.5 (1M context) -> Opus 5.5 (1M context)
    DeepSeek V4 Pro -> V4 Pro
    Default -> Default
    |}]
;;

let%expect_test "newest first, a CLI's models in its own order where they stand"
  =
  let model provider id name : Prigh_protocol.Model.t =
    { id
    ; provider
    ; key = provider ^ "/" ^ id
    ; name
    ; context_window = 0
    ; max_output = 0
    ; supports_thinking = false
    ; thinking_options = []
    ; thinking_default = None
    ; cost = { input = 0.; output = 0.; cache_read = 0.; long_prompt = None }
    ; image_limit = None
    ; legacy = false
    }
  in
  Prigh_web.Model_menu.newest_first
    [ model "anthropic" "opus-4" "Opus 4"
    ; model "codex" "gpt-5" "GPT-5"
    ; model "codex" "gpt-6" "GPT-6"
    ; model "anthropic" "opus-5" "Opus 5"
    ; model "openai" "o3" "o3"
    ; model "codex" "gpt-4" "GPT-4"
    ; model "anthropic" "haiku" "Haiku"
    ]
  |> List.iter ~f:(fun (m : Prigh_protocol.Model.t) -> print_endline m.key);
  List.iter
    [ "acp:opencode"; "acp:goose"; "backend:acp:antigravity"; "custom" ]
    ~f:(fun p -> printf "%s: %s\n" p (Prigh_web.Provider_mark.letter p));
  printf
    "of_model: %s\n"
    (Prigh_web.Provider_mark.of_model
       ~provider:"backend:acp:antigravity"
       ~name:"Gemini 2.5 Pro");
  printf
    "label: %s\n"
    (Prigh_protocol.Session_engine.adapter_label "backend:acp:antigravity");
  [%expect
    {|
    anthropic/opus-5
    codex/gpt-5
    codex/gpt-6
    anthropic/opus-4
    openai/o3
    codex/gpt-4
    anthropic/haiku
    acp:opencode: O
    acp:goose: G
    backend:acp:antigravity: A
    custom: C
    of_model: Gemini 2.5 Pro
    label: Antigravity
    |}]
;;
