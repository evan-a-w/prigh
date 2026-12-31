open! Core
open! Prigh
open Tool_test_helpers

let config_path t = Filename.concat t.dir ".prigh/config.json"

let%expect_test "a missing file yields the default" =
  with_sandbox
  @@ fun t ->
  print_s [%sexp (Config.load ~home:t.dir : Config.t Or_error.t)];
  [%expect
    {|
    (Ok
     ((scoped_models ()) (approval_mode Auto)
      (permissions ((allow ()) (ask ()) (deny ()))) (default_model ())
      (default_thinking ()) (fallback_models ()) (default_cwd ())
      (default_host ()) (worktrees_dir ~/.prigh/worktrees) (max_budget_usd ())
      (resume_on_limit_reset true) (ask_user_timeout_seconds 300)
      (archive_after_days 7) (notify Bell) (snippets ())
      (auto_background_seconds 30) (generate_model ()) (mask_observations true)
      (computer_screenshots 3) (computer_screenshots_max 8)
      (computer_native true) (computer_stop_on_input true)
      (computer_stop_keybind (Ctrl+Shift+Escape)) (computer_monitor ())
      (compact_at_tokens 0) (compaction_model ()) (naming_model ())
      (approval_model ()) (memory_note_max_bytes ()) (memory_max_notes ())
      (trace Default)))
    |}]
;;

let%expect_test "save then load round trips" =
  with_sandbox
  @@ fun t ->
  let config =
    { Config.scoped_models = [ "anthropic/claude-fable-5"; "deepseek-v4-pro" ]
    ; approval_mode = Ask
    ; permissions = Approval.Rules.empty
    ; default_model = Some "anthropic/claude-fable-5"
    ; default_preset = Some "custom:review"
    ; default_compact_percent = Some 52
    ; default_thinking = Some (On (Some High))
    ; fallback_models = []
    ; default_cwd = None
    ; default_host = None
    ; worktrees_dir = "~/work/trees"
    ; max_budget_usd = None
    ; resume_on_limit_reset = true
    ; ask_user_timeout_seconds = 600.
    ; archive_after_days = 7.
    ; notify = Bell
    ; snippets =
        [ { name = "review"; text = "Review the diff for bugs.\nBe brief." } ]
    ; auto_background_seconds = 30.
    ; generate_model = None
    ; mask_observations = true
    ; computer_screenshots = 5
    ; computer_screenshots_max = 10
    ; computer_native = false
    ; computer_stop_on_input = false
    ; computer_stop_keybind = Some "Alt+F12"
    ; computer_monitor = Some "DP-1"
    ; compact_at_tokens = 150_000
    ; compaction_model = Some "anthropic/claude-haiku-4-5"
    ; naming_model = Some "anthropic/claude-haiku-4-5"
    ; approval_model = Some "anthropic/claude-haiku-4-5"
    ; memory_note_max_bytes = Some 4000
    ; memory_max_notes = Some 500
    ; trace = Detailed
    }
  in
  print_s [%sexp (Config.save ~home:t.dir config : unit Or_error.t)];
  print_endline (In_channel.read_all (config_path t));
  print_s [%sexp (Config.load ~home:t.dir : Config.t Or_error.t)];
  [%expect
    {|
    (Ok ())
    {
      "scoped_models": [
        "anthropic/claude-fable-5",
        "deepseek-v4-pro"
      ],
      "approval_mode": "ask",
      "default_model": "anthropic/claude-fable-5",
      "default_thinking": "high",
      "fallback_models": [],
      "default_cwd": null,
      "default_host": null,
      "worktrees_dir": "~/work/trees",
      "max_budget_usd": null,
      "resume_on_limit_reset": true,
      "ask_user_timeout_seconds": 600,
      "archive_after_days": 7,
      "notify": "bell",
      "snippets": [
        {
          "name": "review",
          "text": "Review the diff for bugs.\nBe brief."
        }
      ],
      "auto_background_seconds": 30,
      "generate_model": null,
      "mask_observations": true,
      "computer_screenshots": 5,
      "computer_screenshots_max": 10,
      "computer_native": false,
      "computer_stop_on_input": false,
      "computer_stop_keybind": "Alt+F12",
      "computer_monitor": "DP-1",
      "compact_at_tokens": 150000,
      "compaction_model": "anthropic/claude-haiku-4-5",
      "naming_model": "anthropic/claude-haiku-4-5",
      "approval_model": "anthropic/claude-haiku-4-5",
      "memory_note_max_bytes": 4000,
      "memory_max_notes": 500,
      "trace": "detailed",
      "default_preset": "custom:review",
      "default_compact_percent": 52,
      "compaction_version": 1
    }
    (Ok
     ((scoped_models (anthropic/claude-fable-5 deepseek-v4-pro))
      (approval_mode Ask) (permissions ((allow ()) (ask ()) (deny ())))
      (default_model (anthropic/claude-fable-5)) (default_preset custom:review)
      (default_compact_percent 52) (default_thinking ((On (High))))
      (fallback_models ()) (default_cwd ()) (default_host ())
      (worktrees_dir ~/work/trees) (max_budget_usd ())
      (resume_on_limit_reset true) (ask_user_timeout_seconds 600)
      (archive_after_days 7) (notify Bell)
      (snippets
       (((name review) (text  "Review the diff for bugs.\
                             \nBe brief."))))
      (auto_background_seconds 30) (generate_model ()) (mask_observations true)
      (computer_screenshots 5) (computer_screenshots_max 10)
      (computer_native false) (computer_stop_on_input false)
      (computer_stop_keybind (Alt+F12)) (computer_monitor (DP-1))
      (compact_at_tokens 150000) (compaction_model (anthropic/claude-haiku-4-5))
      (naming_model (anthropic/claude-haiku-4-5))
      (approval_model (anthropic/claude-haiku-4-5))
      (memory_note_max_bytes (4000)) (memory_max_notes (500)) (trace Detailed)))
    |}]
;;

let%expect_test "unknown fields are ignored" =
  with_sandbox
  @@ fun t ->
  write
    t
    ".prigh/config.json"
    {|{"scoped_models": ["x"], "confirm_tools": true, "future": {"a": 1}}|};
  print_s [%sexp (Config.load ~home:t.dir : Config.t Or_error.t)];
  [%expect
    {|
    (Ok
     ((scoped_models (x)) (approval_mode Ask)
      (permissions ((allow ()) (ask ()) (deny ()))) (default_model ())
      (default_thinking ()) (fallback_models ()) (default_cwd ())
      (default_host ()) (worktrees_dir ~/.prigh/worktrees) (max_budget_usd ())
      (resume_on_limit_reset true) (ask_user_timeout_seconds 300)
      (archive_after_days 7) (notify Bell) (snippets ())
      (auto_background_seconds 30) (generate_model ()) (mask_observations true)
      (computer_screenshots 3) (computer_screenshots_max 8)
      (computer_native true) (computer_stop_on_input true)
      (computer_stop_keybind (Ctrl+Shift+Escape)) (computer_monitor ())
      (compact_at_tokens 0) (compaction_model ()) (naming_model ())
      (approval_model ()) (memory_note_max_bytes ()) (memory_max_notes ())
      (trace Default)))
    |}]
;;

let%expect_test "malformed JSON and wrong types are errors" =
  with_sandbox
  @@ fun t ->
  write t ".prigh/config.json" "{not json";
  print_endline
    (mask
       t
       (Sexp.to_string_hum
          [%sexp (Config.load ~home:t.dir : Config.t Or_error.t)]));
  write t ".prigh/config.json" {|{"scoped_models": "x"}|};
  print_s [%sexp (Config.load ~home:t.dir : Config.t Or_error.t)];
  write t ".prigh/config.json" {|{"confirm_tools": 1}|};
  print_s [%sexp (Config.load ~home:t.dir : Config.t Or_error.t)];
  write t ".prigh/config.json" {|{"default_model": 1}|};
  print_s [%sexp (Config.load ~home:t.dir : Config.t Or_error.t)];
  write t ".prigh/config.json" {|{"default_thinking": "lots"}|};
  print_s [%sexp (Config.load ~home:t.dir : Config.t Or_error.t)];
  write t ".prigh/config.json" {|{"default_thinking": true}|};
  print_s [%sexp (Config.load ~home:t.dir : Config.t Or_error.t)];
  [%expect
    {|
    (Error
     "$DIR/.prigh/config.json is not valid JSON (json > object: char '}')")
    (Error "config.scoped_models must be an array of strings")
    (Error "config.confirm_tools must be a boolean")
    (Error "config.default_model must be a string")
    (Error
     (config.default_thinking
      "thinking must be one of: off, default, minimal, low, medium, high, xhigh, max"))
    (Error "config.default_thinking must be a string")
    |}]
;;

let%expect_test "a fallback config cannot overwrite a broken file" =
  with_sandbox
  @@ fun t ->
  let file = ".prigh/config.json" in
  write t file {|{"approval_mode":"ask","notify":"loud"}|};
  (match Config.save ~home:t.dir Config.default with
   | Error e -> print_endline (mask t (Error.to_string_hum e))
   | Ok () -> print_endline "saved");
  print_endline (In_channel.read_all (Config.path ~home:t.dir));
  [%expect
    {|
    Fix $DIR/.prigh/config.json before saving settings: config.notify must be "off", "bell" or "desktop", not "loud"
    {"approval_mode":"ask","notify":"loud"}
    |}]
;;

let%expect_test
    "problems: wrong types and unknown settings say where and what to do"
  =
  with_sandbox
  @@ fun t ->
  let show contents =
    write t ".prigh/config.json" contents;
    List.iter (Config.problems ~home:t.dir) ~f:(fun p ->
      print_endline (mask t p))
  in
  show {|{"scoped_models": [], "providers": {}, "default_cwd": null}|};
  [%expect {| |}];
  show {|{"goal_max_continuations": 5, "providrs": {}}|};
  [%expect
    {| unknown setting "providrs" in $DIR/.prigh/config.json is ignored; did you mean "providers"? |}];
  show {|{"confirm_tools": "yes", "providrs": {}, "colour": "blue"}|};
  [%expect
    {|
    config.confirm_tools must be a boolean (in $DIR/.prigh/config.json); prigh ignores the file's settings until it is fixed
    unknown setting "providrs" in $DIR/.prigh/config.json is ignored; did you mean "providers"?
    unknown setting "colour" in $DIR/.prigh/config.json is ignored (known: providers, forges, adapters, confirm_tools, scoped_models, approval_mode, permissions, default_model, default_thinking, fallback_models, default_cwd, default_host, worktrees_dir, max_budget_usd, resume_on_limit_reset, ask_user_timeout_seconds, archive_after_days, notify, snippets, auto_background_seconds, generate_model, mask_observations, computer_screenshots, computer_screenshots_max, computer_native, computer_stop_on_input, computer_stop_keybind, computer_monitor, compact_at_tokens, compaction_model, naming_model, approval_model, memory_note_max_bytes, memory_max_notes, trace, default_preset, default_compact_percent)
    |}];
  show {|{"archive_after_days": "a week"}|};
  show {|{"archive_after_days": -1}|};
  show {|{"archive_after_days": 2.5}|};
  [%expect
    {|
    config.archive_after_days must be a number of days (0: never) (in $DIR/.prigh/config.json); prigh ignores the file's settings until it is fixed
    config.archive_after_days must be a number of days (0: never) (in $DIR/.prigh/config.json); prigh ignores the file's settings until it is fixed
    |}];
  (* Unparsable files are [read_fields]' error, reported once elsewhere. *)
  show "{not json";
  [%expect {| |}]
;;

let%expect_test "null defaults are unset" =
  with_sandbox
  @@ fun t ->
  write
    t
    ".prigh/config.json"
    {|{"default_model": null, "default_thinking": null}|};
  print_s [%sexp (Config.load ~home:t.dir : Config.t Or_error.t)];
  write
    t
    ".prigh/config.json"
    {|{"default_model": "deepseek/deepseek-flash", "default_thinking": "on"}|};
  print_s [%sexp (Config.load ~home:t.dir : Config.t Or_error.t)];
  [%expect
    {|
    (Ok
     ((scoped_models ()) (approval_mode Auto)
      (permissions ((allow ()) (ask ()) (deny ()))) (default_model ())
      (default_thinking ()) (fallback_models ()) (default_cwd ())
      (default_host ()) (worktrees_dir ~/.prigh/worktrees) (max_budget_usd ())
      (resume_on_limit_reset true) (ask_user_timeout_seconds 300)
      (archive_after_days 7) (notify Bell) (snippets ())
      (auto_background_seconds 30) (generate_model ()) (mask_observations true)
      (computer_screenshots 3) (computer_screenshots_max 8)
      (computer_native true) (computer_stop_on_input true)
      (computer_stop_keybind (Ctrl+Shift+Escape)) (computer_monitor ())
      (compact_at_tokens 0) (compaction_model ()) (naming_model ())
      (approval_model ()) (memory_note_max_bytes ()) (memory_max_notes ())
      (trace Default)))
    (Ok
     ((scoped_models ()) (approval_mode Auto)
      (permissions ((allow ()) (ask ()) (deny ())))
      (default_model (deepseek/deepseek-flash)) (default_thinking ((On ())))
      (fallback_models ()) (default_cwd ()) (default_host ())
      (worktrees_dir ~/.prigh/worktrees) (max_budget_usd ())
      (resume_on_limit_reset true) (ask_user_timeout_seconds 300)
      (archive_after_days 7) (notify Bell) (snippets ())
      (auto_background_seconds 30) (generate_model ()) (mask_observations true)
      (computer_screenshots 3) (computer_screenshots_max 8)
      (computer_native true) (computer_stop_on_input true)
      (computer_stop_keybind (Ctrl+Shift+Escape)) (computer_monitor ())
      (compact_at_tokens 0) (compaction_model ()) (naming_model ())
      (approval_model ()) (memory_note_max_bytes ()) (memory_max_notes ())
      (trace Default)))
    |}]
;;

let%expect_test "notify: off, bell or desktop" =
  List.iter
    [ {|{"notify": "desktop"}|}
    ; {|{"notify": "off"}|}
    ; {|{"notify": "loud"}|}
    ; {|{"notify": 1}|}
    ]
    ~f:(fun json ->
      print_s
        [%sexp
          (Or_error.map
             (Config.of_json (Jsonaf.of_string json))
             ~f:(fun c -> c.notify)
           : Config.Notify.t Or_error.t)]);
  [%expect
    {|
    (Ok Desktop)
    (Ok Off)
    (Error
     "config.notify must be \"off\", \"bell\" or \"desktop\", not \"loud\"")
    (Error "config.notify must be \"off\", \"bell\" or \"desktop\"")
    |}]
;;

let%expect_test "a leftover reminders setting says where reminders went" =
  with_sandbox
  @@ fun t ->
  write
    t
    ".prigh/config.json"
    {|{"reminders": [{"text": "x", "on": "stop"}], "notify": "off"}|};
  List.iter (Config.problems ~home:t.dir) ~f:(fun p -> print_endline (mask t p));
  (* It is ignored, and kept by a save like any field prigh does not own. *)
  let config = Or_error.ok_exn (Config.load ~home:t.dir) in
  print_s [%sexp (config.notify : Config.Notify.t)];
  Or_error.ok_exn (Config.save ~home:t.dir { config with notify = Bell });
  print_s
    [%sexp
      (List.map (Or_error.ok_exn (Config.read_fields ~home:t.dir)) ~f:fst
       : string list)];
  [%expect
    {|
    "reminders" in $DIR/.prigh/config.json is ignored: reminders are per session now; /remind adds one
    Off
    (reminders notify scoped_models approval_mode default_model default_thinking
     fallback_models default_cwd default_host worktrees_dir max_budget_usd
     resume_on_limit_reset ask_user_timeout_seconds archive_after_days snippets
     auto_background_seconds generate_model mask_observations
     computer_screenshots computer_screenshots_max computer_native
     computer_stop_on_input computer_stop_keybind computer_monitor
     compact_at_tokens compaction_model naming_model approval_model
     memory_note_max_bytes memory_max_notes trace compaction_version)
    |}]
;;

let%expect_test "only old generated settings lose the implicit 200k cap" =
  with_sandbox
  @@ fun t ->
  let home = t.dir in
  let load () =
    List.iter (Config.problems ~home) ~f:print_endline;
    let c = Or_error.ok_exn (Config.load ~home) in
    print_s
      [%sexp
        (c.compact_at_tokens : int), (c.default_compact_percent : int option)]
  in
  write t ".prigh/config.json" {|{"compact_at_tokens":200000}|};
  load ();
  let config =
    { Config.default with
      compact_at_tokens = 200_000
    ; default_preset = Some "builtin:opus"
    ; default_compact_percent = Some 80
    }
  in
  let legacy config =
    write t ".prigh/config.json" (Jsonaf.to_string (Config.to_json config));
    load ()
  in
  legacy config;
  legacy
    { config with
      compact_at_tokens = 150_000
    ; default_preset = Some "custom:review"
    };
  Or_error.ok_exn (Config.save ~home config);
  load ();
  [%expect
    {|
    (200000 ())
    (0 ())
    (150000 (80))
    (200000 (80))
    |}]
;;

let%expect_test "preset defaults load quietly and can be cleared" =
  with_sandbox
  @@ fun t ->
  let home = t.dir in
  write
    t
    ".prigh/config.json"
    {|{"default_preset":"builtin:opus","default_compact_percent":80}|};
  let load () =
    List.iter (Config.problems ~home) ~f:print_endline;
    let c = Or_error.ok_exn (Config.load ~home) in
    print_s
      [%sexp
        (c.default_preset : string option)
      , (c.default_compact_percent : int option)];
    c
  in
  let c = load () in
  Or_error.ok_exn
    (Config.save
       ~home
       { c with default_preset = None; default_compact_percent = None });
  ignore (load () : Config.t);
  [%expect
    {|
    ((builtin:opus) ())
    (() ())
    |}]
;;

let%expect_test "retired settings are ignored quietly and dropped on save" =
  with_sandbox
  @@ fun t ->
  write
    t
    ".prigh/config.json"
    {|{"dictation_model": "openai/whisper-1", "goal_max_continuations": 5, "notify": "off"}|};
  List.iter (Config.problems ~home:t.dir) ~f:(fun p -> print_endline (mask t p));
  let config = Or_error.ok_exn (Config.load ~home:t.dir) in
  print_s [%sexp (config.notify : Config.Notify.t)];
  Or_error.ok_exn (Config.save ~home:t.dir config);
  print_s
    [%sexp
      (List.map (Or_error.ok_exn (Config.read_fields ~home:t.dir)) ~f:fst
       : string list)];
  [%expect
    {|
    Off
    (notify scoped_models approval_mode default_model default_thinking
     fallback_models default_cwd default_host worktrees_dir max_budget_usd
     resume_on_limit_reset ask_user_timeout_seconds archive_after_days snippets
     auto_background_seconds generate_model mask_observations
     computer_screenshots computer_screenshots_max computer_native
     computer_stop_on_input computer_stop_keybind computer_monitor
     compact_at_tokens compaction_model naming_model approval_model
     memory_note_max_bytes memory_max_notes trace compaction_version)
    |}]
;;

let%expect_test "ask_user_timeout_seconds: seconds, 0 never times out" =
  List.iter
    [ {|{}|}
    ; {|{"ask_user_timeout_seconds": 120}|}
    ; {|{"ask_user_timeout_seconds": 0}|}
    ; {|{"ask_user_timeout_seconds": 90.5}|}
    ; {|{"ask_user_timeout_seconds": -1}|}
    ; {|{"ask_user_timeout_seconds": "10m"}|}
    ]
    ~f:(fun json ->
      print_s
        [%sexp
          (Or_error.map
             (Config.of_json (Jsonaf.of_string json))
             ~f:(fun c -> c.ask_user_timeout_seconds, Config.ask_user_timeout c)
           : (float * float option) Or_error.t)]);
  [%expect
    {|
    (Ok (300 (300)))
    (Ok (120 (120)))
    (Ok (0 ()))
    (Ok (90.5 (90.5)))
    (Error
     "config.ask_user_timeout_seconds must be a number of seconds (0: never time out)")
    (Error
     "config.ask_user_timeout_seconds must be a number of seconds (0: never time out)")
    |}]
;;

let%expect_test "snippets: parsed, validated with where and what to do" =
  List.iter
    [ {|{"snippets": [{"name": "review", "text": "Review it.\nBriefly."}, {"name": "t", "text": "run the tests"}]}|}
    ; {|{"snippets": null}|}
    ; {|{"snippets": {"review": "x"}}|}
    ; {|{"snippets": ["review"]}|}
    ; {|{"snippets": [{"text": "x"}]}|}
    ; {|{"snippets": [{"name": "my review", "text": "x"}]}|}
    ; {|{"snippets": [{"name": "", "text": "x"}]}|}
    ; {|{"snippets": [{"name": "ok", "text": "x"}, {"name": "review"}]}|}
    ; {|{"snippets": [{"name": "review", "text": "  \n"}]}|}
    ; {|{"snippets": [{"name": "a", "text": "x"}, {"name": "a", "text": "y"}]}|}
    ]
    ~f:(fun json ->
      print_s
        [%sexp
          (Or_error.map
             (Config.of_json (Jsonaf.of_string json))
             ~f:(fun c -> c.snippets)
           : Snippet.t list Or_error.t)]);
  [%expect
    {|
    (Ok
     (((name review) (text  "Review it.\
                           \nBriefly."))
      ((name t) (text "run the tests"))))
    (Ok ())
    (Error
     "config.snippets must be an array of {\"name\": ..., \"text\": ...} objects")
    (Error
     "config.snippets[0] must be an object like {\"name\": \"review\", \"text\": \"...\"}")
    (Error "config.snippets[0] needs a \"name\" string")
    (Error
     "config.snippets[0].name \"my review\" must be one word: non-empty, without spaces")
    (Error
     "config.snippets[0].name \"\" must be one word: non-empty, without spaces")
    (Error "config.snippets[1] (\"review\") needs a \"text\" string")
    (Error
     "config.snippets[0] (\"review\") has an empty text; give it some or remove it")
    (Error
     "config.snippets has more than one snippet named \"a\"; rename or remove all but one")
    |}]
;;

let%expect_test "memory limits: positive whole numbers or null" =
  List.iter
    [ {|{}|}
    ; {|{"memory_note_max_bytes": null, "memory_max_notes": null}|}
    ; {|{"memory_note_max_bytes": 4096, "memory_max_notes": 500}|}
    ; {|{"memory_note_max_bytes": 0}|}
    ; {|{"memory_note_max_bytes": -10}|}
    ; {|{"memory_note_max_bytes": 1.5}|}
    ; {|{"memory_note_max_bytes": "4000"}|}
    ; {|{"memory_max_notes": 0}|}
    ; {|{"memory_max_notes": -5}|}
    ; {|{"memory_max_notes": true}|}
    ]
    ~f:(fun json ->
      print_s
        [%sexp
          (Or_error.map
             (Config.of_json (Jsonaf.of_string json))
             ~f:(fun c -> c.memory_note_max_bytes, c.memory_max_notes)
           : (int option * int option) Or_error.t)]);
  [%expect
    {|
    (Ok (() ()))
    (Ok (() ()))
    (Ok ((4096) (500)))
    (Error
     "config.memory_note_max_bytes must be a positive whole number of bytes (or null: default)")
    (Error
     "config.memory_note_max_bytes must be a positive whole number of bytes (or null: default)")
    (Error
     "config.memory_note_max_bytes must be a positive whole number of bytes (or null: default)")
    (Error
     "config.memory_note_max_bytes must be a positive whole number of bytes (or null: default)")
    (Error
     "config.memory_max_notes must be a positive whole number of notes (or null: default)")
    (Error
     "config.memory_max_notes must be a positive whole number of notes (or null: default)")
    (Error
     "config.memory_max_notes must be a positive whole number of notes (or null: default)")
    |}]
;;

let%expect_test
    "computer_stop_on_input and computer_stop_keybind: parsing, validation and \
     round-trip"
  =
  List.iter
    [ {|{}|}
    ; {|{"computer_stop_on_input": false, "computer_stop_keybind": null}|}
    ; {|{"computer_stop_keybind": ""}|}
    ; {|{"computer_stop_keybind": "   "}|}
    ; {|{"computer_stop_keybind": "ctrl+shift+esc"}|}
    ; {|{"computer_stop_keybind": "Alt+F12"}|}
    ; {|{"computer_stop_keybind": "F12"}|}
    ; {|{"computer_stop_keybind": "Escape"}|}
    ; {|{"computer_stop_keybind": "cmd+opt+x"}|}
    ; {|{"computer_stop_keybind": "scroll_lock"}|}
    ; {|{"computer_stop_on_input": "yes"}|}
    ; {|{"computer_stop_keybind": 42}|}
    ; {|{"computer_stop_keybind": "Ctrl"}|}
    ; {|{"computer_stop_keybind": "Ctrl+Shift"}|}
    ; {|{"computer_stop_keybind": "Ctrl+"}|}
    ; {|{"computer_stop_keybind": "+Escape"}|}
    ; {|{"computer_stop_keybind": "Ctrl++Escape"}|}
    ; {|{"computer_stop_keybind": "A+B"}|}
    ; {|{"computer_stop_keybind": "Ctrl+Ctrl+A"}|}
    ; {|{"computer_stop_keybind": "Alt+Option+F1"}|}
    ; {|{"computer_stop_keybind": "F0"}|}
    ; {|{"computer_stop_keybind": "F13"}|}
    ; {|{"computer_stop_keybind": "Ctrl+Bogus"}|}
    ]
    ~f:(fun json ->
      print_s
        [%sexp
          (Or_error.map
             (Config.of_json (Jsonaf.of_string json))
             ~f:(fun c -> c.computer_stop_on_input, c.computer_stop_keybind)
           : (bool * string option) Or_error.t)]);
  with_sandbox
  @@ fun t ->
  let disabled =
    { Config.default with
      computer_stop_on_input = false
    ; computer_stop_keybind = None
    }
  in
  Or_error.ok_exn (Config.save ~home:t.dir disabled);
  let loaded = Or_error.ok_exn (Config.load ~home:t.dir) in
  print_s
    [%sexp
      (( loaded.computer_stop_on_input
       , loaded.computer_stop_keybind
       , Jsonaf.member
           "computer_stop_keybind"
           (Jsonaf.of_string (In_channel.read_all (config_path t))) )
       : bool * string option * Jsonaf.t option)];
  [%expect
    {|
    (Ok (true (Ctrl+Shift+Escape)))
    (Ok (false ()))
    (Ok (true ()))
    (Ok (true ()))
    (Ok (true (Ctrl+Shift+Escape)))
    (Ok (true (Alt+F12)))
    (Ok (true (F12)))
    (Ok (true (Escape)))
    (Ok (true (Alt+Super+X)))
    (Ok (true (ScrollLock)))
    (Error
     "config.computer_stop_on_input must be a boolean (true: stop computer use on mouse or keyboard input)")
    (Error
     "config.computer_stop_keybind must be a keybind string (e.g. \"Ctrl+Shift+Escape\") or null to disable")
    (Error
     (config.computer_stop_keybind
      "invalid keybind \"Ctrl\": missing non-modifier key (e.g. \"Ctrl+Shift+Escape\")"))
    (Error
     (config.computer_stop_keybind
      "invalid keybind \"Ctrl+Shift\": missing non-modifier key (e.g. \"Ctrl+Shift+Escape\")"))
    (Error
     (config.computer_stop_keybind
      "invalid keybind \"Ctrl+\": empty key name around '+'"))
    (Error
     (config.computer_stop_keybind
      "invalid keybind \"+Escape\": empty key name around '+'"))
    (Error
     (config.computer_stop_keybind
      "invalid keybind \"Ctrl++Escape\": empty key name around '+'"))
    (Error
     (config.computer_stop_keybind
      "invalid keybind \"A+B\": expected only one non-modifier key"))
    (Error
     (config.computer_stop_keybind
      "invalid keybind \"Ctrl+Ctrl+A\": duplicate Ctrl modifier"))
    (Error
     (config.computer_stop_keybind
      "invalid keybind \"Alt+Option+F1\": duplicate Alt modifier"))
    (Error
     (config.computer_stop_keybind
      "unknown key \"F0\" in keybind \"F0\": use modifiers (Ctrl, Shift, Alt, Super) and a key (A-Z, 0-9, Escape, F1-F12, Space, Tab, Enter, Backspace, Pause, Break, End, Home, Delete, Insert, ScrollLock)"))
    (Error
     (config.computer_stop_keybind
      "unknown key \"F13\" in keybind \"F13\": use modifiers (Ctrl, Shift, Alt, Super) and a key (A-Z, 0-9, Escape, F1-F12, Space, Tab, Enter, Backspace, Pause, Break, End, Home, Delete, Insert, ScrollLock)"))
    (Error
     (config.computer_stop_keybind
      "unknown key \"Bogus\" in keybind \"Ctrl+Bogus\": use modifiers (Ctrl, Shift, Alt, Super) and a key (A-Z, 0-9, Escape, F1-F12, Space, Tab, Enter, Backspace, Pause, Break, End, Home, Delete, Insert, ScrollLock)"))
    (false () (Null))
    |}]
;;

let%expect_test "config: computer_monitor parsing, trimming, and round-trip" =
  with_sandbox
  @@ fun t ->
  let check raw =
    match Jsonaf.parse raw |> Or_error.bind ~f:Config.of_json with
    | Ok c -> print_s [%sexp (Ok c.computer_monitor : string option Or_error.t)]
    | Error e -> print_s [%sexp (Error e : string option Or_error.t)]
  in
  check {|{}|};
  check {|{"computer_monitor":null}|};
  check {|{"computer_monitor":""}|};
  check {|{"computer_monitor":"   "}|};
  check {|{"computer_monitor":" DP-1 "}|};
  check {|{"computer_monitor":"2"}|};
  check {|{"computer_monitor":"ask"}|};
  check {|{"computer_monitor":"display 69733248"}|};
  check {|{"computer_monitor":2}|};
  let saved = { Config.default with computer_monitor = Some "HDMI-A-1" } in
  Or_error.ok_exn (Config.save ~home:t.dir saved);
  let loaded = Or_error.ok_exn (Config.load ~home:t.dir) in
  print_s [%sexp (loaded.computer_monitor : string option)];
  [%expect
    {|
    (Ok ())
    (Ok ())
    (Ok ())
    (Ok ())
    (Ok (DP-1))
    (Ok (2))
    (Ok (ask))
    (Ok ("display 69733248"))
    (Error
     "config.computer_monitor must be a monitor name, 1-based index, \"ask\", or null for auto")
    (HDMI-A-1)
    |}]
;;

(* [max_budget_usd] of $1000 and more once came out as [1_234.5], and [%g]
   cut the other floats to 6 digits. *)
let%expect_test "float settings are strict JSON numbers that round trip" =
  let config =
    { Config.default with
      max_budget_usd = Some 1234.5
    ; ask_user_timeout_seconds = 1234567.25
    ; archive_after_days = 0.5
    ; auto_background_seconds = 1765000000.
    }
  in
  let text = strict_json (Config.to_json config) in
  let read_back = Or_error.ok_exn (Config.of_json (Jsonaf.of_string text)) in
  print_s
    [%sexp
      (read_back.max_budget_usd : float option)
    , (read_back.ask_user_timeout_seconds : float)
    , (read_back.archive_after_days : float)
    , (read_back.auto_background_seconds : float)];
  [%expect {| ((1234.5) 1234567.25 0.5 1765000000) |}];
  (* Numbers too big for a float are refused rather than kept as [inf]. *)
  List.iter
    [ "max_budget_usd"
    ; "ask_user_timeout_seconds"
    ; "archive_after_days"
    ; "auto_background_seconds"
    ]
    ~f:(fun key ->
      match Config.of_json (`Object [ key, `Number "1e999" ]) with
      | Ok _ -> printf "%s: accepted\n" key
      | Error e -> print_endline (Error.to_string_hum e));
  [%expect
    {|
    config.max_budget_usd must be a positive number of dollars (or null for none)
    config.ask_user_timeout_seconds must be a number of seconds (0: never time out)
    config.archive_after_days must be a number of days (0: never)
    config.auto_background_seconds must be a number of seconds (0: only after 4m50s)
    |}]
;;

let%expect_test "old Chat defaults migrate to Ask and disappear on save" =
  with_sandbox
  @@ fun t ->
  write
    t
    ".prigh/config.json"
    {|{"default_chat_mode":true,"approval_mode":"auto","chat_model":"x","chat_thinking":"high"}|};
  let config = Or_error.ok_exn (Config.load ~home:t.dir) in
  print_endline (Approval_mode.to_string config.approval_mode);
  Or_error.ok_exn (Config.save ~home:t.dir config);
  print_s
    [%sexp
      (String.is_substring
         (In_channel.read_all (Config.path ~home:t.dir))
         ~substring:"chat_"
       : bool)];
  [%expect
    {|
    ask
    false
    |}]
;;
