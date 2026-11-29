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
     ((scoped_models ()) (approval_mode Auto) (default_chat_mode false)
      (permissions ((allow ()) (ask ()) (deny ()))) (default_model ())
      (default_thinking ()) (fallback_models ()) (default_cwd ())
      (default_host ()) (worktrees_dir ~/.prigh/worktrees) (max_budget_usd ())
      (goal_max_continuations 20) (resume_on_limit_reset true)
      (ask_user_timeout_seconds 300) (archive_after_days 7) (notify Bell)
      (snippets ()) (auto_background_seconds 30) (generate_model ())
      (mask_observations true) (computer_screenshots 3)
      (computer_screenshots_max 8) (computer_native true)
      (compact_at_tokens 200000) (compaction_model ()) (naming_model ())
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
    ; default_chat_mode = true
    ; permissions = Approval.Rules.empty
    ; default_model = Some "anthropic/claude-fable-5"
    ; default_thinking = Some (On (Some High))
    ; fallback_models = []
    ; default_cwd = None
    ; default_host = None
    ; worktrees_dir = "~/work/trees"
    ; max_budget_usd = None
    ; goal_max_continuations = 20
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
      "default_chat_mode": true,
      "default_model": "anthropic/claude-fable-5",
      "default_thinking": "high",
      "fallback_models": [],
      "default_cwd": null,
      "default_host": null,
      "worktrees_dir": "~/work/trees",
      "max_budget_usd": null,
      "goal_max_continuations": 20,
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
      "compact_at_tokens": 150000,
      "compaction_model": "anthropic/claude-haiku-4-5",
      "naming_model": "anthropic/claude-haiku-4-5",
      "approval_model": "anthropic/claude-haiku-4-5",
      "memory_note_max_bytes": 4000,
      "memory_max_notes": 500,
      "trace": "detailed"
    }
    (Ok
     ((scoped_models (anthropic/claude-fable-5 deepseek-v4-pro))
      (approval_mode Ask) (default_chat_mode true)
      (permissions ((allow ()) (ask ()) (deny ())))
      (default_model (anthropic/claude-fable-5)) (default_thinking ((On (High))))
      (fallback_models ()) (default_cwd ()) (default_host ())
      (worktrees_dir ~/work/trees) (max_budget_usd ())
      (goal_max_continuations 20) (resume_on_limit_reset true)
      (ask_user_timeout_seconds 600) (archive_after_days 7) (notify Bell)
      (snippets
       (((name review) (text  "Review the diff for bugs.\
                             \nBe brief."))))
      (auto_background_seconds 30) (generate_model ()) (mask_observations true)
      (computer_screenshots 5) (computer_screenshots_max 10)
      (computer_native false) (compact_at_tokens 150000)
      (compaction_model (anthropic/claude-haiku-4-5))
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
     ((scoped_models (x)) (approval_mode Ask) (default_chat_mode false)
      (permissions ((allow ()) (ask ()) (deny ()))) (default_model ())
      (default_thinking ()) (fallback_models ()) (default_cwd ())
      (default_host ()) (worktrees_dir ~/.prigh/worktrees) (max_budget_usd ())
      (goal_max_continuations 20) (resume_on_limit_reset true)
      (ask_user_timeout_seconds 300) (archive_after_days 7) (notify Bell)
      (snippets ()) (auto_background_seconds 30) (generate_model ())
      (mask_observations true) (computer_screenshots 3)
      (computer_screenshots_max 8) (computer_native true)
      (compact_at_tokens 200000) (compaction_model ()) (naming_model ())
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
  write t ".prigh/config.json" {|{"default_chat_mode": "yes"}|};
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
    (Error
     "config.default_chat_mode must be a boolean (true: new sessions start in chat mode)")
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
  show {|{"confirm_tools": "yes", "providrs": {}, "colour": "blue"}|};
  [%expect
    {|
    config.confirm_tools must be a boolean (in $DIR/.prigh/config.json); prigh ignores the file's settings until it is fixed
    unknown setting "providrs" in $DIR/.prigh/config.json is ignored; did you mean "providers"?
    unknown setting "colour" in $DIR/.prigh/config.json is ignored (known: providers, forges, adapters, confirm_tools, scoped_models, approval_mode, default_chat_mode, permissions, default_model, default_thinking, fallback_models, default_cwd, default_host, worktrees_dir, max_budget_usd, goal_max_continuations, resume_on_limit_reset, ask_user_timeout_seconds, archive_after_days, notify, snippets, auto_background_seconds, generate_model, mask_observations, computer_screenshots, computer_screenshots_max, computer_native, compact_at_tokens, compaction_model, naming_model, approval_model, memory_note_max_bytes, memory_max_notes, trace)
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
     ((scoped_models ()) (approval_mode Auto) (default_chat_mode false)
      (permissions ((allow ()) (ask ()) (deny ()))) (default_model ())
      (default_thinking ()) (fallback_models ()) (default_cwd ())
      (default_host ()) (worktrees_dir ~/.prigh/worktrees) (max_budget_usd ())
      (goal_max_continuations 20) (resume_on_limit_reset true)
      (ask_user_timeout_seconds 300) (archive_after_days 7) (notify Bell)
      (snippets ()) (auto_background_seconds 30) (generate_model ())
      (mask_observations true) (computer_screenshots 3)
      (computer_screenshots_max 8) (computer_native true)
      (compact_at_tokens 200000) (compaction_model ()) (naming_model ())
      (approval_model ()) (memory_note_max_bytes ()) (memory_max_notes ())
      (trace Default)))
    (Ok
     ((scoped_models ()) (approval_mode Auto) (default_chat_mode false)
      (permissions ((allow ()) (ask ()) (deny ())))
      (default_model (deepseek/deepseek-flash)) (default_thinking ((On ())))
      (fallback_models ()) (default_cwd ()) (default_host ())
      (worktrees_dir ~/.prigh/worktrees) (max_budget_usd ())
      (goal_max_continuations 20) (resume_on_limit_reset true)
      (ask_user_timeout_seconds 300) (archive_after_days 7) (notify Bell)
      (snippets ()) (auto_background_seconds 30) (generate_model ())
      (mask_observations true) (computer_screenshots 3)
      (computer_screenshots_max 8) (computer_native true)
      (compact_at_tokens 200000) (compaction_model ()) (naming_model ())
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
    (reminders notify scoped_models approval_mode default_chat_mode default_model
     default_thinking fallback_models default_cwd default_host worktrees_dir
     max_budget_usd goal_max_continuations resume_on_limit_reset
     ask_user_timeout_seconds archive_after_days snippets auto_background_seconds
     generate_model mask_observations computer_screenshots
     computer_screenshots_max computer_native compact_at_tokens compaction_model
     naming_model approval_model memory_note_max_bytes memory_max_notes trace)
    |}]
;;

let%expect_test
    "a leftover dictation_model is ignored quietly and dropped on save"
  =
  with_sandbox
  @@ fun t ->
  write
    t
    ".prigh/config.json"
    {|{"dictation_model": "openai/whisper-1", "notify": "off"}|};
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
    (notify scoped_models approval_mode default_chat_mode default_model
     default_thinking fallback_models default_cwd default_host worktrees_dir
     max_budget_usd goal_max_continuations resume_on_limit_reset
     ask_user_timeout_seconds archive_after_days snippets auto_background_seconds
     generate_model mask_observations computer_screenshots
     computer_screenshots_max computer_native compact_at_tokens compaction_model
     naming_model approval_model memory_note_max_bytes memory_max_notes trace)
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
