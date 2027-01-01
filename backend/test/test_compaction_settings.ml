open! Core
open! Prigh
open Tool_test_helpers
module Reply = Faux_provider.Reply

(* When conversations are compacted (the preset percentage) and which model
   summarises them ([compaction_model]): the threshold, the loop, the agent
   and the config. Masking's thresholds are in [Test_observation_mask]. *)

let model key = Option.value_exn (Model.find key)
let flash = model "deepseek/deepseek-flash"
let haiku = model "anthropic/claude-haiku-4-5"
let preset percent = { Compaction_settings.window_only with percent }

let%expect_test "preset thresholds include the full window" =
  let show settings model =
    let threshold = Compaction_settings.threshold settings model in
    let compact input_tokens =
      Compaction_settings.should_compact settings model ~input_tokens
    in
    printf
      "%d: at=%b above=%b\n"
      threshold
      (compact threshold)
      (compact (threshold + 1))
  in
  show Compaction_settings.window_only flash;
  show (preset 1) haiku;
  show (preset 90) flash;
  show (preset 100) flash;
  show (preset 100) { flash with context_window = 0 };
  [%expect
    {|
    800000: at=false above=true
    2000: at=false above=true
    900000: at=false above=true
    1000000: at=false above=true
    0: at=false above=false
    |}]
;;

let%expect_test "the summariser: the compaction model when it holds the context"
  =
  let show settings session =
    printf
      "%s\n  %s summarises %s\n"
      (Sexp.to_string
         [%sexp
           { percent = (settings.Compaction_settings.percent : int)
           ; model = (Option.map settings.model ~f:Model.key : string option)
           }])
      (Model.key (Compaction_settings.summary_model settings session))
      (Model.key session)
  in
  show Compaction_settings.window_only flash;
  show { (preset 20) with model = Some haiku } flash;
  (* Haiku's window cannot hold the 800k tokens compacted at 80%. *)
  show { Compaction_settings.window_only with model = Some haiku } flash;
  show { Compaction_settings.window_only with model = Some flash } haiku;
  [%expect
    {|
    ((percent 80)(model()))
      deepseek/deepseek-flash summarises deepseek/deepseek-flash
    ((percent 20)(model(anthropic/claude-haiku-4-5)))
      anthropic/claude-haiku-4-5 summarises deepseek/deepseek-flash
    ((percent 80)(model(anthropic/claude-haiku-4-5)))
      deepseek/deepseek-flash summarises deepseek/deepseek-flash
    ((percent 80)(model(deepseek/deepseek-flash)))
      deepseek/deepseek-flash summarises anthropic/claude-haiku-4-5
    |}]
;;

let call ?(input = 100) id size =
  { (Reply.tool_call
       ~id
       ~name:"filler"
       ~arguments:(sprintf {|{"size":%d}|} size)
       ())
    with
    usage = { input; output = 10; cache_read = 0 }
  }
;;

let summary text =
  { (Reply.text text) with
    usage = { input = 100_000; output = 1_000; cache_read = 0 }
  }
;;

let is_ask (m : Message.t) =
  match m with
  | User u -> String.is_prefix u.text ~prefix:"[prigh: compaction]"
  | Assistant _ | Tool_result _ -> false
;;

(* The summary is asked for with the agent's messages and an ask at the end,
   or (when they do not fit) with a transcript of its own. *)
let print_request (r : Provider.Request.t) =
  match r.system, List.last r.messages with
  | Some system, _ when String.is_prefix system ~prefix:"You summarise" ->
    printf "summarise a transcript with %s\n" (Model.key r.model)
  | _, Some m when is_ask m -> printf "summarise with %s\n" (Model.key r.model)
  | _ -> printf "request with %s\n" (Model.key r.model)
;;

let%expect_test
    "a loop compacts at the preset threshold, summarised by the compaction \
     model"
  =
  let run compaction =
    with_sandbox
    @@ fun t ->
    let provider =
      Faux_provider.create
        ~on_request:print_request
        [ call "c1" 40_000
        ; call ~input:300_000 "c2" 100
        ; summary "SUMMARY"
        ; Reply.text "done"
        ]
    in
    ignore
      (Agent_loop.run
         ~env:t.env
         ~provider
         ~config:
           { model = flash
           ; thinking = Off
           ; system = None
           ; tools = [ filler ]
           ; max_turns = None
           ; max_tokens = None
           ; retries = 0
           ; cache_key = None
           ; compaction
           }
         ~cwd:t.dir
         ~emit:(function
           | Compacted { summary; usage; cost_usd } ->
             printf
               "compacted: %s (in=%d out=%d, $%.4f)\n"
               summary
               usage.input
               usage.output
               cost_usd
           | _ -> ())
         ~context:[]
         ~prompts:[ Message.user "the task" ]
         ()
       : Message.t list)
  in
  (* 300k tokens are under 80% of flash's 1M window. *)
  run Compaction_settings.window_only;
  [%expect
    {|
    request with deepseek/deepseek-flash
    request with deepseek/deepseek-flash
    request with deepseek/deepseek-flash
    |}];
  (* Haiku: $1 in, $5 out per million; flash would cost $0.0312. *)
  run { (preset 20) with model = Some haiku };
  [%expect
    {|
    request with deepseek/deepseek-flash
    request with deepseek/deepseek-flash
    summarise with anthropic/claude-haiku-4-5
    compacted: SUMMARY (in=100000 out=1000, $0.1050)
    request with deepseek/deepseek-flash
    |}]
;;

let gpt_4_1 = model "openai/gpt-4.1"

(* What the summarising request carries, and whether the agent's last
   request is where it starts. *)
let%expect_test
    "another compaction model gets the agent's messages, at its own prices"
  =
  let run ?(context = []) ~session_model summariser =
    with_sandbox
    @@ fun t ->
    let last = ref [] in
    let provider =
      Faux_provider.create
        ~on_request:(fun r ->
          print_request r;
          match List.last r.messages with
          | Some m when is_ask m ->
            printf
              "  system %s, tools [%s], thinking %s, cache key %s, max_tokens %s\n\
              \  the agent's last request and an ask: %b\n"
              (Option.value r.system ~default:"-")
              (String.concat
                 ~sep:" "
                 (List.map r.tools ~f:(fun (s : Tool_spec.t) -> s.name)))
              (Sexp.to_string [%sexp (r.thinking : Thinking.t)])
              (Option.value r.cache_key ~default:"-")
              (Option.value_map r.max_tokens ~default:"-" ~f:Int.to_string)
              ([%equal: Message.t list] (List.drop_last_exn r.messages) !last)
          | Some _ | None ->
            if not (Option.is_some r.system && List.length r.messages = 1)
            then last := r.messages)
        [ call "c1" 40_000
        ; call ~input:300_000 "c2" 100
        ; summary "SUMMARY"
        ; Reply.text "done"
        ]
    in
    ignore
      (Agent_loop.run
         ~env:t.env
         ~provider
         ~config:
           { model = session_model
           ; thinking = On (Some High)
           ; system = Some "SYSTEM"
           ; tools = [ filler ]
           ; max_turns = None
           ; max_tokens = None
           ; retries = 0
           ; cache_key = Some "session"
           ; compaction = { (preset 20) with model = Some summariser }
           }
         ~cwd:t.dir
         ~emit:(function
           | Compacted { usage; cost_usd; _ } ->
             printf
               "compacted (in=%d out=%d, $%.4f)\n"
               usage.input
               usage.output
               cost_usd
           | _ -> ())
         ~context
         ~prompts:[ Message.user "the task" ]
         ()
       : Message.t list)
  in
  (* GPT-4.1 (another provider, no thinking: $2 in, $8 out per million). *)
  run ~session_model:flash gpt_4_1;
  [%expect
    {|
    request with deepseek/deepseek-flash
    request with deepseek/deepseek-flash
    summarise with openai/gpt-4.1
      system SYSTEM, tools [filler], thinking Off, cache key session, max_tokens 8192
      the agent's last request and an ask: true
    compacted (in=100000 out=1000, $0.2080)
    request with deepseek/deepseek-flash
    |}];
  (* Haiku thinks: the agent's setting goes with the request. *)
  run ~session_model:flash haiku;
  [%expect
    {|
    request with deepseek/deepseek-flash
    request with deepseek/deepseek-flash
    summarise with anthropic/claude-haiku-4-5
      system SYSTEM, tools [filler], thinking (On(High)), cache key session, max_tokens 24576
      the agent's last request and an ask: true
    compacted (in=100000 out=1000, $0.1050)
    request with deepseek/deepseek-flash
    |}];
  (* Haiku's 200k window holds the 120k compacted for a 200k-window model,
     but not these messages with room for the reply: a transcript instead. *)
  run
    ~context:
      [ Message.user "earlier"
      ; Assistant
          { content =
              [ Tool_call
                  { id = "c0"; name = "filler"; arguments = "{}"; extra = None }
              ]
          ; usage = Usage.zero
          ; stop_reason = Tool_use
          ; model = Model.key flash
          ; account = None
          }
      ; Tool_result
          { tool_call_id = "c0"
          ; tool_name = "filler"
          ; text = String.make 780_000 'x'
          ; is_error = false
          ; images = []
          }
      ]
    ~session_model:{ flash with context_window = 200_000 }
    haiku;
  [%expect
    {|
    request with deepseek/deepseek-flash
    request with deepseek/deepseek-flash
    summarise a transcript with anthropic/claude-haiku-4-5
    compacted (in=100000 out=1000, $0.1050)
    request with deepseek/deepseek-flash
    |}]
;;

let with_agent ?external_complete ~config replies f =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  write t ".prigh/config.json" (Jsonaf.to_string (`Object config));
  let agent =
    Agent.create
      ~env:t.env
      ~sw
      ~provider:(Faux_provider.create ~on_request:print_request replies)
      ~tools:[ filler ]
      ~sessions_dir:(Filename.concat t.dir "sessions")
      ~home:t.dir
      ?external_complete
      ~cwd:t.dir
      ()
  in
  Agent.subscribe agent ~f:(function
    | Notice n -> print_endline ("notice: " ^ n)
    | Compacted { summary } -> print_endline ("compacted: " ^ summary)
    | _ -> ());
  f agent
;;

let%expect_test "retired caps cannot override the preset" =
  with_agent
    ~config:
      [ "compact_at_tokens", `Number "300000"
      ; "compact_at_percent", `Number "15"
      ]
    []
  @@ fun agent ->
  let show percent =
    Agent.set_model
      ~thinking:(On (Some High))
      ~compact_percent:percent
      agent
      flash;
    printf
      "%d%%: %d\n"
      percent
      (Compaction_settings.threshold (Agent.compaction_settings agent) flash)
  in
  show 1;
  show 90;
  show 100;
  [%expect
    {|
    1%: 10000
    90%: 900000
    100%: 1000000
    |}]
;;

let spends agent =
  List.iter
    (Session.active_path (Agent.session agent))
    ~f:(fun e ->
      match e.payload with
      | Spend { usage; cost_usd; purpose = _ } ->
        printf "spend: in=%d out=%d $%.4f\n" usage.input usage.output cost_usd
      | _ -> ())
;;

let%expect_test
    "the session compacts at the preset threshold, summarised by the \
     compaction model"
  =
  with_agent
    ~config:[ "compaction_model", `String "claude-haiku-4-5" ]
    [ call "c1" 40_000
    ; call ~input:300_000 "c2" 100
    ; summary "SUMMARY"
    ; Reply.text "done"
    ; call "c3" 40_000
    ; Reply.text "again"
    ; summary "SUMMARY 2"
    ]
  @@ fun agent ->
  Agent.set_model ~compact_percent:15 agent flash;
  printf
    "%s\n"
    (Sexp.to_string
       [%sexp
         (Agent.compaction_settings agent
          |> fun s ->
          s.Compaction_settings.percent, Option.map s.model ~f:Model.key
          : int * string option)]);
  Or_error.ok_exn (Agent.prompt agent "the task");
  Agent.wait_idle agent;
  Or_error.ok_exn (Agent.prompt agent "more");
  Agent.wait_idle agent;
  (* /compact too. *)
  print_s [%sexp (Agent.compact agent : string Or_error.t)];
  spends agent;
  [%expect
    {|
    (15(anthropic/claude-haiku-4-5))
    request with deepseek/deepseek-flash
    request with deepseek/deepseek-flash
    summarise with anthropic/claude-haiku-4-5
    compacted: SUMMARY
    request with deepseek/deepseek-flash
    request with deepseek/deepseek-flash
    request with deepseek/deepseek-flash
    summarise with anthropic/claude-haiku-4-5
    compacted: SUMMARY 2
    (Ok "SUMMARY 2")
    spend: in=100000 out=1000 $0.1050
    spend: in=100000 out=1000 $0.1050
    |}]
;;

let%expect_test
    "prigh's loop, summarised by a harness's model: through its completions"
  =
  let external_complete
        ~adapter
        ~model
        ~purpose
        ~system:_
        ~prompt:_
        ~cwd:_
        ~cancel:_
        ~on_delta:_
    =
    printf
      "summarise with %s, %s\n"
      (External_model.name ~adapter:(Adapter_id.to_string adapter) model)
      (Sexp.to_string [%sexp (purpose : External_complete.Purpose.t)]);
    Ok
      { Adapter.Completion.text = "SUMMARY"
      ; usage = { input = 300; output = 20; cache_read = 0 }
      ; cost_usd = 0.002
      ; model = None
      }
  in
  with_agent
    ~external_complete
    ~config:[ "compaction_model", `String "acp:antigravity/gemini-3-flash" ]
    [ call "c1" 40_000; call ~input:300_000 "c2" 100; Reply.text "done" ]
  @@ fun agent ->
  Agent.set_model ~compact_percent:15 agent flash;
  Or_error.ok_exn (Agent.prompt agent "the task");
  Agent.wait_idle agent;
  print_s [%sexp (Agent.compact agent : string Or_error.t)];
  spends agent;
  [%expect
    {|
    request with deepseek/deepseek-flash
    request with deepseek/deepseek-flash
    summarise with acp:antigravity/gemini-3-flash, Summary
    compacted: SUMMARY
    request with deepseek/deepseek-flash
    (Error "nothing to compact: conversation is short")
    spend: in=300 out=20 $0.0020
    |}]
;;

let%expect_test
    "set_config resolves compaction_model; an unknown one falls back"
  =
  with_agent ~config:[ "compaction_model", `String "no-such-model" ] []
  @@ fun agent ->
  let show () =
    let s : Compaction_settings.t = Agent.compaction_settings agent in
    printf
      "config %s: %s\n"
      (Option.value (Agent.config agent).compaction_model ~default:"-")
      (Option.value_map s.model ~default:"the session's model" ~f:Model.key)
  in
  (* Hand-edited: the session's model summarises (Model_registry reports
     it). *)
  show ();
  let set config =
    match Agent.set_config agent config with
    | Ok () -> show ()
    | Error e -> printf "error: %s\n" (Error.to_string_hum e)
  in
  set { (Agent.config agent) with compaction_model = Some "claude-haiku-4-5" };
  set { (Agent.config agent) with compaction_model = Some "claude-haku" };
  set { (Agent.config agent) with compaction_model = None };
  [%expect
    {|
    config no-such-model: the session's model
    config anthropic/claude-haiku-4-5: anthropic/claude-haiku-4-5
    error: compaction_model: unknown model "claude-haku"; did you mean: anthropic/claude-haiku-4-5 (Claude Haiku 4.5 (latest)), anthropic/claude-haiku-5-5 (Claude Haiku 5.5), anthropic/claude-fable-5 (Claude Fable 5)
    config -: the session's model
    |}]
;;

let%expect_test "invalid compaction model" =
  (match Config.of_json (Jsonaf.of_string {|{"compaction_model":3}|}) with
   | Ok _ -> print_endline "accepted"
   | Error e -> print_endline (Error.to_string_hum e));
  [%expect
    {| config.compaction_model must be a model's name (or null: the session's model) |}]
;;

let%expect_test "subagents compact with the session's settings" =
  with_sandbox
  @@ fun t ->
  let provider =
    Faux_provider.create
      ~on_request:print_request
      [ Reply.tool_call
          ~id:"s1"
          ~name:"subagent"
          ~arguments:{|{"task":"look around"}|}
          ()
      ; call "c1" 40_000
      ; call ~input:300_000 "c2" 100
      ; summary "CHILD SUMMARY"
      ; Reply.text "child done"
      ; Reply.text "main done"
      ]
  in
  let subagent =
    Tool_subagent.create
      ~provider
      ~compaction:(fun () -> { (preset 20) with model = Some haiku })
      ~current_model:(fun () -> flash)
      ~current_thinking:(fun () -> Thinking.Off)
      ~home:t.dir
      ()
  in
  ignore
    (Agent_loop.run
       ~env:t.env
       ~provider
       ~config:
         { model = flash
         ; thinking = Off
         ; system = None
         ; tools = [ filler; subagent ]
         ; max_turns = None
         ; max_tokens = None
         ; retries = 0
         ; cache_key = None
         ; compaction = Compaction_settings.window_only
         }
       ~cwd:t.dir
       ~emit:(function
         | Subagent { event = Compacted { summary; cost_usd; _ }; _ } ->
           printf "subagent compacted: %s ($%.4f)\n" summary cost_usd
         | _ -> ())
       ~context:[]
       ~prompts:[ Message.user "go" ]
       ()
     : Message.t list);
  [%expect
    {|
    request with deepseek/deepseek-flash
    request with deepseek/deepseek-flash
    request with deepseek/deepseek-flash
    summarise with anthropic/claude-haiku-4-5
    subagent compacted: CHILD SUMMARY ($0.1050)
    request with deepseek/deepseek-flash
    request with deepseek/deepseek-flash
    |}]
;;

let%expect_test "a compaction model's window, against the conversation's" =
  let settings model =
    { Compaction_settings.window_only with model = Some model }
  in
  let conversation = { flash with context_window = 200_000 } in
  List.iter
    [ "big enough", { haiku with context_window = 200_000 }
    ; "too small", { haiku with context_window = 32_000 }
    ; ( "unknown (a harness's, not yet listed)"
      , External_model.model ~adapter:"acp:opencode" "big-pickle" )
    ]
    ~f:(fun (what, model) ->
      printf
        "%s: %s\n"
        what
        (Model.key
           (Compaction_settings.summary_model (settings model) conversation)));
  [%expect
    {|
    big enough: anthropic/claude-haiku-4-5
    too small: deepseek/deepseek-flash
    unknown (a harness's, not yet listed): acp:opencode/big-pickle
    |}]
;;

let%expect_test
    "a summariser: prigh's own model, or a harness's through its completions"
  =
  let provider = Faux_provider.create [] in
  let complete ~adapter:_ ~model:_ ~system:_ ~prompt:_ ~cwd:_ ~cancel:_ =
    Or_error.error_string "unused"
  in
  let show ?(complete_external = Some complete) ?summariser model =
    let settings =
      { Compaction_settings.window_only with model = summariser; percent = 50 }
    in
    print_s
      [%sexp
        (Compaction_settings.summariser
           settings
           model
           ~provider
           ~prompt:Compaction.Prompt.none
           ~complete_external
           ~cwd:"/w"
         |> Or_error.map ~f:(fun s ->
           ( (match (s : Compaction.Summariser.t) with
              | Direct _ -> "direct"
              | External { adapter; _ } -> Adapter_id.to_string adapter)
           , Model.key (Compaction.Summariser.model s) ))
         : (string * string) Or_error.t)]
  in
  let harness =
    { (External_model.pending ~adapter:"acp:antigravity") with
      context_window = 200_000
    }
  in
  let backend = External_model.pending ~adapter:"backend:acp:antigravity" in
  let small = { haiku with context_window = 50_000 } in
  let unknown_direct = { haiku with context_window = 0 } in
  let flash_ext =
    External_model.model ~adapter:"acp:antigravity" "gemini-3-flash"
  in
  show flash;
  show ~complete_external:None harness;
  show harness;
  show backend;
  (* An explicit summariser: prigh's, or a harness's of unknown window. *)
  show ~summariser:haiku harness;
  show ~summariser:flash_ext flash;
  (* Too small: the conversation's own model, on its own harness. *)
  show ~summariser:small harness;
  (* A direct model of unknown window is not taken on trust. *)
  show ~summariser:unknown_direct flash;
  [%expect
    {|
    (Ok (direct deepseek/deepseek-flash))
    (Error
     "cannot summarise with acp:antigravity/default: its harness is not available here; choose a model to summarise with: /compaction model MODEL")
    (Ok (acp:antigravity acp:antigravity/default))
    (Ok (backend:acp:antigravity backend:acp:antigravity/default))
    (Ok (direct anthropic/claude-haiku-4-5))
    (Ok (acp:antigravity acp:antigravity/gemini-3-flash))
    (Ok (acp:antigravity acp:antigravity/default))
    (Ok (direct deepseek/deepseek-flash))
    |}]
;;

let%expect_test "compaction_model in config.json: an external harness's model" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let problems model =
    write
      t
      ".prigh/config.json"
      (Jsonaf.to_string (`Object [ "compaction_model", `String model ]));
    let registry =
      Model_registry.create
        ~env:t.env
        ~sw
        ~auto_fetch:false
        ~home:t.dir
        ~store:(Auth_store.create ~path:(Filename.concat t.dir "auth.json"))
        ~getenv:(fun _ -> None)
        ()
    in
    (* Without config.json's path. *)
    List.iter (Model_registry.problems registry) ~f:(fun p ->
      print_endline (snd (String.lsplit2_exn p ~on:')')))
  in
  problems "acp:antigravity/gemini-3-flash";
  problems "codex/default";
  problems "acp:/x";
  problems "no-such-model";
  [%expect
    {|
    : unknown adapter "acp:": expected codex, claude, prigh, opencode, gemini, antigravity, grok, goose, bridge:<adapter>, acp:<command> or acp:<name>=<command>
    : unknown model "no-such-model"; did you mean: openai/gpt-5.3-codex (GPT-5.3 Codex), openai/gpt-5.6-sol (GPT-5.6 Sol), openai/gpt-6-sol (GPT-6 Sol)
    |}]
;;
