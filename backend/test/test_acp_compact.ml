open! Core
open! Prigh
open Tool_test_helpers
module Json = Jsonaf

(* Compacting an ACP agent's session: through its [/compact] when it has
   one, else by a summary (by its own model on its own harness, or by
   [compaction_model]; never by prigh's own model) handed to a new thread;
   on request and when its context passes the threshold. And how full its
   context is shown. *)

module P = Test_acp_adapter.P

(* What the scripted agent does besides answering. *)
module Script = struct
  type t =
    { commands : bool (* it lists [/compact] *)
    ; compact_input : bool (* its listed [/compact] takes input *)
    ; used : int -> int
      (* the context it reports after its [n]th turn of 10k; 0: none *)
    ; native : int -> string option
      (* a [compaction_update]'s fields it sends in its [n]th turn, after its
         reply: it compacted by itself *)
    ; compact_update : string option
      (* the [compaction_update]'s fields its [/compact] sends *)
    ; turn_input : int option
      (* the input its prompt answers' usage counts, as Antigravity's do:
         all the turn's requests *)
    ; long : int -> int
      (* how long its [n]th turn's reply is, in characters; 0: short *)
    }

  let default =
    { commands = false
    ; compact_input = false
    ; used = (fun _ -> 1000)
    ; native = (fun _ -> None)
    ; compact_update = None
    ; turn_input = None
    ; long = (fun n -> if n = 1 then 40_000 else 0)
    }
  ;;
end

let compaction_update p session fields =
  P.update
    p
    session
    (sprintf
       {|{"sessionUpdate":"compaction_update","status":"completed",%s}|}
       fields)
;;

(* A scripted agent: each [session/new] is a new thread ([s1], [s2]); a
   turn's first reply is long (so that there is something to compact). *)
let agent (script : Script.t) ~threads ~turns (p : Line_transport.Peer.t) =
  let rec loop () =
    match P.read p with
    | None -> ()
    | Some j ->
      let params = Option.value (Json.member "params" j) ~default:`Null in
      (match P.str "method" j with
       | Some "initialize" ->
         P.result
           p
           j
           {|{"protocolVersion":1,"agentCapabilities":{"loadSession":false}}|}
       | Some "session/new" ->
         incr threads;
         let session = sprintf "s%d" !threads in
         printf "agent: new thread %s\n" session;
         P.result p j (sprintf {|{"sessionId":%S}|} session);
         if script.commands
         then
           P.update
             p
             session
             (sprintf
                {|{"sessionUpdate":"available_commands_update","availableCommands":[{"name":"compact","description":"Compact the conversation now"%s}]}|}
                (if script.compact_input
                 then {|,"input":{"hint":"what to focus on"}|}
                 else ""))
       | Some "session/prompt" ->
         let session = Option.value (P.str "sessionId" params) ~default:"" in
         let text =
           match Json.member "prompt" params with
           | Some (`Array (first :: _)) ->
             Option.value (P.str "text" first) ~default:""
           | _ -> ""
         in
         printf
           "agent: prompt on %s: %S%s\n"
           session
           (List.last_exn (String.split_lines text))
           (if String.is_substring text ~substring:"SUMMARY-OF-EARLIER"
            then " (handed the summary)"
            else "");
         if String.is_prefix text ~prefix:"/compact"
         then (
           P.text p session "Compacted.";
           Option.iter script.compact_update ~f:(compaction_update p session))
         else (
           incr turns;
           P.text
             p
             session
             (match script.long !turns with
              | 0 -> "Done."
              | n -> String.make n 'x');
           Option.iter (script.native !turns) ~f:(compaction_update p session);
           if script.used !turns > 0
           then
             P.update
               p
               session
               (sprintf
                  {|{"sessionUpdate":"usage_update","used":%d,"size":10000}|}
                  (script.used !turns)));
         P.result
           p
           j
           (match script.turn_input with
            | None -> {|{"stopReason":"end_turn"}|}
            | Some input ->
              sprintf
                {|{"stopReason":"end_turn","usage":{"inputTokens":%d,"outputTokens":10}}|}
                input)
       | Some _ when Option.is_some (Json.member "id" j) -> P.result p j "{}"
       | Some _ | None -> ());
      loop ()
  in
  loop ()
;;

let print_event (e : Agent.Event.t) =
  match e with
  | Loop (Message_end (Assistant a)) ->
    let text = Message.Assistant.text a in
    printf
      "assistant: %S\n"
      (if String.length text > 20 then String.prefix text 5 ^ "..." else text)
  | Compacted { summary } -> printf "compacted: %S\n" summary
  | Notice n -> printf "notice: %s\n" n
  | _ -> ()
;;

(* A harness's one-shot completion, as the RPC server's runs it. *)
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
    "external completion: %s, %s\n"
    (External_model.name ~adapter:(Adapter_id.to_string adapter) model)
    (Sexp.to_string [%sexp (purpose : External_complete.Purpose.t)]);
  Ok
    { Adapter.Completion.text = "SUMMARY-OF-EARLIER"
    ; usage = { input = 300; output = 20; cache_read = 0 }
    ; cost_usd = 0.002
    ; model = None
    }
;;

(* [external_complete]: whether the harnesses' completions are there. Any
   request prigh makes itself is printed. *)
let with_agent
      ?(acp = "opencode")
      ?(external_complete = Some external_complete)
      ?(config = [])
      (script : Script.t)
      f
  =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  write t ".prigh/config.json" (Jsonaf.to_string (`Object config));
  let acp = Option.value_exn (Acp_agent.find_known acp) in
  let threads = ref 0 in
  let turns = ref 0 in
  let composer =
    Composer_runner.create
      ~sw
      ~adapter:(Acp_adapter.create ~load_quiet:(Time_float.Span.of_sec 0.2) acp)
      ~spawn:(fun (_ : Adapter.Launch.t) ->
        Ok (Line_transport.Peer.spawn ~sw (agent script ~threads ~turns)))
      ~interrupt_grace:(Time_float.Span.of_sec 0.5)
      ()
  in
  let agent =
    Agent.create
      ~env:t.env
      ~sw
      ~provider:
        (Faux_provider.create
           ~on_request:(fun r ->
             printf "prigh's request with %s\n" (Model.key r.model))
           [ Faux_provider.Reply.text "SUMMARY-OF-EARLIER" ])
      ~tools:Tools.interaction
      ~sessions_dir:(Filename.concat t.dir "sessions")
      ~home:t.dir
      ~runner:(Composer_runner.runner composer)
      ?external_complete
      ~cwd:t.dir
      ()
  in
  let adapter = "acp:" ^ acp.name in
  Agent.set_engine agent { engine = Composer; adapter = Some (Acp acp.name) };
  Agent.set_model agent (External_model.pending ~adapter);
  Agent.subscribe agent ~f:print_event;
  f agent;
  Composer_runner.close composer
;;

let prompt agent text =
  Or_error.ok_exn (Agent.prompt agent text);
  Agent.wait_idle agent
;;

let show agent =
  let session = Agent.session agent in
  let state = Agent.state agent in
  printf
    "context %d of %d; compactions %d\n"
    state.context_tokens
    state.model.context_window
    (List.count (Session.active_path session) ~f:(fun e ->
       match e.payload with
       | Compaction _ -> true
       | _ -> false))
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
    "without a compact command: /compact summarises into a new thread, by its \
     own model"
  =
  with_agent Script.default
  @@ fun agent ->
  prompt agent "first";
  prompt agent "second";
  show agent;
  [%expect
    {|
    agent: new thread s1
    agent: prompt on s1: "first"
    assistant: "xxxxx..."
    agent: prompt on s1: "second"
    assistant: "Done."
    context 1000 of 10000; compactions 0
    |}];
  print_s [%sexp (Agent.compact agent : string Or_error.t)];
  prompt agent "third";
  show agent;
  spends agent;
  [%expect
    {|
    external completion: acp:opencode/default, Summary
    compacted: "SUMMARY-OF-EARLIER"
    (Ok SUMMARY-OF-EARLIER)
    agent: new thread s2
    agent: prompt on s2: "third" (handed the summary)
    assistant: "Done."
    context 1000 of 10000; compactions 1
    spend: in=300 out=20 $0.0020
    |}]
;;

let%expect_test
    "without a compact command: a full context is summarised between turns"
  =
  with_agent
    { Script.default with used = (fun turn -> if turn = 2 then 9000 else 1000) }
  @@ fun agent ->
  prompt agent "first";
  prompt agent "second";
  prompt agent "third";
  show agent;
  [%expect
    {|
    agent: new thread s1
    agent: prompt on s1: "first"
    assistant: "xxxxx..."
    agent: prompt on s1: "second"
    assistant: "Done."
    external completion: acp:opencode/default, Summary
    compacted: "SUMMARY-OF-EARLIER"
    agent: new thread s2
    agent: prompt on s2: "third" (handed the summary)
    assistant: "Done."
    context 1000 of 10000; compactions 1
    |}]
;;

let%expect_test
    "without a compact command or the harnesses' completions: no summary, and \
     what to do"
  =
  with_agent
    ~external_complete:None
    { Script.default with used = (fun turn -> if turn = 2 then 9000 else 1000) }
  @@ fun agent ->
  prompt agent "first";
  prompt agent "second";
  print_s [%sexp (Agent.compact agent : string Or_error.t)];
  show agent;
  [%expect
    {|
    agent: new thread s1
    agent: prompt on s1: "first"
    assistant: "xxxxx..."
    agent: prompt on s1: "second"
    assistant: "Done."
    notice: auto-compaction failed: cannot summarise with acp:opencode/default: its harness is not available here; choose a model to summarise with: /compaction model MODEL
    (Error
     "cannot summarise with acp:opencode/default: its harness is not available here; choose a model to summarise with: /compaction model MODEL")
    context 9000 of 10000; compactions 0
    |}]
;;

let%expect_test "without a compact command: compaction_model summarises" =
  List.iter
    [ "acp:antigravity/gemini-3-flash"
    ; "acp:antigravity/gpt-oss-120b"
    ; "claude-haiku-4-5"
    ]
    ~f:(fun model ->
      printf "-- %s\n" model;
      with_agent ~config:[ "compaction_model", `String model ] Script.default
      @@ fun agent ->
      prompt agent "first";
      prompt agent "second";
      print_s [%sexp (Agent.compact agent : string Or_error.t)];
      spends agent);
  [%expect
    {|
    -- acp:antigravity/gemini-3-flash
    agent: new thread s1
    agent: prompt on s1: "first"
    assistant: "xxxxx..."
    agent: prompt on s1: "second"
    assistant: "Done."
    external completion: acp:antigravity/gemini-3-flash, Summary
    compacted: "SUMMARY-OF-EARLIER"
    (Ok SUMMARY-OF-EARLIER)
    spend: in=300 out=20 $0.0020
    -- acp:antigravity/gpt-oss-120b
    agent: new thread s1
    agent: prompt on s1: "first"
    assistant: "xxxxx..."
    agent: prompt on s1: "second"
    assistant: "Done."
    external completion: acp:antigravity/gpt-oss-120b, Summary
    compacted: "SUMMARY-OF-EARLIER"
    (Ok SUMMARY-OF-EARLIER)
    spend: in=300 out=20 $0.0020
    -- claude-haiku-4-5
    agent: new thread s1
    agent: prompt on s1: "first"
    assistant: "xxxxx..."
    agent: prompt on s1: "second"
    assistant: "Done."
    prigh's request with anthropic/claude-haiku-4-5
    compacted: "SUMMARY-OF-EARLIER"
    (Ok SUMMARY-OF-EARLIER)
    spend: in=10 out=5 $0.0000
    |}]
;;

let%expect_test "with a compact command: /compact and a full context send it" =
  with_agent
    { Script.default with
      commands = true
    ; used = (fun turn -> if turn = 2 then 9000 else 1000)
    }
  @@ fun agent ->
  prompt agent "first";
  print_s [%sexp (Agent.compact agent : string Or_error.t)];
  prompt agent "second";
  prompt agent "third";
  show agent;
  [%expect
    {|
    agent: new thread s1
    agent: prompt on s1: "first"
    assistant: "xxxxx..."
    agent: prompt on s1: "/compact"
    notice: OpenCode compacted its context
    assistant: "Compacted."
    (Ok "")
    agent: prompt on s1: "second"
    assistant: "Done."
    agent: prompt on s1: "/compact"
    notice: OpenCode compacted its context
    assistant: "Compacted."
    agent: prompt on s1: "third"
    assistant: "Done."
    context 1000 of 10000; compactions 0
    |}]
;;

let%expect_test
    "Antigravity has /compact before it lists it: on request, with \
     instructions, and when full"
  =
  with_agent
    ~acp:"antigravity"
    ~external_complete:None
    { Script.default with used = (fun turn -> if turn = 1 then 9000 else 1000) }
  @@ fun agent ->
  (* Not started yet: nothing known of it but what it always has. *)
  print_s [%sexp ((Agent.capabilities agent).compact : Capabilities.Compact.t)];
  print_s
    [%sexp (Agent.compact ~instructions:"the parser" agent : string Or_error.t)];
  prompt agent "first";
  prompt agent "second";
  show agent;
  [%expect
    {|
    Command
    agent: new thread s1
    notice: Antigravity's /compact does not accept focus instructions; compacting without them
    agent: prompt on s1: "/compact"
    notice: Antigravity compacted its context
    assistant: "Compacted."
    (Ok "")
    agent: prompt on s1: "first"
    assistant: "xxxxx..."
    agent: prompt on s1: "/compact"
    notice: Antigravity compacted its context
    assistant: "Compacted."
    agent: prompt on s1: "second"
    assistant: "Done."
    context 1000 of 10000; compactions 0
    |}]
;;

let%expect_test
    "after its /compact, without a new size: unknown, not compacted again"
  =
  with_agent
    { Script.default with
      commands = true
    ; used = (fun turn -> if turn = 1 then 9000 else 0)
    }
  @@ fun agent ->
  prompt agent "first";
  show agent;
  prompt agent "second";
  prompt agent "third";
  show agent;
  [%expect
    {|
    agent: new thread s1
    agent: prompt on s1: "first"
    assistant: "xxxxx..."
    agent: prompt on s1: "/compact"
    notice: OpenCode compacted its context
    assistant: "Compacted."
    context 0 of 10000; compactions 0
    agent: prompt on s1: "second"
    assistant: "Done."
    agent: prompt on s1: "third"
    assistant: "Done."
    context 4 of 10000; compactions 0
    |}]
;;

let%expect_test
    "after its /compact, without a new size: compacted again once it refills"
  =
  with_agent
    { Script.default with
      commands = true
    ; used = (fun turn -> if turn = 1 then 9000 else 0)
    ; long =
        (fun n ->
          match n with
          | 1 -> 40_000
          | 3 -> 34_000
          | _ -> 0)
    }
  @@ fun agent ->
  prompt agent "first";
  prompt agent "second";
  show agent;
  prompt agent "third";
  show agent;
  prompt agent "fourth";
  show agent;
  [%expect
    {|
    agent: new thread s1
    agent: prompt on s1: "first"
    assistant: "xxxxx..."
    agent: prompt on s1: "/compact"
    notice: OpenCode compacted its context
    assistant: "Compacted."
    agent: prompt on s1: "second"
    assistant: "Done."
    context 2 of 10000; compactions 0
    agent: prompt on s1: "third"
    assistant: "xxxxx..."
    agent: prompt on s1: "/compact"
    notice: OpenCode compacted its context
    assistant: "Compacted."
    context 0 of 10000; compactions 0
    agent: prompt on s1: "fourth"
    assistant: "Done."
    context 2 of 10000; compactions 0
    |}]
;;

let%expect_test "after its /compact, reopened: the size it left, not compacted" =
  with_agent
    { Script.default with
      commands = true
    ; used = (fun turn -> if turn = 1 then 9000 else 0)
    ; compact_update = Some {|"compactionId":"k1","tokensAfter":1500|}
    }
  @@ fun agent ->
  prompt agent "first";
  let session = Agent.session agent in
  let reopened = Or_error.ok_exn (Session.load (Session.path session)) in
  printf
    "recorded %d, reopened %d\n"
    (Session.context_tokens session)
    (Session.context_tokens reopened);
  [%expect
    {|
    agent: new thread s1
    agent: prompt on s1: "first"
    assistant: "xxxxx..."
    agent: prompt on s1: "/compact"
    notice: OpenCode compacted its context
    assistant: "Compacted."
    recorded 1500, reopened 1500
    |}]
;;

let%expect_test "a /compact that says it takes input: with the instructions" =
  with_agent { Script.default with commands = true; compact_input = true }
  @@ fun agent ->
  prompt agent "first";
  print_s
    [%sexp (Agent.compact ~instructions:"the parser" agent : string Or_error.t)];
  [%expect
    {|
    agent: new thread s1
    agent: prompt on s1: "first"
    assistant: "xxxxx..."
    agent: prompt on s1: "/compact the parser"
    notice: OpenCode compacted its context
    assistant: "Compacted."
    (Ok "")
    |}]
;;

let%expect_test "its /compact saying it compacted: once, with the size it left" =
  with_agent
    { Script.default with
      commands = true
    ; used = (fun _ -> 0)
    ; compact_update =
        Some {|"compactionId":"k1","tokensBefore":9000,"tokensAfter":1500|}
    }
  @@ fun agent ->
  prompt agent "first";
  print_s [%sexp (Agent.compact agent : string Or_error.t)];
  show agent;
  [%expect
    {|
    agent: new thread s1
    agent: prompt on s1: "first"
    assistant: "xxxxx..."
    agent: prompt on s1: "/compact"
    notice: OpenCode compacted its context (9000 → 1500 tokens)
    assistant: "Compacted."
    (Ok "")
    context 1500 of 0; compactions 0
    |}]
;;

let%expect_test
    "compacted by itself mid-turn, without a new size: not compacted again"
  =
  with_agent
    { Script.default with
      used = (fun turn -> if turn = 1 then 5000 else 0)
    ; native = (fun turn -> Option.some_if (turn = 2) {|"compactionId":"n1"|})
    }
  @@ fun agent ->
  prompt agent "first";
  prompt agent "second";
  show agent;
  prompt agent "third";
  show agent;
  [%expect
    {|
    agent: new thread s1
    agent: prompt on s1: "first"
    assistant: "xxxxx..."
    agent: prompt on s1: "second"
    notice: OpenCode compacted its context
    assistant: "Done."
    context 0 of 10000; compactions 0
    agent: prompt on s1: "third"
    assistant: "Done."
    context 2 of 10000; compactions 0
    |}]
;;

let%expect_test
    "Antigravity's turn totals span its compactions: not the size it left"
  =
  with_agent
    ~acp:"antigravity"
    { Script.default with
      used = (fun turn -> if turn = 1 then 9000 else 0)
    ; compact_update = Some {|"compactionId":"k1"|}
    ; native = (fun turn -> Option.some_if (turn = 3) {|"compactionId":"n1"|})
    ; turn_input = Some 9000
    }
  @@ fun agent ->
  let recorded () =
    List.iter
      (Session.active_path (Agent.session agent))
      ~f:(fun e ->
        match e.payload with
        | Agent_compacted { tokens_after } ->
          printf
            "recorded: %s\n"
            (Option.value_map tokens_after ~default:"unknown" ~f:Int.to_string)
        | _ -> ())
  in
  prompt agent "first";
  show agent;
  prompt agent "second";
  prompt agent "third";
  show agent;
  recorded ();
  [%expect
    {|
    agent: new thread s1
    agent: prompt on s1: "first"
    assistant: "xxxxx..."
    agent: prompt on s1: "/compact"
    notice: Antigravity compacted its context
    assistant: "Compacted."
    context 0 of 10000; compactions 0
    agent: prompt on s1: "second"
    assistant: "Done."
    agent: prompt on s1: "third"
    notice: Antigravity compacted its context
    assistant: "Done."
    context 0 of 10000; compactions 0
    recorded: unknown
    recorded: unknown
    |}]
;;

let%expect_test "an agent that does not say how full its context is" =
  with_agent { Script.default with used = (fun _ -> 0) }
  @@ fun agent ->
  prompt agent "first";
  prompt agent "second";
  (* The session's estimate, of no known window: not compacted. *)
  show agent;
  [%expect
    {|
    agent: new thread s1
    agent: prompt on s1: "first"
    assistant: "xxxxx..."
    agent: prompt on s1: "second"
    assistant: "Done."
    context 10037 of 0; compactions 0
    |}]
;;

let%expect_test "context windows of external models" =
  List.iter
    [ "acp:antigravity", "gemini-3.1-pro", Some "Gemini 3.1 Pro (High)"
    ; ( "acp:antigravity"
      , "claude-sonnet-4-6"
      , Some "Claude Sonnet 4.6 (Thinking)" )
    ; "acp:antigravity", "gpt-oss-120b", Some "GPT-OSS 120B (Medium)"
    ; "acp:antigravity", "default", None
    ; "acp:antigravity", "gemini-4-neon-xhigh", None
    ; "backend:acp:antigravity", "gemini-helium", None
    ; "acp:antigravity", "opaque", Some "Gemini Helium (High)"
    ; "acp:antigravity", "gemini-4-carbon", None
    ; "acp:other", "gemini-4-neon", None
    ; "claude", "claude-opus-4-6", None
    ; "claude", "claude-opus-4-7", None
    ; "backend:claude", "sonnet", Some "Sonnet 5.6"
    ; "claude", "claude-haiku-5-5", None
    ; "claude", "claude-fable-5-2", None
    ; "claude", "claude-mythos-5", None
    ; "claude", "opus[1m]", Some "Opus (1M context)"
    ; "codex", "gpt-5", None
    ; "backend:codex", "gpt-5", None
    ; "backend:claude", "default", None
    ; "backend:claude", "sonnet[1m]", None
    ; "codex", "gpt-6.3-astra", None
    ; "backend:codex", "gpt-6.2-sol", None
    ]
    ~f:(fun (adapter, id, name) ->
      printf
        "%s/%s: %d\n"
        adapter
        id
        (External_model.model ~adapter ?name id).context_window);
  let resolved id =
    let model =
      External_model.model
        ~adapter:"backend:claude"
        ~name:"Opus 5.6"
        ~resolved:id
        "opus"
    in
    printf "resolved %s: %d\n" id model.context_window
  in
  List.iter
    [ "claude-opus-5-6"; "claude-opus-4-6"; "claude-opus-4-6[1m]" ]
    ~f:resolved;
  let reported adapter id context_window =
    let model = External_model.model ~adapter ~context_window id in
    printf "reported %s: %d\n" adapter model.context_window
  in
  reported "codex" "gpt-6.3-astra" 872_000;
  reported "backend:codex" "gpt-6.2-sol" 475_000;
  reported "claude" "claude-opus-5-6" 200_000;
  reported "acp:antigravity" "gemini-4-neon" 524_288;
  [%expect
    {|
    acp:antigravity/gemini-3.1-pro: 1048576
    acp:antigravity/claude-sonnet-4-6: 200000
    acp:antigravity/gpt-oss-120b: 131072
    acp:antigravity/default: 0
    acp:antigravity/gemini-4-neon-xhigh: 512000
    backend:acp:antigravity/gemini-helium: 512000
    acp:antigravity/opaque: 512000
    acp:antigravity/gemini-4-carbon: 1048576
    acp:other/gemini-4-neon: 1048576
    claude/claude-opus-4-6: 200000
    claude/claude-opus-4-7: 1000000
    backend:claude/sonnet: 1000000
    claude/claude-haiku-5-5: 1000000
    claude/claude-fable-5-2: 1000000
    claude/claude-mythos-5: 1000000
    claude/opus[1m]: 1000000
    codex/gpt-5: 200000
    backend:codex/gpt-5: 200000
    backend:claude/default: 200000
    backend:claude/sonnet[1m]: 1000000
    codex/gpt-6.3-astra: 258400
    backend:codex/gpt-6.2-sol: 475000
    resolved claude-opus-5-6: 1000000
    resolved claude-opus-4-6: 200000
    resolved claude-opus-4-6[1m]: 1000000
    reported codex: 872000
    reported backend:codex: 475000
    reported claude: 200000
    reported acp:antigravity: 524288
    |}]
;;
