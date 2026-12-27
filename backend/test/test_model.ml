open! Core
open! Prigh

let%expect_test "model RPC includes long-prompt rates only when applicable" =
  let model = Or_error.ok_exn (Model.resolve "openai/gpt-6.1-sol") in
  let show long_prompt =
    let cost : Model.Cost.t =
      { input = 2.; output = 10.; cache_read = 1.; long_prompt }
    in
    Rpc_json.model { model with cost }
    |> Jsonaf.member "cost"
    |> Option.value_exn
    |> Jsonaf.to_string
    |> print_endline
  in
  show None;
  show (Some { above = 100; input = 4.; output = 15.; cache_read = 2. });
  [%expect
    {|
    {"input":2,"output":10,"cache_read":1}
    {"input":2,"output":10,"cache_read":1,"long_prompt":{"above":100,"input":4,"output":15,"cache_read":2}}
    |}]
;;

let show query =
  match Model.resolve query with
  | Ok m -> print_s [%sexp (query : string), (m : Model.t)]
  | Error e -> print_s [%sexp (query : string), (e : Error.t)]
;;

let%expect_test "GPT-6.1 Sol on the OpenAI API and Codex" =
  show "openai/gpt-6.1-sol";
  show "openai-codex/gpt-6.1-sol";
  show "GPT-6.1 Sol";
  show "gpt-6-sol";
  [%expect
    {|
    (openai/gpt-6.1-sol
     ((id gpt-6.1-sol) (provider Openai) (name "GPT-6.1 Sol")
      (context_window 1050000) (max_output 128000)
      (thinking_levels (Low Medium High Xhigh Max)) (can_disable_thinking false)
      (thinking_default ((On (Medium))))
      (thinking_style (Effort (off_is_none false)))
      (cost
       ((input 2) (output 10) (cache_read 0.1)
        (long_prompt ((above 272000) (input 4) (output 15) (cache_read 0.2)))))
      (supports_images true) (native_computer Openai) (legacy false)))
    (openai-codex/gpt-6.1-sol
     ((id gpt-6.1-sol) (provider Openai_codex) (name "GPT-6.1 Sol")
      (context_window 500000) (max_output 128000)
      (thinking_levels (Low Medium High Xhigh Max)) (can_disable_thinking false)
      (thinking_default ((On (Medium))))
      (thinking_style (Effort (off_is_none false)))
      (cost
       ((input 2) (output 10) (cache_read 0.1)
        (long_prompt ((above 272000) (input 4) (output 15) (cache_read 0.2)))))
      (supports_images true) (legacy false)))
    ("GPT-6.1 Sol"
     "model \"GPT-6.1 Sol\" is ambiguous; one of: openai/gpt-6.1-sol, openai-codex/gpt-6.1-sol")
    (gpt-6-sol
     ((id gpt-6-sol) (provider Openai) (name "GPT-6 Sol")
      (context_window 1050000) (max_output 128000)
      (thinking_levels (Low Medium High Xhigh Max)) (can_disable_thinking true)
      (thinking_default ((On (Medium))))
      (thinking_style (Effort (off_is_none true)))
      (cost
       ((input 2) (output 10) (cache_read 0.2)
        (long_prompt ((above 272000) (input 4) (output 15) (cache_read 0.4)))))
      (supports_images true) (native_computer Openai) (legacy false)))
    |}]
;;

let%expect_test "GPT-6.2 Astra and Sol on the OpenAI API and Codex" =
  show "openai/gpt-6.2-astra";
  show "openai-codex/gpt-6.2-sol";
  show "GPT-6.2 Sol";
  [%expect
    {|
    (openai/gpt-6.2-astra
     ((id gpt-6.2-astra) (provider Openai) (name "GPT-6.2 Astra")
      (context_window 1050000) (max_output 128000)
      (thinking_levels (Low Medium High Xhigh Max)) (can_disable_thinking false)
      (thinking_default ()) (thinking_style (Effort (off_is_none false)))
      (cost
       ((input 8) (output 40) (cache_read 0.4)
        (long_prompt ((above 272000) (input 16) (output 60) (cache_read 0.8)))))
      (supports_images true) (native_computer Openai) (legacy false)))
    (openai-codex/gpt-6.2-sol
     ((id gpt-6.2-sol) (provider Openai_codex) (name "GPT-6.2 Sol")
      (context_window 500000) (max_output 128000)
      (thinking_levels (Low Medium High Xhigh Max)) (can_disable_thinking false)
      (thinking_default ((On (Medium))))
      (thinking_style (Effort (off_is_none false)))
      (cost
       ((input 2) (output 10) (cache_read 0.1)
        (long_prompt ((above 272000) (input 4) (output 15) (cache_read 0.2)))))
      (supports_images true) (legacy false)))
    ("GPT-6.2 Sol"
     "model \"GPT-6.2 Sol\" is ambiguous; one of: openai/gpt-6.2-sol, openai-codex/gpt-6.2-sol")
    |}]
;;

let%expect_test "GPT-6.3 Astra on the OpenAI API and Codex" =
  show "openai/gpt-6.3-astra";
  show "openai-codex/gpt-6.3-astra";
  show "GPT-6.3 Astra";
  [%expect
    {|
    (openai/gpt-6.3-astra
     ((id gpt-6.3-astra) (provider Openai) (name "GPT-6.3 Astra")
      (context_window 1050000) (max_output 128000)
      (thinking_levels (Low Medium High Xhigh Max)) (can_disable_thinking false)
      (thinking_default ()) (thinking_style (Effort (off_is_none false)))
      (cost
       ((input 8) (output 40) (cache_read 0.4)
        (long_prompt ((above 272000) (input 16) (output 60) (cache_read 0.8)))))
      (supports_images true) (native_computer Openai) (legacy false)))
    (openai-codex/gpt-6.3-astra
     ((id gpt-6.3-astra) (provider Openai_codex) (name "GPT-6.3 Astra")
      (context_window 272000) (max_output 128000)
      (thinking_levels (Low Medium High Xhigh Max)) (can_disable_thinking false)
      (thinking_default ()) (thinking_style (Effort (off_is_none false)))
      (cost
       ((input 8) (output 40) (cache_read 0.4)
        (long_prompt ((above 272000) (input 16) (output 60) (cache_read 0.8)))))
      (supports_images true) (legacy false)))
    ("GPT-6.3 Astra"
     "model \"GPT-6.3 Astra\" is ambiguous; one of: openai/gpt-6.3-astra, openai-codex/gpt-6.3-astra")
    |}]
;;

let%expect_test "GPT-6.1 Sol cost: cached input is billed at the cache rate" =
  let m = Option.value_exn (Model.find "openai-codex/gpt-6.1-sol") in
  print_s
    [%sexp
      (Model.cost_usd
         m
         { input = 100_000; cache_read = 50_000; output = 14_500 }
       : float)];
  [%expect {| 0.25 |}]
;;

let%expect_test "Claude 5.6 and Sonnet 5.5 rates per million tokens" =
  List.iter
    [ "claude-opus-5-6"; "claude-sonnet-5-6"; "claude-sonnet-5-5" ]
    ~f:(fun id ->
      let m = Option.value_exn (Model.find id) in
      printf
        "%s: %d context, %g input, %g cached, %g output\n"
        id
        m.context_window
        m.cost.input
        m.cost.cache_read
        m.cost.output);
  [%expect
    {|
    claude-opus-5-6: 1000000 context, 4 input, 0.2 cached, 20 output
    claude-sonnet-5-6: 1000000 context, 2 input, 0.1 cached, 10 output
    claude-sonnet-5-5: 1000000 context, 2 input, 0.1 cached, 10 output
    |}]
;;

let%expect_test "long prompts: the whole request at the higher prices" =
  List.iter
    [ "anthropic/claude-haiku-5-5", 100_000
    ; "anthropic/claude-haiku-5-5", 100_001
    ; "openai/gpt-5.5-pro", 272_000
    ; "openai/gpt-5.5-pro", 272_001
    ; "openai/gpt-6.3-astra", 272_000
    ; "openai/gpt-6.3-astra", 272_001
    ; "openai-codex/gpt-6.2-sol", 272_001
    ; "openai/gpt-5.6-sol", 272_001
    ]
    ~f:(fun (key, input) ->
      let m = Option.value_exn (Model.find key) in
      let cost =
        Model.cost_usd m { input; cache_read = 50_000; output = 10_000 }
      in
      printf "%s %d: %.6f\n" key input cost);
  [%expect
    {|
    anthropic/claude-haiku-5-5 100000: 0.010500
    anthropic/claude-haiku-5-5 100001: 0.052500
    openai/gpt-5.5-pro 272000: 8.460000
    openai/gpt-5.5-pro 272001: 16.020060
    openai/gpt-6.3-astra 272000: 2.196000
    openai/gpt-6.3-astra 272001: 4.192016
    openai-codex/gpt-6.2-sol 272001: 1.048004
    openai/gpt-5.6-sol 272001: 2.720010
    |}]
;;

let%expect_test "unknown models: suggestions stay within a named provider" =
  List.iter [ "anthropic/nope"; "opus-55"; "nosuch/claude-opus" ] ~f:(fun q ->
    match Model.resolve q with
    | Ok m -> print_endline (Model.key m)
    | Error e -> print_endline (Error.to_string_hum e));
  [%expect
    {|
    unknown model "anthropic/nope"; did you mean: anthropic/claude-opus-5 (Claude Opus 5), anthropic/claude-fable-5 (Claude Fable 5), anthropic/claude-opus-4-5 (Claude Opus 4.5 (latest))
    unknown model "opus-55"; did you mean: openai/gpt-5 (GPT-5), openai/gpt-5.5 (GPT-5.5), openai/gpt-4o (GPT-4o)
    unknown model "nosuch/claude-opus"; did you mean: anthropic/claude-opus-5 (Claude Opus 5), anthropic/claude-opus-4-5 (Claude Opus 4.5 (latest)), anthropic/claude-opus-4-6 (Claude Opus 4.6)
    |}]
;;

let%expect_test
    "every built-in model's thinking: options, provider's default, style"
  =
  let options m =
    String.concat
      ~sep:" "
      (List.map (Model.thinking_options m) ~f:Thinking.to_string)
  in
  List.iter Model.all ~f:(fun (m : Model.t) ->
    printf
      "%-36s %-42s %-8s %s\n"
      (Model.key m)
      (options m)
      (Option.value_map m.thinking_default ~default:"?" ~f:Thinking.to_string)
      (Sexp.to_string [%sexp (m.thinking_style : Model.Thinking_style.t)]));
  [%expect
    {|
    anthropic/claude-fable-5             default low medium high xhigh max          high     Adaptive
    anthropic/claude-fable-5-1           default low medium high xhigh max          high     Adaptive
    anthropic/claude-fable-5-2           default low medium high xhigh max          high     Adaptive
    anthropic/claude-haiku-4-5           off default low medium high xhigh max      medium   (Budget(effort false))
    anthropic/claude-haiku-4-5-20251001  off default low medium high xhigh max      medium   (Budget(effort false))
    anthropic/claude-haiku-5-5           off default low medium high xhigh max      medium   Adaptive
    anthropic/claude-mythos-5            default low medium high xhigh max          high     Adaptive
    anthropic/claude-mythos-5-1          default low medium high xhigh max          high     Adaptive
    anthropic/claude-mythos-5-2          default low medium high xhigh max          high     Adaptive
    anthropic/claude-opus-4-5            off default low medium high                high     (Budget(effort true))
    anthropic/claude-opus-4-5-20251101   off default low medium high                high     (Budget(effort true))
    anthropic/claude-opus-4-6            off default low medium high max            high     Adaptive
    anthropic/claude-opus-4-7            off default low medium high xhigh max      high     Adaptive
    anthropic/claude-opus-4-8            off default low medium high xhigh max      high     Adaptive
    anthropic/claude-opus-5              off default low medium high xhigh max      high     Adaptive
    anthropic/claude-opus-5-5            default low medium high xhigh max          medium   Adaptive
    anthropic/claude-opus-5-6            default low medium high xhigh max          medium   Adaptive
    anthropic/claude-sonnet-4-5          off default low medium high xhigh max      medium   (Budget(effort false))
    anthropic/claude-sonnet-4-5-20250929 off default low medium high xhigh max      medium   (Budget(effort false))
    anthropic/claude-sonnet-4-6          off default low medium high max            high     Adaptive
    anthropic/claude-sonnet-5            off default low medium high xhigh max      high     Adaptive
    anthropic/claude-sonnet-5-5          off default low medium high xhigh max      high     Adaptive_between_tools
    anthropic/claude-sonnet-5-6          default low medium high xhigh max          medium   Adaptive
    openai/chat-latest                   off                                        ?        (Effort(off_is_none false))
    openai/gpt-4.1                       off                                        ?        (Effort(off_is_none false))
    openai/gpt-4.1-mini                  off                                        ?        (Effort(off_is_none false))
    openai/gpt-4o                        off                                        ?        (Effort(off_is_none false))
    openai/gpt-4o-2024-08-06             off                                        ?        (Effort(off_is_none false))
    openai/gpt-4o-2024-11-20             off                                        ?        (Effort(off_is_none false))
    openai/gpt-4o-mini                   off                                        ?        (Effort(off_is_none false))
    openai/gpt-5                         default minimal low medium high            medium   (Effort(off_is_none false))
    openai/gpt-5-mini                    default minimal low medium high            medium   (Effort(off_is_none false))
    openai/gpt-5-nano                    default minimal low medium high            medium   (Effort(off_is_none false))
    openai/gpt-5-pro                     default high                               high     (Effort(off_is_none false))
    openai/gpt-5.1                       off default low medium high                off      (Effort(off_is_none true))
    openai/gpt-5.2                       off default low medium high xhigh          off      (Effort(off_is_none true))
    openai/gpt-5.2-pro                   default medium high xhigh                  ?        (Effort(off_is_none false))
    openai/gpt-5.3-codex                 default low medium high xhigh              ?        (Effort(off_is_none false))
    openai/gpt-5.4                       off default low medium high xhigh          off      (Effort(off_is_none true))
    openai/gpt-5.4-mini                  off default low medium high xhigh          off      (Effort(off_is_none true))
    openai/gpt-5.4-nano                  off default low medium high xhigh          off      (Effort(off_is_none true))
    openai/gpt-5.4-pro                   default medium high xhigh                  medium   (Effort(off_is_none false))
    openai/gpt-5.5                       off default low medium high xhigh          medium   (Effort(off_is_none true))
    openai/gpt-5.5-pro                   default medium high xhigh                  high     (Effort(off_is_none false))
    openai/gpt-5.6-luna                  off default low medium high xhigh max      medium   (Effort(off_is_none true))
    openai/gpt-5.6-sol                   off default low medium high xhigh max      medium   (Effort(off_is_none true))
    openai/gpt-5.6-terra                 off default low medium high xhigh max      medium   (Effort(off_is_none true))
    openai/gpt-6-astra                   default low medium high xhigh max          ?        (Effort(off_is_none false))
    openai/gpt-6-luna                    off default low medium high xhigh max      medium   (Effort(off_is_none true))
    openai/gpt-6-sol                     off default low medium high xhigh max      medium   (Effort(off_is_none true))
    openai/gpt-6.1-sol                   default low medium high xhigh max          medium   (Effort(off_is_none false))
    openai/gpt-6.1-terra                 off default low medium high xhigh max      medium   (Effort(off_is_none true))
    openai/gpt-6.2-astra                 default low medium high xhigh max          ?        (Effort(off_is_none false))
    openai/gpt-6.2-sol                   default low medium high xhigh max          medium   (Effort(off_is_none false))
    openai/gpt-6.3-astra                 default low medium high xhigh max          ?        (Effort(off_is_none false))
    openai/gpt-realtime-2.1              default minimal low medium high xhigh      low      (Effort(off_is_none false))
    openai/o3                            default low medium high                    medium   (Effort(off_is_none false))
    openai/o3-pro                        default low medium high                    medium   (Effort(off_is_none false))
    openai-codex/gpt-5.6-luna            off default low medium high xhigh max      medium   (Effort(off_is_none true))
    openai-codex/gpt-5.6-sol             off default low medium high xhigh max      medium   (Effort(off_is_none true))
    openai-codex/gpt-5.6-terra           off default low medium high xhigh max      medium   (Effort(off_is_none true))
    openai-codex/gpt-6-astra             default low medium high xhigh max          ?        (Effort(off_is_none false))
    openai-codex/gpt-6-luna              off default low medium high xhigh max      medium   (Effort(off_is_none true))
    openai-codex/gpt-6-sol               off default low medium high xhigh max      medium   (Effort(off_is_none true))
    openai-codex/gpt-6.1-sol             default low medium high xhigh max          medium   (Effort(off_is_none false))
    openai-codex/gpt-6.1-terra           off default low medium high xhigh max      medium   (Effort(off_is_none true))
    openai-codex/gpt-6.2-astra           default low medium high xhigh max          ?        (Effort(off_is_none false))
    openai-codex/gpt-6.2-sol             default low medium high xhigh max          medium   (Effort(off_is_none false))
    openai-codex/gpt-6.3-astra           default low medium high xhigh max          ?        (Effort(off_is_none false))
    deepseek/deepseek-flash              off default low high max                   high     (Effort(off_is_none false))
    deepseek/deepseek-v4-pro             off default low high max                   high     (Effort(off_is_none false))
    |}]
;;

let%expect_test "clamping to a model's options" =
  let models =
    [ "claude-opus-4-5"
    ; "claude-opus-4-6"
    ; "claude-opus-5-5"
    ; "gpt-5"
    ; "o3"
    ; "gpt-6.1-sol"
    ; "deepseek-flash"
    ; "gpt-4.1"
    ]
  in
  let settings : Thinking.t list =
    Off
    :: On None
    :: List.map Thinking.Level.all ~f:(fun l -> Thinking.On (Some l))
  in
  printf "%-18s" "";
  List.iter settings ~f:(fun s -> printf " %-8s" (Thinking.to_string s));
  print_endline "";
  List.iter models ~f:(fun id ->
    match Model.find id with
    | None -> printf "%s: not found\n" id
    | Some m ->
      printf "%-18s" id;
      List.iter settings ~f:(fun s ->
        printf " %-8s" (Thinking.to_string (Model.clamp_thinking m s)));
      print_endline "");
  [%expect
    {|
                       off      default  minimal  low      medium   high     xhigh    max
    claude-opus-4-5    off      default  low      low      medium   high     high     high
    claude-opus-4-6    off      default  low      low      medium   high     high     max
    claude-opus-5-5    default  default  low      low      medium   high     xhigh    max
    gpt-5              default  default  minimal  low      medium   high     high     high
    o3                 default  default  low      low      medium   high     high     high
    gpt-6.1-sol        default  default  low      low      medium   high     xhigh    max
    deepseek-flash     off      default  low      low      low      high     high     max
    gpt-4.1            off      off      off      off      off      off      off      off
    |}]
;;

let%expect_test "legacy models: out of the pickers, still resolvable" =
  let keys ~legacy =
    List.filter Model.all ~f:(fun m -> Bool.equal m.legacy legacy)
    |> List.map ~f:Model.key
  in
  print_s [%sexp "shown", (keys ~legacy:false : string list)];
  print_s [%sexp "legacy", (keys ~legacy:true : string list)];
  (* Old sessions and [/model <id>] still find them. *)
  List.iter
    [ "anthropic/claude-opus-4-6"; "gpt-5.5"; "openai-codex/gpt-5.6-sol" ]
    ~f:(fun q ->
      match Model.resolve q with
      | Ok m ->
        print_s [%sexp (q : string), (Model.key m : string), (m.legacy : bool)]
      | Error e -> print_s [%sexp (e : Error.t)]);
  let json = Rpc_json.model (Option.value_exn (Model.find "claude-opus-4-6")) in
  print_s
    [%sexp
      (Jsonaf.member "legacy" json |> Option.map ~f:Jsonaf.to_string
       : string option)];
  [%expect
    {|
    (shown
     (anthropic/claude-fable-5 anthropic/claude-fable-5-1
      anthropic/claude-fable-5-2 anthropic/claude-haiku-5-5
      anthropic/claude-mythos-5 anthropic/claude-mythos-5-1
      anthropic/claude-mythos-5-2 anthropic/claude-opus-5
      anthropic/claude-opus-5-5 anthropic/claude-opus-5-6
      anthropic/claude-sonnet-5 anthropic/claude-sonnet-5-5
      anthropic/claude-sonnet-5-6 openai/chat-latest openai/gpt-6-astra
      openai/gpt-6-luna openai/gpt-6-sol openai/gpt-6.1-sol openai/gpt-6.1-terra
      openai/gpt-6.2-astra openai/gpt-6.2-sol openai/gpt-6.3-astra openai/o3
      openai/o3-pro openai-codex/gpt-6-astra openai-codex/gpt-6-luna
      openai-codex/gpt-6-sol openai-codex/gpt-6.1-sol openai-codex/gpt-6.1-terra
      openai-codex/gpt-6.2-astra openai-codex/gpt-6.2-sol
      openai-codex/gpt-6.3-astra deepseek/deepseek-flash
      deepseek/deepseek-v4-pro))
    (legacy
     (anthropic/claude-haiku-4-5 anthropic/claude-haiku-4-5-20251001
      anthropic/claude-opus-4-5 anthropic/claude-opus-4-5-20251101
      anthropic/claude-opus-4-6 anthropic/claude-opus-4-7
      anthropic/claude-opus-4-8 anthropic/claude-sonnet-4-5
      anthropic/claude-sonnet-4-5-20250929 anthropic/claude-sonnet-4-6
      openai/gpt-4.1 openai/gpt-4.1-mini openai/gpt-4o openai/gpt-4o-2024-08-06
      openai/gpt-4o-2024-11-20 openai/gpt-4o-mini openai/gpt-5 openai/gpt-5-mini
      openai/gpt-5-nano openai/gpt-5-pro openai/gpt-5.1 openai/gpt-5.2
      openai/gpt-5.2-pro openai/gpt-5.3-codex openai/gpt-5.4 openai/gpt-5.4-mini
      openai/gpt-5.4-nano openai/gpt-5.4-pro openai/gpt-5.5 openai/gpt-5.5-pro
      openai/gpt-5.6-luna openai/gpt-5.6-sol openai/gpt-5.6-terra
      openai/gpt-realtime-2.1 openai-codex/gpt-5.6-luna openai-codex/gpt-5.6-sol
      openai-codex/gpt-5.6-terra))
    (anthropic/claude-opus-4-6 anthropic/claude-opus-4-6 true)
    (gpt-5.5 openai/gpt-5.5 true)
    (openai-codex/gpt-5.6-sol openai-codex/gpt-5.6-sol true)
    (true)
    |}]
;;
