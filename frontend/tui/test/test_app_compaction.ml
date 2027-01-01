open! Core
open! Expect_test_helpers_core
open Prigh_ui
open Fixtures
module H = Test_app.H
module P = Prigh_protocol

let connected () =
  let h = Test_app.connected ~height:14 () in
  H.reply ~quiet:true h Models_catalog models_json;
  h
;;

let config ?model ?(mask = true) () =
  sprintf
    {|{"scoped_models":[],"compaction_model":%s,"mask_observations":%b}|}
    (match model with
     | Some key -> P.Json.to_string (P.Json.str key)
     | None -> "null")
    mask
;;

let type_quietly h text =
  String.iter text ~f:(fun c -> H.step ~quiet:true h (Key (Key.char c)))
;;

let%expect_test "parsing /compaction's arguments" =
  List.iter
    [ ""
    ; "at 150k"
    ; "model claude-haiku-4-5"
    ; "model off"
    ; "model"
    ; "mask on"
    ; "mask off"
    ; "mask"
    ; "mask maybe"
    ; "colour blue"
    ]
    ~f:(fun rest ->
      print_s
        [%message
          rest ~_:(Compaction_command.parse rest : Compaction_command.Action.t)]);
  [%expect
    {|
    ("" Show)
    ("at 150k" (
      Error
      "usage: /compaction, /compaction model MODEL|off or /compaction mask on|off"))
    ("model claude-haiku-4-5" (Set_model (claude-haiku-4-5)))
    ("model off" (Set_model ()))
    (model (
      Error
      "usage: /compaction, /compaction model MODEL|off or /compaction mask on|off"))
    ("mask on" (Set_mask true))
    ("mask off" (Set_mask false))
    (mask (
      Error
      "usage: /compaction, /compaction model MODEL|off or /compaction mask on|off"))
    ("mask maybe" (
      Error
      "usage: /compaction, /compaction model MODEL|off or /compaction mask on|off"))
    ("colour blue" (
      Error
      "usage: /compaction, /compaction model MODEL|off or /compaction mask on|off"))
    |}]
;;

let%expect_test "preset percentages cover the full window" =
  let s = state () in
  let preset = List.hd_exn P.Model_preset.defaults in
  let check compaction =
    let json =
      P.Model_preset.to_json { preset with id = "custom:1"; compaction }
    in
    let config =
      { P.Config.default with default_compact_percent = compaction }
    in
    let decoded = P.Config.of_json (P.Config.to_json config) in
    match P.Model_preset.of_json json, decoded with
    | Some p, Ok c ->
      let s = { s with compact_percent = p.compaction } in
      printf "%.0f%%\n" (Compaction_command.threshold (Some c) s)
    | None, Error _ -> print_endline "invalid"
    | _ -> failwith "inconsistent percentage validation"
  in
  List.iter
    [ None; Some 0; Some 1; Some 60; Some 95; Some 100; Some 101 ]
    ~f:check;
  print_s [%sexp (preset.compaction : int option)];
  [%expect
    {|
    80%
    invalid
    1%
    60%
    95%
    100%
    invalid
    (80)
    |}]
;;

let%expect_test "/compaction shows the settings, fetching them first" =
  let h = connected () in
  type_quietly h "/compaction";
  H.enter h;
  H.enter h;
  H.reply h Compaction_shown (config ());
  H.show h;
  type_quietly h "/compaction";
  H.enter h;
  H.enter h;
  H.show h;
  [%expect
    {|
    (Rpc (method_ get_config) (params ()) (tag Compaction_shown))


      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    ┌─ Notice ─────────────────────────────────────────────────┐
    │ compaction: at 80% of the model's window; summaries by   │
    │ the conversation's model; observation masking on         │
    │ (/compaction model MODEL|off, /compaction mask on|off)   │
    └────────────────────────────────────────── Esc dismisses ─┘
    ────────────────────────────────────────────────────────────
    > ▏
    DeepSeek V4.1 Flash  think:off  mode:auto  ctx:0.1%/1.0M


      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    ┌─ Notice ─────────────────────────────────────────────────┐
    │ compaction: at 80% of the model's window; summaries by   │
    │ the conversation's model; observation masking on         │
    │ (/compaction model MODEL|off, /compaction mask on|off)   │
    └────────────────────────────────────────── Esc dismisses ─┘
    ────────────────────────────────────────────────────────────
    > ▏
    DeepSeek V4.1 Flash  think:off  mode:auto  ctx:0.1%/1.0M
    |}]
;;

let%expect_test "/compaction model: set, completed, and a refusal" =
  let h = connected () in
  H.reply ~quiet:true h Config (config ());
  type_quietly h "/compaction ";
  H.show h;
  type_quietly h "model ";
  H.show h;
  type_quietly h "gpt";
  H.show h;
  H.enter h;
  H.enter h;
  H.reply
    h
    (Compaction_saved "/compaction model openai/gpt-5.5")
    (config ~model:"openai/gpt-5.5" ());
  H.show h;
  type_quietly h "/compaction model claude-haku";
  H.enter h;
  H.reply_error
    h
    (Compaction_saved "/compaction model claude-haku")
    "compaction_model: unknown model \"claude-haku\"; did you mean: \
     anthropic/claude-haiku-4-5 (Claude Haiku 4.5)";
  H.show h;
  [%expect
    {|
      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    ▸ model  the model that writes the summaries
      mask   replace old tool outputs with placeholders first
    ────────────────────────────────────────────────────────────
    > /compaction ▏
    DeepSeek V4.1 Flash  ctx:0.1%/1.0M  Tab accepts


      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    ▸ off                         its own model and harness
      anthropic/claude-fable-5    Claude Fable 5
      anthropic/claude-fable-5-1  Claude Fable 5.1
      openai/gpt-5.5              GPT-5.5
      deepseek/deepseek-flash     DeepSeek V4.1 Flash
    ────────────────────────────────────────────────────────────
    > /compaction model ▏
    DeepSeek V4.1 Flash  ctx:0.1%/1.0M  Tab accepts






      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    ▸ openai/gpt-5.5  GPT-5.5
    ────────────────────────────────────────────────────────────
    > /compaction model gpt▏
    DeepSeek V4.1 Flash  Tab/Enter accept · Alt+S as typed
    (Rpc
      (method_ set_config)
      (params ((config ((compaction_model openai/gpt-5.5)))))
      (tag (Compaction_saved "/compaction model openai/gpt-5.5")))


      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    ┌─ Notice ─────────────────────────────────────────────────┐
    │ compaction: at 80% of the model's window; summaries by   │
    │ openai/gpt-5.5; observation masking on (/compaction      │
    │ model MODEL|off, /compaction mask on|off)                │
    └────────────────────────────────────────── Esc dismisses ─┘
    ────────────────────────────────────────────────────────────
    > ▏
    DeepSeek V4.1 Flash  think:off  mode:auto  ctx:0.1%/1.0M
    (Rpc
      (method_ set_config)
      (params ((config ((compaction_model claude-haku)))))
      (tag (Compaction_saved "/compaction model claude-haku")))



      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    ┌─ Error ──────────────────────────────────────────────────┐
    │ compaction_model: unknown model "claude-haku"; did you   │
    │ mean: anthropic/claude-haiku-4-5 (Claude Haiku 4.5)      │
    └────────────────────────────────────────── Esc dismisses ─┘
    ────────────────────────────────────────────────────────────
    > /compaction model claude-haku▏
    DeepSeek V4.1 Flash  think:off  mode:auto  ctx:0.1%/1.0M
    |}]
;;

let%expect_test "/compaction mask: completed, set, and shown" =
  let h = connected () in
  H.reply ~quiet:true h Config (config ());
  type_quietly h "/compaction mask ";
  H.show h;
  type_quietly h "off";
  H.enter h;
  H.reply h (Compaction_saved "/compaction mask off") (config ~mask:false ());
  H.show h;
  [%expect
    {|
      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    ▸ on   mask old tool outputs before summarising
      off  only summarise
    ────────────────────────────────────────────────────────────
    > /compaction mask ▏
    DeepSeek V4.1 Flash  ctx:0.1%/1.0M  Tab accepts
    (Rpc
      (method_ set_config)
      (params ((config ((mask_observations false)))))
      (tag (Compaction_saved "/compaction mask off")))


      prigh in /work · /help · Esc aborts · Ctrl+C twice quits

    ▌ earlier question
      earlier answer
    ┌─ Notice ─────────────────────────────────────────────────┐
    │ compaction: at 80% of the model's window; summaries by   │
    │ the conversation's model; observation masking off        │
    │ (/compaction model MODEL|off, /compaction mask on|off)   │
    └────────────────────────────────────────── Esc dismisses ─┘
    ────────────────────────────────────────────────────────────
    > ▏
    DeepSeek V4.1 Flash  think:off  mode:auto  ctx:0.1%/1.0M
    |}]
;;
