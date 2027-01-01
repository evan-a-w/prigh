open! Core
module H = Harness

(* Settings' Compaction section: what [/compaction] sets, shown and set on
   the settings page. *)

let config ?model ?(mask = true) () =
  Jsonaf.to_string
    (`Object
        [ "scoped_models", `Array []
        ; ( "compaction_model"
          , Option.value_map model ~default:`Null ~f:(fun m -> `String m) )
        ; ("mask_observations", if mask then `True else `False)
        ])
;;

let settings () =
  let h = H.create () in
  H.quiet h (fun () -> H.act h (Settings_section Models));
  h
;;

let%expect_test "masking follows the account and toggles in settings" =
  let h = settings () in
  H.event
    h
    (sprintf
       {|{"type":"event","event":"config_changed","config":%s}|}
       (config ~mask:false ()));
  H.text h ~selector:".setting.mask";
  H.click h ~selector:".setting.mask .switch";
  H.text h ~selector:".setting.mask .setting-control";
  [%expect
    {|
    Mask old tool outputs
    Replace tool outputs older than the last 10 turns with placeholders first, which often saves summarising.
    (Mask old tool outputs (/compaction mask on))
    (Run "/compaction mask on")
    (Rpc (method_ set_config) (params ((config ((mask_observations true)))))
     (tag Compaction_saved))
    (Keep old tool outputs (/compaction mask off))
    |}]
;;

let%expect_test "summary model: the model picker, then back to settings" =
  let h = settings () in
  H.click h ~selector:".summary-model-choice";
  H.text h ~selector:".modal";
  [%expect
    {|
    (Run "/compaction model")
    (Focus picker-input)
    Summary model
    (Close (Esc))
    []
    The conversation's model and its harness, for an external agent ✓
    Claude Opus 5.5 Anthropic, 200k ctx
    Claude Sonnet 5 Anthropic, 200k ctx
    GPT-6 OpenAI API, 200k ctx, not logged in
    DeepSeek Chat DeepSeek, 200k ctx, not logged in
    ↑↓ to move, Enter to choose, Esc to close
    |}];
  H.quiet h (fun () -> H.act h (Picker_query "sonnet"));
  H.key h "Enter" ~target:Field;
  H.text h ~selector:".setting.summary-model";
  print_s [%sexp (Option.is_some (H.model h).dialog : bool)];
  [%expect
    {|
    Dialog_accept
    (Focus dialog)
    (Rpc (method_ set_config)
     (params ((config ((compaction_model anthropic/claude-sonnet-5)))))
     (tag Compaction_saved))
    Summaries
    Writes the summary when a conversation is compacted: a cheaper model costs less, but cannot reuse the conversation's prompt cache. Default: the conversation's own model (and harness, for an external agent).
    (Claude Sonnet 5)
    true
    |}];
  H.reply h "set_config" (config ~model:"anthropic/claude-sonnet-5" ());
  (* Back to the conversation's model, from the same picker. *)
  H.quiet h (fun () -> H.click h ~selector:".summary-model-choice");
  H.text h ~selector:".picker-item[aria-selected=true]";
  H.text h ~selector:".modal";
  [%expect
    {|
    (Expire_toast (id 0) (after_ms 6000))
    (Run "/compaction model")
    Claude Sonnet 5 Anthropic, 200k ctx ✓
    Summary model
    (Close (Esc))
    []
    The conversation's model and its harness, for an external agent
    Claude Opus 5.5 Anthropic, 200k ctx
    Claude Sonnet 5 Anthropic, 200k ctx ✓
    GPT-6 OpenAI API, 200k ctx, not logged in
    DeepSeek Chat DeepSeek, 200k ctx, not logged in
    ↑↓ to move, Enter to choose, Esc to close
    |}];
  H.quiet h (fun () -> H.act h (Picker_query "conversation"));
  H.key h "Enter" ~target:Field;
  H.text h ~selector:".setting.summary-model";
  [%expect
    {|
    Dialog_accept
    (Focus dialog)
    (Rpc (method_ set_config) (params ((config ((compaction_model null)))))
     (tag Compaction_saved))
    Summaries
    Writes the summary when a conversation is compacted: a cheaper model costs less, but cannot reuse the conversation's prompt cache. Default: the conversation's own model (and harness, for an external agent).
    (The conversation's model)
    |}]
;;

let%expect_test "summary model: an external harness's, as for naming" =
  let h = settings () in
  H.act h (Run "/compaction model acp:antigravity/gemini-3-flash");
  H.reply h "set_config" (config ~model:"acp:antigravity/gemini-3-flash" ());
  H.text h ~selector:".setting.summary-model .setting-control";
  [%expect
    {|
    (Rpc (method_ set_config)
     (params ((config ((compaction_model acp:antigravity/gemini-3-flash)))))
     (tag Compaction_saved))
    (Expire_toast (id 0) (after_ms 6000))
    (Gemini 3 Flash)
    |}]
;;

let%expect_test "the picker: Esc goes back to settings; from the composer too" =
  let h = settings () in
  H.quiet h (fun () -> H.click h ~selector:".summary-model-choice");
  H.key h "Escape" ~target:Field;
  H.elements h ~selector:".modal";
  [%expect
    {|
    (Run "/compaction model")
    Close_dialog
    (Focus dialog)
    <div class="[&>.modal-body]:flex-auto [&>.modal-body]:grid [&>.modal-body]:grid-cols-[208px_minmax(0,1fr)] [&>.modal-body]:overflow-hidden [&>.modal-body]:p-0 [&>.modal-buttons]:border-border [&>.modal-buttons]:border-t [&>.modal-head]:border-b [&>.modal-head]:border-border h-[min(720px,88vh)] max-h-none modal settings-dialog w-[min(940px,100%)]">
    |}];
  H.quiet h (fun () -> H.act h Close_dialog);
  H.quiet h (fun () -> H.type_ h "/compaction model");
  H.act h Send;
  H.quiet h (fun () -> H.act h (Picker_query "gpt"));
  H.key h "Enter" ~target:Field;
  print_s [%sexp (Option.is_some (H.model h).dialog : bool)];
  [%expect
    {|
    (Rpc (method_ push_pref)
     (params ((key history) (value "/compaction model") (max 500))) (tag Ignore))
    (Focus picker-input)
    Dialog_accept
    (Focus editor)
    (Rpc (method_ set_config)
     (params ((config ((compaction_model openai/gpt-6)))))
     (tag Compaction_saved))
    false
    |}]
;;
