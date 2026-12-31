open! Core
module Mark = Prigh_web.Provider_mark

let show provider =
  match Mark.icon provider with
  | Some Gemini -> print_endline "Gemini"
  | Some Anthropic -> print_endline "Anthropic"
  | Some Openai -> print_endline "OpenAI"
  | Some _ -> print_endline "Other"
  | None -> print_endline (Mark.letter provider)
;;

let%expect_test "Google headings and selected Antigravity models" =
  List.iter [ "Google"; "acp:antigravity"; "backend:acp:antigravity" ] ~f:show;
  let provider = "backend:acp:antigravity" in
  List.iter [ "Neon"; "Claude Sonnet"; "GPT-6" ] ~f:(fun name ->
    show (Mark.of_model ~provider ~name));
  [%expect
    {|
    Gemini
    Gemini
    Gemini
    Gemini
    Anthropic
    OpenAI
    |}]
;;

let%expect_test "preset marks without catalogue entries" =
  List.iter
    [ "backend:acp:antigravity/gemini-4-neon"
    ; "backend:acp:antigravity/claude-sonnet"
    ; "acp:custom/google/gemini-pro"
    ; "acp:custom/unknown"
    ]
    ~f:(fun key -> show (Mark.of_key key));
  [%expect
    {|
    Gemini
    Anthropic
    Gemini
    C
    |}]
;;
