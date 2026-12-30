open! Core

type t =
  { id : string
  ; name : string
  ; model : string
  ; thinking : string
  ; compaction : int option
  ; access : string option
  }
[@@deriving sexp_of, equal]

let defaults =
  let preset id name model =
    { id = "builtin:" ^ id
    ; name
    ; model
    ; thinking = "default"
    ; compaction = Some 80
    ; access = Some "auto"
    }
  in
  [ preset "astra" "GPT-6.3-Astra" "backend:codex/gpt-6.3-astra"
  ; preset "sol" "GPT-6.2-Sol" "backend:codex/gpt-6.2-sol"
  ; preset "terra" "GPT-6.1 Terra" "backend:codex/gpt-6.1-terra"
  ; preset "luna" "GPT-6 Luna" "backend:codex/gpt-6-luna"
  ; preset "opus" "Opus" "backend:claude/opus"
  ; preset "sonnet" "Sonnet" "backend:claude/sonnet"
  ; preset "fable" "Fable" "backend:claude/fable"
  ; preset "haiku" "Haiku" "backend:claude/haiku"
  ; preset "helium" "Gemini Helium" "backend:acp:antigravity/gemini-helium"
  ; preset
      "hydrogen"
      "Gemini 4 Hydrogen"
      "backend:acp:antigravity/gemini-4-hydrogen"
  ; preset "neon" "Gemini 4 Neon" "backend:acp:antigravity/gemini-4-neon"
  ; preset "carbon" "Gemini 4 Carbon" "backend:acp:antigravity/gemini-4-carbon"
  ; preset "argon" "Gemini 4 Argon" "backend:acp:antigravity/gemini-4-argon"
  ; preset "pro" "DeepSeek V4 Pro" "deepseek/deepseek-v4-pro"
  ; preset "flash" "DeepSeek Flash" "deepseek/deepseek-flash"
  ]
;;

let previous : t list = []

let resolve_model (models : Model.t list) key =
  let unique = function
    | [ model ] -> Some model
    | _ -> None
  in
  match List.filter models ~f:(fun m -> String.equal m.key key) with
  | [] ->
    let provider = "backend:acp:antigravity" in
    let normalise s = String.filter (String.lowercase s) ~f:Char.is_alphanum in
    (match String.chop_prefix key ~prefix:(provider ^ "/") with
     | Some id when List.exists defaults ~f:(fun p -> String.equal p.model key)
       ->
       let wanted = normalise id in
       List.filter models ~f:(fun m ->
         String.equal m.provider provider
         && (not (String.equal m.id "default"))
         && String.equal (normalise m.name) wanted)
       |> unique
     | _ -> None)
  | exact -> unique exact
;;

let effective_default (model : Model.t) =
  Option.filter model.thinking_default ~f:(fun level ->
    (not (String.equal level "default"))
    && List.mem model.thinking_options level ~equal:String.equal)
;;

let to_json t =
  let open Json in
  obj
    [ "id", str t.id
    ; "name", str t.name
    ; "model", str t.model
    ; "thinking", str t.thinking
    ; "compaction", Option.value_map t.compaction ~default:`Null ~f:int
    ; "access", Option.value_map t.access ~default:`Null ~f:str
    ]
;;

let of_json json =
  let open Option.Let_syntax in
  let string key = Result.ok (Json.string_field json key) in
  let%bind id = string "id" in
  let%bind name = string "name" in
  let%bind model = string "model" in
  let%bind thinking = string "thinking" in
  let%bind access = Result.ok (Json.string_opt_field json "access") in
  let%bind compaction =
    match Json.field json "compaction" with
    | None -> Some None
    | Some n -> Option.map (Result.ok (Json.to_int n)) ~f:Option.some
  in
  Some { id; name; model; thinking; compaction; access }
;;
