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
  ; preset "opus" "Opus 5.6" "backend:claude/claude-opus-5-6"
  ; preset "opus-5-5" "Opus 5.5" "backend:claude/claude-opus-5-5"
  ; preset "sonnet" "Sonnet 5.6" "backend:claude/claude-sonnet-5-6"
  ; preset "fable" "Fable 5.2" "backend:claude/claude-fable-5-2"
  ; preset "haiku" "Haiku 5.5" "backend:claude/claude-haiku-5-5"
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
  if not model.supports_thinking
  then None
  else (
    let levels =
      List.filter (Thinking.options model) ~f:(fun level ->
        not (String.equal (Thinking.normalize level) "default"))
    in
    let supported = List.mem levels ~equal:String.equal in
    match model.thinking_default with
    | Some level when supported level -> Some level
    | _ when supported "medium" -> Some "medium"
    | _ ->
      (match
         List.find levels ~f:(fun level -> not (String.equal level "off"))
       with
       | Some _ as level -> level
       | None -> List.hd levels))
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
    | None | Some `Null -> Some None
    | Some n ->
      (match Json.to_int n with
       | Ok n when n >= 1 && n <= 100 -> Some (Some n)
       | _ -> None)
  in
  Some { id; name; model; thinking; compaction; access }
;;
