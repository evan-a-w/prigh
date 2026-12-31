open! Core
open! Import

type t =
  | Preset of Model_preset.t
  | Model of string option
  | Thinking of string option
  | Mode of Default_mode.t
  | Host of string option
  | Dir of string option
  | Fallback of string list
  | Budget of float option
[@@deriving sexp_of, equal]

let builtin_mode = Default_mode.of_config Config.default
let builtin_thinking = "default"
let budget_usd = 5.

let thinking_choice models (config : Config.t option) level =
  if String.equal level builtin_thinking
  then (
    let known =
      Option.bind config ~f:(fun c ->
        Option.bind c.default_model ~f:(Model_preset.resolve_model models))
      |> Option.bind ~f:Reasoning.known_default
    in
    match known with
    | None -> "Model default", "varies by model"
    | Some level ->
      Reasoning.level_label level ^ " · default", "follows the model")
  else String.capitalize (Thinking.label level), Thinking.description level
;;

let lab models (p : Model_preset.t) =
  let provider = Preset_editor.provider p.model in
  let maker =
    Option.value_map
      (Preset_editor.model models p.model)
      ~default:provider
      ~f:Preset_editor.maker
  in
  match Provider_mark.icon maker with
  | Some Openai -> "OpenAI"
  | Some Anthropic -> "Anthropic"
  | Some Gemini -> "Google"
  | Some Deepseek -> "DeepSeek"
  | _ -> String.capitalize provider
;;

let selected presets models (config : Config.t) =
  let matches (p : Model_preset.t) =
    Option.exists config.default_model ~f:(fun key ->
      String.equal p.model key
      || Option.exists (Preset_editor.model models p.model) ~f:(fun l ->
        String.equal key l.key))
  in
  match config.default_preset with
  | Some id -> Option.filter (Preset_editor.find presets id) ~f:matches
  | None -> List.find presets ~f:matches
;;

let label presets models (config : Config.t) =
  match selected presets models config with
  | Some p -> p.name ^ " · " ^ lab models p
  | None ->
    Option.value_map config.default_model ~default:"Auto" ~f:Llm.label_of_id
;;

let apply t (config : Config.t) =
  match t with
  | Preset p ->
    let mode = Option.bind p.access ~f:Default_mode.of_string in
    let config =
      Option.value_map mode ~default:config ~f:(fun m ->
        Default_mode.apply m config)
    in
    ( { config with
        default_model = Some p.model
      ; default_preset = Some p.id
      ; default_compact_percent = p.compaction
      ; default_thinking = Some p.thinking
      }
    , [ "default_model"
      ; "default_preset"
      ; "default_compact_percent"
      ; "default_thinking"
      ]
      @ Option.value_map mode ~default:[] ~f:Default_mode.fields )
  | Model default_model ->
    ( { config with
        default_model
      ; default_preset = None
      ; default_compact_percent = None
      ; default_thinking = None
      }
    , [ "default_model"
      ; "default_preset"
      ; "default_compact_percent"
      ; "default_thinking"
      ] )
  | Thinking default_thinking ->
    { config with default_thinking }, [ "default_thinking" ]
  | Mode mode -> Default_mode.apply mode config, Default_mode.fields mode
  | Host default_host -> { config with default_host }, [ "default_host" ]
  | Dir default_cwd -> { config with default_cwd }, [ "default_cwd" ]
  | Fallback fallback_models ->
    { config with fallback_models }, [ "fallback_models" ]
  | Budget max_budget_usd ->
    { config with max_budget_usd }, [ "max_budget_usd" ]
;;

module Picker = struct
  type t =
    | Model
    | Fallback
    | Host
    | Thinking
    | Mode
  [@@deriving sexp_of, equal]
end
