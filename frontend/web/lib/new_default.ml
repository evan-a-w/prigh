open! Core
open! Import

type t =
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

let apply t (config : Config.t) =
  match t with
  | Model default_model -> { config with default_model }, [ "default_model" ]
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
