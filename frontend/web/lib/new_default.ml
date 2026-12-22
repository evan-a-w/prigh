open! Core
open! Import

type t =
  | Model of string option
  | Thinking of string option
  | Chat_model of string option
  | Chat_thinking of string option
  | Mode of Default_mode.t
  | Host of string option
  | Dir of string option
  | Fallback of string list
  | Budget of float option
[@@deriving sexp_of, equal]

let builtin_mode = Default_mode.of_config Config.default
let builtin_thinking = "default"
let budget_usd = 5.

let apply t (config : Config.t) =
  match t with
  | Model default_model -> { config with default_model }, [ "default_model" ]
  | Chat_model chat_model -> { config with chat_model }, [ "chat_model" ]
  | Chat_thinking chat_thinking ->
    { config with chat_thinking }, [ "chat_thinking" ]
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
    | Chat_model
    | Fallback
    | Host
    | Thinking
    | Mode
  [@@deriving sexp_of, equal]
end
