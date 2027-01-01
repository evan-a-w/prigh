open! Core
open! Import

module Action = struct
  type t =
    | Show
    | Set_model of string option
    | Set_mask of bool
    | Error of string
  [@@deriving sexp_of, equal]
end

let usage =
  "usage: /compaction, /compaction model MODEL|off or /compaction mask on|off"
;;

let parse rest =
  match
    String.split (String.strip rest) ~on:' '
    |> List.filter ~f:(Fn.non String.is_empty)
  with
  | [] -> Action.Show
  | [ "model"; "off" ] -> Set_model None
  | [ "model"; name ] -> Set_model (Some name)
  | [ "mask"; "on" ] -> Set_mask true
  | [ "mask"; "off" ] -> Set_mask false
  | _ -> Error usage
;;

let fields : Action.t -> _ = function
  | Set_model model ->
    [ ( "compaction_model"
      , Option.value_map model ~default:`Null ~f:(fun s -> `String s) )
    ]
  | Set_mask on -> [ ("mask_observations", if on then `True else `False) ]
  | Show | Error _ -> []
;;

let apply (action : Action.t) (config : P.Config.t) =
  match action with
  | Set_model compaction_model -> { config with compaction_model }
  | Set_mask mask_observations -> { config with mask_observations }
  | Show | Error _ -> config
;;

let window_percent (state : P.State.t) =
  Option.value state.compact_percent ~default:80
;;

let threshold _config state = Float.of_int (window_percent state)

let summary ~state (config : P.Config.t) =
  sprintf
    "compaction: %s; summaries by %s; observation masking %s (/compaction \
     model MODEL|off, /compaction mask on|off)"
    (match state with
     | Some (s : P.State.t) when s.model.context_window <= 0 ->
       "off (unknown window)"
     | _ ->
       let percent = Option.value_map state ~default:80 ~f:window_percent in
       sprintf "at %d%% of the model's window" percent)
    (match config.compaction_model with
     | Some model -> model
     | None -> "the conversation's model")
    (if config.mask_observations then "on" else "off")
;;

let subcommands =
  [ "model", "the model that writes the summaries"
  ; "mask", "replace old tool outputs with placeholders first"
  ]
;;

let complete ~models rest =
  match String.lfindi rest ~f:(fun _ c -> Char.is_whitespace c) with
  | None -> Some (0, subcommands)
  | Some i ->
    let word = String.prefix rest i in
    let arg = String.lstrip (String.drop_prefix rest i) in
    let offset = String.length rest - String.length arg in
    if String.exists arg ~f:Char.is_whitespace
    then None
    else (
      match word with
      | "mask" ->
        Some
          ( offset
          , [ "on", "mask old tool outputs before summarising"
            ; "off", "only summarise"
            ] )
      | "model" ->
        Some
          ( offset
          , ("off", "its own model and harness")
            :: List.map models ~f:(fun (m : P.Model.t) -> m.key, m.name) )
      | _ -> None)
;;
