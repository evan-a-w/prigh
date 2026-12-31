open! Core
open! Import

type t =
  { max_tokens : int option
  ; model : Model.t option
  ; mask_observations : bool
  ; computer_screenshots : int
  ; computer_screenshots_max : int
  }
[@@deriving sexp_of]

let window_only =
  { max_tokens = None
  ; model = None
  ; mask_observations = true
  ; computer_screenshots = 3
  ; computer_screenshots_max = 8
  }
;;

let threshold t (model : Model.t) =
  if model.context_window > 0
  then (
    match t.max_tokens with
    | None -> model.context_window * 3 / 5
    | Some cap -> Int.min cap (model.context_window * 4 / 5))
  else Option.value t.max_tokens ~default:0
;;

let should_compact t model ~input_tokens =
  let limit = threshold t model in
  limit > 0 && input_tokens > limit
;;

let worth_masking_at
      ?(at = 0.625)
      ?(min_saving = 0.125)
      ~threshold
      ~input_tokens
      ~overflowed
      (plan : Observation_mask.Plan.t)
  =
  let threshold = Float.of_int threshold in
  overflowed
  || (Float.(of_int input_tokens > threshold * at)
      && Float.(of_int plan.tokens_saved >= threshold * min_saving))
;;

let worth_masking t model =
  worth_masking_at ?at:None ?min_saving:None ~threshold:(threshold t model)
;;

let summary_model_at t (model : Model.t) ~threshold =
  match t.model with
  | Some summariser
    when summariser.context_window >= threshold
         || (summariser.context_window = 0
             && Option.is_some (External_model.adapter summariser)) ->
    summariser
  | Some _ | None -> model
;;

let summary_model t model =
  summary_model_at t model ~threshold:(threshold t model)
;;

let summariser t model ~provider ~prompt ~complete_external ~cwd
  : Compaction.Summariser.t Or_error.t
  =
  let model = summary_model t model in
  match External_model.adapter model, complete_external with
  | None, _ -> Ok (Direct { provider; model; prompt })
  | Some adapter, Some complete ->
    Ok (External { model; adapter; cwd; complete })
  | Some _, None ->
    Or_error.errorf
      "cannot summarise with %s: its harness is not available here; choose a \
       model to summarise with: /compaction model MODEL"
      (Model.key model)
;;
