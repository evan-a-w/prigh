open! Core
open! Import

module Row = struct
  type t =
    { id : string
    ; label : string
    ; default : bool
    ; current : bool
    }
  [@@deriving sexp_of, equal]
end

let level_label level =
  match Thinking.normalize level with
  | "off" -> "Off"
  | "default" -> "Default"
  | "minimal" -> "Minimal"
  | "low" -> "Low"
  | "medium" -> "Medium"
  | "high" -> "High"
  | "xhigh" -> "Extra High"
  | "max" -> "Max"
  | other -> String.capitalize other
;;

let known_default = Model_preset.effective_default

let resolve model level =
  match Thinking.normalize level with
  | "default" -> known_default model
  | level -> Some level
;;

let rows (model : Llm.t) ~current =
  let current = Thinking.normalize current in
  let known = known_default model in
  let options =
    if model.supports_thinking then Thinking.options model else []
  in
  List.filter_map options ~f:(fun level ->
    if String.equal (Thinking.normalize level) "default"
    then None
    else
      Some
        { Row.id = level
        ; label = level_label level
        ; default = Option.equal String.equal known (Some level)
        ; current =
            String.equal current level
            || (String.equal current "default"
                && Option.equal String.equal known (Some level))
        })
;;

let chip_label (model : Llm.t) ~current =
  if Option.is_none (known_default model)
  then None
  else Option.map (resolve model current) ~f:level_label
;;
