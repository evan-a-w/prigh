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

(* The provider's own level, when the model names one it takes. *)
let known_default = Model_preset.effective_default

let rows (model : Llm.t) ~current =
  let current = Thinking.normalize current in
  let known = known_default model in
  let options = Thinking.options model in
  List.filter_map options ~f:(fun level ->
    if String.equal level "default"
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
  if not model.supports_thinking
  then None
  else (
    match Thinking.normalize current, known_default model with
    | "default", Some known -> Some (level_label known)
    | "default", None -> Some "Provider controlled"
    | level, _ -> Some (level_label level))
;;
