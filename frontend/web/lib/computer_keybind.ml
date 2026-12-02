open! Core
open! Import

type t =
  { draft : string option
  ; error : string option
  }
[@@deriving sexp_of, equal]

type commit =
  | Unchanged
  | Set of string option
[@@deriving sexp_of, equal]

let empty = { draft = None; error = None }
let draft t = t.draft
let error t = t.error
let input _ text = { draft = Some text; error = None }

let commit t =
  match t.draft with
  | None -> empty, Unchanged
  | Some raw ->
    let trimmed = String.strip raw in
    if String.is_empty trimmed
    then empty, Set None
    else (
      match Config.validate_computer_stop_keybind trimmed with
      | Ok canonical -> empty, Set (Some canonical)
      | Error e -> { t with error = Some (Error.to_string_hum e) }, Unchanged)
;;
