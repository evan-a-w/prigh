open! Core
open! Import

let default_note_max_bytes = 2000
let default_max_notes = 200

module Field = struct
  type t =
    | Note_max_bytes
    | Max_notes
  [@@deriving sexp_of, equal, enumerate]

  let config_field = function
    | Note_max_bytes -> "memory_note_max_bytes"
    | Max_notes -> "memory_max_notes"
  ;;

  let default_value = function
    | Note_max_bytes -> default_note_max_bytes
    | Max_notes -> default_max_notes
  ;;

  let unit = function
    | Note_max_bytes -> "bytes"
    | Max_notes -> "notes"
  ;;
end

type entry =
  { draft : string option
  ; error : string option
  }
[@@deriving sexp_of, equal]

let empty_entry = { draft = None; error = None }

type t =
  { note_max_bytes : entry
  ; max_notes : entry
  }
[@@deriving sexp_of, equal]

let empty = { note_max_bytes = empty_entry; max_notes = empty_entry }

let get t = function
  | Field.Note_max_bytes -> t.note_max_bytes
  | Max_notes -> t.max_notes
;;

let set t field entry =
  match field with
  | Field.Note_max_bytes -> { t with note_max_bytes = entry }
  | Max_notes -> { t with max_notes = entry }
;;

let draft t field = (get t field).draft
let error t field = (get t field).error

let drafted t =
  List.filter Field.all ~f:(fun field -> Option.is_some (draft t field))
;;

let input t field text = set t field { draft = Some text; error = None }
let clear t field = set t field empty_entry

let commit t field =
  match Option.map (get t field).draft ~f:String.strip with
  | None -> t, None
  | Some "" -> clear t field, Some None
  | Some text ->
    (match Int.of_string_opt text with
     | Some n when n >= 1 -> clear t field, Some (Some n)
     | Some _ | None ->
       let error =
         sprintf
           "“%s” isn't a positive whole number of %s: type a number like %d, \
            or leave empty for the default (%d)."
           text
           (Field.unit field)
           (Field.default_value field * 2)
           (Field.default_value field)
       in
       set t field { (get t field) with error = Some error }, None)
;;
