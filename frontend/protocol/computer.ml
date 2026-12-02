open! Core

module Monitor = struct
  type t =
    { name : string
    ; width : int
    ; height : int
    ; scale : float
    ; primary : bool
    }
  [@@deriving sexp_of, equal]

  let of_json j =
    let int name =
      match Json.field j name with
      | Some (`Number n) ->
        Option.value
          (Option.first_some
             (Int.of_string_opt n)
             (Option.bind (Float.of_string_opt n) ~f:(fun f ->
                if Float.is_finite f then Float.iround_nearest f else None)))
          ~default:0
      | _ -> 0
    in
    match j with
    | `Object _ ->
      (match Json.field j "name" with
       | Some (`String name) ->
         Ok
           { name
           ; width = int "width"
           ; height = int "height"
           ; scale =
               (match Json.field j "scale" with
                | Some (`Number n) ->
                  Option.value (Float.of_string_opt n) ~default:1.
                | _ -> 1.)
           ; primary =
               (match Json.field j "primary" with
                | Some `True -> true
                | _ -> false)
           }
       | _ -> Or_error.error_string "monitor must have a string name")
    | _ -> Or_error.error_string "monitor must be an object"
  ;;
end

type t =
  { backend : string
  ; detail : string option
  ; platform : string option
  ; width : int
  ; height : int
  ; scaled_width : int
  ; scaled_height : int
  ; scale : float
  ; monitors : Monitor.t list
  }
[@@deriving sexp_of, equal]

let of_json j =
  let int name =
    match Json.field j name with
    | Some (`Number n) ->
      Option.value
        (Option.first_some
           (Int.of_string_opt n)
           (Option.bind (Float.of_string_opt n) ~f:(fun f ->
              if Float.is_finite f then Float.iround_nearest f else None)))
        ~default:0
    | _ -> 0
  in
  let str name =
    match Json.field j name with
    | Some (`String s) -> Some s
    | _ -> None
  in
  match j with
  | `Object _ ->
    let monitors =
      match Json.field j "monitors" with
      | Some (`Array items) ->
        List.filter_map items ~f:(fun item -> Result.ok (Monitor.of_json item))
      | _ -> []
    in
    Ok
      { backend = Option.value (str "backend") ~default:"unknown"
      ; detail = str "detail"
      ; platform = str "platform"
      ; width = int "width"
      ; height = int "height"
      ; scaled_width = int "scaled_width"
      ; scaled_height = int "scaled_height"
      ; scale =
          (match Json.field j "scale" with
           | Some (`Number n) ->
             Option.value (Float.of_string_opt n) ~default:1.
           | _ -> 1.)
      ; monitors
      }
  | _ -> Or_error.error_string "computer must be an object"
;;
