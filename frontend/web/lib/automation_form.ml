open! Core
open! Import
module Js = Js_of_ocaml.Js

module Ending = struct
  type t =
    | Duration
    | Until
    | Forever
  [@@deriving sexp_of, equal]
end

module Action = struct
  type t =
    | Message of string
    | Count of string
    | Hours of bool
    | Ending of Ending.t
    | Duration of string
    | Until of string
    | Review
    | Cancel
    | Create
    | Pause of string
    | Resume of string
    | Remove of string
    | Delete of string
  [@@deriving sexp_of, equal]
end

type t =
  { message : string
  ; count : string
  ; hours : bool
  ; ending : Ending.t
  ; duration : string
  ; until : string
  ; review : bool
  ; deleting : string option
  ; pending : bool
  ; seq : int
  ; error : string option
  }
[@@deriving sexp_of, equal]

let empty =
  { message = ""
  ; count = "1"
  ; hours = true
  ; ending = Duration
  ; duration = "4"
  ; until = ""
  ; review = false
  ; deleting = None
  ; pending = false
  ; seq = 0
  ; error = None
  }
;;

let now () = Js.to_float (new%js Js.date_now)##getTime /. 1000.

let local at =
  let date = new%js Js.date_fromTimeValue (Js.float (at *. 1000.)) in
  Js.to_string date##toLocaleString
;;

(* Construct in the browser's local zone, not today's fixed UTC offset. Reject
   a nonexistent wall time (e.g. the spring DST gap) rather than rolling it. *)
let parse_local input =
  match
    String.split_on_chars input ~on:[ '-'; 'T'; ':' ]
    |> List.map ~f:Int.of_string_opt
  with
  | [ Some y; Some m; Some d; Some h; Some minute ] ->
    let date = new%js Js.date_ms y (m - 1) d h minute 0 0 in
    let at = Js.to_float date##getTime /. 1000. in
    Option.some_if
      (Float.is_finite at
       && date##getFullYear = y
       && date##getMonth = m - 1
       && date##getDate = d
       && date##getHours = h
       && date##getMinutes = minute)
      at
  | _ -> None
;;

let schedule t ~now =
  let open Or_error.Let_syntax in
  let positive s max error =
    match Int.of_string_opt s with
    | Some n when n > 0 && n <= max -> Ok n
    | _ -> Or_error.error_string error
  in
  let%bind count =
    positive
      t.count
      (if t.hours then 8760 else 525600)
      "Use a whole interval from one minute to one year."
  in
  let minutes = if t.hours then count * 60 else count in
  let%bind until, fields =
    match t.ending with
    | Forever -> Ok (None, [ "end", Json.str "forever" ])
    | Duration ->
      let%map hours = positive t.duration 8760 "Enter 1 to 8760 hours." in
      ( Some (now +. (Float.of_int hours *. 3600.))
      , [ "end", Json.str "duration"; "hours", Json.int hours ] )
    | Until ->
      (match parse_local t.until with
       | None -> Or_error.error_string "Choose a valid local date and time."
       | Some at ->
         Ok (Some at, [ "end", Json.str "until"; "until", Json.float at ]))
  in
  let interval = Float.of_int minutes *. 60. in
  let first = now +. interval in
  if Option.exists until ~f:(fun at -> Float.(at < first))
  then Or_error.error_string "Allow at least one interval before the end."
  else (
    let limit =
      match until with
      | None -> "Repeats until stopped."
      | Some at ->
        sprintf
          "Up to %.0f sends by %s."
          (Float.round_down ((at -. now) /. interval))
          (local at)
    in
    Ok
      ( sprintf "First run around %s. %s" (local first) limit
      , ("minutes", Json.int minutes) :: fields ))
;;

let update t ~now (action : Action.t) =
  let edit t = { t with error = None; review = false; deleting = None }, None in
  let send action fields =
    ( { t with pending = true; error = None }
    , Some (("action", Json.str action) :: fields) )
  in
  let manage action id =
    let t, request = send action [ "id", Json.str id ] in
    { t with review = false }, request
  in
  let fail error = { t with error = Some error; review = false }, None in
  if t.pending
  then t, None
  else (
    match action with
    | Message message -> edit { t with message }
    | Count count -> edit { t with count }
    | Hours hours -> edit { t with hours }
    | Ending ending -> edit { t with ending }
    | Duration duration -> edit { t with duration }
    | Until until -> edit { t with until }
    | Cancel -> edit t
    | Remove id -> { t with deleting = Some id; review = false }, None
    | Delete id when Option.equal String.equal t.deleting (Some id) ->
      manage "delete" id
    | Delete _ -> t, None
    | Pause id -> manage "pause" id
    | Resume id -> manage "resume" id
    | Review | Create ->
      if
        String.is_empty (String.strip t.message)
        || String.length t.message > 2048
      then fail "Enter a message of up to 2048 bytes."
      else (
        match schedule t ~now with
        | Error e -> fail (Error.to_string_hum e)
        | Ok (_, fields) when t.review && Action.equal action Create ->
          send
            "create"
            (("message", Json.str t.message)
             :: ("confirmed", Json.bool true)
             :: fields)
        | Ok _ -> { t with review = true; deleting = None; error = None }, None))
;;
