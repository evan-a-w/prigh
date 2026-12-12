open! Core

type t =
  { id : string
  ; message : string
  ; minutes : int
  ; until : float option
  ; next : float option
  ; status : string
  }
[@@deriving sexp_of, equal]

let of_json j =
  let open Or_error.Let_syntax in
  let time key =
    match Json.field j key with
    | None -> Ok None
    | Some _ -> Or_error.map (Json.float_field j key) ~f:Option.some
  in
  let%bind id = Json.string_field j "id" in
  let%bind message = Json.string_field j "message" in
  let%bind minutes = Json.int_field j "minutes" in
  let%bind until = time "until" in
  let%bind next = time "next" in
  let%map status = Json.string_field j "status" in
  { id; message; minutes; until; next; status }
;;
