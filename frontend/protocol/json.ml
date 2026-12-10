open! Core

type t = Jsonaf.t

let rec sexp_of_t : t -> Sexp.t = function
  | `Null -> Atom "null"
  | `True -> Atom "true"
  | `False -> Atom "false"
  | `String s -> Atom s
  | `Number n -> Atom n
  | `Array items -> List (List.map items ~f:sexp_of_t)
  | `Object fields ->
    List (List.map fields ~f:(fun (k, v) -> Sexp.List [ Atom k; sexp_of_t v ]))
;;

let equal a b = String.equal (Jsonaf.to_string a) (Jsonaf.to_string b)
let str s = `String s
let int i = `Number (Int.to_string i)
let int64 i = `Number (Int64.to_string i)

(* Kept in step with the backend's [Json_number.of_float]: 15 significant
   digits (17 when 15 round past the largest float), [-0] as [0]. *)
let float f =
  if not (Float.is_finite f)
  then `Null
  else (
    let s = sprintf "%.15g" f in
    let s =
      if Float.is_finite (Float.of_string s) then s else sprintf "%.17g" f
    in
    `Number (if String.equal s "-0" then "0" else s))
;;

let bool b = if b then `True else `False
let obj fields = `Object fields
let to_string = Jsonaf.to_string
let parse = Json_parser.parse

let field t name =
  match t with
  | `Object fields ->
    (match List.Assoc.find fields ~equal:String.equal name with
     | Some `Null | None -> None
     | Some v -> Some v)
  | _ -> None
;;

let missing name = Or_error.errorf "missing field %S" name

let to_string_or_error = function
  | `String s -> Ok s
  | other -> Or_error.errorf "expected string, got %s" (Jsonaf.to_string other)
;;

let string_field t name =
  match field t name with
  | Some (`String s) -> Ok s
  | Some other ->
    Or_error.errorf "field %S: expected string, got %s" name (to_string other)
  | None -> missing name
;;

let string_opt_field t name =
  match field t name with
  | None -> Ok None
  | Some (`String s) -> Ok (Some s)
  | Some other ->
    Or_error.errorf "field %S: expected string, got %s" name (to_string other)
;;

let number_field t name =
  match field t name with
  | Some (`Number n) -> Ok n
  | Some other ->
    Or_error.errorf "field %S: expected number, got %s" name (to_string other)
  | None -> missing name
;;

let integer ~of_string ~of_float ?name t =
  let error fmt =
    match name with
    | Some name -> Or_error.errorf ("field %S: " ^^ fmt) name
    | None -> Or_error.errorf fmt
  in
  match t with
  | `Number n ->
    (match of_string n with
     | i -> Ok i
     | exception _ ->
       (match Float.of_string n with
        | exception _ -> error "bad integer %S" n
        | f ->
          (match of_float f with
           | i -> Ok i
           | exception _ -> error "integer %S out of range" n)))
  | other -> error "expected number, got %s" (to_string other)
;;

let to_int = integer ~of_string:Int.of_string ~of_float:Float.to_int ?name:None

let to_int64 =
  integer ~of_string:Int64.of_string ~of_float:Int64.of_float ?name:None
;;

let integer_field ~of_string ~of_float t name =
  match field t name with
  | Some v -> integer ~of_string ~of_float ~name v
  | None -> missing name
;;

let int_field = integer_field ~of_string:Int.of_string ~of_float:Float.to_int

let int64_field =
  integer_field ~of_string:Int64.of_string ~of_float:Int64.of_float
;;

let int64_default_field t name ~default =
  match field t name with
  | None -> Ok default
  | Some _ -> int64_field t name
;;

let int64_opt_field t name =
  match field t name with
  | None -> Ok None
  | Some _ -> Or_error.map (int64_field t name) ~f:Option.some
;;

let float_field t name =
  Or_error.bind (number_field t name) ~f:(fun n ->
    match Float.of_string n with
    | f -> Ok f
    | exception _ -> Or_error.errorf "field %S: bad number %S" name n)
;;

let time_ms_opt_field t name =
  match field t name with
  | None -> Ok None
  | Some _ ->
    (* In Int63: a float of nanoseconds since the epoch loses precision. *)
    Or_error.map (float_field t name) ~f:(fun ms ->
      Some
        (Time_ns.of_span_since_epoch
           (Time_ns.Span.of_int63_ns
              Int63.(of_float (Float.round_nearest ms) * of_int 1_000_000))))
;;

let bool_field t name =
  match field t name with
  | Some `True -> Ok true
  | Some `False -> Ok false
  | Some other ->
    Or_error.errorf "field %S: expected bool, got %s" name (to_string other)
  | None -> missing name
;;

let bool_default_field t name ~default =
  match field t name with
  | None -> Ok default
  | Some _ -> bool_field t name
;;

let items ~name items ~f =
  List.mapi items ~f:(fun i item ->
    Or_error.tag_arg (f item) "in" (sprintf "%s[%d]" name i) String.sexp_of_t)
  |> Or_error.all
;;

let list t ~f =
  match t with
  | `Array l -> items ~name:"" l ~f
  | other -> Or_error.errorf "expected array, got %s" (to_string other)
;;

let list_field t name ~f =
  match field t name with
  | Some (`Array l) -> items ~name l ~f
  | Some other ->
    Or_error.errorf "field %S: expected array, got %s" name (to_string other)
  | None -> missing name
;;

let optional_list_field t name ~f =
  match field t name with
  | None -> Ok []
  | Some _ -> list_field t name ~f
;;

let object_field t name =
  match field t name with
  | Some (`Object _ as o) -> Ok o
  | Some other ->
    Or_error.errorf "field %S: expected object, got %s" name (to_string other)
  | None -> missing name
;;
