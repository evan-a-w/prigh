open! Core
open! Import

(* 15 digits round the largest floats up past [max_finite_value]. *)
let significant f =
  let s = sprintf "%.15g" f in
  if Float.is_finite (Float.of_string s) then s else sprintf "%.17g" f
;;

let fixed ~decimals f =
  let s = sprintf "%.*f" (Int.max 0 decimals) f in
  if String.mem s '.'
  then
    String.rstrip s ~drop:(Char.equal '0')
    |> String.chop_suffix_if_exists ~suffix:"."
  else s
;;

let to_string ?decimals f =
  if not (Float.is_finite f)
  then None
  else (
    let s =
      match decimals with
      | None -> significant f
      | Some decimals -> fixed ~decimals f
    in
    Some (if String.equal s "-0" then "0" else s))
;;

let of_float ?decimals f =
  match to_string ?decimals f with
  | Some s -> `Number s
  | None -> `Null
;;

let is_valid s =
  let len = String.length s in
  let pos = ref 0 in
  let peek () = if !pos < len then Some s.[!pos] else None in
  let digits () =
    let start = !pos in
    while !pos < len && Char.is_digit s.[!pos] do
      incr pos
    done;
    !pos > start
  in
  let skip c = if Option.equal Char.equal (peek ()) (Some c) then incr pos in
  skip '-';
  let int_part =
    match peek () with
    | Some '0' ->
      incr pos;
      true
    | Some '1' .. '9' -> digits ()
    | _ -> false
  in
  let frac =
    match peek () with
    | Some '.' ->
      incr pos;
      digits ()
    | _ -> true
  in
  let exp =
    match peek () with
    | Some ('e' | 'E') ->
      incr pos;
      (match peek () with
       | Some ('+' | '-') -> incr pos
       | _ -> ());
      digits ()
    | _ -> true
  in
  int_part && frac && exp && !pos = len
;;
