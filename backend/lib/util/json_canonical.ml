open! Core
open! Import

let rec of_json : Json.t -> Json.t = function
  | `Object fields ->
    `Object
      (List.map fields ~f:(fun (key, value) -> key, of_json value)
       |> List.stable_sort ~compare:(fun (a, _) (b, _) -> String.compare a b))
  | `Array items -> `Array (List.map items ~f:of_json)
  | (`Null | `False | `True | `String _ | `Number _) as atom -> atom
;;

let equal a b = Json.exactly_equal (of_json a) (of_json b)
