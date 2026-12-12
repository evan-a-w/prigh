open! Core
open! Import

module Call = struct
  type 'a t =
    { args : Json.t
    ; value : 'a
    }
end

type 'a t = 'a Call.t list String.Table.t

let create () = String.Table.create ()
let clear t = Hashtbl.clear t
let is_empty t = Hashtbl.is_empty t

let add t ~tool ~args value =
  Hashtbl.update t tool ~f:(fun calls ->
    Option.value calls ~default:[] @ [ { Call.args; value } ])
;;

let take ?(oldest = false) t ~tool ~args =
  let calls = Option.value (Hashtbl.find t tool) ~default:[] in
  let same (c : _ Call.t) = Json_canonical.equal c.args args in
  let found =
    match List.find calls ~f:same, calls with
    | Some c, _ -> Some c
    | None, c :: _ when oldest -> Some c
    | None, _ -> None
  in
  Option.map found ~f:(fun (found : _ Call.t) ->
    (match List.filter calls ~f:(fun c -> not (phys_equal c found)) with
     | [] -> Hashtbl.remove t tool
     | rest -> Hashtbl.set t ~key:tool ~data:rest);
    found.value)
;;
