open! Core
open! Import

type t = Approval of P.Approval_mode.t [@@deriving sexp_of, equal]

let all = List.map P.Approval_mode.all ~f:(fun m -> Approval m)
let of_config (c : P.Config.t) = Approval c.approval_mode
let apply (Approval approval_mode) (c : P.Config.t) = { c with approval_mode }
let fields _ = [ "approval_mode" ]

let json_fields t config =
  match P.Config.to_json config with
  | `Object all ->
    List.filter all ~f:(fun (name, _) ->
      List.mem (fields t) name ~equal:String.equal)
  | _ -> []
;;

let to_string = function
  | Approval m -> P.Approval_mode.to_string m
;;

let of_string s =
  match String.lowercase (String.strip s) with
  | "on" | "true" -> Some (Approval Ask)
  | "off" | "false" -> Some (Approval Auto)
  | s -> Option.map (P.Approval_mode.of_string s) ~f:(fun m -> Approval m)
;;

let session_mode (c : P.Config.t) : Session_mode.t =
  { approval = c.approval_mode; plan = false }
;;

let summary (c : P.Config.t) = P.Approval_mode.to_string c.approval_mode

let describe = function
  | Approval approval -> Session_mode.describe { approval; plan = false }
;;

let arguments =
  [ "on", describe (Approval Ask) ^ " (mode ask)"
  ; "off", describe (Approval Auto) ^ " (mode auto)"
  ]
  @ List.map all ~f:(fun t -> to_string t, describe t)
;;
