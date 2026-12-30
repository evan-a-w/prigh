open! Core
open! Import

let argument name =
  match String.lowercase (String.strip name) with
  | "full access" | "full-access" -> "auto"
  | other -> other
;;

let defaults : Default_mode.t list = [ Approval Smart; Approval Auto ]

let label (mode : Default_mode.t) =
  match mode with
  | Approval Auto -> "Full access"
  | _ -> String.capitalize (Default_mode.to_string mode)
;;

let choices = List.map defaults ~f:(function Approval approval -> approval)

let cycle (current : Session_mode.t) : Session_mode.t =
  match current with
  | Smart -> Auto
  | Ask | Auto_edit | Auto -> Smart
;;
