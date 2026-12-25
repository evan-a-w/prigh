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

let choices =
  List.map defaults ~f:(function Approval approval ->
      { Session_mode.approval; plan = false })
;;

let cycle (current : Session_mode.t) =
  if current.plan
  then { Session_mode.approval = Smart; plan = false }
  else (
    match current.approval with
    | Smart -> { current with approval = Auto }
    | Ask | Auto_edit | Auto -> { current with approval = Smart })
;;
