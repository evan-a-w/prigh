open! Core
open! Import

let argument name =
  match String.lowercase (String.strip name) with
  | "full access" | "full-access" -> "auto"
  | other -> other
;;

let defaults : Default_mode.t list = [ Approval Smart; Approval Auto; Chat ]

let label (mode : Default_mode.t) =
  match mode with
  | Approval Auto -> "Full access"
  | _ -> String.capitalize (Default_mode.to_string mode)
;;

let choices (current : Session_mode.t) =
  List.map defaults ~f:(function
    | Approval approval -> { Session_mode.approval; plan = false; chat = false }
    | Chat -> { current with chat = true })
;;

let cycle (current : Session_mode.t) =
  if current.chat || current.plan
  then { Session_mode.approval = Smart; plan = false; chat = false }
  else (
    match current.approval with
    | Ask | Auto_edit -> { current with approval = Smart }
    | Smart -> { current with approval = Auto }
    | Auto -> { current with chat = true })
;;
