open! Core
open! Import

let is_managed_subagent agent ~meth ~params =
  match meth with
  | "steer_agent" | "dequeue_agent" | "remove_agent_queued" ->
    (match Json.member "agent_id" params with
     | Some (`String agent_id) -> Agent.has_managed_subagent agent ~agent_id
     | _ -> false)
  | _ -> false
;;

let check agent ~meth ~params =
  if is_managed_subagent agent ~meth ~params
  then Ok ()
  else (
    match Capabilities.method_feature meth with
    | None -> Ok ()
    | Some feature -> Agent.require agent feature)
;;
