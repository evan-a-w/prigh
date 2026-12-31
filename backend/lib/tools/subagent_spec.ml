open! Core
open! Import

let name = "subagent"
let continue_name = "subagent_continue"
let status_name = "subagent_status"
let cancel_name = "subagent_cancel"
let message_name = "subagent_message"
let session_status_name = "session_status"

let control_names =
  [ status_name; cancel_name; message_name; continue_name; session_status_name ]
;;

let worktree_arg args =
  match Json.member "worktree" args with
  | None | Some `Null | Some `False -> None
  | Some `True -> Some `Auto
  | Some (`String s) ->
    (match String.strip s with
     | "" | "false" | "no" | "none" -> None
     | "auto" | "true" | "yes" -> Some `Auto
     | branch -> Some (`Branch branch))
  | Some _ ->
    raise
      (Tool_args.Invalid "worktree must be a branch name or \"auto\" (or true)")
;;

let wants_worktree args =
  match worktree_arg args with
  | Some _ -> true
  | None -> false
  | exception Tool_args.Invalid _ -> false
;;

let wanted_engine args =
  match Tool_args.string_opt args "engine" with
  | Some s ->
    let s = String.strip s in
    Option.some_if (not (String.is_empty s)) s
  | None -> None
  | exception Tool_args.Invalid _ -> None
;;

module External = struct
  type run_result =
    { messages : Message.t list
    ; cost_usd : float
    }

  type t =
    { deployed : Engines.t
    ; current : unit -> Engine_choice.t
    ; harness_model : unit -> Model.t
    ; external_models : host:string -> Adapter_id.t -> Model.t list option
    ; approval_mode : unit -> Approval_mode.t
    ; add_spend : usage:Usage.t -> cost_usd:float -> unit
    ; run :
        adapter:Adapter_id.t
        -> host_id:string
        -> host_name:string
        -> cwd:string
        -> model:string option
        -> thinking:Thinking.t
        -> approval:Approval_mode.t
        -> developer_instructions:string option
        -> resume:string option
        -> handoff_from:Engine_choice.t option
        -> fork:Handoff.Fork.t option
        -> session:Session.t
        -> on_thread:(string -> unit)
        -> depth:int
        -> agent_id:string
        -> home:(unit -> string option)
        -> tools:Tool.t list
        -> context:Tool.Context.t
        -> emit:(Agent_event.t -> unit)
        -> steer:(unit -> Message.t list)
        -> await_steer:(unit -> unit)
        -> wake:(unit -> Message.t list)
        -> cancel:Cancellation.t
        -> prompts:Message.t list
        -> run_result
    }
end
