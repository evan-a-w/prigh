open! Core
open! Import

(** Parts of delegation the parent must know before running the tool. *)
val name : string

val continue_name : string
val status_name : string
val cancel_name : string
val message_name : string
val control_names : string list
val worktree_arg : Json.t -> [ `Auto | `Branch of string ] option
val wants_worktree : Json.t -> bool
val wanted_engine : Json.t -> string option

module External : sig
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
    ; plan_mode : unit -> bool
    ; add_spend : usage:Usage.t -> cost_usd:float -> unit
    ; run :
        adapter:Adapter_id.t
        -> host_id:string
        -> host_name:string
        -> cwd:string
        -> model:string option
        -> thinking:Thinking.t
        -> approval:Approval_mode.t
        -> plan:bool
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
