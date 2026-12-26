open! Core
open! Import

(** A tool call as a compact card: status, what it acts on, and its output
    presented per tool (bash, read, write, edit, ls/grep/find, subagent, jobs,
    web_fetch, job_input).
    [streaming]: the call's arguments are still arriving. [running]: the agent
    is working, so a call without a result is still to get one. [nested]
    renders a subagent's transcript. Outputs fold as [fold] says, under the
    call's id.
    A [render_ui] call shows its components ({!Ui_view}) with [ui]'s state
    (default none). *)
val view
  :  ?ui:Ui_context.Page.t
  -> ?linked:bool (** grouped command and output share one inspector *)
  -> ?started:Time_ns.t
       (** when its message ended: its row shows how long it took from
           then to its result *)
  -> nested:(Chat.Subagent.t -> Node.t)
  -> fold:Fold.t
  -> streaming:bool
  -> running:bool
  -> Tool_call.t
  -> Chat.Tool.t option
  -> Node.t

(** Whether a command launched the job read by the following call. *)
val linked_output : Chat.t -> Tool_call.t -> Tool_call.t -> bool

(** The short name of the subagent [id] started in [chat], if it is there. *)
val agent_name : Chat.t -> string -> string option

(** The fold key that opens the call [id]'s card (its line toggles it). *)
val open_key : string -> string

(** The job id on a card's inspector button, read by the chat listener. *)
val inspect_job_attribute : string

(** A tool the provider ran (web search) as a card like a tool call's.
    [running]: its message is still streaming, so a missing output is still
    to come. *)
val server_tool : fold:Fold.t -> running:bool -> Content.Server_tool.t -> Node.t

(** A subagent's latest step: its current tool call, or the last line of its
    text. *)
val last_activity : Chat.t -> string option

module Status : sig
  type t =
    | Preparing (** its arguments are still arriving *)
    | Running
    | Done
    | Failed
    | Interrupted (** cancelled, or the agent stopped before its result *)

  (** The lamp while it runs, else its mark. *)
  val icon : t -> Node.t
end

(** Where a call is, as its card shows it: [streaming] and [running] as for
    [view]. *)
val status : streaming:bool -> running:bool -> Chat.Tool.t option -> Status.t
