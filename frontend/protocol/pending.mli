open! Core

(** [get_pending]: what a session is waiting on, for a frontend that
    (re)connects or switches to it: queued texts, tool confirmations and
    [ask_user] questions. *)

module Confirm : sig
  (** What is asked. *)
  module Kind : sig
    type t =
      | Tool (** whether the call may run *)
      | Judged of
          { model : string
          ; reason : string
          }
      (** whether the call may run, which the approval model [model]
          ([smart] mode) left to the user, saying why: its reason, or why it
          gave no verdict *)
      | Computer_use of { host : string }
      (** whether prigh may control [host]'s (its name) screen, mouse and
          keyboard until control ends; then the call runs (or asks again as
          a [Tool]) *)
    [@@deriving sexp_of, equal]
  end

  type t =
    { call_id : string
    ; agent_id : string option (** a subagent's call *)
    ; name : string
    ; summary : string
    ; rules : string list (** what "don't ask again" allows *)
    ; kind : Kind.t
    }
  [@@deriving sexp_of, equal]

  val of_json : Json.t -> t Or_error.t
end

module Ask : sig
  type t =
    { call_id : string
    ; questions : Question.t list
    ; deadline : Time_ns.Alternate_sexp.t option
      (** when the agent stops waiting and carries on by itself *)
    }
  [@@deriving sexp_of, equal]

  val of_json : Json.t -> t Or_error.t
end

type t =
  { steer_texts : string list
  ; follow_up_texts : string list
  ; interrupt_id : string option
  ; agents : Agent_queue.t list (** the subagents' queues, those not empty *)
  ; confirms : Confirm.t list
  ; questions : Ask.t list
  ; confirmed_client_message_ids : string list [@sexp.list]
    (** subset of the [client_message_ids] sent with [get_pending] that the
        session has already accepted *)
  }
[@@deriving sexp_of, equal]

val of_json : Json.t -> t Or_error.t
