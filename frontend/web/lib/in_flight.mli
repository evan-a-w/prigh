open! Core
open! Import

(** Requests in flight whose answer has not arrived yet, plus session-scoped
    pending/unconfirmed user message deliveries so short disconnects never
    silently drop drafts or attachments. *)

module Session : sig
  type t =
    | Switching of string
    | Starting
  [@@deriving sexp_of, equal]
end

module Delivery : sig
  module Kind : sig
    type t =
      | Prompt
      | Steer
      | Follow_up
      | Agent_steer of
          { agent : string
          ; follow_up : bool
          }
    [@@deriving sexp_of, equal]

    val rpc_method : t -> string
  end

  module Status : sig
    type t =
      | Sending
      | Confirmed
      | Waiting_reconnect
      | Unconfirmed of { safe_retry : bool }
      | Failed of
          { reason : string
          ; safe_retry : bool
          }
    [@@deriving sexp_of, equal]
  end

  type t =
    { id : string
    ; session_id : string
    ; kind : Kind.t
    ; text : string
    ; draft : string
    ; images : Image.t list
    ; attachments : Files.Attachment.t list
    ; pasted : string list
    ; sent_with_id : bool
    ; seen : int
    ; status : Status.t
    ; retried : bool
    }
  [@@deriving sexp_of, equal]

  val is_active : t -> bool
  val needs_reconcile : t -> bool
end

module Reconcile : sig
  type t =
    { session_id : string
    ; resync_done : bool
    ; pending_done : bool
    ; confirmed_ids : String.Set.t
    ; steer_texts : string list
    ; follow_up_texts : string list
    ; agent_queues : Agent_queue.t list
    }
  [@@deriving sexp_of, equal]
end

type t =
  { session : Session.t option
  ; messages : bool
  ; refreshing : bool
  ; sending : int
  ; deliveries : Delivery.t list
  ; next_delivery_seq : int
  ; reconcile : Reconcile.t option
  ; model : string option
  ; thinking : string option
  ; mode : Session_mode.t option (** approval mode *)
  ; filters : int
  ; resync_at_end : bool
  }
[@@deriving sexp_of]

val none : t

val for_session_switch : t -> messages:bool -> refreshing:bool -> t
val next_id : t -> client_id:string -> now:Time_ns.t option -> t * string
val add_delivery : t -> Delivery.t -> t
val find_delivery : t -> string -> Delivery.t option
val confirm_delivery : t -> string -> t
val mark_waiting_reconnect : t -> string -> t
val mark_failed : t -> string -> reason:string -> safe_retry:bool -> t
val mark_retrying : t -> string -> sent_with_id:bool -> t
val remove_delivery : t -> string -> t
val backend_closed : t -> t
val mark_session_gone : t -> session_id:string -> reason:string -> t
val has_for_session : t -> session_id:string -> bool
val all_waiting_have_ids : t -> session_id:string -> bool

val start_reconcile : t -> session_id:string -> t
val reconcile_resync_done : t -> session_id:string -> t

val reconcile_pending_arrived
  :  t
  -> session_id:string
  -> confirmed_ids:string list
  -> steer_texts:string list
  -> follow_up_texts:string list
  -> agent_queues:Agent_queue.t list
  -> t

val confirm_user_message
  :  t
  -> session_id:string
  -> client_message_id:string option
  -> text:string
  -> has_images:bool
  -> t

val clear_confirmed : t -> session_id:string -> t
val deliveries_for_session : t -> session_id:string -> Delivery.t list
val ids_to_check : t -> session_id:string -> string list
val confirm_ids : t -> session_id:string -> String.Set.t -> t
