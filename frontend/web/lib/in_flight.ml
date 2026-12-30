open! Core
open! Import

module Session = struct
  type t =
    | Switching of string
    | Starting
  [@@deriving sexp_of, equal]
end

module Delivery = struct
  module Kind = struct
    type t =
      | Prompt
      | Steer
      | Follow_up
      | Agent_steer of
          { agent : string
          ; follow_up : bool
          }
    [@@deriving sexp_of, equal]

    let rpc_method = function
      | Prompt -> "prompt"
      | Steer -> "steer"
      | Follow_up -> "follow_up"
      | Agent_steer _ -> "steer_agent"
    ;;
  end

  module Status = struct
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

  let is_active t =
    match t.status with
    | Sending | Confirmed -> true
    | Waiting_reconnect | Unconfirmed _ | Failed _ -> false
  ;;

  let needs_reconcile t =
    match t.status with
    | Waiting_reconnect | Unconfirmed _ -> true
    | Sending | Confirmed | Failed _ -> false
  ;;
end

module Reconcile = struct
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
  ; mode : Session_mode.t option
  ; filters : int
  ; resync_at_end : bool
  }
[@@deriving sexp_of]

let none =
  { session = None
  ; messages = false
  ; refreshing = false
  ; sending = 0
  ; deliveries = []
  ; next_delivery_seq = 0
  ; reconcile = None
  ; model = None
  ; thinking = None
  ; mode = None
  ; filters = 0
  ; resync_at_end = false
  }
;;

let for_session_switch t ~messages ~refreshing =
  { none with
    messages
  ; refreshing
  ; deliveries = t.deliveries
  ; next_delivery_seq = t.next_delivery_seq
  }
;;

let next_id t ~client_id ~now =
  let seq = t.next_delivery_seq + 1 in
  let stamp =
    match now with
    | Some ts ->
      sprintf "-%Ld" (Time_ns.to_int63_ns_since_epoch ts |> Int63.to_int64)
    | None -> ""
  in
  { t with next_delivery_seq = seq }, sprintf "%s-%d%s" client_id seq stamp
;;

let count_sending deliveries =
  List.count deliveries ~f:(fun (d : Delivery.t) ->
    Delivery.Status.equal d.status Sending)
;;

let with_deliveries t deliveries =
  { t with deliveries; sending = count_sending deliveries }
;;

let add_delivery t d = with_deliveries t (t.deliveries @ [ d ])

let find_delivery t id =
  List.find t.deliveries ~f:(fun d -> String.equal d.id id)
;;

let map_delivery t id ~f =
  with_deliveries
    t
    (List.map t.deliveries ~f:(fun d ->
       if String.equal d.id id then f d else d))
;;

let confirm_delivery t id =
  map_delivery t id ~f:(fun d -> { d with status = Confirmed })
;;

let mark_waiting_reconnect t id =
  map_delivery t id ~f:(fun d ->
    match d.status with
    | Sending -> { d with status = Waiting_reconnect }
    | Confirmed | Waiting_reconnect | Unconfirmed _ | Failed _ -> d)
;;

let mark_failed t id ~reason ~safe_retry =
  map_delivery t id ~f:(fun d ->
    { d with status = Failed { reason; safe_retry } })
;;

let mark_retrying t id ~sent_with_id =
  map_delivery t id ~f:(fun d ->
    { d with status = Sending; retried = true; sent_with_id })
;;

let remove_delivery t id =
  with_deliveries
    t
    (List.filter t.deliveries ~f:(fun d -> not (String.equal d.id id)))
;;

let backend_closed t =
  let deliveries =
    List.map t.deliveries ~f:(fun d ->
      match d.status with
      | Sending -> { d with status = Waiting_reconnect }
      | Confirmed | Waiting_reconnect | Unconfirmed _ | Failed _ -> d)
  in
  { (with_deliveries t deliveries) with reconcile = None }
;;

let mark_session_gone t ~session_id ~reason =
  let deliveries =
    List.filter_map t.deliveries ~f:(fun (d : Delivery.t) ->
      if not (String.equal d.session_id session_id)
      then Some d
      else (
        match d.status with
        | Confirmed -> None
        | Sending | Waiting_reconnect | Unconfirmed _ | Failed _ ->
          Some { d with status = Failed { reason; safe_retry = false } }))
  in
  let reconcile =
    match t.reconcile with
    | Some r when String.equal r.session_id session_id -> None
    | other -> other
  in
  { (with_deliveries t deliveries) with reconcile }
;;

let has_for_session t ~session_id =
  List.exists t.deliveries ~f:(fun (d : Delivery.t) ->
    String.equal d.session_id session_id)
;;

let all_waiting_have_ids t ~session_id =
  List.for_all t.deliveries ~f:(fun (d : Delivery.t) ->
    if not (String.equal d.session_id session_id)
    then true
    else (
      match d.status with
      | Waiting_reconnect | Confirmed -> d.sent_with_id
      | Sending | Unconfirmed _ | Failed _ -> true))
;;

let has_waiting_for_session t ~session_id =
  List.exists t.deliveries ~f:(fun (d : Delivery.t) ->
    String.equal d.session_id session_id
    &&
    match d.status with
    | Waiting_reconnect | Confirmed -> true
    | Sending | Unconfirmed _ | Failed _ -> false)
;;

let start_reconcile t ~session_id =
  if not (has_waiting_for_session t ~session_id)
  then { t with reconcile = None }
  else
    { t with
      reconcile =
        Some
          { session_id
          ; resync_done = false
          ; pending_done = false
          ; confirmed_ids = String.Set.empty
          ; steer_texts = []
          ; follow_up_texts = []
          ; agent_queues = []
          }
    }
;;

let reconcile_resync_done t ~session_id =
  match t.reconcile with
  | Some r when String.equal r.session_id session_id ->
    { t with reconcile = Some { r with resync_done = true } }
  | Some _ | None -> t
;;

let reconcile_pending_arrived
      t
      ~session_id
      ~confirmed_ids
      ~steer_texts
      ~follow_up_texts
      ~agent_queues
  =
  match t.reconcile with
  | Some r when String.equal r.session_id session_id ->
    { t with
      reconcile =
        Some
          { r with
            pending_done = true
          ; confirmed_ids =
              Set.union r.confirmed_ids (String.Set.of_list confirmed_ids)
          ; steer_texts
          ; follow_up_texts
          ; agent_queues
          }
    }
  | Some _ | None -> t
;;

let legacy_matches_user (d : Delivery.t) ~text ~has_images =
  if String.is_empty d.text
  then String.is_empty text || has_images
  else String.is_prefix text ~prefix:d.text
;;

let confirm_user_message t ~session_id ~client_message_id ~text ~has_images =
  match client_message_id with
  | Some id -> remove_delivery t id
  | None ->
    (* Never let an un-ID'd User event falsely acknowledge a delivery that was
       sent with a [client_message_id]: only match legacy un-ID'd prompts whose
       content matches. *)
    let rec drop_first_legacy = function
      | [] -> []
      | (d : Delivery.t) :: rest
        when String.equal d.session_id session_id
             && (not d.sent_with_id)
             && Delivery.Kind.equal d.kind Prompt
             && Delivery.is_active d
             && legacy_matches_user d ~text ~has_images -> rest
      | d :: rest -> d :: drop_first_legacy rest
    in
    with_deliveries t (drop_first_legacy t.deliveries)
;;

let clear_confirmed t ~session_id =
  with_deliveries
    t
    (List.filter t.deliveries ~f:(fun d ->
       not
         (String.equal d.session_id session_id
          && Delivery.Status.equal d.status Confirmed)))
;;

let deliveries_for_session t ~session_id =
  List.filter t.deliveries ~f:(fun d -> String.equal d.session_id session_id)
;;

let ids_to_check t ~session_id =
  List.filter_map t.deliveries ~f:(fun d ->
    if String.equal d.session_id session_id
       && d.sent_with_id
       && Delivery.needs_reconcile d
    then Some d.id
    else None)
;;

let confirm_ids t ~session_id ids =
  if Set.is_empty ids
  then t
  else
    with_deliveries
      t
      (List.filter t.deliveries ~f:(fun d ->
         not (String.equal d.session_id session_id && Set.mem ids d.id)))
;;
