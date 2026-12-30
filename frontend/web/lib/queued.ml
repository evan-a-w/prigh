open! Core
open! Import
module Message = Prigh_ui.Queued_message

type t =
  { items : Message.t list
  ; delivering : Message.t list
  ; announced : string list
  ; interrupt_id : string option
  ; interrupting : bool
  }
[@@deriving sexp_of]

let empty =
  { items = []
  ; delivering = []
  ; announced = []
  ; interrupt_id = None
  ; interrupting = false
  }
;;

let interrupt_id t = if t.interrupting then None else t.interrupt_id
let interrupt t = { t with interrupting = true }

let interrupt_failed t id =
  if Option.equal String.equal t.interrupt_id (Some id)
  then { t with interrupting = false }
  else t
;;

let items t = t.items
let count t = List.length t.items

let texts items kind =
  List.filter_map items ~f:(fun (m : Message.t) ->
    Option.some_if (Message.Kind.equal m.kind kind) m.text)
;;

(* Match each occurrence of a repeated text at most once. *)
let partition_missing items ~from:others =
  let rest = ref others in
  List.partition_tf items ~f:(fun (m : Message.t) ->
    match List.findi !rest ~f:(fun _ text -> String.equal text m.text) with
    | Some (i, _) ->
      rest := List.filteri !rest ~f:(fun j _ -> j <> i);
      false
    | None -> true)
;;

(* Some never show (an abort from another frontend): the newest only. *)
let max_delivering = 10

let update t ~steer ~follow_up ~interrupt_id =
  let gone, _ = partition_missing t.items ~from:(steer @ follow_up) in
  let pending, delivered = partition_missing gone ~from:t.announced in
  let delivering = t.delivering @ pending in
  ( { items = Message.of_queues ~steer ~follow_up
    ; interrupt_id
    ; interrupting =
        t.interrupting && Option.equal String.equal t.interrupt_id interrupt_id
    ; delivering = List.drop delivering (List.length delivering - max_delivering)
    ; announced = []
    }
  , delivered )
;;

let remove t (m : Message.t) =
  let items = List.filter t.items ~f:(Fn.non (Message.equal m)) in
  { t with
    interrupt_id =
      (if Message.Kind.equal m.kind Steer && m.index = 0
       then None
       else t.interrupt_id)
  ; items =
      Message.of_queues
        ~steer:(texts items Steer)
        ~follow_up:(texts items Follow_up)
  }
;;

let delivered t ~text =
  match
    List.findi t.delivering ~f:(fun _ (m : Message.t) ->
      String.equal m.text text)
  with
  | Some (i, m) ->
    ( { t with delivering = List.filteri t.delivering ~f:(fun j _ -> j <> i) }
    , Some m )
  | None ->
    (* An interrupted batch announces its messages before the queue shrinks. *)
    if
      Option.is_none t.interrupt_id
      && List.exists t.items ~f:(fun m -> String.equal m.text text)
    then { t with announced = text :: t.announced }, None
    else t, None
;;

let forget_delivering t = { empty with items = t.items }
