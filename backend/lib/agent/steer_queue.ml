open! Core
open! Import

module Kind = struct
  type t =
    | Steer
    | Follow_up
  [@@deriving sexp_of, equal]

  let to_string = function
    | Steer -> "steer"
    | Follow_up -> "follow_up"
  ;;

  let of_string = function
    | "steer" -> Ok Steer
    | "follow_up" | "follow-up" -> Ok Follow_up
    | other ->
      Or_error.errorf "%S is not a queue: use \"steer\" or \"follow_up\"" other
  ;;
end

type 'a t =
  { steer : (int * 'a) Queue.t
  ; follow_up : (int * 'a) Queue.t
  ; mutable serial : int
  }

let create () =
  { steer = Queue.create (); follow_up = Queue.create (); serial = 0 }
;;

let queue t : Kind.t -> _ = function
  | Steer -> t.steer
  | Follow_up -> t.follow_up
;;

let push t kind item =
  t.serial <- t.serial + 1;
  Queue.enqueue (queue t kind) (t.serial, item)
;;

let oldest_steer t = Option.map (Queue.peek t.steer) ~f:fst
let is_empty t = Queue.is_empty t.steer && Queue.is_empty t.follow_up
let items t kind = List.map (Queue.to_list (queue t kind)) ~f:snd

let drain q =
  let items = Queue.to_list q in
  Queue.clear q;
  items
;;

let take_steers t = List.map (drain t.steer) ~f:snd
let take_follow_up t = Option.map (Queue.dequeue t.follow_up) ~f:snd
let take_all t = List.map (drain t.steer @ drain t.follow_up) ~f:snd

let chronological t =
  List.sort
    (Queue.to_list t.steer @ Queue.to_list t.follow_up)
    ~compare:(fun (i, _) (j, _) -> Int.compare i j)
;;

let commit t serial ~persist =
  let matches (i, _) = i = serial in
  let head q = Option.exists (Queue.peek q) ~f:matches in
  let pop q =
    persist ();
    ignore (Queue.dequeue_exn q);
    true
  in
  if head t.steer
  then pop t.steer
  else if head t.follow_up
  then pop t.follow_up
  else if Queue.exists t.follow_up ~f:matches
  then (
    (* [steers_first] may have put newer steers before older follow-ups. *)
    persist ();
    Queue.filter_inplace t.follow_up ~f:(fun item -> not (matches item));
    true)
  else false
;;

let steers_first t =
  if Queue.is_empty t.steer
  then false
  else (
    Queue.blit_transfer ~src:t.follow_up ~dst:t.steer ();
    Queue.blit_transfer ~src:t.steer ~dst:t.follow_up ();
    true)
;;

let replace q items =
  Queue.clear q;
  List.iter items ~f:(Queue.enqueue q)
;;

let pop_last t =
  let pop q =
    match List.rev (Queue.to_list q) with
    | [] -> None
    | last :: rest ->
      replace q (List.rev rest);
      Some (snd last)
  in
  match pop t.follow_up with
  | Some _ as item -> item
  | None -> pop t.steer
;;

let remove t kind ~index ~matches =
  let q = queue t kind in
  let items = Queue.to_list q in
  match List.nth items index with
  | Some (_, item) when matches item ->
    replace q (List.filteri items ~f:(fun i _ -> i <> index));
    Ok item
  | _ ->
    Or_error.error_string
      "that message is no longer queued: it was delivered or removed already"
;;
