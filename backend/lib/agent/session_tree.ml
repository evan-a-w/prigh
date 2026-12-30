open! Core
open! Import

module Status = struct
  type t =
    | Working
    | Partially_blocked
    | Blocked
    | Done
  [@@deriving sexp, jsonaf, equal]

  let label = function
    | Working -> "Working"
    | Partially_blocked -> "Partially blocked"
    | Blocked -> "Blocked"
    | Done -> "Done"
  ;;

  let active = function
    | Working | Partially_blocked -> true
    | Blocked | Done -> false
  ;;
end

type t =
  { status : Status.t
  ; reason : string
  ; delegated : bool
  ; hidden : bool option [@jsonaf.option] [@sexp.option]
  ; tools : string list option [@jsonaf.option] [@sexp.option]
  }
[@@deriving sexp, jsonaf, equal]

type t_work = t [@@deriving sexp_of, equal]

module Node = struct
  type t =
    { id : string
    ; parent : string option
    ; name : string
    ; work : t_work
    }
  [@@deriving sexp_of, equal]
end

let idle =
  { status = Done; reason = ""; delegated = false; hidden = None; tools = None }
;;

let visible t = not (Option.value t.hidden ~default:t.delegated)

(* A blocked descendant contributes a blocker to ongoing work, but cannot
   block a parent that has already finished. Never persist this projection. *)
let sidebar_status ~children ~status ~id (own : Status.t) =
  if Set.is_empty (children id)
  then own
  else (
    let seen = String.Hash_set.create () in
    let rec visit active blocked = function
      | [] ->
        if active
        then if blocked then Status.Partially_blocked else Working
        else own
      | key :: rest ->
        if Hash_set.mem seen key
        then visit active blocked rest
        else (
          Hash_set.add seen key;
          let state = if String.equal key id then own else status key in
          let active = active || Status.active state in
          let blocked =
            blocked
            ||
            match state with
            | Blocked | Partially_blocked -> true
            | Working | Done -> false
          in
          if active && blocked
          then Status.Partially_blocked
          else
            visit
              active
              blocked
              (Set.fold (children key) ~init:rest ~f:(fun acc k -> k :: acc)))
    in
    visit false false [ id ])
;;

let node ~id ~parent ~name work =
  { Node.id
  ; parent = (if work.delegated then parent else None)
  ; name = Option.value name ~default:id
  ; work
  }
;;
