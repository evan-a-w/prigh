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

let idle = { status = Done; reason = ""; delegated = false; tools = None }
let visible t = not t.delegated

let node ~id ~parent ~name work =
  { Node.id
  ; parent = (if work.delegated then parent else None)
  ; name = Option.value name ~default:id
  ; work
  }
;;
