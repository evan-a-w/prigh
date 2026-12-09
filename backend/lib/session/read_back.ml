open! Core
open! Import

type t =
  { session : string
  ; at : string
  ; messages : int
  }
[@@deriving sexp_of, equal]

let readable t index = index < t.messages

module Fork_point = struct
  type t =
    { session : string
    ; at : string
    ; indexed : Message.t list
    }
end

let of_fork_point ({ session; at; indexed } : Fork_point.t) ~copied =
  let rec common n = function
    | a :: indexed, b :: copied when Message.equal a b ->
      common (n + 1) (indexed, copied)
    | _ -> n
  in
  { session; at; messages = common 0 (indexed, copied) }
;;
