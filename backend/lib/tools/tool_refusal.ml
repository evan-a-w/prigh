open! Core
open! Import

type t =
  | Cancelled
  | Denied of string option
  | Refused of string
[@@deriving sexp_of, equal]

let text = function
  | Cancelled -> "[cancelled]"
  | Denied None -> "[denied by user]"
  | Denied (Some reason) -> sprintf "[denied by user] Their reason: %s" reason
  | Refused text -> text
;;

let to_result t = Tool_result.error (text t)
