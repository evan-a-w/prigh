open! Core
open! Import

type t = string list [@@deriving sexp_of, equal]

let create phrases = List.map phrases ~f:String.lowercase
let none = []

let said t stderr =
  let stderr = String.lowercase stderr in
  List.exists t ~f:(fun substring -> String.is_substring stderr ~substring)
;;
