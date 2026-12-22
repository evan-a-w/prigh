open! Core
open! Import

module Ending : sig
  type t =
    | Duration
    | Until
    | Forever
  [@@deriving sexp_of, equal]
end

module Action : sig
  type t =
    | Message of string
    | Count of string
    | Hours of bool
    | Ending of Ending.t
    | Duration of string
    | Until of string
    | Review
    | Cancel
    | Create
    | Pause of string
    | Resume of string
    | Remove of string
    | Delete of string
  [@@deriving sexp_of, equal]
end

type t =
  { message : string
  ; count : string
  ; hours : bool
  ; ending : Ending.t
  ; duration : string
  ; until : string
  ; review : bool
  ; deleting : string option
  ; pending : bool
  ; seq : int
  ; error : string option
  }
[@@deriving sexp_of, equal]

val empty : t
val now : unit -> float
val local : float -> string
val schedule : t -> now:float -> (string * (string * Json.t) list) Or_error.t
val update : t -> now:float -> Action.t -> t * (string * Json.t) list option
