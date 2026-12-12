open! Core

(** What ran on a login, as [auth_status] gives it per account ([usage]) and
    [account_usage] per user. *)

module Totals : sig
  type t =
    { requests : Int64.t
    ; input : Int64.t (** tokens, cache reads included *)
    ; output : Int64.t
    ; cache_read : Int64.t
    ; cost_usd : float (** at API prices, also on a subscription *)
    }
  [@@deriving sexp_of, equal]

  val zero : t

  (** Nothing ran: no requests. *)
  val is_empty : t -> bool
end

type t =
  { today : Totals.t (** UTC *)
  ; last_7_days : Totals.t
  ; last_30_days : Totals.t
  }
[@@deriving sexp_of, equal]

val of_json : Json.t -> t Or_error.t

(** One user's use of a login: [account_usage]'s rows. *)
module User : sig
  type outer := t

  type t =
    { user : string
    ; you : bool (** the asking user's own *)
    ; usage : outer
    }
  [@@deriving sexp_of, equal]

  val list_of_json : Json.t -> t list Or_error.t
end
