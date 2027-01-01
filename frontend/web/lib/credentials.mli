open! Core
open! Import
open Credential_reply

module Page : sig
  type t =
    | Accounts
    | Edit of Account.t option
    | Disable of Account.t
    | Pull
    | Choose of Account.t
    | Review of Account.t * Account.t * Preview.t
  [@@deriving sexp_of]
end

module Action : sig
  type t =
    | Refresh
    | Filter of string
    | Back
    | Create
    | Manage of string
    | Save of
        { user : string
        ; email : string
        ; password : (string[@sexp.opaque])
        }
    | Disable_password
    | Pull_accounts
    | Confirm
    | Merge
    | Preview of string
    | Type of string
    | Transfer of bool
    | Queue
  [@@deriving sexp_of]
end

module Pending : sig
  type t =
    | Load
    | Save
    | Disable
    | Pull
    | Preview of Account.t * Account.t
    | Merge
  [@@deriving sexp_of]
end

type t = private
  { inventory : Inventory.t option
  ; page : Page.t
  ; query : string
  ; typed : string
  ; transfer : bool
  ; pending : Pending.t option
  ; seq : int
  ; error : string option
  ; notice : string option
  }
[@@deriving sexp_of]

val empty : t
val reset : t -> t
val load : t -> t * Request.Method.t option
val update : t -> Action.t -> t * Request.Method.t option
val reply : t -> int -> (Json.t, string) Result.t -> t * Request.Method.t option
val can_merge : t -> bool
