open! Core

module Account : sig
  type t =
    { user : string
    ; email : string option
    ; password : bool
    ; oidc : bool
    ; token : bool
    ; host_token : bool
    ; superuser : bool
    }
  [@@deriving sexp_of]

  val of_json : Json.t -> t Or_error.t
end

module Inventory : sig
  type t =
    { accounts : Account.t list
    ; pull_enabled : bool
    ; pending : string option
    }
  [@@deriving sexp_of]

  val of_json : Json.t -> t Or_error.t
end

module Preview : sig
  type t =
    { sessions : int
    ; settings : int
    ; exclusions : string list
    ; token : (string[@sexp.opaque])
    ; confirmation : string
    ; transfer_admin : bool
    }
  [@@deriving sexp_of]

  val of_json : Json.t -> t Or_error.t
end

module Pull : sig
  type t =
    { created : int
    ; skipped : int
    }
  [@@deriving sexp_of]

  val of_json : Json.t -> t Or_error.t
end
