open! Core

module Account : sig
  type t =
    { user : string
    ; legacy : bool
    ; email : string option
    ; password : string option
    ; oidc : (string * string) option
    ; admin : bool
    ; retired_into : string option
    }

  val make : string -> t
end

type t

val create : home:string option -> legacy:string list -> t Or_error.t
val all : t -> Account.t list
val find : t -> string -> Account.t option
val available : t -> string -> bool
val update : t -> Account.t list -> unit Or_error.t
val hash : string -> string Or_error.t
val verify : password:string -> string option -> bool
