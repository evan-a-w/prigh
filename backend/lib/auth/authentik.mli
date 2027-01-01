open! Core
open! Import

(** Authentik's confidential-client code flow with a per-provider issuer. *)
module Config : sig
  type t

  val issuer : t -> string
  val client_id : t -> string
end

(** Call before starting tools. Removes the secret and secret file variables
    from the inherited environment. *)
val config_from_env : unit -> Config.t option Or_error.t

val callback_path : string

type t

val create : env:Env.t -> Config.t -> t
val issuer : t -> string
val origin : t -> string

(** The browser cookie is independent of the public OAuth state. *)
val start : t -> string * string

(** Consume the browser-bound state before contacting the provider. *)
val callback
  :  t
  -> cookie:string
  -> query:(string * string) list
  -> Oidc_jwt.Claims.t Or_error.t

module For_testing : sig
  val config
    :  getenv:(string -> string option)
    -> read:(string -> string)
    -> Config.t option Or_error.t

  val create
    :  request:(url:string -> body:string option -> Json.t Or_error.t)
    -> now:(unit -> int)
    -> Config.t
    -> t
end
