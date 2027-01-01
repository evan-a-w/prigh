open! Core
open! Import

(** Manual provisioning for Authentik's "Based on user UUID" subject mode
    (user_uuid). The provider must emit the unmodified user UUID as sub.
    Email is metadata only. *)
type t

(** Call before starting tools. Clears the API token and file variables
    even when configuration is incomplete. *)
val config_from_env : Authentik.Config.t option -> t option Or_error.t

(** Fetch and validate all pages before importing any identities. Only
    active internal/external users directly in the configured group qualify.
    Returns created and skipped counts. *)
val pull : env:Env.t -> t -> User_access.Signed_in.t -> Json.t Or_error.t

module For_testing : sig
  val config
    :  getenv:(string -> string option)
    -> read:(string -> string)
    -> Authentik.Config.t option
    -> t option Or_error.t

  val pull
    :  request:(url:string -> Json.t Or_error.t)
    -> t
    -> User_access.Signed_in.t
    -> Json.t Or_error.t
end
