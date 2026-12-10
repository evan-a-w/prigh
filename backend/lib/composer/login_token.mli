open! Core
open! Import

(** The token of one of prigh's logins a harness's process was started on,
    for a harness that reads it only then (Antigravity): the process runs on
    it for its life, and is replaced once it expires within [renew_within]
    of its expiry (the harness's policy, carried with the token so that
    whoever holds the process can tell, {!Harness_pool} included). *)

type t [@@deriving sexp_of]

val create : Provider_auth.Resolved.t -> renew_within_ms:int -> t
val resolved : t -> Provider_auth.Resolved.t

(** The access token. *)
val token : t -> string

(** Whether it expires within [renew_within_ms] of [now_ms]: a process on it
    is replaced before its next turn. A token without an expiry never
    does. *)
val expires_soon : t -> now_ms:int -> bool

(** Whether it expired by [now_ms]: a process on it can do nothing more. *)
val expired : t -> now_ms:int -> bool

(** A turn of a process on it was refused, or failed in a way that says
    the process lost the use of it: every holder of the process (a shared
    one's sessions, {!Harness_pool}) replaces it, on a newer token. *)
val refuse : t -> unit

val refused : t -> bool
