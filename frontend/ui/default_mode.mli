open! Core
open! Import

type t = Approval of P.Approval_mode.t [@@deriving sexp_of, equal]

val all : t list
val of_config : P.Config.t -> t
val apply : t -> P.Config.t -> P.Config.t
val fields : t -> string list

(** [fields] of [config], as [set_config] takes them. *)
val json_fields : t -> P.Config.t -> (string * P.Json.t) list

val to_string : t -> string

(** Also [on] (ask) and [off] (auto). *)
val of_string : string -> t option

(** The session mode a session starts in with [config]'s default. *)
val session_mode : P.Config.t -> Session_mode.t

val summary : P.Config.t -> string
val describe : t -> string

(** What [/confirm] takes, with what each does: on, off, then {!all}. *)
val arguments : (string * string) list
