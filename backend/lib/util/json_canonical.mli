open! Core
open! Import

(** JSON compared as what it means rather than how it is written: an
    object's members in key order (recursively), so two documents that
    differ only in the order of their keys are equal. Arrays keep their
    order. *)

(** [json] with every object's members sorted by key. *)
val of_json : Json.t -> Json.t

(** Whether [a] and [b] are the same once canonical. *)
val equal : Json.t -> Json.t -> bool
