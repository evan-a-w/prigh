open! Core
open! Import

(** Floats as RFC 8259 JSON numbers. Build every float [`Number] with
    {!of_float}: [Float.to_string_hum] writes [1_234.5], [Float.to_string]
    [12.], [%g] loses digits and all of them write [nan] and [inf], none of
    which a strict parser (the frontends') accepts. *)

(** [f] to 15 significant digits, so any decimal of up to 15 digits reads
    back exactly and arithmetic's noise ([1.4129999999999999e-05]) is
    dropped; with [decimals], rounded to that many places instead. Without
    trailing zeros, and [-0] is [0]. [None] for a non-finite [f], which JSON
    cannot represent. *)
val to_string : ?decimals:int -> float -> string option

(** [`Number (to_string f)], or [`Null] for a non-finite [f] (as
    JavaScript's [JSON.stringify] does). *)
val of_float : ?decimals:int -> float -> Json.t

(** Whether [s] is a number in RFC 8259's grammar: an optional [-], [0] or
    digits not starting with [0], optionally [.] and digits, optionally [e]
    or [E], an optional sign and digits. *)
val is_valid : string -> bool
