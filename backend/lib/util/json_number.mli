open! Core
open! Import

(** Floats as RFC 8259 JSON numbers. Build every float [`Number] with these:
    [Float.to_string_hum] writes [1_234.5], [Float.to_string] [12.], [%g]
    loses digits and all of them write [nan] and [inf], none of which a
    strict parser (the frontends') accepts. Both write no trailing zeros,
    [-0] as [0], and [`Null] for a non-finite float, which JSON cannot
    represent (as JavaScript's [JSON.stringify] does). *)

(** [f] to 15 significant digits, so any decimal of up to 15 digits reads
    back exactly and arithmetic's noise ([1.4129999999999999e-05]) is
    dropped; with [decimals] (at least 0), rounded to that many places
    instead. *)
val of_float : ?decimals:int -> float -> Json.t

(** The shortest text that reads back as exactly [f] (up to 17 digits): for
    values passed on or stored rather than shown, such as timestamps with
    microseconds. *)
val of_float_exact : float -> Json.t

(** Whether [s] is a number in RFC 8259's grammar: an optional [-], [0] or
    digits not starting with [0], optionally [.] and digits, optionally [e]
    or [E], an optional sign and digits. *)
val is_valid : string -> bool
