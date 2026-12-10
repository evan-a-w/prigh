open! Core

(** Decoding helpers over [Jsonaf.t] with field-path error messages. *)

type t = Jsonaf.t [@@deriving sexp_of]

val equal : t -> t -> bool
val str : string -> t
val int : int -> t
val int64 : Int64.t -> t

(** An RFC 8259 number: 15 significant digits, never [_], [1.], [nan] or
    [inf]; [`Null] for a non-finite float. *)
val float : float -> t

val bool : bool -> t
val obj : (string * t) list -> t
val to_string : t -> string
val parse : string -> t Or_error.t

(** Field lookup; [None] when absent or [`Null]. *)
val field : t -> string -> t option

val string_field : t -> string -> string Or_error.t
val string_opt_field : t -> string -> string option Or_error.t

(** A JSON integer (also written [3e9]); out of range is an error. [to_int]
    only for numbers that stay small, as [int_field]. *)
val to_int : t -> int Or_error.t

val to_int64 : t -> Int64.t Or_error.t

(** Only for numbers that stay small (counts, indices, ports, limits):
    under js_of_ocaml [int] has 32 bits, and anything past
    [2_147_483_647] is an error. Token totals, byte sizes and external
    ids take [int64_field], times [time_ms_opt_field]. *)
val int_field : t -> string -> int Or_error.t

val int64_field : t -> string -> Int64.t Or_error.t

(** [int64_field], with [default] when the field is absent or [`Null]. *)
val int64_default_field : t -> string -> default:Int64.t -> Int64.t Or_error.t

(** [int64_field]; [None] when the field is absent or [`Null]. *)
val int64_opt_field : t -> string -> Int64.t option Or_error.t

val float_field : t -> string -> float Or_error.t
val bool_field : t -> string -> bool Or_error.t

(** [bool_field], with [default] when the field is absent or [`Null]. *)
val bool_default_field : t -> string -> default:bool -> bool Or_error.t

(** A time in milliseconds since the epoch; [None] when absent or [`Null]. *)
val time_ms_opt_field : t -> string -> Time_ns.t option Or_error.t

(** An array, each item read by [f]; an error says which item. *)
val list : t -> f:(t -> 'a Or_error.t) -> 'a list Or_error.t

val list_field : t -> string -> f:(t -> 'a Or_error.t) -> 'a list Or_error.t

(** [list_field], with [\[\]] when the field is absent. *)
val optional_list_field
  :  t
  -> string
  -> f:(t -> 'a Or_error.t)
  -> 'a list Or_error.t

val object_field : t -> string -> t Or_error.t
val to_string_or_error : t -> string Or_error.t
