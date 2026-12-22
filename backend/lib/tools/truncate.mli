open! Core

(** Bounds retained text by both line and byte count, without splitting
    UTF-8 characters. Non-positive limits retain nothing. The omission
    notice is additional. *)

type t =
  { text : string
  ; truncated : bool
  ; total_lines : int
  ; total_bytes : int
  }
[@@deriving sexp_of]

val count_lines : string -> int
val default_max_lines : int
val default_max_bytes : int

(** Keeps the beginning. *)
val head : ?max_lines:int -> ?max_bytes:int -> string -> t

(** Keeps the end; useful for command output where the conclusion matters. *)
val tail : ?max_lines:int -> ?max_bytes:int -> string -> t

(** Keeps the beginning (a third of the budget) and the end, with a line
    saying how much was omitted between them: errors often come first and
    conclusions last. *)
val head_and_tail : ?max_lines:int -> ?max_bytes:int -> string -> t
