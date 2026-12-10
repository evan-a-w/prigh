open! Core

(** A token count in a few characters: ["950"], ["9.5k"], ["12k"], ["1.2M"],
    ["340M"], ["3.1B"]. A float: totals pass [int]'s 32 bits under
    js_of_ocaml. *)
val to_string : float -> string
