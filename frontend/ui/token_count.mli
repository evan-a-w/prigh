open! Core

(** Token counts for display. Floats: totals pass [int]'s 32 bits under
    js_of_ocaml. *)

module Style : sig
  type t =
    | Short
    (** a few characters, rounded: ["950"], ["9.5k"], ["12k"], ["1.2M"],
        ["340M"], ["3.1B"] (the TUI, accounts' usage) *)
    | Status
    (** ["9.5k"], ["12k"] rounded down, ["1.2M"], ["3.1B"] (prigh-web's
        context ring and status) *)
    | Detail (** one decimal from a thousand: ["12.3k"], ["1.2M"], ["3.1B"] *)
    | Thousands
    (** in thousands: ["9.5k"], ["123k"], then as [Status] (prigh-web's
        reply footers) *)
end

(** [style] is [Short] by default. *)
val to_string : ?style:Style.t -> float -> string
