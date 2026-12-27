open! Core

module Cost : sig
  module Long_prompt : sig
    type t =
      { above : int
      ; input : float
      ; output : float
      ; cache_read : float
      }
    [@@deriving sexp_of, equal]
  end

  type t =
    { input : float
    ; output : float
    ; cache_read : float
    ; long_prompt : Long_prompt.t option [@sexp.option]
    }
  [@@deriving sexp_of, equal]
end

(** The largest image the model accepts, as the backend knows it. *)
module Image_limit : sig
  type t =
    { max_bytes : int (** decoded *)
    ; max_dimension : int (** pixels, either way *)
    }
  [@@deriving sexp_of, equal]
end

type t =
  { id : string
  ; provider : string
  ; key : string
  ; name : string
  ; context_window : int
  ; max_output : int
  ; supports_thinking : bool
  ; thinking_options : string list
    (** what [set_thinking] takes for it, in cycling order (["off"],
        ["default"], then its effort levels); [\[\]] from a backend from
        before it sent them: see {!Thinking.options} *)
  ; thinking_default : string option
    (** the level the provider picks when sent none, when known *)
  ; cost : Cost.t
  ; image_limit : Image_limit.t option
    (** [None] from a backend from before it sent one *)
  ; legacy : bool
    (** superseded by a newer model of its family: left out of the model
        pickers (still taken by name: [/model <id>]); [false] from a backend
        from before it said *)
  }
[@@deriving sexp_of, equal]

(** A display-only fallback for an ID absent from the catalog. *)
val label_of_id : string -> string

(** The catalog name, with raw IDs and versioned GPT spelling made readable. *)
val display_name : t -> string

(** Names by key and unambiguous bare ID. Earlier entries win for a given key. *)
val display_names : t list -> string String.Map.t

(** Price a single request, selecting its tier before summing across replies. *)
val cost_usd : t -> Usage.t -> float

val of_json : Json.t -> t Or_error.t
