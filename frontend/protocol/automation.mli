open! Core

(** Scheduled messages in the attached session. Times are Unix seconds. *)
type t =
  { id : string
  ; message : string
  ; minutes : int
  ; until : float option
  ; next : float option
  ; status : string
  }
[@@deriving sexp_of, equal]

val of_json : Json.t -> t Or_error.t
