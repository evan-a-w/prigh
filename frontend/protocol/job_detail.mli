open! Core

(** [job_detail {id, agent_id?}]. Use [list_jobs {agent_id?}] to discover
    running and finished jobs in that scope. [merged] means stdout + stderr. *)
type t =
  { job : Job_info.t
  ; agent_id : string option
  ; tail : string
  ; truncated : bool
  ; merged : bool
  }
[@@deriving sexp_of, equal]

val of_json : Json.t -> t Or_error.t
