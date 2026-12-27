open! Core

(** [sessions] is the complete listing for [scope]. Both operations refresh
    the index and return errors to allow local fallback. *)
val search
  :  conninfo:string
  -> scope:string
  -> sessions:Session.Summary.t list
  -> load:(Session.Summary.t -> Session.t option)
  -> query:string
  -> limit:int
  -> Session_search.Hit.t list Or_error.t

(** The number of sessions indexed in this scope after refresh. *)
val index
  :  conninfo:string
  -> scope:string
  -> sessions:Session.Summary.t list
  -> load:(Session.Summary.t -> Session.t option)
  -> int Or_error.t
