open! Core

type t =
  { id : string
  ; path : string
  ; name : string option
  ; description : string option
  ; cwd : string
  ; created_at : string
  ; updated_at : string option
  ; first_prompt : string option
  ; work_status : string option [@sexp.option]
  ; message_count : int
  ; parent : string option
  ; live : bool (** loaded in the backend *)
  ; running : bool (** its turn, or background subagents or jobs *)
  ; background : int (** running background subagents and jobs *)
  ; clients : int (** frontends attached to it *)
  ; waiting : int (** confirmations and questions waiting for the user *)
  ; failed : bool (** its last reply ended in an error *)
  ; archived : bool
  ; pinned : bool option
    (** [None]: the backend cannot pin sessions (it predates [set_pinned]) *)
  ; bytes : Int64.t (** on disk *)
  ; host : string option (** the tool host its cwd is on, when recorded *)
  ; repo : Repo.t option
    (** where its cwd is in git; [None] outside a repository, or unknown *)
  ; worktrees : Session_worktree.t list
    (** those that matter to it, not removed yet, by when they first did *)
  ; home : Session_home.t option
    (** where a worktree switch took it from, for [/worktree back] *)
  }
[@@deriving sexp_of, equal]

val of_json : Json.t -> t Or_error.t

(** One line for lists: the description if there is one, else the first prompt,
    else ["(empty)"]. *)
val blurb : t -> string

(** ["512 B"], ["3.4 KB"], ["12.0 MB"]: for confirmations. *)
val size_string : Int64.t -> string

val total_bytes : t list -> Int64.t

(** What a [sessions_changed] event says changed: the entries of the
    sessions that changed, as [list_sessions] would show them now, and the
    ids of those it no longer lists. *)
module Change : sig
  type summary := t

  type t =
    { changed : summary list
    ; removed : string list
    }
  [@@deriving sexp_of, equal]

  (** [None] for an event without either: refetch [list_sessions]. *)
  val of_json : Json.t -> t option Or_error.t

  (** The list with the change made: the changed entries replace those with
      their ids, or are added, where [list_sessions] would put them (most
      recently updated first); the removed ones go. *)
  val apply : t -> summary list -> summary list
end
