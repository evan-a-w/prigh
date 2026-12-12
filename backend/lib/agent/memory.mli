open! Core
open! Import

(** The user's memory: short notes the model saves when the user asks it to
    remember something, and recalls in later sessions (the [memory] tool,
    {!Tool_memory}). [~/.prigh/memory.json] under the world's home, so one
    per namespace with [-tokens]: [{"next": n, "notes": [...]}], oldest
    first.

    Kept by {!Note_store}. Make one per world.

    The user can turn memory off: [memory.enabled] set to [false] in their
    {!User_prefs} (absent: on). *)

type t

(** [~/.prigh/memory.json] under [home]. *)
val path : home:string -> string

(** The memory and the preferences under [home]. *)
val create : home:string -> t

(** [f] runs after every change made through this value: a note saved,
    edited or forgotten, memory turned on or off. *)
val subscribe : t -> f:(unit -> unit) -> unit

val enabled_key : string
val enabled : t -> bool
val set_enabled : t -> bool -> unit Or_error.t

(** Ids are [m1], [m2], ...: never reused. *)
module Note = Note_store.Note

module Saved : sig
  type t =
    | Added of Note.t
    | Replaced of Note.t (** a note with the same title, its id kept *)
  [@@deriving sexp_of]
end

val max_text : int
val max_title : int
val max_notes : int

(** Adds a note, or replaces the one with the same [title] (compared without
    case). Refused when [text] is empty or longer than [max_text] bytes
    (default {!max_text}), [title] longer than {!max_title}, or there are
    [max_notes] notes (default {!max_notes}). *)
val save
  :  t
  -> ?max_text:int
  -> ?max_notes:int
  -> ?title:string
  -> now:Time_float.t
  -> string
  -> Saved.t Or_error.t

(** Replaces the title and text of the note [id], keeping its id and
    dating it [now]; refused as {!save} is, or when another note has this
    title. *)
val edit
  :  t
  -> ?max_text:int
  -> id:string
  -> ?title:string
  -> now:Time_float.t
  -> string
  -> Note.t Or_error.t

(** Every note, oldest first. *)
val notes : t -> Note.t list Or_error.t

(** The notes [query] finds, best first: a note's id, or the notes holding
    the most of its words (case-insensitive, as a substring or within one
    typo of one of the note's words), the newest first among equals. *)
val search : Note.t list -> string -> Note.t list

(** Matches an id first, then a title unless [by_id] (case insensitive). *)
val forget : ?by_id:bool -> t -> string -> Note.t Or_error.t
