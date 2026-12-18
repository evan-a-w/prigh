open! Core
open! Import

(** The popup under the editor: slash commands, their arguments, [@] paths and
    [#] snippets. *)

module Source : sig
  type t =
    | Command
    | Argument of Slash.Argument.t
    | Path (** [@path], listed by the backend ([list_paths]) *)
    | Snippet (** [#name] at the start of a word: a snippet to insert *)
  [@@deriving sexp_of, equal]
end

type t [@@deriving sexp_of, equal]

val source : t -> Source.t
val prefix : t -> string
val items : t -> Picker.Item.t list
val selected : t -> int
val selected_item : t -> Picker.Item.t option

(** Whether [provider]'s models can be used: logged in to it, or a provider
    prigh has no login for (a CLI's, such as Codex's, which lists only what its
    own login offers). *)
val logged_in : Auth_status.t list -> string -> bool

(** What the editor's [text] with the caret at byte [cursor] completes, if
    anything. Paths and directories start without items: see [request]. *)
val compute
  :  ?chat_mode:bool
  -> ?sessions:Session_summary.t list
  -> ?hosts:Host.t list
  -> ?users:string list
  -> ?skills:Skill.t list
  -> ?snippets:Snippet.t list
  -> ?reminders:Reminder.t list (** the session's, for [/remind rm] *)
  -> ?forges:Forge_account.t list (** for [/login] and [/logout] *)
  -> ?engines:Deployed_engines.t (** for [/engine] *)
  -> ?worktrees:Worktree.t list
       (** the repository's, for [/worktree] and [/review] *)
  -> ?refs:Git_diff.Refs.t
       (** the reviewed repository's branches and tags, for [/review] *)
  -> ?composer:bool (** the backend deploys it: [/settings engines] *)
  -> superuser:bool (** offers the commands only superusers have *)
  -> text:string
  -> cursor:int
  -> models:Llm.t list
  -> auth:Auth_status.t list
  -> current_model:string option
  -> unit
  -> t option

(** Whether two completions are for the same thing, so the newer can keep the
    older's items and highlight. *)
val same : t -> t -> bool

(** The RPC that lists the items ([list_paths] or [list_dirs]) and its
    params. *)
val request : t -> (string * (string * Json.t) list) option

(** The backend's listing for [prefix]; stale ones are ignored. *)
val set_results : t -> prefix:string -> string list -> t

(** [/edit]'s files, best first, as matched here. *)
val set_files : t -> string list -> t

val move : t -> int -> t

(** The highlighted item is followed by more words ([/worktree open], say):
    accepting it does not run the command. *)
val takes_more : t -> bool

(** The text with the highlighted item in place of [prefix], and the caret
    after it. Commands get a trailing space (but [skill:], whose skill name
    follows), and files and skills a space (directories keep completing). *)
val accept : t -> text:string -> string * int

(** The text with a [Snippet] completion's [#name] replaced by the snippet's
    text, and the caret after it. *)
val insert_snippet : t -> text:string -> Snippet.t -> string * int
