open! Core

(** The settings page's sections, listed down its side: one shows at a time. *)

type t =
  | Appearance
  | Sessions
  | Notifications
  | Tools
  | Labs
  | Models
  | Model_creator
  | Engines (** Diagnostics opened explicitly with /adapters. *)
  | Memory
  | About_you
  | Custom_instructions
  | Mcp
  | Git_hosting
  | Nix_store (** superusers only *)
  | Admin (** superusers only *)
  | Credentials (** superusers only *)
  | Account
[@@deriving sexp_of, equal, enumerate]

(** Visible sections in navigation order. *)
val available : ?composer:bool -> superuser:bool -> unit -> t list

(** [t], or the first section when [superuser] cannot see it. *)
val visible : ?composer:bool -> t -> superuser:bool -> t

(** The section's title. *)
val name : t -> string

(** A line on what is in it and where it is kept. *)
val about : t -> string

(** Its [/settings] argument, e.g. [git]. *)
val arg : t -> string

(** [/settings ARG]: by its argument or name, or a prefix of either. *)
val of_arg : string -> t option

(** Its tab's DOM id. *)
val tab_id : t -> string

module Move : sig
  (** The keys on the section list: ↑ ← [Prev], ↓ → [Next] (both wrap
      around), Home [First], End [Last]. *)
  type t =
    | Prev
    | Next
    | First
    | Last
  [@@deriving sexp_of, equal]
end

val move : ?composer:bool -> t -> Move.t -> superuser:bool -> t
