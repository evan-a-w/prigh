open! Core
open! Import

(** Recent shows pinned sessions first. On desktop the other tabs show
    pinned sessions alone or group sessions by project. The archive is
    available below each view. Search lives in {!Control_centre}. *)

(** The name, else the description or first prompt. *)
val title : Session_summary.t -> string

(** The DOM id of a session's row in the sidebar (focused from the keyboard). *)
val dom_id : string -> string

module Tab : sig
  type t =
    | Recent
    | Pinned
    | Projects
  [@@deriving sexp_of, equal]
end

module Sections : sig
  type t =
    { pinned : Prigh_ui.Session_search.Result.t list
    ; active : Prigh_ui.Session_search.Result.t list
      (** the others not archived *)
    ; archived : Prigh_ui.Session_search.Result.t list
    }
end

(** Pinned, and not archived (archiving unpins). *)
val is_pinned : Session_summary.t -> bool

(** The sessions in their groups, each in the backend's order. *)
val sections : Session_summary.t list -> Sections.t

(** Visible groups before the optional archive, in navigation order. *)
val groups
  :  tab:Tab.t
  -> Sections.t
  -> (string option * Prigh_ui.Session_search.Result.t list) list

val shown
  :  ?tab:Tab.t
  -> Session_summary.t list
  -> archived_open:bool
  -> Session_summary.t list
