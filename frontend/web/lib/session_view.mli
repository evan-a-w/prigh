open! Core
open! Import

(** The current session's bar over the chat. *)

(** Desktop shows the session breadcrumb, notes, Quick look and panel
    toggles. When the sidebar is not docked the bar also has Sessions
    and Settings. On a phone the ⋯ menu opens session settings, panel
    toggles and the activity sheet. *)
val chrome : App.Model.t -> inject:(App.Action.t -> unit Effect.t) -> Node.t
