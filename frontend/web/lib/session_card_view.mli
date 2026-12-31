open! Core
open! Import

(** Session activity in the desktop toolbar and the phone sheet. *)

(** It has subagents, jobs, automations or worktrees to show. *)
val something : App.Model.t -> bool

(** The elapsed times shown in the card need updating. *)
val has_running_job : App.Model.t -> bool

(** A desktop row displays elapsed time. *)
val has_running_activity : App.Model.t -> bool

(** Desktop header trigger and its activity panel. *)
val quick_look : App.Model.t -> inject:(App.Action.t -> unit Effect.t) -> Node.t

(** A phone's activity sheet, inline above the chat when pinned. *)
val view : App.Model.t -> inject:(App.Action.t -> unit Effect.t) -> Node.t
