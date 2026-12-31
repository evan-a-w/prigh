open! Core
open! Import

(** Only actionable connection problems, grouped by lab. *)
val connections
  :  inject:(App.Action.t -> unit Vdom.Effect.t)
  -> Lab.t
  -> Vdom.Node.t list

(** Labs, including authentication, sharing and usage. *)
val groups
  :  App.Model.t
  -> inject:(App.Action.t -> unit Vdom.Effect.t)
  -> Vdom.Node.t list
