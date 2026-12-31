open! Core
open! Import

val defaults : App.Model.t -> inject:(App.Action.t -> unit Effect.t) -> Node.t

val limits
  :  App.Model.t
  -> inject:(App.Action.t -> unit Effect.t)
  -> resume:Node.t
  -> Node.t
