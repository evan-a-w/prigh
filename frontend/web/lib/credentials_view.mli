open! Import

val view : App.Model.t -> inject:(App.Action.t -> unit Effect.t) -> Node.t
