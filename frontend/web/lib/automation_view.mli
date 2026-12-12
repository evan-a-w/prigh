open! Core
open! Import

val entries : App.Model.t -> Automation.t list option

val row
  :  App.Model.t
  -> inject:(App.Action.t -> unit Effect.t)
  -> cls:string
  -> Node.t

val view
  :  App.Model.t
  -> Automation_form.t
  -> inject:(App.Action.t -> unit Effect.t)
  -> Node.t
