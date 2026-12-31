open! Core
open! Import

val custom_icon : unit -> Node.t

val view
  :  ?embedded:bool
  -> App.Model.t
  -> Preset_editor.t
  -> inject:(App.Action.t -> unit Effect.t)
  -> access_label:(Session_mode.t -> string)
  -> Node.t
