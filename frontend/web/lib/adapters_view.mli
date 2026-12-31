open! Core
open! Import

(** Engine diagnostics: when the agent CLIs were checked, with Refresh; then
    a card per tool host, a row per adapter (version, logged in or not) and,
    for one that cannot run, what to do there, its command copyable. *)
val groups
  :  App.Model.t
  -> inject:(App.Action.t -> unit Vdom.Effect.t)
  -> Vdom.Node.t list

val login_choice
  :  inject:(App.Action.t -> unit Vdom.Effect.t)
  -> Adapter_login.t
  -> Vdom.Node.t

val state : now:Time_ns.t option -> Adapter_status.t -> string * string

(** The command a problem says to run (between backquotes), if any. *)
val command_in : string -> string option
