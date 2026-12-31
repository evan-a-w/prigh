open! Core
open! Import

(** A login's usage, as Settings → Labs and the status line's
    card show it: its subscription's limit windows (bar, share used, when
    each resets) when the provider reports them, what ran on it today and
    over 7 and 30 days (an API key's cost too), and for a login the user
    shares, each user's part ([account_usage]). *)

(** A generic subscription label is replaced by the lab and reported tier. *)
val named_by_lab : lab:string -> Prigh_ui.Provider_logins.Login.t -> bool

(** A login's row, as Settings → Labs lists them under its provider's name: its label ("Team (from dave)",
    "Claude Pro/Max" for "Anthropic (Claude Pro/Max)"), what it is and its
    plan, Share… (Hide or Show for one shared with the user) and Manage,
    and under them its usage. *)
val row
  :  App.Model.t
  -> inject:(App.Action.t -> unit Vdom.Effect.t)
  -> lab:string
  -> Prigh_ui.Provider_logins.Login.t
  -> Vdom.Node.t

(** The context card's lines on the session's login (the pinned one, else
    its provider's default); none without a stored login. *)
val card_lines
  :  App.Model.t
  -> State.t
  -> line:(?cls:string -> string -> string -> Vdom.Node.t)
  -> Vdom.Node.t list
