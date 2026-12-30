open! Core
open! Import

type t =
  { name : string
  ; providers : Auth_status.t list
  ; hosts : Adapter_status.t list
  ; choices : Adapter_login.t list
  ; limits : Subscription_usage.Provider_usage.t list
  }

(** Group connections for display, retaining every account and tool host. *)
val groups
  :  ?limits:Subscription_usage.Provider_usage.t list
  -> Adapters_page.t
  -> Auth_status.t list
  -> t list

val subscription : string -> Subscription_usage.Status.t -> string
val connected : t -> bool
val connection : Auth_status.t -> string
