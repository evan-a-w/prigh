open! Core
open! Import

(** Create once per [serve -web] listener. Only exposes browser login methods
    with namespaced access. Legacy token logins still use [hello]. *)
val create
  :  env:Env.t
  -> config:Authentik.Config.t option
  -> access:User_access.t option
  -> Web_server.Request.t
  -> Web_server.on_http option

module For_testing : sig
  val handler
    :  authentik:Authentik.t option
    -> access:User_access.t option
    -> now:(unit -> int)
    -> Web_server.Request.t
    -> body:(int -> string)
    -> Static_site.Response.t
end
