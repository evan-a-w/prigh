open! Core
open! Import

type t =
  { resolved : Provider_auth.Resolved.t [@sexp.opaque]
  ; renew_within_ms : int
  }
[@@deriving sexp_of]

let create resolved ~renew_within_ms = { resolved; renew_within_ms }
let resolved t = t.resolved
let token t = t.resolved.token

let expires_soon t ~now_ms =
  match t.resolved.expires_ms with
  | Some expires_ms -> now_ms + t.renew_within_ms >= expires_ms
  | None -> false
;;
