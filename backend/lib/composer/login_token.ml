open! Core
open! Import

type t =
  { resolved : Provider_auth.Resolved.t [@sexp.opaque]
  ; renew_within_ms : int
  ; mutable refused : bool
  }
[@@deriving sexp_of]

let create resolved ~renew_within_ms =
  { resolved; renew_within_ms; refused = false }
;;

let resolved t = t.resolved
let token t = t.resolved.token

let expires_within t ~now_ms ~ms =
  match t.resolved.expires_ms with
  | Some expires_ms -> now_ms + ms >= expires_ms
  | None -> false
;;

let expires_soon t ~now_ms = expires_within t ~now_ms ~ms:t.renew_within_ms
let expired t ~now_ms = expires_within t ~now_ms ~ms:0
let refuse t = t.refused <- true
let refused t = t.refused
