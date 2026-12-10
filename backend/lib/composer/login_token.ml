open! Core
open! Import

module Loss = struct
  type t =
    | Lost
    | Refused
  [@@deriving sexp_of, equal]
end

type t =
  { resolved : Provider_auth.Resolved.t [@sexp.opaque]
  ; renew_within_ms : int
  ; mutable loss : Loss.t option
  }
[@@deriving sexp_of]

let create resolved ~renew_within_ms =
  { resolved; renew_within_ms; loss = None }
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
let refuse t = t.loss <- Some Refused

let lose t =
  match t.loss with
  | Some Refused -> ()
  | Some Lost | None -> t.loss <- Some Lost
;;

let loss t = t.loss
