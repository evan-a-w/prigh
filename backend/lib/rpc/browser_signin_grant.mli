open! Core

(** A browser sign-in ({!Browser_signin}) returns the proxy cookie (empty
    without a proxy) and prigh credentials. Namespaced tool hosts receive
    a separate host credential. Printed without the secrets. *)
type t =
  { proxy_cookie : string
  ; token : string option
  ; user : string option
  }
[@@deriving sexp_of]
