open! Core
open! Import

(** OpenID Connect ID-token verification (RS256 against a JWKS document). *)

module Claims : sig
  type t =
    { sub : string
    ; email : string option
    }
  [@@deriving sexp, equal]
end

(** Default clock-skew leeway in seconds (5s). *)
val default_leeway_s : int

(** Verifies a compact JWS ID token against [jwks]:
    - header [alg = "RS256"] and non-empty [kid] matching an RSA signing key in
      [jwks]
    - RSA PKCS#1 v1.5 SHA-256 signature over [header.payload]
    - [iss] matches [issuer]
    - [aud] matches [audience] (string or string array, checking [azp] when
      multiple audiences are present)
    - [exp] is not expired beyond [leeway_s] of [now_s]
    - [iat] is present and not in the future beyond [leeway_s] of [now_s]
    - [nbf], if present, is satisfied within [leeway_s] of [now_s]
    - [nonce] matches [nonce]
    - [sub] is a non-empty string *)
val verify
  :  jwks:Json.t
  -> issuer:string
  -> audience:string
  -> nonce:string
  -> ?now_s:int
  -> ?leeway_s:int
  -> string
  -> Claims.t Or_error.t

module For_testing : sig
  type test_key

  val key_of_primes : p_hex:string -> q_hex:string -> test_key
  val sign_rs256 : key:test_key -> kid:string -> ?alg:string -> Json.t -> string

  val jwk_of_key
    :  kid:string
    -> ?use:string
    -> ?alg:string
    -> test_key
    -> Json.t

  val jwks_of_keys : Json.t list -> Json.t
end
