open! Core
open! Import

module Claims = struct
  type t =
    { sub : string
    ; email : string option
    }
  [@@deriving sexp, equal]
end

let default_leeway_s = 5

let base64url_decode s =
  match Base64.decode ~pad:false ~alphabet:Base64.uri_safe_alphabet s with
  | Ok decoded -> Ok decoded
  | Error (`Msg msg) -> Or_error.errorf "invalid base64url encoding: %s" msg
;;

let base64url_encode s =
  Base64.encode_string ~pad:false ~alphabet:Base64.uri_safe_alphabet s
;;

let string_member name json =
  match Json.member name json with
  | Some (`String s) -> Some s
  | _ -> None
;;

let nonempty_string_member name json =
  match string_member name json with
  | Some s when not (String.is_empty s) -> Some s
  | _ -> None
;;

let int_member name json =
  match Json.member name json with
  | Some (`Number s) ->
    (match Int.of_string_opt s with
     | Some i -> Some i
     | None ->
       (match Float.of_string_opt s with
        | Some f when Float.is_finite f && Float.equal (Float.round_down f) f ->
          Float.iround_nearest f
        | _ -> None))
  | _ -> None
;;

let rsa_pub_of_jwk jwk =
  let open Or_error.Let_syntax in
  let%bind n_b64 =
    match nonempty_string_member "n" jwk with
    | Some s -> Ok s
    | None -> Or_error.error_string "JWK missing RSA modulus \"n\""
  in
  let%bind e_b64 =
    match nonempty_string_member "e" jwk with
    | Some s -> Ok s
    | None -> Or_error.error_string "JWK missing RSA exponent \"e\""
  in
  let%bind n_bytes = base64url_decode n_b64 in
  let%bind e_bytes = base64url_decode e_b64 in
  let n = Mirage_crypto_pk.Z_extra.of_octets_be n_bytes in
  let e = Mirage_crypto_pk.Z_extra.of_octets_be e_bytes in
  match Mirage_crypto_pk.Rsa.pub ~e ~n with
  | Ok pub -> Ok pub
  | Error (`Msg msg) -> Or_error.errorf "invalid RSA JWK: %s" msg
;;

let find_rsa_key ~jwks ~kid =
  match Json.member "keys" jwks with
  | Some (`Array keys) ->
    let matching =
      List.find keys ~f:(fun k ->
        Option.equal String.equal (string_member "kid" k) (Some kid)
        && Option.equal String.equal (string_member "kty" k) (Some "RSA")
        && (match Json.member "use" k with
            | None | Some (`String "sig") -> true
            | Some _ -> false)
        &&
        match Json.member "alg" k with
        | None | Some (`String "RS256") -> true
        | Some _ -> false)
    in
    (match matching with
     | Some jwk -> rsa_pub_of_jwk jwk
     | None ->
       Or_error.errorf "JWKS has no matching RS256 signing key for kid %S" kid)
  | _ -> Or_error.error_string "JWKS document missing \"keys\" array"
;;

let verify_optional_azp ~audience payload =
  match Json.member "azp" payload with
  | None -> Ok ()
  | Some (`String azp) when String.equal azp audience -> Ok ()
  | Some _ ->
    Or_error.errorf "ID token authorized party (azp) does not match %S" audience
;;

let verify_aud ~audience payload =
  match Json.member "aud" payload with
  | Some (`String aud) ->
    if String.equal aud audience
    then verify_optional_azp ~audience payload
    else
      Or_error.errorf
        "ID token audience mismatch (expected %S, got %S)"
        audience
        aud
  | Some (`Array items) ->
    let open Or_error.Let_syntax in
    let%bind auds =
      Or_error.all
        (List.map items ~f:(function
           | `String s -> Ok s
           | _ -> Or_error.error_string "ID token \"aud\" must contain strings"))
    in
    if not (List.mem auds audience ~equal:String.equal)
    then Or_error.errorf "ID token audience list does not contain %S" audience
    else if List.length auds > 1
    then (
      match string_member "azp" payload with
      | Some azp when String.equal azp audience -> Ok ()
      | Some azp ->
        Or_error.errorf
          "ID token authorized party (azp) mismatch (expected %S, got %S)"
          audience
          azp
      | None ->
        Or_error.error_string
          "ID token with multiple audiences is missing \"azp\"")
    else verify_optional_azp ~audience payload
  | _ -> Or_error.error_string "ID token missing valid \"aud\" claim"
;;

let verify
      ~jwks
      ~issuer
      ~audience
      ~nonce
      ?(now_s = Credential.now_ms () / 1000)
      ?(leeway_s = default_leeway_s)
      token
  =
  let open Or_error.Let_syntax in
  let%bind header_b64, payload_b64, sig_b64 =
    match String.split token ~on:'.' with
    | [ h; p; s ]
      when (not (String.is_empty h))
           && (not (String.is_empty p))
           && not (String.is_empty s) -> Ok (h, p, s)
    | _ -> Or_error.error_string "ID token is not a compact 3-part JWS"
  in
  let%bind header_raw = base64url_decode header_b64 in
  let%bind payload_raw = base64url_decode payload_b64 in
  let%bind signature = base64url_decode sig_b64 in
  let%bind header =
    Json.parse header_raw
    |> Result.map_error ~f:(Error.tag ~tag:"ID token header is not valid JSON")
  in
  let%bind () =
    match string_member "alg" header with
    | Some "RS256" -> Ok ()
    | Some alg ->
      Or_error.errorf "ID token algorithm %S is not supported (need RS256)" alg
    | None -> Or_error.error_string "ID token header missing \"alg\""
  in
  let%bind kid =
    match nonempty_string_member "kid" header with
    | Some kid -> Ok kid
    | None -> Or_error.error_string "ID token header missing \"kid\""
  in
  let%bind key = find_rsa_key ~jwks ~kid in
  let signing_input = header_b64 ^ "." ^ payload_b64 in
  let%bind () =
    match
      Mirage_crypto_pk.Rsa.PKCS1.verify
        ~hashp:(function
          | `SHA256 -> true
          | _ -> false)
        ~key
        ~signature
        (`Message signing_input)
    with
    | true -> Ok ()
    | false -> Or_error.error_string "ID token signature verification failed"
    | exception Mirage_crypto_pk.Rsa.Insufficient_key ->
      Or_error.error_string "ID token signing key is too small for RS256"
  in
  let%bind payload =
    Json.parse payload_raw
    |> Result.map_error ~f:(Error.tag ~tag:"ID token payload is not valid JSON")
  in
  let%bind () =
    match string_member "iss" payload with
    | Some iss when String.equal iss issuer -> Ok ()
    | Some iss ->
      Or_error.errorf
        "ID token issuer mismatch (expected %S, got %S)"
        issuer
        iss
    | None -> Or_error.error_string "ID token missing \"iss\" claim"
  in
  let%bind () = verify_aud ~audience payload in
  let%bind () =
    match int_member "exp" payload with
    | None -> Or_error.error_string "ID token missing numeric \"exp\" claim"
    | Some exp when now_s > exp + leeway_s ->
      Or_error.errorf "ID token is expired (exp=%d, now=%d)" exp now_s
    | Some _ -> Ok ()
  in
  let%bind () =
    match int_member "iat" payload with
    | None -> Or_error.error_string "ID token missing numeric \"iat\" claim"
    | Some iat when iat > now_s + leeway_s ->
      Or_error.errorf
        "ID token issued-at time is in the future (iat=%d, now=%d)"
        iat
        now_s
    | Some _ -> Ok ()
  in
  let%bind () =
    match Json.member "nbf" payload with
    | None -> Ok ()
    | Some _ ->
      (match int_member "nbf" payload with
       | None -> Or_error.error_string "ID token has non-numeric \"nbf\" claim"
       | Some nbf when now_s + leeway_s < nbf ->
         Or_error.errorf "ID token is not valid yet (nbf=%d, now=%d)" nbf now_s
       | Some _ -> Ok ())
  in
  let%bind () =
    match string_member "nonce" payload with
    | Some n when String.equal n nonce -> Ok ()
    | Some _ -> Or_error.error_string "ID token nonce mismatch"
    | None -> Or_error.error_string "ID token missing \"nonce\" claim"
  in
  let%map sub =
    match nonempty_string_member "sub" payload with
    | Some sub -> Ok sub
    | None -> Or_error.error_string "ID token missing non-empty \"sub\" claim"
  in
  let email = nonempty_string_member "email" payload in
  { Claims.sub; email }
;;

module For_testing = struct
  type test_key = Mirage_crypto_pk.Rsa.priv

  let key_of_primes ~p_hex ~q_hex =
    let p = Mirage_crypto_pk.Z_extra.of_octets_be (Ohex.decode p_hex) in
    let q = Mirage_crypto_pk.Z_extra.of_octets_be (Ohex.decode q_hex) in
    let e = Z.of_int 65537 in
    match Mirage_crypto_pk.Rsa.priv_of_primes ~e ~p ~q with
    | Ok priv -> priv
    | Error (`Msg msg) -> failwith ("invalid test RSA primes: " ^ msg)
  ;;

  let sign_rs256 ~key ~kid ?(alg = "RS256") payload =
    let header =
      `Object [ "alg", `String alg; "typ", `String "JWT"; "kid", `String kid ]
    in
    let header_b64 = base64url_encode (Json.to_string header) in
    let payload_b64 = base64url_encode (Json.to_string payload) in
    let signing_input = header_b64 ^ "." ^ payload_b64 in
    let sig_bytes =
      Mirage_crypto_pk.Rsa.PKCS1.sign
        ~mask:`No
        ~hash:`SHA256
        ~key
        (`Message signing_input)
    in
    signing_input ^ "." ^ base64url_encode sig_bytes
  ;;

  let jwk_of_key ~kid ?(use = "sig") ?(alg = "RS256") key =
    let pub = Mirage_crypto_pk.Rsa.pub_of_priv key in
    `Object
      [ "kty", `String "RSA"
      ; "kid", `String kid
      ; "use", `String use
      ; "alg", `String alg
      ; ( "n"
        , `String
            (base64url_encode (Mirage_crypto_pk.Z_extra.to_octets_be pub.n)) )
      ; ( "e"
        , `String
            (base64url_encode (Mirage_crypto_pk.Z_extra.to_octets_be pub.e)) )
      ]
  ;;

  let jwks_of_keys keys = `Object [ "keys", `Array keys ]
end
