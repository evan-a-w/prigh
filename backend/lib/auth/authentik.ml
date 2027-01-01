open! Core
open! Import

let callback_path = "/auth/authentik/callback"

module Config = struct
  type t =
    { issuer : string
    ; provider : string
    ; origin : string
    ; client_id : string
    ; secret : string
    }

  let issuer t = t.issuer
  let client_id t = t.client_id

  (* Keep the exact registered issuer, including its trailing slash. Restrict
     authorities to HTTPS DNS names that Http_client can authenticate. *)
  let split_url url =
    let invalid () = failwith "invalid Authentik URL" in
    let rest = String.chop_prefix_exn url ~prefix:"https://" in
    let authority, path = Option.value_exn (String.lsplit2 rest ~on:'/') in
    let host =
      match String.lsplit2 authority ~on:':' with
      | None -> authority
      | Some (host, port) ->
        if
          (not (String.for_all port ~f:Char.is_digit))
          || not (Int.between (Int.of_string port) ~low:1 ~high:65535)
        then invalid ();
        host
    in
    if
      (not
         (String.for_all host ~f:(function
            | '.' | '-' -> true
            | c -> Char.is_alphanum c)))
      || Result.is_error
           (Result.bind (Domain_name.of_string host) ~f:Domain_name.host)
      || Result.is_ok (Ipaddr.of_string host)
    then invalid ();
    "https://" ^ authority, "/" ^ path
  ;;

  let load ~getenv ~read =
    let get key = getenv ("PRIGH_AUTHENTIK_" ^ key) in
    match
      ( get "ISSUER"
      , get "CLIENT_ID"
      , get "REDIRECT_URI"
      , get "CLIENT_SECRET"
      , get "CLIENT_SECRET_FILE" )
    with
    | None, None, None, None, None -> Ok None
    | Some issuer, Some client_id, Some redirect, secret, file ->
      (match
         Or_error.try_with (fun () ->
           let provider, path = split_url issuer in
           let origin, callback = split_url redirect in
           let slug = String.chop_prefix_exn path ~prefix:"/application/o/" in
           let slug = String.chop_suffix_exn slug ~suffix:"/" in
           let secret =
             match secret, file with
             | Some s, None -> s
             | None, Some file -> String.strip (read file)
             | _ -> failwith "choose one client secret source"
           in
           if
             String.is_empty slug
             || (not
                   (String.for_all slug ~f:(function
                      | '-' | '_' -> true
                      | c -> Char.is_alphanum c)))
             || (not (String.equal callback callback_path))
             || String.is_empty (String.strip client_id)
             || String.is_empty (String.strip secret)
           then failwith "invalid configuration";
           { issuer; provider; origin; client_id; secret })
       with
       | Ok config -> Ok (Some config)
       | Error _ ->
         Or_error.error_string
           "Check PRIGH_AUTHENTIK_ISSUER (https://HOST/application/o/SLUG/), \
            HTTPS REDIRECT_URI ending in /auth/authentik/callback, CLIENT_ID \
            and exactly one CLIENT_SECRET or readable CLIENT_SECRET_FILE")
    | _ ->
      Or_error.error_string
        "Set PRIGH_AUTHENTIK_ISSUER, CLIENT_ID, REDIRECT_URI and CLIENT_SECRET \
         or CLIENT_SECRET_FILE together, or unset all of them"
  ;;
end

let config_from_env () =
  let result = Config.load ~getenv:Sys.getenv ~read:In_channel.read_all in
  List.iter
    [ "PRIGH_AUTHENTIK_CLIENT_SECRET"; "PRIGH_AUTHENTIK_CLIENT_SECRET_FILE" ]
    ~f:Core_unix.unsetenv;
  result
;;

module Pending = struct
  type t =
    { state : string
    ; nonce : string
    ; verifier : string
    ; expires : int
    }
end

type t =
  { config : Config.t
  ; pending : Pending.t String.Table.t
  ; now : unit -> int
  ; request : url:string -> body:string option -> Json.t Or_error.t
  }

let issuer t = t.config.issuer
let origin t = t.config.origin
let redirect t = origin t ^ callback_path

let rejected () =
  Or_error.error_string "Authentik sign-in failed. Try signing in again."
;;

let request ~env ~url ~body =
  let buffer = Buffer.create 4096 in
  let on_chunk chunk =
    if Buffer.length buffer + String.length chunk > 1024 * 1024
    then failwith "Authentik response too large";
    Buffer.add_string buffer chunk
  in
  let timeout = Time_ns.Span.of_sec 15. in
  let headers = [ "Accept", "application/json" ] in
  match
    match body with
    | None -> Http_client.get_stream ~env ~url ~headers ~timeout ~on_chunk ()
    | Some body ->
      let headers =
        ("Content-Type", "application/x-www-form-urlencoded") :: headers
      in
      Http_client.post_stream ~env ~url ~headers ~body ~timeout ~on_chunk ()
  with
  | Ok { status = 200; _ } -> Json.parse (Buffer.contents buffer)
  | _ -> rejected ()
;;

let make ~request ~now config =
  { config; request; now; pending = String.Table.create () }
;;

let create ~env =
  make ~request:(request ~env) ~now:(fun () -> Credential.now_ms () / 1000)
;;

let encode fields =
  Uri.encoded_of_query
    (List.map fields ~f:(fun (name, value) -> name, [ value ]))
;;

let start t =
  let now = t.now () in
  Hashtbl.filter_inplace t.pending ~f:(fun p -> p.expires > now);
  if Hashtbl.length t.pending >= 1024 then failwith "Too many pending sign-ins";
  let cookie = Pkce.random_hex 32 in
  let state = Pkce.random_hex 32 in
  let nonce = Pkce.random_hex 32 in
  let { Pkce.Pair.verifier; challenge } = Pkce.generate () in
  Hashtbl.set
    t.pending
    ~key:cookie
    ~data:{ state; nonce; verifier; expires = now + 300 };
  let params =
    encode
      [ "client_id", t.config.client_id
      ; "response_type", "code"
      ; "redirect_uri", redirect t
      ; "scope", "openid email"
      ; "state", state
      ; "nonce", nonce
      ; "code_challenge", challenge
      ; "code_challenge_method", "S256"
      ]
  in
  t.config.provider ^ "/application/o/authorize/?" ^ params, cookie
;;

let exchange t (pending : Pending.t) code =
  let open Or_error.Let_syntax in
  let body =
    encode
      [ "grant_type", "authorization_code"
      ; "client_id", t.config.client_id
      ; "client_secret", t.config.secret
      ; "code", code
      ; "redirect_uri", redirect t
      ; "code_verifier", pending.verifier
      ]
  in
  let%bind response =
    t.request
      ~url:(t.config.provider ^ "/application/o/token/")
      ~body:(Some body)
  in
  match Json.member "id_token" response, Json.member "error" response with
  | Some (`String token), None ->
    let%bind jwks = t.request ~url:(issuer t ^ "jwks/") ~body:None in
    Oidc_jwt.verify
      ~jwks
      ~issuer:(issuer t)
      ~audience:t.config.client_id
      ~nonce:pending.nonce
      ~now_s:(t.now ())
      token
  | _ -> rejected ()
;;

let callback t ~cookie ~query =
  let values key =
    List.filter_map query ~f:(fun (k, v) ->
      Option.some_if (String.equal k key) v)
  in
  match
    ( Hashtbl.find_and_remove t.pending cookie
    , values "state"
    , values "code"
    , values "error"
    , values "iss" )
  with
  | Some pending, [ state ], [ code ], [], issuers
    when pending.expires > t.now ()
         && String.equal pending.state state
         && (not (String.is_empty code))
         && (List.is_empty issuers
             || List.equal String.equal issuers [ issuer t ]) ->
    (match exchange t pending code with
     | Ok claims -> Ok claims
     | Error _ -> rejected ()
     | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
     | exception _ -> rejected ())
  | _ -> rejected ()
;;

module For_testing = struct
  let config = Config.load
  let create = make
end
