open! Core
open! Prigh
open Eio.Std
module Server = Fake_http_server
module Json = Jsonaf

let run f = Eio_main.run @@ fun env -> Switch.run @@ fun sw -> f ~env ~sw
let port_re = Re.compile (Re.Perl.re {|(localhost|127\.0\.0\.1):\d+|})
let verifier_re = Re.compile (Re.Perl.re {|code_verifier=[A-Za-z0-9_-]+|})

let mask s =
  Re.replace_string port_re ~by:"<host>:<port>" s
  |> Re.replace_string verifier_re ~by:"code_verifier=<verifier>"
;;

let print_masked s = print_endline (mask s)
let print_s_masked sexp = print_masked (Sexp.to_string_hum sexp)

let%expect_test "pkce: S256 challenge matches the RFC 7636 appendix vector" =
  print_endline
    (Pkce.challenge_of_verifier "dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk");
  [%expect {| E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM |}];
  let pair = Pkce.generate () in
  printf
    "verifier=%d chars, challenge=%d chars, consistent=%b, urlsafe=%b\n"
    (String.length pair.verifier)
    (String.length pair.challenge)
    (String.equal pair.challenge (Pkce.challenge_of_verifier pair.verifier))
    (String.for_all (pair.verifier ^ pair.challenge) ~f:(fun c ->
       Char.is_alphanum c || Char.equal c '-' || Char.equal c '_'));
  printf
    "hex=%s\n"
    (String.map (Pkce.random_hex 16) ~f:(fun c ->
       if Char.is_hex_digit c then 'x' else '?'));
  [%expect
    {|
    verifier=43 chars, challenge=43 chars, consistent=true, urlsafe=true
    hex=xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx
    |}]
;;

let%expect_test "authorization input: url, code#state, query, bare code" =
  List.iter
    [ "https://localhost:1455/auth/callback?code=abc&state=xyz"
    ; "  \
       http://127.0.0.1:1455/auth/callback?state=s1&code=c1&client_id=oaiapp_1  "
    ; "code123#state456"
    ; "code=c2&state=s2&client_id=oaiapp_2"
    ; "plaincode"
    ; ""
    ]
    ~f:(fun input ->
      print_s
        [%sexp
          (Oauth_common.Authorization_input.parse input
           : Oauth_common.Authorization_input.t)]);
  [%expect
    {|
    ((code (abc)) (state (xyz)))
    ((code (c1)) (state (s1)) (client_id oaiapp_1))
    ((code (code123)) (state (state456)))
    ((code (c2)) (state (s2)) (client_id oaiapp_2))
    ((code (plaincode)) (state ()))
    ((code ()) (state ()))
    |}]
;;

let%expect_test "callback server: request classification" =
  let classify =
    Oauth_callback_server.For_testing.classify
      ~path:"/callback"
      ~expected_state:"good"
  in
  List.iter
    [ "/callback?code=c&state=good"
    ; "/callback?code=c&state=good&client_id=oaiapp_42"
    ; "/callback?code=c&state=bad"
    ; "/callback?state=good"
    ; "/callback?error=access_denied"
    ; "/elsewhere?code=c&state=good"
    ]
    ~f:(fun target ->
      match classify target with
      | Success r ->
        print_s [%sexp "success", (r : Oauth_callback_server.Result_.t)]
      | Failure { status; message } ->
        print_s [%sexp "failure", (status : int), (message : string)]);
  [%expect
    {|
    (success ((code c) (state good)))
    (success ((code c) (state good) (client_id oaiapp_42)))
    (failure 400 "State mismatch.")
    (failure 400 "Missing code or state parameter.")
    (failure 400 "Authentication did not complete. Error: access_denied")
    (failure 404 "Callback route not found.")
    |}]
;;

let fixed_pkce =
  { Pkce.Pair.verifier = "VERIFIER-abc_123"; challenge = "CHALLENGE-xyz" }
;;

let%expect_test "anthropic: authorize url and token parsing" =
  let url =
    Oauth_anthropic.For_testing.authorize_url
      Oauth_anthropic.Config.default
      fixed_pkce
  in
  let uri = Uri.of_string url in
  printf
    "%s://%s%s\n"
    (Option.value_exn (Uri.scheme uri))
    (Option.value_exn (Uri.host uri))
    (Uri.path uri);
  List.iter (Uri.query uri) ~f:(fun (k, v) ->
    printf "  %s = %s\n" k (String.concat ~sep:"," v));
  [%expect
    {|
    https://claude.ai/oauth/authorize
      code = true
      client_id = 9d1c250a-e61b-44d9-88ed-5944d1962f5e
      response_type = code
      redirect_uri = http://localhost:53692/callback
      scope = org:create_api_key user:profile user:inference user:sessions:claude_code user:mcp_servers user:file_upload
      code_challenge = CHALLENGE-xyz
      code_challenge_method = S256
      state = VERIFIER-abc_123
    |}];
  print_s
    [%sexp
      (Oauth_anthropic.For_testing.credential_of_body
         ~now_ms:1_000_000
         {|{"access_token":"sk-ant-oat01-x","refresh_token":"sk-ant-ort01-y","expires_in":3600}|}
       : Credential.Oauth.t Or_error.t)];
  print_s
    [%sexp
      (Oauth_anthropic.For_testing.credential_of_body
         ~now_ms:0
         {|{"access_token":"a"}|}
       : Credential.Oauth.t Or_error.t)];
  [%expect
    {|
    (Ok
     ((access sk-ant-oat01-x) (refresh sk-ant-ort01-y) (expires_ms 4300000)
      (account_id ())))
    (Error "token response: missing \"refresh_token\"")
    |}]
;;

let jwt_with claims =
  let b64 s = Pkce.base64url s in
  b64 {|{"alg":"none"}|} ^ "." ^ b64 claims ^ "." ^ b64 "sig"
;;

let rsa_key_1 =
  Oidc_jwt.For_testing.key_of_primes
    ~p_hex:
      "e7a47c46748f800dfd167e819669e9fbe63a2dd62217ce9f3881ec3b617c703f1ad871d193071623385cb0cdaaf6661eac59c9a5b51b462efcf4d7b234145e2d"
    ~q_hex:
      "c6e0a509e306db565a610a4e505483354224468b7d264f0b2bbb07e964ece9e262bce0a3a2e97c849be650cd10a2376f0d17808a53f72480e98820a24ce0161f"
;;

let rsa_key_2 =
  Oidc_jwt.For_testing.key_of_primes
    ~p_hex:
      "d5e2d97e07dea703f05a1fd41507dddf4419bf8d8f07a92b3aa59137acef2295d72643ab75e5e976f187e7aaaab9a7653e36d0f230732c426f73228b654316e3"
    ~q_hex:
      "c21c9c7c3068bf75532ee109da423f36c0a5da9cbcaedda0142c7aafa617a748c6237bd311306be0859ec9bb326179fc8cd9b1052d23c2ec66bca85360cfa6dd"
;;

let test_jwks =
  Oidc_jwt.For_testing.jwks_of_keys
    [ Oidc_jwt.For_testing.jwk_of_key ~kid:"k1" rsa_key_1 ]
;;

let id_token_payload
      ?(iss = "https://auth.openai.com")
      ?(aud = `String "oaiapp_123")
      ?(sub = "user-sub-1")
      ?(email = Some "lloyd@example.com")
      ?(nonce = "NONCE-1")
      ?(iat = 1_700_000_000)
      ?(exp = 1_700_003_600)
      ?azp
      ()
  =
  `Object
    (List.concat
       [ [ "iss", `String iss
         ; "aud", aud
         ; "sub", `String sub
         ; "nonce", `String nonce
         ; "iat", `Number (Int.to_string iat)
         ; "exp", `Number (Int.to_string exp)
         ]
       ; Option.value_map email ~default:[] ~f:(fun e -> [ "email", `String e ])
       ; Option.value_map azp ~default:[] ~f:(fun a -> [ "azp", `String a ])
       ])
;;

let%expect_test "oidc_jwt: RS256 signature and claims verification" =
  let verify ?(now_s = 1_700_000_100) tok =
    print_s
      [%sexp
        (Oidc_jwt.verify
           ~jwks:test_jwks
           ~issuer:"https://auth.openai.com"
           ~audience:"oaiapp_123"
           ~nonce:"NONCE-1"
           ~now_s
           tok
         : Oidc_jwt.Claims.t Or_error.t)]
  in
  let sign ?(key = rsa_key_1) ?(kid = "k1") ?alg payload =
    Oidc_jwt.For_testing.sign_rs256 ~key ~kid ?alg payload
  in
  (* Valid token *)
  verify (sign (id_token_payload ()));
  (* Multi-audience with matching azp *)
  verify
    (sign
       (id_token_payload
          ~aud:(`Array [ `String "oaiapp_123"; `String "other" ])
          ~azp:"oaiapp_123"
          ()));
  (* Within 5s exp leeway vs expired beyond 5s leeway *)
  verify ~now_s:1_700_003_605 (sign (id_token_payload ()));
  verify ~now_s:1_700_003_606 (sign (id_token_payload ()));
  (* Future iat beyond 5s leeway *)
  verify ~now_s:1_699_999_994 (sign (id_token_payload ()));
  (* Wrong key signature *)
  verify (sign ~key:rsa_key_2 (id_token_payload ()));
  (* Unknown kid *)
  verify (sign ~kid:"unknown" (id_token_payload ()));
  (* Disallowed alg *)
  verify (sign ~alg:"HS256" (id_token_payload ()));
  (* Wrong iss, aud, nonce, empty sub *)
  verify (sign (id_token_payload ~iss:"https://evil.example" ()));
  verify (sign (id_token_payload ~aud:(`String "oaiapp_other") ()));
  verify (sign (id_token_payload ~nonce:"WRONG" ()));
  verify (sign (id_token_payload ~sub:"" ()));
  [%expect
    {|
    (Ok ((sub user-sub-1) (email (lloyd@example.com))))
    (Ok ((sub user-sub-1) (email (lloyd@example.com))))
    (Ok ((sub user-sub-1) (email (lloyd@example.com))))
    (Error "ID token is expired (exp=1700003600, now=1700003606)")
    (Error
     "ID token issued-at time is in the future (iat=1700000000, now=1699999994)")
    (Error "ID token signature verification failed")
    (Error "JWKS has no matching RS256 signing key for kid \"unknown\"")
    (Error "ID token algorithm \"HS256\" is not supported (need RS256)")
    (Error
     "ID token issuer mismatch (expected \"https://auth.openai.com\", got \"https://evil.example\")")
    (Error
     "ID token audience mismatch (expected \"oaiapp_123\", got \"oaiapp_other\")")
    (Error "ID token nonce mismatch")
    (Error "ID token missing non-empty \"sub\" claim")
    |}]
;;

let%expect_test "openai codex: SIWC authorize urls, legacy jwt, token parsing" =
  let show_url url =
    let uri = Uri.of_string url in
    printf
      "%s://%s%s\n"
      (Option.value_exn (Uri.scheme uri))
      (Option.value_exn (Uri.host uri))
      (Uri.path uri);
    List.iter (Uri.query uri) ~f:(fun (k, v) ->
      printf "  %s = %s\n" k (String.concat ~sep:"," v))
  in
  print_endline
    (Oauth_openai_codex.Config.redirect_uri
       { Oauth_openai_codex.Config.default with callback_host = "0.0.0.0" });
  show_url
    (Oauth_openai_codex.For_testing.authorize_url
       Oauth_openai_codex.Config.default
       fixed_pkce
       ~host_id:"urn:uuid:11111111-2222-4333-8444-555555555555"
       ~state:"STATE1"
       ~nonce:"NONCE1"
       ~redirect_uri:"http://127.0.0.1:1455/auth/callback"
       ());
  print_endline "--- reauth ---";
  show_url
    (Oauth_openai_codex.For_testing.authorize_url
       Oauth_openai_codex.Config.default
       fixed_pkce
       ~reauth:
         { client_id = "oaiapp_saved"
         ; id_token = Some "id-tok-prev"
         ; expected_sub = Some "sub-1"
         }
       ~host_id:"urn:uuid:11111111-2222-4333-8444-555555555555"
       ~state:"STATE2"
       ~nonce:"NONCE2"
       ~redirect_uri:"http://127.0.0.1:54321/auth/callback"
       ());
  [%expect
    {|
    http://127.0.0.1:1455/auth/callback
    https://auth.openai.com/api/accounts/authorize
      response_type = code
      client_id = dynamic_agent_client
      agent_name_hint = prigh
      ext_agent_host_id = urn:uuid:11111111-2222-4333-8444-555555555555
      redirect_uri = http://127.0.0.1:1455/auth/callback
      scope = openid profile email offline_access resource.invoke chatgpt.tokens.use.direct
      resource = https://api.openai.com/v1
      state = STATE1
      nonce = NONCE1
      code_challenge = CHALLENGE-xyz
      code_challenge_method = S256
    --- reauth ---
    https://auth.openai.com/api/accounts/authorize
      response_type = code
      client_id = oaiapp_saved
      id_token_hint = id-tok-prev
      ext_agent_host_id = urn:uuid:11111111-2222-4333-8444-555555555555
      redirect_uri = http://127.0.0.1:54321/auth/callback
      scope = openid profile email offline_access resource.invoke chatgpt.tokens.use.direct
      resource = https://api.openai.com/v1
      state = STATE2
      nonce = NONCE2
      code_challenge = CHALLENGE-xyz
      code_challenge_method = S256
    |}];
  let token =
    jwt_with
      {|{"https://api.openai.com/auth":{"chatgpt_account_id":"acct-42"}}|}
  in
  print_s
    [%sexp
      (Oauth_openai_codex.For_testing.account_id_of_token token : string option)];
  print_s
    [%sexp
      (Oauth_openai_codex.For_testing.account_id_of_token
         (jwt_with {|{"sub":"x"}|})
       : string option)];
  print_s
    [%sexp
      (Oauth_openai_codex.For_testing.account_id_of_token "garbage"
       : string option)];
  [%expect
    {|
    (acct-42)
    ()
    ()
    |}];
  let body =
    sprintf {|{"access_token":"%s","refresh_token":"r","expires_in":600}|} token
  in
  print_s
    [%sexp
      (Or_error.map
         (Oauth_openai_codex.For_testing.credential_of_body ~now_ms:0 body)
         ~f:(fun c -> c.refresh, c.expires_ms, c.account_id)
       : (string * int * string option) Or_error.t)];
  print_s
    [%sexp
      (Oauth_openai_codex.For_testing.credential_of_body
         ~now_ms:0
         {|{"access_token":"not-a-jwt","refresh_token":"r","expires_in":600}|}
       : Credential.Oauth.t Or_error.t)];
  [%expect
    {|
    (Ok (r 600000 (acct-42)))
    (Error "failed to extract accountId from token")
    |}]
;;

(* Token endpoint stub that records the request and answers with a fixed
   token. *)
let token_server ~sw ~env ?(access = "sk-ant-oat01-access") () =
  Server.start ~sw ~env ~handler:(fun _ ->
    Server.Reply.simple
      ~headers:[ "Content-Type", "application/json" ]
      200
      (sprintf
         {|{"access_token":"%s","refresh_token":"refresh-1","expires_in":3600}|}
         access))
;;

let show_token_request (r : Server.Request.t) =
  [%sexp
    { request_line = (r.request_line : string)
    ; content_type = (Server.Request.header r "content-type" : string option)
    ; body = (r.body : string)
    }]
;;

let anthropic_config ~token_url ~port =
  { Oauth_anthropic.Config.default with token_url; callback_port = port }
;;

let free_port ~env ~sw =
  let socket =
    Eio.Net.listen
      ~sw
      ~reuse_addr:true
      ~backlog:1
      (Eio.Stdenv.net env)
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let port =
    match Eio.Net.listening_addr socket with
    | `Tcp (_, port) -> port
    | `Unix _ -> assert false
  in
  Eio.Net.close socket;
  port
;;

let show_credential (c : Credential.t Or_error.t) =
  match c with
  | Ok (Oauth o) ->
    print_s
      [%sexp
        "oauth"
      , { access = (o.access : string)
        ; refresh = (o.refresh : string)
        ; expires_in_future = (o.expires_ms > Credential.now_ms () : bool)
        ; account_id = (o.account_id : string option)
        }]
  | other -> print_s_masked [%sexp (other : Credential.t Or_error.t)]
;;

(* Simulates the browser being redirected to the loopback server. *)
let hit_callback ~env ~port ~path ?client_id ~code ~state () =
  let client_param =
    Option.value_map client_id ~default:"" ~f:(sprintf "&client_id=%s")
  in
  ignore
    (Http_client.post
       ~env
       ~url:
         (sprintf
            "http://127.0.0.1:%d%s?code=%s&state=%s%s"
            port
            path
            code
            state
            client_param)
       ~headers:[]
       ~body:""
       ()
     : _ result)
;;

let query_param_of_url url name = Uri.get_query_param (Uri.of_string url) name
let authentik_issuer = "https://id.example.org/application/o/prigh/"

let authentik_config ?(issuer = authentik_issuer) () =
  let settings =
    [ "PRIGH_AUTHENTIK_ISSUER", issuer
    ; "PRIGH_AUTHENTIK_CLIENT_ID", "web"
    ; "PRIGH_AUTHENTIK_CLIENT_SECRET_FILE", "/fixture"
    ; ( "PRIGH_AUTHENTIK_REDIRECT_URI"
      , "https://chat.example.org/auth/authentik/callback" )
    ]
  in
  Authentik.For_testing.config
    ~getenv:(fun key -> List.Assoc.find settings ~equal:String.equal key)
    ~read:(function
      | "/fixture" -> "synthetic&secret\n"
      | _ -> failwith "unexpected file")
;;

let%expect_test "Authentik config is opt-in, HTTPS and per-provider" =
  let absent =
    Authentik.For_testing.config ~getenv:(fun _ -> None) ~read:Fn.id
  in
  printf "disabled=%b\n" (Option.is_none (Or_error.ok_exn absent));
  List.iter
    [ "http://id.example.org/application/o/prigh/"
    ; "https://id.example.org/application/o/prigh/?q=1"
    ; "https://user@id.example.org/application/o/prigh/"
    ; authentik_issuer
    ]
    ~f:(fun issuer ->
      printf "%b\n" (Result.is_ok (authentik_config ~issuer ())));
  [%expect
    {|
    disabled=true
    false
    false
    false
    true
    |}]
;;

let%expect_test
    "Authentik: browser binding, signed code flow and one-use handoff"
  =
  Tool_test_helpers.with_sandbox (fun sandbox ->
    let access =
      User_access.create_persistent
        ~home:sandbox.dir
        ~allow_signup:true
        []
        ~host_tokens:[]
        ~superusers:[]
      |> Or_error.ok_exn
    in
    let config = authentik_config () |> Or_error.ok_exn |> Option.value_exn in
    let time = ref 1_700_000_100 in
    let now () = !time in
    let url = ref "" in
    let param key = query_param_of_url !url key |> Option.value_exn in
    let request ~url ~body =
      match body with
      | None when String.equal url (authentik_issuer ^ "jwks/") -> Ok test_jwks
      | Some body
        when String.equal url "https://id.example.org/application/o/token/" ->
        let form key =
          query_param_of_url ("https://fixture/?" ^ body) key
          |> Option.value_exn
        in
        printf
          "pkce=%b secret=%b code=%b\n"
          (String.equal
             (Pkce.challenge_of_verifier (form "code_verifier"))
             (param "code_challenge"))
          (String.equal (form "client_secret") "synthetic&secret")
          (String.equal (form "code") "synthetic-code");
        let token =
          Oidc_jwt.For_testing.sign_rs256
            ~key:rsa_key_1
            ~kid:"k1"
            (id_token_payload
               ~iss:authentik_issuer
               ~aud:(`String "web")
               ~nonce:(param "nonce")
               ())
        in
        Ok (`Object [ "id_token", `String token ])
      | _ -> failwith "unexpected endpoint"
    in
    let provider = Authentik.For_testing.create ~request ~now config in
    let handle =
      Account_http.For_testing.handler
        ~access:(Some access)
        ~authentik:(Some provider)
        ~now
    in
    let call
          ?(query = [])
          ?(cookie = "")
          ?(origin = "https://chat.example.org")
          ?(body = "")
          path
      =
      let meth = if String.is_empty body then "GET" else "POST" in
      let headers =
        [ "Content-Type", "application/json"
        ; "Content-Length", Int.to_string (String.length body)
        ; "Host", "chat.example.org"
        ; "Origin", origin
        ; "Cookie", cookie
        ]
      in
      handle
        { Web_server.Request.meth; path; target = path; query; headers }
        ~body:(fun _ -> body)
    in
    let header (response : Static_site.Response.t) key =
      List.Assoc.find_exn response.headers key ~equal:String.equal
    in
    let cookie response =
      String.split (header response "Set-Cookie") ~on:';' |> List.hd_exn
    in
    print_endline (call "/auth/config").body;
    let start = call "/auth/authentik/start" in
    url := header start "Location";
    let query = [ "state", param "state"; "code", "synthetic-code" ] in
    let callback cookie = call ~query ~cookie Authentik.callback_path in
    print_endline (header (callback "") "Location");
    let result = callback (cookie start) in
    print_endline (header result "Location");
    print_endline (header (callback (cookie start)) "Location");
    let finish ?origin () =
      call ?origin ~cookie:(cookie result) ~body:"{}" "/auth/authentik/finish"
    in
    printf
      "cross-origin %d\n"
      (finish ~origin:"https://other.example.org" ()).status;
    let response = finish () in
    let session = Json.parse response.body |> Or_error.ok_exn in
    let field key =
      match Json.member key session with
      | Some (`String s) -> Some s
      | _ -> None
    in
    printf
      "signed in %d accepted=%b replay=%d\n"
      response.status
      (Result.is_ok
         (User_access.authenticate access ?user:(field "user") (field "token")))
      (finish ()).status;
    let rejected parameters =
      let location, cookie = Authentik.start provider in
      let state = query_param_of_url location "state" |> Option.value_exn in
      let query = ("code", "synthetic-code") :: parameters state in
      Result.is_error (Authentik.callback provider ~cookie ~query)
    in
    printf
      "state=%b duplicate=%b issuer=%b expired=%b\n"
      (rejected (fun _ -> [ "state", "wrong" ]))
      (rejected (fun state -> [ "state", state; "state", state ]))
      (rejected (fun state ->
         [ "state", state; "iss", "https://other.example.org/" ]))
      (rejected (fun state ->
         time := !time + 301;
         [ "state", state ]));
    let attempt () =
      call ~body:{|{"email":"a@example.org","password":"bad"}|} "/auth/register"
    in
    for _ = 1 to 5 do
      ignore (attempt () : Static_site.Response.t)
    done;
    printf "limited=%d " (attempt ()).status;
    time := !time + 61;
    printf "later=%d\n" (attempt ()).status);
  [%expect
    {|
    {"password":true,"authentik":true,"signup":true}
    /?authentik=error
    pkce=true secret=true code=true
    /?authentik=finish
    /?authentik=error
    cross-origin 403
    signed in 200 accepted=true replay=401
    state=true duplicate=true issuer=true expired=true
    limited=429 later=401
    |}]
;;

let state_of_auth_url url = Option.value_exn (query_param_of_url url "state")

let%expect_test "anthropic login: browser callback wins the race" =
  run
  @@ fun ~env ~sw ->
  let tokens = token_server ~sw ~env () in
  let port = free_port ~env ~sw in
  let config =
    anthropic_config ~token_url:(Server.url tokens "/v1/oauth/token") ~port
  in
  let interaction =
    { Auth_interaction.prompt =
        (fun p ->
          print_s_masked [%sexp "prompt", (p : Auth_interaction.Prompt.t)];
          (* Never answered: the callback resolves the flow. *)
          Fiber.await_cancel ())
    ; notify =
        (function
          | Auth_url { url; _ } ->
            Fiber.fork ~sw (fun () ->
              hit_callback
                ~env
                ~port
                ~path:"/callback"
                ~code:"CODE1"
                ~state:(state_of_auth_url url)
                ())
          | Progress m -> print_endline ("progress: " ^ m))
    ; cancel = Cancellation.create ()
    }
  in
  show_credential (Oauth_anthropic.login ~env ~config interaction);
  List.iter (Server.requests tokens) ~f:(fun r ->
    let json = Json.of_string r.body in
    let field k =
      Option.value_map (Json.member k json) ~default:"-" ~f:Json.to_string
    in
    ksprintf
      print_masked
      "%s %s grant=%s code=%s state_is_verifier=%b"
      r.request_line
      (Option.value (Server.Request.header r "content-type") ~default:"-")
      (field "grant_type")
      (field "code")
      (String.equal (field "state") (field "code_verifier")));
  [%expect
    {|
    (prompt
     (Manual_code
      (message
       "Complete login in your browser, or paste the authorization code / redirect URL here:")
      (placeholder http://<host>:<port>/callback)))
    progress: Exchanging authorization code for tokens...
    (oauth
     ((access sk-ant-oat01-access) (refresh refresh-1) (expires_in_future true)
      (account_id ())))
    POST /v1/oauth/token HTTP/1.1 application/json grant="authorization_code" code="CODE1" state_is_verifier=true
    |}]
;;

let%expect_test "anthropic login: pasted redirect URL, state checked" =
  run
  @@ fun ~env ~sw ->
  let tokens = token_server ~sw ~env () in
  let port = free_port ~env ~sw in
  let config =
    anthropic_config ~token_url:(Server.url tokens "/v1/oauth/token") ~port
  in
  let login answer =
    let state = ref "" in
    let interaction =
      { Auth_interaction.prompt = (fun _ -> Ok (answer !state))
      ; notify =
          (function
            | Auth_url { url; _ } -> state := state_of_auth_url url
            | Progress _ -> ())
      ; cancel = Cancellation.create ()
      }
    in
    show_credential (Oauth_anthropic.login ~env ~config interaction)
  in
  login (fun state ->
    sprintf "http://localhost:%d/callback?code=PASTED&state=%s" port state);
  login (fun _ -> "BARE-CODE");
  login (fun _ -> "http://localhost/callback?code=X&state=WRONG");
  login (fun _ -> "");
  [%expect
    {|
    (oauth
     ((access sk-ant-oat01-access) (refresh refresh-1) (expires_in_future true)
      (account_id ())))
    (oauth
     ((access sk-ant-oat01-access) (refresh refresh-1) (expires_in_future true)
      (account_id ())))
    (Error "OAuth state mismatch")
    (Error "missing authorization code")
    |}];
  List.iter (Server.requests tokens) ~f:(fun r ->
    printf
      "code=%s\n"
      (Json.to_string
         (Option.value_exn (Json.member "code" (Json.of_string r.body)))));
  [%expect
    {|
    code="PASTED"
    code="BARE-CODE"
    |}]
;;

let%expect_test "anthropic login: cancellation and token endpoint failure" =
  run
  @@ fun ~env ~sw ->
  let tokens =
    Server.start ~sw ~env ~handler:(fun _ ->
      Server.Reply.simple 401 {|{"error":"invalid_grant"}|})
  in
  let port = free_port ~env ~sw in
  let config =
    anthropic_config ~token_url:(Server.url tokens "/v1/oauth/token") ~port
  in
  let cancel = Cancellation.create () in
  let interaction =
    { Auth_interaction.prompt =
        (fun _ ->
          Cancellation.cancel cancel;
          Fiber.await_cancel ())
    ; notify = ignore
    ; cancel
    }
  in
  show_credential (Oauth_anthropic.login ~env ~config interaction);
  show_credential
    (Oauth_anthropic.login ~env ~config (Auth_interaction.scripted [ "CODE" ]));
  show_credential
    (Oauth_anthropic.login ~env ~config (Auth_interaction.scripted []));
  [%expect
    {|
    (Error "login cancelled")
    (Error
     ("Anthropic token exchange failed"
      (url http://<host>:<port>/v1/oauth/token) (status 401)
      (body "{\"error\":\"invalid_grant\"}")))
    (Error "login cancelled")
    |}]
;;

let%expect_test "anthropic refresh" =
  run
  @@ fun ~env ~sw ->
  let tokens = token_server ~sw ~env ~access:"sk-ant-oat01-new" () in
  let config =
    anthropic_config ~token_url:(Server.url tokens "/v1/oauth/token") ~port:0
  in
  print_s
    [%sexp
      (Or_error.map
         (Oauth_anthropic.refresh ~env ~config ~refresh_token:"old-refresh" ())
         ~f:(fun c -> c.access, c.refresh)
       : (string * string) Or_error.t)];
  List.iter (Server.requests tokens) ~f:(fun r ->
    print_masked (Sexp.to_string_hum (show_token_request r)));
  [%expect
    {|
    (Ok (sk-ant-oat01-new refresh-1))
    ((request_line "POST /v1/oauth/token HTTP/1.1")
     (content_type (application/json))
     (body
      "{\"grant_type\":\"refresh_token\",\"client_id\":\"9d1c250a-e61b-44d9-88ed-5944d1962f5e\",\"refresh_token\":\"old-refresh\"}"))
    |}]
;;

let%expect_test
    "openai codex SIWC login, reauth, refresh, revoke, and legacy refresh"
  =
  run
  @@ fun ~env ~sw ->
  let legacy_access =
    jwt_with {|{"https://api.openai.com/auth":{"chatgpt_account_id":"acct-7"}}|}
  in
  let siwc_access = jwt_with {|{"sub":"sub-siwc-1"}|} in
  let last_nonce = ref "" in
  let granted_scope =
    ref
      "openid profile email offline_access resource.invoke \
       chatgpt.tokens.use.direct"
  in
  let issued_sub = ref "sub-siwc-1" in
  let auth_server =
    Server.start ~sw ~env ~handler:(fun req ->
      let path =
        match String.split req.request_line ~on:' ' with
        | _ :: target :: _ -> target
        | _ -> ""
      in
      match path with
      | "/.well-known/jwks.json" ->
        Server.Reply.simple
          ~headers:[ "Content-Type", "application/json" ]
          200
          (Json.to_string test_jwks)
      | "/api/accounts/oauth/token" ->
        let params = Uri.query_of_encoded req.body in
        let param k =
          Option.bind (List.Assoc.find params ~equal:String.equal k) ~f:List.hd
        in
        let now_s = Credential.now_ms () / 1000 in
        (match param "grant_type" with
         | Some "authorization_code" ->
           let aud = Option.value (param "client_id") ~default:"" in
           let id_token =
             Oidc_jwt.For_testing.sign_rs256
               ~key:rsa_key_1
               ~kid:"k1"
               (id_token_payload
                  ~aud:(`String aud)
                  ~sub:!issued_sub
                  ~nonce:!last_nonce
                  ~iat:now_s
                  ~exp:(now_s + 3600)
                  ())
           in
           Server.Reply.simple
             ~headers:[ "Content-Type", "application/json" ]
             200
             (Json.to_string
                (`Object
                    [ "access_token", `String siwc_access
                    ; "refresh_token", `String "siwc-refresh-1"
                    ; "id_token", `String id_token
                    ; "expires_in", `Number "3600"
                    ; "scope", `String !granted_scope
                    ]))
         | Some "refresh_token" ->
           Server.Reply.simple
             ~headers:[ "Content-Type", "application/json" ]
             200
             (Json.to_string
                (`Object
                    [ "access_token", `String siwc_access
                    ; "refresh_token", `String "siwc-refresh-2"
                    ; "expires_in", `Number "3600"
                    ; "scope", `String !granted_scope
                    ]))
         | _ -> Server.Reply.simple 400 "bad grant")
      | "/api/accounts/oauth/revoke" -> Server.Reply.simple 200 ""
      | "/oauth/token" ->
        Server.Reply.simple
          ~headers:[ "Content-Type", "application/json" ]
          200
          (sprintf
             {|{"access_token":"%s","refresh_token":"legacy-refresh-2","expires_in":3600}|}
             legacy_access)
      | _ -> Server.Reply.simple 404 "not found")
  in
  (* Occupy a port to verify busy-port fallback to ephemeral port 0. *)
  let busy_socket =
    Eio.Net.listen
      ~sw
      ~reuse_addr:true
      ~backlog:1
      (Eio.Stdenv.net env)
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let busy_port =
    match Eio.Net.listening_addr busy_socket with
    | `Tcp (_, p) -> p
    | `Unix _ -> assert false
  in
  let config =
    { Oauth_openai_codex.Config.default with
      token_url = Server.url auth_server "/api/accounts/oauth/token"
    ; revoke_url = Server.url auth_server "/api/accounts/oauth/revoke"
    ; jwks_url = Server.url auth_server "/.well-known/jwks.json"
    ; legacy_token_url = Server.url auth_server "/oauth/token"
    ; callback_port = busy_port
    }
  in
  let run_login ?reauth ?client_id () =
    let interaction =
      { Auth_interaction.prompt = (fun _ -> Fiber.await_cancel ())
      ; notify =
          (function
            | Auth_url { url; _ } ->
              last_nonce := Option.value_exn (query_param_of_url url "nonce");
              let redirect =
                Option.value_exn (query_param_of_url url "redirect_uri")
                |> Uri.of_string
              in
              let port = Option.value_exn (Uri.port redirect) in
              Fiber.fork ~sw (fun () ->
                hit_callback
                  ~env
                  ~port
                  ~path:"/auth/callback"
                  ?client_id
                  ~code:"OAI-CODE"
                  ~state:(state_of_auth_url url)
                  ())
            | Progress _ -> ())
      ; cancel = Cancellation.create ()
      }
    in
    Oauth_openai_codex.login
      ~env
      ~config
      ~host_id:"urn:uuid:00000000-0000-4000-8000-000000000001"
      ?reauth
      interaction
  in
  let show_siwc = function
    | Ok (Credential.Oauth o) ->
      print_s
        [%sexp
          "siwc"
        , { account_id = (o.account_id : string option)
          ; client_id = (o.client_id : string option)
          ; has_id_token = (Option.is_some o.id_token : bool)
          ; scopes = (o.scopes : string list)
          ; refresh = (o.refresh : string)
          }]
    | other -> print_s_masked [%sexp (other : Credential.t Or_error.t)]
  in
  (* 1. Fresh registration succeeds (including busy-port fallback to ephemeral port). *)
  show_siwc (run_login ~client_id:"oaiapp_issued_1" ());
  (* 2. Fresh registration without client_id fails. *)
  show_siwc (run_login ());
  (* 3. Missing chatgpt.tokens.use.direct scope fails. *)
  granted_scope := "openid profile email offline_access";
  show_siwc (run_login ~client_id:"oaiapp_issued_1" ());
  granted_scope
  := "openid profile email offline_access resource.invoke \
      chatgpt.tokens.use.direct";
  (* 4. Returning-account reauth omits client_id in callback and validates sub. *)
  show_siwc
    (run_login
       ~reauth:
         { client_id = "oaiapp_issued_1"
         ; id_token = Some "old-id-token"
         ; expected_sub = Some "sub-siwc-1"
         }
       ());
  (* 5. Returning-account reauth rejects sub mismatch. *)
  issued_sub := "sub-other";
  show_siwc
    (run_login
       ~reauth:
         { client_id = "oaiapp_issued_1"
         ; id_token = Some "old-id-token"
         ; expected_sub = Some "sub-siwc-1"
         }
       ());
  issued_sub := "sub-siwc-1";
  (* 6. SIWC refresh sends issued client_id + resource. *)
  print_s
    [%sexp
      "siwc_refresh"
    , (Or_error.map
         (Oauth_openai_codex.refresh
            ~env
            ~config
            ~client_id:"oaiapp_issued_1"
            ~refresh_token:"siwc-refresh-1"
            ())
         ~f:(fun c -> c.account_id, c.client_id, c.refresh)
       : (string option * string option * string) Or_error.t)];
  (* 7. Legacy refresh (client_id = None) hits legacy token endpoint. *)
  print_s
    [%sexp
      "legacy_refresh"
    , (Or_error.map
         (Oauth_openai_codex.refresh ~env ~config ~refresh_token:"old" ())
         ~f:(fun c -> c.account_id, c.client_id, c.refresh)
       : (string option * string option * string) Or_error.t)];
  (* 8. SIWC revoke sends token + token_type_hint + client_id. *)
  print_s
    [%sexp
      "siwc_revoke"
    , (Oauth_openai_codex.revoke
         ~env
         ~config
         ~client_id:"oaiapp_issued_1"
         ~refresh_token:"siwc-refresh-2"
         ()
       : unit Or_error.t)];
  Eio.Net.close busy_socket;
  List.iter (Server.requests auth_server) ~f:(fun r ->
    if not (String.is_substring r.request_line ~substring:"jwks.json")
    then print_masked (Sexp.to_string_hum (show_token_request r)));
  [%expect
    {|
    (siwc
     ((account_id (sub-siwc-1)) (client_id (oaiapp_issued_1)) (has_id_token true)
      (scopes
       (openid profile email offline_access resource.invoke
        chatgpt.tokens.use.direct))
      (refresh siwc-refresh-1)))
    (Error
     "ChatGPT registration callback did not include an issued client_id; paste the full redirect URL including client_id")
    (Error
     "ChatGPT plan usage (chatgpt.tokens.use.direct) was not granted: enable ChatGPT plan usage when signing in, or configure an OpenAI API key (/login openai)")
    (siwc
     ((account_id (sub-siwc-1)) (client_id (oaiapp_issued_1)) (has_id_token true)
      (scopes
       (openid profile email offline_access resource.invoke
        chatgpt.tokens.use.direct))
      (refresh siwc-refresh-1)))
    (Error
     "signed-in ChatGPT account does not match the selected account: log out first or add it as a separate account")
    (siwc_refresh (Ok (() (oaiapp_issued_1) siwc-refresh-2)))
    (legacy_refresh (Ok ((acct-7) () legacy-refresh-2)))
    (siwc_revoke (Ok ()))
    ((request_line "POST /api/accounts/oauth/token HTTP/1.1")
     (content_type (application/x-www-form-urlencoded))
     (body
      grant_type=authorization_code&client_id=oaiapp_issued_1&code=OAI-CODE&code_verifier=<verifier>&redirect_uri=http://<host>:<port>/auth/callback&resource=https://api.openai.com/v1))
    ((request_line "POST /api/accounts/oauth/token HTTP/1.1")
     (content_type (application/x-www-form-urlencoded))
     (body
      grant_type=authorization_code&client_id=oaiapp_issued_1&code=OAI-CODE&code_verifier=<verifier>&redirect_uri=http://<host>:<port>/auth/callback&resource=https://api.openai.com/v1))
    ((request_line "POST /api/accounts/oauth/token HTTP/1.1")
     (content_type (application/x-www-form-urlencoded))
     (body
      grant_type=authorization_code&client_id=oaiapp_issued_1&code=OAI-CODE&code_verifier=<verifier>&redirect_uri=http://<host>:<port>/auth/callback&resource=https://api.openai.com/v1))
    ((request_line "POST /api/accounts/oauth/token HTTP/1.1")
     (content_type (application/x-www-form-urlencoded))
     (body
      grant_type=authorization_code&client_id=oaiapp_issued_1&code=OAI-CODE&code_verifier=<verifier>&redirect_uri=http://<host>:<port>/auth/callback&resource=https://api.openai.com/v1))
    ((request_line "POST /api/accounts/oauth/token HTTP/1.1")
     (content_type (application/x-www-form-urlencoded))
     (body
      grant_type=refresh_token&refresh_token=siwc-refresh-1&client_id=oaiapp_issued_1&resource=https://api.openai.com/v1))
    ((request_line "POST /oauth/token HTTP/1.1")
     (content_type (application/x-www-form-urlencoded))
     (body
      grant_type=refresh_token&refresh_token=old&client_id=app_EMoamEEZ73f0CkXaXp7hrann))
    ((request_line "POST /api/accounts/oauth/revoke HTTP/1.1")
     (content_type (application/x-www-form-urlencoded))
     (body
      token=siwc-refresh-2&token_type_hint=refresh_token&client_id=oaiapp_issued_1))
    |}]
;;

let%expect_test "openai codex host id: persists with 0600 permissions" =
  Tool_test_helpers.with_sandbox
  @@ fun t ->
  let path = Filename.concat t.dir "openai-agent-host-id" in
  let id1 =
    Or_error.ok_exn (Oauth_openai_codex.Host_id.load_or_create ~path ())
  in
  let id2 =
    Or_error.ok_exn (Oauth_openai_codex.Host_id.load_or_create ~path ())
  in
  let perm = (Core_unix.stat path).st_perm in
  printf
    "prefix=%b same=%b perm=%04o\n"
    (String.is_prefix id1 ~prefix:"urn:uuid:")
    (String.equal id1 id2)
    (perm land 0o777);
  [%expect {| prefix=true same=true perm=0600 |}]
;;
