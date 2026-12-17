open! Core
open! Import

module Config = struct
  type t =
    { issuer : string
    ; authorize_url : string
    ; token_url : string
    ; revoke_url : string
    ; jwks_url : string
    ; legacy_token_url : string
    ; legacy_client_id : string
    ; dynamic_client_id : string
    ; agent_name_hint : string
    ; resource : string
    ; callback_host : string
    ; callback_port : int
    ; callback_path : string
    }

  let default =
    { issuer = "https://auth.openai.com"
    ; authorize_url = "https://auth.openai.com/api/accounts/authorize"
    ; token_url = "https://auth.openai.com/api/accounts/oauth/token"
    ; revoke_url = "https://auth.openai.com/api/accounts/oauth/revoke"
    ; jwks_url = "https://auth.openai.com/.well-known/jwks.json"
    ; legacy_token_url = "https://auth.openai.com/oauth/token"
    ; legacy_client_id = "app_EMoamEEZ73f0CkXaXp7hrann"
    ; dynamic_client_id = "dynamic_agent_client"
    ; agent_name_hint = "prigh"
    ; resource = "https://api.openai.com/v1"
    ; callback_host =
        (match Sys.getenv "PRIGH_OAUTH_CALLBACK_HOST" with
         | Some h when not (String.is_empty h) -> h
         | _ -> "127.0.0.1")
    ; callback_port = 1455
    ; callback_path = "/auth/callback"
    }
  ;;

  let redirect_uri ?port t =
    sprintf
      "http://127.0.0.1:%d%s"
      (Option.value port ~default:t.callback_port)
      t.callback_path
  ;;
end

module Reauth = struct
  type t =
    { client_id : string
    ; id_token : string option
    ; expected_sub : string option
    }
end

module Host_id = struct
  let file store =
    Filename.dirname (Auth_store.path store) ^/ "openai-agent-host-id"
  ;;

  let generate () =
    let raw = Bytes.of_string (Pkce.random_bytes 16) in
    let b6 = Char.to_int (Bytes.get raw 6) in
    Bytes.set raw 6 (Char.of_int_exn (b6 land 0x0f lor 0x40));
    let b8 = Char.to_int (Bytes.get raw 8) in
    Bytes.set raw 8 (Char.of_int_exn (b8 land 0x3f lor 0x80));
    let hex = Ohex.encode (Bytes.to_string raw) in
    sprintf
      "urn:uuid:%s-%s-%s-%s-%s"
      (String.sub hex ~pos:0 ~len:8)
      (String.sub hex ~pos:8 ~len:4)
      (String.sub hex ~pos:12 ~len:4)
      (String.sub hex ~pos:16 ~len:4)
      (String.sub hex ~pos:20 ~len:12)
  ;;

  let valid s =
    let is_hex c =
      Char.(
        (c >= '0' && c <= '9')
        || (c >= 'a' && c <= 'f')
        || (c >= 'A' && c <= 'F'))
    in
    String.is_prefix s ~prefix:"urn:uuid:"
    && String.length s = 45
    && String.for_alli (String.drop_prefix s 9) ~f:(fun i c ->
      match i with
      | 8 | 13 | 18 | 23 -> Char.equal c '-'
      | _ -> is_hex c)
  ;;

  let read_valid path =
    match Sys_unix.file_exists_exn path with
    | false -> None
    | true ->
      let s = String.strip (In_channel.read_all path) in
      Option.some_if (valid s) s
  ;;

  let load_or_create ~path () =
    Or_error.try_with (fun () ->
      match read_valid path with
      | Some id -> id
      | None ->
        let id = generate () in
        let dir = Filename.dirname path in
        Core_unix.mkdir_p ~perm:0o700 dir;
        let tmp =
          Filename_unix.temp_file ~perm:0o600 ~in_dir:dir "host-id-" ".tmp"
        in
        let cleanup () =
          try Core_unix.unlink tmp with
          | Core_unix.Unix_error _ -> ()
        in
        (try
           Out_channel.write_all tmp ~data:(id ^ "\n");
           match Core_unix.link ~target:tmp ~link_name:path () with
           | () ->
             cleanup ();
             id
           | exception Core_unix.Unix_error (Core_unix.EEXIST, _, _) ->
             (match read_valid path with
              | Some winner ->
                cleanup ();
                winner
              | None ->
                Core_unix.rename ~src:tmp ~dst:path;
                id)
           | exception Core_unix.Unix_error _ ->
             Core_unix.rename ~src:tmp ~dst:path;
             id
         with
         | exn ->
           cleanup ();
           raise exn))
  ;;
end

let direct_use_scope = "chatgpt.tokens.use.direct"

let scope =
  "openid profile email offline_access resource.invoke " ^ direct_use_scope
;;

let jwt_claim_path = "https://api.openai.com/auth"

let decode_jwt_payload token =
  match String.split token ~on:'.' with
  | [ _; payload; _ ] ->
    let padded =
      payload ^ String.make ((4 - (String.length payload % 4)) % 4) '='
    in
    (match Base64.decode ~alphabet:Base64.uri_safe_alphabet padded with
     | Ok s -> Result.ok (Json.parse s)
     | Error _ ->
       (match Base64.decode padded with
        | Ok s -> Result.ok (Json.parse s)
        | Error _ -> None))
  | _ -> None
;;

let account_id_of_token token =
  let open Option.Let_syntax in
  let%bind payload = decode_jwt_payload token in
  let%bind auth = Json.member jwt_claim_path payload in
  match Json.member "chatgpt_account_id" auth with
  | Some (`String id) when not (String.is_empty id) -> Some id
  | _ -> None
;;

let parse_scopes = function
  | Some (`String s) ->
    String.split_on_chars s ~on:[ ' '; '\t'; '\r'; '\n' ]
    |> List.filter ~f:(Fn.non String.is_empty)
  | _ -> []
;;

let string_member name json =
  match Json.member name json with
  | Some (`String s) when not (String.is_empty s) -> Some s
  | _ -> None
;;

let credential_of_body ?now_ms body =
  let open Or_error.Let_syntax in
  let%bind t = Oauth_common.Token_response.parse body in
  match account_id_of_token t.access_token with
  | None -> Or_error.error_string "failed to extract accountId from token"
  | Some account_id ->
    Ok (Oauth_common.Token_response.to_credential ~account_id ?now_ms t)
;;

let siwc_credential_of_body
      ?now_ms
      ?now_s
      ~jwks
      ~issuer
      ~client_id
      ~nonce
      ?expected_sub
      body
  =
  let open Or_error.Let_syntax in
  let%bind json =
    Json.parse body
    |> Result.map_error ~f:(fun e ->
      Error.create_s
        [%message
          "token endpoint returned invalid JSON" (body : string) (e : Error.t)])
  in
  let%bind t = Oauth_common.Token_response.of_json json in
  let%bind id_token =
    match string_member "id_token" json with
    | Some tok -> Ok tok
    | None -> Or_error.error_string "token response: missing \"id_token\""
  in
  let%bind claims =
    Oidc_jwt.verify ~jwks ~issuer ~audience:client_id ~nonce ?now_s id_token
  in
  let%bind () =
    match expected_sub with
    | Some expected when not (String.equal claims.sub expected) ->
      Or_error.error_string
        "signed-in ChatGPT account does not match the selected account: log \
         out first or add it as a separate account"
    | Some _ | None -> Ok ()
  in
  let scopes = parse_scopes (Json.member "scope" json) in
  if not (List.mem scopes direct_use_scope ~equal:String.equal)
  then
    Or_error.errorf
      "ChatGPT plan usage (%s) was not granted: enable ChatGPT plan usage when \
       signing in, or configure an OpenAI API key (/login openai)"
      direct_use_scope
  else
    Ok
      (Oauth_common.Token_response.to_credential
         ~account_id:claims.sub
         ~client_id
         ~id_token
         ~scopes
         ?now_ms
         t)
;;

let siwc_refresh_of_body ?now_ms ~client_id ~previous_refresh body =
  let open Or_error.Let_syntax in
  let%bind json =
    Json.parse body
    |> Result.map_error ~f:(fun e ->
      Error.create_s
        [%message
          "token endpoint returned invalid JSON" (body : string) (e : Error.t)])
  in
  let%bind access =
    match string_member "access_token" json with
    | Some tok -> Ok tok
    | None -> Or_error.error_string "token response: missing \"access_token\""
  in
  let refresh =
    Option.value (string_member "refresh_token" json) ~default:previous_refresh
  in
  let%bind expires_in =
    match Option.bind (Json.member "expires_in" json) ~f:Json.int with
    | Some n -> Ok n
    | None -> Or_error.error_string "token response: missing expires_in"
  in
  let scopes = parse_scopes (Json.member "scope" json) in
  if
    (not (List.is_empty scopes))
    && not (List.mem scopes direct_use_scope ~equal:String.equal)
  then
    Or_error.error_string
      "ChatGPT plan usage is no longer authorized for this login. Sign in \
       again with /login openai-codex and enable ChatGPT plan usage, or use an \
       OpenAI API key (/login openai)."
  else (
    let now_ms = Option.value_or_thunk now_ms ~default:Credential.now_ms in
    Ok
      { Credential.Oauth.access
      ; refresh
      ; expires_ms = now_ms + (expires_in * 1000)
      ; account_id = None
      ; client_id = Some client_id
      ; id_token = string_member "id_token" json
      ; scopes
      })
;;

let authorize_url
      (config : Config.t)
      (pkce : Pkce.Pair.t)
      ?(reauth : Reauth.t option)
      ~host_id
      ~state
      ~nonce
      ~redirect_uri
      ()
  =
  let client_params =
    match reauth with
    | None ->
      [ "client_id", config.dynamic_client_id
      ; "agent_name_hint", config.agent_name_hint
      ]
    | Some { client_id; id_token; expected_sub = _ } ->
      ("client_id", client_id)
      ::
      (match id_token with
       | Some tok when not (String.is_empty tok) -> [ "id_token_hint", tok ]
       | Some _ | None -> [])
  in
  config.authorize_url
  ^ "?"
  ^ Oauth_common.query_string
      (List.concat
         [ [ "response_type", "code" ]
         ; client_params
         ; [ "ext_agent_host_id", host_id
           ; "redirect_uri", redirect_uri
           ; "scope", scope
           ; "resource", config.resource
           ; "state", state
           ; "nonce", nonce
           ; "code_challenge", pkce.challenge
           ; "code_challenge_method", "S256"
           ]
         ])
;;

let fetch_jwks ~env ~cancel (config : Config.t) =
  match
    Http_client.get
      ~env
      ~cancel
      ~timeout:Oauth_common.token_timeout
      ~url:config.jwks_url
      ~headers:[ "Accept", "application/json" ]
      ()
  with
  | Error Cancelled -> Auth_interaction.cancelled ()
  | Error e ->
    Or_error.error_s
      [%message
        "JWKS fetch failed"
          ~url:(config.jwks_url : string)
          ~error:(Http_client.Error.to_string e : string)]
  | Ok (response, body) when response.status / 100 <> 2 ->
    Or_error.error_s
      [%message
        "JWKS fetch failed"
          ~url:(config.jwks_url : string)
          ~status:(response.status : int)
          (body : string)]
  | Ok (_, body) ->
    Json.parse body
    |> Result.map_error ~f:(fun e ->
      Error.create_s
        [%message
          "JWKS endpoint returned invalid JSON"
            ~url:(config.jwks_url : string)
            (e : Error.t)])
;;

let exchange
      ~env
      ~cancel
      (config : Config.t)
      ~client_id
      ~code
      ~verifier
      ~redirect_uri
      ~nonce
      ?expected_sub
      ()
  =
  let open Or_error.Let_syntax in
  let%bind body =
    Oauth_common.post_form
      ~env
      ~cancel
      ~url:config.token_url
      ~fields:
        [ "grant_type", "authorization_code"
        ; "client_id", client_id
        ; "code", code
        ; "code_verifier", verifier
        ; "redirect_uri", redirect_uri
        ; "resource", config.resource
        ]
      ~what:"ChatGPT token exchange"
  in
  let%bind jwks = fetch_jwks ~env ~cancel config in
  siwc_credential_of_body
    ~jwks
    ~issuer:config.issuer
    ~client_id
    ~nonce
    ?expected_sub
    body
;;

let refresh
      ~env
      ?(cancel = Cancellation.never)
      ?(config = Config.default)
      ?client_id
      ~refresh_token
      ()
  =
  match client_id with
  | Some cid ->
    Or_error.bind
      (Oauth_common.post_form
         ~env
         ~cancel
         ~url:config.token_url
         ~fields:
           [ "grant_type", "refresh_token"
           ; "refresh_token", refresh_token
           ; "client_id", cid
           ; "resource", config.resource
           ]
         ~what:"ChatGPT token refresh")
      ~f:(siwc_refresh_of_body ~client_id:cid ~previous_refresh:refresh_token)
  | None ->
    Or_error.bind
      (Oauth_common.post_form
         ~env
         ~cancel
         ~url:config.legacy_token_url
         ~fields:
           [ "grant_type", "refresh_token"
           ; "refresh_token", refresh_token
           ; "client_id", config.legacy_client_id
           ]
         ~what:"ChatGPT token refresh")
      ~f:credential_of_body
;;

let revoke_timeout = Time_ns.Span.of_sec 5.

let revoke
      ~env
      ?(cancel = Cancellation.never)
      ?(config = Config.default)
      ~client_id
      ~refresh_token
      ()
  =
  let body =
    Uri.encoded_of_query
      [ "token", [ refresh_token ]
      ; "token_type_hint", [ "refresh_token" ]
      ; "client_id", [ client_id ]
      ]
  in
  match
    Http_client.post
      ~env
      ~cancel
      ~timeout:revoke_timeout
      ~url:config.revoke_url
      ~headers:
        [ "Content-Type", "application/x-www-form-urlencoded"
        ; "Accept", "application/json"
        ]
      ~body
      ()
  with
  | Error Cancelled -> Auth_interaction.cancelled ()
  | Error e ->
    Or_error.error_s
      [%message
        "ChatGPT token revocation request failed"
          ~url:(config.revoke_url : string)
          ~error:(Http_client.Error.to_string e : string)]
  | Ok (response, body) when response.status / 100 <> 2 ->
    Or_error.error_s
      [%message
        "ChatGPT token revocation failed"
          ~url:(config.revoke_url : string)
          ~status:(response.status : int)
          (body : string)]
  | Ok _ -> Ok ()
;;

let start_callback_server
      ~sw
      ~env
      (config : Config.t)
      ~state
      ~(interaction : Auth_interaction.t)
  =
  let try_port port =
    Oauth_callback_server.start
      ~sw
      ~env
      ~host:config.callback_host
      ~port
      ~path:config.callback_path
      ~expected_state:state
      ()
  in
  match try_port config.callback_port with
  | Ok server -> Some server, Oauth_callback_server.port server
  | Error first_err ->
    if config.callback_port <> 0
    then (
      match try_port 0 with
      | Ok server -> Some server, Oauth_callback_server.port server
      | Error _ ->
        interaction.notify
          (Progress
             (sprintf
                "%s; paste the redirect URL manually"
                (Error.to_string_hum first_err)));
        None, config.callback_port)
    else (
      interaction.notify
        (Progress
           (sprintf
              "%s; paste the redirect URL manually"
              (Error.to_string_hum first_err)));
      None, config.callback_port)
;;

let login
      ~env
      ?(config = Config.default)
      ?store
      ?host_id
      ?(reauth : Reauth.t option)
      (interaction : Auth_interaction.t)
  =
  Auth_interaction.run interaction ~f:(fun () ->
    Switch.run
    @@ fun sw ->
    let open Or_error.Let_syntax in
    let%bind host_id =
      match host_id with
      | Some id -> Ok id
      | None ->
        let path =
          match store with
          | Some store -> Host_id.file store
          | None ->
            Filename.dirname (Auth_store.default_path ())
            ^/ "openai-agent-host-id"
        in
        Host_id.load_or_create ~path ()
    in
    let pkce = Pkce.generate () in
    let state = Pkce.random_hex 16 in
    let nonce = Pkce.random_hex 16 in
    let server, port =
      start_callback_server ~sw ~env config ~state ~interaction
    in
    let redirect_uri = Config.redirect_uri ~port config in
    interaction.notify
      (Auth_url
         { url =
             authorize_url
               config
               pkce
               ?reauth
               ~host_id
               ~state
               ~nonce
               ~redirect_uri
               ()
         ; instructions =
             "A browser window should open. Complete login to finish."
         });
    let%bind callback =
      Oauth_common.wait_for_callback
        ~interaction
        ~server
        ~expected_state:state
        ~placeholder:redirect_uri
    in
    let%bind issued_client_id =
      match reauth, callback.client_id with
      | None, Some cid when not (String.equal cid config.dynamic_client_id) ->
        Ok cid
      | None, _ ->
        Or_error.error_string
          "ChatGPT registration callback did not include an issued client_id; \
           paste the full redirect URL including client_id"
      | Some { client_id = expected; _ }, Some cid
        when not (String.equal cid expected) ->
        Or_error.error_string
          "ChatGPT callback returned a different client_id than the selected \
           account"
      | Some { client_id = expected; _ }, (Some _ | None) -> Ok expected
    in
    interaction.notify (Progress "Exchanging authorization code for tokens...");
    let expected_sub = Option.bind reauth ~f:(fun r -> r.expected_sub) in
    let%map credential =
      exchange
        ~env
        ~cancel:interaction.cancel
        config
        ~client_id:issued_client_id
        ~code:callback.code
        ~verifier:pkce.verifier
        ~redirect_uri
        ~nonce
        ?expected_sub
        ()
    in
    Credential.Oauth credential)
;;

module For_testing = struct
  let authorize_url = authorize_url
  let account_id_of_token = account_id_of_token
  let credential_of_body = credential_of_body
  let siwc_credential_of_body = siwc_credential_of_body
end

let plan_of_token token =
  let open Option.Let_syntax in
  let%bind payload = decode_jwt_payload token in
  let%bind auth = Json.member jwt_claim_path payload in
  match Json.member "chatgpt_plan_type" auth with
  | Some (`String plan) when not (String.is_empty plan) -> Some plan
  | _ -> None
;;
