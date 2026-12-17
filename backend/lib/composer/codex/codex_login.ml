open! Core
open! Import

type mode =
  | Stdin_tokens of { mutable handed : (string * int option) option }
  | Process_token of Login_token.t

type t =
  { credential : Cli_credential.t
  ; mode : mode
  }

let sexp_of_t t = [%sexp_of: Cli_credential.t] t.credential
let margin_ms = 10 * 60 * 1000
let min_life_ms = 5 * 60 * 1000
let launch_valid_for_ms = margin_ms + min_life_ms
let fd_env = "PRIGH_CODEX_TOKEN_FD"
let token_env = "PRIGH_CHATGPT_ACCESS_TOKEN"

let siwc_wrapper =
  {|if [ -n "${PRIGH_CODEX_TOKEN_FD:-}" ]; then
  PRIGH_CHATGPT_ACCESS_TOKEN=$(cat <&"$PRIGH_CODEX_TOKEN_FD") || exit 1
  eval "exec $PRIGH_CODEX_TOKEN_FD<&-"
  unset PRIGH_CODEX_TOKEN_FD
  export PRIGH_CHATGPT_ACCESS_TOKEN
fi
exec "$@"|}
;;

let siwc_args =
  [ "codex"
  ; "app-server"
  ; "--listen"
  ; "stdio://"
  ; "-c"
  ; {|model_provider="openai_chatgpt_plan"|}
  ; "-c"
  ; {|model_providers.openai_chatgpt_plan.name="ChatGPT plan"|}
  ; "-c"
  ; {|model_providers.openai_chatgpt_plan.base_url="https://api.openai.com/v1"|}
  ; "-c"
  ; sprintf {|model_providers.openai_chatgpt_plan.env_key=%S|} token_env
  ; "-c"
  ; {|model_providers.openai_chatgpt_plan.wire_api="responses"|}
  ; "-c"
  ; "model_providers.openai_chatgpt_plan.requires_openai_auth=false"
  ; "-c"
  ; "model_providers.openai_chatgpt_plan.supports_websockets=false"
  ]
;;

module Launch = struct
  type t =
    { argv : string list
    ; env_set : (string * string) list
    ; env_unset : string list
    ; secret : Adapter.Launch.Secret.t option
    }
end

let launch credential ~refused =
  match
    Cli_credential.fetch
      credential
      ?refused
      ~valid_for_ms:launch_valid_for_ms
      ()
  with
  | Ok ({ client_id = Some _; _ } as resolved) ->
    if Option.exists refused ~f:(String.equal resolved.token)
    then
      raise
        (Adapter.Launch.Login_failed
           (Error.createf
              "prigh's ChatGPT login %S has no newer token than the one \
               refused (/login openai-codex)"
              (Cli_credential.label credential)))
    else (
      let token = Login_token.create resolved ~renew_within_ms:margin_ms in
      Some
        { Launch.argv = [ "sh"; "-c"; siwc_wrapper; "codex" ] @ siwc_args
        ; env_set = []
        ; env_unset = [ token_env; fd_env ]
        ; secret =
            Some
              (Adapter.Launch.Secret.of_login
                 ~fd_env
                 ~env:token_env
                 ~encode:Login_token.token
                 token)
        })
  | Ok { client_id = None; _ } -> None
  | Error e when Option.is_some refused -> raise (Adapter.Launch.Login_failed e)
  | Error _ -> None
;;

let create credential = { credential; mode = Stdin_tokens { handed = None } }
let of_process credential ~token = { credential; mode = Process_token token }
let credential t = t.credential

let uses_process_token t =
  match t.mode with
  | Process_token _ -> true
  | Stdin_tokens _ -> false
;;

let tokens_of_resolved t (resolved : Provider_auth.Resolved.t) =
  let open Or_error.Let_syntax in
  let%map account_id =
    match resolved.account_id with
    | Some id -> Ok id
    | None ->
      Or_error.errorf
        "ChatGPT login %S has no account id: log in again (/login openai-codex)"
        (Cli_credential.label t.credential)
  in
  (match t.mode with
   | Stdin_tokens s -> s.handed <- Some (resolved.token, resolved.expires_ms)
   | Process_token _ -> ());
  { Codex_codec.Chatgpt_tokens.access_token = resolved.token
  ; account_id
  ; plan = Oauth_openai_codex.plan_of_token resolved.token
  }
;;

let tokens_initial t =
  let open Or_error.Let_syntax in
  let%bind resolved =
    match Cli_credential.last t.credential with
    | Some last -> last
    | None -> Cli_credential.fetch t.credential ~valid_for_ms:margin_ms ()
  in
  tokens_of_resolved t resolved
;;

let tokens t ~refused =
  let open Or_error.Let_syntax in
  let refused =
    match refused, t.mode with
    | true, Stdin_tokens { handed } -> Option.map handed ~f:fst
    | false, _ | true, Process_token _ -> None
  in
  let%bind resolved =
    Cli_credential.fetch t.credential ?refused ~valid_for_ms:margin_ms ()
  in
  tokens_of_resolved t resolved
;;

let expiring t ~now_ms =
  match t.mode with
  | Stdin_tokens { handed = Some (_, Some expires_ms) } ->
    now_ms + margin_ms >= expires_ms
  | Stdin_tokens { handed = Some (_, None) | None } -> false
  | Process_token token -> Login_token.expires_soon token ~now_ms
;;

let renewal t ~now_ms : Adapter.Login_renewal.t option =
  match t.mode with
  | Stdin_tokens _ -> None
  | Process_token token ->
    (match Login_token.loss token with
     | Some Refused -> Some (Refused (Login_token.token token))
     | _ when Login_token.expired token ~now_ms -> Some Expired
     | Some Lost -> Some (Lost (Login_token.token token))
     | None ->
       Option.some_if
         (Login_token.expires_soon token ~now_ms)
         Adapter.Login_renewal.Expiring)
;;

let refuse t =
  match t.mode with
  | Process_token token -> Login_token.refuse token
  | Stdin_tokens _ -> ()
;;

let refused_hint t =
  sprintf
    "OpenAI refused prigh's ChatGPT login %S: prigh refreshes it and restarts \
     Codex on your next message (/login openai-codex if it is refused again)"
    (Cli_credential.label t.credential)
;;

let fallback_notice t ~version why =
  let label = Cli_credential.label t.credential in
  let own =
    "this session runs on Codex's own login on its tool host (codex login \
     there)"
  in
  match why with
  | `Refused reason ->
    sprintf
      "%s did not take prigh's ChatGPT login %S (%s): %s. Update Codex there \
       (npm install -g @openai/codex) to run on prigh's, or choose Codex's own \
       login in Settings → Engines."
      (match version with
       | Some v -> "Codex " ^ v
       | None -> "Codex")
      label
      reason
      own
  | `No_token e ->
    sprintf
      "prigh's ChatGPT login %S has no token for Codex (%s): %s."
      label
      (Error.to_string_hum e)
      own
;;
