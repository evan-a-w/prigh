open! Core
open! Import

(** Sign in with ChatGPT (SIWC) OAuth 2.0 + OIDC flow for ChatGPT plan usage:
    - First-time registration uses [client_id=dynamic_agent_client] with
      [agent_name_hint=prigh] and a persistent [ext_agent_host_id]
      ([urn:uuid:...]); the loopback callback ([http://127.0.0.1:<port>/auth/callback])
      returns the issued [client_id].
    - Returning-account reauthorization reuses the saved issued [client_id]
      (and [id_token_hint] when available) and confirms the verified [sub]
      matches.
    - ID tokens are verified with RS256 against OpenAI's JWKS ({!Oidc_jwt}),
      and [chatgpt.tokens.use.direct] must be present in the granted scopes.
    - Legacy credentials ([client_id = None], e.g. imported from Codex CLI or
      an older [auth.json]) continue to refresh against the legacy token
      endpoint. *)

module Config : sig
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

  val default : t
  val redirect_uri : ?port:int -> t -> string
end

module Reauth : sig
  type t =
    { client_id : string
    ; id_token : string option
    ; expected_sub : string option
    }
end

module Host_id : sig
  val file : Auth_store.t -> string
  val generate : unit -> string
  val load_or_create : path:string -> unit -> string Or_error.t
end

val direct_use_scope : string

val login
  :  env:Env.t
  -> ?config:Config.t
  -> ?store:Auth_store.t
  -> ?host_id:string
  -> ?reauth:Reauth.t
  -> Auth_interaction.t
  -> Credential.t Or_error.t

val refresh
  :  env:Env.t
  -> ?cancel:Cancellation.t
  -> ?config:Config.t
  -> ?client_id:string
  -> refresh_token:string
  -> unit
  -> Credential.Oauth.t Or_error.t

(** Best-effort SIWC refresh-token revocation at [config.revoke_url]. *)
val revoke
  :  env:Env.t
  -> ?cancel:Cancellation.t
  -> ?config:Config.t
  -> client_id:string
  -> refresh_token:string
  -> unit
  -> unit Or_error.t

(** The ChatGPT plan (["plus"], ["pro"]) a legacy access token's claims name. *)
val plan_of_token : string -> string option

module For_testing : sig
  val authorize_url
    :  Config.t
    -> Pkce.Pair.t
    -> ?reauth:Reauth.t
    -> host_id:string
    -> state:string
    -> nonce:string
    -> redirect_uri:string
    -> unit
    -> string

  val account_id_of_token : string -> string option

  val credential_of_body
    :  ?now_ms:int
    -> string
    -> Credential.Oauth.t Or_error.t

  val siwc_credential_of_body
    :  ?now_ms:int
    -> ?now_s:int
    -> jwks:Json.t
    -> issuer:string
    -> client_id:string
    -> nonce:string
    -> ?expected_sub:string
    -> string
    -> Credential.Oauth.t Or_error.t
end
