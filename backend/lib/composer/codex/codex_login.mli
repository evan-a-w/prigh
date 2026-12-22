open! Core
open! Import

(** Codex on one of prigh's ChatGPT logins ({!Cli_credential}).

    Two modes are supported:
    - Sign in with ChatGPT (SIWC, [client_id = Some _]): [launch] starts
      [codex app-server] with [-c model_provider="openai_chatgpt_plan"] and
      passes the OAuth access token via {!Adapter.Launch.Secret.of_login}
      into the [env_key] environment variable; renewal restarts the process
      and resumes its thread via {!Adapter.Login_renewal}.
    - Legacy ChatGPT login ([client_id = None]): [launch] returns [None] and
      the token is handed over stdin ({!Codex_codec.login_tokens}) and
      refreshed in-process on expiry or {!Codex_codec.Output.Token_refresh}. *)

type t [@@deriving sexp_of]

module Launch : sig
  type t =
    { argv : string list
    ; env_set : (string * string) list
    ; env_unset : string list
    ; secret : Adapter.Launch.Secret.t option
    }
end

(** Fetches [credential]; for a SIWC login returns the [codex app-server]
    launch configuration carrying the access token in [secret] (raising
    {!Adapter.Launch.Login_failed} if a refused SIWC token did not refresh to
    a newer one). Returns [None] for a legacy login (handled over stdin) or
    when fetching fails (so [start] reports the fallback notice). *)
val launch : Cli_credential.t -> refused:string option -> Launch.t option

(** Legacy stdin-token login handle. *)
val create : Cli_credential.t -> t

(** SIWC launch-time process-token login handle. *)
val of_process : Cli_credential.t -> token:Login_token.t -> t

val credential : t -> Cli_credential.t

(** [true] for a SIWC process-token login, [false] for a legacy stdin login. *)
val uses_process_token : t -> bool

(** Initial token fetch for legacy stdin login: reuses {!Cli_credential.last}
    when {!launch} already fetched it, avoiding a duplicate fetch. *)
val tokens_initial : t -> Codex_codec.Chatgpt_tokens.t Or_error.t

(** A token for Codex (legacy stdin mode), valid for ten minutes at least;
    [refused]: Codex was refused with the last one handed, so a newer one is
    wanted. Remembers what it handed. *)
val tokens : t -> refused:bool -> Codex_codec.Chatgpt_tokens.t Or_error.t

(** Whether the token last handed expires within ten minutes of [now_ms]
    (Unix ms). *)
val expiring : t -> now_ms:int -> bool

(** For a SIWC process-token login, whether the process needs to be replaced
    before the next turn; [None] for legacy stdin logins. *)
val renewal : t -> now_ms:int -> Adapter.Login_renewal.t option

(** Marks a SIWC process-token login as refused by OpenAI. *)
val refuse : t -> unit

(** User-facing hint when a SIWC process-token turn is refused. *)
val refused_hint : t -> string

(** Why the session runs on Codex's own login instead, and what to do. *)
val fallback_notice
  :  t
  -> version:string option
  -> [ `Refused of string (** Codex refused it, saying this *)
     | `No_token of Error.t (** prigh had none to hand *)
     ]
  -> string
