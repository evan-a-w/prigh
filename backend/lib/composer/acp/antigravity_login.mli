open! Core
open! Import

(** Antigravity ([agy acp]) on one of prigh's Google logins
    ({!Cli_credential}). agy reads its login from the OS keyring or, failing
    that, from [antigravity-oauth-token] in its [--gemini-dir]; it has no
    variable or ACP method that takes a token. So prigh runs it through a
    small bash wrapper that:
    - makes a private temporary directory ([mktemp -d] under
      [$XDG_RUNTIME_DIR], else [$TMPDIR] or [/tmp]) holding links to every
      entry of the host's [~/.gemini] and [~/.gemini/antigravity-cli] (its
      conversations, so sessions resume, settings, MCP config) but the token;
    - writes there, mode 600, a token document with the access token only,
      read from the descriptor prigh hands it (or, on an older tool host,
      from a variable it then unsets): agy can use the token but not renew
      it, and the refresh token stays with prigh;
    - runs [agy ... --gemini-dir DIR] with the keyring unreachable
      ([DBUS_SESSION_BUS_ADDRESS] pointing nowhere), so a login of the host's
      own does not take precedence;
    - deletes the directory when agy exits (and, at its next start, any a
      killed one left).

    Google's access tokens last an hour, and agy cannot renew the one it is
    handed: a process runs on one token for its life ({!Line_transport.login_token};
    a shared one keeps it however many newer tokens prigh fetched since) and
    is replaced (its session resumed) before a turn when that token expires
    within ten minutes ({!Adapter.Login_renewal}). A new process gets a
    token that leaves it at least thirty minutes before then. *)

type t [@@deriving sexp_of]

module Launch : sig
  type t =
    { argv : string list
    ; env_set : (string * string) list
    ; env_unset : string list
    ; secret : Adapter.Launch.Secret.t option
      (** with the {!Login_token.t} it holds, on prigh's login *)
    }
end

(** How to run [command] ([agy acp]) on [credential]'s token, valid for
    forty minutes at least ([refused]: the last process was refused with
    that one, so a newer one). All three launch functions raise
    [Adapter.Launch.Login_failed] if a requested login is unavailable. *)
val launch
  :  Cli_credential.t
  -> refused:string option
  -> command:string list
  -> Launch.t

(** How to run [command] ([agy acp]) on the backend with its built-in tools
    disabled except [read_file] gated by a [PreToolUse] hook to the session's
    own offloaded-media brain directory (using a generated custom agent with
    [excludeDefaultComponents: true], [inheritCustomizations: false],
    [tools: [read_file]], [hooks: [../hooks.json]],
    [--include-default-customizations=false], and
    [--dangerously-skip-permissions]), an isolated empty working directory,
    and either prigh's [credential] token (when [Some]) or the
    backend's own agy login. *)
val launch_backend
  :  credential:Cli_credential.t option
  -> refused:string option
  -> command:string list
  -> Launch.t

(** How to run [command] ([agy acp]) for one-shot completions
    ({!Adapter.S.complete}), on the backend or a tool host: as
    {!launch_backend}, but as a lean agent with no tools at all ([tools:
    []]), none of agy's default components or customizations and no hooks,
    whose system prompt is the same short text on every call (so the prompt
    cache keeps it).

    [None] on a tool host without a configured login of prigh's: a completion
    there runs where its sessions do, on agy's own login, which the wrapper
    would only add a dependency on bash to (Windows hosts have none). On the
    backend, it runs on the backend's own login. *)
val launch_complete
  :  on_backend:bool
  -> credential:Cli_credential.t option
  -> refused:string option
  -> command:string list
  -> Launch.t option

(** The login a process started on [credential] runs on: [token], the one
    it was handed ({!Line_transport.login_token}); [Error] without one. *)
val of_process : Cli_credential.t -> token:Login_token.t option -> t Or_error.t

val credential : t -> Cli_credential.t

(** The access token handed. *)
val token : t -> string

(** Whether the token handed expires within ten minutes of [now_ms]
    ({!Login_token.expires_soon}): a process on it is replaced before its
    next turn. *)
val expiring : t -> now_ms:int -> bool

(** Whether the token handed expired by [now_ms]: agy cannot renew it, so a
    process on it fails every turn (its model list, refreshed on the dead
    token, loses its models: [unknown model key]). *)
val expired : t -> now_ms:int -> bool

(** A turn on the token was refused, or lost the use of it
    ({!Login_token.Loss}): every session on its process replaces it, on a
    newer token. *)
val refuse : t -> unit

val lose : t -> unit
val loss : t -> Login_token.Loss.t option

(** The backend's own agy login is missing and no prigh login was selected. *)
val bridge_login_hint : string

(** A turn was refused with the token: what the user is told. *)
val refused_hint : t -> string

(** A turn lost the use of the token ({!Login_token.Loss.Lost}): what the user
    is told. *)
val lost_hint : t -> string

module For_testing : sig
  val wrapper : string
  val backend_wrapper : string
  val complete_wrapper : string
  val backend_agent_name : string
  val complete_agent_md : string
  val backend_guard_read_sh : string
end
