open! Core
open! Import

(** Pool of shared long-lived external harness server processes ({!Harness_mux})
    keyed by isolation tuple [(host, adapter, member, login_key, no_sandbox,
    launch args/env, MCP side channel)].

    - Concurrent callers for the same key share a single in-flight boot and
      reuse the warm process once booted.
    - Non-poolable servers (ACP agents not advertising [sessionCapabilities.close],
      agents with [xai_extensions], or remote hosts predating routed MCP)
      automatically fall back to dedicated per-session processes.
    - A server started on a login token it reads only then (Antigravity,
      {!Line_transport.login_token}) runs on that token for its life,
      however many newer ones its login fetched since: only when that token
      nears expiry or is refused is the server marked draining: new sessions
      boot a fresh server while existing sessions finish on the draining
      one, which stops once its last session closes.
    - Idle pooled servers close automatically after [idle_timeout].
    - Crashes, host disconnects ({!evict_host}), and {!shutdown} clean up all
      processes cleanly with no orphan leaks. *)

module Key : sig
  type t =
    { host : string
    ; adapter : string
    ; member : string option
    ; login_key : string option
    ; no_sandbox : bool
    ; argv : string list
    ; mcp : bool (** with an MCP side channel ({!Adapter.Launch.t}) *)
    ; env_set : (string * string) list
    ; env_unset : string list
    }
  [@@deriving sexp_of, compare, hash, equal]
end

type t

val create
  :  sw:Switch.t
  -> ?idle_timeout:Time_float.Span.t (** default 10 minutes *)
  -> ?now_ms:(unit -> int)
  -> ?sleep:(float -> unit)
  -> unit
  -> t

(** Acquires a virtual {!Line_transport.t} for [key]. Reuses a warm pooled
    server when available and healthy (not on a login token that
    {!Login_token.expires_soon} or was refused: [login_refused], or
    lost by any session on it: {!Login_token.loss}); otherwise
    boots one via [spawn]. When [poolable] is [false], bypasses the pool and
    spawns a dedicated process. *)
val acquire
  :  t
  -> protocol:Harness_mux.Protocol.t
  -> key:Key.t
  -> ?poolable:bool
  -> ?login_refused:string
  -> ?request_timeout:Time_float.Span.t
  -> spawn:(sw:Switch.t -> (Line_transport.t, Adapter.Start_error.t) Result.t)
  -> unit
  -> (Line_transport.t, Adapter.Start_error.t) Result.t

(** Stops and removes all pooled and draining servers running on [host]. *)
val evict_host : t -> host:string -> unit

(** Stops all active, booting, and draining servers. *)
val shutdown : t -> unit

(** Counts of currently active and draining pooled servers (for tests and
    diagnostics). *)
val active_count : t -> int

val draining_count : t -> int
