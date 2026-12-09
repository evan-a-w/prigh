open! Core
open! Import

(** A line channel to an external harness's process (one JSON frame per
    line each way): a process on the session's tool host ([Host_stream]) or,
    in tests, a scripted peer in memory. *)

module Exit : sig
  (** Why the host could not run the process, or stopped reaching it. *)
  module Unavailable : sig
    type t =
      | Not_installed (** the host has no such program *)
      | Host_gone (** the host disconnected or is not connected *)
    [@@deriving sexp_of]
  end

  type t =
    { code : int option (** [None]: killed by a signal, or never started *)
    ; stderr_tail : string
    ; unavailable : Unavailable.t option
    }
  [@@deriving sexp_of]
end

type t

(** The next line the process wrote (without its newline), waiting for it;
    [None] once its output ended. *)
val read_line : t -> string option

(** Writes [line] and a newline to the process's input; ignored once the
    process ended. *)
val write_line : t -> string -> unit

(** Stops the process: closes its input, then terminates it. *)
val stop : t -> unit

(** Waits until the process exited. *)
val ended : t -> Exit.t

(** Whether it exited already. *)
val is_ended : t -> bool

(** The MCP side channel of a process started with one: how the harness
    reaches prigh's tools ({!Injected_tools.Bridge}, the [prigh mcp-bridge]
    command to give it as a stdio MCP server), and [serve], which answers
    what comes through it with the given tools from then on. *)
module Mcp : sig
  type t =
    { bridge : Injected_tools.Bridge.t
    ; serve : Injected_tools.t -> unit
    ; route :
        (string -> Injected_tools.t -> Injected_tools.Bridge.t * (unit -> unit))
          option
      (** When [Some], the host supports per-session routed MCP:
          [route id tools] registers [tools] under route [id], returning the
          bridge config carrying that route and a release callback that
          unregisters [id] and closes its connections. *)
    }
end

(** Its MCP side channel, if it was started with one. *)
val mcp : t -> Mcp.t option

(** What the user should know of how the process was started (once a
    session), e.g. that a secret meant for a descriptor is in its
    environment. *)
val notice : t -> string option

(** The token of prigh's login the process was started on, for a harness
    that reads it only then ({!Adapter.Launch.login_token}). A shared
    process ({!Harness_pool}) keeps the one it was started on, which may be
    older than the one a later session's launch fetched: this is the one it
    runs on. *)
val login_token : t -> Login_token.t option

(** A transport from its operations, for [Host_stream] and other
    implementations. [ended] blocks until the process exited. *)
val create
  :  read_line:(unit -> string option)
  -> write_line:(string -> unit)
  -> stop:(unit -> unit)
  -> ended:(unit -> Exit.t)
  -> is_ended:(unit -> bool)
  -> ?mcp:Mcp.t
  -> ?notice:string
  -> ?login_token:Login_token.t
  -> unit
  -> t

(** An in-memory process, for tests: [peer] runs in its own fiber with the
    other end (lines we write arrive on [Peer.read_line]) and exits when it
    returns ([Peer.exit] ends it sooner, with a code). *)
module Peer : sig
  type transport := t
  type t

  val read_line : t -> string option
  val write_line : t -> string -> unit
  val write_stderr : t -> string -> unit
  val exit : t -> code:int -> 'a

  val spawn
    :  ?login_token:Login_token.t
    -> sw:Switch.t
    -> (t -> unit)
    -> transport
end
