open! Core
open! Import

(** JSON-lines RPC. Requests are [{"id": ..., "method": ..., "params": {...}}];
    responses are [{"type": "response", "id": ..., "ok": true, "result": ...}]
    or [{"type": "response", "id": ..., "ok": false, "error": "..."}]. Events
    are pushed as [{"type": "event", "event": ..., ...}].

    One server holds many sessions (an [Agent.t] each, keyed by session id)
    and many clients. Every client is attached to exactly one session at a
    time; its requests act on that session and it receives that session's
    events. A new client starts in a fresh session (or the [default_agent]
    when one is given); [hello] can attach it to an existing session by id
    or path and registers it as a tool host when it advertises [tools]; hosts
    are visible to every session, so a session can run its tools on a client
    attached elsewhere (replies are routed by exec id). A host is known by its
    host id: [hello]'s [host_id] (the same on every connection from a
    machine, so a reconnecting or restarted host is the same host and its
    sessions resume on it), or its client id without one. A newer connection
    claiming a held host id takes it over and the older one falls back to
    its client id (with a notice), taking the id back if the newer one
    disconnects first. The session methods ([new_session],
    [switch_session], [fork], [clone], [import]) move only the calling
    client. A brand-new session starts on a host chosen from the client's
    context, never on whichever host connected first: on the client itself
    when it is a tool host, else where the client's session is (see
    [ARCHITECTURE.md]). A client without tools can name the tool host on
    its machine with [hello]'s [prefer_host] (prigh-web opened by [prigh
    web]): while that host is connected, the client's sessions move to it
    as they would to the client itself if it were a tool host, and new ones
    start on it. A session keeps running when its clients
    disconnect; an idle session with no clients is dropped from memory (it
    stays on disk, with its tool host, so it is on the same host when loaded
    again). *)

(** [apply_model_preset] takes a qualified [model] key, [thinking] (a
    concrete level or [default] resolved against the current catalogue),
    optional [access] (approval mode), optional harness [account] and
    [compaction] (1–100 percent). It validates the target before switching
    engines and returns the resulting session state. Presets themselves
    are stored through [set_prefs] and [get_prefs]. *)
val methods : string list

type t

module Client : sig
  type t

  val id : t -> string
end

val set_credentials_admin : t -> Credentials_admin.t -> unit

val create
  :  env:Env.t
  -> sw:Switch.t
  -> ?token:string
  -> ?host_grace:float
       (** seconds the in-flight executions of a tool host whose connection
           dropped wait for it to come back with them (default: 60) *)
  -> ?temporary_grace:float
       (** seconds a temporary session without a client waits for one
           before it ends (default: 120) *)
  -> ?external_idle_grace:float
       (** seconds an idle session with a live external harness waits without
           clients before the harness is stopped and the session evicted
           (default: 3600); keeps in-flight background tasks and autonomous
           wakeups alive when frontends disconnect *)
  -> ?sleep:(float -> unit)
       (** how the grace periods are waited for (default: the clock) *)
  -> ?host_timeout:float
       (** seconds after which a tool host that sends heartbeats (its
           [features] have [heartbeat]: [prigh tool-host] pings every 10s)
           and is silent is disconnected (default 30). A delayed check gets
           one extra interval. Hosts supplying [host_id] and [running_execs]
           have [host_grace] to resume calls. *)
  -> ?heartbeat_clock:float Eio.Time.clock_ty Eio.Resource.t
       (** test clock for [host_timeout] (default: monotonic clock) *)
  -> ?namespace:string
  -> ?member:Account_shares.Member.t
       (** the user, and the logins users share ([-tokens]): [auth_status]
           lists those shared with them, [account_share] shares theirs, and
           every client hears [accounts_changed] when one shared with them
           changes; a session pinned to one no longer shared goes back to
           the default login, with a notice *)
  -> ?ledger:Account_ledger.t
       (** what ran on the user's logins: [auth_status] gives each login's
           usage, [account_usage] the users' (default: none recorded) *)
  -> ?backend_host:bool
       (** whether [new_agent] makes the backend a tool host (default: true) *)
  -> ?home:string
       (** whose [config.json] [list_sessions] reads [archive_after_days]
           from (default: the calling client's agent's config) *)
  -> ?forges:Forges.t
       (** git hosts (default: real HTTP, sign-ins in [login]'s store,
           settings in [home]'s config) *)
  -> ?memory:Memory.t
       (** the user's memory, for [get_memory], [save_memory], [forget_memory]
           and [set_memory_enabled] (default: the one under [home]; without
           either they fail). Every client hears [memory_changed] after any
           change, the model's included. *)
  -> ?user_info:User_info.t
       (** what the user set about themselves (a form), for [get_user_info]
           and [set_user_info] (a whole [form], or one [field] and its
           [value]) (default: the one under [home]; without either they
           fail). Every client hears [user_info_changed] after a
           change. *)
  -> ?custom_instructions:Custom_instructions.t
       (** the user's custom instructions, for [get_custom_instructions],
           [save_custom_instruction] (adds one, or edits [id]),
           [remove_custom_instruction] and [set_custom_instructions_enabled]
           (default: the one under [home]; without either they fail). Every
           client hears [custom_instructions_changed] after any change, the
           model's included. *)
  -> ?mcp_settings:Mcp_settings.t
       (** the MCP servers in the user's settings, for [get_mcp_settings],
           [add_mcp_servers], [update_mcp_server], [remove_mcp_server] and
           [set_mcp_server_enabled] (default: the one under [home]; without
           either they fail). After a change every client hears
           [mcp_settings_changed] and every live session updates its
           servers. *)
  -> ?mcp_auth:Mcp_auth.t
       (** the user's MCP sign-ins (the sessions' own), whose changes every
           client hears as [mcp_auth_changed] *)
  -> ?backups:Backups.t
  -> ?nix_store:Nix_store.t
       (** for superusers' [nix_store_status] and [nix_store_gc] (without
           it they fail) *)
  -> ?usage_http:Subscription_usage.Http.t
       (** where [usage_limits] asks the providers (default: real HTTP) *)
  -> login:Login_manager.t
  -> sessions_dir:string
  -> cwd:string
  -> ?engines:Engines.t
       (** the engines (and the composer's adapters) this backend deploys
           (default: the harness alone). [hello] lists them when there is
           more than the harness; [new_session] takes [engine] and
           [adapter]; a session on one not deployed can be read but not run
           ([state]'s [unavailable]). *)
  -> ?spawn_external:
       (Agent.t
        -> host:string
        -> Adapter.Launch.t
        -> (Line_transport.t, Adapter.Start_error.t) Result.t)
       (** starts a composer session's harness on the tool host [host]
           (default: there, with [$process]) *)
  -> new_agent:(?session:Session.t -> cwd:string -> unit -> Agent.t)
  -> ?default_agent:Agent.t
  -> unit
  -> t

(** Lets the sessions of [new_agent] ask each other: a session with mail
    ({!Session_questions}) is woken here, loaded from disk when it is not
    live (with no client, as {!restore_resumes} does). *)
val serve_questions : t -> Session_questions.t -> unit

(** Rebuilds the family index and resumes working and partially blocked
    sessions, including sessions opened during startup. Pending usage
    limits retain their timer. [yield] goes to {!Session.list_with}. *)
val restore_resumes : ?yield:(unit -> unit) -> t -> unit

(** For a headless run. Child reports can wake a previously idle parent. *)
val wait_idle : t -> unit

(** Deletes what temporary sessions made that a backend stopped before
    deleting ([Temporary_ledger]), on the hosts connected now (the others'
    when they connect). *)
val clean_leftovers : t -> unit

(** In a fiber of its own, once a request has been answered (or after a
    second with none), so that a client starting up waits for none of it:
    {!restore_resumes}, then brings [search_sessions]' index of the saved
    sessions up to date (from its file, reading the sessions that changed
    since); both yield after each session, so the backend serves its
    clients meanwhile, and a search meanwhile waits for the index. *)
val start_background : t -> unit

(** Brings the index up to date as {!start_background} does, returning when
    it is done (or, if it is under way, when it finishes). *)
val index_sessions : t -> unit

(** [search_sessions]' hits: the best [limit] saved sessions for [query],
    from the index. *)
val search_hits : t -> query:string -> limit:int -> Session_search.Hit.t list

(** How many sessions [search_sessions]' index has. *)
val indexed_sessions : t -> int

(** Registers a client whose outgoing lines go through [send]; it starts
    in a new session in [cwd] (or the default one). With [signed_in] (the
    router checked its credentials) it needs no token in [hello], and can
    [list_users] and [set_user] as [signed_in] allows. *)
val connect
  :  ?signed_in:User_access.Signed_in.t
  -> ?close:(string -> unit)
       (** ends the client's connection, with the reason (e.g. a newer
           connection from the same page, [hello]'s [tab], took over) *)
  -> ?send_shared:(Json.t -> line:string Lazy.t -> unit)
       (** [send] for an event sent to several clients: [line] is the JSON's
           text, made once for them all *)
  -> t
  -> send:(Json.t -> unit)
  -> Client.t

(** Dispatches one request from [client] and returns the response. Blocking
    methods block the caller. *)
val handle : t -> Client.t -> Json.t -> Json.t

(** [handle], sending the response to the client, then (when the request
    opened another session) a notice of the lines its file had that could
    not be read. *)
val respond : t -> Client.t -> Json.t -> unit

(** Forgets a client (its sessions keep running). *)
val disconnect : t -> Client.t -> unit

(** Serves one connection until [read_line] returns [None]; each request is
    handled in its own fiber, and the requests still running then are
    cancelled, unless [finish_requests] (stdio, which a script may close
    before the answers come). An allowed [set_user] request ends it too,
    unanswered, once its requests are answered: the result is its id and
    the user to serve the rest of the connection as. What goes out waits in
    an {!Outbox}, so nothing waits for a peer that stopped reading: when
    that outbox fails (too much waiting, or a write failed) or [close] is
    called (a newer connection from the same page), the connection ends
    and its requests are cancelled. *)
val serve_lines
  :  ?signed_in:User_access.Signed_in.t
  -> ?finish_requests:bool
  -> t
  -> read_line:(unit -> string option)
  -> write_line:(string -> unit)
  -> (Json.t * string) option

(** Aborts every session and waits for them to finish. *)
val shutdown : t -> unit

val agent_of_client : t -> Client.t -> Agent.t

(** The error for any failed authentication. *)
val unauthorised : string

(** Whether [hello] would accept this token (always, without one) and [user]:
    with a namespace, a given [user] must be its name; otherwise [user] is
    ignored. *)
val credentials_ok : t -> ?user:string -> string option -> bool

val namespace : t -> string option

(** What [session]'s terminal is keyed by in {!Terminals} and
    {!Terminal_relay}: the session id, prefixed by the namespace. *)
val terminal_key : t -> session:string -> string

(** [f] is called with the terminal key of every deleted session (to kill
    its terminal). *)
val on_session_deleted : t -> f:(key:string -> unit) -> unit

(** Where [session]'s terminal should run: on its active tool host, in that
    host's cwd for the session. Without a live session, the backend in the
    server's cwd (if it is a host). *)
val terminal_target
  :  t
  -> session:string option
  -> [ `Backend of string (** cwd *)
     | `Host of string * string (** host id, cwd on that host *)
     | `Unavailable of string (** reason *)
     ]

(** Relays a terminal channel to the client that is tool host [host] (see
    {!Terminal_relay}) until either side closes. *)
val relay_terminal
  :  t
  -> host:string
  -> key:string
  -> cwd:string
  -> cols:int
  -> rows:int
  -> Terminal_channel.t
  -> unit
