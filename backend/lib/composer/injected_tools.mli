open! Core
open! Import

(** prigh's own tools offered to an external harness (Codex, Claude Code,
    an ACP agent) as an MCP server named [prigh], so a composer session keeps
    what the harness lacks: [render_ui]'s components, [memory], the other
    sessions, the forge (pull requests, issues, CI) through the user's
    sign-in, worktrees. Calls run through the runner's executor
    ([Services.execute]), so approvals and host routing stay prigh's.

    The server is a JSON-RPC handler with no I/O of its own: Claude Code
    carries its messages in-band ({!claude_reply}); Codex and ACP agents
    start [prigh mcp-bridge] on the tool host ({!Bridge}), which relays its
    stdio to the backend. *)

(** ["prigh"]: the harness names the tools [mcp__prigh__render_ui] (Claude
    Code) or reports server [prigh], tool [render_ui] (Codex, ACP). *)
val server_name : string

(** The names of the tools injected by default, in order: [render_ui],
    [memory], [custom_instructions], [sessions], [ask_session],
    [answer_session], [pull_request], [issue], [repo], [worktree],
    [reply_to_comment], [subagent] and its control tools
    ([subagent_status], [subagent_cancel], [subagent_message],
    [subagent_continue], [session_status]), and [ask_user] only when the harness has no
    questions of its own ([native_questions] false; Codex and Claude Code
    have them). Never the file and process tools ([bash], [read], [edit],
    ...): the harness has its own. *)
val default_names : native_questions:bool -> string list

(** [tools] (the session's, as [Agent] offers them) restricted to
    {!default_names}, in that order. *)
val select : native_questions:bool -> Tool.t list -> Tool.t list

(** All non-native tools in [tools] (file, shell, search, interaction,
    session, subagent, computer, and host MCP tools), excluding [ask_user]
    only when [native_questions] is true: for a backend-hosted harness whose
    own built-in tools are disabled. *)
val select_all : native_questions:bool -> Tool.t list -> Tool.t list

(** The prigh tool an MCP call of the harness is, when it is one of ours:
    [canonical_of_mcp ~server:"prigh" ~tool:"render_ui"] is
    [Some "render_ui"], so the recorder shows (and frontends render) it as
    the prigh tool itself. [None] for other servers and unknown tools. *)
val canonical_of_mcp : server:string -> tool:string -> string option

(** Like {!canonical_of_mcp}, for backend-hosted harnesses where every prigh
    tool (including [bash], [read], [edit], etc.) is served on [prigh]. *)
val canonical_of_mcp_all : server:string -> tool:string -> string option

(** The tool's MCP content: [text] (when non-empty, or when there are no
    images) then the images, with [isError]. The text is as the tool made
    it: prigh's tools bound their own output, and an MCP server's results
    are bounded where they are made ({!Mcp_tools.tools}). *)
val result_to_mcp : Tool_result.t -> Json.t

(** What a harness is sent per image: stricter than models' limits
    ({!Image.Limit.tighten} of the default: half its bytes, 2000 px),
    since prigh does not know its model's and every image stays in the
    thread's context. *)
val image_limit : Image.Limit.t

(** The result with its images within {!image_limit} ({!Image_fit}): for
    the harness; the session records the original. Images that cannot be
    made small enough are said in the text, and left out when no model would
    take them ({!Image.Limit.default}). *)
val fit_images
  :  env:Env.t
  -> ?cancel:Cancellation.t
  -> ?search_path:string list
  -> Tool_result.t
  -> Tool_result.t

(** The longest a call may block the harness, in seconds, below the MCP
    deadline of the harnesses (Antigravity's is 180s): a [bash] command
    still running then is moved to the background. *)
val wait_limit : float

(** How long a harness that lets us say so (Codex: [tool_timeout_sec]) waits
    for a call: long, as prigh bounds its calls itself ({!wait_limit} for
    [bash]) and [ask_user] waits for the user. *)
val client_timeout_seconds : int

type t

(** [execute tool arguments ~cancel] runs a call (blocking: [ask_user] waits
    for the user). Exceptions it raises become error results. [cancel] is
    cancelled when the harness sends [notifications/cancelled] for the
    call's id.

    The tools served grow only: once in [tools/list], a tool stays there
    (a harness may read it once, when its session opens, and dropping one
    would cost a new process and its prompt cache). One that is no longer
    current ({!set_tools}) is refused when called ({!Tool_refusal.Refused}),
    without running. [previous]: the server of the process this one
    replaces on the same thread, whose served tools this one serves too,
    except for a withdrawn [session_status] on Host. *)
val create
  :  ?previous:t
  -> tools:Tool.t list
  -> execute:(Tool.t -> Json.t -> cancel:Cancellation.t -> Tool_result.t)
  -> unit
  -> t

(** Like {!create}, for backend-hosted harnesses where all prigh tools run
    through this server. *)
val create_all
  :  ?previous:t
  -> tools:Tool.t list
  -> execute:(Tool.t -> Json.t -> cancel:Cancellation.t -> Tool_result.t)
  -> unit
  -> t

(** What [tools/list] serves: the current tools and those served before. *)
val tools : t -> Tool.t list

(** Whether to include status instructions in the Host prompt. Only current
    tools count. Bridge receives the full system prompt separately. *)
val host_session_status : t -> bool

module Change : sig
  type t =
    | Unchanged
    | Redefined
    (** a served tool's description or input schema changed (compared
        canonically, {!Json_canonical}): it is served so from now on, and a
        call runs it as it is now *)
    | Added
    (** a tool not served before: a harness that reads its tools
        once must start again to see it *)
  [@@deriving sexp_of, equal]
end

(** Makes [tools] the current ones, saying how what [tools/list] serves
    changed (and notifying {!on_tools_changed} listeners when it did); a
    tool dropped stays served, so it changes nothing. *)
val set_tools : t -> Tool.t list -> Change.t

(** The refusal a call of the tool named [name] gets when it is served but
    no longer current, as [tools/call] answers it: a harness asking
    approval for such a call is refused at once, the user not asked. *)
val unavailable : t -> string -> Tool_refusal.t option

(** Registers a callback invoked whenever {!set_tools} changes the served
    tools (e.g. to send {!list_changed_notification} over stdio MCP). *)
val on_tools_changed : t -> (unit -> unit) -> unit

(** JSON-RPC 2.0 [notifications/tools/list_changed] line. *)
val list_changed_notification : string

(** One JSON-RPC message from the harness: the response for a request
    ([initialize], [ping], [tools/list], [tools/call]; an error for other
    methods), [None] for a notification ([notifications/cancelled] cancels
    the call it names: [client] tells apart those of different clients with
    the same id) or a response. A [tools/call] of an
    unknown tool or with non-object arguments is an [invalid params]
    error; a tool's own failure is a result with [isError]. *)
val handle : ?client:int -> t -> Json.t -> Json.t option

(** {!handle} on one line of text: [Some line] to send back. A line that
    is not JSON gets a parse error with a null id. *)
val handle_line : ?client:int -> t -> string -> string option

(** Claude Code's in-band MCP ([mcp_message] control requests): the line to
    write back to its stdin. Messages for another server get a JSON-RPC
    error naming the servers there are. *)
val claude_reply : t -> Claude_codec.Mcp_request.t -> string

(** How an out-of-process harness reaches the server: it starts
    [prigh mcp-bridge] (the tool host's own prigh) as a stdio MCP server,
    which relays to the Unix socket in [$PRIGH_MCP_SOCKET] that the tool
    host listens on for that harness's process ({!Mcp_bridge}). *)
module Bridge : sig
  type t =
    { command : string (** the prigh executable on the tool host *)
    ; args : string list
    ; env : (string * string) list
    }
  [@@deriving sexp_of]

  (** [token] goes only into this config, which the backend sends the CLI
      over its stdin: commands the CLI runs never see it. *)
  val create : prigh:string -> socket:string -> token:string -> t

  (** A bridge whose token carries a per-session [route] ([token:route]) for
      multiplexed servers sharing one host MCP socket. *)
  val with_route : t -> route:string -> t

  (** [{command, args, env}]: the stdio server, as {!Adapter.Start.t}'s
      [mcp_servers] take it (named {!server_name}). *)
  val server_json : t -> Json.t

  (** Codex's per-thread [config] entry: [mcp_servers.prigh] =
      [{command, args, env}]. *)
  val codex_config : t -> string * Json.t

  (** An ACP [session/new] [mcpServers] element (a stdio server). *)
  val acp_server : t -> Json.t
end
