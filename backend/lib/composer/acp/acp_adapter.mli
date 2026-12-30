open! Core
open! Import

(** Any ACP agent (OpenCode, Gemini CLI, ...), driven over the Agent Client
    Protocol on its stdio ({!Acp_client_codec}), strictly by the spec: what
    the agent can do comes from what it advertises.

    - prigh's tools reach it as a stdio MCP server (the [prigh mcp-bridge]
      on its host), in [session/new]'s [mcpServers].
    - A recorded thread is continued with [session/resume], else
      [session/load] (its replay is dropped: prigh keeps its own log); an agent
      with neither starts a new session, with a notice: the session's
      handoff is what carries the conversation over then. Some agents never
      answer [session/load]: once the replay has gone quiet for
      [load_quiet] (2s), the session counts as loaded.
    - The adapter sets the model through the session's [model] option
      when the agent offers one. *)

val create
  :  ?load_quiet:Time_float.Span.t
  -> ?load_timeout:Time_float.Span.t (** 90s *)
  -> ?autonomous_quiet:Time_float.Span.t
       (** how long an autonomous turn stays open after its last text with no
           open tools or permissions (default 5s) *)
  -> ?backend_hosted:bool
       (** runs the CLI on the backend with built-in tools disabled, exposing
           all of prigh's tools over MCP and keeping the process alive across
           tool host / cwd switches (currently Antigravity) *)
  -> Acp_agent.t
  -> Adapter.t

(** What an ACP agent can do, from what it advertises: no rewind or context
    edits; compaction through its compact command ([compact_command]: it
    lists [/compact] or [/compress]), else by prigh's summary;
    images when it takes them. *)
val capabilities_of
  :  ?quirks:Acp_agent.Quirks.t (** steering mid-turn, for an agent that can *)
  -> ?compact_command:bool
  -> Acp_client_codec.Agent_capabilities.t option
  -> Capabilities.t
