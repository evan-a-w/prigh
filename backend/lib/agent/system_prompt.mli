open! Core

(** Builds the system prompt: built-in guidance, environment facts, and
    project instructions from [AGENTS.md]/[CLAUDE.md] files found from the
    filesystem root down to [cwd], plus [~/.prigh/AGENTS.md]. *)

val instruction_files : cwd:string -> home:string -> string list

(** The instruction files with their (stripped) contents. *)
val read_instructions : cwd:string -> home:string -> (string * string) list

module Role : sig
  type t =
    | Main
    | External_backend
    (** the main agent, run by an external harness on the backend whose
            own tools are off: prigh's tools reach it over MCP, with their
            schemas, so the prompt does not list them *)
    | Subagent
  [@@deriving sexp_of, equal]
end

(** [instructions] (path, text) default to [read_instructions] on this
    machine; [Agent] fetches them from the session's tool host instead. [nix]
    (default false), when the tool host has Nix, adds how to get missing tools
    from nixpkgs. [skills] that the model may use are listed when it has the
    [read] tool. [auto_background] (seconds) says when a foreground command
    is moved to the background, in the guidance on background work (given
    when the tools include [job_output] or [subagent_status]). [role]
    (default [Main]) is whose prompt it is: the main agent's (either role)
    tells a model with the [subagent] tool to delegate substantial work to
    subagents; [External_backend]'s does not list the tools; a subagent's
    tells it to block on commands rather than sleep, and that it
    finishes only once its jobs have exited. Any role, given the
    [worktree] tool, is told to make worktrees with it rather than with
    [git worktree add]. [user_info] is what the user set about themselves
    ({!User_info}), then the user's [custom_instructions], the last blocks;
    given the [custom_instructions] tool, the model is told when to change
    them. [session] (the session's id) is linked in the environment, with
    how to link sessions ({!Session_link}), in a chat's too. [chat] (default
    false) builds a chat's prompt (chat mode, see {!Chat_mode}): it says
    there is no machine, and has no working directory, OS, project
    instructions, skills or Nix. [host] names the tool host the tools run
    on when it is not the session's own (a subagent started there), in
    place of this machine's OS. *)
val build
  :  ?date:string
  -> ?instructions:(string * string) list
  -> ?nix:bool
  -> ?skills:Skill.t list
  -> ?auto_background:float
  -> ?role:Role.t
  -> ?user_info:string
  -> ?session:string
  -> ?custom_instructions:Custom_instruction.t list
  -> ?chat:bool
  -> ?host:string
  -> cwd:string
  -> home:string
  -> tools:Tool_spec.t list
  -> unit
  -> string

(** The blocks [build] ends with ([user_info] then [custom_instructions]),
    for a composer's external harness, which has its own prompt; [None]
    when both are empty. *)
val user_sections
  :  ?user_info:string
  -> ?custom_instructions:Custom_instruction.t list
  -> unit
  -> string option

(** Notes prepended to the next user message when the environment changes
    after the system prompt was fixed, so the prompt prefix stays cacheable. *)
val host_changed_note : host:string -> string

val cwd_changed_note : cwd:string -> string

(** After a model change adds or removes tools (e.g. swaps the file editor,
    or drops the provider's [web_search]), or a tool host change adds or
    removes [computer] (then with its guidance). *)
val tools_changed_note : added:string list -> removed:string list -> string

(** When plan mode is switched on or off (before the next message, or
    between turns of a run). *)
val plan_mode_note : on:bool -> string

(** When chat mode is switched on or off; leaving it names the tool host
    and the working directory ([host] [None]: none is connected). *)
val chat_mode_note : on:bool -> host:string option -> cwd:string -> string

(** When the user's kind of client changes (and with the first prompt from
    one): whether [render_ui]'s components can be shown. *)
val client_note : Client_kind.t -> string

(** The user's info about themselves ({!User_info}) changed, or was removed
    ([None]), since the model was told it. *)
val user_info_note : string option -> string
