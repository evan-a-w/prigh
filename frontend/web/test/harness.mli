open! Core
open Prigh_web

(** Drives [App.update] like the page does and shows what the user sees. *)

type t

(** Started and connected: [state] (a fresh session, default [state_json ()]),
    the models ([models_json]), the providers ([auth_json]), the git hosts
    ([forges_json]), the config
    ([config_json]), [sessions] and the user's preferences (none) answered, and the clock at [now]. The startup commands are printed only
    when [verbose]. *)
val create : ?verbose:bool -> ?sessions:string -> ?state:string -> unit -> t

(** The prompt history, newest first, as the browser's cache restores it. *)
val restore_history : t -> string list -> unit

(** Started, with nothing answered yet. *)
val connecting : unit -> t

val model : t -> App.Model.t

(** Applies an action and prints the commands it issued, then answers each
    [Copy] (see [block_clipboard]). *)
val act : t -> App.Action.t -> unit

(** Runs [f] without printing the commands issued. *)
val quiet : t -> (unit -> unit) -> unit

(** From now on [Command.Copy] fails, as on a plain http address (by default
    it works): the harness answers each with [Copied] or [Copy_failed]. *)
val block_clipboard : t -> unit

(** A key press as the page sees it (in the editor with the caret at the end,
    unless [target]): prints the action [Keys.handle] chose, and applies it. *)
val key
  :  ?shift:bool
  -> ?alt:bool
  -> ?ctrl:bool
  -> ?meta:bool
  -> ?selection:bool (** text is selected *)
  -> ?code:string (** [KeyboardEvent.code]: [Key<letter>] for letters *)
  -> ?target:Keys.Target.t
  -> t
  -> string
  -> unit

(** Typing: the editor's text, the caret at its end. *)
val type_ : t -> string -> unit

(** An event from the backend, decoded from its JSON. *)
val event : t -> string -> unit

(** Answers the oldest unanswered [Rpc] command whose method is [method_]. *)
val reply : t -> string -> string -> unit

(** Fails the oldest unanswered [Rpc] command whose method is [method_]. *)
val fail : t -> string -> string -> unit

(** Clicks the [nth] (default first) element [selector] matches: prints the
    actions its handler produced, and applies them. *)
val click : ?nth:int -> t -> selector:string -> unit

(** A keydown of [key] on the element, to its own handler. *)
val keydown : ?nth:int -> t -> selector:string -> string -> unit

(** Clicks it with Ctrl, Cmd ([meta]) or Shift held. *)
val modified_click
  :  ?nth:int
  -> ?ctrl:bool
  -> ?meta:bool
  -> ?shift:bool
  -> t
  -> selector:string
  -> unit

(** Presses the middle button on it ([mousedown] with [button] 1). *)
val middle_click : ?nth:int -> t -> selector:string -> unit

(** Right-clicks it ([contextmenu]), at [at] in the window (default 0,0:
    as from the keyboard). *)
val right_click : ?nth:int -> ?at:int * int -> t -> selector:string -> unit

(** Types [text] into the [nth] field [selector] matches, as its new value. *)
val input : ?nth:int -> t -> selector:string -> string -> unit

(** Fires the [nth] [selector]'s change event with [value] (a [<select>]'s
    choice, or ["on"]/[""] for a checkbox, which is ticked or not to match). *)
val change : ?nth:int -> t -> selector:string -> string -> unit

(** The page as indented HTML; [selector] picks part of it. *)
val show : ?selector:string -> t -> unit

(** Returns the nodes [selector] matches (by default the page). Queries
    and interactions share a rendering until the model changes. An explicit
    [inject] always renders afresh. *)
val node
  :  ?inject:(App.Action.t -> unit Virtual_dom.Vdom.Effect.t)
  -> t
  -> ?selector:string
  -> unit
  -> Virtual_dom_test_helpers.Node_helpers.t list

(** The page's visible text: a line per block element, buttons and links in
    (parentheses; their title when they only have an icon), fields as
    [\[value\]], checkboxes as ☐/☑ and radio buttons as ○/◉. *)
val text : ?selector:string -> t -> unit

(** The accessible name of each element [selector] matches (its
    [aria-label], else its text, else its [title]), with its role and its
    tooltip when that says more. *)
val names : selector:string -> t -> unit

(** The text of each element [selector] matches, on one line. *)
val texts : selector:string -> t -> string list

(** The tag and class of each element [selector] matches. *)
val elements : selector:string -> t -> unit

(** A [get_messages_page] answer: [messages] (a JSON array) and how many
    messages come before them ([before] asks for those). *)
val page : ?older:int -> ?before:string -> string -> string

(** The reply tag of the newest page of session [s]
    ([/sessions/<s>.jsonl]). *)
val newest : string -> Prigh_web.App.Reply_tag.t

(** A state as JSON, with [fields] overriding the defaults (or added). *)
val state_json : ?fields:(string * Jsonaf.t) list -> unit -> string

val session_json
  :  ?name:string
  -> ?description:string
  -> ?first_prompt:string
  -> ?cwd:string
  -> ?updated_at:string
  -> ?messages:int
  -> ?live:bool
  -> ?running:bool
  -> ?background:int
  -> ?clients:int
  -> ?waiting:int (** confirmations and questions waiting for the user *)
  -> ?failed:bool (** its last reply ended in an error *)
  -> ?archived:bool
  -> ?pinned:bool
  -> ?bytes:int
  -> ?repo:string * string * string option
       (** where its cwd is in git: the repository's root, the worktree and
           its branch *)
  -> ?worktrees:(string * string option * string * string) list
       (** its worktrees: path, branch, root and source ([created],
           [entered], [pr:N] or [agent:ID:TASK]) *)
  -> ?host:string (** the tool host its cwd is on *)
  -> ?home:string * string option
       (** where a worktree switch took it from: its directory and branch *)
  -> string
  -> string

(** [home] as [list_sessions] and [get_state] give it: a directory on the
    backend host and its branch (the main checkout of a repository there). *)
val home_json : string * string option -> string

(** A model as [list_models] and states give it, keyed [provider/id]. *)
val model_json
  :  ?thinking:bool
  -> provider:string
  -> id:string
  -> name:string
  -> unit
  -> string

(** GPT-6 (openai), Claude Opus 5.5 and Claude Sonnet 5 (anthropic), and
    DeepSeek Chat (deepseek, no thinking). *)
val models_json : string

(** No scoped models, no confirmation, no defaults. *)
val config_json : string

(** Anthropic logged in (oauth); OpenAI and DeepSeek not. *)
val auth_json : string

(** A [forge_status] account; [user] signs it in (with OAuth). *)
val forge_json
  :  ?user:string
  -> ?oauth:bool
  -> ?note:string
  -> kind:string
  -> label:string
  -> string
  -> string

(** GitHub (github.com) and Forgejo (codeberg.org), signed out. *)
val forges_json : string

(** 2026-10-05 10:00 UTC. *)
val now : Time_ns.t
