open! Core

module Argument = struct
  type t =
    | Model
    | Models
    | Thinking
    | Login
    | Logout
    | Directory
    | Backend_directory
    | Verbosity
    | Filter
    | Theme
    | Accent
    | Corners
    | Font
    | Code_font
    | Confirm
    | Mode
    | Plan
    | Chat
    | Notify
    | Memory
    | Instructions
    | Settings
    | Session
    | Path
    | File (** any file under the cwd, by fuzzy search *)
    | Host
    | User
    | Skill
    | Budget
    | Goal
    | Resume
    | Snippet
    | Remind
    | Compaction
    | Generate_model
    | Approval_model
    | Naming
    | Pr
    | Worktree
    | Review
    | Trim
    | Delete
    | Adapter
  [@@deriving sexp_of, equal]
end

module Spec = struct
  type t =
    { name : string
    ; args : string
    ; help : string
    ; argument : Argument.t option
    }
  [@@deriving sexp_of, equal]

  let usage t =
    if String.is_suffix t.name ~suffix:":"
    then "/" ^ t.name ^ t.args
    else String.strip ("/" ^ t.name ^ " " ^ t.args)
  ;;
end

let c ?argument ?(args = "") name help = { Spec.name; args; help; argument }

let every =
  [ c ~args:"[command]" "help" "show commands and keys, or a command's usage"
  ; c "hotkeys" "show the keyboard shortcuts"
  ; c
      ~argument:Settings
      ~args:"[section]"
      "settings"
      "appearance, sessions, new sessions' defaults, models, git hosting and \
       your account; a section opens at it (Ctrl+,)"
  ; c
      "new"
      "start a new session (/new ENGINE: on another engine or adapter, e.g. \
       codex or claude, when the backend runs several; the new-session screen \
       picks one too)"
  ; c
      ~argument:Adapter
      ~args:"[adapter]"
      "engine"
      "switch this session to another of the composer's adapters (codex, \
       claude, ...): it carries on from a summary of the session so far"
  ; c
      "temporary"
      "a temporary session: not saved or listed, deleted when you leave it \
       (Ctrl+Shift+O); in one, keep it or delete it"
  ; c ~argument:Model ~args:"[name]" "model" "pick or switch the model"
  ; c "scoped-models" "pick the models Ctrl+P and Alt+P cycle through"
  ; c
      ~argument:Models
      ~args:"[model...|off]"
      "fallback"
      "show or set the models that take over, in order, when one's usage runs \
       out"
  ; c
      ~argument:Thinking
      ~args:"[off|low|on|high|max]"
      "thinking"
      "pick or set the thinking level"
  ; c
      "change_default"
      "save the model and thinking level as the default for new sessions"
  ; c
      ~argument:Verbosity
      ~args:"[quiet|normal|verbose]"
      "verbosity"
      "how much of tool calls and thinking the transcript shows"
  ; c
      ~argument:Filter
      ~args:"[all|KIND...|-KIND|+KIND]"
      "filter"
      "show only some kinds in the transcript (your messages, replies, \
       thinking, tools, subagents, notes); the model's context is unchanged"
  ; c
      ~argument:Theme
      ~args:"[original|dark|light]"
      "theme"
      "pick or set the theme, for you in every browser"
  ; c
      ~argument:Accent
      ~args:"[name|#rrggbb]"
      "accent"
      "pick or set the accent colour: orange, blue, green, purple, pink, teal, \
       yellow or any #rrggbb"
  ; c
      ~argument:Corners
      ~args:"[sharp|small|default|round]"
      "corners"
      "how round the page's corners are, for you in every browser"
  ; c
      ~argument:Font
      ~args:"[recursive|inter|system]"
      "font"
      "the font of prose and the interface"
  ; c
      ~argument:Code_font
      ~args:"[recursive|system]"
      "code-font"
      "the font of code, commands and output"
  ; c
      ~argument:Confirm
      ~args:"[on|off|mode]"
      "confirm"
      "the mode this session and new ones start in: on (ask), off (auto), ask, \
       auto-edit, smart, auto or chat"
  ; c
      ~argument:Mode
      ~args:"[mode]"
      "mode"
      "pick or set the mode, in Alt+M's order: ask, auto-edit, smart or auto \
       (what asks first), plan (read-only planning) or chat (without the tool \
       host)"
  ; c
      ~argument:Plan
      ~args:"[on|off]"
      "plan"
      "toggle plan mode: the model investigates and plans, changing no files, \
       until you turn it off"
  ; c
      ~argument:Chat
      ~args:"[on|off]"
      "chat"
      "toggle chat mode: talk without the tool host (no files, commands or \
       project; the web and other host-free tools), until you turn it off"
  ; c "todos" "show the model's plan (its update_plan steps)"
  ; c
      "permissions"
      "show the mode, the allow/ask/deny rules (config and this session) and \
       the calls smart mode remembered, to forget (smart mode judges them \
       again; the hosts they permitted ask again)"
  ; c
      ~argument:Notify
      ~args:"[on|off]"
      "notify"
      "tell you when a turn ends or something waits for you while the tab is \
       hidden"
  ; c
      "usage"
      "how much of your Claude and ChatGPT subscriptions' usage limits you \
       have used, in Settings"
  ; c
      ~argument:Memory
      ~args:"[on|off]"
      "memory"
      "your notes the model saves when you ask it to remember something, in \
       Settings; on or off gives the model the memory tool or takes it away"
  ; c
      ~argument:Instructions
      ~args:"[on|off]"
      "instructions"
      "your custom instructions, in the context of every session, in Settings; \
       on or off lets the model add, edit and remove them or not"
  ; c
      "user-info"
      "what you set about yourself for the model (name, country, units...), \
       given to it in every session, in Settings"
  ; c
      ~args:"[instructions]"
      "compact"
      "summarise older messages to free context"
  ; c
      ~argument:Generate_model
      ~args:"[MODEL|off]"
      "generate-model"
      "pick the model that drafts commit messages, pull requests and branch \
       names (✦ Generate); MODEL|off: draft them with MODEL (off: the \
       session's)"
  ; c
      ~argument:Approval_model
      ~args:"[MODEL|off]"
      "approval-model"
      "pick the model that judges tool calls in smart mode; MODEL|off: judge \
       them with MODEL (off: the session's)"
  ; c
      ~argument:Naming
      ~args:"[model MODEL|off]"
      "naming"
      "show which model names sessions and subagents; model MODEL|off: name \
       them with MODEL (off: the drafting model, else the session's)"
  ; c
      ~argument:Compaction
      ~args:"[at|model|mask ...]"
      "compaction"
      "show when conversations are compacted and what summarises them; at \
       TOKENS|off: also once the context exceeds TOKENS, not only at 80% of \
       the window; model MODEL|off: the model that writes the summaries (off: \
       the session's); mask on|off: replace old tool outputs with placeholders \
       first"
  ; c
      ~argument:Path
      ~args:"[path]"
      "diff"
      "show the uncommitted changes where the tools run, untracked files too"
  ; c
      ~argument:Review
      ~args:"[worktree] [--base REV]"
      "review"
      "the review page, the changes file by file to approve, comment on and \
       edit (Alt+R): of the session's worktree or another (its branch, path or \
       name), against its base or REV; /review BASE [instructions] (HEAD: the \
       uncommitted changes) has the model review them for prioritised findings"
  ; c "init" "write or improve the project's AGENTS.md"
  ; c ~args:"[name]" "name" "rename the session"
  ; c "session" "show the session's details and statistics"
  ; c
      "trace"
      "where the session's time went: model, tools, waiting on you, the \
       slowest steps (prigh trace SESSION -perfetto FILE exports a timeline)"
  ; c "sessions" "search the saved sessions"
  ; c ~argument:Session ~args:"[path]" "switch" "switch to a saved session"
  ; c
      ~argument:Session
      ~args:"[session]"
      "archive"
      "archive a session (this one without an argument): it moves under \
       Archived in the sidebar"
  ; c
      ~argument:Session
      ~args:"[session]"
      "unarchive"
      "unarchive a session (this one without an argument)"
  ; c
      ~argument:Session
      ~args:"[session]"
      "pin"
      "pin a session to the top of the sidebar (this one without an argument): \
       pinned sessions are never archived for being idle"
  ; c
      ~argument:Session
      ~args:"[session]"
      "unpin"
      "unpin a session (this one without an argument)"
  ; c
      ~argument:Delete
      ~args:"[undo|session...]"
      "delete"
      "delete a message from the transcript and the model's context (a reply \
       with its tool calls' results): pick it, newest first; undo brings the \
       latest deletion back; with sessions, deletes them after a confirmation"
  ; c "delete-archived" "delete every archived session, after a confirmation"
  ; c
      ~args:"[DAYS|off]"
      "auto-archive"
      "show how long a session goes without activity before it is archived; \
       DAYS|off: archive after DAYS days (off: never, only by hand), in \
       Settings"
  ; c "clone" "copy this session into a new one"
  ; c "fork" "start a new session from an earlier message"
  ; c "rewind" "go back to an earlier message in this session"
  ; c
      ~argument:Trim
      ~args:"[after|undo]"
      "trim"
      "drop everything before a message from the model's context (the \
       transcript keeps it folded); after: everything after a message instead \
       (what you send later stays); undo brings back the last trim"
  ; c "tree" "show the session tree and move to any message in it"
  ; c
      ~argument:Directory
      ~args:"[path]"
      "cd"
      "change the working directory (asks to create a missing one)"
  ; c
      ~argument:Directory
      ~args:"[path]"
      "mkdir"
      "create a directory (and its parents) and change to it"
  ; c
      ~argument:Worktree
      ~args:"[list|new|open|back|rm]"
      "worktree"
      "pick a git worktree of the repository to work in (Alt+Enter: in a new \
       session, Alt+R: review its changes, Delete removes it); new BRANCH \
       [BASE] creates one and works there; open [-n] TARGET (-n: in a new \
       session); back [main]: back where the session switched into worktrees \
       from; rm [-f] TARGET (-f: with uncommitted changes)"
  ; c
      ~argument:Backend_directory
      ~args:"[path|off]"
      "default-dir"
      "show or set the directory new sessions start in (on the default host), \
       in Settings"
  ; c
      ~argument:Host
      ~args:"[off|name]"
      "default-host"
      "pick or set the tool host new sessions start on (off: where you are), \
       in Settings"
  ; c
      ~args:"[off|dollars]"
      "default-budget"
      "show or set the cost budget of sessions that set none with /budget, in \
       Settings"
  ; c
      ~argument:Host
      ~args:"[name|backend]"
      "host"
      "pick where tools run, and the directory there"
  ; c
      ~argument:Path
      ~args:"[path]"
      "export"
      "export the transcript on the backend (markdown, or .jsonl)"
  ; c
      ~argument:Path
      ~args:"[path]"
      "import"
      "import a session from a JSONL file on the backend"
  ; c
      ~argument:Snippet
      ~args:"[NAME|add|rm]"
      "snippet"
      "insert a saved text at the caret (none: pick one, Alt+N); add NAME \
       [TEXT] saves one (no TEXT: your last prompt), rm NAME deletes it"
  ; c "skills" "pick a skill to invoke (/skill:name)"
  ; c
      ~argument:Skill
      ~args:"<name> [args]"
      "skill:"
      "send a skill's instructions to the agent, with your arguments"
  ; c
      ~args:"[reconnect]"
      "mcp"
      "MCP servers: their tools, approve a project's, or restart failed ones"
  ; c
      ~argument:Budget
      ~args:"[dollars|off]"
      "budget"
      "show or set the session's cost budget: no turn starts once it is spent"
  ; c
      ~argument:Goal
      ~args:"[text|off|resume]"
      "goal"
      "set a goal the agent keeps working toward until it is met; show, clear \
       or resume it"
  ; c
      ~argument:Remind
      ~args:"[stop|every|rm|off ...]"
      "remind"
      "stop [N] TEXT: remind the agent when it ends its turn (at most N times \
       in a row, default 3); every N TEXT: every N turns; rm NAME, off: remove \
       one or all; none: list the session's (Delete removes one)"
  ; c
      ~argument:Resume
      ~args:"[now|cancel|on|off]"
      "resume"
      "show, run now or cancel the automatic resume after a usage limit, or \
       turn it on or off"
  ; c
      "downsize-images"
      "send the conversation's images smaller (after the model refused one as \
       too large) and retry a failed reply"
  ; c "copy" "copy the last reply to the clipboard"
  ; c
      ~args:"<question>"
      "btw"
      "ask a side question without interrupting the run (not added to the \
       conversation)"
  ; c "abort" "stop the current run"
  ; c
      ~argument:Directory
      ~args:"[dir]"
      "terminal"
      "open a shell where the tools run, in the session's directory (Ctrl+`), \
       or a shell of its own in DIR (a worktree, say)"
  ; c
      ~argument:Directory
      ~args:"[path]"
      "files"
      "browse, preview, upload and download files where the tools run \
       (Ctrl+Shift+F)"
  ; c
      ~argument:File
      ~args:"[path]"
      "edit"
      "the editor mode: edit the session's files (PATH, or the last one) \
       beside the chat, and ask about a selection (Alt+E toggles it)"
  ; c
      ~args:"[n|id|cancel <n|id>|steer <n|id> <text>|follow-up <n|id> <text>]"
      "agents"
      "open a subagent's chat (none: the session card), cancel one, or send a \
       running subagent a message (steer: at its next step; follow-up: when it \
       ends its turn)"
  ; c
      ~args:"[kill <id>]"
      "jobs"
      "background jobs: the session card, or kill one"
  ; c
      ~argument:Login
      ~args:"[provider [as LABEL]|github [HOST]|forgejo HOST|HOST] [token]"
      "login"
      "log in to a model provider (or /login custom; as LABEL: another login \
       of it), or sign in to GitHub or a Forgejo or Gitea host (token: paste \
       one instead of OAuth)"
  ; c
      ~argument:Logout
      ~args:"[provider[@LOGIN]|HOST]"
      "logout"
      "remove a provider's login (@LOGIN: one of several), or sign out of a \
       git host (github: github.com)"
  ; c
      ~args:"[QUERY|default|rename|fallback|up|down|remove LOGIN]"
      "accounts"
      "a provider's logins: pick one to use, rename, make the default or log \
       out of"
  ; c
      ~args:"[LOGIN|default]"
      "account"
      "the login of the model's provider this session uses (or /model \
       MODEL@LOGIN)"
  ; c "auth" "show which providers and git hosts are logged in"
  ; c
      ~argument:Pr
      ~args:"[list [open|closed|all]|view N|new [title]|checkout N]"
      "pr"
      "the repository's pull requests: list and filter them, open one with its \
       checks and diff, create one, or check one out in a worktree"
  ; c
      ~argument:User
      ~args:"[user]"
      "setusr"
      "act as another user (superusers); without a user, pick one"
  ; c
      ~args:"[run [DAYS|all]]"
      "nix-gc"
      "the Nix store's size and free space, in Settings; run collects garbage, \
       first deleting every user's profile generations older than DAYS days \
       (all: all but the current ones)"
  ; c "signout" "sign out of this account"
  ; c "retry-backend-connection" "reconnect to the backend now"
  ; c "state" "show the session state as the backend reports it"
  ; c "clear" "clear the transcript view (the conversation is kept)"
  ; c
      "quit"
      "leave: quit the desktop app (Ctrl+Q); in a browser, close the tab \
       (/signout signs out)"
  ]
;;

let superuser_only = [ "nix-gc" ]

let all ~superuser =
  if superuser
  then every
  else
    List.filter every ~f:(fun s ->
      not (List.mem superuser_only s.name ~equal:String.equal))
;;

let needs_host = function
  | "host"
  | "cd"
  | "mkdir"
  | "worktree"
  | "review"
  | "diff"
  | "pr"
  | "files"
  | "edit"
  | "terminal"
  | "skills"
  | "skill:" -> true
  | _ -> false
;;

let available ~chat_mode ~superuser =
  let commands = all ~superuser in
  if chat_mode
  then List.filter commands ~f:(fun s -> not (needs_host s.name))
  else commands
;;

let find ~superuser name =
  List.find (all ~superuser) ~f:(fun s -> String.equal s.name name)
;;

let closest ~superuser name =
  if String.is_empty name
  then None
  else
    List.filter_map (all ~superuser) ~f:(fun s ->
      let d = Prigh_ui.Edit_distance.distance s.name name in
      Option.some_if (d <= 2 || String.is_prefix s.name ~prefix:name) (d, s))
    |> List.min_elt ~compare:(fun (a, _) (b, _) -> Int.compare a b)
    |> Option.map ~f:snd
;;

module Parsed = struct
  type t =
    { name : string
    ; rest : string
    }
  [@@deriving sexp_of, equal]
end

let parse text =
  let text = String.strip text in
  match String.chop_prefix text ~prefix:"/" with
  | Some body
    when (not (String.mem body '\n'))
         || String.is_prefix body ~prefix:"snippet add "
         || String.is_prefix body ~prefix:"remind stop "
         || String.is_prefix body ~prefix:"remind every " ->
    let name, rest =
      match String.lsplit2 body ~on:' ' with
      | Some (name, rest) -> name, String.strip rest
      | None -> body, ""
    in
    if String.mem name '/' then None else Some { Parsed.name; rest }
  | _ -> None
;;
