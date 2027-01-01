open! Core

type t =
  | Model
  | Thinking
  | Verbosity
  | Host
  | Mode
  | Context
  | Default_model
  | Default_thinking
  | Default_mode
  | Default_host
  | Default_directory
  | Fallback_models
  | Budget
  | Theme
  | Accent
  | Corners
  | Font
  | Code_font
  | Archive_after
  | Notifications
  | Computer_stop_on_input
  | Computer_stop_keybind
  | Computer_monitor
  | Providers
  | Drafting_model
  | Approval_model
  | Naming_model
  | Summary_model
  | Mask
  | Memory
  | Memory_note_limit
  | Memory_total_limit
  | Memory_notes
  | About_you
  | Instructions_by_model
  | Instructions
  | Mcp
  | Git_hosts
  | Engines
  | Model_creator
  | Auto_resume
  | Nix_store
  | Admin
  | Credentials
  | Account
[@@deriving sexp_of, equal, enumerate]

let name = function
  | Model -> "Set model"
  | Thinking -> "Set thinking"
  | Verbosity -> "Set verbosity"
  | Host -> "Switch host"
  | Mode -> "Set mode"
  | Context -> "Context and cost"
  | Default_model -> "Default model for new sessions"
  | Default_thinking -> "Default thinking for new sessions"
  | Default_mode -> "Default mode for new sessions"
  | Default_host -> "Default tool host for new sessions"
  | Default_directory -> "Starting directory for new sessions"
  | Fallback_models -> "Fallback models"
  | Budget -> "Budget for new sessions"
  | Theme -> "Theme"
  | Accent -> "Accent colour"
  | Corners -> "Corners"
  | Font -> "Font"
  | Code_font -> "Code font"
  | Archive_after -> "Archive sessions after"
  | Notifications -> "Notifications"
  | Computer_stop_on_input -> "Stop computer use on input"
  | Computer_stop_keybind -> "Computer use stop keybind"
  | Computer_monitor -> "Computer use monitor"
  | Providers -> "Labs"
  | Drafting_model -> "Drafting model"
  | Approval_model -> "Approval model"
  | Naming_model -> "Naming model"
  | Summary_model -> "Summary model"
  | Mask -> "Mask old tool outputs"
  | Auto_resume -> "Resume after a usage limit"
  | Memory -> "Use memory"
  | Memory_note_limit -> "Max note size"
  | Memory_total_limit -> "Max notes"
  | Memory_notes -> "Memory notes"
  | About_you -> "About you"
  | Instructions_by_model -> "Let the model change custom instructions"
  | Instructions -> "Custom instructions"
  | Mcp -> "MCP servers"
  | Git_hosts -> "Git hosts"
  | Engines -> "Agent CLIs"
  | Model_creator -> "Model creator"
  | Admin -> "Backups"
  | Credentials -> "Credentials"
  | Nix_store -> "Nix store"
  | Account -> "Account"
;;

let short = function
  | Model -> "Model"
  | Thinking -> "Thinking"
  | Verbosity -> "Verbosity"
  | Host -> "Host"
  | Mode -> "Mode"
  | Default_thinking -> "New sessions' thinking"
  | Default_mode -> "New sessions' mode"
  | Theme -> "Theme"
  | Accent -> "Accent"
  | Notifications -> "Notifications"
  | Mask -> "Mask old tool outputs"
  | Memory -> "Memory"
  | Memory_note_limit -> "Memory"
  | Memory_total_limit -> "Memory"
  | Instructions_by_model -> "Model changes instructions"
  | t -> name t
;;

let keywords = function
  | Model -> "switch llm provider"
  | Thinking -> "reasoning effort level"
  | Verbosity -> "transcript detail quiet normal verbose session"
  | Host -> "tool host where tools run machine directory"
  | Mode -> "approvals ask auto-edit smart auto confirm"
  | Context -> "tokens usage cost session statistics"
  | Default_model -> "default new sessions"
  | Default_thinking -> "default new sessions reasoning"
  | Default_mode -> "default approvals new sessions confirm"
  | Default_host -> "default new sessions"
  | Default_directory -> "default dir cwd new sessions"
  | Fallback_models -> "default new sessions"
  | Budget -> "default cost dollars limit"
  | Theme -> "appearance dark light"
  | Accent -> "appearance color colour"
  | Corners -> "appearance radius rounded roundness"
  | Font -> "appearance typeface sans text"
  | Code_font -> "appearance typeface monospace mono"
  | Archive_after -> "auto-archive session list days"
  | Notifications -> "notify alerts"
  | Computer_stop_on_input ->
    "computer use mouse keyboard takeover pause interrupt input"
  | Computer_stop_keybind ->
    "computer use hotkey shortcut emergency stop keybind escape"
  | Computer_monitor ->
    "computer use screen display monitor output pipewire portal ask"
  | Providers ->
    "providers login logout keys auth subscription usage quota rate limits \
     claude chatgpt codex"
  | Drafting_model -> "generate commit pull request"
  | Approval_model -> "smart mode judge"
  | Naming_model -> "titles names"
  | Summary_model -> "compaction summaries"
  | Mask -> "compaction observations"
  | Auto_resume -> "usage limit reset automatic continue rate quota"
  | Memory -> "remember notes"
  | Memory_note_limit -> "memory note size limit bytes"
  | Memory_total_limit -> "memory total notes limit"
  | Memory_notes -> "remember"
  | About_you -> "user info name country units"
  | Instructions_by_model -> "custom instructions"
  | Instructions -> "standing preferences"
  | Mcp -> "tools servers"
  | Git_hosts -> "github forgejo forge git hosting sign in"
  | Engines ->
    "engines composer adapters codex claude code acp installed logged in"
  | Model_creator -> "preset create fork customise model"
  | Credentials -> "admin accounts login email password authentik merge"
  | Admin -> "back up now daily backups schedule time restore"
  | Nix_store -> "garbage collect disk"
  | Account -> "sign out user"
;;

let session = function
  | Model | Thinking | Verbosity | Host | Mode | Context -> true
  | _ -> false
;;

let keys = function
  | Model -> Some "Ctrl+L"
  | Thinking -> Some "Alt+T"
  | Verbosity -> Some "Ctrl+O"
  | Mode -> Some "Alt+M"
  | _ -> None
;;

let direct = function
  | Thinking | Verbosity | Mode | Theme | Default_mode | Default_thinking ->
    true
  | _ -> false
;;

let page t : (Settings_section.t * string) option =
  match t with
  | Model | Thinking | Host | Mode | Context -> None
  | Verbosity -> Some (Appearance, "Transcript detail")
  | Theme -> Some (Appearance, "Theme")
  | Accent -> Some (Appearance, "Accent")
  | Corners -> Some (Appearance, "Corners")
  | Font -> Some (Appearance, "Font")
  | Code_font -> Some (Appearance, "Code font")
  | Archive_after -> Some (Sessions, "Archive after")
  | Notifications -> Some (Notifications, "Notifications")
  | Computer_stop_on_input -> Some (Tools, "Stop on mouse or keyboard input")
  | Computer_stop_keybind -> Some (Tools, "Stop keybind")
  | Computer_monitor -> Some (Tools, "Monitor")
  | Default_model -> Some (Sessions, "Model")
  | Default_thinking -> None
  | Default_mode -> None
  | Default_host -> Some (Sessions, "Tool host")
  | Default_directory -> Some (Sessions, "Starting directory")
  | Fallback_models -> Some (Sessions, "Fallback models")
  | Budget -> Some (Sessions, "Budget")
  | Providers -> Some (Labs, "Labs")
  | Drafting_model -> Some (Models, "Drafting")
  | Approval_model -> Some (Models, "Approvals")
  | Naming_model -> Some (Models, "Naming")
  | Summary_model -> Some (Models, "Summaries")
  | Mask -> Some (Models, "Mask old tool outputs")
  | Auto_resume -> Some (Sessions, "Resume after a usage limit")
  | Memory -> Some (Memory, "Use memory")
  | Memory_note_limit -> Some (Memory, "Max note size")
  | Memory_total_limit -> Some (Memory, "Max notes")
  | Memory_notes -> Some (Memory, "Your notes")
  | About_you -> Some (About_you, "About you")
  | Instructions_by_model ->
    Some (Custom_instructions, "Let the model change them")
  | Instructions -> Some (Custom_instructions, "Your instructions")
  | Mcp -> Some (Mcp, "MCP servers")
  | Git_hosts -> Some (Git_hosting, "Git hosting")
  | Engines -> Some (Engines, "Agent CLIs")
  | Model_creator -> Some (Model_creator, "Model creator")
  | Credentials -> Some (Credentials, "Credentials")
  | Admin -> Some (Admin, "Backups")
  | Nix_store -> Some (Nix_store, "Nix store")
  | Account -> Some (Account, "Account")
;;

let superuser_only = function
  | Admin | Credentials | Nix_store -> true
  | _ -> false
;;

let composer_only = function
  | Engines -> true
  | _ -> false
;;

let to_string t =
  String.lowercase (Sexp.to_string (sexp_of_t t))
  |> String.tr ~target:'_' ~replacement:'-'
;;
