open! Core
open! Import

(** The modal dialog that owns the keyboard (tool confirmations and the
    model's questions are separate: they queue up and show above it). *)

module Picker_kind : sig
  type t =
    | Models
    | Thinking
    | Login (** item ids are [provider method] *)
    | Logout
    | Verbosity
    | Engines of { switch : bool }
    (** [/new] (a new session's engine) or [/engine] (this session's
        adapter); item ids are [Deployed_engines.Choice.key]s *)
    | Confirm_tools
    | Modes (** item ids are [Session_mode.label]s *)
    | Fork of Entry.t list (** item ids are entry ids *)
    | Rewind of Entry.t list
    | Tree
    | Hosts (** item ids are host ids *)
    | Users (** act as one ([/setusr]) *)
    | Accounts (** the account menu: see [App] for the item ids *)
    | Logins of { noun : string } (** what its rows are, for its filter *)
    (** a provider's logins ([/accounts]): item ids are slash commands, run
        when picked; one ending in a space asks for a label ([Login_label]) *)
    | Skills (** item ids are skill names *)
    | Snippets (** item ids are snippet names *)
    | Reminders (** the session's ([/remind]); item ids are their names *)
    | Mcp of Mcp_list.t (** item ids are [Mcp_servers.id]s *)
    | Jump (** item ids are [Jump.Target.to_string]s *)
    | Trim of Trim.Point.t list
    (** [/trim]: where to trim the context before; item ids are
        [Trim.Point.before]s *)
    | Delete_message of Message_point.t list
    (** [/delete]: a message to delete; item ids are
        [Message_point.message]s *)
    | Trim_after of Message_point.t list
    (** [/trim after]: where to trim the context after; item ids are
        [Message_point.message]s *)
    | Worktrees of Worktree.Listing.t (** item ids are their paths *)
    | Themes (** item ids are [Theme.Name.to_string]s *)
    | Accents (** item ids are [Theme.Accent.to_string]s *)
    | Compaction_models
    (** [/compaction model]: model keys, or [off] (the conversation's) *)
    | Generate_models
    (** [/generate-model]: model keys, or [off] (the session's) *)
    | Approval_models
    (** [/approval-model]: model keys, or [off] (the session's) *)
    | Naming_models
    (** [/naming model]: model keys, or [off] (the drafting model's) *)
    | Adapter_logins of string
    (** [/adapters login ADAPTER]: item ids are login refs, or [own] *)
    | Defaults of New_default.Picker.t
    (** the settings' New sessions: model keys, or host ids; the first item
        ([builtin]) goes back to the built-in *)
    | Attach (** the composer's +: item ids are [files] and [image] *)
    | Menu of Context_menu.t
    (** a session's or worktree's context menu; item ids are
        [Context_menu.Item.id]s *)
  [@@deriving sexp_of, equal]
end

module Control_options : sig
  (** A setting's values in the control centre, a level down from its root. *)
  type t =
    { setting : Control_setting.t
    ; kind : Picker_kind.t (** its picker's: a choice sets it as there *)
    ; picker : Picker.t
    }
  [@@deriving sexp_of, equal]
end

module Delete_target : sig
  type t =
    | Sessions of string list (** paths *)
    | Archived (** every session shown as archived, when confirmed *)
  [@@deriving sexp_of, equal]
end

module Inspector : sig
  type t =
    { id : string
    ; agent_id : string option
    ; seq : int
    ; requested : Time_ns.t
    ; pending : bool
    ; detail : Job_detail.t option
    ; error : string option
    }
  [@@deriving sexp_of, equal]

  val live : t -> bool
end

type t =
  | Picker of
      { kind : Picker_kind.t
      ; picker : Picker.t
      }
  | Popover of
      { chip : Chip.t
      ; picker : Picker.t
      } (** a composer chip's menu, over the chip *)
  | Filter of Filter_menu.t
  (** the transcript filter's menu, under its button in the chat's top
      corner *)
  | Review_pick of Review_picker.t
  (** the review page's menu of what to review or compare with, over its
      button *)
  | Help
  | Rename of string
  | Delete of Delete_target.t
  | Login of Login_flow.t
  | Auth of Auth_status.t list
  | Hotkeys
  | Settings
  (** [/settings]: notifications, the transcript, tool confirmation, the
      account, providers and keys *)
  | Scoped_models of
      { picker : Picker.t
      ; checked : String.Set.t (** model keys *)
      }
  | Prompt of Prompt.t
  | Rewind_confirm of
      { id : string
      ; text : string
      }
  | Trim_confirm of
      { point : Trim.Point.t
      ; busy : bool (** trimming: waiting for the backend *)
      ; error : string option
      } (** trim the context before [point]? *)
  | Trim_after_confirm of
      { point : Message_point.t
      ; busy : bool (** trimming: waiting for the backend *)
      ; error : string option
      } (** trim the context after [point]? *)
  | Create_dir of
      { target : Dir_change.Target.t
      ; path : string (** absolute, on the target's host *)
      ; busy : bool (** creating: waiting for the backend *)
      ; error : string option
      } (** a missing directory given to [/cd] or [/host]: create it? *)
  | Session of Session_stats.t
  | Text of
      { title : string
      ; text : string
      }
  | Permissions of
      { rules : string (** the mode and the rules *)
      ; hint : string
      }
  (** [/permissions]: the calls smart mode remembered, from the state, come
      between the two, each with a way to forget it *)
  | Pasted of int (** the composer's pasted text: view, insert, remove *)
  | Inspector of Inspector.t
  | Automations of Automation_form.t
  | Mcp_tools of Mcp_server.t (** a ready server's tools *)
  | Mcp_sign_in of
      { source : string
      ; server : string
      ; url : string option (** the sign-in page, once the backend gave it *)
      ; error : string option
      } (** [/mcp]'s sign-in to a remote server *)
  | Loading of string
  (** the title of a dialog waiting for its list from the backend *)
  | Diff of Git_diff.t (** [/diff] *)
  | Pulls of Pull_requests.t (** [/pr]: the repository's pull requests *)
  | Pull of Pr_page.t (** one of them *)
  | Pr_create of Pr_create.t (** [/pr new] *)
  | Pr_checked_out of
      { number : int
      ; checkout : Pr_checkout.t
      } (** [/pr checkout N] done: work there? *)
  | Forge_host of
      { input : string
      ; error : string option
      } (** [/login forgejo]: which host? *)
  | Login_label of
      { title : string
      ; command : string (** the label typed is appended and it is run *)
      ; input : string
      ; error : string option
      } (** a login's label: adding one, or renaming it *)
  | New_worktree of New_worktree.t
  | Remove_worktree of
      { worktree : Worktree.t
      ; repo : string option
        (** its repository when not the session's: removed from the tree *)
      ; force : bool (** also with uncommitted changes ([rm -f]) *)
      ; busy : bool (** removing: waiting for the backend *)
      ; error : string option
      } (** asked before removing it *)
  | Nix_gc_confirm of Nix_generations.t
  (** [/nix-gc run DAYS|all]: delete profile generations, then collect? *)
  | Import_login_confirm of
      { import : Adapter_login.Import.t
      ; busy : bool (** moving it: waiting for the backend *)
      ; error : string option
      } (** [/adapters import]: move the host's own CLI login into prigh? *)
  | Annotate of Annotate.t (** drawing on an image *)
  | Temporary_menu (** a temporary session's: keep it, or delete it *)
  | Leave_temporary
  (** leaving a temporary session that is still working ([Model.leaving]) *)
  | Control of
      { root : Control_centre.t
      ; options : Control_options.t option
        (** a setting's values, a level down *)
      } (** the control centre (Ctrl+K) *)
[@@deriving sexp_of, equal]

(** Belongs to the session (closed when switching). *)
val per_session : t -> bool
