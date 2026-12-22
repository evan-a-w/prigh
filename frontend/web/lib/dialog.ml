open! Core
open! Import

module Picker_kind = struct
  type t =
    | Models
    | Thinking
    | Login
    | Logout
    | Verbosity
    | Engines of { switch : bool }
    | Confirm_tools
    | Modes
    | Fork of Entry.t list
    | Rewind of Entry.t list
    | Tree
    | Hosts
    | Users
    | Accounts
    | Logins of { noun : string } (** what its rows are, for its filter *)
    | Skills
    | Snippets
    | Reminders
    | Mcp of Mcp_list.t
    | Jump
    | Trim of Trim.Point.t list
    | Delete_message of Message_point.t list
    | Trim_after of Message_point.t list
    | Worktrees of Worktree.Listing.t
    | Themes
    | Accents
    | Compaction_models
    | Generate_models
    | Approval_models
    | Naming_models
    | Adapter_logins of string
    | Defaults of New_default.Picker.t
    | Attach
    | Menu of Context_menu.t
  [@@deriving sexp_of, equal]
end

module Control_options = struct
  type t =
    { setting : Control_setting.t
    ; kind : Picker_kind.t
    ; picker : Picker.t
    }
  [@@deriving sexp_of, equal]
end

module Delete_target = struct
  type t =
    | Sessions of string list
    | Archived
  [@@deriving sexp_of, equal]
end

module Inspector = struct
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

  let live t =
    t.pending
    || (Option.is_none t.error
        && Option.exists t.detail ~f:(fun d -> d.job.running))
  ;;
end

type t =
  | Picker of
      { kind : Picker_kind.t
      ; picker : Picker.t
      }
  | Popover of
      { chip : Chip.t
      ; picker : Picker.t
      }
  | Filter of Filter_menu.t
  | Review_pick of Review_picker.t
  | Help
  | Rename of string
  | Delete of Delete_target.t
  | Login of Login_flow.t
  | Auth of Auth_status.t list
  | Hotkeys
  | Settings
  | Scoped_models of
      { picker : Picker.t
      ; checked : String.Set.t
      }
  | Prompt of Prompt.t
  | Rewind_confirm of
      { id : string
      ; text : string
      }
  | Trim_confirm of
      { point : Trim.Point.t
      ; busy : bool
      ; error : string option
      }
  | Trim_after_confirm of
      { point : Message_point.t
      ; busy : bool
      ; error : string option
      }
  | Create_dir of
      { target : Dir_change.Target.t
      ; path : string
      ; busy : bool
      ; error : string option
      }
  | Session of Session_stats.t
  | Text of
      { title : string
      ; text : string
      }
  | Permissions of
      { rules : string
      ; hint : string
      }
  | Pasted of int
  | Inspector of Inspector.t
  | Automations of Automation_form.t
  | Mcp_tools of Mcp_server.t
  | Mcp_sign_in of
      { source : string
      ; server : string
      ; url : string option
      ; error : string option
      }
  | Loading of string
  | Diff of Git_diff.t
  | Pulls of Pull_requests.t
  | Pull of Pr_page.t
  | Pr_create of Pr_create.t
  | Pr_checked_out of
      { number : int
      ; checkout : Pr_checkout.t
      }
  | Forge_host of
      { input : string
      ; error : string option
      }
  | Login_label of
      { title : string
      ; command : string
      ; input : string
      ; error : string option
      }
  | New_worktree of New_worktree.t
  | Remove_worktree of
      { worktree : Worktree.t
      ; repo : string option
        (** its repository when not the session's: removed from the tree *)
      ; force : bool
      ; busy : bool
      ; error : string option
      }
  | Nix_gc_confirm of Nix_generations.t
  | Import_login_confirm of
      { import : Adapter_login.Import.t
      ; busy : bool
      ; error : string option
      }
  | Annotate of Annotate.t
  | Temporary_menu
  | Leave_temporary
  | Control of
      { root : Control_centre.t
      ; options : Control_options.t option
      }
[@@deriving sexp_of, equal]

let per_session = function
  | Popover _
  | Filter _
  | Review_pick _
  | Rename _
  | Prompt _
  | Rewind_confirm _
  | Trim_confirm _
  | Trim_after_confirm _
  | Create_dir _
  | Session _
  | Text _
  | Permissions _
  | Pasted _
  | Inspector _
  | Automations _
  | Mcp_tools _
  | Mcp_sign_in _
  | Loading _
  | Diff _
  | Pulls _
  | Pull _
  | Pr_create _
  | Pr_checked_out _
  | New_worktree _
  | Remove_worktree _
  | Picker
      { kind =
          ( Fork _
          | Rewind _
          | Tree
          | Hosts
          | Skills
          | Mcp _
          | Modes
          | Jump
          | Trim _
          | Delete_message _
          | Trim_after _ )
      ; _
      }
  | Annotate _ | Temporary_menu | Leave_temporary | Control _
  | Picker { kind = Snippets | Reminders | Worktrees _ | Menu _; _ } -> true
  | Picker
      { kind =
          ( Models
          | Thinking
          | Login
          | Logout
          | Verbosity
          | Engines _
          | Confirm_tools
          | Users
          | Accounts
          | Logins _
          | Themes
          | Accents
          | Compaction_models
          | Generate_models
          | Approval_models
          | Naming_models
          | Adapter_logins _
          | Defaults _
          | Attach )
      ; _
      }
  | Help
  | Hotkeys
  | Settings
  | Scoped_models _
  | Delete _
  | Login _
  | Auth _
  | Forge_host _
  | Login_label _
  | Nix_gc_confirm _ -> false
  | Import_login_confirm _ -> false
;;
