open! Core

type t =
  { id : int
  ; method_ : string
  ; params : (string * Json.t) list
  }
[@@deriving sexp_of]

module Method = struct
  type t =
    | List_skills
    | List_mcp of { reconnect : bool }
    | Mcp_approve of
        { source : string
        ; server : string
        }
    | Mcp_sign_in of
        { source : string
        ; server : string
        ; redirect_base : string option
        }
    | Mcp_sign_out of
        { source : string
        ; server : string
        }
    | Set_archived of
        { path : string
        ; archived : bool
        }
    | Subagent_finish of string
    | Set_hidden of bool
    | Set_pinned of
        { path : string
        ; pinned : bool
        }
    | Delete_sessions of
        { paths : string list
        ; switch_to : Switch_to.t option
        }
    | Delete_archived of { switch_to : Switch_to.t option }
    | Get_messages_page of
        { session : string
        ; before : string option
        ; from : string option
        ; limit : int
        }
    | Get_outline of { session : string }
    | Get_trim_points
    | Get_trimmed
    | Trim of { before : string }
    | Untrim
    | Get_message_points
    | Get_hidden of { entry : string }
    | Trim_after of { after : string }
    | Delete_message of { message : string }
    | Undelete
    | Restore of Hidden.t
    | Get_tool_output of
        { call_id : string
        ; agent_id : string option
        }
    | Change_dir of
        { target : Dir_change.Target.t
        ; path : string
        ; if_missing : Dir_change.If_missing.t
        }
    | Enter_worktree of string
    | Worktree_back of { main : bool }
    | Forge_status
    | Usage_limits
    | Forge_login of
        { host : string
        ; kind : string option
        ; method_ : string option
        }
    | Forge_logout of string
    | Pr_list of { state : string option }
    | Pr_view of int
    | Pr_defaults of { dir : string option }
    | Pr_create of
        { dir : string option
        ; title : string
        ; body : string
        ; base : string option
        ; head : string option
        ; draft : bool
        ; push : bool
        }
    | Pr_checkout of int
    | List_worktrees of { cwd : string option }
    | Create_worktree of
        { branch : string
        ; base : string option
        ; cwd : string option
        }
    | Remove_worktree of
        { path : string
        ; force : bool
        ; cwd : string option
        }
    | Get_review
    | Review_comment of
        { root : string
        ; path : string
        ; range : Review_comment.Range.t
        ; anchor : string
        ; text : string
        }
    | Review_reply of
        { id : string
        ; text : string
        }
    | Review_set_status of
        { id : string
        ; status : Review_comment.Status.t
        }
    | Review_delete of { id : string }
    | Review_submit of { root : string option }
    | Review_decide of
        { id : string
        ; post : int
        ; accept : bool
        }
    | Review_approve of
        { root : string option
        ; path : string
        ; hash : string
        }
    | Review_unapprove of
        { root : string option
        ; path : string
        }
    | Review_since of
        { root : string
        ; path : string option
        ; index : int option
        }
    | Fs_preview of { path : string }
    | Git_show of
        { dir : string option
        ; rev : string
        ; path : string
        }
    | Fs_write of
        { path : string
        ; text : string
        ; expected : string option
        ; review_root : string option
        }
    | Git_status of { dir : string option }
    | Git_stage of
        { dir : string option
        ; paths : string list
        ; tracked : bool
        }
    | Git_unstage of
        { dir : string option
        ; paths : string list
        }
    | Git_commit of
        { dir : string option
        ; message : string
        ; amend : bool
        ; paths : string list
        }
    | Git_push of { dir : string option }
    | Generate_text of
        { gen_id : string
        ; kind : Generated.Kind.t
        ; dir : string option
        ; base : string option
        ; task : string option
        }
    | Generate_cancel of { gen_id : string }
    | List_adapters of { refresh : bool }
    | Retry_models
    | Set_adapter of { adapter : string }
    | Set_adapter_login of
        { adapter : string
        ; login : string option
        }
    | Set_session_login of
        { adapter : string
        ; login : string option
        }
    | Import_adapter_login of
        { adapter : string
        ; host : string option
        ; confirm : bool
        }
    | Credentials_list
    | Credentials_set of
        { user : string
        ; email : string
        ; password : (string[@sexp.opaque])
        ; create : bool
        }
    | Credentials_disable_password of { user : string }
    | Credentials_pull
    | Credentials_preview of
        { source : string
        ; target : string
        }
    | Credentials_merge of
        { source : string
        ; target : string
        ; token : (string[@sexp.opaque])
        ; confirmation : string
        ; transfer_admin : bool
        }
    | Backup_status
    | Backup_now
    | Set_backup_schedule of
        { enabled : bool
        ; time : string
        }
    | Nix_store_status
    | Nix_store_gc of { delete_generations : Nix_generations.t option }
    | Get_memory
    | Save_memory of
        { id : string option
        ; title : string option
        ; text : string
        }
    | Forget_memory of { id : string }
    | Forget_allowed_call of { call : string option }
    | Set_memory_enabled of { enabled : bool }
    | Get_custom_instructions
    | Save_custom_instruction of
        { id : string option
        ; title : string option
        ; text : string
        }
    | Remove_custom_instruction of { id : string }
    | Set_custom_instructions_enabled of { enabled : bool }
    | Get_user_info
    | Set_user_info of { form : User_info.Form.t }
    | Set_user_info_field of
        { field : string
        ; value : string
        }
    | Get_mcp_settings
    | Add_mcp_servers of (string * Mcp_settings.Transport.t) list
    | Add_mcp_servers_text of { text : string }
    | Update_mcp_server of
        { name : string
        ; rename : string option
        ; transport : Mcp_settings.Transport.t
        }
    | Remove_mcp_server of { name : string }
    | Set_mcp_server_enabled of
        { name : string
        ; enabled : bool
        }
  [@@deriving sexp_of, equal]

  let name = function
    | List_skills -> "list_skills"
    | List_mcp _ -> "list_mcp"
    | Mcp_approve _ -> "mcp_approve"
    | Mcp_sign_in _ -> "mcp_signin"
    | Mcp_sign_out _ -> "mcp_signout"
    | Set_archived _ -> "set_archived"
    | Subagent_finish _ -> "subagent_finish"
    | Set_hidden _ -> "set_hidden"
    | Set_pinned _ -> "set_pinned"
    | Delete_sessions _ -> "delete_sessions"
    | Delete_archived _ -> "delete_archived"
    | Get_messages_page _ -> "get_messages_page"
    | Get_outline _ -> "get_outline"
    | Get_trim_points -> "get_trim_points"
    | Get_trimmed -> "get_trimmed"
    | Trim _ -> "trim"
    | Untrim -> "untrim"
    | Get_message_points -> "get_message_points"
    | Get_hidden _ -> "get_trimmed"
    | Trim_after _ -> "trim_after"
    | Delete_message _ -> "delete"
    | Undelete -> "undelete"
    | Restore h -> if Hidden.is_trim h then "untrim" else "undelete"
    | Get_tool_output _ -> "get_tool_output"
    | Change_dir { target = Cwd; _ } -> "set_cwd"
    | Change_dir { target = Host _; _ } -> "set_active_host"
    | Enter_worktree _ -> "set_cwd"
    | Worktree_back _ -> "worktree_back"
    | Forge_status -> "forge_status"
    | Usage_limits -> "usage_limits"
    | Forge_login _ -> "forge_login"
    | Forge_logout _ -> "forge_logout"
    | Pr_list _ -> "pr_list"
    | Pr_view _ -> "pr_view"
    | Pr_defaults _ -> "pr_defaults"
    | Pr_create _ -> "pr_create"
    | Pr_checkout _ -> "pr_checkout"
    | List_worktrees _ -> "list_worktrees"
    | Create_worktree _ -> "create_worktree"
    | Remove_worktree _ -> "remove_worktree"
    | Get_review -> "get_review"
    | Review_comment _ -> "review_comment"
    | Review_reply _ -> "review_reply"
    | Review_set_status _ -> "review_set_status"
    | Review_delete _ -> "review_delete"
    | Review_submit _ -> "review_submit"
    | Review_decide _ -> "review_decide"
    | Review_approve _ -> "review_approve"
    | Review_unapprove _ -> "review_unapprove"
    | Review_since _ -> "review_since"
    | Fs_preview _ -> "fs_preview"
    | Git_show _ -> "git_show"
    | Fs_write _ -> "fs_write"
    | Git_status _ -> "git_status"
    | Git_stage _ -> "git_stage"
    | Git_unstage _ -> "git_unstage"
    | Git_commit _ -> "git_commit"
    | Git_push _ -> "git_push"
    | Generate_text _ -> "generate_text"
    | Generate_cancel _ -> "generate_cancel"
    | List_adapters _ -> "list_adapters"
    | Retry_models -> "retry_models"
    | Set_adapter _ -> "set_adapter"
    | Set_adapter_login _ -> "set_adapter_login"
    | Set_session_login _ -> "set_session_login"
    | Import_adapter_login _ -> "import_adapter_login"
    | Credentials_list -> "credentials_list"
    | Credentials_set _ -> "credentials_set"
    | Credentials_disable_password _ -> "credentials_disable_password"
    | Credentials_pull -> "credentials_pull"
    | Credentials_preview _ -> "credentials_preview"
    | Credentials_merge _ -> "credentials_merge"
    | Backup_status -> "backup_status"
    | Backup_now -> "backup_now"
    | Set_backup_schedule _ -> "set_backup_schedule"
    | Nix_store_status -> "nix_store_status"
    | Nix_store_gc _ -> "nix_store_gc"
    | Get_memory -> "get_memory"
    | Save_memory _ -> "save_memory"
    | Forget_memory _ -> "forget_memory"
    | Forget_allowed_call _ -> "forget_allowed_call"
    | Set_memory_enabled _ -> "set_memory_enabled"
    | Get_custom_instructions -> "get_custom_instructions"
    | Save_custom_instruction _ -> "save_custom_instruction"
    | Remove_custom_instruction _ -> "remove_custom_instruction"
    | Set_custom_instructions_enabled _ -> "set_custom_instructions_enabled"
    | Get_user_info -> "get_user_info"
    | Set_user_info _ | Set_user_info_field _ -> "set_user_info"
    | Get_mcp_settings -> "get_mcp_settings"
    | Add_mcp_servers _ | Add_mcp_servers_text _ -> "add_mcp_servers"
    | Update_mcp_server _ -> "update_mcp_server"
    | Remove_mcp_server _ -> "remove_mcp_server"
    | Set_mcp_server_enabled _ -> "set_mcp_server_enabled"
  ;;

  let dir_param = function
    | None -> []
    | Some dir -> [ "dir", Json.str dir ]
  ;;

  let paths_param paths = [ "paths", `Array (List.map paths ~f:Json.str) ]

  let cwd_param = function
    | None -> []
    | Some cwd -> [ "cwd", Json.str cwd ]
  ;;

  let root_param = function
    | None -> []
    | Some root -> [ "root", Json.str root ]
  ;;

  let params = function
    | List_skills
    | List_mcp { reconnect = false }
    | Forge_status
    | Usage_limits
    | Get_review
    | Backup_status
    | Backup_now
    | Nix_store_status
    | Get_memory
    | Get_custom_instructions
    | Get_user_info
    | Get_mcp_settings
    | Get_trim_points
    | Get_trimmed
    | Untrim
    | Get_message_points
    | Undelete -> []
    | Credentials_list | Credentials_pull -> []
    | Credentials_set { user; email; password; create } ->
      [ "user", Json.str user
      ; "email", Json.str email
      ; "password", Json.str password
      ; "create", Json.bool create
      ]
    | Credentials_disable_password { user } -> [ "user", Json.str user ]
    | Credentials_preview { source; target } ->
      [ "source", Json.str source; "target", Json.str target ]
    | Credentials_merge { source; target; token; confirmation; transfer_admin }
      ->
      [ "source", Json.str source
      ; "target", Json.str target
      ; "token", Json.str token
      ; "confirmation", Json.str confirmation
      ; "transfer_admin", Json.bool transfer_admin
      ]
    | Nix_store_gc { delete_generations = None } -> []
    | Set_backup_schedule { enabled; time } ->
      [ "enabled", Json.bool enabled; "time", Json.str time ]
    | List_adapters { refresh = false } -> []
    | List_adapters { refresh = true } -> [ "refresh", Json.bool true ]
    | Retry_models -> []
    | Set_adapter { adapter } -> [ "adapter", Json.str adapter ]
    | Set_adapter_login { adapter; login }
    | Set_session_login { adapter; login } ->
      [ "adapter", Json.str adapter
      ; "login", Option.value_map login ~default:`Null ~f:Json.str
      ]
    | Import_adapter_login { adapter; host; confirm } ->
      [ "adapter", Json.str adapter ]
      @ Option.value_map host ~default:[] ~f:(fun h -> [ "host", Json.str h ])
      @ if confirm then [ "confirm", Json.bool true ] else []
    | Save_memory { id; title; text } -> Memory.save_params ?id ?title text
    | Forget_memory { id } -> Memory.forget_params ~id
    | Forget_allowed_call { call = Some call } -> [ "call", Json.str call ]
    | Forget_allowed_call { call = None } -> [ "all", Json.bool true ]
    | Set_memory_enabled { enabled } -> Memory.set_enabled_params enabled
    | Save_custom_instruction { id; title; text } ->
      Custom_instructions.save_params ?id ?title text
    | Remove_custom_instruction { id } -> Custom_instructions.remove_params ~id
    | Set_custom_instructions_enabled { enabled } ->
      Custom_instructions.set_enabled_params enabled
    | Set_user_info { form } -> User_info.set_params form
    | Set_user_info_field { field; value } ->
      User_info.set_field_params ~field value
    | Add_mcp_servers servers ->
      [ ( "servers"
        , Json.obj
            (List.map servers ~f:(fun (name, transport) ->
               name, Mcp_settings.Transport.to_json transport)) )
      ]
    | Add_mcp_servers_text { text } -> [ "text", Json.str text ]
    | Update_mcp_server { name; rename; transport } ->
      [ "name", Json.str name ]
      @ Option.value_map rename ~default:[] ~f:(fun r ->
        [ "rename", Json.str r ])
      @ [ "config", Mcp_settings.Transport.to_json transport ]
    | Remove_mcp_server { name } -> [ "name", Json.str name ]
    | Set_mcp_server_enabled { name; enabled } ->
      [ "name", Json.str name; "enabled", Json.bool enabled ]
    | Nix_store_gc { delete_generations = Some _ as generations } ->
      [ "delete_generations", Nix_generations.to_json generations ]
    | Review_submit { root = None } -> []
    | Review_submit { root = Some root } -> [ "root", Json.str root ]
    | Review_comment { root; path; range; anchor; text } ->
      [ "root", Json.str root
      ; "path", Json.str path
      ; "first", Json.int range.first
      ; "last", Json.int range.last
      ]
      @ Review_comment.Range.params range
      @ [ "anchor", Json.str anchor; "text", Json.str text ]
    | Review_reply { id; text } -> [ "id", Json.str id; "text", Json.str text ]
    | Review_set_status { id; status } ->
      [ "id", Json.str id
      ; "status", Json.str (Review_comment.Status.to_string status)
      ]
    | Review_delete { id } -> [ "id", Json.str id ]
    | Review_decide { id; post; accept } ->
      [ "id", Json.str id; "post", Json.int post; "accept", Json.bool accept ]
    | Review_approve { root; path; hash } ->
      root_param root @ [ "path", Json.str path; "hash", Json.str hash ]
    | Review_unapprove { root; path } ->
      root_param root @ [ "path", Json.str path ]
    | Fs_preview { path } -> [ "path", Json.str path ]
    | Review_since { root; path; index } ->
      [ "root", Json.str root ]
      @ Option.value_map path ~default:[] ~f:(fun p -> [ "path", Json.str p ])
      @ Option.value_map index ~default:[] ~f:(fun i -> [ "index", Json.int i ])
    | Git_show { dir; rev; path } ->
      Option.value_map dir ~default:[] ~f:(fun d -> [ "dir", Json.str d ])
      @ Git_diff.show_params ~rev ~path
    | Fs_write { path; text; expected; review_root } ->
      [ "path", Json.str path; "text", Json.str text ]
      @ Option.value_map expected ~default:[] ~f:(fun e ->
        [ "expected", Json.str e ])
      @ Option.value_map review_root ~default:[] ~f:(fun r ->
        [ "review_root", Json.str r ])
    | List_worktrees { cwd = None } -> []
    | List_worktrees { cwd = Some cwd } -> [ "cwd", Json.str cwd ]
    | List_mcp { reconnect = true } -> [ "reconnect", Json.bool true ]
    | Mcp_approve { source; server } | Mcp_sign_out { source; server } ->
      [ "source", Json.str source; "server", Json.str server ]
    | Mcp_sign_in { source; server; redirect_base } ->
      [ "source", Json.str source; "server", Json.str server ]
      @ Option.value_map redirect_base ~default:[] ~f:(fun b ->
        [ "redirect_base", Json.str b ])
    | Set_archived { path; archived } ->
      [ "path", Json.str path; "archived", Json.bool archived ]
    | Subagent_finish id -> [ "id", Json.str id ]
    | Set_hidden hidden -> [ "hidden", Json.bool hidden ]
    | Set_pinned { path; pinned } ->
      [ "path", Json.str path; "pinned", Json.bool pinned ]
    | Delete_sessions { paths; switch_to } ->
      ("paths", `Array (List.map paths ~f:Json.str))
      :: Switch_to.params switch_to
    | Delete_archived { switch_to } -> Switch_to.params switch_to
    | Get_messages_page { session; before; from; limit } ->
      [ "session", Json.str session ]
      @ Option.value_map before ~default:[] ~f:(fun b ->
        [ "before", Json.str b ])
      @ Option.value_map from ~default:[] ~f:(fun f -> [ "from", Json.str f ])
      @ [ "limit", Json.int limit ]
    | Get_outline { session } -> [ "session", Json.str session ]
    | Trim { before } -> [ "before", Json.str before ]
    | Get_hidden { entry } -> [ "entry", Json.str entry ]
    | Trim_after { after } -> [ "after", Json.str after ]
    | Delete_message { message } -> [ "message", Json.str message ]
    | Restore h -> [ "entry", Json.str h.entry ]
    | Get_tool_output { call_id; agent_id } ->
      [ "call_id", Json.str call_id ]
      @ Option.value_map agent_id ~default:[] ~f:(fun a ->
        [ "agent_id", Json.str a ])
    | Change_dir { target; path; if_missing } ->
      let if_missing =
        match if_missing with
        | Fail -> []
        | Ask | Create ->
          [ "if_missing", Dir_change.If_missing.to_json if_missing ]
      in
      (match target with
       | Cwd -> [ "path", Json.str path ]
       | Host { id; name = _ } -> [ "host", Json.str id; "cwd", Json.str path ])
      @ if_missing
    | Enter_worktree path ->
      [ "path", Json.str path; "worktree", Json.bool true ]
    | Worktree_back { main } -> if main then [ "main", Json.bool true ] else []
    | Forge_login { host; kind; method_ } ->
      [ "host", Json.str host ]
      @ Option.value_map kind ~default:[] ~f:(fun k -> [ "kind", Json.str k ])
      @ Option.value_map method_ ~default:[] ~f:(fun m ->
        [ "method", Json.str m ])
    | Forge_logout host -> [ "host", Json.str host ]
    | Pr_list { state } ->
      Option.value_map state ~default:[] ~f:(fun s -> [ "state", Json.str s ])
    | Pr_view number | Pr_checkout number -> [ "number", Json.int number ]
    | Pr_defaults { dir } -> dir_param dir
    | Pr_create { dir; title; body; base; head; draft; push } ->
      dir_param dir
      @ [ "title", Json.str title; "body", Json.str body ]
      @ Option.value_map base ~default:[] ~f:(fun b -> [ "base", Json.str b ])
      @ Option.value_map head ~default:[] ~f:(fun h -> [ "head", Json.str h ])
      @ [ "draft", Json.bool draft; "push", Json.bool push ]
    | Create_worktree { branch; base; cwd } ->
      [ "branch", Json.str branch ]
      @ Option.value_map base ~default:[] ~f:(fun b -> [ "base", Json.str b ])
      @ cwd_param cwd
    | Remove_worktree { path; force; cwd } ->
      [ "path", Json.str path ]
      @ (if force then [ "force", Json.bool true ] else [])
      @ cwd_param cwd
    | Git_status { dir } | Git_push { dir } -> dir_param dir
    | Git_stage { dir; paths; tracked } ->
      dir_param dir
      @ paths_param paths
      @ if tracked then [ "tracked", Json.bool true ] else []
    | Git_unstage { dir; paths } -> dir_param dir @ paths_param paths
    | Git_commit { dir; message; amend; paths } ->
      dir_param dir
      @ [ "message", Json.str message ]
      @ (if amend then [ "amend", Json.bool true ] else [])
      @ if List.is_empty paths then [] else paths_param paths
    | Generate_text { gen_id; kind; dir; base; task } ->
      [ "gen_id", Json.str gen_id
      ; "kind", Json.str (Generated.Kind.to_string kind)
      ]
      @ dir_param dir
      @ Option.value_map base ~default:[] ~f:(fun b -> [ "base", Json.str b ])
      @ Option.value_map task ~default:[] ~f:(fun t -> [ "task", Json.str t ])
    | Generate_cancel { gen_id } -> [ "gen_id", Json.str gen_id ]
  ;;
end

let create ~id method_ =
  { id; method_ = Method.name method_; params = Method.params method_ }
;;

let to_json { id; method_; params } =
  Json.obj
    [ "id", Json.int id; "method", Json.str method_; "params", Json.obj params ]
;;

let to_line t = Json.to_string (to_json t)
