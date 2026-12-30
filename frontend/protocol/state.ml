open! Core

module Subagent = struct
  type t =
    { id : string
    ; task : string
    ; name : string option
    ; host : string option
    ; running : bool
    }
  [@@deriving sexp_of, equal]

  let of_json j =
    let open Or_error.Let_syntax in
    let%bind id = Json.string_field j "id" in
    let%bind task = Json.string_field j "task" in
    let%bind name = Json.string_opt_field j "name" in
    let%bind host = Json.string_opt_field j "host" in
    let%map running = Json.bool_field j "running" in
    { id; task; name; host; running }
  ;;
end

module Job = struct
  type t =
    { id : string
    ; command : string
    ; running : bool
    ; exit : string option
    }
  [@@deriving sexp_of, equal]

  let of_json j =
    let open Or_error.Let_syntax in
    let%bind id = Json.string_field j "id" in
    let%bind command = Json.string_field j "command" in
    let%bind running = Json.bool_field j "running" in
    let%map exit = Json.string_opt_field j "exit" in
    { id; command; running; exit }
  ;;
end

module Session_ancestor = struct
  type t =
    { id : string
    ; name : string
    }
  [@@deriving sexp_of, equal]

  let of_json j =
    let open Or_error.Let_syntax in
    let%bind id = Json.string_field j "id" in
    let%map name = Json.string_field j "name" in
    { id; name }
  ;;
end

module Session_node = struct
  type t =
    { id : string
    ; parent : string option
    ; name : string
    ; status : string
    ; reason : string
    }
  [@@deriving sexp_of, equal]

  let of_json j =
    let open Or_error.Let_syntax in
    let%bind id = Json.string_field j "id" in
    let%bind parent = Json.string_opt_field j "parent" in
    let%bind name = Json.string_field j "name" in
    let%bind status = Json.string_field j "status" in
    let%map reason = Json.string_field j "reason" in
    { id; parent; name; status; reason }
  ;;
end

type t =
  { session_id : string
  ; session_path : string
  ; session_name : string option
  ; session_description : string option
  ; cwd : string
  ; home : Session_home.t option
  ; git_branch : string option
  ; model : Model.t
  ; thinking : string
  ; running : bool
  ; message_count : int
  ; usage : Usage.t
  ; cost_usd : float
  ; context_tokens : int
  ; active_host : string (** [Host.id]; "backend" or a client id *)
  ; active_host_name : string option
  ; hosts : Host.t list
    (** backend first, then connected tool-capable clients *)
  ; subagents : Subagent.t list
  ; jobs : Job.t list
  ; automations : Automation.t list option [@sexp.option]
  ; budget_usd : float option
  ; goal : Goal.t option
  ; reminders : Reminder.t list
  ; session_tree : Session_node.t list [@sexp.omit_nil]
  ; session_ancestors : Session_ancestor.t list [@sexp.omit_nil]
  ; resume_at : Time_ns.t option
  ; approval_mode : Approval_mode.t
  ; plan_mode : bool
  ; no_host : string option [@sexp.option]
  ; computer_control : string option [@sexp.option]
  ; plan : Plan.t option
  ; session_rules : string list
  ; allowed_calls : string list [@sexp.list]
  ; trim : Trim.t option [@sexp.option]
  ; hidden : Hidden.t list [@sexp.list]
  ; transcript_filter : string option [@sexp.option]
  ; temporary : bool [@sexp.bool]
  ; engine : Session_engine.t [@sexp_drop_if Session_engine.is_harness]
  ; account : string option [@sexp.option]
  }
[@@deriving sexp_of, equal]

let of_json j =
  let open Or_error.Let_syntax in
  let%bind session_id = Json.string_field j "session_id" in
  let%bind automations =
    match Json.field j "automations" with
    | None -> Ok None
    | Some a -> Or_error.map (Json.list a ~f:Automation.of_json) ~f:Option.some
  in
  let%bind session_path = Json.string_field j "session_path" in
  let%bind session_name = Json.string_opt_field j "session_name" in
  let%bind session_description =
    Json.string_opt_field j "session_description"
  in
  let%bind cwd = Json.string_field j "cwd" in
  let%bind home = Session_home.field j in
  let%bind git_branch = Json.string_opt_field j "git_branch" in
  let%bind model = Json.object_field j "model" >>= Model.of_json in
  let%bind thinking = Json.string_field j "thinking" in
  let%bind running = Json.bool_field j "running" in
  let%bind message_count = Json.int_field j "message_count" in
  let%bind usage = Json.object_field j "usage" >>= Usage.of_json in
  let%bind cost_usd = Json.float_field j "cost_usd" in
  let%bind context_tokens = Json.int_field j "context_tokens" in
  let%bind active_host =
    match Json.string_field j "active_host" with
    | Ok h -> Ok h
    | Error _ -> Ok "backend"
  in
  let%bind active_host_name = Json.string_opt_field j "active_host_name" in
  let%bind hosts =
    match Json.list_field j "hosts" ~f:Host.of_json with
    | Ok hosts -> Ok hosts
    | Error _ -> Ok []
  in
  let%bind subagents =
    match Json.list_field j "subagents" ~f:Subagent.of_json with
    | Ok subagents -> Ok subagents
    | Error _ -> Ok []
  in
  let%bind jobs =
    match Json.list_field j "jobs" ~f:Job.of_json with
    | Ok jobs -> Ok jobs
    | Error _ -> Ok []
  in
  let%bind budget_usd =
    match Json.field j "budget_usd" with
    | None -> Ok None
    | Some _ -> Json.float_field j "budget_usd" >>| Option.some
  in
  let%bind goal =
    match Json.field j "goal" with
    | None -> Ok None
    | Some goal -> Goal.of_json goal >>| Option.some
  in
  let%bind reminders =
    Json.optional_list_field j "reminders" ~f:Reminder.of_json
  in
  let%bind session_ancestors =
    Json.optional_list_field j "session_ancestors" ~f:Session_ancestor.of_json
  in
  let%bind session_tree =
    Json.optional_list_field j "session_tree" ~f:Session_node.of_json
  in
  let%bind resume_at = Json.time_ms_opt_field j "resume_at_ms" in
  (* Older backends have none of these. *)
  let%bind approval_mode =
    match Json.field j "approval_mode" with
    | None -> Ok Approval_mode.Auto
    | Some mode -> Approval_mode.of_json mode
  in
  let%bind plan_mode =
    match Json.field j "plan_mode" with
    | None -> Ok false
    | Some _ -> Json.bool_field j "plan_mode"
  in
  let%bind no_host = Json.string_opt_field j "no_host" in
  let%bind computer_control = Json.string_opt_field j "computer_control" in
  let%bind plan =
    match Json.field j "plan" with
    | None -> Ok None
    | Some plan -> Or_error.map (Plan.of_json plan) ~f:Option.some
  in
  let%bind session_rules =
    Json.optional_list_field j "session_rules" ~f:Json.to_string_or_error
  in
  let%bind allowed_calls =
    Json.optional_list_field j "allowed_calls" ~f:Json.to_string_or_error
  in
  let%bind trim = Trim.field j in
  let%bind hidden = Hidden.field j in
  let%bind transcript_filter = Json.string_opt_field j "transcript_filter" in
  let%bind temporary = Json.bool_default_field j "temporary" ~default:false in
  let%bind engine = Session_engine.of_state_json j in
  let%map account = Json.string_opt_field j "account" in
  { session_id
  ; session_path
  ; session_name
  ; session_description
  ; cwd
  ; home
  ; git_branch
  ; model
  ; thinking
  ; running
  ; message_count
  ; usage
  ; cost_usd
  ; context_tokens
  ; active_host
  ; active_host_name
  ; hosts
  ; subagents
  ; jobs
  ; automations
  ; budget_usd
  ; goal
  ; reminders
  ; session_tree
  ; session_ancestors
  ; resume_at
  ; approval_mode
  ; plan_mode
  ; no_host
  ; computer_control
  ; plan
  ; session_rules
  ; allowed_calls
  ; trim
  ; hidden
  ; transcript_filter
  ; temporary
  ; engine
  ; account
  }
;;
