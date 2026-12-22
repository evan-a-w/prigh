open! Core
open! Import

module Queued = struct
  type t =
    { text : string (** as typed *)
    ; expanded : string option
      (** what the model gets instead: a skill's or a command's prompt *)
    ; source : Injected.Source.t option
    ; attachments : string list
    ; chat_files : (string * string) list
    ; pasted : string list
    ; images : Image.t list
    ; client : Client_kind.t option
    ; ui_action : Ui_action.t option
    }
  [@@deriving sexp_of]
end

module Pending_confirm = struct
  type t =
    { call_id : string
    ; agent_id : string option
    ; name : string
    ; summary : string
    ; rules : string list
    ; kind : Confirm_kind.t
    }
  [@@deriving sexp_of]

  let key ~call_id ~agent_id =
    match agent_id with
    | None -> call_id
    | Some agent -> agent ^ "/" ^ call_id
  ;;
end

module Confirm_answer = struct
  type t =
    | Allow
    | Always
    | Deny of string option
  [@@deriving sexp_of]
end

module Pending_question = struct
  type t =
    { call_id : string
    ; questions : User_question.t list
    ; deadline : float option
    }
  [@@deriving sexp_of]
end

(* A confirmation as the agent keeps it: [recheck] says whether the call
   would now run without asking (after a rule or mode change). *)
module Waiting_confirm = struct
  type t =
    { pending : Pending_confirm.t
    ; resolver : Confirm_answer.t Promise.u
    ; recheck : unit -> bool
    }
end

(* A verdict of the approval model, shared by the calls whose requests are
   the same: started for every call of a turn at once, and kept for the
   session ([judge]). *)
module Judgement = struct
  type t = (Approval_judge.Verdict.t, string) Result.t Promise.t
end

module Host = struct
  type t =
    { id : string
    ; name : string
    ; cwd : string
    ; session_id : string option
    ; session_name : string option
    ; home : string option [@sexp.option]
    ; exec_input : bool [@sexp.bool]
    ; git_location : bool [@sexp.bool]
    ; computer : Computer_info.t option [@sexp.option]
    }
  [@@deriving sexp_of, equal]

  let backend_id = "backend"
end

module State = struct
  type t =
    { session_id : string
    ; session_path : string
    ; session_name : string option
    ; session_description : string option
    ; cwd : string
    ; git_branch : string option
    ; model : Model.t
    ; account : Account_ref.t option
    ; thinking : Thinking.t
    ; running : bool
    ; message_count : int
    ; usage : Usage.t
    ; cost_usd : float
    ; context_tokens : int
    ; active_host : string
    ; active_host_name : string option
    ; hosts : Host.t list
    ; subagents : Background_tasks.Summary.t list
    ; jobs : Background_tasks.Summary.t list
    ; budget_usd : float option
    ; goal : Goal.t option
    ; goal_max_continuations : int
    ; reminders : Reminder.t list
    ; reminder_stops : int
    ; resume_at : float option
    ; approval_mode : Approval_mode.t
    ; plan_mode : bool
    ; chat_mode : bool
    ; no_host : string option
    ; computer_control : string option
    ; plan : Plan.t option
    ; session_rules : string list
    ; allowed_calls : string list
    ; home : Session.Home.t option
    ; trim : Session.Trim.t option [@sexp.option]
    ; hidden : Session.Hidden.t list [@sexp.list]
    ; transcript_filter : string option [@sexp.option]
    ; temporary : bool [@sexp.bool]
    ; engine : Engine_choice.t [@sexp_drop_if Engine_choice.is_harness]
    ; antigravity_login : Account_ref.t option [@sexp.option]
    ; capabilities : Capabilities.t
          [@sexp_drop_if
            fun c ->
              Sexp.equal
                (Capabilities.sexp_of_t c)
                (Capabilities.sexp_of_t Capabilities.harness)]
    ; unavailable : string option [@sexp.option]
    }
  [@@deriving sexp_of]
end

module Session_stats = struct
  type t =
    { message_count : int
    ; turns : int
    ; tool_calls : (string * int) list
    ; usage : Usage.t
    ; cost_usd : float
    ; context_percent : float
    ; model_changes : int
    ; compactions : int
    ; masks : int
    ; duration_seconds : float
    ; approvals_judged : int
    ; approvals_cost_usd : float
    }
  [@@deriving sexp_of]
end

module Event = struct
  type t =
    | Loop of Agent_event.t
    | State_changed of State.t
    | Compacted of { summary : string }
    | Notice of string
    | Config_changed of Config.t
    | Review_changed of Review_state.t
    | Queue_update of
        { steer : string list
        ; follow_up : string list
        }
    | Subagent_queues of Subagent_inbox.Listing.t list
    | Tool_exec of
        { host : string
        ; session_id : string (** the session whose tool call it is *)
        ; exec_id : string
        ; call_id : string
        ; name : string
        ; arguments : Json.t
        ; cwd : string
        ; stdin : bool
          (** the process gets a stdin pipe fed by [Tool_exec_input] *)
        }
    | Tool_exec_cancel of
        { host : string
        ; exec_id : string
        }
    | Tool_exec_input of
        { host : string
        ; exec_id : string
        ; data : string
        ; close : bool (** close stdin after [data] *)
        }
  [@@deriving sexp_of]
end

module Pending_exec = struct
  type t =
    { on_output : string -> unit
    ; resolver : Tool_result.t Promise.u
    }
end

module Run = struct
  type t =
    { cancel : Cancellation.t
    ; finished : unit Promise.t
    }
end

module Completion = struct
  type t =
    { text : string
    ; model : string
    ; cost_usd : float
    }
  [@@deriving sexp_of]
end

module External_complete_fn = struct
  type t =
    adapter:Adapter_id.t
    -> model:string option
    -> purpose:External_complete.Purpose.t
    -> system:string
    -> prompt:string
    -> cwd:string
    -> cancel:Cancellation.t
    -> on_delta:(string -> unit)
    -> Adapter.Completion.t Or_error.t
end

module Resume = struct
  type t =
    { at : float
    ; cancel : Cancellation.t
    }
end

module Dependency = struct
  type t =
    { caller : Tool.Context.t
    ; inbox : Subagent_inbox.t option
    ; emit : Agent_event.t -> unit
    ; stop : unit -> bool
    ; mutable added_rev : Message.t list
    ; mutable failed : exn option
    }
end

type t =
  { dependency : Dependency.t option
  ; env : Env.t
  ; sw : Switch.t
  ; provider : Provider.t
  ; mutable runner : Runner.t option
    (** the session's engine when it is not the harness on [provider] *)
  ; mutable external_complete : External_complete_fn.t option
  ; mutable direct_available : Model.t -> bool
  ; mutable known_adapter : Adapter_id.t -> bool
  ; mutable unavailable : string option
  ; accounts : Provider_id.t -> Login_choice.t list
  ; provider_configured : Provider_id.t -> bool
  ; mutable login : Account_ref.t option
    (** the account of [model]'s provider to use ([None]: its default) *)
  ; tools : Tool.t list
  ; offered : Tool.t -> bool
  ; user_info : User_info.t option
  ; custom_instructions : Custom_instructions.t option
  ; sessions_dir : string
  ; home : string
  ; models : Model_registry.t
  ; backend_host_enabled : bool
  ; mutable session : Session.t
  ; mutable chat_uploads : Chat_upload.t
  ; mutable cwd : string
  ; mutable git_branch : string option
  ; mutable repo_asked : (string * string) option
    (** the client host and directory last asked where it is in git *)
  ; mutable model : Model.t
  ; mutable harness_model : Model.t
    (** the model prigh's own loop and aux requests use while [model] is
        an external harness's *)
  ; mutable aux_noted : bool (* told that aux requests fail *)
  ; mutable thinking : Thinking.t
  ; mutable run : Run.t option
  ; mutable busy : unit Promise.t option
  ; mutable describing : unit Promise.t option
  ; auto_describe : bool
  ; queue : Queued.t Steer_queue.t
  ; steer_signal : Eio.Condition.t
    (** broadcast whenever steering messages, deliveries, mail, reminders or
        mode notes become available during a run *)
  ; mutable subscribers : (Event.t -> unit) list
  ; mutable config : Config.t
  ; pending_confirms : Waiting_confirm.t String.Table.t
  ; judgements : Judgement.t String.Table.t
    (** the approval model's verdicts by request (see [judge]) *)
  ; mutable judge_inputs : int
    (** how many calls' {!Approval_judge.Input.t} were built, for tests *)
  ; allowed_calls : Allowed_call.t Allowed_call.Call.Table.t
    (** the session's, by call: see [remember_allowed] *)
  ; computer_consent : Computer_consent.t
  ; mutable computer_needs_reset : bool
    (** true before the first [computer] call of a run (and after control
        ends), so the helper resets its pointer watch before acting *)
  ; mutable unattended : unit -> string option
    (** why nobody can answer a computer-use consent now, if so *)
  ; pending_questions :
      (Pending_question.t * User_question.Reply.t Promise.u) String.Table.t
  ; mutable approval_mode : Approval_mode.t
  ; mutable plan_mode : bool
  ; mutable chat_mode : bool
  ; mutable session_rules : Approval_rule.t list
  ; mutable plan : Plan.t option
  ; mutable shell_seq : int
  ; mutable hosts : Host.t list
    (** every connected client able to run tools, set by the server *)
  ; mutable gone_computer : (string * Computer_info.t) option
    (** the active host's screen as it was last connected, by host id *)
  ; host_cwds : string String.Table.t
    (** where this session last was on each client host, connected or not,
        overriding [Host.cwd] *)
  ; host_homes : string String.Table.t
    (** the homes of hosts that do not say theirs ([Host.home]), asked for *)
  ; mutable backend_cwd : string (** the backend host's own cwd *)
  ; mutable active_host : string
  ; mutable active_host_name : string (** as last seen, for when it is gone *)
  ; mutable host_pinned : bool (** chosen explicitly via [set_active_host] *)
  ; mutable host_returns : float String.Map.t
    (** until when calls wait for each host that went away (see
        [set_hosts]) *)
  ; mutable hosts_changed : unit Promise.t * unit Promise.u
    (** resolved, and replaced, when the hosts or the active host change *)
  ; pending_execs : Pending_exec.t String.Table.t
  ; mutable exec_seq : int
  ; mutable client : Client_kind.t option
    (** the kind of client that sent the latest prompt, once one said *)
  ; mutable told : Told_environment.t
    (** what the model was last told, as [Session.told_environment] records
        it; the difference to now is told with the next user message *)
  ; background : Background_tasks.t
  ; questions : Session_questions.t option
  ; subagent_log : Subagent_log.t
  ; mutable subagent_engines : Subagent_spec.External.t option
  ; mcp : Mcp_hub.t option
  ; mcp_settings : Mcp_settings.t option
  ; mcp_auth : Mcp_auth.t option
    (** the backend's own servers; [None] turns MCP off on every host *)
  ; mcp_listings : Mcp_tools.Listing.t String.Table.t
    (** each tool host's latest listing (by host id), with the tools of
        servers that went down kept, so that a server down or a host away
        for a while changes no tool *)
  ; mcp_refresh : Mcp_refresh.t
  ; mutable mcp_noticed : String.Set.t
    (** MCP problems already reported, so each is told once *)
  ; max_budget_usd : float option
    (** the budget of sessions that set none, overriding the config's *)
  ; mutable goal : Goal.t option
  ; mutable review : Review_state.t (** as [Session.review] reads it *)
  ; mutable reminders : Reminder.t list
  ; reminder_tracker : Reminder.Tracker.t
  ; mutable resume : Resume.t option
    (** a run stopped by a usage limit, resuming when it resets *)
  ; mutable past_resets : int
    (** usage limits in a row whose reset time had already passed *)
  ; sleep_until : float -> unit
  ; trace_clock : Trace.Clock.t
  ; mutable tracer : Trace.t (** the session's: replaced with it *)
  ; mutable on_noted : unit -> unit
  ; mutable noted : Leftover.t list
    (** uploads, and what an earlier run of a temporary session left, see
        {!leftovers} *)
  ; mutable external_wakeup_pending : bool
    (** the live external harness woke on its own while a run was finishing *)
  ; mutable shutting_down : bool
  ; mutable engine_stop_seq : int
  }

let tracer_for ~clock ~(config : Config.t) session =
  let file =
    Trace_file.create
      ~session_path:(fun () ->
        if Session.persisted session then Some (Session.path session) else None)
      ()
  in
  Trace.create
    ~clock
    ~level:(Trace.Level.effective ~configured:config.trace)
    ~write:(Trace_file.write file)
    ()
;;

let path_messages session =
  List.filter_map (Session.active_path session) ~f:(fun (e : Session.Entry.t) ->
    match e.payload with
    | Message m -> Some m
    | _ -> None)
;;

(* The approval mode, plan mode, the session's rules and its plan, as the
   session recorded them; a session without an approval entry starts in the
   config's mode. *)
let restore_approvals t =
  (match Session.approval t.session with
   | Some { approval; plan; chat } ->
     t.approval_mode
     <- Result.ok (Approval_mode.of_string approval)
        |> Option.value ~default:t.config.approval_mode;
     t.plan_mode <- plan;
     t.chat_mode <- chat
   | None ->
     t.approval_mode <- t.config.approval_mode;
     t.plan_mode <- false;
     t.chat_mode <- false);
  Hashtbl.clear t.allowed_calls;
  List.iter (Session.allowed_calls t.session) ~f:(fun (a : Allowed_call.t) ->
    Hashtbl.set t.allowed_calls ~key:a.call ~data:a);
  t.session_rules
  <- List.filter_map (Session.allow_rules t.session) ~f:(fun rule ->
       Result.ok (Approval_rule.of_string rule));
  t.plan <- Plan.latest (path_messages t.session)
;;

(* The setting kept when [model] becomes the session's: the closest one it
   takes. A model that does not think keeps the setting for the next one
   (its requests send none). *)
let settle_thinking model thinking =
  if Model.supports_thinking model
  then Model.clamp_thinking model thinking
  else thinking
;;

let is_external m = Option.is_some (External_model.adapter m)
let direct_providers = [ Provider_id.Anthropic; Openai_codex; Openai; Deepseek ]

(* An authenticated direct model prigh can call itself, checked live
   (including shared accounts and logins added after session start). *)
let live_direct_model t =
  match
    List.find_map direct_providers ~f:(fun provider ->
      if t.provider_configured provider
      then Model.default_for provider
      else None)
  with
  | Some _ as m -> m
  | None ->
    List.find (Model_registry.models t.models) ~f:(fun m ->
      Provider_id.is_custom m.provider && t.provider_configured m.provider)
;;

(* The model of requests prigh makes itself (approval verdicts, names,
   descriptions): the session's, or while an external harness runs the
   session, prigh's own model if its provider is configured, else any live
   authenticated direct model, else [t.harness_model]. *)
let aux_model t =
  if not (is_external t.model)
  then t.model
  else if t.provider_configured t.harness_model.provider
  then t.harness_model
  else Option.value (live_direct_model t) ~default:t.harness_model
;;

let restore_settings t =
  t.goal <- Session.goal t.session;
  t.review <- Session.review t.session;
  t.reminders <- Session.reminders t.session;
  (match Session.model t.session with
   | Some (model_id, thinking) ->
     Option.iter (Model_registry.find t.models model_id) ~f:(fun m ->
       t.model <- m;
       t.harness_model <- m);
     t.thinking <- settle_thinking t.model thinking;
     t.login
     <- Option.bind (Session.account t.session) ~f:(fun id ->
          Result.ok (Account_ref.of_string id))
   | None -> t.login <- None);
  restore_approvals t
;;

let backend_host t =
  { Host.id = Host.backend_id
  ; name = Machine_name.get ()
  ; cwd = t.backend_cwd
  ; session_id = None
  ; session_name = None
  ; home = Sys.getenv "HOME"
  ; exec_input = false (* runs in this process: no messages *)
  ; git_location = true
  ; computer = None (* never the backend: only a tool host opted in *)
  }
;;

let hosts t =
  let clients =
    List.map t.hosts ~f:(fun h ->
      match Hashtbl.find t.host_cwds h.id with
      | Some cwd -> { h with cwd }
      | None -> h)
  in
  if t.backend_host_enabled then backend_host t :: clients else clients
;;

(* The screen the active host lets sessions drive ([-computer]). While the
   host is away it is still offered, so that the tools (the start of every
   request, which the prompt cache keys on) do not change when it reconnects;
   calls wait for it as other tools do. *)
let active_computer t =
  match
    List.find t.hosts ~f:(fun (h : Host.t) -> String.equal h.id t.active_host)
  with
  | Some h -> h.computer
  | None ->
    (match t.gone_computer with
     | Some (id, info) when String.equal id t.active_host -> Some info
     | Some _ | None -> None)
;;

(* The screen of tool host [host] (by id), if it runs computer use. *)
let host_computer t ~host =
  if String.equal host t.active_host
  then active_computer t
  else
    Option.bind
      (List.find t.hosts ~f:(fun (h : Host.t) -> String.equal h.id host))
      ~f:(fun h -> h.computer)
;;

(* The built-in tools, with [computer] while the active host runs it; in
   chat mode only those that need no host. *)
let own_tools t =
  let tools = List.filter t.tools ~f:t.offered in
  if t.chat_mode
  then Chat_mode.tools ~allow_local:t.backend_host_enabled tools
  else (
    match active_computer t with
    | Some info ->
      tools @ [ Tool_computer.for_screen ~native:t.config.computer_native info ]
    | None -> tools)
;;

let find_branch t ~cwd =
  if t.backend_host_enabled
  then Option.bind (Git_location.find ~cwd) ~f:(fun l -> l.branch)
  else None
;;

let active_host t = t.active_host
let subscribe t ~f = t.subscribers <- f :: t.subscribers

(* A subagent's worktree, at any depth. *)
let rec started_worktree (e : Agent_event.t) =
  match e with
  | Subagent_start { worktree = Some { host = Some _; _ }; _ } ->
    (* on another host: the session's worktrees are its active host's *)
    None
  | Subagent_start { worktree; _ } -> worktree
  | Subagent { event; _ } -> started_worktree event
  | _ -> None
;;

(* [Worktrees_changed] at any depth, with the id of the subagent whose it
   is. *)
let rec worktrees_changed ?agent (e : Agent_event.t) =
  match e with
  | Worktrees_changed { added; removed } -> Some (agent, added, removed)
  | Subagent { agent_id; event; _ } -> worktrees_changed ~agent:agent_id event
  | _ -> None
;;

let record_worktrees t ~agent ~added ~removed =
  let recorded path =
    List.exists (Session.worktrees t.session) ~f:(fun w ->
      String.equal w.path path)
  in
  List.iter added ~f:(fun (w : Session_worktree.t) ->
    if not (recorded w.path)
    then (
      let w =
        match agent, w.source with
        | Some agent, Created ->
          let task =
            Option.value_map
              (Subagent_log.find t.subagent_log agent)
              ~default:""
              ~f:(fun ((s : Subagent_log.Summary.t), _) -> s.task)
          in
          { w with source = Agent { agent; task } }
        | _ -> w
      in
      ignore (Session.add_worktree t.session w : Session.Entry.t)));
  List.iter removed ~f:(fun path ->
    if recorded path
    then ignore (Session.worktree_removed t.session ~path : Session.Entry.t))
;;

let record_told t =
  if
    not
      (Option.equal
         Told_environment.equal
         (Session.told_environment t.session)
         (Some t.told))
  then ignore (Session.set_told_environment t.session t.told : Session.Entry.t)
;;

let broadcast t (event : Event.t) =
  match event with
  | Loop e when Option.is_some (worktrees_changed e) ->
    (match t.dependency with
     | Some d -> d.emit e
     | None ->
       Option.iter (worktrees_changed e) ~f:(fun (agent, added, removed) ->
         record_worktrees t ~agent ~added ~removed))
  | Loop (Custom_instruction_set { id; instruction }) ->
    (* The model made this change: it is not told it back. *)
    t.told
    <- { t.told with
         custom_instructions =
           Custom_instruction.apply t.told.custom_instructions ~id instruction
       };
    record_told t
  | _ ->
    (match event with
     | Loop e ->
       Subagent_log.record
         t.subagent_log
         ~now:(Eio.Time.now (Eio.Stdenv.clock t.env))
         e;
       Option.iter (started_worktree e) ~f:(fun w ->
         ignore (Session.add_agent_worktree t.session w : Session.Entry.t))
     | _ -> ());
    List.iter (List.rev t.subscribers) ~f:(fun f -> f event)
;;

let session t = t.session
let background_tasks t = t.background
let messages t = Session.messages t.session
let is_running t = Option.is_some t.run
let is_busy t = is_running t || Option.is_some t.busy

(* The model named [name] (that wrote a reply), for its price. *)
let model_of t name =
  if String.equal name t.model.id || String.equal name (Model.key t.model)
  then t.model
  else Option.value (Model_registry.find t.models name) ~default:t.model
;;

(* What the reply [usage] of the model [name] cost at prigh's prices: none
   for an external harness's (a composer session's), whose reported cost
   its runner recorded as spend. *)
let reply_cost t name usage =
  if External_model.is_external name
  then 0.
  else Model.cost_usd (model_of t name) usage
;;

(* Every response in the session file (all branches, also those a compaction
   summarised), each at its own model's price, and the recorded spend of
   everything else (subagents, compactions, [btw]). *)
let session_spend t =
  let models = String.Table.create () in
  List.fold
    (Session.replies t.session)
    ~init:(Session.spend t.session)
    ~f:(fun (usage, cost) (name, u) ->
      let cost_u =
        if External_model.is_external name
        then 0.
        else (
          let model =
            Hashtbl.find_or_add models name ~default:(fun () -> model_of t name)
          in
          Model.cost_usd model u)
      in
      Usage.add usage u, cost +. cost_u)
;;

let spent_usd t = snd (session_spend t)

let budget t =
  match Session.budget t.session with
  | Some usd -> usd
  | None -> Option.first_some t.max_budget_usd t.config.max_budget_usd
;;

let money usd = Float.to_string_hum ~decimals:2 usd

(* Why no further turn may start: the session's budget is spent. *)
let budget_exhausted t =
  match budget t with
  | Some budget ->
    let spent = spent_usd t in
    if Float.( >= ) spent budget
    then
      Some
        (sprintf
           "the session's budget of $%s is spent ($%s so far): /budget %s \
            raises it, /budget off removes it"
           (money budget)
           (money spent)
           (Int.to_string (Float.iround_up_exn (spent +. budget))))
    else None
  | None -> None
;;

let chat_hint = "or talk without one in chat mode (/mode chat)"

let no_host_message =
  "no tool host connected: connect one with `prigh tool-host -connect ...` or \
   a TUI, then pick it with /host, "
  ^ chat_hint
;;

(* Why a message cannot run on a tool host now, if so: none is connected,
   or the session's went away and is not expected back. *)
let no_host t =
  let connected =
    List.exists (hosts t) ~f:(fun h -> String.equal h.id t.active_host)
  in
  let returning =
    match Map.find t.host_returns t.active_host with
    | Some until -> Float.( < ) (Eio.Time.now (Eio.Stdenv.clock t.env)) until
    | None -> false
  in
  if connected || returning
  then None
  else if String.is_empty t.active_host
  then Some no_host_message
  else
    Some
      (sprintf
         "tool host %S is not connected: /host picks another, %s"
         (if String.is_empty t.active_host_name
          then t.active_host
          else t.active_host_name)
         chat_hint)
;;

let describe_allowed t =
  Allowed_call.describe ~host_name:(fun id ->
    match List.find (hosts t) ~f:(fun h -> String.equal h.id id) with
    | Some host -> host.name
    | None -> id)
;;

(* A session naming an engine this prigh does not know is shown as the
   harness's; [unavailable] says why it cannot run. *)
let engine_choice t =
  Session.engine t.session
  |> Result.ok
  |> Option.value ~default:Engine_choice.harness
;;

let antigravity_login t =
  Option.bind (Session.antigravity_login t.session) ~f:(fun login ->
    Result.ok (Account_ref.of_string login))
;;

let set_antigravity_login t login =
  if not (Option.equal Account_ref.equal (antigravity_login t) login)
  then
    Session.set_antigravity_login
      t.session
      (Option.map login ~f:Account_ref.to_string)
;;

let default_known_adapter : Adapter_id.t -> bool = function
  | Codex | Claude -> true
  | Acp name -> Option.is_some (Acp_agent.find_known name)
  | Backend (Codex | Claude) -> true
  | Backend (Acp "antigravity") ->
    Option.is_some (Acp_agent.find_known "antigravity")
  | Backend _ | Prigh -> false
;;

(* The session's active external harness adapter, if any. *)
let active_external_adapter t : Adapter_id.t option =
  match engine_choice t with
  | { engine = Composer
    ; adapter = Some ((Codex | Claude | Acp _ | Backend _) as adapter)
    } -> Some adapter
  | _ -> External_model.adapter t.model
;;

(* The session's default model for naming and drafting: on an external harness
   with no direct HTTP provider configured, route to the session's active
   external engine (letting it pick a fast model). *)
let session_aux_model t =
  match active_external_adapter t with
  | Some adapter
    when Option.is_some t.external_complete
         && not (t.direct_available t.harness_model) ->
    External_model.model
      ~adapter:(Adapter_id.to_string adapter)
      External_model.default_id
  | _ -> aux_model t
;;

(* Resolves a [naming_model], [generate_model] or [compaction_model] spec:
   accepts valid external harness models ([acp:antigravity/...], [codex/...],
   [claude/...]) as well as registry models. *)
let resolve_aux_model t name =
  match External_model.parse_spec name with
  | None -> Model_registry.resolve t.models name
  | Some (Error _ as e) -> e
  | Some (Ok (adapter, id)) ->
    if not (t.known_adapter adapter)
    then (
      match Adapter_id.inner adapter with
      | Acp a -> Or_error.error_string (Engines.unknown_acp a)
      | Codex | Claude | Prigh | Backend _ ->
        Or_error.errorf "unknown adapter %S" (Adapter_id.to_string adapter))
    else (
      let adapter_name = Adapter_id.to_string adapter in
      if String.equal id External_model.default_id
      then
        Ok
          (External_model.model ~adapter:adapter_name External_model.default_id)
      else (
        let known_models =
          match active_external_adapter t with
          | Some active when Adapter_id.equal active adapter ->
            Option.bind t.runner ~f:Runner.models
          | Some _ | None -> None
        in
        match
          External_model.resolve ~adapter:adapter_name ~models:known_models id
        with
        | Error _ as e -> e
        | Ok resolved_id ->
          Ok (External_model.model ~adapter:adapter_name resolved_id)))
;;

(* A session that cannot run here (its engine is not deployed) can only be
   read: nothing would put what it does in its harness's thread. *)
let runner_capabilities t =
  match t.runner, t.unavailable with
  | Some runner, _ -> Runner.capabilities runner
  | None, Some _ -> Capabilities.none
  | None, None -> Capabilities.harness
;;

(* The harness's own description of [m] (its name, levels), once it listed
   its models. *)
let listed t (m : Model.t) =
  Option.bind t.runner ~f:Runner.models
  |> Option.bind
       ~f:
         (List.find ~f:(fun (l : Model.t) ->
            Provider_id.equal l.provider m.provider && String.equal l.id m.id))
  |> Option.value_map ~default:m ~f:(fun (l : Model.t) ->
    { m with
      name = l.name
    ; thinking_levels = l.thinking_levels
    ; can_disable_thinking = l.can_disable_thinking
    ; context_window =
        (if m.context_window > 0 then m.context_window else l.context_window)
    })
;;

(* A composer session's model is its harness's: the one it runs (an
   {!External_model}), else (before the harness listed its models) the one
   that wrote its latest reply, else the placeholder. *)
let shown_model t =
  match engine_choice t with
  | _ when is_external t.model && not (External_model.is_placeholder t.model) ->
    listed t t.model
  | { engine = Composer; adapter = Some adapter } ->
    let prefix = Adapter_id.to_string adapter ^ "/" in
    let placeholder =
      if is_external t.model
      then listed t t.model
      else
        listed
          t
          (External_model.pending ~adapter:(Adapter_id.to_string adapter))
    in
    (match
       List.rev (Session.replies t.session)
       |> List.find_map ~f:(fun (name, _) -> String.chop_prefix name ~prefix)
     with
     | Some name when not (String.equal name External_model.default_id) ->
       let models =
         Option.value (Option.bind t.runner ~f:Runner.models) ~default:[]
       in
       (match
          List.find models ~f:(fun (m : Model.t) ->
            String.equal m.id name || External_model.same_model m.name name)
        with
        | Some m -> listed t m
        | None -> { placeholder with id = name; name })
     | _ -> placeholder)
  | _ -> t.model
;;

(* How full the session's record says its context is, when its runner
   has not said: for an external harness, no more than its messages since
   it last compacted, as what its last reply reported may sum a turn's
   requests. *)
let recorded_context_tokens t =
  let reported = Session.context_tokens t.session in
  if not (is_external t.model)
  then reported
  else (
    let estimate = Session.agent_context_estimate t.session in
    if reported = 0 then estimate else Int.min reported estimate)
;;

let state t =
  let messages = messages t in
  let assistant_usage, assistant_cost = session_spend t in
  let usage = assistant_usage in
  let context_tokens =
    (* An external harness says how full its context is. *)
    match Option.bind t.runner ~f:(fun r -> (Runner.context r).tokens) with
    | Some tokens -> tokens
    | None -> recorded_context_tokens t
  in
  { State.session_id = Session.id t.session
  ; session_path = Session.path t.session
  ; session_name = Session.name t.session
  ; session_description = Session.description t.session
  ; cwd = t.cwd
  ; git_branch = t.git_branch
  ; model = shown_model t
  ; account = (if is_external t.model then None else t.login)
  ; thinking = t.thinking
  ; running = is_running t
  ; message_count = List.length messages
  ; usage
  ; cost_usd = assistant_cost
  ; context_tokens
  ; active_host = t.active_host
  ; active_host_name =
      (match
         List.find (hosts t) ~f:(fun h -> String.equal h.id t.active_host)
       with
       | Some host -> Some host.name
       | None ->
         Option.some_if
           (not (String.is_empty t.active_host_name))
           t.active_host_name)
  ; hosts = hosts t
  ; subagents = Background_tasks.summaries t.background ~kind:Subagent
  ; jobs = Background_tasks.summaries t.background ~kind:Job
  ; budget_usd = budget t
  ; goal = t.goal
  ; goal_max_continuations = t.config.goal_max_continuations
  ; reminders = t.reminders
  ; reminder_stops = Reminder.Tracker.stops t.reminder_tracker
  ; resume_at = Option.map t.resume ~f:(fun r -> r.at)
  ; approval_mode = t.approval_mode
  ; plan_mode = t.plan_mode
  ; chat_mode = t.chat_mode
  ; no_host = no_host t
  ; computer_control =
      Option.map (Computer_consent.granted t.computer_consent) ~f:(fun id ->
        match List.find (hosts t) ~f:(fun h -> String.equal h.id id) with
        | Some host -> host.name
        | None -> t.active_host_name)
  ; plan = t.plan
  ; session_rules = List.map t.session_rules ~f:Approval_rule.to_string
  ; allowed_calls =
      Hashtbl.data t.allowed_calls
      |> List.map ~f:(describe_allowed t)
      |> List.sort ~compare:String.compare
  ; home = Session.home t.session
  ; trim = Session.trim t.session
  ; hidden = Session.hidden t.session
  ; transcript_filter = Session.transcript_filter t.session
  ; temporary = Session.temporary t.session
  ; engine = engine_choice t
  ; antigravity_login = antigravity_login t
  ; capabilities = runner_capabilities t
  ; unavailable = t.unavailable
  }
;;

let state_changed t = broadcast t (State_changed (state t))

let queued_texts t =
  let texts kind =
    List.map (Steer_queue.items t.queue kind) ~f:(fun (q : Queued.t) -> q.text)
  in
  texts Steer, texts Follow_up
;;

let queue_update t =
  let steer, follow_up = queued_texts t in
  broadcast t (Queue_update { steer; follow_up })
;;

let signal_steer t = Eio.Condition.broadcast t.steer_signal

(* ---- approvals, plan mode and questions --------------------------------- *)

let record_approval t =
  ignore
    (Session.set_approval
       t.session
       ~mode:(Approval_mode.to_string t.approval_mode)
       ~plan:t.plan_mode
       ~chat:t.chat_mode
     : Session.Entry.t)
;;

(* Confirmations whose call would now run without asking (a rule was added,
   the mode changed) are allowed. *)
let recheck_confirms t =
  Hashtbl.filter t.pending_confirms ~f:(fun (w : Waiting_confirm.t) ->
    w.recheck ())
  |> Hashtbl.iteri ~f:(fun ~key ~data:(w : Waiting_confirm.t) ->
    Hashtbl.remove t.pending_confirms key;
    Promise.resolve w.resolver Confirm_answer.Allow)
;;

let environment t =
  { Told_environment.host = (if t.chat_mode then "" else t.active_host)
  ; cwd = (if t.chat_mode then "" else t.cwd)
  ; tools =
      List.map (Tools.for_model t.model (own_tools t)) ~f:Tool.name
      |> List.dedup_and_sort ~compare:String.compare
  ; plan_mode = t.plan_mode && not t.chat_mode
  ; chat_mode = t.chat_mode
  ; client = Some (Option.value t.client ~default:Other)
  ; user_info = Option.bind t.user_info ~f:User_info.text
  ; custom_instructions =
      Option.value_map
        t.custom_instructions
        ~default:[]
        ~f:Custom_instructions.for_model
  }
;;

(* A session from before [told] was recorded starts from its environment as
   loaded: whatever it was not told then is lost. *)
let restore_told t =
  t.told
  <- (match Session.told_environment t.session with
      | Some told -> told
      | None ->
        { (environment t) with
          client = None
        ; user_info = None
        ; custom_instructions = []
        });
  t.client <- t.told.client
;;

(* Before a change, so that a session that has not recorded what the model
   was told yet (a new or an old one) still tells it after being loaded
   again. Before the system prompt is built only plan mode can need telling:
   the prompt describes the rest. *)
let environment_changed t =
  if
    Option.is_some (Session.system_prompt t.session)
    || not (Bool.equal t.plan_mode t.told.plan_mode)
  then record_told t
;;

let tell t told =
  t.told <- told;
  record_told t
;;

(* Entering chat mode wakes the calls waiting for a host that went away
   (they are refused now: see [await_host]) and ends control of a screen. *)
let switch_mode ?approval ?plan ?chat t =
  let approval = Option.value approval ~default:t.approval_mode in
  let plan = Option.value plan ~default:t.plan_mode in
  let chat = Option.value chat ~default:t.chat_mode in
  if
    not
      (Approval_mode.equal approval t.approval_mode
       && Bool.equal plan t.plan_mode
       && Bool.equal chat t.chat_mode)
  then (
    let entering_chat = chat && not t.chat_mode in
    t.approval_mode <- approval;
    t.plan_mode <- plan;
    t.chat_mode <- chat;
    if entering_chat
    then (
      ignore (Computer_consent.revoke t.computer_consent : bool);
      let _, resolver = t.hosts_changed in
      t.hosts_changed <- Promise.create ();
      Promise.resolve resolver ());
    environment_changed t;
    record_approval t;
    recheck_confirms t;
    signal_steer t;
    state_changed t)
;;

(* The notes for the model when chat or plan mode changed since it was last
   told. *)
let mode_notes t =
  let now = environment t in
  match
    Told_environment.mode_notes ~told:t.told now ~host_name:t.active_host_name
  with
  | [] -> []
  | notes ->
    tell t (Told_environment.told_modes ~told:t.told now);
    notes
;;

(* [None]: the run was cancelled; [Some (Error after)]: unanswered within
   [timeout] (seconds). *)
let confirm
      ?(kind = Confirm_kind.Tool)
      ?timeout
      t
      (context : Tool.Context.t)
      ~name
      ~summary
      ~rules
      ~recheck
  =
  let call_id = context.call_id in
  let agent_id = context.agent_id in
  let key = Pending_confirm.key ~call_id ~agent_id in
  let rules = List.map rules ~f:Approval_rule.to_string in
  let promise, resolver = Promise.create () in
  Hashtbl.set
    t.pending_confirms
    ~key
    ~data:
      { Waiting_confirm.pending =
          { Pending_confirm.call_id; agent_id; name; summary; rules; kind }
      ; resolver
      ; recheck
      };
  broadcast
    t
    (Loop (Tool_confirm { call_id; agent_id; name; summary; rules; kind }));
  let answered () = Ok (Promise.await promise) in
  let wait =
    match timeout with
    | None -> answered
    | Some after ->
      let at = Eio.Time.now (Eio.Stdenv.clock t.env) +. after in
      fun () ->
        Fiber.first answered (fun () ->
          t.sleep_until at;
          (* An answer that came in meanwhile still counts. *)
          match Hashtbl.find t.pending_confirms key with
          | Some w when phys_equal w.resolver resolver -> Error after
          | Some _ | None -> answered ())
  in
  (* Also when the waiting fiber is cancelled (its turn ended): the
     frontends would show the dialog for good otherwise. *)
  let done_ () =
    (match Hashtbl.find t.pending_confirms key with
     | Some w when phys_equal w.resolver resolver ->
       Hashtbl.remove t.pending_confirms key
     | Some _ | None -> ());
    broadcast t (Loop (Tool_confirm_done { call_id; agent_id }))
  in
  Exn.protect ~finally:done_ ~f:(fun () ->
    Trace.span "approval_wait" (fun () ->
      Cancellation.protect context.cancel ~f:wait))
;;

let respond_confirm ?agent_id t ~call_id (answer : Confirm_answer.t) =
  let key = Pending_confirm.key ~call_id ~agent_id in
  match Hashtbl.find t.pending_confirms key with
  | None -> Or_error.errorf "no pending confirmation for tool call %S" call_id
  | Some w ->
    Hashtbl.remove t.pending_confirms key;
    (match answer with
     | Always ->
       let added =
         List.filter_map w.pending.rules ~f:(fun rule ->
           match Approval_rule.of_string rule with
           | Ok rule
             when not (List.mem t.session_rules rule ~equal:Approval_rule.equal)
             -> Some rule
           | Ok _ | Error _ -> None)
       in
       List.iter added ~f:(fun rule ->
         ignore
           (Session.add_allow_rule
              t.session
              ~rule:(Approval_rule.to_string rule)
            : Session.Entry.t));
       t.session_rules <- t.session_rules @ added;
       Promise.resolve w.resolver answer;
       recheck_confirms t;
       if not (List.is_empty added) then state_changed t
     | Allow | Deny _ -> Promise.resolve w.resolver answer);
    Ok ()
;;

let ask_user t ~cancel ~call_id ~timeout_seconds questions =
  let timeout =
    User_question.timeout
      ~config:(Config.ask_user_timeout t.config)
      ~requested:timeout_seconds
  in
  let deadline =
    Option.map timeout ~f:(fun after ->
      Eio.Time.now (Eio.Stdenv.clock t.env) +. after)
  in
  let promise, resolver = Promise.create () in
  Hashtbl.set
    t.pending_questions
    ~key:call_id
    ~data:({ Pending_question.call_id; questions; deadline }, resolver);
  broadcast t (Loop (Ask_user { call_id; questions; deadline }));
  let answered () = Promise.await promise in
  let wait =
    match timeout, deadline with
    | Some after, Some at ->
      fun () ->
        Fiber.first answered (fun () ->
          t.sleep_until at;
          (* An answer that came in meanwhile still counts. *)
          match Hashtbl.find t.pending_questions call_id with
          | Some (_, r) when phys_equal r resolver ->
            User_question.Reply.Timed_out after
          | Some _ | None -> answered ())
    | _ -> answered
  in
  let forget () =
    match Hashtbl.find t.pending_questions call_id with
    | Some (_, r) when phys_equal r resolver ->
      Hashtbl.remove t.pending_questions call_id
    | Some _ | None -> ()
  in
  let reply =
    match
      Trace.span
        "ask_user_wait"
        ~attrs:[ "questions", Int (List.length questions) ]
        (fun () -> Cancellation.protect cancel ~f:wait)
    with
    | None -> User_question.Reply.Cancelled
    | Some reply -> reply
    | exception exn ->
      (* Its fiber was cancelled (the turn ended): the frontends would show
         the question for good otherwise. *)
      forget ();
      broadcast t (Loop (Ask_user_done { call_id; timed_out = false }));
      raise exn
  in
  forget ();
  let timed_out =
    match reply with
    | Timed_out _ -> true
    | Answered _ | Declined | Cancelled | Unavailable _ -> false
  in
  broadcast t (Loop (Ask_user_done { call_id; timed_out }));
  (match reply with
   | Timed_out after ->
     broadcast
       t
       (Notice
          (sprintf
             "the question was not answered within %s; the agent carries on \
              without it"
             (User_question.duration_hum after)))
   | Answered _ | Declined | Cancelled | Unavailable _ -> ());
  reply
;;

let answer_question t ~call_id (reply : User_question.Reply.t) =
  match Hashtbl.find t.pending_questions call_id with
  | None ->
    Or_error.errorf
      "no pending question for tool call %S: it was answered or withdrawn"
      call_id
  | Some ({ questions; _ }, resolver) ->
    let checked =
      match reply with
      | Answered answers -> User_question.check_answers questions answers
      | Declined | Cancelled | Timed_out _ | Unavailable _ -> Ok ()
    in
    Or_error.map checked ~f:(fun () ->
      Hashtbl.remove t.pending_questions call_id;
      Promise.resolve resolver reply)
;;

let pending_questions t =
  Hashtbl.data t.pending_questions
  |> List.map ~f:fst
  |> List.sort ~compare:(fun (a : Pending_question.t) b ->
    String.compare a.call_id b.call_id)
;;

let track_plan t (event : Agent_event.t) =
  match event with
  | Tool_end { call; result }
    when String.equal call.name Plan.tool_name && not result.is_error ->
    (match
       Or_error.bind
         (Content.Tool_call.parse_arguments call)
         ~f:Plan.of_arguments
     with
     | Ok plan ->
       t.plan <- plan;
       state_changed t
     | Error _ -> ())
  | _ -> ()
;;

let config t = t.config

let cancel_resume_timer t =
  Option.iter t.resume ~f:(fun r ->
    t.resume <- None;
    Session.set_resume_at t.session None;
    Cancellation.cancel r.cancel)
;;

let adopt_config t (config : Config.t) =
  let naming_changed =
    not
      (Option.equal String.equal config.naming_model t.config.naming_model
       && Option.equal
            String.equal
            config.generate_model
            t.config.generate_model)
  in
  t.config <- config;
  if naming_changed then t.aux_noted <- false;
  Trace.set_level t.tracer (Trace.Level.effective ~configured:config.trace);
  broadcast t (Config_changed config);
  if (not config.resume_on_limit_reset) && Option.is_some t.resume
  then (
    cancel_resume_timer t;
    broadcast
      t
      (Notice
         "automatic resume after a usage limit is off (/resume on): the run \
          stays stopped; send a message to carry on");
    state_changed t)
;;

(* Fallback models are stored as keys, so a name or prefix that resolves
   now keeps meaning the same model. *)
(* A host is named as [/host] names it (its id, else its name), and stored
   by id, which stays the same across its reconnects. *)
let resolve_default_host t name =
  let hosts = hosts t in
  match
    Option.first_some
      (List.find hosts ~f:(fun h -> String.equal h.id name))
      (List.find hosts ~f:(fun h -> String.Caseless.equal h.name name))
  with
  | Some h -> Ok h.id
  | None ->
    Or_error.errorf
      "default_host: no connected tool host is called %S; %s"
      name
      (match hosts with
       | [] -> "none is connected (start prigh or prigh tool-host there)"
       | hosts ->
         "connected: "
         ^ String.concat
             ~sep:", "
             (List.map hosts ~f:(fun h ->
                if String.equal h.id Host.backend_id
                then sprintf "%s (the backend)" h.name
                else h.name)))
;;

let set_config ?(session_mode = true) t (config : Config.t) =
  let open Or_error.Let_syntax in
  let%bind fallback_models =
    List.map config.fallback_models ~f:(fun name ->
      Model_registry.resolve t.models name
      |> Or_error.map ~f:Model.key
      |> Result.map_error ~f:(fun e ->
        Error.createf "fallback_models: %s" (Error.to_string_hum e)))
    |> Or_error.all
  in
  let%bind generate_model =
    match config.generate_model with
    | None -> Ok None
    | Some name ->
      resolve_aux_model t name
      |> Or_error.map ~f:(fun m -> Some (Model.key m))
      |> Result.map_error ~f:(fun e ->
        Error.createf "generate_model: %s" (Error.to_string_hum e))
  in
  let%bind compaction_model =
    match config.compaction_model with
    | None -> Ok None
    | Some name ->
      resolve_aux_model t name
      |> Or_error.map ~f:(fun m -> Some (Model.key m))
      |> Result.map_error ~f:(fun e ->
        Error.createf "compaction_model: %s" (Error.to_string_hum e))
  in
  let%bind naming_model =
    match config.naming_model with
    | None -> Ok None
    | Some name ->
      resolve_aux_model t name
      |> Or_error.map ~f:(fun m -> Some (Model.key m))
      |> Result.map_error ~f:(fun e ->
        Error.createf "naming_model: %s" (Error.to_string_hum e))
  in
  let%bind approval_model =
    match config.approval_model with
    | None -> Ok None
    | Some name ->
      Model_registry.resolve t.models name
      |> Or_error.map ~f:(fun m -> Some (Model.key m))
      |> Result.map_error ~f:(fun e ->
        Error.createf "approval_model: %s" (Error.to_string_hum e))
  in
  let%bind default_host =
    match config.default_host with
    | None -> Ok None
    | Some name when Option.equal String.equal t.config.default_host (Some name)
      -> Ok (Some name)
    | Some name -> Or_error.map (resolve_default_host t name) ~f:Option.some
  in
  let%bind computer_stop_keybind =
    match config.computer_stop_keybind with
    | None -> Ok None
    | Some s ->
      Config.validate_computer_stop_keybind s
      |> Or_error.map ~f:Option.some
      |> Or_error.tag ~tag:"computer_stop_keybind"
  in
  let computer_monitor =
    Option.bind config.computer_monitor ~f:(fun s ->
      let trimmed = String.strip s in
      Option.some_if (not (String.is_empty trimmed)) trimmed)
  in
  let config =
    { config with
      fallback_models =
        List.stable_dedup fallback_models ~compare:String.compare
    ; generate_model
    ; compaction_model
    ; naming_model
    ; approval_model
    ; default_host
    ; computer_stop_keybind
    ; computer_monitor
    }
  in
  let on_backend =
    Option.value_map
      config.default_host
      ~default:true
      ~f:(String.equal Host.backend_id)
  in
  let%bind () =
    match config.default_cwd with
    | Some dir when not (Filename.is_absolute (Tool.expand_home dir)) ->
      Or_error.errorf "default_cwd: %s must be absolute (or start with ~/)" dir
    | Some dir
      when on_backend
           && t.backend_host_enabled
           && (not (Option.equal String.equal t.config.default_cwd (Some dir)))
           && not (Sys_unix.is_directory_exn (Tool.expand_home dir)) ->
      Or_error.errorf
        "default_cwd: %s is not a directory on the backend (%s)"
        dir
        (Machine_name.get ())
    | Some _ | None -> Ok ()
  in
  let%map () = Config.save ~home:t.home config in
  let mode_changed =
    not
      (Approval_mode.equal config.approval_mode t.config.approval_mode
       && Bool.equal config.default_chat_mode t.config.default_chat_mode)
  in
  adopt_config t config;
  (* [/confirm MODE] changes the default and the session at once. *)
  if session_mode && mode_changed
  then
    switch_mode t ~approval:config.approval_mode ~chat:config.default_chat_mode
;;

let save_as_default t =
  Or_error.bind (Config.load ~home:t.home) ~f:(fun config ->
    let model = Some (Model.key t.model) in
    let thinking = Some t.thinking in
    set_config
      t
      (if t.chat_mode
       then { config with chat_model = model; chat_thinking = thinking }
       else { config with default_model = model; default_thinking = thinking }))
;;

(* ---- tool hosts ------------------------------------------------------- *)

let find_host t id = List.find (hosts t) ~f:(fun h -> String.equal h.id id)

let hosts_changed t =
  let _, resolver = t.hosts_changed in
  t.hosts_changed <- Promise.create ();
  Promise.resolve resolver ()
;;

let active_host_connected t = Option.is_some (find_host t t.active_host)

(* A tool host predating a tool answers that it does not know it. *)
let older_host_note (host : Host.t) ~name (result : Tool.Result.t) =
  if
    result.is_error
    && String.equal result.text (sprintf "unknown host tool %S" name)
  then
    Tool.Result.error
      (sprintf
         "%s: tool host %S runs an older prigh without it; update prigh there \
          and restart its TUI or tool-host"
         result.text
         host.name)
  else result
;;

(* What the agent has seen of files ([Seen_files]) is kept per session and
   host, so that reading a file on one host does not let it be overwritten
   on another, even when both are served by one process. *)
let seen_scope t ~host = Session.id t.session ^ "@" ^ host

(* Runs [name] on [host]: in-process when that is the backend, otherwise
   through a [Tool_exec] round trip with the client. *)
let host_exec_with_stdin
      t
      (host : Host.t)
      ?stdin
      ~cancel
      ~on_output
      ~call_id
      ~cwd
      ~name
      ~arguments
      ()
  =
  if String.equal host.id Host.backend_id && t.backend_host_enabled
  then
    Host_ops.execute
      ~mcp:t.mcp
      ~env:t.env
      ?stdin
      ~cancel
      ~on_output
      ~cwd
      ~name
      ~arguments
      ()
  else (
    let exec_id =
      sprintf "%s/%s-%d" (Session.id t.session) call_id t.exec_seq
    in
    t.exec_seq <- t.exec_seq + 1;
    let promise, resolver = Promise.create () in
    Hashtbl.set
      t.pending_execs
      ~key:exec_id
      ~data:{ Pending_exec.on_output; resolver };
    let stdin =
      match stdin with
      | Some feed when not host.exec_input ->
        Stdin_feed.refuse
          feed
          (sprintf
             "tool host %S runs an older prigh that cannot pass input to jobs: \
              update prigh there and restart its TUI or tool-host, or start \
              the job again with its input in the command (e.g. a \
              here-document)"
             host.name);
        None
      | stdin -> stdin
    in
    let forward_input sw =
      Option.iter stdin ~f:(fun feed ->
        Fiber.fork_daemon ~sw (fun () ->
          let rec loop () =
            match Stdin_feed.take feed with
            | Data data ->
              broadcast
                t
                (Tool_exec_input
                   { host = host.id; exec_id; data; close = false });
              loop ()
            | Close ->
              broadcast
                t
                (Tool_exec_input
                   { host = host.id; exec_id; data = ""; close = true });
              `Stop_daemon
          in
          loop ()))
    in
    let completed = ref false in
    let sent = ref false in
    Exn.protect
      ~f:(fun () ->
        broadcast
          t
          (Tool_exec
             { host = host.id
             ; session_id = Session.id t.session
             ; exec_id
             ; call_id
             ; name
             ; arguments
             ; cwd
             ; stdin = Option.is_some stdin
             });
        sent := true;
        let sleep after =
          t.sleep_until (Eio.Time.now (Eio.Stdenv.clock t.env) +. after)
        in
        let result =
          Switch.run (fun sw ->
            forward_input sw;
            Cancellation.protect cancel ~f:(fun () ->
              Host_watchdog.await ~sleep ~name ~arguments (fun () ->
                Promise.await promise)))
        in
        completed := true;
        let give_up () =
          Hashtbl.remove t.pending_execs exec_id;
          broadcast t (Tool_exec_cancel { host = host.id; exec_id })
        in
        match result with
        | Some (Answer result) -> older_host_note host ~name result
        | Some (Silent after) ->
          give_up ();
          Host_watchdog.silent_result ~host_name:host.name after
        | None ->
          give_up ();
          Tool.Result.error "[cancelled]")
      ~finally:(fun () ->
        Option.iter stdin ~f:Stdin_feed.finish;
        if not !completed
        then (
          Hashtbl.remove t.pending_execs exec_id;
          if !sent
          then
            Guarded.run ~what:"cancelling remote tool exec" (fun () ->
              broadcast t (Tool_exec_cancel { host = host.id; exec_id })))))
;;

let location t =
  if String.is_empty t.active_host
  then None
  else
    Some
      ( { Session.Host.id = t.active_host
        ; name = t.active_host_name
        ; pinned = t.host_pinned
        }
      , t.cwd )
;;

(* The host is recorded with the cwd, so that the session resumes there when
   it is loaded again (evicted, or after a backend restart): see
   [restore_host]. *)
let record_location t =
  let host = Option.map (location t) ~f:fst in
  if
    not
      (String.equal (Session.cwd t.session) t.cwd
       && Option.equal Session.Host.equal (Session.host t.session) host)
  then ignore (Session.set_cwd t.session ?host ~cwd:t.cwd () : Session.Entry.t)
;;

(* Where the cwd is in git, recorded in the session for the sessions list
   ({!Session.repo}): read from the backend's own files at once (the callers
   then announce the state), asked of a client host that can tell in the
   background, once per host and directory ([notify]: its answer announces
   it). *)
let record_repo ?(notify = false) t session ~cwd repo =
  if
    String.equal (Session.cwd session) cwd
    && not
         ([%equal: Git_location.t option option]
            (Session.repo session)
            (Some repo))
  then (
    ignore (Session.set_repo session ~cwd repo : Session.Entry.t);
    if notify && phys_equal session t.session then state_changed t)
;;

let refresh_location t =
  t.git_branch <- find_branch t ~cwd:t.cwd;
  match location t with
  | None -> ()
  | Some (host, cwd) when String.equal host.id Host.backend_id ->
    if t.backend_host_enabled
    then record_repo t t.session ~cwd (Git_location.find ~cwd)
  | Some (host, cwd) ->
    let place = host.id, cwd in
    (match find_host t host.id with
     | Some host
       when host.git_location
            && not
                 (Option.equal
                    [%equal: string * string]
                    t.repo_asked
                    (Some place)) ->
       t.repo_asked <- Some place;
       let session = t.session in
       (* A daemon: a host that never answers must not keep the agent's
          switch from ending. *)
       Fiber.fork_daemon ~sw:t.sw (fun () ->
         Guarded.run ~what:"finding the session's repository" (fun () ->
           match
             Git_location.of_result
               (host_exec_with_stdin
                  t
                  host
                  ~cancel:Cancellation.never
                  ~on_output:ignore
                  ~call_id:"git_location"
                  ~cwd
                  ~name:Git_location.op
                  ~arguments:(`Object [])
                  ())
           with
           | Ok repo -> record_repo ~notify:true t session ~cwd repo
           | Error _ -> (* a host predating [$git_location] *) ());
         `Stop_daemon)
     | Some _ | None -> ())
;;

(* A session that recorded no host (or the backend's, when it is disabled)
   is where a new one would be. *)
let restore_host t =
  hosts_changed t;
  Hashtbl.clear t.host_cwds;
  Map.iteri (Session.host_cwds t.session) ~f:(fun ~key ~data ->
    if String.equal key Host.backend_id
    then t.backend_cwd <- data
    else Hashtbl.set t.host_cwds ~key ~data);
  match Session.host t.session with
  | Some host
    when t.backend_host_enabled || not (String.equal host.id Host.backend_id) ->
    t.active_host <- host.id;
    t.active_host_name <- host.name;
    t.host_pinned <- host.pinned
  | Some _ | None ->
    t.active_host <- (if t.backend_host_enabled then Host.backend_id else "");
    t.active_host_name <- "";
    t.host_pinned <- false;
    if t.backend_host_enabled then t.backend_cwd <- t.cwd
;;

let set_host_cwd t (host : Host.t) ~cwd =
  if not (String.equal t.cwd cwd)
  then (
    t.cwd <- cwd;
    environment_changed t);
  record_location t;
  refresh_location t;
  if String.equal host.id Host.backend_id
  then t.backend_cwd <- cwd
  else Hashtbl.set t.host_cwds ~key:host.id ~data:cwd
;;

let activate_host t (host : Host.t) ~cwd ~pinned =
  let host_changed = not (String.equal t.active_host host.id) in
  if host_changed
  then (
    if not (is_running t)
    then Option.iter t.runner ~f:Runner.close_on_host_change;
    environment_changed t;
    hosts_changed t;
    t.computer_needs_reset <- true;
    ignore (Computer_consent.revoke t.computer_consent : bool));
  t.active_host <- host.id;
  t.active_host_name <- host.name;
  t.host_pinned <- pinned;
  set_host_cwd t host ~cwd;
  broadcast t (Notice (sprintf "tools now run on %s in %s" host.name cwd));
  state_changed t
;;

let active_host_name t = t.active_host_name

let user_instructions t =
  System_prompt.user_sections
    ?user_info:(Option.bind t.user_info ~f:User_info.text)
    ~custom_instructions:
      (Option.value_map
         t.custom_instructions
         ~default:[]
         ~f:Custom_instructions.for_model)
    ()
;;

let host_unavailable_message t =
  if String.is_empty t.active_host
  then no_host_message
  else
    sprintf
      "waiting for tool host %S to reconnect; /host picks another"
      t.active_host_name
;;

let chat_without_host t =
  if
    (not t.chat_mode)
    && List.is_empty (hosts t)
    && Option.is_none (Session.approval t.session)
    && List.is_empty (Session.messages t.session)
  then switch_mode t ~chat:true
;;

(* Only a session made just now: one from disk, or one that already has a
   mode or a message, keeps its own. *)
let start_in_default_mode t =
  if
    t.config.default_chat_mode
    && (not t.chat_mode)
    && (not (Session.persisted t.session))
    && Option.is_none (Session.approval t.session)
    && List.is_empty (Session.messages t.session)
  then switch_mode t ~chat:true
;;

(* A session stays on its host when the host goes away, and resumes there,
   in the same cwd, when it comes back: only [set_active_host] moves it.
   Without the backend host, a session that never had a host adopts the
   first one that connects. *)
let set_hosts ?(returning = String.Map.empty) t clients =
  t.host_returns <- returning;
  hosts_changed t;
  (* Chat mode does not use the host: its comings and goings are not news. *)
  let notice text = if not t.chat_mode then broadcast t (Notice text) in
  if not (List.equal Host.equal t.hosts clients)
  then (
    let was_connected = active_host_connected t in
    Option.iter (find_host t t.active_host) ~f:(fun (h : Host.t) ->
      t.gone_computer <- Option.map h.computer ~f:(fun info -> h.id, info));
    t.hosts <- clients;
    match find_host t t.active_host, List.hd (hosts t) with
    | None, Some host when String.is_empty t.active_host ->
      activate_host t host ~cwd:host.cwd ~pinned:false
    | Some host, _ when not was_connected ->
      t.active_host_name <- host.name;
      let cwd = if String.is_empty t.cwd then host.cwd else t.cwd in
      set_host_cwd t host ~cwd;
      notice (sprintf "tools run on %s again in %s" host.name t.cwd);
      state_changed t
    | Some host, _ ->
      t.active_host_name <- host.name;
      state_changed t
    | None, _ ->
      if was_connected
      then (
        (* What is sent to a program there while it is away is lost: an
           external harness running there stops now, and the next turn starts it
           again, continuing its thread. *)
        Option.iter t.runner ~f:Runner.close_on_host_change;
        notice (host_unavailable_message t));
      state_changed t)
;;

(* Tools default to the frontend: a host attaching takes over a session that
   runs on the backend by default or has no host yet, never one whose host is
   only disconnected. *)
let prefer_host t id =
  match find_host t id with
  | None -> ()
  | Some host ->
    let take_over =
      String.is_empty t.active_host
      || ((not t.host_pinned) && String.equal t.active_host Host.backend_id)
    in
    if take_over then activate_host t host ~cwd:host.cwd ~pinned:false
;;

let tool_exec_output t ~exec_id ~chunk =
  match Hashtbl.find t.pending_execs exec_id with
  | None -> Or_error.errorf "no tool execution %S" exec_id
  | Some e ->
    e.on_output chunk;
    Ok ()
;;

let env t = t.env

let tool_exec_result t ~exec_id result =
  match Hashtbl.find t.pending_execs exec_id with
  | None -> Or_error.errorf "no tool execution %S" exec_id
  | Some e ->
    Hashtbl.remove t.pending_execs exec_id;
    Promise.resolve e.resolver result;
    Ok ()
;;

let host_exec_on t host ~cancel ~on_output ~call_id ~cwd ~name ~arguments =
  host_exec_with_stdin
    t
    host
    ~cancel
    ~on_output
    ~call_id
    ~cwd
    ~name
    ~arguments
    ()
;;

(* The host [id] (by default the active one); with [wait], one that went
   away is waited for until it comes back, its [host_returns] time passes,
   the session moves off it (the active host) or [cancel]. *)
let await_host ?id t ~wait ~cancel =
  let id = Option.value id ~default:t.active_host in
  let active = String.equal id t.active_host in
  let unavailable () =
    if active
    then host_unavailable_message t
    else (
      let known =
        List.find_map t.hosts ~f:(fun (h : Host.t) ->
          Option.some_if (String.equal h.id id) h.name)
      in
      sprintf
        "tool host %S is not connected; on_host without host lists those that \
         are"
        (Option.value known ~default:id))
  in
  let moved = host_unavailable_message t in
  let rec loop () =
    if wait && t.chat_mode
    then Error (Chat_mode.refusal "the tool host")
    else if active && not (String.equal t.active_host id)
    then Error moved
    else (
      match find_host t id, Map.find t.host_returns id with
      | Some host, _ -> Ok host
      | None, Some until
        when wait && Float.( < ) (Eio.Time.now (Eio.Stdenv.clock t.env)) until
        ->
        let changed = fst t.hosts_changed in
        (match
           Cancellation.protect cancel ~f:(fun () ->
             Fiber.first
               (fun () -> Promise.await changed)
               (fun () -> t.sleep_until until))
         with
         | Some () -> loop ()
         | None -> Error "[cancelled]")
      | None, _ -> Error (unavailable ()))
  in
  loop ()
;;

(* Runs [name] on the host [host] (default: the active one), see
   [await_host]. *)
let host_exec_by_id
      ?(wait = false)
      ?host:id
      t
      ?stdin
      ~cancel
      ~on_output
      ~call_id
      ~cwd
      ~name
      ~arguments
      ()
  =
  match await_host ?id t ~wait ~cancel with
  | Error message -> Tool.Result.error message
  | Ok host ->
    host_exec_with_stdin
      t
      host
      ?stdin
      ~cancel
      ~on_output
      ~call_id
      ~cwd
      ~name
      ~arguments
      ()
;;

let active_host_exec = host_exec_by_id ?host:None

let host_exec t ~cancel ~on_output ~call_id ~cwd ~name ~arguments =
  active_host_exec t ~cancel ~on_output ~call_id ~cwd ~name ~arguments ()
;;

let resolve_dir_on t (host : Host.t) path =
  match
    host_exec_on
      t
      host
      ~cancel:Cancellation.never
      ~on_output:ignore
      ~call_id:"cd"
      ~cwd:host.cwd
      ~name:Host_ops.resolve_dir_op
      ~arguments:(`Object [ "path", `String path ])
  with
  | { is_error = true; text; _ } -> Or_error.errorf "%s: %s" host.name text
  | { is_error = false; text; _ } -> Ok text
;;

let make_dir_on t (host : Host.t) path ~check =
  let result =
    host_exec_on
      t
      host
      ~cancel:Cancellation.never
      ~on_output:ignore
      ~call_id:"cd"
      ~cwd:host.cwd
      ~name:Dir_change.op
      ~arguments:(Dir_change.args ~path ~check)
  in
  match Dir_change.older_host result ~host:host.name ~path, result with
  | Some message, _ -> Or_error.error_string message
  | None, { is_error = true; text; _ } ->
    Or_error.errorf "%s: %s" host.name text
  | None, { is_error = false; text; _ } -> Ok text
;;

(* [~] in a path meant for [host] is its home, not the backend's. A host
   that does not say its home ([Host.home], older ones) is asked once, when
   a path needs it: its [$resolve_dir] has always expanded [~]. *)
let known_home t (host : Host.t) =
  Option.first_some host.home (Hashtbl.find t.host_homes host.id)
;;

let host_home t (host : Host.t) =
  match known_home t host with
  | Some home -> Some home
  | None ->
    (match resolve_dir_on t host "~" with
     | Ok home ->
       Hashtbl.set t.host_homes ~key:host.id ~data:home;
       Some home
     | Error _ -> None)
;;

let active_host_home t =
  if String.equal t.active_host Host.backend_id
  then Some t.home
  else Option.bind (find_host t t.active_host) ~f:(host_home t)
;;

(* Computer use always asks first, whatever the approval mode: once per
   control period ({!Computer_consent}). *)
let rec computer_consent t (context : Tool.Context.t) ~name ~summary =
  let consent = t.computer_consent in
  let host = t.active_host in
  let host_name = t.active_host_name in
  let refuse text = Some (Tool_refusal.Refused text) in
  if Computer_consent.is_granted consent ~host
  then None
  else (
    match t.unattended () with
    | Some why -> refuse (Computer_consent.unavailable ~host:host_name why)
    | None ->
      (match
         confirm
           t
           context
           ~kind:(Computer_use { host = host_name })
           ?timeout:(Config.ask_user_timeout t.config)
           ~name
           ~summary
           ~rules:[]
           ~recheck:(fun () -> Computer_consent.is_granted consent ~host)
       with
       | None -> Some Tool_refusal.Cancelled
       | Some (Error after) ->
         broadcast
           t
           (Notice (Computer_consent.timed_out_notice ~host:host_name ~after));
         refuse (Computer_consent.timed_out ~host:host_name ~after)
       | Some (Ok (Deny reason)) ->
         refuse (Computer_consent.declined ~host:host_name ~reason)
       | Some (Ok (Allow | Always)) ->
         if not (String.equal host t.active_host)
         then (* it moved to another host meanwhile: ask about that one *)
           computer_consent t context ~name ~summary
         else (
           if not (Computer_consent.is_granted consent ~host)
           then (
             Computer_consent.grant consent ~host;
             state_changed t);
           (* Other agents' actions waiting for the same consent go on. *)
           recheck_confirms t;
           None)))
;;

let end_computer_control t =
  t.computer_needs_reset <- true;
  if Computer_consent.revoke t.computer_consent then state_changed t
;;

let set_unattended t f = t.unattended <- f

let tool_hosts t =
  List.map (hosts t) ~f:(fun (h : Host.t) ->
    { Tool_on_host.Host.id = h.id
    ; name = h.name
    ; home = known_home t h
    ; active = String.equal h.id t.active_host
    ; computer = Option.is_some h.computer
    })
;;

let approval_model t =
  match t.config.approval_model with
  | None -> Ok (aux_model t)
  | Some name ->
    Model_registry.resolve t.models name
    |> Result.map_error ~f:(fun e ->
      Error.createf
        "approval_model: %s (fix it with /approval-model or in config.json)"
        (Error.to_string_hum e))
;;

(* Seconds the approval model has for a verdict before the user is asked. *)
let judge_timeout = 60.

(* The approval model's verdict on [input], shared by identical requests:
   started once and kept for the session, unless it failed. *)
let judge t ~(model : Model.t) (input : Approval_judge.Input.t) : Judgement.t =
  let key = Model.key model ^ "\n" ^ Approval_judge.prompt input in
  match Hashtbl.find t.judgements key with
  | Some judgement -> judgement
  | None ->
    if Hashtbl.length t.judgements >= 256 then Hashtbl.clear t.judgements;
    let judgement, resolver = Promise.create () in
    Hashtbl.set t.judgements ~key ~data:judgement;
    let session = t.session in
    let finish result =
      if Result.is_error result
      then
        Hashtbl.change t.judgements key ~f:(function
          | Some p when phys_equal p judgement -> None
          | other -> other);
      ignore (Promise.try_resolve resolver result : bool)
    in
    Guarded.fork
      ~sw:t.sw
      ~what:"an approval judgement"
      ~on_error:(fun exn -> finish (Error (Exn.to_string exn)))
      (fun () ->
         let at = Eio.Time.now (Eio.Stdenv.clock t.env) +. judge_timeout in
         let cancel = Cancellation.create () in
         let result =
           Fiber.first
             (fun () ->
                let verdict, usage =
                  Approval_judge.judge
                    ~cache_key:(Session.id session ^ "/approval")
                    ~provider:t.provider
                    ~model
                    ~cancel
                    input
                in
                let cost_usd = Model.cost_usd model usage in
                if Usage.total_tokens usage > 0
                then (
                  ignore
                    (Session.add_spend
                       session
                       ~purpose:Approval_judge.purpose
                       ~usage
                       ~cost_usd
                     : Session.Entry.t);
                  if phys_equal session t.session then state_changed t);
                verdict)
             (fun () ->
                t.sleep_until at;
                Cancellation.cancel cancel;
                Error (sprintf "no answer within %.0fs" judge_timeout))
         in
         finish result);
    judgement
;;

(* A call let through in smart mode is not judged again in the session:
   recorded in it, like the rules "always" adds. *)
let remember_allowed t (allowed : Allowed_call.t) =
  if not (Hashtbl.mem t.allowed_calls allowed.call)
  then (
    Hashtbl.set t.allowed_calls ~key:allowed.call ~data:allowed;
    ignore (Session.add_allowed_call t.session allowed : Session.Entry.t);
    state_changed t)
;;

let forget_allowed_calls t which =
  let forget call =
    ignore (Session.forget_allowed_call t.session call : Session.Entry.t);
    state_changed t;
    Ok ()
  in
  match which with
  | None ->
    Hashtbl.clear t.allowed_calls;
    forget None
  | Some line ->
    (match
       Hashtbl.data t.allowed_calls
       |> List.find ~f:(fun a -> String.equal (describe_allowed t a) line)
     with
     | Some a ->
       Hashtbl.remove t.allowed_calls a.call;
       forget (Some a.call)
     | None ->
       Or_error.errorf "no remembered call is %S: /permissions lists them" line)
;;

let plan_text (p : Plan.t) =
  String.concat
    ~sep:"\n"
    (Option.to_list p.explanation
     @ List.map p.steps ~f:(fun s ->
       sprintf "- [%s] %s" (Plan.Status.to_string s.status) s.step))
;;

(* What [approve] weighs about a call. *)
module Check = struct
  type t =
    { decide : unit -> Approval.Decision.t
    ; elsewhere : bool
    ; other_engine : bool
    ; held : unit -> string option
      (** why a call elsewhere or on another engine asks whatever the mode:
          the user has not permitted its host or engine *)
    ; name : string (** as the user sees it: [on_host] for a call elsewhere *)
    ; summary : string
    ; input : Approval_judge.Input.t Lazy.t
      (** only built when the approval model judges the call *)
    ; call : Allowed_call.Call.t Lazy.t
    }
end

(* Whether [json] has a [~] anywhere (a path under a home), without
   printing it. *)
let rec mentions_home : Json.t -> bool = function
  | `String s -> String.mem s '~'
  | `Object fields ->
    List.exists fields ~f:(fun (key, value) ->
      String.mem key '~' || mentions_home value)
  | `Array values -> List.exists values ~f:mentions_home
  | `Null | `False | `True | `Number _ -> false
;;

(* Whether the user has let the agent work on host [id] (named [name]) in
   this session: one of their messages names it, or they let a call there
   run (any call elsewhere they allow is remembered, {!approve_on_host}).
   Forgetting such a call takes back what it permitted, and forgetting them
   all also what the messages before it did. *)
let host_permitted t ~id ~name =
  List.exists
    (Approval_judge.user_messages (Session.messages_since_forget_all t.session))
    ~f:(Approval.names_host ~names:[ name; id ])
  || Hashtbl.exists t.allowed_calls ~f:(fun (a : Allowed_call.t) ->
    String.equal a.call.host id && String.equal a.by Allowed_call.you)
;;

(* The other engine a [subagent] call asks to run on, when it differs from
   the session's own; an unknown one is the tool's to report. *)
let other_engine t tool args =
  if String.equal (Tool.name tool) Subagent_spec.name
  then (
    match Subagent_spec.wanted_engine args, t.subagent_engines with
    | Some raw, Some ext ->
      (match Engines.resolve ext.deployed raw with
       | Ok choice when not (Engine_choice.equal choice (engine_choice t)) ->
         Some choice
       | Ok _ | Error _ -> None)
    | _ -> None)
  else None
;;

(* Whether the user has explicitly asked for [choice] in this session: one
   of their messages names it, or they let a subagent call on it run. *)
let engine_permitted t (choice : Engine_choice.t) =
  List.exists
    (Approval_judge.user_messages (Session.messages_since_forget_all t.session))
    ~f:(Approval.names_host ~names:(Engine_choice.names choice))
  || Hashtbl.exists t.allowed_calls ~f:(fun (a : Allowed_call.t) ->
    String.equal a.by Allowed_call.you
    && String.equal a.call.tool Subagent_spec.name
    &&
    match Json.parse a.call.arguments, t.subagent_engines with
    | Ok args, Some ext ->
      (match Subagent_spec.wanted_engine args with
       | Some raw ->
         (match Engines.resolve ext.deployed raw with
          | Ok c -> Engine_choice.equal c choice
          | Error _ -> false)
       | None -> false)
    | _ -> false)
;;

(* A call [on_host] runs on another host ([context.host]) asks (or, in smart
   mode, is judged) until the user permits that host ([host_permitted]),
   read-only or not and in every mode; then it follows the mode, but no
   allow rule: rules are written for the session's own host (its paths, its
   commands), so none lets a call elsewhere through and the user is not
   offered one to add; deny and ask rules still apply. *)
let check t (context : Tool.Context.t) tool args : Check.t =
  let name = Tool.name tool in
  let elsewhere =
    Option.filter context.host ~f:(fun id ->
      not (String.equal id t.active_host))
  in
  let host_id = Option.value elsewhere ~default:t.active_host in
  let host = find_host t host_id in
  (* Asking an older host for its home is only worth it for a [~] in the
     call; rules with [~] use what is known (else the backend's home). *)
  let home =
    Option.bind host ~f:(fun host ->
      if mentions_home args then host_home t host else known_home t host)
    |> Option.value_or_thunk ~default:(fun () -> Tool.expand_home "~")
  in
  let call = Approval_rule.Call.create ~home ~cwd:context.cwd ~tool:name args in
  let rules, session, cwd =
    match elsewhere with
    | None -> t.config.permissions, t.session_rules, t.cwd
    | Some _ -> { t.config.permissions with allow = [] }, [], context.cwd
  in
  let host_name =
    Option.value_map host ~default:host_id ~f:(fun (h : Host.t) -> h.name)
  in
  let diff_engine = other_engine t tool args in
  let held () =
    let host_reason =
      match elsewhere with
      | Some id when not (host_permitted t ~id ~name:host_name) ->
        Some
          (sprintf
             "runs on %s, which you haven't named in this session"
             host_name)
      | Some _ | None -> None
    in
    let engine_reason =
      match diff_engine with
      | Some choice when not (engine_permitted t choice) ->
        Some
          (sprintf
             "runs on %s, which you haven't asked for in this session"
             (Engine_choice.display_name choice))
      | Some _ | None -> None
    in
    match List.filter_opt [ host_reason; engine_reason ] with
    | [] -> None
    | reasons -> Some (String.concat ~sep:"; " reasons)
  in
  let worktrees =
    match elsewhere with
    | None ->
      List.map (Session.worktrees t.session) ~f:(fun (w : Session_worktree.t) ->
        w.path)
      |> List.dedup_and_sort ~compare:String.compare
    | Some _ -> []
  in
  let decide () =
    Approval.decide
      ~mode:t.approval_mode
      ~plan:t.plan_mode
      ~host_permitted:(Option.is_none (held ()))
      ~worktrees
      ~rules
      ~session
      ~cwd
      ~home
      ~destructive:(Tool_spec.Destructive.call tool.spec.destructive args)
      ~changes_work:(Plan_mode.changes_work ~tool:name args)
      call
  in
  let shown_name, summary =
    match elsewhere with
    | Some _ ->
      ( Tool_on_host.name
      , Agent_loop.tool_summary
          ~name:Tool_on_host.name
          (`Object
              [ "host", `String host_name; "tool", `String name; "args", args ])
      )
    | None when String.equal name Tool_computer.name ->
      ( name
      , (match Computer_action.of_json args with
         | Ok action -> "first: " ^ Computer_action.describe action
         | Error _ -> "") )
    | None when Option.is_some diff_engine ->
      let task =
        match Json.member "task" args with
        | Some (`String s) -> String.strip s
        | _ -> ""
      in
      ( name
      , if String.is_empty task
        then ""
        else sprintf "%S" (String.prefix task 80) )
    | None -> name, Agent_loop.tool_summary ~name args
  in
  let task =
    match context.agent_id, context.conversation with
    | Some _, Some conversation ->
      List.find_map conversation.messages ~f:(function
        | Message.User u -> Some (Message.User.body u)
        | Assistant _ | Tool_result _ -> None)
    | _ -> None
  in
  let name_of id =
    Option.value_map (find_host t id) ~default:id ~f:(fun (h : Host.t) ->
      h.name)
  in
  { decide
  ; elsewhere = Option.is_some elsewhere
  ; other_engine = Option.is_some diff_engine
  ; held
  ; name = shown_name
  ; summary
  ; input =
      lazy
        (t.judge_inputs <- t.judge_inputs + 1;
         { Approval_judge.Input.tool = name
         ; arguments = args
         ; host = host_name
         ; elsewhere = Option.is_some elsewhere
         ; session_host = name_of t.active_host
         ; hosts = List.map (hosts t) ~f:(fun (h : Host.t) -> h.name)
         ; cwd = context.cwd
         ; worktrees
         ; requests = Approval_judge.requests (Session.messages t.session)
         ; task
         ; goal = Option.map t.goal ~f:(fun g -> g.text)
         ; plan = Option.map t.plan ~f:plan_text
         ; plan_mode = t.plan_mode
         })
  ; call =
      lazy
        (Allowed_call.Call.create
           ~tool:name
           ~arguments:args
           ~host:host_id
           ~cwd:context.cwd)
  }
;;

(* The other calls of the turn that made [context]'s call, which run one
   after another, are judged meanwhile so that they need not wait. *)
let judge_turn t (context : Tool.Context.t) ~model =
  match context.host, context.conversation with
  | Some _, _ | None, None -> ()
  | None, Some conversation ->
    (match List.last conversation.messages with
     | Some (Message.Assistant a) ->
       List.iter
         (Message.Assistant.tool_calls a)
         ~f:(fun (call : Content.Tool_call.t) ->
           if not (String.equal call.id context.call_id)
           then (
             match
               ( List.find context.tools ~f:(fun tool ->
                   String.equal (Tool.name tool) call.name)
               , Content.Tool_call.parse_arguments call )
             with
             | Some tool, Ok args ->
               let check =
                 check t { context with call_id = call.id } tool args
               in
               (match check.decide () with
                | Judge _
                  when not (Hashtbl.mem t.allowed_calls (force check.call)) ->
                  ignore (judge t ~model (force check.input) : Judgement.t)
                | Allow | Ask _ | Judge _ | Deny _ -> ())
             | None, _ | _, Error _ -> ()))
     | Some (User _ | Tool_result _) | None -> ())
;;

let approve_on_host t : Tool.approver =
  fun context tool args ->
  let ({ decide; elsewhere; other_engine; held; name; summary; input; call }
        : Check.t)
    =
    check t context tool args
  in
  let ask ?(kind = Confirm_kind.Tool) rules =
    let summary =
      match kind, held () with
      | Tool, Some why ->
        if String.is_empty summary then why else sprintf "%s (%s)" summary why
      | (Tool | Judged _ | Computer_use _), _ -> summary
    in
    let recheck () =
      match decide () with
      | Allow -> true
      | Ask _ | Judge _ | Deny _ -> false
    in
    let rules = if elsewhere || other_engine then [] else rules in
    match confirm t context ~kind ~name ~summary ~rules ~recheck with
    | None -> Some Tool_refusal.Cancelled
    | Some (Error _) -> assert false (* no timeout *)
    | Some (Ok (Deny reason)) -> Some (Tool_refusal.Denied reason)
    | Some (Ok (Allow | Always)) ->
      (* Plan mode may have started while the user was deciding. *)
      (match decide () with
       | Deny text -> Some (Tool_refusal.Refused text)
       | Allow | Ask _ | Judge _ ->
         (* which permits its host ([host_permitted]) or engine
            ([engine_permitted]) *)
         if elsewhere || other_engine
         then
           remember_allowed
             t
             { call = force call; by = Allowed_call.you; reason = None };
         None)
  in
  let allowed ~model ~reason =
    broadcast
      t
      (Loop
         (Tool_allowed
            { call_id = context.call_id
            ; agent_id = context.agent_id
            ; model
            ; reason
            }))
  in
  (* What the user lets through after the model held it is not judged
     again; what they deny is asked about again. *)
  let ask_held ~kind rules =
    let answer = ask ~kind rules in
    (match answer, decide () with
     | None, Judge _ ->
       remember_allowed
         t
         { call = force call; by = Allowed_call.you; reason = None }
     | None, (Allow | Ask _ | Deny _) | Some _, _ -> ());
    answer
  in
  let rec decided (decision : Approval.Decision.t) =
    match decision with
    | Allow -> None
    | Deny text -> Some (Tool_refusal.Refused text)
    | Ask { rules } -> ask rules
    | Judge { rules } ->
      (match Hashtbl.find t.allowed_calls (force call) with
       | Some earlier ->
         allowed ~model:earlier.by ~reason:(Allowed_call.note earlier);
         None
       | None -> judged rules)
  and judged rules =
    match approval_model t with
    | Error e ->
      ask_held
        ~kind:
          (Judged
             { model = Option.value t.config.approval_model ~default:"?"
             ; reason = Error.to_string_hum e
             })
        rules
    | Ok model ->
      let key = Model.key model in
      judge_turn t context ~model;
      let judgement = judge t ~model (force input) in
      (match
         Trace.span "approval_judge" (fun () ->
           Cancellation.protect context.cancel ~f:(fun () ->
             Promise.await judgement))
       with
       | None -> Some Tool_refusal.Cancelled
       | Some verdict ->
         (* The mode may have changed while the model judged. *)
         (match decide () with
          | Judge _ ->
            (match verdict with
             | Ok (Allow reason) ->
               remember_allowed
                 t
                 { call = force call; by = key; reason = Some reason };
               allowed ~model:key ~reason;
               None
             | Ok (Ask reason) ->
               ask_held ~kind:(Judged { model = key; reason }) rules
             | Error why ->
               ask_held
                 ~kind:
                   (Judged
                      { model = key
                      ; reason =
                          sprintf
                            "no verdict (%s): decide yourself, or change the \
                             model with /approval-model"
                            why
                      })
                 rules)
          | other -> decided other))
  in
  if String.equal (Tool.name tool) Tool_computer.name
  then (
    (* The consent stands for the approval mode's question too: a deny rule
       or plan mode still refuses. A call on a host without it (an external
       harness keeps it served, [Injected_tools]) refuses before anyone is
       asked. *)
    match
      ( decide ()
      , host_computer t ~host:(Option.value context.host ~default:t.active_host)
      )
    with
    | Deny text, _ -> Some (Tool_refusal.Refused text)
    | (Allow | Ask _ | Judge _), None -> Some (Refused Tool_computer.off_error)
    | (Allow | Ask _ | Judge _), Some _ ->
      (match computer_consent t context ~name ~summary with
       | Some _ as refused -> refused
       | None ->
         (match decide () with
          | Deny text -> Some (Tool_refusal.Refused text)
          | Allow | Ask _ | Judge _ -> None)))
  else decided (decide ())
;;

(* The other tool host a call would start work on ([subagent]'s and
   [worktree]'s [host]), if any; an unknown one is the tool's to report. *)
let other_host t tool args =
  if
    List.mem
      [ Subagent_spec.name; Tool_worktree.name ]
      (Tool.name tool)
      ~equal:String.equal
  then (
    match Json.member "host" args with
    | Some (`String key) ->
      (match Tool_on_host.find (tool_hosts t) key with
       | Ok host when not host.active -> Some host
       | Ok _ | Error _ -> None)
    | _ -> None)
  else None
;;

let wants_external_engine t args =
  match Subagent_spec.wanted_engine args, t.subagent_engines with
  | Some raw, Some ext ->
    (match Engines.resolve ext.deployed raw with
     | Ok
         { engine = Composer
         ; adapter = Some (Codex | Claude | Acp _ | Backend _)
         } -> true
     | Ok _ | Error _ -> false)
  | _ -> false
;;

(* Chat mode refuses what needs a machine before anything is asked. *)
let approve t : Tool.approver =
  fun context tool args ->
  let name = Tool.name tool in
  if
    t.chat_mode
    && ((not (Chat_mode.allowed name))
        || (String.equal name Subagent_spec.name
            && (Subagent_spec.wants_worktree args
                || Option.is_some (Json.member "host" args)
                || wants_external_engine t args)))
  then
    Some
      (Tool_refusal.Refused
         (if Chat_mode.allowed name
          then
            "a subagent cannot have an external engine, a worktree or a tool \
             host in chat mode, which has no machine: start it without them"
          else Chat_mode.refusal name))
  else (
    (* Starting work on another host is approved as a call there: held
       until the user permits the host, which approving it does. *)
    let context =
      match other_host t tool args with
      | Some host -> { context with host = Some host.id }
      | None -> context
    in
    approve_on_host t context tool args)
;;

(* Where [path] would take the session on [host], creating it or asking
   first as [if_missing] says. *)
let change_dir_on t host path ~(if_missing : Dir_change.If_missing.t)
  : Dir_change.Outcome.t Or_error.t
  =
  match resolve_dir_on t host path, if_missing with
  | Ok cwd, _ -> Ok (Changed { cwd; created = false })
  | (Error _ as error), Fail -> error
  | Error _, Ask ->
    Or_error.map (make_dir_on t host path ~check:true) ~f:(fun path ->
      Dir_change.Outcome.Missing path)
  | Error _, Create ->
    Or_error.map (make_dir_on t host path ~check:false) ~f:(fun cwd ->
      Dir_change.Outcome.Changed { cwd; created = true })
;;

let apply_dir_change (outcome : Dir_change.Outcome.t) ~f =
  (match outcome with
   | Changed { cwd; created = _ } -> f cwd
   | Missing _ -> ());
  outcome
;;

(* Where [cwd] on [host] is in git, asked at once ([None]: the host cannot
   tell). *)
let git_location_on t (host : Host.t) ~cwd =
  if String.equal host.id Host.backend_id
  then Option.some_if t.backend_host_enabled (Git_location.find ~cwd)
  else if host.git_location
  then
    Result.ok
      (Git_location.of_result
         (host_exec_on
            t
            host
            ~cancel:Cancellation.never
            ~on_output:ignore
            ~call_id:"git_location"
            ~cwd
            ~name:Git_location.op
            ~arguments:(`Object [])))
  else None
;;

let session_host (host : Host.t) ~pinned =
  { Session.Host.id = host.id; name = host.name; pinned }
;;

(* Where the session is now, before it moves. *)
let current_place t : Worktree_home.Place.t =
  let repo =
    match Session.repo t.session, find_host t t.active_host with
    | Some repo, _ when String.equal (Session.cwd t.session) t.cwd -> Some repo
    | _, Some host -> git_location_on t host ~cwd:t.cwd
    | _, None -> None
  in
  { cwd = t.cwd; host = Option.map (location t) ~f:fst; repo }
;;

let place_on t (host : Host.t) ~pinned ~cwd : Worktree_home.Place.t =
  { cwd
  ; host = Some (session_host host ~pinned)
  ; repo = git_location_on t host ~cwd
  }
;;

(* [move] changes the directory; the home follows ({!Worktree_home}). Where
   the session is in git is only asked when it matters: a worktree switch,
   or a move with a home. *)
let moving_home t ~worktree ~to_ ~move =
  let home = Session.home t.session in
  if (not worktree) && Option.is_none home
  then move ()
  else (
    let from = current_place t in
    move ();
    let to_ : Worktree_home.Place.t = to_ () in
    let change =
      if worktree
      then Worktree_home.switch home ~from ~to_
      else Worktree_home.cd home ~from ~to_
    in
    match change with
    | Keep -> ()
    | Set home ->
      ignore (Session.set_home t.session (Some home) : Session.Entry.t)
    | Clear -> ignore (Session.set_home t.session None : Session.Entry.t))
;;

(* [render_ui]'s images are read where [fs_preview] reads them: on the
   active tool host, in the session cwd; like it, without waiting for a host
   that is away. *)
let ui_host t ~cancel =
  let read_head path ~length : (int * string, Ui_host.Problem.t) Result.t =
    match await_host t ~wait:false ~cancel with
    | _ when t.chat_mode ->
      Error
        (Host
           "this is a chat (chat mode): there is no tool host to read files on")
    | Error message -> Error (Host message)
    | Ok host ->
      let call name arguments : (Json.t, Ui_host.Problem.t) Result.t =
        let result =
          host_exec_with_stdin
            t
            host
            ~cancel
            ~on_output:ignore
            ~call_id:"render_ui"
            ~cwd:t.cwd
            ~name
            ~arguments:(`Object (("path", `String path) :: arguments))
            ()
        in
        if not result.is_error
        then
          Result.map_error (Json.parse result.text) ~f:(fun _ ->
            Ui_host.Problem.File "bad reply from the tool host")
        else if
          String.is_prefix
            result.text
            ~prefix:(sprintf "unknown host tool %S" name)
        then
          Error
            (Host
               (sprintf
                  "tool host %s runs a prigh too old to show its files: update \
                   prigh there"
                  host.name))
        else Error (File (String.strip result.text))
      in
      let open Result.Let_syntax in
      let%bind stat = call Host_files.stat_op [] in
      let%bind () =
        match Json.member "kind" stat with
        | Some (`String "file") -> Ok ()
        | Some (`String "dir") ->
          Error (Ui_host.Problem.File (path ^ " is a directory"))
        | _ -> Error (Ui_host.Problem.File (path ^ " is not a regular file"))
      in
      let%bind read =
        call
          Host_files.read_op
          [ "offset", `Number "0"; "length", `Number (Int.to_string length) ]
      in
      let bad = Ui_host.Problem.File "bad reply from the tool host" in
      let%bind size =
        match Json.member "size" read with
        | Some (`Number n) -> Result.of_option (Int.of_string_opt n) ~error:bad
        | _ -> Error bad
      in
      let%map data =
        match Json.member "data" read with
        | Some (`String data) ->
          Result.map_error (Base64.decode data) ~f:(fun _ -> bad)
        | _ -> Error bad
      in
      size, data
  in
  { Ui_host.client = (fun () -> Option.value t.client ~default:Other)
  ; read_head
  }
;;

let rec executor t : Tool.executor =
  fun context tool arguments ->
  let name = Tool.name tool in
  if t.chat_mode && tool.spec.on_host
  then
    if String.equal name Tool_web_fetch.name
    then
      executor
        t
        context
        (Tool_web_fetch.in_backend ~allow_local:t.backend_host_enabled)
        arguments
    else Tool.Result.error (Chat_mode.refusal name)
  else host_executor t context tool arguments

and host_executor t : Tool.executor =
  fun context tool arguments ->
  let host = Option.value context.host ~default:t.active_host in
  let elsewhere = not (String.equal host t.active_host) in
  let arguments =
    if Seen_files.applies_to (Tool.name tool)
    then Seen_files.with_scope arguments ~scope:(seen_scope t ~host)
    else arguments
  in
  let arguments =
    if String.equal (Tool.name tool) Tool_computer.name
    then (
      let reset = t.computer_needs_reset in
      t.computer_needs_reset <- false;
      Tool_computer.with_config
        ~stop_on_input:t.config.computer_stop_on_input
        ~stop_keybind:t.config.computer_stop_keybind
        ~monitor:t.config.computer_monitor
        ~reset
        arguments)
    else arguments
  in
  let bash = String.equal (Tool.name tool) (Tool.name Tool_bash.tool) in
  let execute () =
    Tool.execute
      tool
      { context with
        home = (fun () -> Option.bind (find_host t host) ~f:(host_home t))
      }
      arguments
  in
  if bash && Tool_bash.runs_in_backend context arguments
  then execute ()
  else (
    let run () =
      if
        (not tool.spec.on_host)
        || (String.equal host Host.backend_id && t.backend_host_enabled)
      then execute ()
      else (
        Trace.add_attrs ~under:"tool" [ "where", String "tool_host" ];
        Trace.span "host_roundtrip" ~attrs:[ "host", String host ]
        @@ fun () ->
        host_exec_by_id
          ~wait:true
          ~host
          t
          ?stdin:context.stdin
          ~cancel:context.cancel
          ~on_output:context.on_output
          ~call_id:context.call_id
          ~cwd:context.cwd
          ~name:(Tool.name tool)
          ~arguments
          ())
    in
    (* The session's worktrees are those of its active host. *)
    if bash && not elsewhere
    then
      Worktree_watch.around context ~dir:t.config.worktrees_dir ~arguments run
    else (
      let result = run () in
      (* The user took over the screen: control ends with it. *)
      if
        String.equal (Tool.name tool) Tool_computer.name
        && Computer_helper.interrupted result
      then end_computer_control t;
      result))
;;

(* AGENTS.md/CLAUDE.md come from the active host's filesystem. *)
let instructions t ~cancel ~cwd =
  Host_ops.instructions_of_result
    (host_exec
       t
       ~cancel
       ~on_output:ignore
       ~call_id:"instructions"
       ~cwd
       ~name:Host_ops.instructions_op
       ~arguments:(Host_ops.instructions_args ~home:t.home))
;;

let mcp_settings t =
  Option.value_map t.mcp_settings ~default:(`Object []) ~f:Mcp_settings.enabled
;;

let mcp_tokens t =
  Option.value_map t.mcp_auth ~default:(`Object []) ~f:Mcp_auth.tokens
;;

let mcp_call t (context : Tool.Context.t) ~source ~server ~tool arguments =
  host_exec
    t
    ~cancel:context.cancel
    ~on_output:context.on_output
    ~call_id:context.call_id
    ~cwd:context.cwd
    ~name:Host_ops.mcp_call_op
    ~arguments:
      (Host_ops.mcp_call_args
         ~home:t.home
         ~settings:(mcp_settings t)
         ~tokens:(mcp_tokens t)
         ~source
         ~server
         ~tool
         arguments)
;;

(* The active host's MCP tools, as it listed them last. *)
let mcp_tools t =
  match Hashtbl.find t.mcp_listings t.active_host with
  | Some listing -> Mcp_tools.tools listing ~call:(mcp_call t)
  | None -> []
;;

(* Built once per conversation and recorded in the session, so the prompt
   prefix stays cacheable; later cwd/host changes reach the model as notes on
   the next user message instead. *)
let tools t =
  Tools.for_model t.model (own_tools t @ if t.chat_mode then [] else mcp_tools t)
;;

let build_system_prompt
      ?(cancel = Cancellation.never)
      (now : Told_environment.t)
      t
  =
  let { Host_ops.Instructions.files; nix; skills } =
    if t.chat_mode
    then { Host_ops.Instructions.files = []; nix = false; skills = [] }
    else instructions t ~cancel ~cwd:t.cwd
  in
  (* Recorded for the conversation, the prompt's role is the engine's when it
     is built: another engine taken over later still has every tool's
     schema, with or without the list. *)
  let role : System_prompt.Role.t =
    match engine_choice t with
    | { engine = Composer; adapter = Some adapter }
      when Adapter_id.on_backend adapter -> External_backend
    | _ -> Main
  in
  System_prompt.build
    ~role
    ~chat:t.chat_mode
    ~instructions:files
    ~nix
    ~skills
    ~auto_background:(Background_tasks.auto_background t.background)
    ?user_info:now.user_info
    ?session:
      (Option.some_if
         (not (Session.temporary t.session))
         (Session.id t.session))
    ~custom_instructions:now.custom_instructions
    ~cwd:t.cwd
    ~home:t.home
    ~tools:(Tools.specs (tools t))
    ()
;;

let skills t =
  let result =
    host_exec
      t
      ~cancel:Cancellation.never
      ~on_output:ignore
      ~call_id:"skills"
      ~cwd:t.cwd
      ~name:Host_ops.instructions_op
      ~arguments:(Host_ops.instructions_args ~home:t.home)
  in
  if result.is_error
  then Error (Error.of_string result.text)
  else Ok (Host_ops.instructions_of_result result).skills
;;

(* [/skill:NAME ARGS] becomes the skill's file plus ARGS; other texts are
   sent as they are. *)
let expand_skill t text =
  match Skill.invocation text with
  | None -> Ok None
  | Some (name, args) ->
    Host_ops.skill_of_result
      (host_exec
         t
         ~cancel:Cancellation.never
         ~on_output:ignore
         ~call_id:"skill"
         ~cwd:t.cwd
         ~name:Host_ops.skill_op
         ~arguments:(Host_ops.skill_args ~home:t.home name))
    |> Or_error.map ~f:(fun (skill, body) ->
      Some (Skill.expand skill ~body ~args))
;;

let use_listing t (listing : Mcp_tools.Listing.t) =
  let previous =
    Option.value
      (Hashtbl.find t.mcp_listings t.active_host)
      ~default:Mcp_tools.Listing.empty
  in
  Hashtbl.set
    t.mcp_listings
    ~key:t.active_host
    ~data:(Mcp_tools.Listing.keep_tools listing ~previous);
  List.iter (Mcp_tools.Listing.notices listing) ~f:(fun notice ->
    if not (Set.mem t.mcp_noticed notice)
    then (
      t.mcp_noticed <- Set.add t.mcp_noticed notice;
      broadcast t (Notice notice)))
;;

(* An MCP op whose reply is a listing ([args] given the tokens). A server
   that refused the token sent is asked again once, when the token could
   be refreshed. *)
let mcp_exec t ?(cancel = Cancellation.never) name args =
  let host = t.active_host
  and cwd = t.cwd in
  let current () = String.equal host t.active_host && String.equal cwd t.cwd in
  let stale () =
    Or_error.error_string
      "the MCP host or directory changed; list servers again"
  in
  let run tokens =
    if not (current ())
    then stale ()
    else (
      let result =
        Host_ops.listing_of_result
          (host_exec
             t
             ~cancel
             ~on_output:ignore
             ~call_id:"mcp"
             ~cwd:t.cwd
             ~name
             ~arguments:(args ~tokens))
      in
      if current () then result else stale ())
  in
  let tokens = mcp_tokens t in
  match run tokens, t.mcp_auth with
  | Ok (listing : Mcp_tools.Listing.t), Some auth ->
    let sent url =
      match tokens with
      | `Object fields ->
        Option.bind
          (List.Assoc.find fields ~equal:String.equal url)
          ~f:Json.string
      | _ -> None
    in
    let renewed =
      List.filter_map listing.servers ~f:(fun server ->
        match server.status, server.url with
        | Needs_sign_in _, Some url ->
          Option.map (sent url) ~f:(fun rejected ->
            Mcp_auth.renew auth ~url ~rejected)
        | _ -> None)
    in
    if not (current ())
    then stale ()
    else if List.exists renewed ~f:Fn.id
    then run (mcp_tokens t)
    else Ok listing
  | result, _ -> result
;;

(* The host's MCP servers as of now; whether the host answered. A host that
   cannot tell (an older tool host, none connected) keeps the tools it
   listed last (calls fail while it is away): also after the session was on
   another host meanwhile. *)
let refresh_mcp t ~cancel =
  let host = t.active_host in
  match
    mcp_exec
      t
      ~cancel
      Host_ops.mcp_servers_op
      (Host_ops.mcp_servers_args
         ~home:t.home
         ~settings:(mcp_settings t)
         ~reconnect:false)
  with
  | Ok listing when String.equal host t.active_host ->
    use_listing t listing;
    true
  | Ok _ | Error _ -> false
;;

(* What the backend sends the host about MCP: a listing for other settings
   or sign-ins is out of date. *)
let mcp_config t =
  Md5.to_hex
    (Md5.digest_string
       (Json.to_string (`Array [ mcp_settings t; mcp_tokens t ])))
;;

(* Before a run: see [Mcp_refresh]. *)
let refresh_mcp_for_run t ~cancel =
  if Option.is_some t.mcp
  then
    Mcp_refresh.before_run
      t.mcp_refresh
      ~sw:t.sw
      ~host:t.active_host
      ~config:(mcp_config t)
      ~cancel
      ~refresh:(refresh_mcp t)
;;

let mcp_disabled = "MCP is off in this backend (it was started with -no-tools)"

let mcp_servers ?(reconnect = false) t =
  if Option.is_none t.mcp
  then Or_error.error_string mcp_disabled
  else
    Or_error.map
      (mcp_exec
         t
         Host_ops.mcp_servers_op
         (Host_ops.mcp_servers_args
            ~home:t.home
            ~settings:(mcp_settings t)
            ~reconnect))
      ~f:(fun listing ->
        use_listing t listing;
        listing)
;;

let mcp_settings_changed t =
  if Option.is_some t.mcp && not t.chat_mode
  then
    Mcp_refresh.start
      t.mcp_refresh
      ~sw:t.sw
      ~host:t.active_host
      ~config:(mcp_config t)
      ~refresh:(refresh_mcp t)
;;

let approve_mcp t ~source ~server =
  if Option.is_none t.mcp
  then Or_error.error_string mcp_disabled
  else
    Or_error.map
      (mcp_exec
         t
         Host_ops.mcp_approve_op
         (Host_ops.mcp_approve_args
            ~home:t.home
            ~settings:(mcp_settings t)
            ~source
            ~server))
      ~f:(fun listing ->
        use_listing t listing;
        listing)
;;

let mcp_signed_in t ~url =
  Option.value_map t.mcp_auth ~default:false ~f:(fun auth ->
    Mcp_auth.signed_in auth ~url)
;;

(* The server's URL and OAuth client, as the host defines it now. *)
let mcp_server_url t ~source ~server =
  match t.mcp_auth with
  | None ->
    Or_error.error_string
      "this backend keeps no MCP sign-ins (it has no credential store)"
  | Some auth ->
    let open Or_error.Let_syntax in
    let%bind listing = mcp_servers t in
    (match
       List.find listing.servers ~f:(fun (s : Mcp_tools.Server.t) ->
         String.equal s.name server && String.equal s.source source)
     with
     | None ->
       Or_error.errorf
         "there is no MCP server %S from %s; /mcp lists them"
         server
         source
     | Some { url = None; _ } ->
       Or_error.errorf
         "the MCP server %S runs a command: only HTTP servers sign in"
         server
     | Some ({ url = Some url; _ } as s) -> Ok (auth, url, s))
;;

let mcp_sign_in t ~source ~server ~redirect_base =
  Or_error.bind (mcp_server_url t ~source ~server) ~f:(fun (auth, url, s) ->
    Mcp_auth.sign_in auth ~url ~oauth:s.oauth ~redirect_base)
;;

let mcp_sign_out t ~source ~server =
  let open Or_error.Let_syntax in
  let%bind auth, url, _ = mcp_server_url t ~source ~server in
  let%bind () = Mcp_auth.sign_out auth ~url in
  mcp_servers t
;;

let system_prompt ?(cancel = Cancellation.never) t =
  match Session.system_prompt t.session with
  | Some text -> text
  | None ->
    let now = environment t in
    let text = build_system_prompt ~cancel now t in
    (* Without its instructions: the next run builds it again. *)
    if not (Cancellation.is_cancelled cancel)
    then (
      ignore (Session.set_system_prompt t.session ~text : Session.Entry.t);
      tell t { now with plan_mode = t.told.plan_mode; client = t.told.client });
    text
;;

let full_system_prompt t = system_prompt t

(* ---- goal ------------------------------------------------------------- *)

let set_goal_state t goal =
  t.goal <- goal;
  ignore (Session.set_goal t.session goal : Session.Entry.t)
;;

(* Goal messages are not user messages, but carry the mode notes too. *)
let goal_message t ~source text =
  let notes = mode_notes t in
  Message.user
    ~origin:{ Injected.empty with notes; source = Some source }
    (Injected.prefix_notes notes text)
;;

let reminder_message t (reminder : Reminder.t) ~repeat =
  goal_message
    t
    ~source:
      (Reminder
         { name = Reminder.label reminder
         ; repeat
         ; max =
             (match reminder.trigger with
              | On_stop { max_repeats } -> Some max_repeats
              | Every_turns _ -> None)
         })
    (Reminder.message_text reminder ~repeat)
;;

let due_reminders t =
  List.map
    (Reminder.Tracker.due t.reminder_tracker t.reminders)
    ~f:(reminder_message t ~repeat:None)
;;

let stop_goal t ~reason =
  match t.goal with
  | Some goal when Goal.is_active goal ->
    set_goal_state t (Some { goal with status = Stopped { reason } });
    broadcast
      t
      (Notice (sprintf "goal stopped: %s; /goal resume continues it" reason))
  | Some _ | None -> ()
;;

let complete_goal t ~summary =
  match t.goal with
  | Some goal when Goal.is_active goal ->
    set_goal_state t (Some { goal with status = Done { summary } });
    broadcast t (Notice ("goal complete: " ^ summary));
    state_changed t;
    Ok ()
  | Some _ | None ->
    Or_error.error_string "no goal is active, so there is nothing to complete"
;;

(* ---- review --------------------------------------------------------- *)

let update_review t ~f =
  Or_error.map (f t.review) ~f:(fun (result, changes) ->
    List.iter changes ~f:(fun change ->
      ignore (Session.record_review t.session change : Session.Entry.t);
      t.review <- Review_state.apply t.review change);
    if not (List.is_empty changes) then broadcast t (Review_changed t.review);
    result)
;;

let now t = Eio.Time.now (Eio.Stdenv.clock t.env)

let read_review_file t ~root ~path =
  let result =
    host_exec
      t
      ~cancel:Cancellation.never
      ~on_output:ignore
      ~call_id:"review"
      ~cwd:root
      ~name:Host_files.read_op
      ~arguments:
        (`Object
            [ "path", `String (Filename.concat root path)
            ; "offset", `Number "0"
            ; "length", `Number (Int.to_string Review_snapshot.max_bytes)
            ])
  in
  if result.is_error
  then
    if String.is_suffix (String.strip result.text) ~suffix:"does not exist"
    then Ok (Review_snapshot.content_of None ~size:0)
    else Or_error.error_string (String.strip result.text)
  else
    let open Or_error.Let_syntax in
    let%bind json = Json.parse result.text in
    let%bind data =
      match Json.member "data" json with
      | Some (`String data) ->
        Result.map_error (Base64.decode data) ~f:(fun (`Msg m) ->
          Error.of_string ("bad data from the host: " ^ m))
      | _ -> Or_error.error_string "bad reply from the host"
    in
    let size =
      match Json.member "size" json with
      | Some (`Number n) ->
        Option.value (Int.of_string_opt n) ~default:(String.length data)
      | _ -> String.length data
    in
    Ok (Review_snapshot.content_of (Some data) ~size)
;;

let update_review_file ?by ?text t ~root ~path ~action ~f =
  Or_error.map (f t.review) ~f:(fun (result, changes) ->
    let after = List.fold changes ~init:t.review ~f:Review_state.apply in
    let current =
      match text, Review_comment.root_branch root with
      | _, Some branch ->
        Or_error.errorf "%s is not checked out: no file to snapshot" branch
      | Some text, None ->
        Ok (Review_snapshot.content_of (Some text) ~size:(String.length text))
      | None, None -> read_review_file t ~root ~path
    in
    let snapshot =
      match current with
      | Error _ -> []
      | Ok (content, text) ->
        Review_state.snapshot
          after
          { root; path; action; by; at = now t; content }
          ~text
    in
    List.iter (changes @ snapshot) ~f:(fun change ->
      ignore (Session.record_review t.session change : Session.Entry.t);
      t.review <- Review_state.apply t.review change);
    if not (List.is_empty changes && List.is_empty snapshot)
    then broadcast t (Review_changed t.review);
    result)
;;

let reply_tool t =
  Tool_review_reply.create ~reply:(fun ~id ~text ~edits ~resolve ->
    if List.is_empty t.review.comments
    then
      Or_error.error_string
        "the user has made no review comments in this session, so there is \
         nothing to reply to: answer in your message instead"
    else
      update_review t ~f:(fun review ->
        Review_state.reply
          review
          ~id
          ~author:Agent
          ~text
          ~edits
          ~resolve
          ~at:(now t)
          ()))
;;

let reply_tools t =
  if List.is_empty t.review.comments || t.chat_mode
  then []
  else [ reply_tool t ]
;;

(* Offered only while a goal is active, and never to subagents. *)
let goal_tools t =
  match t.goal with
  | Some goal when Goal.is_active goal ->
    [ Tool_goal.create ~complete:(complete_goal t) ]
  | Some _ | None -> []
;;

(* Summaries written by an external harness's model, on its own harness. *)
let complete_summary t : Compaction.Summariser.Complete.t option =
  Option.map
    t.external_complete
    ~f:(fun complete ~adapter ~model ~system ~prompt ~cwd ~cancel ->
      let%map.Or_error { Adapter.Completion.text; usage; cost_usd; model = _ } =
        complete
          ~adapter
          ~model
          ~purpose:External_complete.Purpose.Summary
          ~system
          ~prompt
          ~cwd
          ~cancel
          ~on_delta:ignore
      in
      { Compaction.Summariser.Reply.text; usage; cost_usd })
;;

(* A [compaction_model] that names no known model (a hand-edited file, which
   [Model_registry]'s problems report) leaves summaries to the session's. *)
let compaction_settings t =
  { Compaction_settings.max_tokens = Config.compact_at t.config
  ; model =
      Option.bind t.config.compaction_model ~f:(fun name ->
        Result.ok (resolve_aux_model t name))
  ; mask_observations = t.config.mask_observations
  ; computer_screenshots = t.config.computer_screenshots
  ; computer_screenshots_max = t.config.computer_screenshots_max
  }
;;

let loop_config ?cancel t =
  { Agent_loop.Config.model = t.model
  ; thinking = t.thinking
  ; system = Some (system_prompt ?cancel t)
  ; tools = tools t @ goal_tools t @ reply_tools t
  ; max_turns = None
  ; max_tokens = None
  ; retries = Agent_loop.Config.default_retries
  ; cache_key = Some (Session.id t.session)
  ; compaction = compaction_settings t
  }
;;

(* The summariser of the session's own loop. *)
let summariser t =
  Compaction_settings.summariser
    (compaction_settings t)
    t.model
    ~provider:t.provider
    ~prompt:(Agent_loop.Config.compaction_prompt (loop_config t))
    ~complete_external:(complete_summary t)
    ~cwd:t.cwd
;;

let harness_runner t =
  Harness_runner.create
    ~complete_external:(fun () -> complete_summary t)
    ~provider:t.provider
    ~config:(fun ~cancel -> loop_config ~cancel t)
    ()
;;

let runner t =
  match t.runner with
  | Some runner -> runner
  | None -> harness_runner t
;;

(* The session records the model it is on, unless it is [current]. *)
let record_model ?account t ~current =
  if not (Option.equal String.equal current (Some (Model.key t.model)))
  then
    ignore
      (Session.set_model
         ?account
         t.session
         ~model:(Model.key t.model)
         ~thinking:t.thinking
       : Session.Entry.t)
;;

(* The session's model follows its runner: an external harness's (the one
   the session recorded, else the harness's default) or prigh's own. *)
let settle_runner_model t =
  let external_models = Option.bind t.runner ~f:Runner.models in
  match external_models, (engine_choice t).adapter with
  | Some models, Some adapter ->
    let adapter = Adapter_id.to_string adapter in
    let current = Option.map (Session.model t.session) ~f:fst in
    (* The model this harness ran last in the session, if it ran here. *)
    let recorded =
      Session.last_model t.session ~f:(String.is_prefix ~prefix:(adapter ^ "/"))
      |> Option.map ~f:fst
    in
    let model =
      if
        External_model.of_adapter ~adapter t.model
        && not (External_model.is_placeholder t.model)
      then t.model
      else (
        match
          Option.bind recorded ~f:(External_model.restore ~adapter ~models)
        with
        | Some m -> m
        | None ->
          (match models with
           | m :: _ -> m
           | [] -> External_model.pending ~adapter))
    in
    t.model <- model;
    t.thinking <- settle_thinking model t.thinking;
    record_model t ~current
  | _ ->
    if is_external t.model
    then (
      t.model <- t.harness_model;
      t.thinking <- settle_thinking t.model t.thinking;
      (* The login the session last pinned on one of prigh's models. *)
      t.login
      <- Option.bind
           (Session.last_account t.session ~f:(fun m ->
              not (External_model.is_external m)))
           ~f:(fun id -> Result.ok (Account_ref.of_string id));
      record_model
        ?account:(Option.map t.login ~f:Account_ref.to_string)
        t
        ~current:(Option.map (Session.model t.session) ~f:fst))
;;

let set_runner t runner =
  Option.iter t.runner ~f:Runner.close;
  t.runner <- runner;
  t.external_wakeup_pending <- false;
  t.aux_noted <- false;
  settle_runner_model t;
  state_changed t
;;

let models_changed t =
  if
    Option.is_some t.runner
    && is_external t.model
    && External_model.is_placeholder t.model
  then (
    let before = Model.key t.model in
    settle_runner_model t;
    if not (String.equal before (Model.key t.model)) then state_changed t)
;;

(* The models the session can switch to when they are its external
   harness's, not prigh's. *)
let external_models t = Option.bind t.runner ~f:Runner.models
let external_limits t = Option.bind t.runner ~f:Runner.limits
let external_live t = Option.exists t.runner ~f:Runner.live

let stop_engine t =
  t.engine_stop_seq <- t.engine_stop_seq + 1;
  Option.iter t.runner ~f:Runner.close
;;

let capabilities t = runner_capabilities t

let engine t =
  match t.runner, t.unavailable with
  | None, Some _ -> (engine_choice t).engine
  | _ -> Runner.engine (runner t)
;;

let engine_label t =
  match engine t, (engine_choice t).adapter with
  | Composer, Some adapter -> Adapter_id.label adapter
  | engine, _ -> String.capitalize (Engine_id.to_string engine)
;;

(* Whether prigh's own loop calls the model: the harness, or the
   composer's [prigh] adapter. *)
let own_loop t =
  match engine t, (engine_choice t).adapter with
  | Harness, _ | Composer, Some Prigh -> true
  | Composer, _ -> false
;;

let on_backend_composer t =
  match engine t, (engine_choice t).adapter with
  | Composer, Some a -> Adapter_id.on_backend a
  | _ -> false
;;

(* Who a usage limit is with: the model, or the external harness. *)
let limited_by t = if own_loop t then Model.key t.model else engine_label t

let require t feature =
  Capabilities.check (capabilities t) feature ~who:(engine_label t)
;;

(* An external harness that cannot compact: prigh does it for it. *)
let agent_summarises t =
  match (capabilities t).compact with
  | Summary -> true
  | Native | Command | Auto_only | Unsupported -> false
;;

let set_engine t (choice : Engine_choice.t) =
  if not (Engine_choice.equal choice (engine_choice t))
  then (
    ignore (Session.set_engine t.session choice : Session.Entry.t);
    state_changed t)
;;

let set_unavailable t why =
  if not (Option.equal String.equal why t.unavailable)
  then (
    t.unavailable <- why;
    state_changed t)
;;

(* The text with the attachments' [<file>] blocks, what they are, and their
   images. *)
let with_attachments t ~cancel ~chat_files text attachments =
  match attachments with
  | [] -> text, [], []
  | _ ->
    let block path =
      let result : Tool.Result.t =
        match List.Assoc.find chat_files ~equal:String.equal path with
        | Some text -> Tool.Result.ok text
        | None when t.chat_mode || Chat_upload.is_handle path ->
          Tool.Result.error "Not uploaded to this chat"
        | None ->
          host_exec
            t
            ~cancel
            ~on_output:ignore
            ~call_id:"attachment"
            ~cwd:t.cwd
            ~name:Host_ops.read_file_op
            ~arguments:
              (Seen_files.with_scope
                 (`Object [ "path", `String path ])
                 ~scope:(seen_scope t ~host:t.active_host))
      in
      match result with
      | { is_error = true; text; images = _ } ->
        sprintf "<file path=%S error=%S/>" path text, []
      | { is_error = false; text = content; images } ->
        let content =
          if String.is_suffix content ~suffix:"\n"
          then content
          else content ^ "\n"
        in
        sprintf "<file path=%S>\n%s</file>" path content, images
    in
    let blocks, images = List.unzip (List.map attachments ~f:block) in
    ( text ^ "\n\n" ^ String.concat blocks ~sep:"\n\n"
    , List.map2_exn attachments blocks ~f:(fun path block ->
        { Injected.Attachment.path; length = String.length block })
    , List.concat images )
;;

(* The text with the pasted texts' [<pasted_text>] blocks, and what they are. *)
let with_pasted text pasted =
  let pasted, blocks =
    List.unzip
      (List.mapi pasted ~f:(fun i p -> Injected.Pasted.make ~n:(i + 1) p))
  in
  String.concat (text :: List.map blocks ~f:(fun b -> "\n\n" ^ b)), pasted
;;

(* Without a system prompt yet, it is to be built from the current
   environment: only plan mode, which it does not describe, is told. *)
let take_notes t =
  let now = environment t in
  let told =
    if Option.is_some (Session.system_prompt t.session)
    then t.told
    else { now with plan_mode = t.told.plan_mode; client = t.told.client }
  in
  let notes = Told_environment.notes ~told now ~host_name:t.active_host_name in
  if not (List.is_empty notes) then tell t now;
  notes
;;

let user_message ~cancel t (q : Queued.t) =
  Reminder.Tracker.user_spoke t.reminder_tracker;
  Option.iter q.client ~f:(fun client -> t.client <- Some client);
  match q.ui_action with
  | Some action ->
    (* A message of notes only, the answer first so that the text starts as
       frontends and the model expect; any change of environment follows. *)
    let notes = Ui_action.note action :: take_notes t in
    Message.user
      ~origin:{ Injected.empty with notes }
      (String.concat ~sep:"\n" (List.map notes ~f:(fun n -> n.text)))
  | None ->
    let text = Option.value q.expanded ~default:q.text in
    let text, pasted = with_pasted text q.pasted in
    let text, attachments, attached =
      with_attachments t ~cancel ~chat_files:q.chat_files text q.attachments
    in
    let notes = take_notes t in
    let origin = { Injected.notes; pasted; attachments; source = q.source } in
    Message.user
      ~images:(q.images @ attached)
      ?origin:(Option.some_if (not (Injected.is_empty origin)) origin)
      (Injected.prefix_notes notes text)
;;

(* Spend the session's messages do not record, recorded as [Spend] entries:
   subagents' responses (as they arrive, so a budget sees a running
   subagent's spend) and compactions. *)
let rec account t ?(nested = false) (event : Agent_event.t) =
  let add usage cost_usd =
    ignore (Session.add_spend t.session ~usage ~cost_usd : Session.Entry.t)
  in
  match event with
  | Subagent { event; _ } -> account t ~nested:true event
  | Message_end (Assistant a) when nested ->
    add a.usage (reply_cost t a.model a.usage)
  | Compacted { usage; cost_usd; _ } -> add usage cost_usd
  | _ -> ()
;;

(* A subagent whose top-level ancestor is gone (a background subagent's
   task, or the main run for its synchronous ones) can never end on its
   own: it is ended here, through the normal event path. *)
let sweep_orphans t ~main_running =
  let background root =
    Result.ok (Background_tasks.find t.background ~kind:Subagent root)
  in
  let alive root =
    match background root with
    | Some task -> Background_tasks.Task.running task
    | None -> main_running
  in
  let why root =
    match background root with
    | Some _ -> sprintf "background subagent %s ended" root
    | None -> "the run ended"
  in
  List.iter
    (Subagent_log.orphan_ends t.subagent_log ~alive ~why)
    ~f:(fun event -> broadcast t (Loop event))
;;

(* The log follows the session, saved in its data directory once the
   session file exists. *)
let load_subagent_log t =
  Subagent_log.load t.subagent_log ~dir:(fun () ->
    if Session.persisted t.session
    then Some (Session.data_dir (Session.path t.session))
    else None);
  Background_tasks.avoid_subagent_ids
    t.background
    (List.map (Subagent_log.summaries t.subagent_log) ~f:(fun s -> s.id))
;;

(* A background subagent the backend stopped while it ran (see
   [Subagent_log.load]), reported like a finished one, with what it last
   said. *)
let interrupted_report
      ((s : Subagent_log.Summary.t), (transcript : Timed_message.t list))
  =
  let count n word = sprintf "%d %s%s" n word (if n = 1 then "" else "s") in
  let last_said =
    List.rev transcript
    |> List.find_map ~f:(fun (m : Timed_message.t) ->
      match m.message with
      | Assistant a ->
        Option.some_if
          (not (String.is_empty (String.strip (Message.Assistant.text a))))
          (Message.Assistant.text a)
      | User _ | Tool_result _ -> None)
  in
  sprintf
    "[subagent %s interrupted] %s\n\
     The backend stopped while it ran (%s, %s), so it never finished: its work \
     may be partly done. Start a new subagent if the task still needs doing.%s"
    s.id
    (Background_tasks.short_task s.task)
    (count s.turns "turn")
    (count s.tool_calls "tool call")
    (match last_said with
     | None -> ""
     | Some text -> "\nIts last message:\n" ^ text)
;;

let deliveries t =
  let interrupted =
    List.map
      (Subagent_log.take_interrupted t.subagent_log)
      ~f:interrupted_report
  in
  match
    interrupted
    @ List.map
        (Background_tasks.take_undelivered t.background)
        ~f:Background_tasks.Task.report
  with
  | [] -> []
  | reports -> [ Background_tasks.reports_message reports ]
;;

(* The system prompt names the tools of the model it was built for. *)
let set_model ?account t model =
  t.model <- model;
  if not (is_external model) then t.harness_model <- model;
  t.aux_noted <- false;
  t.login <- (if is_external model then None else account);
  let thinking = settle_thinking model t.thinking in
  if not (Thinking.equal thinking t.thinking)
  then (
    broadcast
      t
      (Notice
         (sprintf
            "%s: thinking is now %s"
            (match t.thinking with
             | Off -> model.name ^ " always thinks"
             | On _ ->
               sprintf
                 "%s has no %s thinking"
                 model.name
                 (Thinking.label t.thinking))
            (Thinking.label thinking)));
    t.thinking <- thinking);
  environment_changed t;
  ignore
    (Session.set_model
       ?account:(Option.map account ~f:Account_ref.to_string)
       t.session
       ~model:(Model.key model)
       ~thinking:t.thinking
     : Session.Entry.t);
  state_changed t
;;

let notice t text = broadcast t (Notice text)

let model_ref t =
  match t.login with
  | None -> Model.key t.model
  | Some id -> Model.key t.model ^ "@" ^ Account_ref.to_string id
;;

(* The account the current model's requests use: the pinned one, else the
   provider's default. *)
let current_account t =
  match t.login with
  | Some id -> Some id
  | None ->
    List.find_map (t.accounts t.model.provider) ~f:(fun a ->
      Option.some_if a.default a.ref_)
;;

(* Before handing over to another model, another login of the same
   provider: the next account after the current one (in the user's order)
   that may be fallen over to and that this chain has not tried. *)
let next_account t ~tried =
  let accounts = t.accounts t.model.provider in
  match current_account t with
  | None -> None
  | Some current ->
    let after =
      match
        List.findi accounts ~f:(fun _ a -> Account_ref.equal a.ref_ current)
      with
      | Some (i, _) -> List.drop accounts (i + 1) @ List.take accounts i
      | None -> accounts
    in
    List.find_map after ~f:(fun (a : Login_choice.t) ->
      let key = Model.key t.model ^ "@" ^ Account_ref.to_string a.ref_ in
      Option.some_if (a.fallback && not (Set.mem tried key)) a)
;;

(* The model to continue with when [model] cannot be used: the next one in
   [fallback_models] after it (or the first, if it is not listed) that this
   hand-over chain has not tried yet. *)
let next_model t ~tried =
  let chain = t.config.fallback_models in
  let after =
    match
      List.findi chain ~f:(fun _ key ->
        match Model_registry.find t.models key with
        | Some m -> String.equal (Model.key m) (Model.key t.model)
        | None -> false)
    with
    | Some (i, _) -> List.drop chain (i + 1)
    | None -> chain
  in
  List.find_map after ~f:(fun key ->
    match Model_registry.find t.models key with
    | Some m when not (Set.mem tried (Model.key m)) -> Some m
    | Some _ | None -> None)
;;

let unavailable_error added =
  List.find_map (List.rev added) ~f:(function
    | Message.Assistant { stop_reason = Error message; _ }
      when Usage_limit.unavailable message -> Some message
    | Message.Assistant _ -> Some ""
    | User _ | Tool_result _ -> None)
  |> Option.filter ~f:(Fn.non String.is_empty)
;;

let handover_message ~from ~(to_ : Model.t) ~error =
  Message.user
    ~origin:
      { Injected.empty with
        source = Some (Handover { from; to_ = Model.key to_; error })
      }
    (sprintf
       "[prigh: %s cannot continue (%s), so %s takes over this conversation \
        from here. Carry on with the task where it left off.]"
       from
       error
       (Model.key to_))
;;

let compacted t (outcome : Compaction.Outcome.t) =
  account
    t
    (Compacted
       { summary = outcome.summary
       ; usage = outcome.usage
       ; cost_usd = outcome.cost_usd
       });
  broadcast t (Compacted { summary = outcome.summary })
;;

(* A composer session whose agent cannot compact its context: prigh
   summarises the session as it compacts its own (with [compaction_model],
   else the session's model on its own harness: never prigh's own model, which
   the user did not choose), and the agent drops its thread for a new one,
   handed the compacted session. *)
let summarise_for_agent ?instructions ?cancel t =
  let%bind.Or_error summariser =
    Compaction_settings.summariser
      (compaction_settings t)
      (shown_model t)
      ~provider:t.provider
      ~prompt:Compaction.Prompt.none
      ~complete_external:(complete_summary t)
      ~cwd:t.cwd
  in
  let%map.Or_error outcome =
    Compaction.compact ~env:t.env ~summariser ?cancel ?instructions t.session
  in
  compacted t outcome;
  Option.iter t.runner ~f:Runner.compacted;
  outcome
;;

let mail t =
  match t.questions with
  | None -> []
  | Some questions ->
    Session_questions.take_mail questions ~session:(Session.id t.session)
;;

let has_mail t =
  Option.exists t.questions ~f:(fun questions ->
    Session_questions.has_mail questions ~session:(Session.id t.session))
;;

let run_outcome ~cancelled added : Session_questions.Outcome.t =
  if cancelled
  then Aborted
  else (
    match
      List.find_map (List.rev added) ~f:(function
        | Message.Assistant a -> Some a
        | User _ | Tool_result _ -> None)
    with
    | Some { stop_reason = Error error; _ } -> Failed error
    | Some { stop_reason = Aborted; _ } -> Aborted
    | Some a ->
      (match String.strip (Message.Assistant.text a) with
       | "" -> Silent
       | text -> Said text)
    | None -> Silent)
;;

let last_stop added =
  List.find_map (List.rev added) ~f:(function
    | Message.Assistant a -> Some a.stop_reason
    | User _ | Tool_result _ -> None)
;;

let resume_message =
  Message.user
    ~origin:{ Injected.empty with source = Some Resume }
    "[prigh: the usage limit has reset. Carry on with the interrupted task \
     where it left off.]"
;;

let composer_context_tokens t =
  Context_size.tokens
    (Runner.context (runner t))
    ~session:(fun () ->
      match recorded_context_tokens t with
      | 0 -> None
      | n -> Some n)
;;

let composer_over_threshold t ~tokens =
  let model = shown_model t in
  Compaction_settings.should_compact
    (compaction_settings t)
    model
    ~input_tokens:tokens
;;

(* Before or after a composer turn that left its agent's context past the
   compaction threshold, between turns: an agent with a compact command is
   asked to compact ([compact_turn]); one without is compacted by prigh.
   Codex and Claude Code compact by themselves. Whether prigh summarised
   (a new thread follows). *)
let composer_auto_compact
      t
      ~(kind : Engine_intf.Turn.Kind.t)
      ~added
      ~cancel
      ~compact_turn
  =
  let over_threshold () =
    match kind, last_stop added, composer_context_tokens t with
    | ( (Prompt | Autonomous)
      , (Some (End_turn | Length | Tool_use) | None)
      , Some tokens ) -> composer_over_threshold t ~tokens
    | Compact _, _, _ | _, Some (Error _ | Aborted), _ | _, _, None -> false
  in
  match (capabilities t).compact with
  | Command when over_threshold () ->
    compact_turn ();
    false
  | Summary when over_threshold () ->
    (match summarise_for_agent ~cancel t with
     | Ok _ -> true
     | Error e ->
       broadcast t (Notice ("auto-compaction failed: " ^ Error.to_string_hum e));
       false)
  | Command | Summary | Native | Auto_only | Unsupported -> false
;;

let duration_hum seconds =
  let minutes = Float.iround_up_exn (Float.max 0. seconds /. 60.) in
  if minutes < 60
  then sprintf "%dm" minutes
  else sprintf "%dh %02dm" (minutes / 60) (minutes mod 60)
;;

(* When the agent ended its turn with nothing left to wait for. *)
let stop_reminders t =
  let { Reminder.Tracker.Stop.fire; used_up } =
    Reminder.Tracker.stopped t.reminder_tracker t.reminders
  in
  List.iter used_up ~f:(fun r ->
    match r.trigger with
    | On_stop { max_repeats } ->
      broadcast
        t
        (Notice
           (sprintf
              "reminder %s fired %s; it fires again after your next message"
              r.name
              (if max_repeats = 1
               then "once"
               else sprintf "%d times in a row" max_repeats)))
    | Every_turns _ -> ());
  List.map fire ~f:(fun (r, repeat) ->
    reminder_message t r ~repeat:(Some repeat))
;;

(* Calls left without results by a backend that stopped while they ran get
   them now, before anything else is added after them. *)
let close_interrupted t =
  List.iter
    (Tool_pairing.unanswered (Session.messages t.session))
    ~f:(fun call ->
      let m = Message.Tool_result (Tool_pairing.interrupted call) in
      ignore (Session.append_message t.session m : Session.Entry.t);
      broadcast t (Loop (Message_start m));
      broadcast t (Loop (Message_end m)))
;;

(* A bug in a run's bookkeeping fails the run, not the backend (the agent's
   switch is the server's), and does not leave the session running forever. *)
let run_failed t ~(run : Run.t) ~resolve exn =
  eprintf
    "prigh: a run of session %s failed: %s\n%!"
    (Session.id t.session)
    (Exn.to_string exn);
  if Option.is_none (Promise.peek run.finished)
  then (
    if Option.exists t.run ~f:(fun r -> phys_equal r run) then t.run <- None;
    t.computer_needs_reset <- true;
    ignore (Computer_consent.revoke t.computer_consent : bool);
    ignore (Promise.try_resolve resolve () : bool);
    broadcast t (Notice ("run failed: " ^ Exn.to_string exn));
    state_changed t)
;;

(* Finished background tasks not delivered yet go first. [tried] are the
   models a hand-over chain has used so far (empty for a user's prompt). *)
let generate_model t =
  match t.config.generate_model with
  | None -> Ok (session_aux_model t)
  | Some name ->
    resolve_aux_model t name
    |> Result.map_error ~f:(fun e ->
      Error.createf
        "generate_model: %s (fix it with /generate-model or in config.json)"
        (Error.to_string_hum e))
;;

let naming_model t =
  match t.config.naming_model with
  | None -> generate_model t
  | Some name ->
    resolve_aux_model t name
    |> Result.map_error ~f:(fun e ->
      Error.createf
        "naming_model: %s (fix it with /naming model or in config.json)"
        (Error.to_string_hum e))
;;

(* Unified one-shot completion over direct HTTP providers and external harness
   adapters, shared by [complete], [auto_describe], and [name_subagent]. *)
let complete_raw
      t
      ~model
      ~allow_external_fallback
      ~system
      ~user
      ~max_tokens
      ~cancel
      ~on_delta
  =
  let run_external ~adapter ~native_model ~fallback_key =
    match t.external_complete with
    | None ->
      Error
        (`Error
            (sprintf
               "cannot complete with %s: external harnesses are not configured \
                here"
               fallback_key))
    | Some external_complete ->
      (match
         external_complete
           ~adapter
           ~model:native_model
           ~purpose:Short
           ~system
           ~prompt:user
           ~cwd:t.cwd
           ~cancel
           ~on_delta
       with
       | Ok { text; usage; cost_usd; model = used } ->
         Ok (text, Option.value used ~default:fallback_key, usage, cost_usd)
       | Error e ->
         let msg = Error.to_string_hum e in
         if Cancellation.is_cancelled cancel || String.equal msg "cancelled"
         then Error `Aborted
         else Error (`Error msg))
  in
  match External_model.adapter model with
  | Some adapter ->
    run_external
      ~adapter
      ~native_model:(External_model.native_id model)
      ~fallback_key:(Model.key model)
  | None ->
    let emitted = ref false in
    let request =
      { Provider.Request.model
      ; system = Some system
      ; messages = [ Message.user user ]
      ; tools = []
      ; thinking = Off
      ; max_tokens = Some max_tokens
      ; cache_key = None
      ; account = None
      }
    in
    let reply =
      t.provider.stream request ~cancel ~on_event:(function
        | Text_delta text ->
          emitted := true;
          on_delta text
        | Thinking_delta _
        | Thinking_signature _
        | Tool_call_start _
        | Tool_call_delta _
        | Server_tool_use _
        | Server_tool_result _ -> ())
    in
    (match reply.stop_reason with
     | Error e ->
       (match
          allow_external_fallback && not !emitted, active_external_adapter t
        with
        | true, Some adapter when Option.is_some t.external_complete ->
          run_external
            ~adapter
            ~native_model:None
            ~fallback_key:
              (External_model.name ~adapter:(Adapter_id.to_string adapter) None)
        | _ -> Error (`Error e))
     | Aborted -> Error `Aborted
     | End_turn | Tool_use | Length ->
       Ok
         ( Message.Assistant.text reply
         , Model.key model
         , reply.usage
         , Model.cost_usd model reply.usage ))
;;

let complete_for_naming
      t
      ~model
      ~allow_external_fallback
      ~system
      ~user
      ~max_tokens
      ~cancel
  =
  match
    complete_raw
      t
      ~model
      ~allow_external_fallback
      ~system
      ~user
      ~max_tokens
      ~cancel
      ~on_delta:ignore
  with
  | Error _ as err -> err
  | Ok (text, _used_model, _usage, _cost_usd) -> Ok text
;;

(* A naming model that is unknown or fails hands over to the session's, so
   that a name still comes; the notice says what to fix. *)
let with_naming_model t ~f =
  let fix = "change it with /naming model, or /naming model off" in
  let session_model = session_aux_model t in
  match naming_model t with
  | Error e ->
    broadcast
      t
      (Notice
         (sprintf "%s; named with the session's model" (Error.to_string_hum e)));
    f ~allow_external_fallback:true session_model
  | Ok model when String.equal (Model.key model) (Model.key session_model) ->
    f ~allow_external_fallback:true model
  | Ok model ->
    (match f ~allow_external_fallback:false model with
     | Ok _ as ok -> ok
     | Error e ->
       broadcast
         t
         (Notice
            (sprintf
               "%s with %s (%s); trying the session's model"
               (Error.to_string_hum e)
               (Model.key model)
               fix));
       f ~allow_external_fallback:true session_model)
;;

let name_subagent t ~task ~siblings ~cancel =
  with_naming_model t ~f:(fun ~allow_external_fallback model ->
    Subagent_name.ask_with
      ~complete:(complete_for_naming t ~model ~allow_external_fallback)
      ~cancel
      ~task
      ~siblings
      ())
  |> Result.ok
;;

(* An external harness may read prigh's tools once per process (agy only
   when its session opens: a change costs a new process and its prompt
   cache). The tools it was served stay served ([Injected_tools]), refused
   when they no longer apply; these are offered throughout, refusing when
   called out of place, so that they never add one: [goal_complete] when no
   goal is active, [reply_to_comment] without comments, and the machine's
   tools in chat mode ([approve], [executor]). [computer] is offered while
   the active host runs it, and refused on a host without it. *)
let external_tools t =
  Tools.for_model
    t.model
    (List.filter t.tools ~f:t.offered
     @ (if Option.is_some (active_computer t)
        then [ Tool_computer.tool ]
        else [])
     @ mcp_tools t)
  @ [ reply_tool t; Tool_goal.create ~complete:(complete_goal t) ]
;;

let run_tools t =
  if own_loop t then tools t @ reply_tools t else external_tools t
;;

let turn_input t ~context ~prompts ~kind : Engine_intf.Turn.Input.t =
  { context
  ; prompts
  ; chat = t.chat_mode
  ; thinking = t.thinking
  ; approval = t.approval_mode
  ; plan = t.plan_mode
  ; model = External_model.native_id t.model
  ; kind
  }
;;

let auth_changed t = t.aux_noted <- false

let has_manual_name session =
  match Session.name session with
  | Some name -> not (String.is_empty (String.strip name))
  | None -> false
;;

let set_external_title t title =
  let title = String.strip title in
  if (not (String.is_empty title)) && not (has_manual_name t.session)
  then (
    let same =
      Option.equal String.equal (Session.description t.session) (Some title)
      && Session_description.has_native t.session
    in
    if not same
    then (
      ignore
        (Session.set_description ~native:true t.session ~text:title
         : Session.Entry.t);
      state_changed t))
;;

(* An external harness's process, started when the session is opened so
   that its first message does not wait for it: what it needs of a run's
   services is where it works and the tools it is offered. A backend-hosted
   one is offered the MCP servers' tools, which an Antigravity process reads
   only when its session opens: it starts once they are listed, as a run
   would, rather than with none and again at the first message. *)
let rec prewarm_with ~mcp_listed t =
  match t.runner, t.unavailable with
  | Some runner, None
    when (not t.shutting_down)
         && (not (is_running t))
         && (not (own_loop t))
         && active_host_connected t ->
    if
      (not mcp_listed)
      && on_backend_composer t
      && Option.is_some t.mcp
      && (not t.chat_mode)
      && not
           (Mcp_refresh.current
              t.mcp_refresh
              ~host:t.active_host
              ~config:(mcp_config t))
    then
      Guarded.fork
        ~sw:t.sw
        ~what:"listing MCP tools before starting an external harness"
        (fun () ->
           (* Should it fail, the process starts without them, as a run would. *)
           refresh_mcp_for_run t ~cancel:Cancellation.never;
           prewarm_with ~mcp_listed:true t)
    else
      Runner.prewarm
        runner
        { env = t.env
        ; cwd = t.cwd
        ; session = t.session
        ; emit = ignore
        ; notice = (fun n -> broadcast t (Notice n))
        ; approve = approve t
        ; ask_user = ask_user t ~cancel:Cancellation.never
        ; ui = ui_host t ~cancel:Cancellation.never
        ; tools = run_tools t
        ; execute = executor t
        ; background = t.background
        ; steer = (fun () -> [])
        ; await_steer = (fun () -> Fiber.await_cancel ())
        ; halt = (fun () -> None)
        ; add_spend = (fun ~usage:_ ~cost_usd:_ -> ())
        ; set_title = set_external_title t
        }
        (turn_input t ~context:[] ~prompts:[] ~kind:Prompt)
  | _ -> ()
;;

let prewarm t = prewarm_with ~mcp_listed:false t

(* No run starts on a session this backend cannot run (its engine is not
   deployed here): neither the user's nor mail, resumes, goals or
   background reports, which would otherwise run the harness in its place. *)
let stopped t =
  Option.exists t.dependency ~f:(fun d ->
    Option.is_some d.failed
    || Cancellation.is_cancelled d.caller.cancel
    || d.stop ())
;;

let rec start_run
          ?(kind = Engine_intf.Turn.Kind.Prompt)
          ?(tried = String.Set.empty)
          ?(then_ = fun ~cancel:_ -> [])
          t
          prompts
  =
  if
    (not t.shutting_down)
    && (not (stopped t))
    && Option.is_none t.unavailable
    && Option.is_none t.busy
  then run_now ~kind ~tried ~then_ t prompts

and run_now ~kind ~tried ~then_ t prompts =
  let root = Option.is_none t.dependency in
  if root && not t.chat_mode then refresh_location t;
  cancel_resume_timer t;
  close_interrupted t;
  (* A run starts without control of the screen, even when a background
     subagent was allowed it since the last one. *)
  t.computer_needs_reset <- true;
  ignore (Computer_consent.revoke t.computer_consent : bool);
  let cancel =
    match t.dependency with
    | None -> Cancellation.create ()
    | Some d -> Cancellation.child d.caller.cancel
  in
  let finished, resolve = Promise.create () in
  let run = { Run.cancel; finished } in
  t.run <- Some run;
  let session = t.session in
  let prompts =
    match kind with
    | Autonomous | Compact _ -> prompts
    | Prompt -> deliveries t @ mail t @ prompts
  in
  state_changed t;
  Fiber.fork ~sw:t.sw (fun () ->
    Exn.protect
      ~f:(fun () ->
        Guarded.run
          ~what:"a run"
          ~on_error:(run_failed t ~run ~resolve)
          (fun () ->
             (* Children inherit the caller's subagent span and track. *)
             let with_trace f = if root then Trace.run t.tracer f else f () in
             with_trace
             @@ fun () ->
             Turn_timings.with_ (Turn_timings.create ())
             @@ fun () ->
             let prompt_span =
               if root
               then
                 Trace.start
                   ~root:true
                   "prompt"
                   ~attrs:[ "model", String (Model.key t.model) ]
               else None
             in
             Trace.within prompt_span
             @@ fun () ->
             (* [then_] may wait for the host (attachments): the run is already
                marked as started, so no other can start meanwhile. *)
             let prompts = prompts @ then_ ~cancel in
             let prompts =
               match kind with
               | Autonomous | Compact _ -> prompts
               | Prompt -> prompts @ due_reminders t
             in
             let finish ~idle =
               if Option.is_none (Promise.peek finished)
               then (
                 if Option.exists t.run ~f:(fun r -> phys_equal r run)
                 then t.run <- None;
                 t.computer_needs_reset <- true;
                 ignore (Computer_consent.revoke t.computer_consent : bool);
                 ignore (Promise.try_resolve resolve () : bool);
                 if idle then state_changed t)
             in
             let is_autonomous =
               match kind with
               | Autonomous -> true
               | Prompt | Compact _ -> false
             in
             if
               root
               && (not t.chat_mode)
               && (not is_autonomous)
               && (own_loop t || on_backend_composer t)
             then
               Turn_timings.phase "mcp_refresh" (fun () ->
                 refresh_mcp_for_run t ~cancel);
             let halted = ref None in
             broadcast t (Loop Agent_start);
             let recorded m = List.mem prompts m ~equal:phys_equal in
             let services : Engine_intf.Services.t =
               { env = t.env
               ; cwd = t.cwd
               ; session
               ; notice = (fun n -> broadcast t (Notice n))
               ; approve = approve t
               ; ask_user = ask_user t ~cancel
               ; ui = ui_host t ~cancel
               ; tools = run_tools t
               ; execute = executor t
               ; background = t.background
               ; steer =
                   (fun () ->
                     match kind with
                     | Compact _ -> []
                     | Prompt | Autonomous ->
                       let l = Steer_queue.take_steers t.queue in
                       if not (List.is_empty l) then queue_update t;
                       let queued = List.map l ~f:(user_message ~cancel t) in
                       (* A chat or plan mode switched during the run is told
                          between turns. *)
                       let note =
                         if List.is_empty queued
                         then (
                           match mode_notes t with
                           | [] -> []
                           | notes ->
                             [ Message.user
                                 ~origin:{ Injected.empty with notes }
                                 (String.concat
                                    ~sep:"\n"
                                    (List.map notes ~f:(fun n -> n.text)))
                             ])
                         else []
                       in
                       deliveries t @ mail t @ note @ queued @ due_reminders t)
               ; await_steer =
                   (fun () -> Eio.Condition.await_no_mutex t.steer_signal)
               ; halt =
                   (fun () ->
                     let reason =
                       match !halted with
                       | Some _ as interrupted -> interrupted
                       | None -> budget_exhausted t
                     in
                     Option.iter reason ~f:(fun r -> halted := Some r);
                     reason)
               ; add_spend =
                   (fun ~usage ~cost_usd ->
                     ignore
                       (Session.add_spend session ~usage ~cost_usd
                        : Session.Entry.t))
               ; set_title = set_external_title t
               ; emit =
                   (fun event ->
                     account t event;
                     track_plan t event;
                     match event with
                     | Agent_start -> ()
                     | (Message_start m | Message_end m) when recorded m -> ()
                     | Turn_end _ ->
                       if phys_equal session t.session
                       then (
                         Reminder.Tracker.turn_ended t.reminder_tracker;
                         signal_steer t);
                       broadcast t (Loop event)
                     | Compacted { summary; _ } ->
                       if phys_equal session t.session
                       then (
                         broadcast t (Compacted { summary });
                         state_changed t)
                     | Message_end (Tool_result r as m)
                       when String.equal r.tool_name Tool_computer.name
                            && r.is_error
                            && String.is_prefix
                                 r.text
                                 ~prefix:Computer_helper.interrupted_prefix ->
                       (* The user took the mouse/keyboard or pressed the stop
                          keybind: they want control. *)
                       let reason =
                         String.chop_prefix_exn
                           r.text
                           ~prefix:Computer_helper.interrupted_prefix
                         |> String.strip
                         |> String.rstrip ~drop:(Char.equal '.')
                       in
                       let notice =
                         if
                           String.is_substring
                             (String.lowercase reason)
                             ~substring:"keybind"
                         then
                           if
                             String.is_prefix
                               (String.lowercase reason)
                               ~prefix:"computer use stopped"
                           then sprintf "%s. Send a message to go on." reason
                           else
                             sprintf
                               "computer use stopped: %s. Send a message to go \
                                on."
                               reason
                         else
                           "computer use stopped: you moved the mouse or \
                            pressed a key on the controlled screen. Send a \
                            message to go on."
                       in
                       halted := Some notice;
                       ignore
                         (Session.append_message session m : Session.Entry.t);
                       broadcast t (Loop event)
                     | Message_end m ->
                       ignore
                         (Session.append_message session m : Session.Entry.t);
                       broadcast t (Loop event)
                     | _ -> broadcast t (Loop event))
               }
             in
             let services =
               match t.dependency with
               | None -> services
               | Some d ->
                 let caller = d.caller in
                 { services with
                   approve = caller.approve
                 ; execute = caller.execute
                 ; ui = caller.ui
                 ; tools = t.tools
                 ; halt = caller.halt
                 ; ask_user =
                     (fun ~call_id:_ ~timeout_seconds:_ _ ->
                       User_question.Reply.Unavailable
                         "subagents cannot ask the user directly: make a \
                          reasonable choice or put the question in your report")
                 ; steer =
                     (fun () ->
                       deliveries t
                       @ Option.value_map
                           d.inbox
                           ~default:[]
                           ~f:Subagent_inbox.take_steers)
                 ; emit =
                     (fun event ->
                       (match event with
                        | Compacted _ -> d.emit event
                        | _ -> ());
                       services.emit event)
                 }
             in
             (* If an external harness is already past the compaction threshold
                before this prompt (e.g. a prior auto-compaction failed on quota
                or the threshold was lowered), compact first so this turn does not
                run on an oversized context. *)
             if
               root
               && (not (own_loop t))
               && phys_equal session t.session
               && (not (Cancellation.is_cancelled cancel))
               && not t.shutting_down
             then
               ignore
                 (composer_auto_compact
                    t
                    ~kind:
                      (match kind with
                       | Prompt -> Prompt
                       | Autonomous | Compact _ ->
                         Compact { instructions = None })
                    ~added:[]
                    ~cancel
                    ~compact_turn:(fun () ->
                      ignore
                        (Runner.run_turn
                           (runner t)
                           services
                           ~cancel
                           (turn_input
                              t
                              ~context:(Session.messages session)
                              ~prompts:[]
                              ~kind:(Compact { instructions = None }))
                         : Message.t list))
                  : bool);
             (* The prompts are in the session (and its file made) before the
                system prompt is built: that asks the tool host, which may take
                long to answer or never do. *)
             let context = Session.messages session in
             List.iter prompts ~f:(fun m ->
               ignore (Session.append_message session m : Session.Entry.t);
               broadcast t (Loop (Message_start m));
               broadcast t (Loop (Message_end m)));
             let added =
               if Cancellation.is_cancelled cancel
               then []
               else (
                 match
                   Runner.run_turn
                     (runner t)
                     services
                     ~cancel
                     (turn_input t ~context ~prompts ~kind)
                 with
                 | added -> added
                 | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
                 | exception exn ->
                   Option.iter t.dependency ~f:(fun d -> d.failed <- Some exn);
                   broadcast t (Notice ("run failed: " ^ Exn.to_string exn));
                   [])
             in
             Option.iter t.dependency ~f:(fun d ->
               d.added_rev <- List.rev_append added d.added_rev;
               match last_stop added with
               | Some (Error _ | Aborted | Length) | None ->
                 t.shutting_down <- true
               | Some (End_turn | Tool_use) -> ());
             (* An external harness says what its models are, and how big the
          context of the one it runs is. *)
             if root then models_changed t;
             if is_external t.model
             then (
               let r = runner t in
               let model =
                 Option.bind (Runner.models r) ~f:(fun models ->
                   List.find models ~f:(fun (m : Model.t) ->
                     String.equal m.id t.model.id))
                 |> Option.value ~default:t.model
               in
               let { Context_size.tokens; window } = Runner.context r in
               let window =
                 match tokens, window with
                 | Some tokens, Some window when tokens <= window -> window
                 | None, Some window -> window
                 | _ -> model.context_window
               in
               (* A window its context is over is not its model's: unknown. *)
               let window =
                 match tokens with
                 | Some tokens when tokens > window -> 0
                 | _ -> window
               in
               t.model <- { model with context_window = window };
               t.thinking <- settle_thinking t.model t.thinking);
             Option.iter !halted ~f:(fun reason -> broadcast t (Notice reason));
             sweep_orphans t ~main_running:false;
             let cancelled = Cancellation.is_cancelled cancel in
             let current = phys_equal session t.session in
             let unavailable =
               if (not root) || cancelled || not current
               then None
               else unavailable_error added
             in
             let tried =
               let tried = Set.add tried (Model.key t.model) in
               match
                 Option.bind unavailable ~f:(fun _ -> current_account t)
               with
               | None -> tried
               | Some id ->
                 Set.add
                   tried
                   (Model.key t.model ^ "@" ^ Account_ref.to_string id)
             in
             let handover =
               Option.bind
                 (Option.some_if (capabilities t).model_fallback unavailable
                  |> Option.join)
                 ~f:(fun error ->
                   match next_account t ~tried, next_model t ~tried with
                   | Some (account : Login_choice.t), _ ->
                     let from = model_ref t in
                     broadcast
                       t
                       (Notice
                          (sprintf
                             "%s: %s; carrying on with the %s login (%s)"
                             from
                             error
                             account.label
                             (Account_ref.to_string account.ref_)));
                     set_model ~account:account.ref_ t t.model;
                     Some []
                   | None, None ->
                     if not (List.is_empty t.config.fallback_models)
                     then
                       broadcast
                         t
                         (Notice
                            (sprintf
                               "%s cannot continue and no model in \
                                fallback_models is left to hand over to; \
                                /model picks another"
                               (Model.key t.model)));
                     None
                   | None, Some next ->
                     let from = model_ref t in
                     broadcast
                       t
                       (Notice
                          (sprintf
                             "%s: %s; handing over to %s"
                             from
                             error
                             (Model.key next)));
                     set_model t next;
                     Some [ handover_message ~from ~to_:next ~error ])
             in
             let resuming =
               match unavailable, handover with
               | Some error, None -> schedule_resume t ~error
               | None, _ ->
                 t.past_resets <- 0;
                 false
               | Some _, Some _ -> false
             in
             (* A question another session asked is answered by how the run ended,
          unless it carries on: with another model, or once the background
          work it waits for is done. *)
             if
               Option.is_none handover
               && (cancelled || not (Background_tasks.has_running t.background))
             then
               Option.iter t.questions ~f:(fun questions ->
                 Session_questions.run_ended
                   questions
                   ~session:(Session.id session)
                   (run_outcome ~cancelled added));
             (* Steering messages that arrived after the last turn boundary go
       first: they were sent before any follow-up still queued. *)
             if Steer_queue.steers_first t.queue then queue_update t;
             let summarised =
               if not root
               then false
               else if own_loop t
               then (
                 if current && (not cancelled) && not t.shutting_down
                 then auto_compact ~cancel t;
                 false)
               else if current && (not cancelled) && not t.shutting_down
               then
                 composer_auto_compact
                   t
                   ~kind
                   ~added
                   ~cancel
                   ~compact_turn:(fun () ->
                     ignore
                       (Runner.run_turn
                          (runner t)
                          services
                          ~cancel
                          (turn_input
                             t
                             ~context:(Session.messages session)
                             ~prompts:[]
                             ~kind:(Compact { instructions = None }))
                        : Message.t list))
               else false
             in
             (* The goal carries on after a run that ended normally; anything else
       stops it, except a hand-over or a resume, which carry on the run. *)
             let goal_continues =
               match t.goal with
               | Some goal when current && Goal.is_active goal ->
                 let max = t.config.goal_max_continuations in
                 if cancelled
                 then (
                   stop_goal t ~reason:"the run was aborted";
                   false)
                 else if Option.is_some handover || resuming
                 then false
                 else if t.plan_mode
                 then
                   (* The model cannot work towards the goal in plan mode: it
                carries on once the user turns plan mode off. *)
                   false
                 else (
                   match budget_exhausted t, last_stop added with
                   | Some _, _ ->
                     stop_goal t ~reason:"the session's budget is spent";
                     false
                   | None, Some (Error e) ->
                     stop_goal t ~reason:("the run failed: " ^ e);
                     false
                   | None, Some Aborted ->
                     stop_goal t ~reason:"the run was aborted";
                     false
                   | None, (Some (End_turn | Tool_use | Length) | None) ->
                     if goal.continuations >= max
                     then (
                       stop_goal
                         t
                         ~reason:
                           (sprintf
                              "it used all %d automatic continuations"
                              max);
                       false)
                     else true)
               | Some _ | None -> false
             in
             (* After an abort, finished tasks wait for the next prompt (or the next
       one to finish) rather than restarting the run at once. *)
             let cancelled = cancelled || Cancellation.is_cancelled cancel in
             if cancelled || t.shutting_down || not current
             then t.external_wakeup_pending <- false;
             let next =
               if t.shutting_down || stopped t
               then None
               else (
                 match handover with
                 | Some prompts -> Some (`Handover prompts)
                 | None ->
                   if t.external_wakeup_pending && not cancelled
                   then (
                     t.external_wakeup_pending <- false;
                     Some `Autonomous)
                   else (
                     match Steer_queue.take_follow_up t.queue with
                     | Some queued ->
                       queue_update t;
                       Some (`Queued queued)
                     | None ->
                       if
                         (not cancelled)
                         && (Background_tasks.has_undelivered t.background
                             || has_mail t)
                       then Some (`Prompts [])
                       else if goal_continues
                       then (
                         match t.goal with
                         | Some goal ->
                           let goal =
                             { goal with
                               continuations = goal.continuations + 1
                             }
                           in
                           set_goal_state t (Some goal);
                           Some
                             (`Prompts
                                 [ goal_message
                                     t
                                     ~source:
                                       (Goal_continuation
                                          { continuation = goal.continuations
                                          ; max =
                                              t.config.goal_max_continuations
                                          })
                                     (Goal.continuation_message
                                        goal
                                        ~max_continuations:
                                          t.config.goal_max_continuations)
                                 ])
                         | None -> None)
                       else if
                         current
                         && (not cancelled)
                         && Option.is_none handover
                         && (not resuming)
                         && (not t.plan_mode)
                         && Option.is_none (budget_exhausted t)
                         && (not (Background_tasks.has_running t.background))
                         &&
                         match last_stop added with
                         | Some (End_turn | Tool_use | Length) -> true
                         | Some (Error _ | Aborted) | None -> false
                       then (
                         match stop_reminders t with
                         | [] -> None
                         | prompts -> Some (`Prompts prompts))
                       else None))
             in
             (* A hand-over, a queued message, a goal's continuation or a reminder
       carries on: the run's next state says [running] again, with no idle
       moment in between (in which the server would evict a session without
       clients). *)
             Trace.finish
               prompt_span
               ~status:
                 (if Cancellation.is_cancelled cancel then Cancelled else Ok);
             let stops = t.engine_stop_seq in
             finish ~idle:(Option.is_none next);
             if summarised && Option.is_none next && t.engine_stop_seq = stops
             then prewarm t;
             Option.iter next ~f:(function
               | `Handover prompts -> start_run ~tried t prompts
               | `Queued queued ->
                 start_run t [] ~then_:(fun ~cancel ->
                   [ user_message ~cancel t queued ])
               | `Prompts prompts -> start_run t prompts
               | `Autonomous -> start_run ~kind:Autonomous t []);
             if root then auto_describe t))
      ~finally:(fun () ->
        if Option.is_none (Promise.peek finished)
        then (
          if Option.exists t.run ~f:(fun r -> phys_equal r run)
          then t.run <- None;
          t.computer_needs_reset <- true;
          ignore (Computer_consent.revoke t.computer_consent : bool);
          ignore (Promise.try_resolve resolve () : bool);
          Option.iter t.questions ~f:(fun questions ->
            try
              Session_questions.run_ended
                questions
                ~session:(Session.id session)
                Aborted
            with
            | _ -> ()))))

(* A usage limit with no fallback left: resume when it resets, if the
   provider said when. *)
and schedule_resume t ~error =
  if
    (not t.config.resume_on_limit_reset)
    || Usage_limit.credentials_missing error
  then false
  else (
    match Usage_limit.resets_at error with
    | None ->
      broadcast
        t
        (Notice
           (sprintf
              "%s: the usage limit is reached and the provider did not say \
               when it resets, so the run will not resume by itself; send a \
               message to try again, or /model picks another model"
              (limited_by t)));
      false
    | Some reset ->
      let now = Eio.Time.now (Eio.Stdenv.clock t.env) in
      (* A reset time already past (a stale header, a skewed clock) would
         retry at once, again and again: back off instead, from a minute
         up to an hour. *)
      let at, when_ =
        if Float.( > ) reset now
        then (
          t.past_resets <- 0;
          ( reset
          , sprintf
              "when it resets at %s (in %s)"
              (Usage_limit.utc_string reset)
              (duration_hum (reset -. now)) ))
        else (
          let backoff =
            Float.min 3600. (60. *. (2. **. Float.of_int t.past_resets))
          in
          t.past_resets <- t.past_resets + 1;
          ( now +. backoff
          , sprintf
              "in %s (the provider says it reset at %s, which has passed)"
              (duration_hum backoff)
              (Usage_limit.utc_string reset) ))
      in
      arm_resume t ~at;
      broadcast
        t
        (Notice
           (sprintf
              "%s: the usage limit is reached; the run resumes %s: /resume now \
               retries at once, /resume cancel stays stopped"
              (limited_by t)
              when_));
      true)

(* Recorded in the session, so that it is armed again when the session is
   loaded (see [restore_resume]). *)
and arm_resume t ~at =
  if not t.shutting_down
  then (
    cancel_resume_timer t;
    let cancel = Cancellation.create () in
    let resume = { Resume.at; cancel } in
    t.resume <- Some resume;
    Session.set_resume_at t.session (Some at);
    Guarded.fork ~sw:t.sw ~what:"resuming after a usage limit" (fun () ->
      (* A little after the reset, so the provider agrees it has passed. *)
      match
        Cancellation.protect cancel ~f:(fun () -> t.sleep_until (at +. 5.))
      with
      | None -> ()
      | Some () ->
        let rec wait_until_idle () =
          match t.run, t.busy with
          | Some run, _ ->
            (match
               Cancellation.protect cancel ~f:(fun () ->
                 Promise.await run.finished)
             with
             | None -> `Cancelled
             | Some () -> wait_until_idle ())
          | None, Some busy ->
            (match
               Cancellation.protect cancel ~f:(fun () -> Promise.await busy)
             with
             | None -> `Cancelled
             | Some () -> wait_until_idle ())
          | None, None -> `Idle
        in
        (match wait_until_idle () with
         | `Cancelled -> ()
         | `Idle ->
           if
             (not t.shutting_down)
             && Option.exists t.resume ~f:(fun r -> phys_equal r resume)
           then (
             t.resume <- None;
             if Session.gone t.session
             then (
               broadcast
                 t
                 (Notice
                    "the usage limit has reset, but this session was deleted, \
                     so its run does not resume");
               state_changed t)
             else (
               Session.set_resume_at t.session None;
               start_run t [ resume_message ])))))

(* Runs after the turn is over so the user is not kept waiting; [wait_idle]
   still covers it. *)
and auto_describe t =
  let session = t.session in
  if
    (not t.shutting_down)
    && t.auto_describe
    && (not (Session.temporary session))
    && (not (is_external t.model && t.aux_noted))
    && Option.is_none t.describing
    && Session_description.wanted session
  then (
    let finished, resolve = Promise.create () in
    t.describing <- Some finished;
    Fiber.fork ~sw:t.sw (fun () ->
      Exn.protect
        ~f:(fun () ->
          Guarded.run ~what:"describing the session" (fun () ->
            let describe ~allow_external_fallback model =
              Session_description.describe_with
                ~complete:
                  (complete_for_naming t ~model ~allow_external_fallback)
                session
            in
            match with_naming_model t ~f:describe with
            | Ok _ -> if phys_equal session t.session then state_changed t
            | Error e when is_external t.model ->
              (* prigh may have no model of its own to call: said once. *)
              if not t.aux_noted
              then (
                t.aux_noted <- true;
                broadcast
                  t
                  (Notice
                     (sprintf
                        "%s; this session is not described (name it with \
                         /name, or pick a model prigh can call with /naming \
                         model)"
                        (Error.to_string_hum e))))
            | Error e -> broadcast t (Notice (Error.to_string_hum e))))
        ~finally:(fun () ->
          if Option.exists t.describing ~f:(fun p -> phys_equal p finished)
          then t.describing <- None;
          ignore (Promise.try_resolve resolve () : bool))))

and auto_compact ~cancel t =
  if (not t.shutting_down) && not (Cancellation.is_cancelled cancel)
  then (
    let settings = compaction_settings t in
    let should_compact tokens =
      Compaction_settings.should_compact settings t.model ~input_tokens:tokens
    in
    let tokens = (state t).context_tokens in
    let tokens =
      match
        Option.filter
          (Observation_mask.plan (Session.messages t.session))
          ~f:(fun plan ->
            settings.mask_observations
            && Compaction_settings.worth_masking
                 settings
                 t.model
                 ~input_tokens:tokens
                 ~overflowed:false
                 plan)
      with
      | None -> tokens
      | Some plan ->
        (match
           Trace.span
             "mask"
             ~attrs:
               [ "tokens_before", Int tokens
               ; "tokens_saved", Int plan.tokens_saved
               ; "masked", Int plan.masked
               ]
             (fun () ->
                Harness_runner.mask_session t.session ~through:plan.through)
         with
         | Error _ -> tokens
         | Ok _ ->
           broadcast
             t
             (Loop
                (Masked
                   { masked = plan.masked; tokens_saved = plan.tokens_saved }));
           tokens - plan.tokens_saved)
    in
    if should_compact tokens
    then (
      match
        let%bind.Or_error summariser = summariser t in
        Compaction.compact ~env:t.env ~summariser ~cancel t.session
      with
      | Ok outcome -> compacted t outcome
      | Error e ->
        if (not t.shutting_down) && not (Cancellation.is_cancelled cancel)
        then
          broadcast
            t
            (Notice ("auto-compaction failed: " ^ Error.to_string_hum e))))
;;

(* Messages a subagent stopped before taking are not lost silently. *)
let subagent_queue_changed t =
  broadcast t (Subagent_queues (Background_tasks.queues t.background));
  List.iter (Background_tasks.tasks t.background ~kind:Subagent) ~f:(fun task ->
    Option.iter (Background_tasks.Task.inbox task) ~f:(fun inbox ->
      let dropped = Subagent_inbox.take_dropped inbox in
      (* A discarded one belongs to a session no longer shown. *)
      if not (Background_tasks.Task.delivered task)
      then
        List.iter dropped ~f:(fun text ->
          broadcast
            t
            (Notice
               (sprintf
                  "%s stopped before it got your message %S, which was not \
                   delivered: tell the main agent instead"
                  (Background_tasks.Task.id task)
                  (Background_tasks.short_task text))))))
;;

(* A background task finished (or was delivered): an idle agent starts a
   turn to receive it; a running one picks it up at its next turn boundary. *)
let background_changed t =
  sweep_orphans t ~main_running:(is_running t);
  if Background_tasks.has_undelivered t.background
  then if is_running t then signal_steer t else start_run t [];
  state_changed t
;;

(* Seeds subagent ids so they do not repeat ids the model has already seen
   in this conversation: counted on the whole path, as a deletion or a
   compaction may have taken calls out of the context. *)
let subagent_calls messages =
  List.sum
    (module Int)
    messages
    ~f:(function
      | Message.Assistant a ->
        List.count (Message.Assistant.tool_calls a) ~f:(fun call ->
          String.equal call.name "subagent")
      | User _ | Tool_result _ -> 0)
;;

(* Jobs appear as [started job j<n>: ...] results, results of calls moved to
   the background and [[job j<n> ...]] report lines. *)
let last_job_number messages =
  let number_after s ~prefix =
    Option.bind (String.chop_prefix s ~prefix) ~f:(fun rest ->
      Int.of_string_opt (String.take_while rest ~f:Char.is_digit))
  in
  List.fold messages ~init:0 ~f:(fun acc message ->
    let numbers =
      match (message : Message.t) with
      | Tool_result r when String.equal r.tool_name "bash" ->
        Option.to_list
          (Option.first_some
             (number_after r.text ~prefix:"started job j")
             (Option.bind (Tool_bash.moved_job_id r.text) ~f:(fun id ->
                number_after id ~prefix:"j")))
      | User { text; _ } ->
        List.filter_map
          (String.split_lines text)
          ~f:(number_after ~prefix:"[job j")
      | Tool_result _ | Assistant _ -> []
    in
    List.fold numbers ~init:acc ~f:Int.max)
;;

(* A resume the session recorded (before a backend restart, or eviction)
   is armed again while its time is still to come. *)
let restore_resume t =
  match Session.resume_at t.session with
  | None -> ()
  | Some at ->
    if
      t.config.resume_on_limit_reset
      && Float.( > ) at (Eio.Time.now (Eio.Stdenv.clock t.env))
    then arm_resume t ~at
    else Session.set_resume_at t.session None
;;

(* [provider] with requests that name no account sent with [pinned]'s, when
   [pinned] names one of the request model's provider. *)
let with_pinned ~pinned (provider : Provider.t) : Provider.t =
  { name = provider.name
  ; stream =
      (fun request ->
        let request =
          match (request : Provider.Request.t).account, pinned () with
          | None, Some (p, account)
            when Provider_id.equal p request.model.provider ->
            { request with account = Some account }
          | _ -> request
        in
        provider.stream request)
  }
;;

let pinned_account t =
  if is_external t.model
  then None
  else Option.map t.login ~f:(fun a -> t.model.provider, a)
;;

let following_account agent provider =
  with_pinned provider ~pinned:(fun () ->
    Option.bind (agent ()) ~f:pinned_account)
;;

let bind_session tasks current =
  Background_tasks.bind_session tasks (fun () ->
    let session = current () in
    { id = Session.id session
    ; parent = Session.parent session
    ; data_dir = Session.data_dir (Session.path session)
    ; temporary = Session.temporary session
    })
;;

let create_internal
      ~dependency
      ~env
      ~sw
      ~provider
      ?(accounts = fun (_ : Provider_id.t) -> [])
      ?provider_configured
      ~tools
      ~sessions_dir
      ~home
      ?session
      ?model
      ?thinking
      ?(fallback_model = Model.default)
      ?(models = Model_registry.builtin ())
      ?(auto_describe = false)
      ?(backend_host = true)
      ?mcp
      ?(use_default_cwd = true)
      ?max_budget_usd
      ?sleep_until
      ?questions
      ?trace_clock
      ?(offered = fun (_ : Tool.t) -> true)
      ?mcp_settings
      ?mcp_auth
      ?user_info
      ?custom_instructions
      ?runner
      ?external_complete
      ?(direct_available = fun _ -> true)
      ?(known_adapter = default_known_adapter)
      ~cwd
      ()
  =
  let trace_clock =
    Option.value_or_thunk trace_clock ~default:(fun () ->
      Trace.Clock.of_env env)
  in
  let sleep_until =
    match sleep_until with
    | Some f -> f
    | None -> Eio.Time.sleep_until (Eio.Stdenv.clock env)
  in
  let config =
    match dependency with
    | Some _ -> Config.default
    | None ->
      (match Config.load ~home with
       | Ok config -> config
       | Error _ -> Config.default)
  in
  let chat =
    match Option.bind session ~f:Session.approval with
    | Some mode -> mode.chat
    | None -> config.default_chat_mode
  in
  let model =
    match model with
    | Some model -> model
    | None ->
      Option.bind
        (Config.start_model ~chat config)
        ~f:(Model_registry.find models)
      |> Option.value ~default:fallback_model
  in
  let thinking =
    Option.first_some
      thinking
      (if chat then config.chat_thinking else config.default_thinking)
    |> Option.value ~default:Thinking.default
    |> settle_thinking model
  in
  let session =
    match session with
    | Some s -> s
    | None ->
      let cwd =
        match Option.map config.default_cwd ~f:Tool.expand_home with
        | Some dir
          when use_default_cwd
               && (not chat)
               && ((not backend_host) || Sys_unix.is_directory_exn dir) -> dir
        | Some _ | None -> cwd
      in
      Session.create ~dir:sessions_dir ~cwd ()
  in
  let cwd = Session.cwd session in
  let pinned = ref (fun () -> None) in
  let provider = with_pinned provider ~pinned:(fun () -> !pinned ()) in
  let provider_configured =
    match provider_configured with
    | Some f -> f
    | None ->
      fun provider ->
        (not (List.is_empty (accounts provider)))
        || Provider_id.is_custom provider
  in
  let t =
    { dependency
    ; env
    ; sw
    ; provider
    ; runner
    ; external_complete
    ; direct_available
    ; known_adapter
    ; unavailable = None
    ; accounts
    ; provider_configured
    ; login = None
    ; tools
    ; offered
    ; user_info
    ; custom_instructions
    ; sessions_dir
    ; home
    ; models
    ; backend_host_enabled = backend_host
    ; session
    ; cwd
    ; git_branch =
        (if backend_host
         then Option.bind (Git_location.find ~cwd) ~f:(fun l -> l.branch)
         else None)
    ; repo_asked = None
    ; model
    ; harness_model = model
    ; aux_noted = false
    ; thinking
    ; run = None
    ; busy = None
    ; describing = None
    ; auto_describe
    ; queue = Steer_queue.create ()
    ; steer_signal = Eio.Condition.create ()
    ; subscribers = []
    ; config
    ; pending_confirms = String.Table.create ()
    ; judgements = String.Table.create ()
    ; judge_inputs = 0
    ; allowed_calls = Allowed_call.Call.Table.create ()
    ; computer_consent = Computer_consent.create ()
    ; computer_needs_reset = true
    ; unattended = (fun () -> None)
    ; pending_questions = String.Table.create ()
    ; approval_mode = config.approval_mode
    ; plan_mode = false
    ; chat_mode = false
    ; chat_uploads = Chat_upload.create ()
    ; session_rules = []
    ; plan = None
    ; shell_seq = 0
    ; hosts = []
    ; gone_computer = None
    ; host_cwds = String.Table.create ()
    ; host_homes = String.Table.create ()
    ; backend_cwd = cwd
    ; active_host = (if backend_host then Host.backend_id else "")
    ; active_host_name = ""
    ; host_pinned = false
    ; host_returns = String.Map.empty
    ; hosts_changed = Promise.create ()
    ; pending_execs = String.Table.create ()
    ; exec_seq = 0
    ; client = None
    ; told =
        { host = ""
        ; cwd
        ; tools = []
        ; plan_mode = false
        ; chat_mode = false
        ; client = None
        ; user_info = None
        ; custom_instructions = []
        }
    ; background =
        Background_tasks.create
          ~env
          ~sw
          ~first_subagent_id:(subagent_calls (path_messages session) + 1)
          ~first_job_id:(last_job_number (path_messages session) + 1)
          ()
    ; subagent_log = Subagent_log.create ()
    ; subagent_engines = None
    ; mcp
    ; mcp_listings = String.Table.create ()
    ; mcp_refresh = Mcp_refresh.create ()
    ; mcp_settings
    ; mcp_auth
    ; mcp_noticed = String.Set.empty
    ; max_budget_usd
    ; goal = None
    ; review = Review_state.empty
    ; reminders = []
    ; reminder_tracker = Reminder.Tracker.create ()
    ; resume = None
    ; past_resets = 0
    ; sleep_until
    ; questions
    ; trace_clock
    ; tracer = tracer_for ~clock:trace_clock ~config session
    ; noted = []
    ; on_noted = ignore
    ; external_wakeup_pending = false
    ; shutting_down = false
    ; engine_stop_seq = 0
    }
  in
  (pinned := fun () -> pinned_account t);
  if Option.is_none dependency
  then (
    restore_settings t;
    restore_host t;
    restore_told t;
    load_subagent_log t;
    restore_resume t);
  bind_session t.background (fun () -> t.session);
  Background_tasks.connect
    t.background
    ~auto_background:(fun () ->
      match dependency with
      | None -> Config.auto_background t.config
      | Some d ->
        Option.bind
          d.caller.background
          ~f:Background_tasks.auto_background_setting)
    ~emit:(fun event ->
      account t event;
      broadcast t (Loop event))
    ~on_change:(fun () -> background_changed t)
    ~on_queue_change:(fun () -> subagent_queue_changed t);
  t
;;

let create = create_internal ~dependency:None
let megabytes bytes = sprintf "%.1f MB" (Float.of_int bytes /. 1_048_576.)

let check_pasted pasted =
  match
    List.findi pasted ~f:(fun _ p ->
      String.length p > Injected.Pasted.max_bytes)
  with
  | None -> Ok ()
  | Some (i, p) ->
    Or_error.errorf
      "pasted text #%d is %s, over the %s a pasted text may be: attach it as a \
       file instead (prigh-web: its + or drop it on the page; the TUI: save it \
       and @mention its path)"
      (i + 1)
      (megabytes (String.length p))
      (megabytes Injected.Pasted.max_bytes)
;;

let stage_chat_upload t ~session_id ~path data =
  if t.chat_mode && String.equal session_id (Session.id t.session)
  then Chat_upload.add t.chat_uploads ~path data
  else Or_error.error_string "Chat session changed. Attach the file again."
;;

(* What [prompt], [steer] and [follow_up] queue: the text with its skill
   expanded, or the answer through a component. *)
let to_queue t ~attachments ~pasted ~images ~client ~ui_action text =
  match ui_action with
  | None when t.chat_mode && Option.is_some (Skill.invocation text) ->
    Or_error.error_string
      "skills are read on the tool host, and chat mode has none: leave chat \
       mode (/mode) to use one"
  | Some _
    when not
           (List.is_empty attachments
            && List.is_empty pasted
            && List.is_empty images) ->
    Or_error.error_string
      "a prompt with ui_action takes no attachments, pasted texts or images: \
       send them in a message of their own"
  | Some action ->
    Or_error.map
      (Ui_action.check action (path_messages t.session))
      ~f:(fun () ->
        { Queued.text = Ui_action.summary action
        ; expanded = None
        ; source = None
        ; attachments = []
        ; chat_files = []
        ; pasted = []
        ; images = []
        ; client
        ; ui_action = Some action
        })
  | None ->
    let%bind.Or_error () = check_pasted pasted in
    let%bind.Or_error chat_files =
      Chat_upload.resolve t.chat_uploads ~chat:t.chat_mode attachments
    in
    Or_error.map (expand_skill t text) ~f:(fun expanded ->
      { Queued.text
      ; expanded
      ; source = None
      ; attachments
      ; chat_files
      ; pasted
      ; images
      ; client
      ; ui_action = None
      })
;;

(* Why a message cannot start a run now: outside chat mode, it needs a
   tool host. *)
let cannot_start t =
  match t.unavailable with
  | Some _ as unavailable -> unavailable
  | None ->
    (match budget_exhausted t with
     | Some _ as exhausted -> exhausted
     | None -> if t.chat_mode then None else no_host t)
;;

let prompt
      ?(attachments = [])
      ?(pasted = [])
      ?(images = [])
      ?client
      ?ui_action
      t
      text
  =
  let running () =
    Or_error.error_string "a run is already in progress; use steer or follow_up"
  in
  if is_busy t
  then running ()
  else if Option.is_some (cannot_start t)
  then Or_error.error_string (Option.value_exn (cannot_start t))
  else
    Or_error.bind
      (to_queue t ~attachments ~pasted ~images ~client ~ui_action text)
      ~f:(fun queued ->
        if is_busy t
        then running ()
        else
          Ok
            (start_run t [] ~then_:(fun ~cancel ->
               [ user_message ~cancel t queued ])))
;;

let enqueue_queued t kind queued =
  if is_busy t
  then (
    Steer_queue.push t.queue kind queued;
    if is_running t && Steer_queue.Kind.equal kind Steer then signal_steer t;
    queue_update t)
  else start_run t [] ~then_:(fun ~cancel -> [ user_message ~cancel t queued ])
;;

let enqueue
      t
      kind
      ?(attachments = [])
      ?(pasted = [])
      ?(images = [])
      ?client
      ?ui_action
      text
  =
  match if is_busy t then budget_exhausted t else cannot_start t with
  | Some reason -> Or_error.error_string reason
  | None ->
    Or_error.map
      (to_queue t ~attachments ~pasted ~images ~client ~ui_action text)
      ~f:(enqueue_queued t kind)
;;

let steer ?attachments ?pasted ?images ?client t text =
  enqueue t Steer ?attachments ?pasted ?images ?client text
;;

let follow_up ?attachments ?pasted ?images ?client ?ui_action t text =
  enqueue t Follow_up ?attachments ?pasted ?images ?client ?ui_action text
;;

(* Queued text is restored verbatim: attachments are only inlined when the
   message is actually sent. *)
let abort_queued t =
  t.external_wakeup_pending <- false;
  let restored =
    List.filter (Steer_queue.take_all t.queue) ~f:(fun (q : Queued.t) ->
      Option.is_none q.ui_action)
  in
  queue_update t;
  Option.iter t.run ~f:(fun run -> Cancellation.cancel run.cancel);
  if Option.is_some t.resume
  then (
    cancel_resume_timer t;
    broadcast t (Notice "the automatic resume is cancelled");
    state_changed t);
  restored
;;

let abort t = List.map (abort_queued t) ~f:(fun (q : Queued.t) -> q.text)

let rec wait_idle t =
  match t.run, t.busy, t.describing with
  | Some run, _, _ ->
    Promise.await run.finished;
    wait_idle t
  | None, Some busy, _ ->
    Promise.await busy;
    wait_idle t
  | None, None, Some describing ->
    Promise.await describing;
    wait_idle t
  | None, None, None ->
    if Background_tasks.has_running t.background
    then (
      Background_tasks.wait_all t.background;
      wait_idle t)
    else Mcp_refresh.wait t.mcp_refresh
;;

let fail_pending_questions t (outcome : Session_questions.Outcome.t) =
  Option.iter t.questions ~f:(fun questions ->
    ignore (mail t : Message.t list);
    Session_questions.run_ended
      questions
      ~session:(Session.id t.session)
      outcome)
;;

let check_mail t =
  if has_mail t
  then
    if t.shutting_down
    then fail_pending_questions t Aborted
    else (
      match t.unavailable with
      | Some reason -> fail_pending_questions t (Failed reason)
      | None ->
        if is_running t
        then signal_steer t
        else if Option.is_none t.busy
        then start_run t [])
;;

let has_running_subagents t =
  Background_tasks.has_running ~kind:Subagent t.background
;;

let has_running_background t = Background_tasks.has_running t.background
let has_undelivered_background t = Background_tasks.has_undelivered t.background
let running_background t = Background_tasks.running_count t.background

let has_managed_subagent t ~agent_id =
  Result.is_ok (Background_tasks.find t.background ~kind:Subagent agent_id)
  || Background_tasks.is_parked t.background agent_id
;;

let set_subagent_engines t engines = t.subagent_engines <- engines
let subagent_engines t = t.subagent_engines
let set_external_complete t f = t.external_complete <- f
let set_direct_available t f = t.direct_available <- f
let set_known_adapter t f = t.known_adapter <- f

let harness_model t =
  if t.provider_configured t.harness_model.provider
  then t.harness_model
  else Option.value (live_direct_model t) ~default:t.harness_model
;;

let add_spend t ~usage ~cost_usd =
  ignore (Session.add_spend t.session ~usage ~cost_usd : Session.Entry.t)
;;

let steer_subagent t ~agent_id ~kind text =
  let%bind.Or_error () =
    if has_managed_subagent t ~agent_id then Ok () else require t Steer_subagent
  in
  Background_tasks.send t.background ~id:agent_id kind ~from:User text
;;

let dequeue_subagent t ~agent_id =
  let%bind.Or_error () =
    if has_managed_subagent t ~agent_id then Ok () else require t Steer_subagent
  in
  Or_error.map
    (Background_tasks.inbox_of t.background agent_id)
    ~f:Subagent_inbox.pop_last
;;

let remove_subagent_queued t ~agent_id ~queue ~index ~text =
  let%bind.Or_error () =
    if has_managed_subagent t ~agent_id then Ok () else require t Steer_subagent
  in
  Or_error.bind
    (Background_tasks.inbox_of t.background agent_id)
    ~f:(fun inbox -> Subagent_inbox.remove inbox queue ~index ~text)
;;

let subagent_queues t = Background_tasks.queues t.background

let cancel_subagent t ~agent_id =
  Background_tasks.cancel t.background ~kind:Subagent agent_id
;;

let cancel_background ?discard t =
  Background_tasks.cancel_all ?discard t.background
;;

let report_interrupted_subagents t =
  if
    (not (is_running t))
    && Option.is_none t.resume
    && Subagent_log.has_interrupted t.subagent_log
  then start_run t []
;;

let external_woke t =
  if not t.shutting_down
  then
    if is_running t
    then t.external_wakeup_pending <- true
    else start_run ~kind:Autonomous t []
;;

let run_child
      ~sw
      ~caller
      ~session
      ~agent_id
      ~provider
      ~runner
      ~model
      ~thinking
      ~tools
      ~inbox
      ~emit
      ~stop
      ~prompts
  =
  let d =
    { Dependency.caller; inbox; emit; stop; added_rev = []; failed = None }
  in
  let t =
    create_internal
      ~dependency:(Some d)
      ~env:caller.env
      ~sw
      ~provider
      ~runner
      ~tools
      ~session
      ~model
      ~thinking
      ~cwd:(Session.cwd session)
      ~backend_host:false
      ~sessions_dir:(Filename.dirname (Session.path session))
      ~home:""
      ()
  in
  t.chat_mode <- caller.chat;
  subscribe t ~f:(function
    | Loop event -> emit event
    | _ -> ());
  let run () =
    start_run t prompts;
    (* Only observe quiescence here. Job completions go through
       background_changed even when the last run has gone idle. *)
    let rec settle () =
      match t.run with
      | Some run ->
        Promise.await run.finished;
        settle ()
      | None when t.shutting_down || stopped t -> ()
      | None ->
        (match
           Option.value_map inbox ~default:[] ~f:Subagent_inbox.take_all
         with
         | _ :: _ as messages ->
           start_run t messages;
           settle ()
         | [] when Background_tasks.has_running t.background ->
           let wait () = Background_tasks.wait_all t.background in
           (match inbox with
            | None -> wait ()
            | Some i -> Fiber.first wait (fun () -> Subagent_inbox.await i));
           settle ()
         | [] ->
           Option.iter inbox ~f:(fun i ->
             ignore (Subagent_inbox.close_if_empty i : bool)))
    in
    ignore (Cancellation.protect caller.cancel ~f:settle : unit option);
    t.shutting_down <- true;
    Option.iter t.run ~f:(fun r -> Cancellation.cancel r.cancel);
    let left =
      List.filter
        (Background_tasks.tasks t.background ~kind:Job)
        ~f:Background_tasks.Task.running
    in
    Background_tasks.cancel_all t.background ~discard:true;
    wait_idle t;
    Option.iter d.failed ~f:raise;
    List.rev d.added_rev, left
  in
  match caller.background with
  | None -> run ()
  | Some parent ->
    Background_tasks.with_child parent ~agent_id t.background ~f:run
;;

let shutdown t =
  t.shutting_down <- true;
  t.external_wakeup_pending <- false;
  fail_pending_questions t Aborted;
  Subagent_log.detach t.subagent_log;
  Mcp_refresh.cancel t.mcp_refresh;
  cancel_background ~discard:true t;
  (* Stop this process's timer without withdrawing the saved resume. *)
  Option.iter t.resume ~f:(fun r ->
    t.resume <- None;
    Cancellation.cancel r.cancel);
  ignore (abort t : string list);
  stop_engine t
;;

let jobs t = Background_tasks.tasks t.background ~kind:Job
let kill_job t ~job_id = Background_tasks.cancel t.background ~kind:Job job_id

let job_output t ~job_id ~lines =
  Or_error.map
    (Background_tasks.find t.background ~kind:Job job_id)
    ~f:(fun task ->
      Tool_jobs.output_text
        task
        ~now:(Eio.Time.now (Eio.Stdenv.clock t.env))
        ~lines
        ~offset:0)
;;

let start_job t ~command =
  Tool_bash.start_job
    t.background
    ~command
    ~run:(fun ~id ~cancel ~stdin ~on_output ->
      active_host_exec
        ~wait:true
        t
        ~stdin
        ~cancel
        ~on_output
        ~call_id:id
        ~cwd:t.cwd
        ~name:"bash"
        ~arguments:
          (Tool_bash.foreground_arguments
             (`Object [ "command", `String command ]))
        ())
;;

let subagents t = Subagent_log.summaries t.subagent_log
let subagent t key = Subagent_log.find t.subagent_log key

let pending_confirms t =
  Hashtbl.data t.pending_confirms
  |> List.map ~f:(fun (w : Waiting_confirm.t) -> w.pending)
  |> List.sort ~compare:(fun (a : Pending_confirm.t) b ->
    String.compare a.call_id b.call_id)
;;

let dequeue t =
  let popped = Steer_queue.pop_last t.queue in
  Option.iter popped ~f:(fun _ -> queue_update t);
  popped
;;

let remove_queued t ~queue ~index ~text =
  Steer_queue.remove t.queue queue ~index ~matches:(fun (item : Queued.t) ->
    Option.for_all text ~f:(String.equal item.text))
  |> Or_error.map ~f:(fun item ->
    queue_update t;
    item)
;;

(* Serialises operations that suspend across host or model calls so a
   concurrent run, compaction, shell command, rewind or directory change
   cannot interleave across the suspension point. *)
let with_exclusive t ~error f =
  if t.shutting_down
  then Or_error.error_string "session is shutting down"
  else if is_busy t
  then Or_error.error_string error
  else (
    let finished, resolve = Promise.create () in
    t.busy <- Some finished;
    Exn.protect ~f ~finally:(fun () ->
      if Option.exists t.busy ~f:(fun p -> phys_equal p finished)
      then t.busy <- None;
      ignore (Promise.try_resolve resolve () : bool);
      if (not t.shutting_down) && not (is_busy t)
      then (
        if Steer_queue.steers_first t.queue then queue_update t;
        match Steer_queue.take_follow_up t.queue with
        | Some queued ->
          queue_update t;
          start_run t [] ~then_:(fun ~cancel ->
            [ user_message ~cancel t queued ])
        | None ->
          if Background_tasks.has_undelivered t.background || has_mail t
          then start_run t [])))
;;

let shell t ~command ~add_to_context =
  with_exclusive
    t
    ~error:"cannot run a shell command while a run is in progress"
    (fun () ->
       let call_id = sprintf "shell-%d" t.shell_seq in
       t.shell_seq <- t.shell_seq + 1;
       let call : Content.Tool_call.t =
         { id = call_id
         ; name = "shell"
         ; arguments = Json.to_string (`Object [ "command", `String command ])
         ; extra = None
         }
       in
       let output = Buffer.create 1024 in
       broadcast t (Loop (Tool_start call));
       let result =
         host_exec
           t
           ~cancel:Cancellation.never
           ~on_output:(fun chunk ->
             Buffer.add_string output chunk;
             broadcast t (Loop (Tool_output { call_id; chunk })))
           ~call_id
           ~cwd:t.cwd
           ~name:"bash"
           ~arguments:
             (`Object [ "command", `String command; "timeout", `Number "120" ])
       in
       broadcast
         t
         (Loop
            (Tool_end
               { call
               ; result =
                   { Message.Tool_result.tool_call_id = call_id
                   ; tool_name = "shell"
                   ; text = result.text
                   ; is_error = result.is_error
                   ; images = []
                   }
               }));
       if add_to_context
       then (
         let truncated = Truncate.head (Buffer.contents output) in
         let output =
           if truncated.truncated
           then
             sprintf
               "[output truncated: showing the first part of %d lines / %d \
                bytes]\n\
                %s"
               truncated.total_lines
               truncated.total_bytes
               truncated.text
           else truncated.text
         in
         let message =
           Message.user
             ~origin:{ Injected.empty with source = Some (Shell { command }) }
             (sprintf "$ %s\n%s" command output)
         in
         broadcast t (Loop (Message_start message));
         ignore (Session.append_message t.session message : Session.Entry.t);
         broadcast t (Loop (Message_end message));
         state_changed t);
       Ok result)
;;

let set_thinking t thinking =
  Or_error.map (Model.check_thinking t.model thinking) ~f:(fun thinking ->
    t.thinking <- thinking;
    ignore
      (Session.set_model t.session ~model:(Model.key t.model) ~thinking
       : Session.Entry.t);
    state_changed t)
;;

let compact ?instructions t =
  let%bind.Or_error () = require t Compact in
  if t.shutting_down
  then Or_error.error_string "session is shutting down"
  else if is_busy t
  then Or_error.error_string "cannot compact while a run is in progress"
  else if (not (own_loop t)) && agent_summarises t
  then (
    let stops = t.engine_stop_seq in
    let result =
      with_exclusive
        t
        ~error:"cannot compact while a run is in progress"
        (fun () ->
           let result =
             summarise_for_agent ?instructions t
             |> Or_error.map ~f:(fun (outcome : Compaction.Outcome.t) ->
               outcome.summary)
           in
           state_changed t;
           result)
    in
    if t.engine_stop_seq = stops then prewarm t;
    result)
  else if not (own_loop t)
  then (
    (* The external harness compacts its own context, in a run of its own;
       the reply waits for it as for prigh's compaction. *)
    let before = List.length (Session.messages t.session) in
    start_run ~kind:(Compact { instructions }) t [];
    Option.iter t.run ~f:(fun run -> Promise.await run.finished);
    match
      List.find_map
        (List.rev (List.drop (Session.messages t.session) before))
        ~f:(function
          | Message.Assistant a -> Some a.stop_reason
          | User _ | Tool_result _ -> None)
    with
    | Some (Error message) -> Or_error.error_string message
    | Some _ | None -> Ok "")
  else
    with_exclusive
      t
      ~error:"cannot compact while a run is in progress"
      (fun () ->
         Trace.run t.tracer (fun () ->
           let%bind.Or_error summariser = summariser t in
           Compaction.compact ~env:t.env ~summariser ?instructions t.session)
         |> Or_error.map ~f:(fun (outcome : Compaction.Outcome.t) ->
           compacted t outcome;
           state_changed t;
           outcome.summary))
;;

(* ---- /diff, /review, /init ------------------------------------------ *)

let git_diff ?path ?base ?dir ?rev ?direct ?default_base t =
  host_exec
    t
    ~cancel:Cancellation.never
    ~on_output:ignore
    ~call_id:"git_diff"
    ~cwd:t.cwd
    ~name:Git_diff.op
    ~arguments:(Git_diff.args ?path ?base ?dir ?rev ?direct ?default_base ())
  |> Git_diff.of_tool_result
;;

let git_refs ?dir t =
  host_exec
    t
    ~cancel:Cancellation.never
    ~on_output:ignore
    ~call_id:"git_refs"
    ~cwd:t.cwd
    ~name:Git_diff.refs_op
    ~arguments:(Git_diff.refs_args ?dir ())
  |> Git_diff.refs_of_tool_result
;;

let git_show ?dir t ~rev ~path =
  host_exec
    t
    ~cancel:Cancellation.never
    ~on_output:ignore
    ~call_id:"git_show"
    ~cwd:t.cwd
    ~name:Git_diff.show_op
    ~arguments:(Git_diff.show_args ?dir ~rev ~path ())
  |> Git_diff.shown_of_tool_result
;;

(* A path for the active host, relative to the session cwd; [~] stays for
   the host to expand ([$resolve_dir], [$make_dir]). *)
let host_relative t path =
  if Filename.is_absolute path || String.is_prefix path ~prefix:"~"
  then path
  else Filename.concat t.cwd path
;;

(* A directory on the active host as an absolute path, [~] expanded there. *)
let host_dir t path =
  if String.is_prefix path ~prefix:"~"
  then (
    match find_host t t.active_host with
    | None -> Or_error.error_string (host_unavailable_message t)
    | Some host -> resolve_dir_on t host path)
  else Ok (host_relative t path)
;;

(* ---- worktrees ------------------------------------------------------ *)

let worktree_call ?cwd t ~name ~arguments =
  match Option.value_map cwd ~default:(Ok t.cwd) ~f:(host_dir t) with
  | Error e -> Tool.Result.error (Error.to_string_hum e)
  | Ok cwd ->
    host_exec
      t
      ~cancel:Cancellation.never
      ~on_output:ignore
      ~call_id:"worktree"
      ~cwd
      ~name
      ~arguments
;;

let worktrees ?cwd t =
  worktree_call
    ?cwd
    t
    ~name:Worktree.list_op
    ~arguments:(Worktree.list_args ~dir:t.config.worktrees_dir)
  |> Worktree.listing_of_result
;;

let create_worktree ?cwd t ~branch ~base =
  worktree_call
    ?cwd
    t
    ~name:Worktree.create_op
    ~arguments:
      (Worktree.create_args ~dir:t.config.worktrees_dir ~branch ~base ())
  |> Worktree.created_of_result
;;

let remove_worktree ?cwd t ~path ~force =
  worktree_call
    ?cwd
    t
    ~name:Worktree.remove_op
    ~arguments:
      (Worktree.remove_args ~dir:t.config.worktrees_dir ~path ~force ())
  |> Worktree.removed_of_result
;;

(* A command's prompt: sent now when idle, otherwise after the current run
   like a follow-up. *)
let command_prompt ?client t ~text ~expanded ~source =
  match budget_exhausted t with
  | Some reason -> Or_error.error_string reason
  | None ->
    enqueue_queued
      t
      Follow_up
      { Queued.text
      ; expanded = Some expanded
      ; source = Some source
      ; attachments = []
      ; chat_files = []
      ; pasted = []
      ; images = []
      ; client
      ; ui_action = None
      };
    Ok ()
;;

let review ?client t ~args =
  let open Or_error.Let_syntax in
  let first, rest = Review.split_args args in
  let%bind target, diff, instructions =
    let uncommitted ~instructions =
      let%map diff = git_diff t in
      Review.Target.Uncommitted, diff, instructions
    in
    match first with
    | None -> uncommitted ~instructions:None
    | Some base ->
      (match git_diff t ~base with
       | Ok diff ->
         Ok
           ( Review.Target.Base { base; merge_base = diff.against }
           , diff
           , Option.some_if (not (String.is_empty rest)) rest )
       | Error e when Git_diff.is_unknown_revision (Error.to_string_hum e) ->
         uncommitted ~instructions:(Some (String.strip args))
       | Error _ as e -> e)
  in
  if String.is_empty (String.strip diff.diff)
  then Or_error.error_string (Review.nothing_to_review target ~root:diff.root)
  else
    command_prompt
      ?client
      t
      ~text:(String.strip ("/review " ^ String.strip args))
      ~expanded:(Review.prompt ~target ~instructions diff)
      ~source:(Review { target = Review.Target.describe target })
;;

let init ?client t =
  command_prompt
    ?client
    t
    ~text:"/init"
    ~expanded:(Init_prompt.prompt ~cwd:t.cwd)
    ~source:Init
;;

let review_state t = t.review

let submit_review ?client ?root t =
  match budget_exhausted t with
  | Some reason -> Or_error.error_string reason
  | None ->
    Or_error.map
      (update_review t ~f:(fun review ->
         Or_error.map
           (Review_state.submit ?root review)
           ~f:(fun (text, n, changes) -> (text, n), changes)))
      ~f:(fun (text, count) ->
        enqueue_queued
          t
          Steer
          { Queued.text =
              (if count = 1
               then "Review comment"
               else sprintf "%d review comments" count)
          ; expanded = Some text
          ; source = Some (Review_comments { count })
          ; attachments = []
          ; chat_files = []
          ; pasted = []
          ; images = []
          ; client
          ; ui_action = None
          };
        count)
;;

let decide_proposal ?by t ~id ~post ~accept =
  let open Or_error.Let_syntax in
  let%bind comment, edits = Review_state.proposal t.review ~id ~post in
  let state : Review_comment.Proposal.State.t =
    if not accept
    then Rejected
    else (
      let result =
        host_exec
          t
          ~cancel:Cancellation.never
          ~on_output:ignore
          ~call_id:"review"
          ~cwd:comment.root
          ~name:"edit"
          ~arguments:
            (`Object
                [ "path", `String (Review_comment.file comment)
                ; ( "edits"
                  , `Array
                      (List.map edits ~f:(fun (e : Review_comment.Edit.t) ->
                         `Object
                           [ "old_text", `String e.old_text
                           ; "new_text", `String e.new_text
                           ])) )
                ])
      in
      if result.is_error then Failed (String.strip result.text) else Accepted)
  in
  update_review_file
    ?by
    t
    ~root:comment.root
    ~path:comment.path
    ~action:(if accept then Accepted else Rejected)
    ~f:(fun review -> Review_state.decide review ~id ~post state ~at:(now t))
;;

let review_since t ~root ?path ?index () =
  let open Or_error.Let_syntax in
  let paths =
    match path with
    | Some path -> [ path ]
    | None ->
      Map.keys t.review.snapshots
      |> List.filter_map ~f:(fun (k : Review_state.File_key.t) ->
        Option.some_if (Option.exists k.root ~f:(String.equal root)) k.path)
  in
  List.map paths ~f:(fun path ->
    let%bind current = read_review_file t ~root ~path in
    Review_state.since t.review ~root ~path ?index ~current ())
  |> Or_error.all
;;

(* ---- budget, goal and resume ----------------------------------------- *)

let set_budget t usd =
  match usd with
  | Some usd when Float.( <= ) usd 0. || not (Float.is_finite usd) ->
    Or_error.errorf
      "a budget must be a positive number of dollars, e.g. /budget 5 (or \
       /budget off)"
  | _ ->
    ignore (Session.set_budget t.session ~usd : Session.Entry.t);
    state_changed t;
    Ok ()
;;

let goal_prompt t goal =
  if is_running t
  then ()
  else
    start_run
      t
      [ goal_message
          t
          ~source:(Goal_start { goal = goal.Goal.text })
          (Goal.start_message goal)
      ]
;;

let set_goal t text =
  let text = String.strip text in
  if String.is_empty text
  then
    Or_error.error_string
      "say what done means, e.g. /goal all tests pass (/goal off clears it)"
  else (
    match Option.first_some t.unavailable (budget_exhausted t) with
    | Some reason -> Or_error.error_string reason
    | None ->
      let goal = Goal.create text in
      set_goal_state t (Some goal);
      state_changed t;
      goal_prompt t goal;
      Ok ())
;;

let clear_goal t =
  match t.goal with
  | None -> Or_error.error_string "there is no goal; /goal TEXT sets one"
  | Some _ ->
    set_goal_state t None;
    state_changed t;
    Ok ()
;;

let resume_goal t =
  match t.goal with
  | None -> Or_error.error_string "there is no goal; /goal TEXT sets one"
  | Some goal when Goal.is_active goal ->
    Or_error.error_string "the goal is already active"
  | Some goal ->
    (match Option.first_some t.unavailable (budget_exhausted t) with
     | Some reason -> Or_error.error_string reason
     | None ->
       let goal = { goal with status = Active; continuations = 0 } in
       set_goal_state t (Some goal);
       state_changed t;
       goal_prompt t goal;
       Ok ())
;;

(* ---- reminders --------------------------------------------------------- *)

let set_reminders t reminders =
  t.reminders <- reminders;
  ignore (Session.set_reminders t.session reminders : Session.Entry.t);
  state_changed t
;;

let reminders t = t.reminders

let add_reminder t ~text trigger =
  Or_error.map
    (Reminder.create ~taken:(Session.reminder_names t.session) ~text trigger)
    ~f:(fun reminder ->
      set_reminders t (t.reminders @ [ reminder ]);
      reminder)
;;

let no_reminders = "there are no reminders; /remind stop TEXT adds one"

let remove_reminder t name =
  let name = String.strip name in
  match
    List.partition_tf t.reminders ~f:(fun (r : Reminder.t) ->
      String.equal r.name name)
  with
  | _ :: _, rest ->
    set_reminders t rest;
    Ok ()
  | [], [] -> Or_error.errorf "no reminder %S: %s" name no_reminders
  | [], rest ->
    Or_error.errorf
      "no reminder %S; the session's are %s (/remind lists them)"
      name
      (String.concat
         ~sep:", "
         (List.map rest ~f:(fun (r : Reminder.t) -> r.name)))
;;

let clear_reminders t =
  match t.reminders with
  | [] -> Or_error.error_string no_reminders
  | _ :: _ ->
    set_reminders t [];
    Ok ()
;;

(* Leaving plan mode while idle carries on an active goal, which waited for
   the user to leave it. *)
let set_mode ?approval ?plan ?chat t =
  let was_planning = t.plan_mode in
  switch_mode ?approval ?plan ?chat t;
  match t.goal with
  | Some goal
    when was_planning
         && (not t.plan_mode)
         && Goal.is_active goal
         && (not (is_running t))
         && Option.is_none (budget_exhausted t)
         && goal.continuations < t.config.goal_max_continuations ->
    let goal = { goal with continuations = goal.continuations + 1 } in
    set_goal_state t (Some goal);
    start_run
      t
      [ goal_message
          t
          ~source:
            (Goal_continuation
               { continuation = goal.continuations
               ; max = t.config.goal_max_continuations
               })
          (Goal.continuation_message
             goal
             ~max_continuations:t.config.goal_max_continuations)
      ]
  | Some _ | None -> ()
;;

let no_resume =
  "no run is waiting for a usage limit to reset (one is scheduled when a run \
   stops at a limit whose reset time the provider gives)"
;;

let cancel_resume t =
  match t.resume with
  | None -> Or_error.error_string no_resume
  | Some _ ->
    cancel_resume_timer t;
    state_changed t;
    Ok ()
;;

let resume_pending t = Option.is_some t.resume

let resume_now t =
  match t.resume with
  | None -> Or_error.error_string no_resume
  | Some _ ->
    cancel_resume_timer t;
    if is_running t then state_changed t else start_run t [ resume_message ];
    Ok ()
;;

(* The last reply failed: a run with no new prompt sends the conversation
   again (the failed reply has no content to send). *)
let last_reply_failed t =
  List.find_map
    (List.rev (Session.messages t.session))
    ~f:(function
      | Message.Assistant a ->
        Some
          (match a.stop_reason with
           | Error _ -> true
           | Aborted | End_turn | Tool_use | Length -> false)
      | User _ | Tool_result _ -> None)
  |> Option.value ~default:false
;;

let downsize_images t =
  let%bind.Or_error () = require t Downsize_images in
  if not t.model.supports_images
  then
    Or_error.errorf
      "%s cannot see images: its requests leave them out"
      t.model.name
  else (
    let limit = Image_limit.tighten t.model in
    let retried = (not (is_running t)) && last_reply_failed t in
    if retried then start_run t [];
    Ok (limit, retried))
;;

let btw t ~question ~cancel ~on_delta =
  let%bind.Or_error () = require t Btw in
  let session = t.session in
  let model = t.model in
  let system =
    match Session.system_prompt session with
    | Some text -> text
    | None -> build_system_prompt ~cancel (environment t) t
  in
  let request =
    Btw.request
      ~cache_key:(Session.id session)
      ~model
      ~system
      ~messages:(Session.messages session)
      ~question
      ()
  in
  let reply =
    t.provider.stream request ~cancel ~on_event:(function
      | Text_delta text -> on_delta text
      | Thinking_delta _
      | Thinking_signature _
      | Tool_call_start _
      | Tool_call_delta _
      | Server_tool_use _
      | Server_tool_result _ -> ())
  in
  let cost_usd = Model.cost_usd model reply.usage in
  ignore
    (Session.add_spend session ~usage:reply.usage ~cost_usd : Session.Entry.t);
  if phys_equal session t.session then state_changed t;
  match reply.stop_reason with
  | Error e -> Or_error.error_string e
  | Aborted -> Or_error.error_string "cancelled"
  | End_turn | Tool_use | Length -> Ok (reply, cost_usd)
;;

let complete t ~model ~system ~user ~max_tokens ~cancel ~on_delta =
  let session = t.session in
  let model_key = Model.key model in
  let allow_external_fallback =
    (not (is_external model))
    && String.equal model_key (Model.key t.harness_model)
    && (not
          (Option.equal String.equal t.config.generate_model (Some model_key)))
    && not (Option.equal String.equal t.config.naming_model (Some model_key))
  in
  match
    complete_raw
      t
      ~model
      ~allow_external_fallback
      ~system
      ~user
      ~max_tokens
      ~cancel
      ~on_delta
  with
  | Error (`Error e) -> Or_error.errorf "%s: %s" (Model.key model) e
  | Error `Aborted -> Or_error.error_string "cancelled"
  | Ok (raw, used_model, usage, cost_usd) ->
    ignore (Session.add_spend session ~usage ~cost_usd : Session.Entry.t);
    if phys_equal session t.session then state_changed t;
    (match String.strip raw with
     | "" -> Or_error.errorf "%s replied with nothing: try again" used_model
     | text -> Ok { Completion.text; model = used_model; cost_usd })
;;

(* With [keep_host] (a new session or a fork) the session carries on where
   this one is; otherwise it goes where it last ran. *)
let replace_session t session ~keep_host =
  ignore (abort t);
  cancel_resume_timer t;
  Background_tasks.cancel_all ~discard:true t.background;
  wait_idle t;
  Background_tasks.forget_finished t.background;
  (* The old session's engine drives its own thread: the new one gets its
     own, from whoever attaches it. *)
  Option.iter t.runner ~f:Runner.close;
  t.runner <- None;
  t.external_wakeup_pending <- false;
  t.unavailable <- None;
  t.aux_noted <- false;
  t.session <- session;
  t.chat_uploads <- Chat_upload.create ();
  Hashtbl.clear t.judgements;
  t.tracer <- tracer_for ~clock:t.trace_clock ~config:t.config session;
  Reminder.Tracker.reset t.reminder_tracker;
  load_subagent_log t;
  if keep_host then record_location t else t.cwd <- Session.cwd session;
  restore_host t;
  t.repo_asked <- None;
  refresh_location t;
  restore_settings t;
  restore_told t;
  (match List.hd (hosts t) with
   | Some host when String.is_empty t.active_host ->
     activate_host t host ~cwd:host.cwd ~pinned:false
   | Some _ | None -> ());
  restore_resume t;
  state_changed t;
  report_interrupted_subagents t
;;

let new_session t =
  replace_session
    t
    (Session.create ~dir:t.sessions_dir ~cwd:t.cwd ())
    ~keep_host:true;
  start_in_default_mode t
;;

let switch_session t ~path =
  Or_error.map (Session.load path) ~f:(fun session ->
    replace_session t session ~keep_host:false)
;;

let fork t ?at () =
  let%bind.Or_error () = require t Fork in
  Or_error.map
    (Session.fork ?at t.session ~dir:t.sessions_dir)
    ~f:(fun session -> replace_session t session ~keep_host:true)
;;

let unless_running t ~doing f =
  if is_busy t
  then
    Or_error.errorf
      "cannot %s while a run is in progress: wait for the run to end or abort \
       it (Esc)"
      doing
  else
    Or_error.map (f t.session) ~f:(fun result ->
      state_changed t;
      result)
;;

let trim t ~before =
  let%bind.Or_error () = require t Context_edit in
  unless_running t ~doing:"trim" (Session.append_trim ~before)
;;

let trim_after t ~after =
  let%bind.Or_error () = require t Context_edit in
  unless_running t ~doing:"trim" (Session.append_trim_after ~after)
;;

let untrim ?entry t =
  let%bind.Or_error () = require t Context_edit in
  unless_running t ~doing:"undo a trim" (Session.append_untrim ?entry)
;;

let delete_message t ~message =
  let%bind.Or_error () = require t Context_edit in
  unless_running t ~doing:"delete a message" (Session.append_delete ~message)
;;

let undelete ?entry t =
  let%bind.Or_error () = require t Context_edit in
  unless_running t ~doing:"undo a deletion" (Session.append_undelete ?entry)
;;

let rewind t ~to_ =
  let%bind.Or_error () = require t Rewind in
  with_exclusive t ~error:"cannot rewind while a run is in progress" (fun () ->
    let%bind.Or_error () = Runner.rewind (runner t) t.session ~to_ in
    Or_error.map (Session.rewind t.session ~to_) ~f:(fun () ->
      t.plan <- Plan.latest (path_messages t.session);
      restore_told t;
      state_changed t))
;;

let set_session_name t name =
  ignore (Session.set_name t.session ~name : Session.Entry.t);
  state_changed t
;;

let set_transcript_filter t filter =
  if
    not (Option.equal String.equal filter (Session.transcript_filter t.session))
  then (
    ignore (Session.set_transcript_filter t.session filter : Session.Entry.t);
    state_changed t)
;;

(* The session cwd is a property of the host, so switching hosts means
   choosing a directory there; without [cwd] the host's own is used. *)
let set_active_host ?(if_missing = Dir_change.If_missing.Fail) t id ~cwd =
  match find_host t id with
  | None when String.equal id Host.backend_id && not t.backend_host_enabled ->
    Or_error.error_string "the backend tool host is disabled"
  | None when String.equal id t.active_host ->
    Or_error.error_string (host_unavailable_message t)
  | None -> Or_error.errorf "unknown tool host %S" id
  | Some host ->
    let outcome =
      match cwd with
      | None ->
        Ok (Dir_change.Outcome.Changed { cwd = host.cwd; created = false })
      | Some path -> change_dir_on t host path ~if_missing
    in
    Or_error.map
      outcome
      ~f:
        (apply_dir_change ~f:(fun cwd ->
           let stops = t.engine_stop_seq in
           moving_home
             t
             ~worktree:false
             ~to_:(fun () -> place_on t host ~pinned:true ~cwd)
             ~move:(fun () -> activate_host t host ~cwd ~pinned:true);
           if t.engine_stop_seq = stops then prewarm t))
;;

let set_cwd
      ?(if_missing = Dir_change.If_missing.Fail)
      ?(worktree = false)
      t
      ~path
  =
  let changed = ref false in
  let stops = t.engine_stop_seq in
  let result =
    with_exclusive
      t
      ~error:"cannot change directory while a run is in progress"
      (fun () ->
         match find_host t t.active_host with
         | None -> Or_error.error_string (host_unavailable_message t)
         | Some host ->
           Or_error.map
             (change_dir_on t host (host_relative t path) ~if_missing)
             ~f:
               (apply_dir_change ~f:(fun cwd ->
                  changed := not (String.equal t.cwd cwd);
                  moving_home
                    t
                    ~worktree
                    ~to_:(fun () -> place_on t host ~pinned:t.host_pinned ~cwd)
                    ~move:(fun () -> set_host_cwd t host ~cwd);
                  state_changed t)))
  in
  if !changed && t.engine_stop_seq = stops then prewarm t;
  result
;;

let no_home_message =
  "this session hasn't switched into a worktree; /worktree open TARGET switches"
;;

let switch_back ?(main = false) t =
  match Session.home t.session with
  | None -> Or_error.error_string no_home_message
  | Some (home : Session.Home.t) ->
    let stops = t.engine_stop_seq in
    let result =
      with_exclusive
        t
        ~error:"cannot change directory while a run is in progress"
        (fun () ->
           let host_id =
             Option.value_map home.host ~default:t.active_host ~f:(fun h ->
               h.id)
           in
           let host_name =
             Option.value_map home.host ~default:t.active_host_name ~f:(fun h ->
               h.name)
           in
           let root = Option.map home.repo ~f:(fun r -> r.root) in
           match find_host t host_id, main, root with
           | None, _, _ ->
             Or_error.errorf
               "the tool host %s that %s is on is not connected: reconnect it \
                (or /host picks another, and /cd a directory there)"
               (if String.is_empty host_name then "(none)" else host_name)
               home.cwd
           | Some _, true, None ->
             Or_error.errorf
               "%s is not in a repository that prigh knows: /cd elsewhere"
               home.cwd
           | Some host, _, _ ->
             let target = if main then Option.value_exn root else home.cwd in
             (match resolve_dir_on t host target with
              | Error _ when not main ->
                Or_error.errorf
                  "%s is gone%s"
                  home.cwd
                  (match root with
                   | Some root ->
                     sprintf
                       "; /worktree back main goes to the repository's main \
                        checkout (%s) instead"
                       root
                   | None -> "; /cd elsewhere (that forgets it)")
              | Error _ as error -> error
              | Ok cwd ->
                let pinned =
                  Option.value_map home.host ~default:t.host_pinned ~f:(fun h ->
                    h.pinned)
                in
                if String.equal host.id t.active_host
                then set_host_cwd t host ~cwd
                else activate_host t host ~cwd ~pinned;
                ignore (Session.set_home t.session None : Session.Entry.t);
                state_changed t;
                Ok (Dir_change.Outcome.Changed { cwd; created = false })))
    in
    if Result.is_ok result && t.engine_stop_seq = stops then prewarm t;
    result
;;

let host_call
      t
      ?stdin
      ?(cancel = Cancellation.never)
      ?(on_output = ignore)
      ~name
      arguments
  =
  active_host_exec
    t
    ?stdin
    ~cancel
    ~on_output
    ~call_id:"files"
    ~cwd:t.cwd
    ~name
    ~arguments
    ()
;;

let list_paths t ~prefix =
  match
    host_exec
      t
      ~cancel:Cancellation.never
      ~on_output:ignore
      ~call_id:"list_paths"
      ~cwd:t.cwd
      ~name:Host_ops.list_paths_op
      ~arguments:(`Object [ "prefix", `String prefix ])
  with
  | { is_error = true; text; _ } -> Or_error.error_string text
  | { is_error = false; text; _ } -> Json.parse text
;;

let list_files t =
  match
    host_exec
      t
      ~cancel:Cancellation.never
      ~on_output:ignore
      ~call_id:"list_files"
      ~cwd:t.cwd
      ~name:Host_ops.list_files_op
      ~arguments:(`Object [])
  with
  | { is_error = true; text; _ } -> Or_error.error_string text
  | { is_error = false; text; _ } -> Json.parse text
;;

let list_dirs ?host t ~prefix =
  let host =
    match host with
    | None -> Ok (find_host t t.active_host)
    | Some id ->
      (match find_host t id with
       | Some host -> Ok (Some host)
       | None -> Or_error.errorf "unknown tool host %S" id)
  in
  Or_error.bind host ~f:(function
    | None -> Or_error.error_string (host_unavailable_message t)
    | Some host ->
      let cwd =
        if String.equal host.id t.active_host then t.cwd else host.cwd
      in
      (match
         host_exec_on
           t
           host
           ~cancel:Cancellation.never
           ~on_output:ignore
           ~call_id:"list_dirs"
           ~cwd
           ~name:Host_ops.list_dirs_op
           ~arguments:(`Object [ "prefix", `String prefix ])
       with
       | { is_error = true; text; _ } -> Or_error.error_string text
       | { is_error = false; text; _ } -> Json.parse text))
;;

let delete_session t ~path =
  if String.equal path (Session.path t.session)
  then Or_error.error_string "cannot delete the active session"
  else Or_error.try_with (fun () -> Session.delete_files path)
;;

let export t ~format ?path () =
  let name =
    let base = Filename.basename (Session.path t.session) in
    let stamp = List.hd_exn (String.split base ~on:'_') in
    sprintf
      "%s_%s.%s"
      stamp
      (Session.id t.session)
      (Session.Export_format.extension format)
  in
  let data () =
    match format with
    | Session.Export_format.Markdown -> Session.to_markdown t.session
    | Jsonl -> In_channel.read_all (Session.path t.session)
  in
  if t.backend_host_enabled
  then (
    let path =
      match path with
      | Some p -> Tool.resolve ~cwd:t.cwd p
      | None -> Filename.concat (Filename.concat t.sessions_dir "exports") name
    in
    Or_error.try_with (fun () ->
      Core_unix.mkdir_p (Filename.dirname path);
      Out_channel.write_all path ~data:(data ());
      path))
  else (
    (* The backend's files are not the user's: write on the tool host. *)
    let path = Option.value path ~default:name in
    match
      host_exec
        t
        ~cancel:Cancellation.never
        ~on_output:ignore
        ~call_id:"export"
        ~cwd:t.cwd
        ~name:"write"
        ~arguments:
          (`Object [ "path", `String path; "content", `String (data ()) ])
    with
    | { is_error = true; text; _ } -> Or_error.error_string text
    | { is_error = false; _ } ->
      Ok
        (if Filename.is_absolute path then path else Filename.concat t.cwd path))
;;

let import_session t ~path =
  Or_error.map (Session.import ~dir:t.sessions_dir path) ~f:(fun session ->
    replace_session t session ~keep_host:false;
    Session.path session)
;;

let trace_report t =
  let spans, bad =
    if Session.persisted t.session
    then Trace_file.load ~session_path:(Session.path t.session)
    else [], 0
  in
  let off =
    match Trace.level t.tracer with
    | Off ->
      "Tracing is off: unset PRIGH_TRACE or set trace to \"default\" in the \
       config to record spans.\n\n"
    | Default | Detailed -> ""
  in
  let footer =
    (if is_running t
     then "\nThe running prompt is not included until it ends.\n"
     else "")
    ^ sprintf
        "\nFor a timeline (Perfetto): prigh trace %s -perfetto trace.json\n"
        (Session.id t.session)
  in
  { Trace_report.Report.summary = off ^ Trace_report.summary ~bad spans ^ footer
  ; level = Trace.level t.tracer
  ; spans
  }
;;

let session_stats t =
  let path = Session.active_path t.session in
  let messages = Session.messages t.session in
  let assistants =
    List.filter_map messages ~f:(function
      | Message.Assistant a -> Some a
      | User _ | Tool_result _ -> None)
  in
  let tool_calls = String.Table.create () in
  List.iter assistants ~f:(fun a ->
    List.iter (Message.Assistant.tool_calls a) ~f:(fun call ->
      Hashtbl.update tool_calls call.name ~f:(function
        | None -> 1
        | Some n -> n + 1)));
  let count is_model =
    List.count path ~f:(fun (e : Session.Entry.t) ->
      match is_model, e.payload with
      | true, Model _ -> true
      | false, Compaction _ -> true
      | _ -> false)
  in
  let masks =
    List.count path ~f:(fun (e : Session.Entry.t) ->
      match e.payload with
      | Masked _ -> true
      | _ -> false)
  in
  let state = state t in
  let approvals_judged, approvals_cost_usd =
    Session.spend_for t.session ~purpose:Approval_judge.purpose
  in
  let context_percent =
    match state.context_tokens, state.model.context_window with
    | 0, _ | _, 0 -> 0.
    | tokens, window -> Float.of_int tokens /. Float.of_int window *. 100.
  in
  { Session_stats.message_count = List.length messages
  ; turns = List.length assistants
  ; tool_calls =
      Hashtbl.to_alist tool_calls
      |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
  ; usage = state.usage
  ; cost_usd = state.cost_usd
  ; context_percent
  ; model_changes = count true
  ; compactions = count false
  ; masks
  ; duration_seconds = Session.duration_seconds t.session
  ; approvals_judged
  ; approvals_cost_usd
  }
;;

(* ---- temporary sessions --------------------------------------------- *)

let temporary t = Session.temporary t.session

let keep t =
  if temporary t
  then (
    Session.keep t.session;
    Subagent_log.save_all t.subagent_log;
    t.noted <- [];
    state_changed t;
    auto_describe t)
;;

let note_leftover t (leftover : Leftover.t) =
  if temporary t && not (List.mem t.noted leftover ~equal:Leftover.equal)
  then (
    t.noted <- leftover :: t.noted;
    t.on_noted ())
;;

let on_noted t ~f = t.on_noted <- f

let note_upload t ~path =
  note_leftover
    t
    { host = t.active_host; kind = Upload; path; root = Filename.dirname path }
;;

(* Outputs are found in the results that quote them, its subagents' too. *)
let leftovers t =
  let results messages =
    List.filter_map messages ~f:(function
      | Message.Tool_result r -> Some r.text
      | User _ | Assistant _ -> None)
  in
  let texts =
    results
      (List.map (Session.entries t.session) ~f:(fun (e : Session.Entry.t) ->
         e.payload)
       |> List.filter_map ~f:(function
         | Session.Entry.Payload.Message m -> Some m
         | _ -> None))
    @ List.concat_map (subagents t) ~f:(fun s ->
      match subagent t s.id with
      | None -> []
      | Some (_, messages) ->
        results (List.map messages ~f:(fun (m : Timed_message.t) -> m.message)))
  in
  let outputs =
    List.concat_map texts ~f:Tool_bash.output_paths
    |> List.map ~f:(fun path ->
      { Leftover.host = t.active_host
      ; kind = Output
      ; path
      ; root = Filename.dirname path
      })
  in
  let worktrees =
    List.filter_map (Session.worktrees t.session) ~f:(fun w ->
      match w.source with
      | Entered -> None
      | Created | Pull_request _ | Agent _ ->
        Some
          { Leftover.host = t.active_host
          ; kind = Worktree
          ; path = w.path
          ; root = w.root
          })
  in
  List.dedup_and_sort (t.noted @ outputs @ worktrees) ~compare:Leftover.compare
;;

let host_call_on
      t
      ?stdin
      ?(cancel = Cancellation.never)
      ?(on_output = ignore)
      ~host
      ~cwd
      ~name
      arguments
  =
  match find_host t host with
  | None -> Tool.Result.error (sprintf "tool host %S is not connected" host)
  | Some h ->
    host_exec_with_stdin
      t
      h
      ?stdin
      ~cancel
      ~on_output
      ~call_id:"leftover"
      ~cwd
      ~name
      ~arguments
      ()
;;

let remove_leftover t (leftover : Leftover.t) =
  match leftover.kind with
  | Upload | Output ->
    (* web_fetch saves its outputs in the backend, whichever host ran *)
    if
      Tool_bash.is_own_output leftover.path
      && Sys_unix.file_exists_exn leftover.path
    then (
      try Sys_unix.remove leftover.path with
      | _ -> ());
    (match
       host_call_on
         t
         ~host:leftover.host
         ~cwd:leftover.root
         ~name:Host_files.delete_op
         (`Object [ "path", `String leftover.path ])
     with
     | { is_error = false; _ } -> Ok ()
     | { is_error = true; text; _ } ->
       if
         String.is_substring text ~substring:"No such file"
         || String.is_substring text ~substring:"not found"
         || String.is_substring text ~substring:"does not exist"
       then Ok ()
       else Error text)
  | Worktree ->
    (match
       host_call_on
         t
         ~host:leftover.host
         ~cwd:leftover.root
         ~name:Worktree.remove_op
         (Worktree.remove_args
            ~dir:t.config.worktrees_dir
            ~path:leftover.path
            ~force:false
            ())
       |> Worktree.removed_of_result
     with
     | Ok (_ : Worktree.t) -> Ok ()
     | Error e -> Error (Error.to_string_hum e))
;;

let remove_leftovers t leftovers =
  List.filter_map leftovers ~f:(fun leftover ->
    match remove_leftover t leftover with
    | Ok () -> None
    | Error why -> Some (leftover, why))
;;

let note_leftovers t leftovers = List.iter leftovers ~f:(note_leftover t)

(* Ends with nothing running: its run, subagents and jobs are stopped. *)
let stop_everything t =
  if resume_pending t then ignore (cancel_resume t : unit Or_error.t);
  shutdown t;
  wait_idle t
;;

module For_testing = struct
  let approve = approve
  let judge_inputs t = t.judge_inputs
  let mentions_home = mentions_home
end
