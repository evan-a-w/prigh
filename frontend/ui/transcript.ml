open! Core
open! Import

module Subagent = struct
  module Status = struct
    type t =
      | Running
      | Done of
          { turns : int
          ; cost_usd : float
          }
      | Failed of string
    [@@deriving sexp_of, equal]
  end

  type t =
    { agent_id : string
    ; task : string
    ; model : string
    ; forked : bool
    ; status : Status.t
    ; turns : int
    ; report : string option
    ; last_tool : string option
    ; nested : string list
    }
  [@@deriving sexp_of, equal]
end

module Item = struct
  type t =
    | User of P.Message.User.t
    | Assistant of
        { text : string
        ; final : bool
        }
    | Thinking of string
    | Tool of
        { call : P.Tool_call.t
        ; result : P.Message.Tool_result.t option
        ; live_tail : string option
        ; subagent : Subagent.t option
        ; allowed : string option
        }
    | Server_tool of
        { tool : P.Content.Server_tool.t
        ; ended : bool
        }
    | Notice of Severity.t * string
    | Block of Content.t
    | Compaction of string
    | Trimmed of
        { after : string option
        ; messages : int
        ; tokens : int
        ; shown : P.Message.t list option
        }
    | Delivery of string
    | Skill of
        { skill : Skill_message.t
        ; user : P.Message.User.t
        }
    | Note of
        { kind : P.Origin.Kind.t
        ; title : string
        ; text : string
        ; joined : bool
        }
  [@@deriving sexp_of, equal]

  let kind : t -> Transcript_filter.Kind.t option = function
    | User _ | Skill _ -> Some User
    | Assistant _ -> Some Assistant
    | Thinking _ -> Some Thinking
    | Tool { subagent = Some _; _ } -> Some Subagents
    | Tool { call; _ } -> Some (Transcript_filter.Kind.of_tool call.name)
    | Server_tool _ -> Some Tools
    | Trimmed _ -> None
    | Notice _ | Block _ | Compaction _ | Delivery _ | Note _ -> Some Notes
  ;;
end

let summary_prefix = "Summary of the conversation so far:\n"

let user_item (user : P.Message.User.t) : Item.t =
  match P.Message.User.source user with
  | Some { kind = Delivery; _ } -> Delivery user.text
  | Some { kind = Summary; _ } ->
    Compaction
      (Option.value
         (String.chop_prefix user.text ~prefix:summary_prefix)
         ~default:user.text)
  | Some { kind; title } ->
    Note { kind; title; text = user.text; joined = false }
  | None ->
    (match Skill_message.parse (P.Message.User.body user) with
     | Some skill -> Skill { skill; user }
     | None -> User user)
;;

(* A message of the harness's shows its notes (plan mode turned on with a
   goal's message) before its own line; one of notes only (sent between
   turns) is just them. A user's message shows them itself. *)
let user_items (user : P.Message.User.t) : Item.t list =
  let origin = Option.value user.origin ~default:P.Origin.empty in
  let notes =
    List.map origin.notes ~f:(fun (n : P.Origin.Note.t) : Item.t ->
      Note { kind = n.kind; title = n.title; text = n.text; joined = false })
  in
  match P.Message.User.source user with
  | Some _ -> notes @ [ user_item user ]
  | None
    when (not (List.is_empty notes))
         && String.is_empty (String.strip (P.Message.User.body user))
         && List.is_empty user.images
         && List.is_empty origin.pasted
         && List.is_empty origin.attachments -> notes
  | None -> [ user_item user ]
;;

module Stream_kind = struct
  type t =
    | Text
    | Thinking
  [@@deriving sexp_of, equal]
end

type t =
  { items_rev : Item.t list
  ; stream : (Stream_kind.t * Stream_text.t) option
  ; at : P.Stream_update.Position.t option
    (** the last piece of the streaming message applied *)
  ; message_start : int option
    (** how many items there were when the streaming message started *)
  ; resync : bool (** pieces of the streaming message were missed *)
  }
[@@deriving sexp_of]

let empty =
  { items_rev = []
  ; stream = None
  ; at = None
  ; message_start = None
  ; resync = false
  }
;;

let wants_resync t = t.resync
let items t = List.rev t.items_rev

let add t (item : Item.t) =
  let item : Item.t =
    match item, t.items_rev with
    | Note note, Note _ :: _ -> Note { note with joined = true }
    | item, _ -> item
  in
  { t with items_rev = item :: t.items_rev }
;;

let notice ?(severity = Severity.Info) t text = add t (Notice (severity, text))
let clear (_ : t) = empty

let filter t filter =
  if Transcript_filter.is_all filter
  then t
  else (
    let shows item =
      Option.for_all (Item.kind item) ~f:(Transcript_filter.shows filter)
    in
    { t with
      items_rev = List.filter t.items_rev ~f:shows
    ; stream =
        Option.filter t.stream ~f:(fun (kind, _) ->
          Transcript_filter.shows
            filter
            (match (kind : Stream_kind.t) with
             | Text -> Assistant
             | Thinking -> Thinking))
    })
;;

let show_trimmed t ~after shown =
  let found = ref false in
  let items_rev =
    List.map t.items_rev ~f:(function
      | Item.Trimmed trimmed when Option.equal String.equal trimmed.after after
        ->
        found := true;
        Item.Trimmed { trimmed with shown }
      | item -> item)
  in
  { t with items_rev }, !found
;;

let flush t =
  match t.stream with
  | None -> t
  | Some (kind, text) ->
    let t = { t with stream = None } in
    let text = Stream_text.contents text in
    if String.is_empty (String.strip text)
    then t
    else (
      match kind with
      | Text -> add t (Assistant { text; final = false })
      | Thinking -> add t (Thinking text))
;;

let append t kind text =
  match t.stream with
  | Some (k, existing) when Stream_kind.equal k kind ->
    { t with stream = Some (kind, Stream_text.append existing text) }
  | _ -> { (flush t) with stream = Some (kind, Stream_text.of_string text) }
;;

let mark_final t =
  let rec go = function
    | [] -> []
    | Item.Assistant a :: rest -> Item.Assistant { a with final = true } :: rest
    | item :: rest -> item :: go rest
  in
  { t with items_rev = go t.items_rev }
;;

let tail_lines = Tool_render.live_tail_lines

let update_tail previous chunk =
  let combined = Option.value previous ~default:"" ^ chunk in
  (* A progress stream may never emit a newline. Bound the preview before
     splitting, without starting inside a UTF-8 character. *)
  let combined =
    let len = String.length combined in
    let rec cut i =
      if i < len && Char.to_int combined.[i] land 0xc0 = 0x80
      then cut (i + 1)
      else String.drop_prefix combined i
    in
    if len <= 32_768 then combined else cut (len - 32_768)
  in
  let lines = String.split_lines combined in
  let kept = List.drop lines (Int.max 0 (List.length lines - tail_lines)) in
  let text = String.concat ~sep:"\n" kept in
  if String.is_suffix combined ~suffix:"\n" && not (String.is_empty text)
  then text ^ "\n"
  else text
;;

let add_tool t (call : P.Tool_call.t) =
  add
    (flush t)
    (Tool
       { call
       ; result = None
       ; live_tail = None
       ; subagent = None
       ; allowed = None
       })
;;

let append_tool_output t ~call_id chunk =
  let rec go acc = function
    | [] -> List.rev acc
    | Item.Tool tool :: rest
      when String.equal tool.call.id call_id && Option.is_none tool.result ->
      let live_tail = Some (update_tail tool.live_tail chunk) in
      List.rev_append acc (Item.Tool { tool with live_tail } :: rest)
    | item :: rest -> go (item :: acc) rest
  in
  { t with items_rev = go [] t.items_rev }
;;

let allow_tool t ~call_id note =
  let rec go acc = function
    | [] -> List.rev acc
    | Item.Tool tool :: rest when String.equal tool.call.id call_id ->
      List.rev_append acc (Item.Tool { tool with allowed = Some note } :: rest)
    | item :: rest -> go (item :: acc) rest
  in
  { t with items_rev = go [] t.items_rev }
;;

let end_tool t ~(call : P.Tool_call.t) ~(result : P.Message.Tool_result.t) =
  let t = flush t in
  let rec go acc found = function
    | [] -> found, List.rev acc
    | Item.Tool tool :: rest when String.equal tool.call.id call.id ->
      go (Item.Tool { tool with result = Some result } :: acc) true rest
    | item :: rest -> go (item :: acc) found rest
  in
  let found, items_rev = go [] false t.items_rev in
  let t = { t with items_rev } in
  if found
  then t
  else
    add
      t
      (Tool
         { call
         ; result = Some result
         ; live_tail = None
         ; subagent = None
         ; allowed = None
         })
;;

let pair_result t (r : P.Message.Tool_result.t) =
  let rec go acc = function
    | [] -> List.rev acc
    | Item.Tool tool :: rest
      when String.equal tool.call.id r.tool_call_id
           && Option.is_none tool.result ->
      List.rev_append acc (Item.Tool { tool with result = Some r } :: rest)
    | item :: rest -> go (item :: acc) rest
  in
  { t with items_rev = go [] t.items_rev }
;;

let add_message t (m : P.Message.t) =
  match m with
  | User user -> List.fold (user_items user) ~init:t ~f:add
  | Tool_result r -> pair_result t r
  | Assistant a ->
    let final = P.Stop_reason.equal P.Stop_reason.End_turn a.stop_reason in
    let t =
      List.fold a.content ~init:t ~f:(fun t c ->
        match c with
        | Text text when not (String.is_empty (String.strip text)) ->
          add t (Assistant { text; final })
        | Text _ -> t
        | Thinking text when not (String.is_empty (String.strip text)) ->
          add t (Thinking text)
        | Thinking _ -> t
        | Tool_call call ->
          add
            t
            (Tool
               { call
               ; result = None
               ; live_tail = None
               ; subagent = None
               ; allowed = None
               })
        | Server_tool tool -> add t (Server_tool { tool; ended = true }))
    in
    (match a.stop_reason with
     | Error e -> add t (Notice (Error, "error: " ^ e))
     | Aborted -> add t (Notice (Warn, "[aborted]"))
     | Length ->
       add t (Notice (Warn, "[output truncated by the model's length limit]"))
     | End_turn | Tool_use -> t)
;;

let one_line text =
  Text_width.truncate
    (String.concat ~sep:" " (String.split_lines (String.strip text)))
    ~width:60
;;

let assistant_text (a : P.Message.Assistant.t) =
  String.concat
    ~sep:"\n"
    (List.filter_map a.content ~f:(function
       | P.Content.Text text -> Some text
       | P.Content.Thinking _ | P.Content.Tool_call _ | P.Content.Server_tool _
         -> None))
;;

let find_server_tool items_rev id =
  List.find_map items_rev ~f:(function
    | Item.Server_tool { tool; _ } when String.equal tool.id id -> Some tool
    | _ -> None)
;;

(* Updates the server tool block [id] in place, or adds it after what has
   streamed so far. *)
let update_server_tool t ~id ~f =
  match find_server_tool t.items_rev id with
  | Some s ->
    let items_rev =
      List.map t.items_rev ~f:(function
        | Item.Server_tool { tool; ended } when String.equal tool.id id ->
          Item.Server_tool { tool = f s; ended }
        | item -> item)
    in
    { t with items_rev }
  | None ->
    let created : P.Content.Server_tool.t =
      { id; name = "server_tool"; input = ""; output = None; is_error = false }
    in
    add (flush t) (Server_tool { tool = f created; ended = false })
;;

let server_tool_delta
      t
      ~(partial : P.Message.Assistant.t option)
      (delta : P.Delta.t)
  =
  let in_partial id =
    List.find_map
      (Option.value_map partial ~default:[] ~f:(fun p -> p.content))
      ~f:(function
        | P.Content.Server_tool s when String.equal s.id id -> Some s
        | _ -> None)
  in
  match delta with
  | Server_tool_use { id; name; input } ->
    update_server_tool t ~id ~f:(fun s -> { s with name; input })
  | Server_tool_result { id; output; is_error } ->
    update_server_tool t ~id ~f:(fun s ->
      let s =
        if String.is_empty s.input
        then Option.value (in_partial id) ~default:s
        else s
      in
      { s with output = Some output; is_error })
  | Text_delta _
  | Thinking_delta _
  | Thinking_signature
  | Tool_call_start _
  | Tool_call_delta _ -> t
;;

(* The final message has the last word on blocks the deltas made; a block
   still without output then never gets one. *)
let settle_server_tools t (a : P.Message.Assistant.t) =
  let t =
    List.fold a.content ~init:t ~f:(fun t -> function
      | P.Content.Server_tool s
        when Option.is_some (find_server_tool t.items_rev s.id) ->
        update_server_tool t ~id:s.id ~f:(fun _ -> s)
      | _ -> t)
  in
  { t with
    items_rev =
      List.map t.items_rev ~f:(function
        | Item.Server_tool { tool; ended = false } ->
          Item.Server_tool { tool; ended = true }
        | item -> item)
  }
;;

let update_tool_subagent t ~call_id ~f =
  let rec go acc = function
    | [] -> List.rev acc
    | Item.Tool tool :: rest when String.equal tool.call.id call_id ->
      List.rev_append
        acc
        (Item.Tool { tool with subagent = f tool.subagent } :: rest)
    | item :: rest -> go (item :: acc) rest
  in
  { t with items_rev = go [] t.items_rev }
;;

let rec update_subagent (s : Subagent.t) (event : P.Event.t) =
  match event with
  | P.Event.Tool_start call ->
    let line = Tool_render.summary call in
    { s with last_tool = Some line; nested = s.nested @ [ line ] }
  | P.Event.Turn_start -> { s with turns = s.turns + 1 }
  | P.Event.Message_end (P.Message.Assistant a) ->
    let searches =
      List.filter_map a.content ~f:(function
        | P.Content.Server_tool tool ->
          Some (Tool_summary.server_tool_line tool)
        | _ -> None)
    in
    let s =
      match List.last searches with
      | None -> s
      | Some last ->
        { s with last_tool = Some last; nested = s.nested @ searches }
    in
    let text = assistant_text a in
    if String.is_empty (String.strip text)
    then s
    else { s with report = Some text }
  | P.Event.Subagent_start { task; forked; continued; _ } ->
    let line =
      (if continued
       then "subagent_continue "
       else if forked
       then "subagent (forked) "
       else "subagent ")
      ^ one_line task
    in
    { s with last_tool = Some line; nested = s.nested @ [ line ] }
  | P.Event.Subagent { event; _ } -> update_subagent s event
  | _ -> s
;;

(* A subagent continued after running out of turns keeps what it showed. *)
let mark_subagent t ~call_id ~agent_id ~task ~model ~forked ~continued =
  let rec go acc = function
    | [] -> List.rev acc
    | Item.Tool ({ subagent = Some s; _ } as tool) :: rest
      when continued
           && String.equal tool.call.id call_id
           && String.equal s.agent_id agent_id ->
      List.rev_append
        acc
        (Item.Tool { tool with subagent = Some { s with status = Running } }
         :: rest)
    | Item.Tool tool :: rest when String.equal tool.call.id call_id ->
      List.rev_append
        acc
        (Item.Tool
           { tool with
             subagent =
               Some
                 { Subagent.agent_id
                 ; task
                 ; model
                 ; forked
                 ; status = Running
                 ; turns = 0
                 ; report = None
                 ; last_tool = None
                 ; nested = []
                 }
           }
         :: rest)
    | item :: rest -> go (item :: acc) rest
  in
  { t with items_rev = go [] t.items_rev }
;;

let finish_subagent
      t
      ~call_id
      ~agent_id
      ~turns
      ~cost_usd
      (result : P.Event.Subagent_result.t)
  =
  let status =
    if result.is_error
    then Subagent.Status.Failed result.text
    else Subagent.Status.Done { turns; cost_usd }
  in
  let synth =
    { P.Message.Tool_result.tool_call_id = call_id
    ; tool_name = "subagent"
    ; text = result.text
    ; is_error = result.is_error
    ; images = []
    ; at = None
    ; elided = None
    }
  in
  let rec go acc = function
    | [] -> List.rev acc
    | Item.Tool tool :: rest when String.equal tool.call.id call_id ->
      let subagent =
        match tool.subagent with
        | Some s -> Some { s with status; turns; report = Some result.text }
        | None ->
          Some
            { Subagent.agent_id
            ; task = ""
            ; model = ""
            ; forked = false
            ; status
            ; turns
            ; report = Some result.text
            ; last_tool = None
            ; nested = []
            }
      in
      List.rev_append
        acc
        (Item.Tool { tool with subagent; result = Some synth } :: rest)
    | item :: rest -> go (item :: acc) rest
  in
  { t with items_rev = go [] t.items_rev }
;;

let apply_delta t ?partial (delta : P.Delta.t) =
  match delta with
  | Text_delta text -> append t Text text
  | Thinking_delta text -> append t Thinking text
  | Server_tool_use _ | Server_tool_result _ ->
    server_tool_delta t ~partial delta
  | Thinking_signature | Tool_call_start _ | Tool_call_delta _ -> t
;;

(* What the streaming message added is made again from the whole message so
   far: the items since it started, or the text streaming when that is not
   known (it started before this transcript followed the session). *)
let resync_to t (partial : P.Message.Assistant.t) ~at =
  let streamed =
    match t.message_start with
    | Some start -> List.length t.items_rev - start
    | None -> 0
  in
  let rec drop items n =
    match items with
    | (Item.Assistant { final = false; _ } | Thinking _ | Server_tool _) :: rest
      when n > 0 -> drop rest (n - 1)
    | _ -> items
  in
  let t = { t with items_rev = drop t.items_rev streamed; stream = None } in
  let message_start =
    Some (Option.value t.message_start ~default:(List.length t.items_rev))
  in
  let t =
    List.fold partial.content ~init:t ~f:(fun t -> function
      | P.Content.Text text -> append t Text text
      | Thinking text -> append t Thinking text
      | Server_tool s -> update_server_tool t ~id:s.id ~f:(fun _ -> s)
      | Tool_call _ -> t)
  in
  { t with at = Some at; resync = false; message_start }
;;

let stream_update t (u : P.Stream_update.t) =
  let at = { P.Stream_update.Position.stream = u.stream; seq = u.seq } in
  match u.partial, t.at with
  | _, _ when u.seq = 0 ->
    (* An older backend's, whose updates are not numbered (and each has the
       whole message). *)
    apply_delta t ?partial:u.partial u.delta
  | Some partial, _ -> resync_to t partial ~at
  | None, Some last when last.stream = u.stream && u.seq <= last.seq -> t
  | None, _ when u.from = 1 ->
    let t =
      match t.at, t.message_start with
      | None, Some _ -> t
      | _ -> { (flush t) with message_start = None }
    in
    let message_start =
      Some (Option.value t.message_start ~default:(List.length t.items_rev))
    in
    { (apply_delta t u.delta) with at = Some at; resync = false; message_start }
  | None, Some last when last.stream = u.stream && u.from = last.seq + 1 ->
    { (apply_delta t u.delta) with at = Some at }
  | None, (Some _ | None) -> { t with resync = true }
;;

(** The single event-to-transcript function shared by the main transcript and
    every subagent view. *)
let apply t (event : P.Event.t) =
  match event with
  | P.Event.State state -> if state.running then t else flush t
  | P.Event.Message_start (P.Message.User user) ->
    List.fold (user_items user) ~init:t ~f:add
  | P.Event.Message_start (P.Message.Assistant _) ->
    let t = flush t in
    { t with
      at = None
    ; message_start = Some (List.length t.items_rev)
    ; resync = false
    }
  | P.Event.Message_start _ -> t
  | P.Event.Message_update update -> stream_update t update
  | P.Event.Message_end (P.Message.Assistant a) ->
    let t = { t with at = None; message_start = None; resync = false } in
    let t = settle_server_tools (flush t) a in
    let t =
      match a.stop_reason with
      | P.Stop_reason.End_turn -> mark_final t
      | _ -> t
    in
    (match a.stop_reason with
     | P.Stop_reason.Error e -> notice ~severity:Error t ("error: " ^ e)
     | P.Stop_reason.Aborted -> notice ~severity:Warn t "[aborted]"
     | P.Stop_reason.Length ->
       notice ~severity:Warn t "[output truncated by the model's length limit]"
     | P.Stop_reason.End_turn | P.Stop_reason.Tool_use -> t)
  | P.Event.Message_end _ -> t
  | P.Event.Retry retry ->
    (* What the failed attempt streamed is dropped; the next starts over. *)
    notice
      ~severity:Warn
      { t with stream = None }
      (Option.value_exn (Activity.label (Retrying retry)))
  | P.Event.Tool_start call -> add_tool t call
  | P.Event.Tool_output { chunk; call_id } ->
    append_tool_output t ~call_id chunk
  | P.Event.Tool_end { call; result } -> end_tool t ~call ~result
  | P.Event.Tool_allowed { call_id; agent_id = None; model; reason } ->
    allow_tool t ~call_id (Confirm_prompt.allowed ~model ~reason)
  | P.Event.Tool_allowed { agent_id = Some _; _ } -> t
  | P.Event.Compacted summary -> add t (Compaction summary)
  | P.Event.Notice text -> notice t text
  | P.Event.Masked { masked; tokens_saved } ->
    notice t (P.Event.masked_notice ~masked ~tokens_saved)
  | P.Event.Subagent_start
      { call_id; agent_id; task; model; forked; continued; _ } ->
    mark_subagent t ~call_id ~agent_id ~task ~model ~forked ~continued
  | P.Event.Subagent { call_id; event = inner; _ } ->
    update_tool_subagent t ~call_id ~f:(fun current ->
      match current with
      | None -> current
      | Some s -> Some (update_subagent s inner))
  | P.Event.Subagent_end { call_id; agent_id; turns; cost_usd; result; _ } ->
    finish_subagent t ~call_id ~agent_id ~turns ~cost_usd result
  | P.Event.Agent_start
  | P.Event.Agent_end _
  | P.Event.Turn_start
  | P.Event.Turn_end _
  | P.Event.Queue_update _
  | P.Event.Tool_confirm _
  | P.Event.Tool_confirm_done _
  | P.Event.Ask_user _
  | P.Event.Ask_user_done _
  | P.Event.Auth _
  | P.Event.Tool_exec _
  | P.Event.Tool_exec_cancel _
  | P.Event.Tool_exec_input _
  | P.Event.Terminal_open _
  | P.Event.Terminal_frame _
  | P.Event.Terminal_close _
  | P.Event.Terminal_kill _
  | P.Event.Btw_delta _
  | P.Event.Sessions_changed _
  | P.Event.Accounts_changed
  | P.Event.Nix_gc_progress _
  | P.Event.Prefs_changed _
  | P.Event.Memory_changed _
  | P.Event.User_info_changed _
  | P.Event.Custom_instructions_changed _
  | P.Event.Mcp_settings_changed _
  | P.Event.Config_changed _
  | P.Event.Review _
  | P.Event.Generate_delta _
  | P.Event.Agent_queues _
  | P.Event.Temporary_ended _
  | P.Event.Adapters_changed _
  | P.Event.Agent_waiting _
  | P.Event.Models_changed
  | P.Event.Mcp_auth_changed -> t
;;

let gray = Style.fg Gray
let dim = Style.dim Style.plain
let red = Style.fg Red
let green = Style.fg Green
let yellow = Style.fg Yellow
let cyan = Style.fg Cyan

let lines_at ?(depth = 1) ~style text =
  List.map
    (String.split_lines (String.rstrip text))
    ~f:(fun line -> Log_line.indent ~depth (Content.Line.of_string ~style line))
;;

let report ?(style = gray) ~(verbosity : Verbosity.t) text =
  match verbosity with
  | Quiet -> []
  | Normal -> Tool_render.output ~style ~head:5 text
  | Verbose -> Tool_render.output ~style ~head:Int.max_value text
;;

let cancelled report =
  List.exists (String.split_lines report) ~f:(fun line ->
    String.equal (String.strip line) "[cancelled]")
;;

let render_subagent ~verbosity ~width (s : Subagent.t) =
  let chip = Tool_render.chip in
  let turns n = if n = 1 then "1 turn" else sprintf "%d turns" n in
  let mark, chips =
    match s.status with
    | Running ->
      ( Tool_render.Mark.Running
      , if s.turns > 0 then [ chip (turns s.turns) ] else [] )
    | Done { turns = n; cost_usd } ->
      Done, [ chip (turns n); chip (sprintf "$%.2f" cost_usd) ]
    | Failed message when cancelled message -> Interrupted, [ chip "cancelled" ]
    | Failed _ -> Failed, [ chip ~style:red "failed" ]
  in
  let chips = if s.forked then chip "forked" :: chips else chips in
  let header =
    Tool_render.header
      ~width
      ~mark
      ~name:"subagent"
      ~arg:(one_line s.task)
      chips
  in
  let step line =
    Log_line.indent ~depth:2 [ { text = "↳ " ^ line; style = gray } ]
  in
  header
  ::
  (match s.status with
   | Running -> List.map (Option.to_list s.last_tool) ~f:step
   | Failed message ->
     report ~style:(if cancelled message then gray else red) ~verbosity message
   | Done _ ->
     let nested =
       match verbosity with
       | Verbose -> List.map s.nested ~f:step
       | Quiet | Normal -> []
     in
     nested @ report ~verbosity (Option.value s.report ~default:""))
;;

(* The user's turn starts with a blank line and carries the bar. *)
let turn_bar : Content.Span.t = { text = "▌"; style = yellow }

let user_lines text images =
  List.map (String.split_lines text) ~f:(fun line ->
    Log_line.bar
      turn_bar
      (Content.Line.of_string ~style:(Style.bold Style.plain) line))
  @ List.map images ~f:(fun image ->
    Log_line.bar
      turn_bar
      (Content.Line.of_string ~style:cyan (P.Image.to_string_hum image)))
;;

let turn_start = Log_line.flush []

(* The harness's notes: a glyph in the gutter and a title, quiet; verbose
   adds the text the model saw. *)
let note_lines ~kind ~title ~text ~(verbosity : Verbosity.t) =
  Log_line.mark
    { text = Injected_note.glyph kind; style = gray }
    [ { text = title; style = gray } ]
  ::
  (match verbosity with
   | Verbose -> lines_at ~depth:1 ~style:dim text
   | Quiet | Normal -> [])
;;

(* Notes in front of the user's text come first, and the attached files are
   named after it. *)
let user_notes (user : P.Message.User.t) ~verbosity =
  Option.value_map user.origin ~default:[] ~f:(fun origin ->
    List.concat_map origin.notes ~f:(fun (n : P.Origin.Note.t) ->
      note_lines ~kind:n.kind ~title:n.title ~text:n.text ~verbosity))
;;

(* Pasted texts are named, not shown: they are long. *)
let attachment_lines (user : P.Message.User.t) =
  Option.value_map user.origin ~default:[] ~f:(fun origin ->
    List.map origin.pasted ~f:(fun (p : P.Origin.Pasted.t) ->
      Log_line.bar
        turn_bar
        [ { text = p.name; style = cyan }
        ; { text =
              "  "
              ^ Pasted_text.summary ~lines:p.lines ~bytes:(String.length p.text)
              ^ "  pasted"
          ; style = dim
          }
        ])
    @ List.map origin.attachments ~f:(fun path ->
      Log_line.bar
        turn_bar
        [ { text = "@" ^ path; style = cyan }
        ; { text = "  attached"; style = dim }
        ]))
;;

(* The skill's file is long and the user did not type it: a header stands for
   it, and only verbose mode shows it. *)
let render_skill (skill : Skill_message.t) user ~(verbosity : Verbosity.t) =
  let header : Content.Line.t =
    [ { text = "skill "; style = dim }
    ; { text = skill.name; style = Style.bold Style.plain }
    ]
  in
  let header, body =
    match verbosity with
    | Quiet | Normal -> header, []
    | Verbose ->
      ( header @ [ { text = "  " ^ skill.location; style = dim } ]
      , List.map (String.split_lines skill.body) ~f:(fun line ->
          Log_line.bar turn_bar (Content.Line.of_string ~style:dim line)) )
  in
  (turn_start :: user_notes user ~verbosity)
  @ (Log_line.bar turn_bar header :: body)
  @ user_lines skill.args user.images
  @ attachment_lines user
;;

let thinking_rail : Content.Span.t = { text = "┆"; style = dim }

let render_thinking text ~(verbosity : Verbosity.t) =
  let lines = String.split_lines (String.strip text) in
  let lines =
    match verbosity with
    | Quiet -> []
    | Normal when List.length lines > 3 -> List.take lines 3 @ [ "…" ]
    | Normal | Verbose -> lines
  in
  List.map lines ~f:(fun line ->
    Log_line.bar
      thinking_rail
      (Content.Line.of_string ~style:(Style.italic dim) line))
;;

(* What is trimmed, unfolded: read-only and dim, on a rail of its own. *)
let trimmed_rail : Content.Span.t = { text = "┆"; style = dim }

let trimmed_message_lines (m : P.Message.t) =
  let lines ~style text =
    List.map
      (String.split_lines (String.strip text))
      ~f:(fun line ->
        Log_line.bar trimmed_rail (Content.Line.of_string ~style line))
  in
  match m with
  | User user ->
    (match user_item user with
     | Compaction _ -> lines ~style:dim "context compacted"
     | Note { title; _ } -> lines ~style:dim title
     | Delivery _ -> lines ~style:dim "background work delivered"
     | Skill { skill; _ } ->
       lines ~style:(Style.bold dim) ("skill " ^ skill.name)
     | _ ->
       Log_line.flush []
       :: lines ~style:(Style.bold dim) (P.Message.User.body user))
  | Assistant a ->
    lines ~style:dim (assistant_text a)
    @ List.filter_map a.content ~f:(function
      | P.Content.Tool_call call ->
        Some
          (Log_line.bar
             trimmed_rail
             (Content.Line.of_string
                ~style:dim
                (sprintf "· %s %s" call.name (one_line call.arguments))))
      | P.Content.Text _ | P.Content.Thinking _ | P.Content.Server_tool _ ->
        None)
  | Tool_result _ -> []
;;

let trimmed_rows ~messages ~tokens ~shown =
  let label = P.Trim.label ~messages ~tokens in
  let divider hint =
    Log_line.flush
      [ { text = "──── "; style = gray }
      ; { text = label; style = cyan }
      ; { text = " ──── "; style = gray }
      ; { text = hint; style = dim }
      ]
  in
  match shown with
  | None -> [ turn_start; divider "/trim show · /trim undo" ]
  | Some shown ->
    (turn_start
     :: Log_line.bar
          trimmed_rail
          (Content.Line.of_string
             ~style:(Style.italic dim)
             "not in the model's context")
     :: List.concat_map shown ~f:trimmed_message_lines)
    @ [ turn_start; divider "/trim hide · /trim undo" ]
;;

let rows ~sessions (item : Item.t) ~(verbosity : Verbosity.t) ~width
  : Log_line.t list
  =
  let markdown text =
    let width =
      if width = Int.max_value
      then None
      else Some (width - Log_line.gutter_width)
    in
    List.map (Markdown.render ~sessions ?width text) ~f:Log_line.indent
  in
  match item with
  | User user ->
    (turn_start :: user_notes user ~verbosity)
    @ user_lines (P.Message.User.body user) user.images
    @ attachment_lines user
  | Skill { skill; user } -> render_skill skill user ~verbosity
  | Note { kind; title; text; joined } ->
    let lines = note_lines ~kind ~title ~text ~verbosity in
    if joined then lines else turn_start :: lines
  | Assistant { text; final } ->
    (match verbosity with
     | Quiet when not final ->
       let first =
         match String.split_lines (String.strip text) with
         | first :: _ :: _ -> first ^ " …"
         | [ first ] -> first
         | [] -> ""
       in
       markdown first
     | Quiet | Normal | Verbose -> markdown text)
  | Thinking text -> render_thinking text ~verbosity
  | Tool { call; result; live_tail; subagent; allowed } ->
    let rows =
      match subagent with
      | Some s -> render_subagent ~verbosity ~width s
      | None -> Tool_render.render ~verbosity ~width call result ~live_tail
    in
    (match allowed, verbosity, rows with
     | Some note, (Normal | Verbose), header :: rest ->
       (header :: lines_at ~depth:2 ~style:dim note) @ rest
     | _ -> rows)
  | Server_tool { tool; ended } ->
    Tool_render.server_tool ~verbosity ~width ~ended tool
  | Notice (severity, text) ->
    (match verbosity, severity with
     | Quiet, (Info | Debug) -> []
     | Normal, Debug -> []
     | _ ->
       let style =
         match severity with
         | Debug -> dim
         | Info -> yellow
         | Warn -> Style.bold yellow
         | Error -> Style.bold red
       in
       lines_at ~style text)
  | Block content -> List.map content ~f:(Log_line.indent ~depth:1)
  | Delivery text ->
    List.concat_map
      (Option.value (Delivery.parse text) ~default:[])
      ~f:(fun (section : Delivery.Section.t) ->
        let header =
          Log_line.mark
            { text = "↩"; style = (if section.ok then green else red) }
            [ { text = section.kind; style = Style.bold Style.plain }
            ; { text = " " ^ section.id; style = Style.plain }
            ; { text = " \"" ^ one_line section.task ^ "\""; style = dim }
            ; { text = "  " ^ section.status
              ; style = (if section.ok then dim else red)
              }
            ]
        in
        header :: report ~verbosity (String.concat ~sep:"\n" section.body))
  | Trimmed { after = _; messages; tokens; shown } ->
    trimmed_rows ~messages ~tokens ~shown
  | Compaction summary ->
    let heading =
      Log_line.indent (Content.Line.of_string ~style:cyan "context compacted")
    in
    (match verbosity with
     | Verbose when not (String.is_empty (String.strip summary)) ->
       heading :: lines_at ~style:dim summary
     | Quiet | Normal | Verbose -> [ heading ])
;;

let render_item
      ?(sessions = Session_link.Known.empty)
      ?(width = Int.max_value)
      item
      ~verbosity
  =
  Log_line.wrap (rows ~sessions item ~verbosity ~width) ~width
;;

let live_items t : Item.t list =
  match t.stream with
  | None -> []
  | Some (Text, text) ->
    [ Item.Assistant { text = Stream_text.contents text; final = false } ]
  | Some (Thinking, text) -> [ Item.Thinking (Stream_text.contents text) ]
;;

let all_items_rev t = List.rev_append (live_items t) t.items_rev

let render_tail ?sessions t ~width ~rows ~skip ~verbosity : Content.t =
  let needed = rows + skip in
  let rec gather items acc count =
    if count >= needed
    then acc
    else (
      match items with
      | [] -> acc
      | item :: rest ->
        let lines = render_item ?sessions item ~width ~verbosity in
        gather rest (lines @ acc) (count + List.length lines))
  in
  let lines = gather (all_items_rev t) [] 0 in
  let total = List.length lines in
  let drop_front = Int.max 0 (total - needed) in
  let window = List.drop lines drop_front in
  List.take window (Int.max 0 (List.length window - skip))
;;

let finished item =
  match (item : Item.t) with
  | Tool { result = None; _ } | Server_tool { ended = false; _ } -> false
  | _ -> true
;;

let line_count ?sessions t ~width ~verbosity =
  List.sum
    (module Int)
    (all_items_rev t)
    ~f:(fun item -> List.length (render_item ?sessions item ~width ~verbosity))
;;

module Arrivals = struct
  type t =
    { lines : int
    ; items : int
    }
  [@@deriving sexp_of]
end

let shown = filter

let changed_prefixes a b =
  let la = List.length a
  and lb = List.length b in
  let rec common a b =
    if phys_equal a b
    then a
    else (
      match a, b with
      | _ :: a, _ :: b -> common a b
      | [], _ | _, [] -> [])
  in
  let shared =
    List.length (common (List.drop a (la - lb)) (List.drop b (lb - la)))
  in
  List.take a (la - shared), List.take b (lb - shared)
;;

let arrivals ?sessions ~before t ~filter ~width ~verbosity : Arrivals.t =
  (* Don't measure the whole history on each delta, flush or live tool edit. *)
  let a, b =
    match before.items_rev, t.items_rev with
    | a, b when phys_equal a b -> [], []
    | a, y :: rest when phys_equal a rest -> [], [ y ]
    | x :: a, y :: b when phys_equal a b -> [ x ], [ y ]
    | a, b -> changed_prefixes a b
  in
  let count t items_rev =
    let t = shown { t with items_rev } filter in
    ( List.sum
        (module Int)
        (all_items_rev t)
        ~f:(fun item ->
          List.length (render_item ?sessions item ~width ~verbosity))
    , List.count t.items_rev ~f:finished )
  in
  let lines_before, items_before = count before a in
  let lines, items = count t b in
  { lines = lines - lines_before; items = items - items_before }
;;

let render_all ?sessions t ~width ~verbosity : Content.t =
  List.concat_map
    (List.rev (all_items_rev t))
    ~f:(fun item -> render_item ?sessions item ~width ~verbosity)
;;

let user_message_lines
      ?(filter = Transcript_filter.all)
      ?sessions
      t
      ~width
      ~verbosity
  : int list
  =
  let shows item =
    Option.for_all (Item.kind item) ~f:(Transcript_filter.shows filter)
  in
  (* [hidden_turn]: a message of the user's is hidden since the last item
     shown, so the next one shown marks its turn. *)
  let rec go items acc offset ~hidden_turn =
    match items with
    | [] -> List.rev acc
    | item :: rest when not (shows item) ->
      let hidden_turn =
        hidden_turn
        ||
        match item with
        | Item.User _ | Item.Skill _ -> true
        | _ -> false
      in
      go rest acc offset ~hidden_turn
    | item :: rest ->
      let acc =
        match item with
        (* Past the blank line that opens the turn. *)
        | Item.User _ | Item.Skill _ -> (offset + 1) :: acc
        (* The divider, past the folded messages and the blank line. *)
        | Item.Trimmed _ ->
          (offset
           + List.length (render_item ?sessions item ~width ~verbosity)
           - 1)
          :: acc
        | _ when hidden_turn -> offset :: acc
        | _ -> acc
      in
      go
        rest
        acc
        (offset + List.length (render_item ?sessions item ~width ~verbosity))
        ~hidden_turn:false
  in
  go (List.rev (all_items_rev t)) [] 0 ~hidden_turn:false
;;

let render_window ?sessions t ~width ~rows ~top ~verbosity : Content.t =
  let total = line_count ?sessions t ~width ~verbosity in
  let skip = Int.max 0 (total - top - rows) in
  render_tail ?sessions t ~width ~rows ~skip ~verbosity
;;
