open! Core
open! Import

let short_task task =
  let line = String.strip task |> String.split_lines |> List.hd in
  let line = Option.value line ~default:"" in
  if String.length line > 60 then String.prefix line 59 ^ "…" else line
;;

module Kind = struct
  type t =
    | Subagent
    | Job
  [@@deriving sexp_of, equal]

  let word = function
    | Subagent -> "subagent"
    | Job -> "job"
  ;;

  let id_prefix = function
    | Subagent -> "a"
    | Job -> "j"
  ;;
end

module Outcome = struct
  type t =
    { status : string
    ; body : string
    ; is_error : bool
    }
  [@@deriving sexp_of]
end

module Task = struct
  type t =
    { id : string
    ; kind : Kind.t
    ; label : string
    ; name : string option
    ; host : string option
    ; started_at : float
    ; mutable cancel : Cancellation.t
    ; mutable finished : unit Promise.t
    ; output : Output_tail.t
    ; output_changed : Eio.Condition.t
    ; input : Stdin_feed.t option
    ; mutable inbox : Subagent_inbox.t option
    ; mutable outcome : Outcome.t option
    ; mutable finished_at : float option
    ; mutable activity : string
    ; mutable in_call_since : float option
      (* a subagent's: since when its latest tool call has run *)
    ; mutable output_at : float
      (* when it last had output (a job's or its tool call's), or started *)
    ; mutable delivered : bool
    }

  let id t = t.id
  let kind t = t.kind
  let label t = t.label
  let name t = t.name
  let outcome t = t.outcome
  let delivered t = t.delivered
  let started_at t = t.started_at
  let finished_at t = t.finished_at
  let output t = t.output
  let input t = t.input
  let inbox t = t.inbox
  let running t = Option.is_none t.outcome

  let await_output t ~offset =
    while running t && Output_tail.total_bytes t.output = offset do
      Eio.Condition.await_no_mutex t.output_changed
    done
  ;;

  let report t =
    let word = Kind.word t.kind in
    match t.outcome with
    | None -> sprintf "[%s %s running] %s" word t.id (short_task t.label)
    | Some outcome ->
      let header =
        sprintf "[%s %s %s] %s" word t.id outcome.status (short_task t.label)
      in
      if String.is_empty outcome.body
      then header
      else header ^ "\n" ^ outcome.body
  ;;
end

module Resume = struct
  type t =
    max_turns:int option
    -> message:(Subagent_inbox.From.t * string) option
    -> inbox:Subagent_inbox.t option
    -> call_id:string option
    -> cancel:Cancellation.t
    -> emit:(Agent_event.t -> unit)
    -> Outcome.t
end

module Parked = struct
  type t =
    { resume : Resume.t
    ; out_of_turns : bool
    }
end

module Summary = struct
  type t =
    { id : string
    ; label : string
    ; name : string option
    ; host : string option
    ; running : bool
    ; status : string option
    }
  [@@deriving sexp_of]
end

module Owner = struct
  type t =
    { id : string
    ; parent : string option
    ; data_dir : string
    ; temporary : bool
    }
end

(* Only the jobs outlive a child scope, not its switch or callbacks. *)
module Job_history = struct
  type t =
    { mutable next : int
    ; mutable newest_first : Task.t list
    ; descendants : t String.Table.t
    }

  let create next =
    { next; newest_first = []; descendants = String.Table.create () }
  ;;

  let rec find t id =
    match Hashtbl.find t.descendants id with
    | Some _ as result -> result
    | None ->
      Hashtbl.data t.descendants |> List.find_map ~f:(fun h -> find h id)
  ;;
end

type t =
  { env : Env.t
  ; sw : Switch.t
  ; mutable tasks : Task.t list (** oldest first *)
  ; completed : Eio.Condition.t
  ; mutable next_subagent_id : int
  ; mutable jobs : Job_history.t
  ; mutable emit : Agent_event.t -> unit
  ; mutable on_change : unit -> unit
  ; mutable on_queue_change : unit -> unit
  ; mutable auto_background : unit -> float option
  ; parked : Parked.t String.Table.t
  ; children : t String.Table.t
  ; mutable session : (unit -> Owner.t) option
  }

let create ~env ~sw ~first_subagent_id ~first_job_id () =
  { env
  ; sw
  ; tasks = []
  ; completed = Eio.Condition.create ()
  ; next_subagent_id = first_subagent_id
  ; jobs = Job_history.create first_job_id
  ; emit = ignore
  ; on_change = ignore
  ; on_queue_change = ignore
  ; auto_background = (fun () -> None)
  ; parked = String.Table.create ()
  ; children = String.Table.create ()
  ; session = None
  }
;;

let bind_session t f = t.session <- Some f
let session t = Option.map t.session ~f:(fun f -> f ())

let rec child t ~agent_id =
  match Hashtbl.find t.children agent_id with
  | Some _ as found -> found
  | None -> Hashtbl.data t.children |> List.find_map ~f:(child ~agent_id)
;;

let with_child t ~agent_id tasks ~f =
  Hashtbl.add_exn t.children ~key:agent_id ~data:tasks;
  tasks.jobs
  <- Hashtbl.find_or_add t.jobs.descendants agent_id ~default:(fun () ->
       tasks.jobs);
  Exn.protect ~f ~finally:(fun () -> Hashtbl.remove t.children agent_id)
;;

let inspect_jobs t ~agent_id =
  let history =
    match agent_id with
    | None -> Some t.jobs
    | Some id -> Job_history.find t.jobs id
  in
  match history with
  | None ->
    Or_error.error_string "Unknown subagent; check this session's agent ids"
  | Some jobs -> Ok (List.rev jobs.newest_first)
;;

let connect
      ?(auto_background = fun () -> None)
      ?(on_queue_change = ignore)
      t
      ~emit
      ~on_change
  =
  t.emit <- emit;
  t.on_change <- on_change;
  t.on_queue_change <- on_queue_change;
  t.auto_background <- auto_background
;;

let max_foreground_seconds = 290.
let auto_background_setting t = t.auto_background ()

let auto_background t =
  Option.value_map
    (auto_background_setting t)
    ~default:max_foreground_seconds
    ~f:(Float.min max_foreground_seconds)
;;

let seconds_text s =
  if Float.is_integer s then sprintf "%.0fs" s else sprintf "%gs" s
;;

let now t = Eio.Time.now (Eio.Stdenv.clock t.env)

let rec activity (event : Agent_event.t) =
  match event with
  | Subagent { event; _ } -> activity event
  | Tool_start call ->
    let args =
      String.map call.arguments ~f:(fun c ->
        if Char.is_whitespace c then ' ' else c)
    in
    Some (sprintf "%s %s" call.name (String.prefix args 60))
  | Message_start (Assistant _) -> Some "waiting for the model"
  | Agent_waiting { agent; starting } ->
    Some
      (if starting
       then sprintf "starting %s" agent
       else sprintf "waiting for %s" agent)
  | Message_update { delta = Thinking_delta _; _ } -> Some "thinking"
  | Message_update { delta = Text_delta _; _ } -> Some "writing"
  | Retry { attempt; max_attempts; error; delay } ->
    Some
      (sprintf
         "retrying (attempt %d/%d) in %s after: %s"
         attempt
         max_attempts
         (seconds_text delay)
         (String.prefix error 80))
  | _ -> None
;;

let rec track_call t (task : Task.t) (event : Agent_event.t) =
  match event with
  | Subagent { event; _ } -> track_call t task event
  | Tool_start _ ->
    let now = now t in
    task.in_call_since <- Some now;
    task.output_at <- now
  | Tool_output _ -> task.output_at <- now t
  | Tool_end _ | Message_start _ -> task.in_call_since <- None
  | _ -> ()
;;

let span_text s =
  let s = Float.iround_down_exn s in
  if s < 60
  then sprintf "%ds" s
  else if s < 3600
  then sprintf "%dm" (s / 60)
  else sprintf "%dh%02dm" (s / 3600) (s / 60 % 60)
;;

let long_after = 60.
let stuck_after = 600.

let stall_text ~kind ~now ~in_call_since ~output_at =
  let quiet = now -. output_at in
  let no_output =
    if Float.( >= ) quiet long_after
    then sprintf ", no output for %s" (span_text quiet)
    else ""
  in
  match (kind : Kind.t), in_call_since with
  | Job, _ -> no_output
  | Subagent, None -> ""
  | Subagent, Some since ->
    let in_call = now -. since in
    if Float.( < ) in_call long_after
    then ""
    else
      sprintf
        ", in it for %s%s%s"
        (span_text in_call)
        no_output
        (if Float.( >= ) quiet stuck_after
         then ": it may be stuck (subagent_message or subagent_cancel it)"
         else "")
;;

let avoid_subagent_ids t ids =
  List.iter ids ~f:(fun id ->
    Option.iter
      (Option.bind
         (String.chop_prefix id ~prefix:(Kind.id_prefix Subagent))
         ~f:Int.of_string_opt)
      ~f:(fun n -> t.next_subagent_id <- Int.max t.next_subagent_id (n + 1)))
;;

let next_id t (kind : Kind.t) =
  let n =
    match kind with
    | Subagent ->
      let n = t.next_subagent_id in
      t.next_subagent_id <- n + 1;
      n
    | Job ->
      let n = t.jobs.next in
      t.jobs.next <- n + 1;
      n
  in
  Kind.id_prefix kind ^ Int.to_string n
;;

let make_task
      ?input
      ?inbox
      ?output
      ?name
      ?host
      t
      ~kind
      ~label
      ~started_at
      ~cancel
  =
  let finished, resolve = Promise.create () in
  let task =
    { Task.id = next_id t kind
    ; kind
    ; label
    ; name
    ; host
    ; started_at
    ; cancel
    ; finished
    ; output = Option.value_or_thunk output ~default:Output_tail.create
    ; output_changed = Eio.Condition.create ()
    ; input
    ; inbox
    ; outcome = None
    ; finished_at = None
    ; activity = "starting"
    ; in_call_since = None
    ; output_at = started_at
    ; delivered = false
    }
  in
  t.tasks <- t.tasks @ [ task ];
  if Kind.equal kind Job then t.jobs.newest_first <- task :: t.jobs.newest_first;
  task, resolve
;;

let finish t (task : Task.t) outcome =
  task.outcome <- Some outcome;
  task.finished_at <- Some (now t);
  task.activity <- "finished";
  Eio.Condition.broadcast task.output_changed;
  Eio.Condition.broadcast t.completed
;;

let failed_outcome kind exn =
  { Outcome.status = "failed"
  ; body = sprintf "%s failed: %s" (Kind.word kind) (Exn.to_string exn)
  ; is_error = true
  }
;;

(* The agent's switch is going away: the task is not running any more,
   whatever happens next. *)
let finish_on_switch_exit t task resolve =
  finish t task { Outcome.status = "cancelled"; body = ""; is_error = true };
  task.delivered <- true;
  Promise.resolve resolve ()
;;

(* A background job's span: under the turn that launched it, on a track of
   its own, from [at] (default now) until [finish_job]. Subagents trace
   their own runs. *)
let start_job ?at (task : Task.t) =
  match task.kind with
  | Subagent -> None
  | Job ->
    Trace.start
      "job"
      ~under:"turn"
      ~track:("job " ^ task.id)
      ?at
      ~attrs:[ "job_id", String task.id; "label", Trace.short task.label ]
;;

let finish_job span (outcome : Outcome.t) =
  Trace.finish
    span
    ~status:
      (if String.equal outcome.status "cancelled"
       then Cancelled
       else if outcome.is_error
       then Error
       else Ok)
    ~attrs:[ "outcome", String outcome.status ]
;;

(* Runs [task] in the tasks' switch until [run] returns its outcome. *)
let run_task t (task : Task.t) resolve ~run =
  let close_inbox () =
    Option.iter task.inbox ~f:(fun inbox ->
      ignore (Subagent_inbox.close inbox : string list))
  in
  Option.iter task.inbox ~f:(fun inbox ->
    Subagent_inbox.set_on_change inbox (fun () -> t.on_queue_change ()));
  let emit event =
    Option.iter (activity event) ~f:(fun a -> task.activity <- a);
    track_call t task event;
    t.emit event
  in
  let job = start_job task in
  Fiber.fork ~sw:t.sw (fun () ->
    let outcome =
      match
        Trace.within job (fun () ->
          run ~id:task.id ~cancel:task.cancel ~emit ~on_output:(fun chunk ->
            task.output_at <- now t;
            Output_tail.add task.output chunk;
            Eio.Condition.broadcast task.output_changed))
      with
      | outcome -> outcome
      | exception (Eio.Cancel.Cancelled _ as exn) ->
        close_inbox ();
        finish_on_switch_exit t task resolve;
        raise exn
      | exception exn -> failed_outcome task.kind exn
    in
    finish_job job outcome;
    (* Before it counts as finished, so no message is accepted that nothing
       would take. *)
    close_inbox ();
    finish t task outcome;
    (* Its report is still delivered (and its waiters woken) when the
       agent's bookkeeping fails; the switch is the server's. *)
    Guarded.run ~what:"a background task's report" (fun () -> t.on_change ());
    Promise.resolve resolve ());
  t.on_change ()
;;

let spawn ?input ?inbox ?name ?host t ~kind ~label ~run =
  let task, resolve =
    make_task
      ?input
      ?inbox
      ?name
      ?host
      t
      ~kind
      ~label
      ~started_at:(now t)
      ~cancel:(Cancellation.create ())
  in
  run_task t task resolve ~run;
  task.id
;;

module Foreground = struct
  type 'a t =
    | Finished of 'a
    | Moved of Task.t
end

let run_foreground ?input t ~kind ~label ~after ~cancel ~on_output ~run ~outcome
  =
  let started_at = now t in
  let started_mono = Trace.now () in
  let work_cancel = Cancellation.create () in
  let output = Output_tail.create () in
  let moved = ref None in
  let output_at = ref started_at in
  let result, resolve_result = Promise.create () in
  let sink chunk =
    Output_tail.add output chunk;
    output_at := now t;
    match !moved with
    | None -> on_output chunk
    | Some ((task : Task.t), _, _) ->
      task.output_at <- !output_at;
      Eio.Condition.broadcast task.output_changed
  in
  (* The work runs in the tasks' switch, not the caller's fiber, so that it
     can outlive the call once it is moved. *)
  Fiber.fork ~sw:t.sw (fun () ->
    let ran =
      match run ~cancel:work_cancel ~on_output:sink with
      | value -> Ok value
      | exception exn -> Error exn
    in
    match !moved, ran with
    | None, _ -> Promise.resolve resolve_result ran
    | Some (task, job, resolve), Error (Eio.Cancel.Cancelled _ as exn) ->
      Trace.finish job ~status:Cancelled;
      finish_on_switch_exit t task resolve;
      raise exn
    | Some ((task : Task.t), job, resolve), ran ->
      let outcome =
        match ran with
        | Ok value ->
          (try outcome value ~output with
           | exn -> failed_outcome kind exn)
        | Error exn -> failed_outcome kind exn
      in
      finish_job job outcome;
      finish t task outcome;
      Guarded.run ~what:"a background task's report" (fun () -> t.on_change ());
      Promise.resolve resolve ());
  let finished = function
    | Ok value -> Foreground.Finished value
    | Error exn -> raise exn
  in
  let waited =
    try
      Cancellation.protect cancel ~f:(fun () ->
        Fiber.first
          (fun () -> `Done (Promise.await result))
          (fun () ->
             Eio.Time.sleep (Eio.Stdenv.clock t.env) after;
             `Timeout))
    with
    | Eio.Cancel.Cancelled _ as exn ->
      Cancellation.cancel work_cancel;
      raise exn
  in
  match waited with
  | Some (`Done ran) -> finished ran
  | None ->
    Cancellation.cancel work_cancel;
    finished (Promise.await result)
  | Some `Timeout ->
    (match Promise.peek result with
     | Some ran -> finished ran
     | None ->
       let task, resolve =
         make_task ?input ~output t ~kind ~label ~started_at ~cancel:work_cancel
       in
       task.activity <- "running";
       task.output_at <- !output_at;
       (* Moved: from its start, it outlives the call. *)
       moved := Some (task, start_job ?at:started_mono task, resolve);
       t.on_change ();
       Moved task)
;;

let tasks t ~kind =
  List.filter t.tasks ~f:(fun (task : Task.t) -> Kind.equal task.kind kind)
;;

let running_count t = List.count t.tasks ~f:Task.running

let has_running ?kind t =
  List.exists t.tasks ~f:(fun task ->
    Task.running task
    && Option.value_map kind ~default:true ~f:(Kind.equal task.kind))
;;

let summaries t ~kind =
  List.filter_map (tasks t ~kind) ~f:(fun (task : Task.t) ->
    if task.delivered
    then None
    else
      Some
        { Summary.id = task.id
        ; label = task.label
        ; name = task.name
        ; host = task.host
        ; running = Task.running task
        ; status = Option.map task.outcome ~f:(fun (o : Outcome.t) -> o.status)
        })
;;

let mark_delivered t tasks =
  let fresh =
    List.filter tasks ~f:(fun (task : Task.t) -> not task.delivered)
  in
  List.iter fresh ~f:(fun (task : Task.t) -> task.delivered <- true);
  if not (List.is_empty fresh) then t.on_change ()
;;

let awaiting_delivery (task : Task.t) =
  (not task.delivered) && not (Task.running task)
;;

let undelivered t = List.filter t.tasks ~f:awaiting_delivery
let has_undelivered t = List.exists t.tasks ~f:awaiting_delivery

let take_undelivered t =
  let tasks = undelivered t in
  mark_delivered t tasks;
  tasks
;;

let reports_message reports =
  Message.user
    ~origin:
      { Injected.empty with
        source =
          Some
            (Delivery
               { reports =
                   List.filter_map reports ~f:(fun report ->
                     String.chop_prefix report ~prefix:"["
                     |> Option.bind ~f:(String.lsplit2 ~on:']')
                     |> Option.map ~f:fst)
               })
      }
    (String.concat ~sep:"\n\n" reports)
;;

let delivery_message tasks = reports_message (List.map tasks ~f:Task.report)

let find_in candidates ~kind id =
  match
    List.find candidates ~f:(fun (task : Task.t) -> String.equal task.id id)
  with
  | Some task -> Ok task
  | None ->
    Or_error.errorf
      "unknown %s %S; known: %s"
      (Kind.word kind)
      id
      (match candidates with
       | [] -> "none"
       | tasks ->
         String.concat ~sep:", " (List.map (List.take tasks 50) ~f:Task.id))
;;

let find t ~kind id = find_in (tasks t ~kind) ~kind id

let inspect_job t ~agent_id id =
  Or_error.bind (inspect_jobs t ~agent_id) ~f:(fun jobs ->
    find_in jobs ~kind:Job (String.prefix id 128))
;;

let inbox_of t id =
  match String.lsplit2 id ~on:'/' with
  | Some (parent, _) ->
    Or_error.errorf
      "%s runs inside %s (a subagent's own subagent) and takes no messages: \
       send it to %s"
      id
      parent
      parent
  | None ->
    Or_error.bind (find t ~kind:Subagent id) ~f:(fun task ->
      match task.inbox with
      | None -> Or_error.errorf "subagent %s takes no messages" id
      | Some inbox ->
        if Task.running task && Subagent_inbox.is_open inbox
        then Ok inbox
        else if task.delivered
        then
          Or_error.errorf
            "%s has finished and its report was delivered to the main agent: \
             tell the main agent instead, or have it start a new subagent"
            id
        else
          Or_error.errorf
            "%s has finished and its report is on its way to the main agent: \
             tell the main agent instead, or have it start a new subagent"
            id)
;;

let queues t =
  List.filter_map (tasks t ~kind:Subagent) ~f:(fun task ->
    Option.bind task.inbox ~f:(fun inbox ->
      match Subagent_inbox.texts inbox with
      | [], [] -> None
      | steer, follow_up ->
        Some { Subagent_inbox.Listing.agent_id = task.id; steer; follow_up }))
;;

let rec take_next ?interrupt t ~cancel =
  match take_undelivered t with
  | _ :: _ as tasks -> tasks
  | [] when not (has_running t) -> []
  | [] ->
    let await_any () =
      (* Recheck inside the race in case a task finished before registration. *)
      if has_running t && not (has_undelivered t)
      then Eio.Condition.await_no_mutex t.completed;
      `Finished
    in
    let wait () =
      match interrupt with
      | None -> await_any ()
      | Some interrupt ->
        Fiber.first await_any (fun () ->
          interrupt ();
          `Interrupted)
    in
    (match Cancellation.protect cancel ~f:wait with
     | None -> []
     | Some `Interrupted -> take_undelivered t
     | Some `Finished -> take_next ?interrupt t ~cancel)
;;

let park t id ~out_of_turns resume =
  Hashtbl.set t.parked ~key:id ~data:{ Parked.resume; out_of_turns }
;;

let unpark t id = Option.is_some (Hashtbl.find_and_remove t.parked id)
let is_parked t id = Hashtbl.mem t.parked id

let parked_text t =
  match Hashtbl.keys t.parked |> List.sort ~compare:String.compare with
  | [] -> "none"
  | ids -> String.concat ~sep:", " ids
;;

let not_parked t id ~(task : Task.t option) =
  let can = sprintf "(those that can: %s)" (parked_text t) in
  match task with
  | None ->
    Or_error.errorf
      "unknown subagent %S: only a finished, failed, or out-of-turns subagent \
       of yours can be continued %s"
      id
      can
  | Some task ->
    (match task.outcome with
     | None ->
       Or_error.errorf
         "%s is still running: use subagent_message to tell it something"
         id
     | Some { status = "out of turns"; _ } ->
       Or_error.errorf
         "%s ran out of turns but was cancelled since, so it cannot be \
          continued %s; start a new subagent for more work"
         id
         can
     | Some outcome ->
       Or_error.errorf
         "%s %s and cannot be continued %s; start a new subagent for more work"
         id
         (if String.equal outcome.status "finished"
          then "finished"
          else sprintf "ended (%s)" outcome.status)
         can)
;;

let restart t (task : Task.t) (resume : Resume.t) ~max_turns ~message ~report =
  let finished, resolve = Promise.create () in
  let inbox = Option.map task.inbox ~f:(fun _ -> Subagent_inbox.create ()) in
  task.cancel <- Cancellation.create ();
  task.finished <- finished;
  task.inbox <- inbox;
  task.outcome <- None;
  task.finished_at <- None;
  task.delivered <- not report;
  task.activity <- "starting";
  run_task t task resolve ~run:(fun ~id:_ ~cancel ~emit ~on_output:_ ->
    resume ~max_turns ~message ~inbox ~call_id:None ~cancel ~emit)
;;

let continue_ t id ~max_turns ~message =
  let task = Result.ok (find t ~kind:Subagent id) in
  let parked =
    match task, Hashtbl.find t.parked id with
    | Some task, _ when Task.running task -> None
    | _, Some { resume; _ } ->
      Hashtbl.remove t.parked id;
      Some resume
    | _, None -> None
  in
  let message =
    Option.map message ~f:(fun m -> Subagent_inbox.From.Caller, m)
  in
  match task, parked with
  | Some task, Some resume ->
    restart t task resume ~max_turns ~message ~report:true;
    Ok `Restarted
  | None, Some resume -> Ok (`Run_here resume)
  | task, None -> not_parked t id ~task
;;

(* The user writing to a background subagent that finished (its report
   delivered): it carries on with the message, as a chat would, without
   reporting to the main agent again. *)
let reopen t ~id ~from text =
  match find t ~kind:Subagent id, Hashtbl.find t.parked id with
  | Ok task, Some { resume; _ } when (not (Task.running task)) && task.delivered
    ->
    Hashtbl.remove t.parked id;
    restart
      t
      task
      resume
      ~max_turns:None
      ~message:(Some (from, text))
      ~report:false;
    Some ()
  | _ -> None
;;

let send t ~id kind ~from text =
  if String.is_empty (String.strip text)
  then Or_error.error_string "the message is empty: type what to tell the agent"
  else (
    match inbox_of t id with
    | Ok inbox -> Subagent_inbox.push inbox kind ~from text
    | Error _ as error ->
      (match from with
       | User when Option.is_some (reopen t ~id ~from text) -> Ok ()
       | User | Caller -> Or_error.map error ~f:ignore))
;;

let cancel t ~kind id =
  Or_error.bind (find t ~kind id) ~f:(fun task ->
    if Task.running task
    then (
      Cancellation.cancel task.cancel;
      Ok ())
    else (
      match Hashtbl.find t.parked id with
      | Some { out_of_turns = true; _ } -> Ok (ignore (unpark t id : bool))
      | Some { out_of_turns = false; _ } | None ->
        Or_error.errorf "%s %s already finished" (Kind.word kind) id))
;;

let cancel_and_wait t ~kind id ~cancel =
  Or_error.bind (find t ~kind id) ~f:(fun task ->
    let was_delivered = task.delivered in
    task.delivered <- true;
    Cancellation.cancel task.cancel;
    ignore (unpark t id : bool);
    match
      Cancellation.protect cancel ~f:(fun () -> Promise.await task.finished)
    with
    | None ->
      if not was_delivered
      then (
        task.delivered <- false;
        if not (Task.running task) then t.on_change ());
      Or_error.errorf "interrupted while cancelling %s %s" (Kind.word kind) id
    | Some () ->
      ignore (unpark t id : bool);
      if not was_delivered then t.on_change ();
      Ok task)
;;

let cancel_all ?(discard = false) t =
  Hashtbl.clear t.parked;
  List.iter t.tasks ~f:(fun task ->
    if Task.running task then Cancellation.cancel task.cancel);
  if discard then mark_delivered t t.tasks
;;

let forget_finished t =
  Hashtbl.clear t.jobs.descendants;
  t.jobs.newest_first <- List.filter t.jobs.newest_first ~f:Task.running;
  Hashtbl.clear t.parked;
  t.tasks <- List.filter t.tasks ~f:Task.running
;;

let rec wait_all t =
  (* Wait for the whole snapshot before looking for new or restarted tasks. *)
  match
    List.filter_map t.tasks ~f:(fun task ->
      Option.some_if (Task.running task) task.finished)
  with
  | [] -> ()
  | pending ->
    List.iter pending ~f:Promise.await;
    wait_all t
;;

let bytes_text n =
  if n < 1024
  then sprintf "%d B" n
  else if n < 1024 * 1024
  then sprintf "%.1f KB" (Float.of_int n /. 1024.)
  else sprintf "%.1f MB" (Float.of_int n /. 1024. /. 1024.)
;;

let describe t ~(kind : Kind.t) = function
  | [] ->
    (match kind with
     | Subagent -> "no subagents"
     | Job -> "no jobs")
  | tasks ->
    let now = now t in
    String.concat
      ~sep:"\n"
      (List.map tasks ~f:(fun (task : Task.t) ->
         let state =
           match task.outcome with
           | None -> "running"
           | Some outcome when task.delivered -> outcome.status ^ ", delivered"
           | Some outcome -> outcome.status
         in
         let elapsed =
           Option.value task.finished_at ~default:now -. task.started_at
         in
         let stall =
           if Task.running task
           then
             stall_text
               ~kind
               ~now
               ~in_call_since:task.in_call_since
               ~output_at:task.output_at
           else ""
         in
         let last =
           match kind with
           | Subagent -> task.activity ^ stall
           | Job ->
             sprintf
               "%s, %s%s"
               (bytes_text (Output_tail.total_bytes task.output))
               (Option.value
                  (Output_tail.last_line task.output)
                  ~default:"no output"
                |> short_task)
               stall
         in
         sprintf
           "%s  %s%s  %.0fs  %s  (last: %s)"
           task.id
           state
           (Option.value_map task.host ~default:"" ~f:(sprintf ", on %s"))
           elapsed
           (short_task task.label)
           last))
;;

let status_text t ~kind = describe t ~kind (tasks t ~kind)

let job_status t ~agent_id =
  Or_error.map (inspect_jobs t ~agent_id) ~f:(describe t ~kind:Job)
;;

module For_testing = struct
  let stall_text = stall_text
end
