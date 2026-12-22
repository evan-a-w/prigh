open! Core
open! Import

module State = struct
  type t =
    | Running
    | Complete
    | Failed
  [@@deriving sexp_of]

  let to_string = function
    | Running -> "running"
    | Complete -> "complete"
    | Failed -> "failed"
  ;;
end

module Summary = struct
  type t =
    { id : string
    ; call_id : string
    ; parent : string option
    ; task : string
    ; name : string option
    ; model : string
    ; host : string option
    ; engine : string option
    ; thinking : string option
    ; cwd : string option
    ; worktree : Agent_worktree.t option
    ; state : State.t
    ; started_at : float
    ; updated_at : float
    ; ended_at : float option
    ; turns : int
    ; tool_calls : int
    ; current_tool : (string * float) option
    ; message_count : int
    ; stale : bool
    ; result : Tool_result.t option
    }
  [@@deriving sexp_of]
end

module Entry = struct
  type t =
    { id : string
    ; call_id : string
    ; parent : string option
    ; task : string
    ; name : string option
    ; model : string
    ; host : string option
    ; engine : string option
    ; thinking : string option
    ; cwd : string option
    ; worktree : Agent_worktree.t option
    ; started_at : float
    ; mutable updated_at : float
    ; mutable ended : (float * int) option (** time, run it ended in *)
    ; mutable result : Tool_result.t option
    ; mutable turns : int
    ; mutable tool_calls : int
    ; mutable current_tool : (string * float) option
    ; session : Session.t
    ; mutable message_count : int
    ; mutable replay_rev : (float * Message.t) list
    }
end

(* One line of [subagents.jsonl]: what is needed to rebuild the entries, in
   the order it was recorded. Streaming progress is not written. *)
module Line = struct
  module Result = struct
    type t =
      { text : string
      ; is_error : bool
      ; images : Image.t list [@jsonaf.default []] [@jsonaf_drop_default.equal]
      }
    [@@deriving jsonaf]

    let of_tool_result ({ text; is_error; images } : Tool_result.t) =
      { text; is_error; images }
    ;;

    let to_tool_result { text; is_error; images } =
      { Tool_result.text; is_error; images }
    ;;
  end

  type t =
    | Run of { run : int }
    | Start of
        { id : string
        ; call_id : string
        ; parent : string option [@jsonaf.option]
        ; task : string
        ; name : string option [@jsonaf.option]
        ; model : string
        ; host : string option [@jsonaf.option]
        ; engine : string option [@jsonaf.option]
        ; thinking : string option [@jsonaf.option]
        ; cwd : string option [@jsonaf.option]
        ; worktree : Agent_worktree.t option [@jsonaf.option]
        ; at : float
        ; run : int
        }
    | Continue of
        { id : string
        ; at : float
        ; run : int
        }
    | Message of
        { id : string
        ; at : float
        ; turns : int
        ; tool_calls : int
        ; message : Message.t
        }
    | End of
        { id : string
        ; at : float
        ; run : int
        ; turns : int
        ; tool_calls : int
        ; result : Result.t
        }
  [@@deriving jsonaf]
end

type t =
  { entries : Entry.t Queue.t (** oldest first *)
  ; by_id : Entry.t String.Table.t
  ; mutable root : Session.t option
  ; mutable runs : int
  ; mutable dir : unit -> string option
  ; mutable interrupted : Entry.t list
    (** ended by [load], oldest first, their ends not written yet *)
  }

let create () =
  { entries = Queue.create ()
  ; by_id = String.Table.create ()
  ; root = None
  ; runs = 0
  ; dir = (fun () -> None)
  ; interrupted = []
  }
;;

let file_name = "subagents.jsonl"

let write t (line : Line.t) =
  Option.iter (t.dir ()) ~f:(fun dir ->
    let path = Filename.concat dir file_name in
    let append () =
      Out_channel.with_file path ~append:true ~f:(fun oc ->
        Out_channel.output_string oc (Json.to_string (Line.jsonaf_of_t line));
        Out_channel.newline oc)
    in
    match line with
    | Run _ -> if Sys_unix.file_exists_exn path then append ()
    | Start _ | Continue _ | Message _ | End _ ->
      Core_unix.mkdir_p dir;
      append ())
;;

let start
      t
      ~id
      ~call_id
      ~parent
      ~task
      ~name
      ~model
      ~host
      ~engine
      ~thinking
      ~cwd
      ~worktree
      ~at
  =
  let owner =
    match Option.bind parent ~f:(Hashtbl.find t.by_id) with
    | Some e -> Some e.session
    | None -> t.root
  in
  let session =
    Session.create_child
      ~dir:
        (Option.value_map t.root ~default:"." ~f:(fun root ->
           Session.data_dir (Session.path root)))
      ~parent:(Option.map owner ~f:Session.id)
      ~agent_id:id
      ~cwd:
        (Option.value
           cwd
           ~default:(Option.value_map owner ~default:"." ~f:Session.cwd))
      ~at
  in
  let entry =
    { Entry.id
    ; call_id
    ; parent
    ; task
    ; name
    ; model
    ; host
    ; engine
    ; thinking
    ; cwd
    ; worktree
    ; started_at = at
    ; updated_at = at
    ; ended = None
    ; result = None
    ; turns = 0
    ; tool_calls = 0
    ; current_tool = None
    ; session
    ; message_count = 0
    ; replay_rev = []
    }
  in
  Hashtbl.set t.by_id ~key:id ~data:entry;
  Queue.enqueue t.entries entry
;;

(* Rebuilding a parent only needs the summaries. Index old messages on
   the first transcript read or continuation. *)
let session (e : Entry.t) =
  List.iter (List.rev e.replay_rev) ~f:(fun (at, message) ->
    ignore (Session.append_message e.session ~at message : Session.Entry.t));
  e.replay_rev <- [];
  e.session
;;

let reopen (e : Entry.t) ~at =
  e.result <- None;
  e.ended <- None;
  e.updated_at <- at
;;

let end_ t (e : Entry.t) ~at ~result =
  e.result <- Some result;
  e.ended <- Some (at, t.runs);
  e.current_tool <- None
;;

let write_end t (e : Entry.t) =
  match e.ended, e.result with
  | Some (at, run), Some result ->
    write
      t
      (End
         { id = e.id
         ; at
         ; run
         ; turns = e.turns
         ; tool_calls = e.tool_calls
         ; result = Line.Result.of_tool_result result
         })
  | _ -> ()
;;

let rec record_in t ~now ~parent (event : Agent_event.t) =
  let touch id f =
    Option.iter (Hashtbl.find t.by_id id) ~f:(fun (e : Entry.t) ->
      e.updated_at <- now;
      f e)
  in
  match event with
  | Agent_start ->
    if Option.is_none parent
    then (
      t.runs <- t.runs + 1;
      write t (Run { run = t.runs }))
  | Subagent_start { agent_id; continued = true; _ }
    when Hashtbl.mem t.by_id agent_id ->
    touch agent_id (fun e ->
      reopen e ~at:now;
      write t (Continue { id = agent_id; at = now; run = t.runs }))
  | Subagent_start
      { call_id
      ; agent_id
      ; task
      ; name
      ; model
      ; host
      ; engine
      ; thinking
      ; cwd
      ; worktree
      ; _
      } ->
    let name = Some name in
    let thinking = Some (Thinking.to_string thinking) in
    let cwd = Some cwd in
    start
      t
      ~id:agent_id
      ~call_id
      ~parent
      ~task
      ~name
      ~model
      ~host
      ~engine
      ~thinking
      ~cwd
      ~worktree
      ~at:now;
    write
      t
      (Start
         { id = agent_id
         ; call_id
         ; parent
         ; task
         ; name
         ; model
         ; host
         ; engine
         ; thinking
         ; cwd
         ; worktree
         ; at = now
         ; run = t.runs
         })
  | Subagent_end { agent_id; result; _ } ->
    touch agent_id (fun e ->
      end_ t e ~at:now ~result;
      write_end t e)
  | Subagent { agent_id; event = inner; call_id = _ } ->
    (match inner with
     | Subagent_start _ | Subagent_end _ | Subagent _ ->
       record_in t ~now ~parent:(Some agent_id) inner
     | Turn_start -> touch agent_id (fun e -> e.turns <- e.turns + 1)
     | Tool_start call ->
       touch agent_id (fun e ->
         e.tool_calls <- e.tool_calls + 1;
         e.current_tool <- Some (call.name, now))
     | Tool_end _ -> touch agent_id (fun e -> e.current_tool <- None)
     | Message_end message ->
       touch agent_id (fun e ->
         ignore
           (Session.append_message (session e) ~at:now message
            : Session.Entry.t);
         e.message_count <- e.message_count + 1;
         write
           t
           (Message
              { id = e.id
              ; at = now
              ; turns = e.turns
              ; tool_calls = e.tool_calls
              ; message
              }))
     | _ -> touch agent_id ignore)
  | _ -> ()
;;

let record t ~now event = record_in t ~now ~parent:None event

let replay t (line : Line.t) =
  let with_entry id f = Option.iter (Hashtbl.find t.by_id id) ~f in
  match line with
  | Run { run } -> t.runs <- Int.max t.runs run
  | Start
      { id
      ; call_id
      ; parent
      ; task
      ; name
      ; model
      ; host
      ; engine
      ; thinking
      ; cwd
      ; worktree
      ; at
      ; run
      } ->
    t.runs <- Int.max t.runs run;
    start
      t
      ~id
      ~call_id
      ~parent
      ~task
      ~name
      ~model
      ~host
      ~engine
      ~thinking
      ~cwd
      ~worktree
      ~at
  | Continue { id; at; run } ->
    t.runs <- Int.max t.runs run;
    with_entry id (reopen ~at)
  | Message { id; at; turns; tool_calls; message } ->
    with_entry id (fun e ->
      e.updated_at <- at;
      e.turns <- turns;
      e.tool_calls <- tool_calls;
      e.replay_rev <- (at, message) :: e.replay_rev;
      e.message_count <- e.message_count + 1)
  | End { id; at; run; turns; tool_calls; result } ->
    t.runs <- Int.max t.runs run;
    with_entry id (fun e ->
      e.updated_at <- at;
      e.turns <- turns;
      e.tool_calls <- tool_calls;
      e.result <- Some (Line.Result.to_tool_result result);
      e.ended <- Some (at, run))
;;

let interrupted = "[interrupted] the backend stopped before it finished"

(* Parsed logs: a session opened again after its agent was evicted need not
   parse its log again. *)
let lines : Line.t list File_cache.t =
  File_cache.create ~max_bytes:(64 * 1024 * 1024) ()
;;

let read_lines path =
  Or_error.try_with (fun () ->
    List.filter_map (In_channel.read_lines path) ~f:(fun line ->
      match Line.t_of_jsonaf (Json.of_string line) with
      | line -> Some line
      | exception _ -> None))
;;

let load ?root t ~dir =
  t.root <- root;
  Queue.clear t.entries;
  Hashtbl.clear t.by_id;
  t.runs <- 0;
  t.dir <- dir;
  t.interrupted <- [];
  Option.iter (dir ()) ~f:(fun dir ->
    let path = Filename.concat dir file_name in
    if Sys_unix.file_exists_exn path
    then (
      (match File_cache.find_or_read lines path ~read:read_lines with
       | Ok lines -> List.iter lines ~f:(replay t)
       | Error _ -> ());
      t.interrupted
      <- Queue.filter t.entries ~f:(fun (e : Entry.t) ->
           Option.is_none e.result)
         |> Queue.to_list;
      (* Not written until reported, so that a later load finds the same
         end and reports it if this one did not. *)
      List.iter t.interrupted ~f:(fun e ->
        end_ t e ~at:e.updated_at ~result:(Tool_result.error interrupted))))
;;

let detach t = t.dir <- (fun () -> None)

(* A background subagent of the main agent: the synchronous ones are named
   after their call, and their caller's call is interrupted too. *)
let reportable (e : Entry.t) =
  Option.is_none e.parent && not (String.equal e.id e.call_id)
;;

let has_interrupted t = List.exists t.interrupted ~f:reportable

let summary t (e : Entry.t) =
  { Summary.id = e.id
  ; call_id = e.call_id
  ; parent = e.parent
  ; task = e.task
  ; name = e.name
  ; host = e.host
  ; engine = e.engine
  ; thinking = e.thinking
  ; cwd = e.cwd
  ; worktree = e.worktree
  ; model = e.model
  ; state =
      (match e.result with
       | None -> Running
       | Some { is_error = true; _ } -> Failed
       | Some _ -> Complete)
  ; started_at = e.started_at
  ; updated_at = e.updated_at
  ; ended_at = Option.map e.ended ~f:fst
  ; turns = e.turns
  ; tool_calls = e.tool_calls
  ; current_tool = e.current_tool
  ; message_count = e.message_count
  ; stale = Option.exists e.ended ~f:(fun (_, run) -> run < t.runs)
  ; result = e.result
  }
;;

let summaries t = Queue.to_list t.entries |> List.map ~f:(summary t)

let ancestors t (e : Entry.t) =
  let rec go acc (e : Entry.t) =
    match Option.bind e.parent ~f:(Hashtbl.find t.by_id) with
    | None -> List.rev acc
    | Some parent -> go (parent :: acc) parent
  in
  go [] e
;;

let orphan_ends t ~alive ~why =
  Queue.to_list t.entries
  |> List.rev
  |> List.filter_map ~f:(fun (e : Entry.t) ->
    let ancestors = ancestors t e in
    let root = Option.value (List.last ancestors) ~default:e in
    if Option.is_some e.result || alive root.id
    then None
    else (
      let end_ =
        Agent_event.Subagent_end
          { call_id = e.call_id
          ; agent_id = e.id
          ; usage = Usage.zero
          ; turns = e.turns
          ; cost_usd = 0.
          ; result = Tool_result.error ("[interrupted] " ^ why root.id)
          }
      in
      Some
        (List.fold ancestors ~init:end_ ~f:(fun event (parent : Entry.t) ->
           Agent_event.Subagent
             { call_id = parent.call_id; agent_id = parent.id; event }))))
;;

let take_interrupted t =
  let entries = t.interrupted in
  t.interrupted <- [];
  List.iter entries ~f:(write_end t);
  List.filter_map entries ~f:(fun e ->
    if reportable e
    then Some (summary t e, Session.timed_messages (session e))
    else None)
;;

let find_entry t key =
  match Hashtbl.find t.by_id key with
  | Some e -> Some e
  | None ->
    Queue.find t.entries ~f:(fun (e : Entry.t) -> String.equal e.call_id key)
;;

let find_summary t key = Option.map (find_entry t key) ~f:(summary t)

let find_session t key =
  Option.map (find_entry t key) ~f:(fun e -> summary t e, session e)
;;

let find t key =
  Option.map (find_session t key) ~f:(fun (summary, session) ->
    summary, Session.timed_messages session)
;;

let save_all t =
  if t.runs > 0 then write t (Run { run = t.runs });
  Queue.iter t.entries ~f:(fun (e : Entry.t) ->
    write
      t
      (Start
         { id = e.id
         ; call_id = e.call_id
         ; parent = e.parent
         ; task = e.task
         ; name = e.name
         ; host = e.host
         ; engine = e.engine
         ; model = e.model
         ; thinking = e.thinking
         ; cwd = e.cwd
         ; worktree = e.worktree
         ; at = e.started_at
         ; run = t.runs
         });
    List.iter
      (Session.timed_messages (session e))
      ~f:(fun (m : Timed_message.t) ->
        write
          t
          (Message
             { id = e.id
             ; at = Option.value m.at ~default:e.updated_at
             ; turns = e.turns
             ; tool_calls = e.tool_calls
             ; message = m.message
             }));
    write_end t e)
;;
