open! Core
open! Import

let background_of (context : Tool.Context.t) =
  match context.background with
  | Some background -> background
  | None -> raise (Tool_args.Invalid "background jobs are not available here")
;;

let ok_or_invalid = function
  | Ok x -> x
  | Error e -> raise (Tool_args.Invalid (Error.to_string_hum e))
;;

let spec ~name ~description parameters =
  { Tool_spec.name
  ; parallel_safe = true
  ; on_host = false
  ; freeform = None
  ; native = None
  ; destructive = Never
  ; description
  ; parameters
  }
;;

let now (context : Tool.Context.t) = Eio.Time.now (Eio.Stdenv.clock context.env)

let agent_param =
  ( "agent_id"
  , `String
  , "Inspect a subagent's jobs by its id (default: your own jobs)" )
;;

let status_tool =
  let spec =
    spec
      ~name:"job_status"
      ~description:
        "List background shell jobs: id, state, elapsed time, command, output \
         size and last output line."
      (Tool_args.schema [ agent_param ])
  in
  let run context args =
    let agent_id = Tool_args.string_opt args "agent_id" in
    Tool.Result.ok
      (ok_or_invalid
         (Background_tasks.job_status (background_of context) ~agent_id))
  in
  { Tool.spec; run }
;;

let output_text task ~now ~lines ~offset =
  let all = Output_tail.lines (Background_tasks.Task.output task) in
  let total = List.length all in
  let stop = Int.max 0 (total - offset) in
  let start = Int.max 0 (stop - lines) in
  let shown = List.sub all ~pos:start ~len:(stop - start) in
  let state =
    match Background_tasks.Task.outcome task with
    | None -> "running"
    | Some outcome -> outcome.status
  in
  let elapsed =
    Option.value (Background_tasks.Task.finished_at task) ~default:now
    -. Background_tasks.Task.started_at task
  in
  let header =
    sprintf
      "[job %s %s after %.0fs, %d bytes; %s] %s"
      (Background_tasks.Task.id task)
      state
      elapsed
      (Output_tail.total_bytes (Background_tasks.Task.output task))
      (if total = 0
       then "no output"
       else if start = stop
       then sprintf "no lines in range; %d retained" total
       else sprintf "lines %d-%d of %d" (start + 1) stop total)
      (Background_tasks.short_task (Background_tasks.Task.label task))
  in
  let body = Truncate.tail (String.concat ~sep:"\n" shown) in
  if String.is_empty body.text then header else header ^ "\n" ^ body.text
;;

let output_tool =
  let spec =
    spec
      ~name:"job_output"
      ~description:
        "Show recent output of a background job without waiting for it (its \
         exit report is still delivered as usual)."
      (Tool_args.schema
         ~required:[ "id" ]
         [ "id", `String, "Job id"
         ; agent_param
         ; "lines", `Integer, "How many lines (default 50)"
         ; ( "offset"
           , `Integer
           , "Skip this many of the most recent lines, to page back (default 0)"
           )
         ])
  in
  let run (context : Tool.Context.t) args =
    let id = Tool_args.string args "id" in
    let lines = Option.value (Tool_args.int_opt args "lines") ~default:50 in
    let offset = Option.value (Tool_args.int_opt args "offset") ~default:0 in
    let agent_id = Tool_args.string_opt args "agent_id" in
    let task =
      ok_or_invalid
        (Background_tasks.inspect_job (background_of context) ~agent_id id)
    in
    Tool.Result.ok
      (output_text
         task
         ~now:(now context)
         ~lines:(Int.max 0 lines)
         ~offset:(Int.max 0 offset))
  in
  { Tool.spec; run }
;;

let kill_tool =
  let spec =
    spec
      ~name:"job_kill"
      ~description:
        "Kill a background job (its whole process group, on the host it runs \
         on) and return its final output tail."
      (Tool_args.schema ~required:[ "id" ] [ "id", `String, "Job id" ])
  in
  let run (context : Tool.Context.t) args =
    let id = Tool_args.string args "id" in
    let task =
      ok_or_invalid
        (Background_tasks.cancel_and_wait
           (background_of context)
           ~kind:Job
           id
           ~cancel:context.cancel)
    in
    Tool.Result.ok (Background_tasks.Task.report task)
  in
  { Tool.spec; run }
;;

let default_wait_ms = 1000
let max_wait_ms = 30_000

(* Output settles when nothing new arrived for this long. *)
let quiet_ms = 300

(* What the job printed after [offset] bytes: until it exits, [wait_ms]
   pass, or the output that started arriving goes quiet. *)
let collect_output (context : Tool.Context.t) task ~offset ~wait_ms =
  let clock = Eio.Stdenv.mono_clock context.env in
  let now () =
    Int64.to_float (Mtime.to_uint64_ns (Eio.Time.Mono.now clock)) /. 1e9
  in
  let deadline = now () +. (Float.of_int wait_ms /. 1000.) in
  let output = Background_tasks.Task.output task in
  let rec wait () =
    let total = Output_tail.total_bytes output in
    let remaining = deadline -. now () in
    if Background_tasks.Task.running task && Float.(remaining > 0.)
    then (
      let delay =
        if total > offset
        then Float.min remaining (Float.of_int quiet_ms /. 1000.)
        else remaining
      in
      Fiber.first
        (fun () -> Background_tasks.Task.await_output task ~offset:total)
        (fun () -> Eio.Time.Mono.sleep clock delay);
      if Output_tail.total_bytes output <> total then wait ())
  in
  if wait_ms > 0
  then ignore (Cancellation.protect context.cancel ~f:wait : unit option);
  Output_tail.since output offset
;;

let input_tool =
  let spec =
    { (spec
         ~name:"job_input"
         ~description:
           "Write text to a running background job's stdin (a pipe, not a \
            terminal), optionally closing it afterwards, to drive interactive \
            programs (REPLs, prompts). Include the newline a line needs. \
            Returns the output the job printed in response: whatever arrives \
            until it goes quiet, the job exits or wait_ms pass. Programs that \
            buffer output when stdin is not a terminal may need a flag \
            (python3 -u -i, stdbuf -oL)."
         (Tool_args.schema
            ~required:[ "id"; "input" ]
            [ "id", `String, "Job id"
            ; "input", `String, "Text to write (may be empty to only close)"
            ; ( "close"
              , `Boolean
              , "Close stdin after writing (end of input), default false" )
            ; ( "wait_ms"
              , `Integer
              , sprintf
                  "How long to wait for output, in milliseconds (default %d, \
                   at most %d)"
                  default_wait_ms
                  max_wait_ms )
            ]))
      with
      parallel_safe = false
    ; destructive = Always (* the job may run what it reads *)
    }
  in
  let run (context : Tool.Context.t) args =
    let id = Tool_args.string args "id" in
    let input = Tool_args.string args "input" in
    let close = Option.value (Tool_args.bool_opt args "close") ~default:false in
    let wait_ms =
      Int.clamp_exn
        (Option.value
           (Tool_args.int_opt args "wait_ms")
           ~default:default_wait_ms)
        ~min:0
        ~max:max_wait_ms
    in
    let task =
      ok_or_invalid (Background_tasks.find (background_of context) ~kind:Job id)
    in
    let refused reason =
      Tool.Result.error (sprintf "cannot write to job %s: %s" id reason)
    in
    match
      Background_tasks.Task.input task, Background_tasks.Task.outcome task
    with
    | _, Some outcome ->
      refused
        (sprintf
           "it has already exited (%s); start it again with bash and background"
           outcome.status)
    | None, None -> refused "it was started without a stdin pipe"
    | Some feed, None ->
      let offset =
        Output_tail.total_bytes (Background_tasks.Task.output task)
      in
      (match Stdin_feed.write feed input ~close with
       | Error e -> refused (Error.to_string_hum e)
       | Ok () ->
         let output = collect_output context task ~offset ~wait_ms in
         let state =
           match Background_tasks.Task.outcome task with
           | None -> ""
           | Some outcome -> sprintf "; it then %s" outcome.status
         in
         let header =
           sprintf
             "sent %d byte%s to job %s%s%s"
             (String.length input)
             (if String.length input = 1 then "" else "s")
             id
             (if close then " and closed its stdin" else "")
             state
         in
         let body =
           if String.is_empty output
           then "(no output yet; job_output shows what comes later)"
           else (Truncate.tail (Utf8.sanitize output)).text
         in
         Tool.Result.ok (header ^ "\n" ^ body))
  in
  { Tool.spec; run }
;;

let tools = [ status_tool; output_tool; input_tool; kill_tool ]
