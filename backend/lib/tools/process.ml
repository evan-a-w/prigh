open! Core
open! Import

module Exit = struct
  type t =
    | Exited of int
    | Signaled of Signal.t
    | Timed_out
    | Cancelled
  [@@deriving sexp_of]

  let is_success = function
    | Exited 0 -> true
    | Exited _ | Signaled _ | Timed_out | Cancelled -> false
  ;;
end

let pump source ~on_data =
  let buf = Cstruct.create 65536 in
  try
    while true do
      let n = Eio.Flow.single_read source buf in
      on_data (Cstruct.to_string buf ~len:n)
    done
  with
  | End_of_file -> ()
;;

(* After a kill, how long the output is still read: what escaped the tree
   (a daemon reparented to init) may hold the pipes for ever. *)
let drain_after_kill = 1.

(* After a kill, how long its exit is waited for: a process in an
   uninterruptible sleep is reaped only once that ends. *)
let reap_after_kill = 2.

(* How long a timed-out command has between SIGTERM and SIGKILL. *)
let timeout_term_grace = 2.

(* Once the command exited, how long its output may take to end before
   whether anything of its process group is left is looked at, at first and
   at most. *)
let settle_after_exit = 0.2
let settle_max = 1.

(* Whether [f] returns within [seconds]. *)
let within clock seconds f =
  match Eio.Time.with_timeout clock seconds (fun () -> Ok (f ())) with
  | Ok () -> true
  | Error `Timeout -> false
;;

let run
      ~(env : Env.t)
      ?cwd
      ?(extra_env = [])
      ?(unset_env = [])
      ?(stdin = "")
      ?input
      ?timeout
      ?(cancel = Cancellation.never)
      ?(on_stdout = ignore)
      ?(on_stderr = ignore)
      ?(merge_stderr = false)
      ?term_grace
      ?(on_spawn = ignore)
      ?(extra_fds = [])
      ~prog
      ~args
      ()
  =
  Switch.run
  @@ fun sw ->
  let mgr = Eio.Stdenv.process_mgr env in
  let clock = Eio.Stdenv.clock env in
  let stdin_r, stdin_w = Eio_unix.pipe sw in
  let stdout_r, stdout_w = Eio_unix.pipe sw in
  let stderr = if merge_stderr then None else Some (Eio_unix.pipe sw) in
  let process_env =
    if List.is_empty extra_env && List.is_empty unset_env
    then None
    else (
      let overridden =
        String.Set.of_list (unset_env @ List.map extra_env ~f:fst)
      in
      let inherited =
        Array.filter (Core_unix.environment ()) ~f:(fun entry ->
          match String.lsplit2 entry ~on:'=' with
          | Some (key, _) -> not (Set.mem overridden key)
          | None -> true)
      in
      let extra =
        let seen = String.Hash_set.create () in
        List.rev extra_env
        |> List.filter ~f:(fun (k, _) ->
          if Hash_set.mem seen k
          then false
          else (
            Hash_set.add seen k;
            true))
        |> List.rev
        |> List.map ~f:(fun (k, v) -> k ^ "=" ^ v)
        |> Array.of_list
      in
      Some (Array.append inherited extra))
  in
  (* The child leads its own process group so that on cancel or timeout its
     descendants die with it; otherwise they keep the pipes open. *)
  let child =
    Eio_unix.Process.spawn_unix
      ~sw
      mgr
      ?cwd:(Option.map cwd ~f:(fun d -> Eio.Path.(Eio.Stdenv.fs env / d)))
      ~pgid:0
      ~fds:
        ([ 0, Eio_unix.Resource.fd stdin_r, `Blocking
         ; 1, Eio_unix.Resource.fd stdout_w, `Blocking
         ; ( 2
           , Eio_unix.Resource.fd
               (match stderr with
                | Some (_, stderr_w) -> stderr_w
                | None -> stdout_w)
           , `Blocking )
         ]
         @ List.map extra_fds ~f:(fun (n, fd) -> n, fd, `Blocking))
      ?env:process_env
      (prog :: args)
  in
  let pid = Pid.of_int (Eio.Process.pid child) in
  let group = `Group pid in
  let exited, set_exited = Promise.create () in
  (* Cancelled by Eio (the switch above ending, e.g. the process exiting),
     not by [cancel]: Eio kills only the child, not what it started. Once
     the child is reaped, its pid (the group's id) may be another's. *)
  Switch.on_release sw (fun () ->
    if not (Promise.is_resolved exited)
    then Signal_unix.send_i Signal.kill group);
  on_spawn pid;
  Eio.Flow.close stdin_r;
  Eio.Flow.close stdout_w;
  Option.iter stderr ~f:(fun (_, stderr_w) -> Eio.Flow.close stderr_w);
  (* Every fiber reading or writing the pipes is a daemon, which the end of
     the switch stops: what escaped the process group may keep them open for
     ever, and stopping the command never waits on them. The child may exit
     without reading its input; that must not be an error. *)
  (match input with
   | None ->
     Fiber.fork_daemon ~sw (fun () ->
       (try Eio.Flow.copy_string stdin stdin_w with
        | Eio.Io _ -> ());
       Eio.Flow.close stdin_w;
       `Stop_daemon)
   | Some input ->
     Fiber.fork_daemon ~sw (fun () ->
       let rec loop ~open_ =
         match Stdin_feed.take input with
         | Data data ->
           if open_
           then (
             match Eio.Flow.copy_string data stdin_w with
             | () -> loop ~open_
             | exception Eio.Io _ -> loop ~open_:false)
           else loop ~open_
         | Close ->
           if open_ then Eio.Flow.close stdin_w;
           loop ~open_:false
       in
       loop ~open_:true));
  Fiber.fork_daemon ~sw (fun () ->
    Promise.resolve set_exited (Eio.Process.await child);
    `Stop_daemon);
  (* Non-blocking (as Eio makes them today) so that a pending read is
     cancellable on every backend: io_uring cannot cancel a blocking one. *)
  let output_ended, set_output_ended = Promise.create () in
  List.iter
    (stdout_r :: Option.value_map stderr ~default:[] ~f:(fun (r, _) -> [ r ]))
    ~f:(fun r ->
      Eio_unix.Fd.use_exn
        "set_nonblock"
        (Eio_unix.Resource.fd r)
        Core_unix.set_nonblock);
  (* A pump can be waiting for a consumer (e.g. $process line acks),
     not a pipe held open by an escaped daemon. *)
  let delivering = ref 0 in
  let deliver f data =
    incr delivering;
    f data;
    decr delivering
  in
  Fiber.fork_daemon ~sw (fun () ->
    Fiber.both
      (fun () -> pump stdout_r ~on_data:(deliver on_stdout))
      (fun () ->
         Option.iter stderr ~f:(fun (stderr_r, _) ->
           pump stderr_r ~on_data:(deliver on_stderr)));
    Promise.resolve set_output_ended ();
    `Stop_daemon);
  (* EPERM: the id is another user's group now. *)
  let group_gone () =
    match Signal_unix.send Signal.zero group with
    | `No_such_process -> true
    | `Ok -> false
    | exception Core_unix.Unix_error (EPERM, _, _) -> true
    | exception _ -> false
  in
  (* Once the child is reaped and its group gone, the group's id may be
     another's: nothing is sent to it then. *)
  let signal s =
    if not (Promise.is_resolved exited && group_gone ())
    then Signal_unix.send_i s group
  in
  (* It exited, and its output ended or is held only by what left its
     process group (a daemon), which is not waited for. *)
  let finished () =
    let status = Promise.await exited in
    let rec settle wait =
      if
        not
          (within clock wait (fun () -> Promise.await output_ended)
           || (!delivering = 0 && group_gone ()))
      then settle (Float.min settle_max (wait *. 2.))
    in
    settle settle_after_exit;
    status
  in
  let outcome =
    Fiber.any
      [ (fun () -> `Done (finished ()))
      ; (fun () ->
          Cancellation.await cancel;
          `Cancelled)
      ; (fun () ->
          match timeout with
          | None -> Fiber.await_cancel ()
          | Some span ->
            Eio.Time.sleep clock (Time_ns.Span.to_sec span);
            `Timed_out)
      ]
  in
  (* Asked to stop: with a [grace], the end of input and SIGTERM first, so
     that it may save its state; then SIGKILL to whatever is left of what it
     started. Its output and exit are then waited for, but only briefly. *)
  let stop ~grace =
    let stopped =
      Float.( > ) grace 0.
      &&
      (Option.iter input ~f:(fun input ->
         ignore (Stdin_feed.write input "" ~close:true : unit Or_error.t));
       signal Signal.term;
       within clock grace (fun () ->
         ignore (finished () : Eio.Process.exit_status)))
    in
    Option.iter input ~f:Stdin_feed.finish;
    (* A group member ignoring TERM with redirected stdio survives both
       the leader exiting and EOF. Never walk a reaped leader's pid. *)
    if Promise.is_resolved exited
    then signal Signal.kill
    else if not stopped
    then Process_tree.kill ~env ~root:pid;
    ignore
      (within clock drain_after_kill (fun () ->
         ignore (finished () : Eio.Process.exit_status))
       : bool);
    ignore
      (within clock reap_after_kill (fun () ->
         ignore (Promise.await exited : Eio.Process.exit_status))
       : bool)
  in
  let exit : Exit.t =
    match outcome with
    | `Cancelled ->
      stop
        ~grace:(Option.value_map term_grace ~default:0. ~f:Time_ns.Span.to_sec);
      Cancelled
    | `Timed_out ->
      stop ~grace:timeout_term_grace;
      Timed_out
    | `Done (`Exited n) -> Exited n
    | `Done (`Signaled n) -> Signaled (Signal.of_caml_int n)
  in
  Option.iter input ~f:Stdin_feed.finish;
  exit
;;

module Output = struct
  type t =
    { exit : Exit.t
    ; stdout : string
    ; stderr : string
    }
  [@@deriving sexp_of]
end

let run_collect
      ~env
      ?cwd
      ?extra_env
      ?unset_env
      ?stdin
      ?timeout
      ?cancel
      ~prog
      ~args
      ()
  =
  let stdout = Buffer.create 256 in
  let stderr = Buffer.create 256 in
  let exit =
    run
      ~env
      ?cwd
      ?extra_env
      ?unset_env
      ?stdin
      ?timeout
      ?cancel
      ~on_stdout:(Buffer.add_string stdout)
      ~on_stderr:(Buffer.add_string stderr)
      ~prog
      ~args
      ()
  in
  { Output.exit
  ; stdout = Buffer.contents stdout
  ; stderr = Buffer.contents stderr
  }
;;
