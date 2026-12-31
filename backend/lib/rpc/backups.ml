module U = Unix
open! Core
open! Import

module State = struct
  type t =
    { enabled : bool
    ; time : string
    ; due : int
    ; last : string
    }
  [@@deriving sexp]
end

type t =
  { home : string
  ; auth : string
  ; root : string
  ; now : unit -> float
  }

let create ~home ~auth ~now =
  { home; auth; root = home ^/ ".prigh-backups"; now }
;;

let timestamp secs =
  let d = U.gmtime (Float.of_int secs) in
  sprintf
    "%04d-%02d-%02d %02d:%02d UTC"
    (1900 + d.tm_year)
    (1 + d.tm_mon)
    d.tm_mday
    d.tm_hour
    d.tm_min
;;

let seconds time =
  match String.split time ~on:':' with
  | [ h; m ]
    when List.for_all [ h; m ] ~f:(fun s ->
           String.length s = 2 && String.for_all s ~f:Char.is_digit) ->
    let h, m = Int.of_string h, Int.of_string m in
    if h < 24 && m < 60 then Some ((h * 3600) + (m * 60)) else None
  | _ -> None
;;

let next time now =
  let today = now - (now % 86400) + Option.value_exn (seconds time) in
  if today > now then today else today + 86400
;;

let path t = t.root ^/ "schedule"
let save t s = Backup_files.save (path t) (Sexp.to_string (State.sexp_of_t s))

let read t =
  match U.lstat (path t) with
  | exception U.Unix_error (ENOENT, _, _) -> None
  | { st_kind = S_REG; st_nlink = 1; _ } ->
    let s = State.t_of_sexp (Sexp.load_sexp (path t)) in
    ignore (Option.value_exn (seconds s.time) : int);
    Some s
  | _ -> failwith "invalid backup state"
;;

exception Busy

let locked t f =
  Backup_files.private_dir t.root;
  let fd = Core_unix.openfile t.root ~mode:[ O_RDONLY; O_CLOEXEC ] in
  Exn.protect
    ~finally:(fun () -> Core_unix.close fd)
    ~f:(fun () ->
      if not (Core_unix.flock fd Core_unix.Flock_command.lock_exclusive)
      then raise Busy;
      let now = Float.to_int (t.now ()) in
      let state =
        Option.value_or_thunk (read t) ~default:(fun () ->
          let time = "03:00" in
          let s =
            { State.enabled = true
            ; time
            ; due = next time now
            ; last = "No backups yet"
            }
          in
          save t s;
          s)
      in
      f state now)
;;

let run t (s : State.t) now ~manual =
  let finish result =
    let finished = Float.to_int (t.now ()) in
    let due, message =
      match result with
      | Ok () -> next s.time finished, "Completed"
      | Error msg -> finished + 900, msg
    in
    let due = if manual then s.due else due in
    let s = { s with due; last = timestamp finished ^ " · " ^ message } in
    save t s;
    Result.map result ~f:(fun () -> s)
  in
  match
    Backup_files.snapshot
      ~home:t.home
      ~auth:t.auth
      ~root:t.root
      ~stamp:(sprintf "%010d" now)
  with
  | () -> finish (Ok ())
  | exception Backup_files.Already_exists ->
    Error "A backup already exists for this second. Try again shortly."
  | exception Backup_files.Low_space ->
    finish (Error "Low space. Free disk space.")
  | exception Backup_files.Changed ->
    finish
      (Error
         (if manual
          then "Files changed during backup. Try again."
          else "Files changed during backup. Retrying."))
  | exception _ ->
    finish (Error "Backup failed. Check permissions, links and disk space.")
;;

let tick t =
  locked t (fun s now ->
    if s.enabled && now >= s.due
    then ignore (run t s now ~manual:false : (State.t, string) Result.t))
;;

let start t ~sw ~env =
  Fiber.fork_daemon ~sw (fun () ->
    let rec loop warned =
      let failed =
        Eio_unix.run_in_systhread (fun () ->
          try
            tick t;
            false
          with
          | Busy -> false
          | _ -> true)
      in
      if failed && not warned
      then
        eprintf
          "prigh: cannot access backup schedule. Check storage and permissions.\n\
           %!";
      Eio.Time.sleep (Eio.Stdenv.clock env) 30.;
      loop failed
    in
    loop false)
;;

let status ?(busy = false) (s : State.t) =
  `Object
    [ ("enabled", if s.enabled then `True else `False)
    ; "time", `String s.time
    ; ( "next"
      , `String
          (if busy
           then "In progress. Refresh shortly."
           else if s.enabled
           then timestamp s.due
           else "Paused") )
    ; "last", `String s.last
    ]
;;

let dispatch t ~signed_in ~meth ~params =
  match (signed_in : User_access.Signed_in.t option) with
  | Some { superuser = true; via_host_token = false; _ } ->
    Some
      (try
         let t = Option.value_exn t in
         match meth with
         | "backup_status" ->
           (try Ok (locked t (fun s _ -> status s)) with
            | Busy -> Ok (status ~busy:true (Option.value_exn (read t))))
         | "backup_now" ->
           Eio_unix.run_in_systhread (fun () ->
             try
               locked t (fun s now ->
                 match run t s now ~manual:true with
                 | Ok s -> Ok (status s)
                 | Error message -> Or_error.error_string message)
             with
             | Busy ->
               Or_error.error_string "Backups busy. Refresh and try again.")
         | "set_backup_schedule" ->
           (match Json.member "enabled" params, Json.member "time" params with
            | Some ((`True | `False) as enabled), Some (`String time)
              when Option.is_some (seconds time) ->
              locked t (fun s now ->
                let enabled = Poly.equal enabled `True in
                let due =
                  if s.enabled && String.equal time s.time
                  then s.due
                  else next time now
                in
                let s = { s with enabled; time; due } in
                save t s;
                Ok (status s))
            | _ ->
              Or_error.error_string
                "Choose a daily time in HH:MM UTC and whether backups are \
                 enabled.")
         | _ -> Or_error.error_string "Unknown backup request"
       with
       | Eio.Cancel.Cancelled _ as exn -> raise exn
       | _ ->
         Or_error.error_string
           "Backups unavailable or busy. Check backend storage and retry.")
  | _ -> None
;;
