open! Core
open! Import

module Schedule = struct
  type t =
    { session : string
    ; id : string
    ; message : string
    ; minutes : int
    ; until : float option
    ; next : float option
    ; status : string
    }
  [@@deriving sexp]
end

open Schedule

type t =
  { file : string
  ; mutable entries : Schedule.t list
  ; mutable enabled : bool
  }

let create ~sessions_dir =
  { file = Filename.concat sessions_dir ".automations-v1"
  ; entries = []
  ; enabled = false
  }
;;

let enabled t = t.enabled
let stop t = t.enabled <- false
let belongs session a = String.equal session a.session
let current t session = List.filter t.entries ~f:(belongs session)
let interval minutes = Float.of_int minutes *. 60.
let fits until at = Option.for_all until ~f:(fun end_ -> Float.(at <= end_))

(* Synchronous on the RPC domain: never yield between checking a revision,
   replacing the file and publishing the new in-memory list. *)
let save t entries =
  let tmp =
    Filename_unix.temp_file
      ~perm:0o600
      ~in_dir:(Filename.dirname t.file)
      "schedule-"
      ".tmp"
  in
  try
    Out_channel.write_all
      tmp
      ~data:(Sexp.to_string ([%sexp_of: Schedule.t list] entries));
    Core_unix.rename ~src:tmp ~dst:t.file;
    t.entries <- entries
  with
  | exn ->
    (try Sys_unix.remove tmp with
     | _ -> ());
    raise exn
;;

let advance a ~now ~status =
  let at = now +. interval a.minutes in
  if fits a.until at
  then { a with next = Some at; status }
  else { a with next = None; status = "Finished · " ^ status }
;;

let start t ~sw ~now =
  Core_unix.mkdir_p (Filename.dirname t.file) ~perm:0o700;
  let fd =
    Core_unix.openfile
      (t.file ^ ".lock")
      ~mode:[ O_WRONLY; O_CREAT; O_CLOEXEC ]
      ~perm:0o600
  in
  Eio.Switch.on_release sw (fun () ->
    stop t;
    Core_unix.close fd);
  if not (Core_unix.flock fd Core_unix.Flock_command.lock_exclusive)
  then failwith "another backend owns the automation schedule";
  if Sys_unix.file_exists_exn t.file
  then (
    let entries =
      [%of_sexp: Schedule.t list] (Sexp.of_string (In_channel.read_all t.file))
    in
    let missed a = Option.exists a.next ~f:(fun at -> Float.(at <= now)) in
    if List.exists entries ~f:missed
    then
      save
        t
        (List.map entries ~f:(fun a ->
           if missed a
           then advance a ~now ~status:"Skipped while offline"
           else a))
    else t.entries <- entries);
  t.enabled <- true
;;

let forget t session =
  if t.enabled && List.exists t.entries ~f:(belongs session)
  then save t (List.filter t.entries ~f:(fun a -> not (belongs session a)))
;;

let json t session : Json.t =
  let time at =
    Option.value_map at ~default:`Null ~f:(fun n -> Json_number.of_float n)
  in
  `Array
    (List.map (current t session) ~f:(fun a ->
       `Object
         [ "id", `String a.id
         ; "message", `String a.message
         ; "minutes", `Number (Int.to_string a.minutes)
         ; "until", time a.until
         ; "next", time a.next
         ; "status", `String a.status
         ]))
;;

let change t ~session ~now params =
  let open Or_error.Let_syntax in
  let field key = Json.member key params in
  let text key =
    match field key with
    | Some (`String s) -> Some s
    | _ -> None
  in
  let number key ~parse =
    match field key with
    | Some (`Number s) -> parse s
    | _ -> None
  in
  let error = Or_error.error_string in
  let entries = current t session in
  let create () =
    let message = Option.value (text "message") ~default:"" in
    let minutes =
      Option.value (number "minutes" ~parse:Int.of_string_opt) ~default:0
    in
    let%bind until =
      match text "end" with
      | Some "duration" ->
        (match number "hours" ~parse:Int.of_string_opt with
         | Some h when h >= 1 && h <= 8760 ->
           Ok (Some (now +. (Float.of_int h *. 3600.)))
         | _ -> error "Choose a duration from 1 to 8760 hours.")
      | Some "until" ->
        (match number "until" ~parse:Float.of_string_opt with
         | Some at when Float.is_finite at && Float.(at < 253402300800.) ->
           Ok (Some at)
         | _ -> error "Choose a valid end date and time.")
      | Some "forever" -> Ok None
      | _ -> error "Choose when to stop."
    in
    let at = now +. interval minutes in
    if List.length entries >= 8 || List.length t.entries >= 128
    then error "Delete an automation before adding another."
    else if
      String.is_empty (String.strip message) || String.length message > 2048
    then error "Enter a message of up to 2048 bytes."
    else if minutes < 1 || minutes > 525600
    then error "Choose an interval from one minute to one year."
    else if not (fits until at)
    then error "Choose an end time that allows at least one run."
    else (
      let id =
        String.concat
          (List.init 16 ~f:(fun _ -> sprintf "%02x" (Random.int 256)))
      in
      Ok
        ({ session
         ; id
         ; minutes
         ; message
         ; until
         ; next = Some at
         ; status = "Scheduled"
         }
         :: t.entries))
  in
  let%bind updated =
    if not t.enabled
    then error "Automations unavailable. Check the backend log."
    else if not (Option.equal String.equal (text "session") (Some session))
    then error "Session changed. Reopen Automations."
    else (
      match text "action" with
      | Some "create"
        when match field "confirmed" with
             | Some `True -> true
             | _ -> false -> create ()
      | Some "create" -> error "Confirm recurring usage before scheduling."
      | action ->
        (match
           List.find entries ~f:(fun a ->
             Option.equal String.equal (text "id") (Some a.id))
         with
         | None -> error "Automation not found. Reopen Automations."
         | Some a ->
           let%map replacement =
             match action with
             | Some "delete" -> Ok None
             | Some "pause" when Option.is_some a.next ->
               Ok (Some { a with next = None; status = "Paused" })
             | Some "resume"
               when Option.is_none a.next
                    && fits a.until (now +. interval a.minutes) ->
               Ok (Some (advance a ~now ~status:"Scheduled"))
             | _ -> error "Check the schedule and end time before trying again."
           in
           List.filter_map t.entries ~f:(fun b ->
             if phys_equal a b then replacement else Some b)))
  in
  Or_error.try_with (fun () -> save t updated)
;;

let tick t ~now ~prepare ~changed =
  List.iter t.entries ~f:(fun a ->
    let current () = t.enabled && List.mem t.entries a ~equal:phys_equal in
    match a.next with
    | Some at when current () && Float.(at <= now ()) ->
      (* Waking an evicted session may yield to pause/delete or another prompt. *)
      let send =
        if Float.(now () -. at > 30.) then None else Some (prepare a.session)
      in
      if current ()
      then (
        let now = now () in
        let send = if Float.(now -. at > 30.) then None else send in
        let replace old next =
          save
            t
            (List.map t.entries ~f:(fun b ->
               if phys_equal b old then next else b))
        in
        (* Claim on disk before submitting: a crash can lose a run, never replay one. *)
        let base = if Option.is_some send then at else now in
        let claimed =
          advance
            a
            ~now:base
            ~status:
              (if Option.is_some send then "Last due" else "Skipped late run")
        in
        replace a claimed;
        Option.iter send ~f:(fun send ->
          let status = send a.message in
          if List.mem t.entries claimed ~equal:phys_equal
          then replace claimed (advance a ~now:base ~status));
        changed a.session)
    | _ -> ())
;;
