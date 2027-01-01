module U = Unix
open! Core

module Summary = struct
  type t =
    { sessions : int
    ; settings : int
    ; confirmation : string
    }
end

let exclusions =
  [ "Sign-ins, tokens, host identities, usage ledgers and Discord links"
  ; "Provider, forge, adapter and unrecognised config fields"
  ; "MCP, skills, project files, global instructions and worktrees"
  ; "Artifacts (download and unshare before merging)"
  ; "Legacy user_info.md, local TUI history, session exports and caches"
  ; "Automations and pending runs (stop these before merging)"
  ]
;;

exception Refused of string

let refuse message = raise (Refused message)

let protect f =
  match f () with
  | result -> Ok result
  | exception Refused message -> Or_error.error_string message
  | exception _ ->
    Or_error.error_string
      "Account merge failed. Check file ownership, formats and available \
       space, then retry offline."
;;

let stat path =
  match U.lstat path with
  | exception U.Unix_error (ENOENT, _, _) -> None
  | s -> Some s
;;

let unsafe () =
  refuse
    "Unsafe account path. Check ownership and remove links or special files."
;;

let check_file (s : U.stats) =
  if
    not
      (Poly.equal s.st_kind U.S_REG && s.st_nlink = 1 && s.st_uid = U.geteuid ())
  then unsafe ()
;;

let dir path =
  match stat path with
  | None -> false
  | Some s ->
    if
      not
        (Poly.equal s.st_kind U.S_DIR
         && s.st_uid = U.geteuid ()
         && s.st_perm land 0o022 = 0)
    then unsafe ();
    true
;;

let file path =
  match stat path with
  | None -> false
  | Some s ->
    check_file s;
    true
;;

let sync path =
  let fd = U.openfile path [ O_RDONLY; O_CLOEXEC ] 0 in
  Exn.protect ~f:(fun () -> U.fsync fd) ~finally:(fun () -> U.close fd)
;;

let mkdir path =
  if not (dir path)
  then (
    U.mkdir path 0o700;
    sync (Filename.dirname path))
;;

let rename src dst =
  U.rename src dst;
  sync (Filename.dirname dst);
  sync (Filename.dirname src)
;;

let validate source target =
  let valid name =
    (not (String.is_empty name))
    && String.for_all name ~f:(fun c ->
      Char.is_alphanum c || Char.equal c '_' || Char.equal c '-')
  in
  if (not (valid source && valid target)) || String.Caseless.equal source target
  then refuse "Choose two different valid account names."
;;

(* Never walk the default home: it also contains every other namespace. *)
let account ~home ~create name =
  let step parent name =
    let path = parent ^/ name in
    if create then mkdir path else ignore (dir path : bool);
    path
  in
  let base = step home ".prigh" in
  let path =
    if String.equal name "default"
    then base
    else step (step (step base "namespaces") name) ".prigh"
  in
  ignore (step path "sessions" : string);
  path
;;

let root home = home ^/ ".prigh/account-merges"
let digest s = Digestif.SHA256.(to_hex (digest_string s))
let sorted path = Sys_unix.ls_dir path |> List.sort ~compare:String.compare

module Change = struct
  type t =
    | Move of string
    | Retire of bool * string
    | Setting of string * string option * string * bool
end

let contents buf path =
  let module Hash = Digestif.SHA256 in
  In_channel.with_file path ~f:(fun input ->
    let rec loop state =
      match In_channel.input input ~buf ~pos:0 ~len:(Bytes.length buf) with
      | 0 -> Hash.to_hex (Hash.get state)
      | len -> loop (Hash.feed_bytes state ~off:0 ~len buf)
    in
    loop Hash.empty)
;;

let plan ~home ~source ~target =
  validate source target;
  let src = account ~home ~create:false source in
  let dst = account ~home ~create:false target in
  (* Removing a modern profile can resurrect an old one. Creating it
     on the target can suppress an outstanding first-read migration. *)
  if
    file (src ^/ "user_info.md")
    || ((not (file (dst ^/ "about_you.json"))) && file (dst ^/ "user_info.md"))
  then
    refuse
      "Migrate or move aside legacy user_info.md in both accounts before \
       merging.";
  let stamps = ref [] in
  let buf = Bytes.create 65536 in
  (* Rename changes ctime, including on rollback. The original inode,
     mtime and contents survive recovery. Never read a link or device. *)
  let stamp path data =
    let s = U.lstat path in
    stamps := (path, s.st_dev, s.st_ino, s.st_mtime, data) :: !stamps
  in
  let rec inspect path =
    let s = U.lstat path in
    match s.st_kind with
    | S_DIR ->
      ignore (dir path : bool);
      stamp path None;
      List.iter (sorted path) ~f:(fun name -> inspect (path ^/ name))
    | _ ->
      check_file s;
      stamp path (Some (contents buf path))
  in
  let sessions base = base ^/ "sessions" in
  let ids = String.Table.create () in
  let parents = ref [] in
  let scan base ~incoming =
    let dir_path = sessions base in
    let names = if dir dir_path then sorted dir_path else [] in
    let schedules = dir_path ^/ ".automations-v1" in
    if
      file schedules
      && not (Sexp.equal (Sexp.load_sexp schedules) (Sexp.List []))
    then
      refuse "Remove scheduled automations from both accounts before merging.";
    List.filter names ~f:(fun name ->
      if
        (not (String.is_suffix name ~suffix:".jsonl"))
        || Trace_file.is_trace_file name
      then false
      else (
        let path = dir_path ^/ name in
        if not (file path) then unsafe ();
        if not incoming then inspect path;
        let session = Or_error.ok_exn (Session.load path) in
        if not (List.is_empty (Session.skipped session))
        then refuse "Repair unreadable session entries before merging.";
        let id = Session.id session in
        if Hashtbl.mem ids id
        then refuse "Duplicate session ID. Resolve the conflict before merging.";
        Hashtbl.set ids ~key:id ~data:incoming;
        Option.iter (Session.parent session) ~f:(fun parent ->
          parents := (parent, incoming) :: !parents);
        if
          Session_tree.Status.active (Session.work session).status
          || Option.is_some (Session.resume_at session)
        then
          refuse
            "Stop active sessions and cancel pending resumes before merging.";
        true))
  in
  let _ = scan dst ~incoming:false in
  let names = scan src ~incoming:true in
  List.iter !parents ~f:(fun (parent, incoming) ->
    if
      Option.exists (Hashtbl.find ids parent) ~f:(fun other ->
        not (Bool.equal incoming other))
    then
      refuse "Session parent ID conflict. Resolve the conflict before merging.");
  let moves =
    List.concat_map names ~f:(fun name ->
      let stem = String.chop_suffix_exn name ~suffix:".jsonl" in
      if
        String.is_empty stem
        || List.mem
             [ "."; ".."; ".cache"; ".automations-v1" ]
             stem
             ~equal:String.equal
        || String.is_suffix stem ~suffix:".jsonl"
        || String.equal stem "exports"
      then refuse "Rename a reserved session filename before merging.";
      let paths = name :: stem :: Trace_file.paths ~session_path:name in
      List.filter_map paths ~f:(fun part ->
        let rel = "sessions" ^/ part in
        if Option.is_some (stat (dst ^/ rel))
        then
          refuse "Session path collision. Resolve the conflict before merging.";
        let path = src ^/ rel in
        match stat path with
        | None -> None
        | Some s ->
          if String.equal part stem
          then (if not (dir path) then unsafe ())
          else check_file s;
          inspect path;
          Some (Change.Move rel)))
  in
  let cache =
    let rel = "sessions/.cache" in
    List.filter_map
      [ true, src; false, dst ]
      ~f:(fun (source_side, base) ->
        Option.some_if
          ((not (List.is_empty names)) && dir (base ^/ rel))
          (Change.Retire (source_side, rel)))
  in
  let settings =
    List.filter_map Account_merge_settings.files ~f:(fun name ->
      let read path =
        let data = In_channel.read_all path in
        stamp path (Some (digest data));
        data
      in
      if not (file (src ^/ name))
      then None
      else (
        let source = read (src ^/ name) in
        let target =
          if file (dst ^/ name) then Some (read (dst ^/ name)) else None
        in
        let remaining, data =
          try Account_merge_settings.merge name ~source ~target with
          | _ ->
            refuse
              (sprintf
                 "Check %s in both accounts for invalid or oversized settings."
                 name)
        in
        Some (Change.Setting (name, remaining, data, Option.is_some target))))
  in
  if List.is_empty names && List.is_empty settings
  then refuse "No sessions or settings to merge. Check the source account.";
  let confirmation =
    digest
      (Stdlib.Marshal.to_string
         ("merge-v1", source, target, !stamps)
         [ No_sharing ])
  in
  ( { Summary.sessions = List.length names
    ; settings = List.length settings
    ; confirmation
    }
  , moves @ cache @ settings )
;;

let preview ~home ~source ~target =
  protect (fun () -> fst (plan ~home ~source ~target))
;;

module Journal = struct
  module Entry = struct
    type t =
      { source_side : bool
      ; rel : string
      ; original : bool
      ; replacement : bool
      }
    [@@deriving sexp]
  end

  type t =
    { source : string
    ; target : string
    ; entries : Entry.t list
    }
  [@@deriving sexp]
end

let rec copy buf src dst =
  let s = U.lstat src in
  (match s.st_kind with
   | S_DIR ->
     mkdir dst;
     List.iter (sorted src) ~f:(fun name ->
       copy buf (src ^/ name) (dst ^/ name))
   | _ ->
     check_file s;
     In_channel.with_file src ~f:(fun input ->
       Out_channel.with_file dst ~perm:0o600 ~f:(fun output ->
         let rec loop () =
           match In_channel.input input ~buf ~pos:0 ~len:(Bytes.length buf) with
           | 0 -> ()
           | len ->
             Out_channel.output output ~buf ~pos:0 ~len;
             loop ()
         in
         loop ())));
  U.utimes dst s.st_atime s.st_mtime;
  sync dst
;;

let location base (entry : Journal.Entry.t) =
  base ^/ (if entry.source_side then "source" else "target") ^/ entry.rel
;;

let stage ~src ~source ~target path changes =
  let buf = Bytes.create 65536 in
  let add source_side rel original write =
    let entry =
      { Journal.Entry.source_side
      ; rel
      ; original
      ; replacement = Option.is_some write
      }
    in
    List.iter [ "before"; "after" ] ~f:(fun name ->
      let base = path ^/ name in
      mkdir base;
      mkdir (base ^/ if source_side then "source" else "target");
      mkdir (Filename.dirname (location base entry)));
    Option.iter write ~f:(fun f -> f (location (path ^/ "after") entry));
    entry
  in
  let save data path = Backup_files.save path data in
  let entries =
    List.concat_map changes ~f:(function
      | Change.Move rel ->
        [ add true rel true None
        ; add false rel false (Some (copy buf (src ^/ rel)))
        ]
      | Retire (source_side, rel) -> [ add source_side rel true None ]
      | Setting (rel, remaining, data, exists) ->
        [ add true rel true (Option.map remaining ~f:save)
        ; add false rel exists (Some (save data))
        ])
  in
  let journal = { Journal.source; target; entries } in
  Backup_files.save
    (path ^/ "journal")
    (Sexp.to_string (Journal.sexp_of_t journal));
  journal
;;

(* A rename into [before] is its own undo record. Newly created files
   have no original, so their absence from [after] is the undo record.
   Repeating any prefix of rollback is safe, including after power loss. *)
let transfer ~home ~undo path (journal : Journal.t) =
  validate journal.source journal.target;
  let src = account ~home ~create:false journal.source in
  let dst = account ~home ~create:false journal.target in
  let entries = if undo then List.rev journal.entries else journal.entries in
  List.iter entries ~f:(fun entry ->
    let before = location (path ^/ "before") entry in
    let after = location (path ^/ "after") entry in
    (match String.split entry.rel ~on:'/' with
     | [ name ]
       when List.mem Account_merge_settings.files name ~equal:String.equal -> ()
     | [ "sessions"; name ]
       when not (List.mem [ ""; "."; ".." ] name ~equal:String.equal) -> ()
     | _ -> unsafe ());
    let live = (if entry.source_side then src else dst) ^/ entry.rel in
    if undo
    then (
      if entry.original
      then (
        if Option.is_some (stat before)
        then rename before live
        else if Option.is_none (stat live)
        then unsafe ())
      else if Option.is_none (stat after)
      then rename live after)
    else (
      if entry.original then rename live before;
      if entry.replacement
      then (
        if Option.is_some (stat live) then unsafe ();
        rename after live)))
;;

let rollback ~home =
  let base = root home in
  if dir (home ^/ ".prigh") && dir base
  then (
    Backup_files.private_dir base;
    let path = base ^/ "pending" in
    if dir path
    then (
      Backup_files.private_dir path;
      let file_path = path ^/ "journal" in
      if not (file file_path) then unsafe ();
      let journal = Journal.t_of_sexp (Sexp.load_sexp file_path) in
      transfer ~home ~undo:true path journal;
      rename path (base ^/ "rolled-back-" ^ Pkce.random_hex 12)))
;;

let recover ~home =
  match rollback ~home with
  | () -> Ok ()
  | exception _ ->
    Or_error.error_string
      "Account merge recovery failed. Keep the server offline and inspect \
       .prigh/account-merges/pending."
;;

(* Only our unpublished copy can be discarded. Once renamed to pending
   it may hold the only surviving originals and must go through rollback. *)
let rec discard_stage path =
  match stat path with
  | None -> ()
  | Some { st_kind = S_DIR; _ } ->
    List.iter (sorted path) ~f:(fun child -> discard_stage (path ^/ child));
    U.rmdir path
  | Some _ -> U.unlink path
;;

let apply ~home ~source ~target ~confirmation =
  protect (fun () ->
    validate source target;
    rollback ~home;
    let base = root home in
    let receipt =
      base ^/ digest (String.concat ~sep:":" [ source; target; confirmation ])
    in
    if dir receipt
    then (
      Backup_files.private_dir receipt;
      if not (file (receipt ^/ "journal")) then unsafe ();
      receipt)
    else (
      let check () =
        let summary, changes = plan ~home ~source ~target in
        if not (String.equal summary.confirmation confirmation)
        then
          refuse "Account data changed. Preview the merge again and reconfirm.";
        changes
      in
      let changes = check () in
      let src = account ~home ~create:false source in
      let _ = account ~home ~create:true target in
      mkdir base;
      Backup_files.private_dir base;
      let path = base ^/ "stage-" ^ Pkce.random_hex 12 in
      let pending = base ^/ "pending" in
      U.mkdir path 0o700;
      try
        let journal = stage ~src ~source ~target path changes in
        let _ = check () in
        rename path pending;
        transfer ~home ~undo:false pending journal;
        rename pending receipt;
        receipt
      with
      | exn ->
        (try discard_stage path with
         | _ -> ());
        (match recover ~home with
         | Ok () -> raise exn
         | Error error -> refuse (Error.to_string_hum error))))
;;
