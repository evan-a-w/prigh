module U = Unix
open! Core
open! Import

exception Low_space
exception Changed
exception Already_exists

external free_mib : string -> int = "prigh_backup_free"
external open_source : string -> U.file_descr = "prigh_backup_open"

let stat path =
  match U.lstat path with
  | exception U.Unix_error (ENOENT, _, _) -> None
  | s -> Some s
;;

let private_dir path =
  (try U.mkdir path 0o700 with
   | U.Unix_error (EEXIST, _, _) -> ());
  let s = U.lstat path in
  if
    not
      (Poly.equal s.st_kind U.S_DIR
       && s.st_uid = U.geteuid ()
       && s.st_perm land 0o077 = 0)
  then failwith "unsafe backup directory"
;;

let using fd f = Exn.protect ~f:(fun () -> f fd) ~finally:(fun () -> U.close fd)
let sync path = using (U.openfile path [ O_RDONLY; O_CLOEXEC ] 0) U.fsync

let save path data =
  let dir = Filename.dirname path in
  let tmp = Filename_unix.temp_file ~in_dir:dir ~perm:0o600 "state-" ".tmp" in
  try
    Out_channel.write_all tmp ~data;
    sync tmp;
    U.rename tmp path;
    sync dir
  with
  | exn ->
    (try U.unlink tmp with
     | _ -> ());
    raise exn
;;

let auth_siblings = [ "antigravity-client.json"; "openai-agent-host-id" ]

let settings =
  [ "config.json"
  ; "prefs.json"
  ; "custom_instructions.json"
  ; "memory.json"
  ; "about_you.json"
  ; "user_info.md"
  ; "account-usage.json"
  ; "discord-sessions.json"
  ; "mcp.json"
  ; "mcp-approvals.json"
  ; "mcp-servers.json"
  ; "AGENTS.md"
  ; "CLAUDE.md"
  ; "host-id"
  ; "tui-connection.sexp"
  ; "history"
  ]
;;

(* Only descend into Prigh-owned trees. Never enumerate the user's home,
   project directories or worktrees. *)
let inventory ~home ~auth =
  let files = ref String.Map.empty in
  let add src dst (s : U.stats) =
    if not (Poly.equal s.st_kind U.S_REG && s.st_nlink = 1)
    then failwith "unsafe backup source";
    files := Map.add_exn !files ~key:dst ~data:(src, s)
  in
  let file src dst = Option.iter (stat src) ~f:(add src dst) in
  let dir src f =
    match stat src with
    | None -> ()
    | Some { st_kind = S_DIR; _ } -> f ()
    | Some _ -> failwith "unsafe source directory"
  in
  let rec tree src dst =
    List.iter (Sys_unix.ls_dir src) ~f:(fun name ->
      let path = src ^/ name in
      let rel = dst ^/ name in
      match U.lstat path with
      | { st_kind = S_DIR; _ } -> tree path rel
      | s -> add path rel s)
  in
  let subtree src dst = dir src (fun () -> tree src dst) in
  let world base prefix =
    let src = base ^/ ".prigh" in
    let dst = prefix ^/ ".prigh" in
    dir src (fun () ->
      List.iter settings ~f:(fun name -> file (src ^/ name) (dst ^/ name));
      subtree (src ^/ "skills") (dst ^/ "skills");
      let sessions = src ^/ "sessions" in
      let target = dst ^/ "sessions" in
      dir sessions (fun () ->
        file (sessions ^/ ".automations-v1") (target ^/ ".automations-v1");
        subtree (sessions ^/ "exports") (target ^/ "exports");
        List.iter (Sys_unix.ls_dir sessions) ~f:(fun name ->
          if String.is_suffix name ~suffix:".jsonl"
          then (
            file (sessions ^/ name) (target ^/ name);
            let stem = String.chop_suffix_exn name ~suffix:".jsonl" in
            if not (String.is_empty stem || String.is_prefix stem ~prefix:".")
            then subtree (sessions ^/ stem) (target ^/ stem)))));
    let config = base ^/ ".config" in
    dir config (fun () ->
      dir (config ^/ "prigh") (fun () ->
        List.iter ("auth.json" :: auth_siblings) ~f:(fun name ->
          let rel = ".config/prigh" ^/ name in
          file (base ^/ rel) (prefix ^/ rel))))
  in
  world home "home";
  subtree (home ^/ ".prigh/artifacts") "home/.prigh/artifacts";
  file (home ^/ ".prigh/accounts.json") "home/.prigh/accounts.json";
  let namespaces = ".prigh/namespaces" in
  let root = home ^/ namespaces in
  dir root (fun () ->
    List.iter (Sys_unix.ls_dir root) ~f:(fun name ->
      if
        String.for_all name ~f:(fun c ->
          Char.is_alphanum c || Char.equal c '-' || Char.equal c '_')
      then
        dir (root ^/ name) (fun () ->
          world (root ^/ name) ("home" ^/ namespaces ^/ name))));
  if not (String.equal auth (home ^/ ".config/prigh/auth.json"))
  then (
    file auth "external/auth.json";
    List.iter auth_siblings ~f:(fun name ->
      file (Filename.dirname auth ^/ name) ("external" ^/ name)));
  !files
;;

let same (a : U.stats) (b : U.stats) =
  Poly.equal { a with st_atime = 0. } { b with st_atime = 0. }
;;

let check_space root bytes =
  if free_mib root < 513 + (bytes / 1048576) then raise Low_space
;;

let copy ~root ~buf (src, (s : U.stats)) dst =
  Core_unix.mkdir_p ~perm:0o700 (Filename.dirname dst);
  using (open_source src) (fun input ->
    if not (same s (U.fstat input)) then raise Changed;
    using
      (U.openfile
         dst
         [ O_CREAT; O_EXCL; O_WRONLY; O_CLOEXEC ]
         (0o600 lor (s.st_perm land 0o100)))
      (fun output ->
         let rec write pos len =
           if len > 0
           then (
             let n = U.write output buf pos len in
             if n = 0 then failwith "short write";
             write (pos + n) (len - n))
         in
         let rec loop left =
           if left > 0
           then (
             check_space root 0;
             let n = U.read input buf 0 (Int.min left (Bytes.length buf)) in
             if n = 0 then raise Changed;
             write 0 n;
             loop (left - n))
         in
         loop s.st_size;
         U.fsync output))
;;

let rec remove path =
  match stat path with
  | None -> ()
  | Some { st_kind = S_DIR; _ } ->
    List.iter (Sys_unix.ls_dir path) ~f:(fun name -> remove (path ^/ name));
    U.rmdir path
  | Some _ -> U.unlink path
;;

let rec sync_tree path =
  List.iter (Sys_unix.ls_dir path) ~f:(fun name ->
    let child = path ^/ name in
    if Poly.equal (U.lstat child).st_kind U.S_DIR then sync_tree child);
  sync path
;;

let snapshot ~home ~auth ~root ~stamp =
  let destination = root ^/ "daily-" ^ stamp in
  if Option.is_some (stat destination) then raise Already_exists;
  let stage = root ^/ ".pending" in
  remove stage;
  private_dir stage;
  Exn.protect
    ~finally:(fun () -> remove stage)
    ~f:(fun () ->
      private_dir (stage ^/ "home");
      let buf = Bytes.create 1048576 in
      let scan () = inventory ~home ~auth in
      let original = scan () in
      check_space
        root
        (Map.fold original ~init:0 ~f:(fun ~key:_ ~data:(_, s) n ->
           n + s.st_size + 4096));
      (* Recopy only changed files until a complete inventory is stable on
       both sides of a pass. Never publish an unstable pass. *)
      let rec pass retries previous current =
        if retries = 0 then raise Changed;
        Map.iteri previous ~f:(fun ~key ~data:_ ->
          if not (Map.mem current key) then U.unlink (stage ^/ key));
        Map.iteri current ~f:(fun ~key ~data:((_, s) as entry) ->
          let dst = stage ^/ key in
          match Map.find previous key with
          | Some (_, old) when same old s -> ()
          | old ->
            if Option.is_some old then U.unlink dst;
            copy ~root ~buf entry dst);
        let after = scan () in
        if not (Map.equal (fun (_, a) (_, b) -> same a b) current after)
        then pass (retries - 1) current after
      in
      pass 5 String.Map.empty original;
      save (stage ^/ "schedule") (In_channel.read_all (root ^/ "schedule"));
      sync_tree stage;
      U.rename stage destination;
      sync root;
      Sys_unix.ls_dir root
      |> List.filter ~f:(fun n ->
        String.is_prefix n ~prefix:"daily-"
        && String.length n = 16
        && String.for_all (String.drop_prefix n 6) ~f:Char.is_digit)
      |> List.sort ~compare:(Comparable.reverse String.compare)
      |> Fn.flip List.drop 7
      |> List.iter ~f:(fun n -> remove (root ^/ n)))
;;
