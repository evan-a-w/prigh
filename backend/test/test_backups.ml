open! Core
open! Prigh
open Tool_test_helpers
module Json = Jsonaf

let%expect_test "only superusers can inspect or change the shared UTC schedule" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let open Test_nix_store in
  let backups =
    Backups.create ~home:t.dir ~auth:(t.dir ^/ "auth") ~now:(fun () -> 0.)
  in
  let server = make_server t ~sw ~backups () in
  let set send =
    send ~params:{|{"enabled":false,"time":"12:15"}|} "set_backup_schedule"
  in
  let regular = rpc server ~signed_in:(signed_in "a") () in
  regular "backup_status";
  regular "backup_now";
  set (fun ~params -> regular ~params);
  rpc server () "backup_status";
  let admin = rpc server ~signed_in:(signed_in "s") () in
  admin "backup_status";
  admin ~params:{|{"enabled":true,"time":"24:00"}|} "set_backup_schedule";
  set (fun ~params -> admin ~params);
  rpc server ~signed_in:(signed_in ~as_user:"a" "r") () "backup_status";
  [%expect
    {|
    {"type":"response","id":1,"ok":false,"error":"unknown method \"backup_status\""}
    {"type":"response","id":1,"ok":false,"error":"unknown method \"backup_now\""}
    {"type":"response","id":1,"ok":false,"error":"unknown method \"set_backup_schedule\""}
    {"type":"response","id":1,"ok":false,"error":"unknown method \"backup_status\""}
    {"type":"response","id":1,"ok":true,"result":{"enabled":true,"time":"03:00","next":"1970-01-01 03:00 UTC","last":"No backups yet"}}
    {"type":"response","id":1,"ok":false,"error":"Choose a daily time in HH:MM UTC and whether backups are enabled."}
    {"type":"response","id":1,"ok":true,"result":{"enabled":false,"time":"12:15","next":"Paused","last":"No backups yet"}}
    {"type":"response","id":1,"ok":true,"result":{"enabled":false,"time":"12:15","next":"Paused","last":"No backups yet"}}
    |}]
;;

let%expect_test "manual copies share the lock and leave the daily run alone" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let open Test_nix_store in
  let home = t.dir ^/ "home" in
  let auth = home ^/ "auth" in
  let root = home ^/ ".prigh-backups" in
  Core_unix.mkdir_p home;
  Out_channel.write_all auth ~data:"original";
  let now = ref 0. in
  let backups = Backups.create ~home ~auth ~now:(fun () -> !now) in
  let server = make_server t ~sw ~backups () in
  let admin = rpc server ~signed_in:(signed_in "s") () in
  let schedule enabled =
    admin
      ~params:(sprintf {|{"enabled":%b,"time":"01:00"}|} enabled)
      "set_backup_schedule"
  in
  schedule false;
  let fd = Core_unix.openfile root ~mode:[ O_RDONLY; O_CLOEXEC ] in
  Exn.protect
    ~finally:(fun () -> Core_unix.close fd)
    ~f:(fun () ->
      assert (Core_unix.flock fd Core_unix.Flock_command.lock_exclusive);
      admin "backup_now");
  admin "backup_now";
  Out_channel.write_all auth ~data:"updated";
  admin "backup_now";
  print_endline
    (In_channel.read_all (root ^/ "daily-0000000000/external/auth.json"));
  schedule true;
  now := 3600.;
  Core_unix.unlink auth;
  Core_unix.symlink ~target:"missing" ~link_name:auth;
  admin "backup_now";
  admin "backup_status";
  Core_unix.unlink auth;
  admin "backup_now";
  Backups.tick backups;
  now := 3601.;
  Backups.tick backups;
  admin "backup_status";
  [%expect
    {|
    {"type":"response","id":1,"ok":true,"result":{"enabled":false,"time":"01:00","next":"Paused","last":"No backups yet"}}
    {"type":"response","id":1,"ok":false,"error":"Backups busy. Refresh and try again."}
    {"type":"response","id":1,"ok":true,"result":{"enabled":false,"time":"01:00","next":"Paused","last":"1970-01-01 00:00 UTC · Completed"}}
    {"type":"response","id":1,"ok":false,"error":"A backup already exists for this second. Try again shortly."}
    original
    {"type":"response","id":1,"ok":true,"result":{"enabled":true,"time":"01:00","next":"1970-01-01 01:00 UTC","last":"1970-01-01 00:00 UTC · Completed"}}
    {"type":"response","id":1,"ok":false,"error":"Backup failed. Check permissions, links and disk space."}
    {"type":"response","id":1,"ok":true,"result":{"enabled":true,"time":"01:00","next":"1970-01-01 01:00 UTC","last":"1970-01-01 01:00 UTC · Backup failed. Check permissions, links and disk space."}}
    {"type":"response","id":1,"ok":true,"result":{"enabled":true,"time":"01:00","next":"1970-01-01 01:00 UTC","last":"1970-01-01 01:00 UTC · Completed"}}
    {"type":"response","id":1,"ok":true,"result":{"enabled":true,"time":"01:00","next":"1970-01-02 01:00 UTC","last":"1970-01-01 01:00 UTC · Completed"}}
    |}]
;;

let%expect_test "catch up once, restore worlds, fail closed, retry, rotate" =
  with_sandbox
  @@ fun t ->
  let home = t.dir ^/ "home" in
  let auth = home ^/ ".config/prigh/auth.json" in
  let now = ref 0. in
  let restart () = Backups.create ~home ~auth ~now:(fun () -> !now) in
  let put rel data =
    let path = home ^/ rel in
    Core_unix.mkdir_p (Filename.dirname path);
    Out_channel.write_all path ~data
  in
  let files =
    [ ".prigh/accounts.json"
    ; ".prigh/namespaces/alice/.prigh/memory.json"
    ; ".prigh/namespaces/old/.config/prigh/auth.json"
    ]
  in
  List.iter files ~f:(fun rel -> put rel rel);
  put ".prigh/worktrees/project/file" "private";
  put ".prigh/sessions/.temporary/ledger" "private";
  let session =
    Session.create ~dir:(Session.default_dir ~home) ~cwd:"/project" ()
  in
  ignore
    (Session.append_message session (Message.user "restore me")
     : Session.Entry.t);
  Or_error.ok_exn
    (Auth_store.set (Auth_store.create ~path:auth) Deepseek (Api_key "fixture"));
  let automations base f =
    Eio.Switch.run (fun sw ->
      let schedules =
        Automations.create ~sessions_dir:(Session.default_dir ~home:base)
      in
      Automations.start schedules ~sw ~now:0.;
      f schedules)
  in
  automations home (fun schedules ->
    Automations.change
      schedules
      ~session:(Session.id session)
      ~now:0.
      (`Object
          [ "session", `String (Session.id session)
          ; "action", `String "create"
          ; "confirmed", `True
          ; "message", `String "check"
          ; "minutes", `Number "5"
          ; "end", `String "forever"
          ])
    |> Or_error.ok_exn);
  let service = restart () in
  let root = home ^/ ".prigh-backups" in
  let list () =
    Sys_unix.ls_dir root
    |> List.filter ~f:(String.is_prefix ~prefix:"daily-")
    |> List.sort ~compare:String.compare
    |> String.concat ~sep:" "
    |> print_endline
  in
  Backups.tick service;
  now := 100000.;
  let fd = Core_unix.openfile root ~mode:[ O_RDONLY; O_CLOEXEC ] in
  Exn.protect
    ~finally:(fun () -> Core_unix.close fd)
    ~f:(fun () ->
      assert (Core_unix.flock fd Core_unix.Flock_command.lock_exclusive);
      assert (
        Result.is_error (Or_error.try_with (fun () -> Backups.tick service)));
      assert (not (Sys_unix.file_exists_exn (root ^/ ".pending"))));
  Core_unix.mkdir_p (root ^/ ".pending");
  Out_channel.write_all (root ^/ ".pending/stale") ~data:"interrupted";
  Backups.tick (restart ());
  assert (not (Sys_unix.file_exists_exn (root ^/ "daily-0000100000/stale")));
  Backups.tick service;
  list ();
  let restored = t.dir ^/ "restored" in
  let rec restore src dst =
    match (Core_unix.lstat src).st_kind with
    | S_DIR ->
      Core_unix.mkdir_p dst ~perm:0o700;
      List.iter (Sys_unix.ls_dir src) ~f:(fun name ->
        restore (src ^/ name) (dst ^/ name))
    | S_REG ->
      assert ((Core_unix.stat src).st_perm = 0o600);
      Out_channel.write_all dst ~data:(In_channel.read_all src);
      Core_unix.chmod dst ~perm:0o600
    | _ -> assert false
  in
  restore (root ^/ "daily-0000100000/home") restored;
  List.iter files ~f:(fun rel ->
    let path = restored ^/ rel in
    assert (String.equal (In_channel.read_all path) rel);
    assert ((Core_unix.stat path).st_perm = 0o600));
  List.iter
    [ ".prigh/worktrees"; ".prigh/sessions/.temporary"; ".prigh-backups" ]
    ~f:(fun rel -> assert (not (Sys_unix.file_exists_exn (restored ^/ rel))));
  let restored_auth = restored ^/ ".config/prigh/auth.json" in
  assert ((Core_unix.stat restored_auth).st_perm = 0o600);
  assert (
    match Auth_store.read (Auth_store.create ~path:restored_auth) Deepseek with
    | Ok (Some (Api_key "fixture")) -> true
    | _ -> false);
  let session =
    Session.load
      (Session.default_dir ~home:restored
       ^/ Filename.basename (Session.path session))
    |> Or_error.ok_exn
  in
  automations restored (fun schedules ->
    assert (
      match Automations.json schedules (Session.id session) with
      | `Array [ entry ] ->
        Poly.equal (Json.member "message" entry) (Some (`String "check"))
      | _ -> false));
  List.iter (Session.messages session) ~f:(function
    | User u -> print_endline u.text
    | _ -> assert false);
  let link_name = home ^/ ".prigh/config.json" in
  Core_unix.symlink ~target:auth ~link_name;
  now := 200000.;
  Backups.tick service;
  list ();
  Core_unix.unlink link_name;
  now := 200900.;
  Backups.tick service;
  list ();
  for day = 3 to 9 do
    now := Float.of_int ((day * 86400) + 10800);
    Backups.tick service
  done;
  list ();
  [%expect
    {|
    daily-0000100000
    restore me
    daily-0000100000
    daily-0000100000 daily-0000200900
    daily-0000270000 daily-0000356400 daily-0000442800 daily-0000529200 daily-0000615600 daily-0000702000 daily-0000788400
    |}]
;;
