module U = Unix
open! Core
open! Prigh
open Tool_test_helpers

let old = ".prigh/namespaces/old/.prigh"
let dest = ".prigh"

let preview t =
  Account_merge.preview ~home:t.dir ~source:"old" ~target:"default"
;;

let apply t confirmation =
  Account_merge.apply ~home:t.dir ~source:"old" ~target:"default" ~confirmation
;;

let error = function
  | Ok _ -> print_endline "unexpected success"
  | Error e -> print_endline (Error.to_string_hum e)
;;

let session t =
  let dir = t.dir ^/ old ^/ "sessions" in
  Core_unix.mkdir_p dir;
  let s = Session.create ~dir ~cwd:"/test" () in
  ignore (Session.append_message s (Message.user "hello") : Session.Entry.t);
  Session.set_work s { Session_tree.idle with hidden = Some true };
  s
;;

let%expect_test
    "preview, hidden sessions, settings, private backup, replay and \
     interrupted commit"
  =
  with_sandbox
  @@ fun t ->
  let s = session t in
  let src = Session.path s in
  let rel = "sessions" ^/ Filename.basename src in
  let dst = t.dir ^/ dest ^/ rel in
  let side = String.chop_suffix_exn rel ~suffix:".jsonl" ^/ "data" in
  let original = In_channel.read_all src in
  let existing = Session.create ~dir:(Filename.dirname dst) ~cwd:"/other" () in
  ignore
    (Session.append_message existing (Message.user "private target history")
     : Session.Entry.t);
  let previous = In_channel.read_all (Session.path existing) in
  let target_unchanged () =
    assert (String.equal previous (In_channel.read_all (Session.path existing)))
  in
  write t (old ^/ "sessions/.cache/summaries-v1") "old private cache";
  write t (dest ^/ "sessions/.cache/summaries-v1") "target private cache";
  write t (old ^/ side) "sidecar";
  write
    t
    (old ^/ "config.json")
    {|{"archive_after_days":7,"default_model":"old","providers":{}}|};
  write
    t
    (dest ^/ "config.json")
    {|{"archive_after_days":2,"default_model":"new","private":42}|};
  write
    t
    (old ^/ "prefs.json")
    {|{"web.theme":"original","web.notify":false,"history":["old"]}|};
  write
    t
    (dest ^/ "prefs.json")
    {|{"web.theme":"dark","web.notify":true,"history":["new"]}|};
  write t (old ^/ "memory.json") {|{"notes":[{"id":"m1","text":"old"}]}|};
  write t (dest ^/ "memory.json") {|{"notes":[{"id":"m1","text":"new"}]}|};
  write t ".prigh/namespaces/other/.prigh/prefs.json" "untouched";
  let summary = Or_error.ok_exn (preview t) in
  let exists = Sys_unix.file_exists_exn in
  printf
    "%d sessions, %d settings, no writes %b\n"
    summary.sessions
    summary.settings
    (exists src && not (exists dst || exists (t.dir ^/ dest ^/ "account-merges"))
    );
  let receipt = Or_error.ok_exn (apply t summary.confirmation) in
  printf
    "moved %b, backup %b, replay %b\n"
    ((not (exists src)) && String.equal original (In_channel.read_all dst))
    (String.equal
       original
       (In_channel.read_all (receipt ^/ "before/source" ^/ rel)))
    (String.equal receipt (Or_error.ok_exn (apply t summary.confirmation)));
  target_unchanged ();
  assert (not (exists (t.dir ^/ old ^/ "prefs.json")));
  assert (not (exists (Filename.dirname dst ^/ ".cache")));
  assert (not (exists (Filename.dirname src ^/ ".cache")));
  assert (Int.equal (U.stat receipt).st_perm 0o700);
  print_endline (read t (dest ^/ side));
  List.iter
    [ old ^/ "config.json"
    ; dest ^/ "config.json"
    ; dest ^/ "prefs.json"
    ; dest ^/ "memory.json"
    ]
    ~f:(fun p -> print_endline (Jsonaf.to_string (Jsonaf.of_string (read t p))));
  print_endline (read t ".prigh/namespaces/other/.prigh/prefs.json");
  (* Lose power with the last target setting backed up but not yet
     installed. Restart must restore the old preview and permit replay. *)
  let pending = Filename.dirname receipt ^/ "pending" in
  U.rename receipt pending;
  U.rename
    (t.dir ^/ dest ^/ "memory.json")
    (pending ^/ "after/target/memory.json");
  Or_error.ok_exn (Account_merge.recover ~home:t.dir);
  Or_error.ok_exn (Account_merge.recover ~home:t.dir);
  target_unchanged ();
  assert (
    String.equal
      "target private cache"
      (read t (dest ^/ "sessions/.cache/summaries-v1")));
  printf "restored %b\n" (exists src && not (exists dst));
  print_endline (read t (dest ^/ "config.json"));
  print_endline (read t (old ^/ "prefs.json"));
  assert (String.equal receipt (Or_error.ok_exn (apply t summary.confirmation)));
  target_unchanged ();
  [%expect
    {|
    1 sessions, 3 settings, no writes true
    moved true, backup true, replay true
    sidecar
    {"providers":{}}
    {"archive_after_days":2,"default_model":"old","private":42}
    {"history":["old","new"],"web.notify":false,"web.theme":"dark"}
    {"next":3,"notes":[{"id":"m1","text":"new"},{"id":"m2","text":"old"}]}
    untouched
    restored true
    {"archive_after_days":2,"default_model":"new","private":42}
    {"web.theme":"original","web.notify":false,"history":["old"]}
    |}]
;;

let%expect_test
    "no traversal, links, stale approval, duplicate IDs or automatic resumes"
  =
  with_sandbox
  @@ fun t ->
  error (Account_merge.preview ~home:t.dir ~source:"../old" ~target:"default");
  let s = session t in
  let path = t.dir ^/ old ^/ "prefs.json" in
  write t (old ^/ "prefs.json") {|{"secret-history":"one"}|};
  U.utimes path 100. 100.;
  let summary = Or_error.ok_exn (preview t) in
  write t (old ^/ "prefs.json") {|{"secret-history":"two"}|};
  U.utimes path 100. 100.;
  error (apply t summary.confirmation);
  let link = t.dir ^/ old ^/ "memory.json" in
  U.symlink (Session.path s) link;
  error (preview t);
  U.unlink link;
  let collision = dest ^/ "sessions/other.jsonl" in
  write t collision (In_channel.read_all (Session.path s));
  error (preview t);
  U.unlink (t.dir ^/ collision);
  write t (old ^/ "about_you.json") {|{"name":"old"}|};
  write t (dest ^/ "user_info.md") "legacy profile";
  error (preview t);
  U.unlink (t.dir ^/ dest ^/ "user_info.md");
  Session.set_resume_at s (Some 4102444800.);
  error (preview t);
  [%expect
    {|
    Choose two different valid account names.
    Account data changed. Preview the merge again and reconfirm.
    Unsafe account path. Check ownership and remove links or special files.
    Duplicate session ID. Resolve the conflict before merging.
    Migrate or move aside legacy user_info.md in both accounts before merging.
    Stop active sessions and cancel pending resumes before merging.
    |}]
;;
