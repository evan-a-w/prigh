open! Core
module H = Harness

(* Pinned sessions: a group of their own at the top of the sidebar, marked
   with a pin, never archived for being idle; pinning from the menu, P and
   /pin, at once and back if the backend refuses. *)

let sessions =
  sprintf
    "[%s]"
    (String.concat
       ~sep:","
       [ H.session_json ~first_prompt:"fix the parser bug" ~live:true "s1"
       ; H.session_json ~name:"Release notes" ~bytes:12_000 "s2"
       ; H.session_json ~name:"Long-running notes" ~pinned:true "s3"
       ; H.session_json ~name:"Old lexer" ~archived:true "s4"
       ])
;;

let sidebar h = H.text h ~selector:".sidebar .sessions"
let titles h = H.text h ~selector:".sidebar .session-title"

let menu h path =
  H.quiet h (fun () ->
    H.act h (Open_menu { target = Session path; anchor = Element "x" }));
  H.text h ~selector:".context-menu [data-item=pin]";
  H.text h ~selector:".context-menu [data-item=unpin]";
  H.quiet h (fun () -> H.act h Close_dialog)
;;

let%expect_test "pinned sessions first, under Pinned and Recent headings" =
  let h = H.create ~sessions () in
  sidebar h;
  H.show h ~selector:".session-pin";
  H.elements h ~selector:".sessions-group";
  [%expect
    {|
    Pinned 1
    (work 2m Long-running notes) (Unpin) (Archive) (More (right-click, Shift+F10)) (Archive) (Delete) (Unpin)
    Recent 2
    (work 2m fix the parser bug) (Pin) (Archive) (More (right-click, Shift+F10)) (Archive) (Delete) (Pin)
    (work 2m Release notes) (Pin) (Archive) (More (right-click, Shift+F10)) (Archive) (Delete) (Pin)
    <span role="img"
          aria-label="Pinned"
          title="Pinned to the top (P unpins)"
          class="align-[-1px] inline-flex mr-1 session-pin text-primary">
      <icon class="pin"> </icon>
    </span>
    <div class="flex font-medium gap-2 items-center min-h-7 pt-2 px-2.5 sessions-divider sessions-group text-muted-foreground text-xs">
    <div class="flex font-medium gap-2 items-center min-h-7 pt-2 px-2.5 sessions-divider sessions-group text-muted-foreground text-xs">
    |}];
  (* Nothing pinned: no headings. *)
  H.act h (Set_pinned { path = "/sessions/s3.jsonl"; pinned = false });
  sidebar h;
  [%expect
    {|
    (Rpc (method_ set_pinned) (params ((path /sessions/s3.jsonl) (pinned false)))
     (tag (Pinned_set (title "Long-running notes") (pinned false))))
    (work 2m fix the parser bug) (Pin) (Archive) (More (right-click, Shift+F10)) (Archive) (Delete) (Pin)
    (work 2m Release notes) (Pin) (Archive) (More (right-click, Shift+F10)) (Archive) (Delete) (Pin)
    (work 2m Long-running notes) (Pin) (Archive) (More (right-click, Shift+F10)) (Archive) (Delete) (Pin)
    |}];
  (* Only pinned sessions: no Recent heading. *)
  let h =
    H.create
      ~sessions:
        (sprintf "[%s]" (H.session_json ~name:"Only one" ~pinned:true "s1"))
      ()
  in
  sidebar h;
  [%expect
    {|
    Pinned 1
    (work 2m Only one) (Unpin) (Archive) (More (right-click, Shift+F10)) (Archive) (Delete) (Unpin)
    |}]
;;

let%expect_test "the keyboard walks pinned, then recent, then archived" =
  let h = H.create ~sessions () in
  H.act h Toggle_archived;
  H.key h "ArrowDown" ~target:(Session "s3");
  H.key h "ArrowDown" ~target:(Session "s1");
  H.key h "ArrowDown" ~target:(Session "s2");
  [%expect
    {|
    (Session_nav (from s3) (by 1))
    (Focus session-s1)
    (Session_nav (from s1) (by 1))
    (Focus session-s2)
    (Session_nav (from s2) (by 1))
    (Focus session-s4)
    |}]
;;

let%expect_test "the control centre finds pinned sessions too, best match first"
  =
  let h = H.create ~sessions () in
  H.act h Open_control;
  H.act h (Control_query "notes");
  H.text h ~selector:".control-list";
  [%expect
    {|
    (Focus control-input)
    (Search_sessions_later (search 1) (after_ms 150))
    Settings
    Max notes
    200 notes
    Memory notes
    Settings › Memory
    Use memory
    Settings › Memory
    Max note s ize
    2000 bytes
    Sessions
    Release notes
    2m ago · /work
    Long-running notes
    2m ago · /work
    Commands
    /filter
    show only some kinds in the transcript (your messages, replies, thinking, tools, subagents, notes); the model's context is unchanged
    /memory
    your notes the model saves when you ask it to remember something, in Settings; on or off gives the model the memory tool or takes it away
    |}]
;;

let%expect_test
    "a search's title and content hits each show in their group, pinned ones \
     under Pinned with their pin, marks and passage"
  =
  let sessions =
    sprintf
      "[%s]"
      (String.concat
         ~sep:","
         [ H.session_json
             ~name:"Deploy the docs"
             ~updated_at:"2026-10-05 09:00:00Z"
             "s1"
         ; H.session_json
             ~name:"Weekly notes"
             ~pinned:true
             ~updated_at:"2026-10-05 08:00:00Z"
             "s2"
         ; H.session_json
             ~name:"Deploy checklist"
             ~pinned:true
             ~updated_at:"2026-10-04 08:00:00Z"
             "s3"
         ; H.session_json ~name:"Lexer" ~updated_at:"2026-10-03 08:00:00Z" "s4"
         ; H.session_json
             ~name:"Old deploy"
             ~archived:true
             ~updated_at:"2026-10-02 08:00:00Z"
             "s5"
         ])
  in
  let h = H.create ~sessions () in
  H.act h Open_control;
  H.act h (Control_query "deploy");
  H.act h (Search_sessions 1);
  H.text h ~selector:".control-list";
  [%expect
    {|
    (Focus control-input)
    (Search_sessions_later (search 1) (after_ms 150))
    (Rpc (method_ search_sessions) (params ((query deploy) (limit 50)))
     (tag (Session_hits 1)))
    Sessions
    Deploy the docs
    1h ago · /work
    Deploy checklist
    1d ago · /work
    Old deploy
    3d ago · /work
    |}];
  (* The messages of a pinned and an unpinned session mention it too. *)
  H.reply
    h
    "search_sessions"
    {|{"query":"deploy","hits":[
      {"id":"s2","path":"/sessions/s2.jsonl","score":20,
       "snippet":{"text":"…before we deploy on Friday","ranges":[[13,6]]}},
      {"id":"s4","path":"/sessions/s4.jsonl","score":20,
       "snippet":{"text":"…deploy the lexer","ranges":[[3,6]]}},
      {"id":"s3","path":"/sessions/s3.jsonl","score":40,"snippet":null}]}|};
  H.text h ~selector:".control-list";
  [%expect
    {|
    Sessions
    Deploy the docs
    1h ago · /work
    Deploy checklist
    1d ago · /work
    Old deploy
    3d ago · /work
    Weekly notes …before we deploy on Friday
    2h ago · /work
    Lexer … deploy the lexer
    2d ago · /work
    |}];
  H.show h ~selector:"[data-session=s2] .session-main";
  H.show h ~selector:"[data-session=s3] .session-title";
  [%expect
    {|
    <div class="flex flex-1 flex-col gap-0.5 min-w-0 session-main">
      <div class="flex gap-2 items-center min-w-0 session-meta text-muted-foreground text-xs">
        <span class="min-w-0 session-project truncate"> work </span>
        <div class="ml-auto"> </div>
        <span class="session-age shrink-0 tabular-nums"> 2h </span>
      </div>
      <span dir="auto" class="session-title text-[13px] truncate">
        <span role="img"
              aria-label="Pinned"
              title="Pinned to the top (P unpins)"
              class="align-[-1px] inline-flex mr-1 session-pin text-primary">
          <icon class="pin"> </icon>
        </span>
        Weekly notes
      </span>
    </div>
    <span dir="auto" class="session-title text-[13px] truncate">
      <span role="img"
            aria-label="Pinned"
            title="Pinned to the top (P unpins)"
            class="align-[-1px] inline-flex mr-1 session-pin text-primary">
        <icon class="pin"> </icon>
      </span>
      Deploy checklist
    </span>
    |}]
;;

let%expect_test "pinning and unpinning: at once, and back if refused" =
  let h = H.create ~sessions () in
  menu h "/sessions/s2.jsonl";
  menu h "/sessions/s3.jsonl";
  menu h "/sessions/s4.jsonl";
  [%expect
    {|
    Pin to top P
    Unpin P
    Pin to top P
    |}];
  H.act h (Set_pinned { path = "/sessions/s2.jsonl"; pinned = true });
  titles h;
  H.reply h "set_pinned" "{}";
  H.text h ~selector:".toast";
  [%expect
    {|
    (Rpc (method_ set_pinned) (params ((path /sessions/s2.jsonl) (pinned true)))
     (tag (Pinned_set (title "Release notes") (pinned true))))
    Release notes
    Long-running notes
    fix the parser bug
    (Expire_toast (id 0) (after_ms 2980))
    Pinned “Release notes” to the top
    |}];
  (* Pinning an archived session unarchives it. *)
  H.act h (Set_pinned { path = "/sessions/s4.jsonl"; pinned = true });
  titles h;
  H.fail h "set_pinned" "no such session";
  H.text h ~selector:".toast.error";
  H.reply h "list_sessions" sessions;
  titles h;
  [%expect
    {|
    (Rpc (method_ set_pinned) (params ((path /sessions/s4.jsonl) (pinned true)))
     (tag (Pinned_set (title "Old lexer") (pinned true))))
    Release notes
    Long-running notes
    Old lexer
    fix the parser bug
    (Rpc (method_ list_sessions) (params ()) (tag Sessions))
    Couldn't pin “Old lexer”: no such session (Dismiss)
    Long-running notes
    fix the parser bug
    Release notes
    |}];
  (* Archiving a pinned one unpins it. *)
  H.act h (Set_archived { path = "/sessions/s3.jsonl"; archived = true });
  H.act h Toggle_archived;
  sidebar h;
  [%expect
    {|
    (Rpc (method_ set_archived)
     (params ((path /sessions/s3.jsonl) (archived true)))
     (tag (Archived_set (title "Long-running notes") (archived true))))
    (work 2m fix the parser bug) (Pin) (Archive) (More (right-click, Shift+F10)) (Archive) (Delete) (Pin)
    (work 2m Release notes) (Pin) (Archive) (More (right-click, Shift+F10)) (Archive) (Delete) (Pin)
    Archived 2
    (work 2m Long-running notes) (Unarchive) (More (right-click, Shift+F10)) (Unarchive) (Delete) (Pin)
    (work 2m Old lexer) (Unarchive) (More (right-click, Shift+F10)) (Unarchive) (Delete) (Pin)
    (Delete archived)
    |}]
;;

let%expect_test "P on a session, /pin and /unpin" =
  let h = H.create ~sessions () in
  H.key h "p" ~target:(Session "s2");
  H.key h "P" ~target:(Session "s3");
  [%expect
    {|
    (Set_pinned (path /sessions/s2.jsonl) (pinned true))
    (Rpc (method_ set_pinned) (params ((path /sessions/s2.jsonl) (pinned true)))
     (tag (Pinned_set (title "Release notes") (pinned true))))
    (Set_pinned (path /sessions/s3.jsonl) (pinned false))
    (Rpc (method_ set_pinned) (params ((path /sessions/s3.jsonl) (pinned false)))
     (tag (Pinned_set (title "Long-running notes") (pinned false))))
    |}];
  let run command =
    H.type_ h command;
    H.act h Send
  in
  run "/pin";
  run "/unpin Release notes";
  [%expect
    {|
    (Rpc (method_ push_pref) (params ((key history) (value /pin) (max 500)))
     (tag Ignore))
    (Rpc (method_ set_pinned) (params ((path /sessions/s1.jsonl) (pinned true)))
     (tag (Pinned_set (title "fix the parser bug") (pinned true))))
    (Rpc (method_ push_pref)
     (params ((key history) (value "/unpin Release notes") (max 500)))
     (tag Ignore))
    (Rpc (method_ set_pinned) (params ((path /sessions/s2.jsonl) (pinned false)))
     (tag (Pinned_set (title "Release notes") (pinned false))))
    |}]
;;

let%expect_test "a backend that cannot pin: no menu item, P says so" =
  let sessions =
    String.substr_replace_all sessions ~pattern:{|"pinned":false,|} ~with_:""
  in
  let h = H.create ~sessions () in
  menu h "/sessions/s2.jsonl";
  H.key h "p" ~target:(Session "s2");
  H.text h ~selector:".toast.error";
  [%expect
    {|
    (Set_pinned (path /sessions/s2.jsonl) (pinned true))
    This backend can't pin sessions: update it to pin. (Dismiss)
    |}]
;;

let%expect_test "a session's swipe action toggles its pin" =
  let h = H.create ~sessions () in
  H.click h ~selector:".session-swipe-action.pin" ~nth:0;
  titles h;
  [%expect
    {|
    (Set_pinned (path /sessions/s3.jsonl) (pinned false))
    (Rpc (method_ set_pinned) (params ((path /sessions/s3.jsonl) (pinned false)))
     (tag (Pinned_set (title "Long-running notes") (pinned false))))
    fix the parser bug
    Release notes
    Long-running notes
    |}]
;;
