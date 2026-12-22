open! Core
module H = Harness

(* The line under the composer says where the session works: its cwd (under
   the tool host's home as ~) and its branch, never the host (its chip
   names it). A session with no messages yet shows the tray instead
   (Temporary_view), which says the same and more. *)

let hosts =
  `Array
    [ `Object
        [ "id", `String "backend"
        ; "name", `String "srv"
        ; "cwd", `String "/home/prigh"
        ; "home", `String "/home/prigh"
        ]
    ; `Object
        [ "id", `String "c7"
        ; "name", `String "laptop"
        ; "cwd", `String "/Users/me/projects/prigh"
        ; "home", `String "/Users/me"
        ]
    ]
;;

let create ?sessions ?(fields = []) () =
  H.create
    ?sessions
    ~state:
      (H.state_json
         ~fields:(("hosts", hosts) :: ("message_count", `Number "2") :: fields)
         ())
    ()
;;

(* The line's buttons, by their accessible names. *)
let show h = H.names ~selector:".composer-where button" h

let%expect_test "its buttons run /cd and /worktree" =
  let h = create ~fields:[ "cwd", `String "/home/prigh/projects/prigh" ] () in
  H.click h ~selector:".where-path";
  H.click h ~selector:".where-branch";
  [%expect
    {|
    (Run /cd)
    (Focus dialog-input)
    (Rpc (method_ list_dirs)
     (params ((prefix /home/prigh/projects/prigh) (host backend)))
     (tag (Prompt_paths /home/prigh/projects/prigh)))
    (Run /worktree)
    (Focus dialog)
    (Rpc (method_ list_worktrees) (params ())
     (tag
      (Worktrees (place  "s1\
                        \nbackend\
                        \n/home/prigh/projects/prigh")
       (purpose Picker))))
    |}]
;;

let%expect_test "no repository (or a detached head): no branch" =
  let h =
    create
      ~fields:[ "cwd", `String "/home/prigh/notes"; "git_branch", `Null ]
      ()
  in
  show h;
  [%expect
    {| button "Folder: ~/notes. Change it" -- ~/notes. Start in another folder (/cd) |}]
;;

let%expect_test "the home directory itself, and a path outside it" =
  let h = create ~fields:[ "cwd", `String "/home/prigh" ] () in
  show h;
  H.quiet h (fun () ->
    H.event
      h
      (sprintf
         {|{"event":"state","state":%s}|}
         (H.state_json
            ~fields:[ "hosts", hosts; "cwd", `String "/srv/data/a/b/c" ]
            ())));
  show h;
  [%expect
    {|
    button "Folder: ~. Change it" -- ~. Start in another folder (/cd)
    button "Branch: main. Change it" -- Work in another worktree (/worktree)
    |}]
;;

let%expect_test "another host: not named; its branch from the session list" =
  let fields =
    [ "cwd", `String "/Users/me/projects/prigh"
    ; "active_host", `String "c7"
    ; "git_branch", `Null
    ]
  in
  show (create ~fields ());
  show
    (create
       ~fields
       ~sessions:
         (sprintf
            "[%s]"
            (H.session_json
               ~cwd:"/Users/me/projects/prigh"
               ~repo:
                 ( "/Users/me/projects/prigh"
                 , "/Users/me/projects/prigh"
                 , Some "feat/x" )
               ~host:"c7"
               "s1"))
       ());
  [%expect
    {|
    button "Folder: ~/projects/prigh. Change it" -- ~/projects/prigh. Start in another folder (/cd)
    button "Folder: ~/projects/prigh. Change it" -- ~/projects/prigh. Start in another folder (/cd)
    button "Branch: feat/x. Change it" -- Work in another worktree (/worktree)
    |}]
;;

let%expect_test "typing keeps it; no cwd yet, temporary, new: no line" =
  let line h =
    H.names ~selector:"#editor" h;
    H.elements ~selector:".composer-where" h
  in
  let h = create ~fields:[ "cwd", `String "/home/prigh/p" ] () in
  H.type_ h "hi";
  line h;
  line (create ~fields:[ "cwd", `String "" ] ());
  line (create ~fields:[ "temporary", `True ] ());
  let h = create () in
  H.quiet h (fun () -> H.act h (Set_temporary true));
  line h;
  line (H.connecting ());
  line (create ~fields:[ "running", `True ] ());
  line (H.create ~state:(H.state_json ~fields:[ "hosts", hosts ] ()) ());
  [%expect
    {|
    textarea "Message"
    <div class="composer-where flex font-mono gap-4 items-center loon min-w-0 pt-1.5 px-2 text-muted-foreground text-xs">
    textarea "Message"
    textarea "Message"
    textarea "Message"
    textarea "Message"
    textarea "Message"
    <div class="composer-where flex font-mono gap-4 items-center loon min-w-0 pt-1.5 px-2 text-muted-foreground text-xs">
    textarea "Message"
    |}]
;;
