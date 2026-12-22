open! Core
open! Prigh

let with_dir f =
  let dir = Filename_unix.temp_dir "prigh-session" "" in
  f dir
;;

let kinds t =
  List.map (Session.messages t) ~f:(function
    | Message.User u -> "user:" ^ u.text
    | Assistant a -> "assistant:" ^ Message.Assistant.text a
    | Tool_result r -> "tool:" ^ r.tool_name)
;;

let assistant text =
  Message.Assistant
    { content = [ Text text ]
    ; stop_reason = End_turn
    ; usage = Usage.zero
    ; model = "m"
    ; account = None
    }
;;

let%expect_test "append, persist, reload" =
  with_dir
  @@ fun dir ->
  let t = Session.create ~dir ~cwd:"/proj" () in
  let (_ : Session.Entry.t) =
    Session.set_model t ~model:"deepseek-flash" ~thinking:(On (Some High))
  in
  let (_ : Session.Entry.t) = Session.append_message t (Message.user "hi") in
  let (_ : Session.Entry.t) = Session.append_message t (assistant "hello") in
  print_s
    [%sexp
      (kinds t : string list), (Session.model t : (string * Thinking.t) option)];
  [%expect {| ((user:hi assistant:hello) ((deepseek-flash (On (High))))) |}];
  let loaded = Or_error.ok_exn (Session.load (Session.path t)) in
  print_s
    [%sexp
      { same_id = (String.equal (Session.id loaded) (Session.id t) : bool)
      ; cwd = (Session.cwd loaded : string)
      ; messages = (kinds loaded : string list)
      ; head_matches =
          ([%equal: string option] (Session.head loaded) (Session.head t)
           : bool)
      }];
  [%expect
    {|
    ((same_id true) (cwd /proj) (messages (user:hi assistant:hello))
     (head_matches true))
    |}];
  let lines = In_channel.read_lines (Session.path t) in
  print_s [%sexp (List.length lines : int)];
  print_endline (String.prefix (List.nth_exn lines 2) 15);
  [%expect
    {|
    4
    ["Entry",{"id":
    |}]
;;

let%expect_test "retrying initial creation saves the first message only once" =
  with_dir
  @@ fun dir ->
  let t = Session.create ~dir ~cwd:"/proj" () in
  let path = Session.path t in
  let send () = Session.append_message t (Message.user "hi") in
  Core_unix.mkdir_p path;
  assert (Or_error.is_error (Or_error.try_with send));
  print_s [%sexp (kinds t : string list)];
  Core_unix.rmdir path;
  let (_ : Session.Entry.t) = send () in
  let loaded = Or_error.ok_exn (Session.load path) in
  print_s [%sexp (kinds loaded : string list)];
  [%expect
    {|
    ()
    (user:hi)
    |}]
;;

let%expect_test "a failed append cannot become the parent of a later one" =
  with_dir
  @@ fun dir ->
  let t = Session.create ~dir ~cwd:"/proj" () in
  let append s = Session.append_message t (Message.user s) in
  let (_ : Session.Entry.t) = append "one" in
  let path = Session.path t in
  let backup = path ^ ".bak" in
  Core_unix.rename ~src:path ~dst:backup;
  Core_unix.mkdir_p path;
  assert (Or_error.is_error (Or_error.try_with (fun () -> append "failed")));
  Core_unix.rmdir path;
  Core_unix.rename ~src:backup ~dst:path;
  let (_ : Session.Entry.t) = append "two" in
  let loaded = Or_error.ok_exn (Session.load path) in
  print_s [%sexp (kinds t : string list), (kinds loaded : string list)];
  [%expect {| ((user:one user:two) (user:one user:two)) |}]
;;

let%expect_test "a dangling head cannot orphan the next append" =
  with_dir
  @@ fun dir ->
  let t = Session.create ~dir ~cwd:"/proj" () in
  let (_ : Session.Entry.t) = Session.append_message t (Message.user "hi") in
  let path = Session.path t in
  Out_channel.with_file path ~append:true ~f:(fun oc ->
    Out_channel.output_lines oc [ {|["Head","missing"]|} ]);
  let t = Or_error.ok_exn (Session.load path) in
  let (_ : Session.Entry.t) = Session.append_message t (Message.user "ok") in
  let t = Or_error.ok_exn (Session.load path) in
  [%test_result: int] (List.length (Session.skipped t)) ~expect:1;
  print_s [%sexp (kinds t : string list)];
  [%expect {| (user:hi user:ok) |}]
;;

let%expect_test "a cyclic unknown entry cannot trap the path walk" =
  with_dir
  @@ fun dir ->
  let t = Session.create ~dir ~cwd:"/proj" () in
  let (_ : Session.Entry.t) = Session.append_message t (Message.user "hi") in
  Out_channel.with_file (Session.path t) ~append:true ~f:(fun oc ->
    Out_channel.output_lines
      oc
      [ {|["Entry",{"id":"x","parent":"x","payload":["Future"]}]|}
      ; {|["Entry",{"id":"x","parent":"x","payload":["Future"]}]|}
      ]);
  let t = Or_error.ok_exn (Session.load (Session.path t)) in
  [%test_result: int] (List.length (Session.skipped t)) ~expect:3;
  let (_ : Session.Entry.t) = Session.append_message t (Message.user "ok") in
  print_s [%sexp (kinds t : string list)];
  [%expect {| (user:ok) |}]
;;

let%expect_test "rewind branches the tree; the file records the head move" =
  with_dir
  @@ fun dir ->
  let t = Session.create ~dir ~cwd:"/proj" () in
  let e1 = Session.append_message t (Message.user "q1") in
  let (_ : Session.Entry.t) = Session.append_message t (assistant "a1") in
  let (_ : Session.Entry.t) =
    Session.append_message t (Message.user "q2-bad")
  in
  Or_error.ok_exn (Session.rewind t ~to_:e1.id);
  print_s [%sexp (kinds t : string list)];
  [%expect {| (user:q1) |}];
  let (_ : Session.Entry.t) = Session.append_message t (assistant "a1-alt") in
  print_s
    [%sexp (kinds t : string list), (List.length (Session.entries t) : int)];
  [%expect {| ((user:q1 assistant:a1-alt) 4) |}];
  let loaded = Or_error.ok_exn (Session.load (Session.path t)) in
  print_s [%sexp (kinds loaded : string list)];
  [%expect {| (user:q1 assistant:a1-alt) |}];
  print_s [%sexp (Session.rewind t ~to_:"nope" : unit Or_error.t)];
  [%expect {| (Error ("no such entry" (to_ nope))) |}]
;;

let%expect_test "compaction replaces the prefix with a summary" =
  with_dir
  @@ fun dir ->
  let t = Session.create ~dir ~cwd:"/proj" () in
  let (_ : Session.Entry.t) = Session.append_message t (Message.user "old1") in
  let (_ : Session.Entry.t) = Session.append_message t (assistant "old2") in
  let kept = Session.append_message t (Message.user "recent") in
  let (_ : Session.Entry.t) = Session.append_message t (assistant "reply") in
  let (_ : Session.Entry.t) =
    Session.append_compaction
      t
      ~summary:"they said old things"
      ~kept_from:kept.id
  in
  print_s [%sexp (kinds t : string list)];
  [%expect
    {|
    ( "user:Summary of the conversation so far:\
     \nthey said old things" user:recent assistant:reply)
    |}];
  let (_ : Session.Entry.t) = Session.append_message t (Message.user "after") in
  print_s
    [%sexp
      (List.length (kinds t) : int), (List.length (Session.entries t) : int)];
  [%expect {| (4 6) |}]
;;

let%expect_test "loading a file with invalid utf-8 repairs it" =
  with_dir
  @@ fun dir ->
  let t = Session.create ~dir ~cwd:"/proj" () in
  let (_ : Session.Entry.t) =
    Session.append_message
      t
      (Tool_result
         { tool_call_id = "c1"
         ; tool_name = "bash"
         ; text = "(\xE2\x88\xA8 ((\xC2\n3:"
         ; is_error = false
         ; images = []
         })
  in
  let show_text t =
    List.iter (Session.messages t) ~f:(function
      | Tool_result r -> print_s [%sexp (r.text : string)]
      | User _ | Assistant _ -> ())
  in
  show_text t;
  [%expect
    {|
     "(\226\136\168 ((\194\
    \n3:"
    |}];
  let loaded = Or_error.ok_exn (Session.load (Session.path t)) in
  show_text loaded;
  [%expect
    {|
     "(\226\136\168 ((\239\191\189\
    \n3:"
    |}]
;;

let%expect_test "fork copies the active path up to a point" =
  with_dir
  @@ fun dir ->
  let t = Session.create ~dir ~cwd:"/proj" () in
  let (_ : Session.Entry.t) = Session.append_message t (Message.user "q1") in
  let e2 = Session.append_message t (assistant "a1") in
  let (_ : Session.Entry.t) = Session.append_message t (Message.user "q2") in
  let forked = Or_error.ok_exn (Session.fork t ~at:e2.id ~dir) in
  assert (not (Session.temporary forked));
  List.iter (Session.entries forked) ~f:(fun e ->
    let offset = Option.value_exn (Session.entry_offset forked e.id) in
    let read =
      Option.value_exn (Session.read_entry_at (Session.path forked) ~offset)
    in
    [%test_result: string] read.id ~expect:e.id);
  print_s
    [%sexp
      { forked = (kinds forked : string list)
      ; original = (kinds t : string list)
      ; distinct =
          (not (String.equal (Session.id forked) (Session.id t)) : bool)
      }];
  [%expect
    {|
    ((forked (user:q1 assistant:a1)) (original (user:q1 assistant:a1 user:q2))
     (distinct true))
    |}];
  let full = Or_error.ok_exn (Session.fork t ~dir) in
  print_s [%sexp (kinds full : string list)];
  [%expect {| (user:q1 assistant:a1 user:q2) |}];
  print_s [%sexp (Session.fork t ~at:"zzz" ~dir |> Or_error.is_error : bool)];
  [%expect {| true |}]
;;

let%expect_test "a fork's system prompt links the fork, not its parent" =
  with_dir
  @@ fun dir ->
  let t = Session.create ~dir ~cwd:"/proj" () in
  let (_ : Session.Entry.t) =
    Session.set_system_prompt
      t
      ~text:("This session's link: " ^ Session_link.href (Session.id t))
  in
  let (_ : Session.Entry.t) = Session.append_message t (Message.user "q1") in
  let forked = Or_error.ok_exn (Session.fork t ~dir) in
  let show s =
    Option.value_exn (Session.system_prompt s)
    |> String.substr_replace_all ~pattern:(Session.id t) ~with_:"<parent>"
    |> String.substr_replace_all ~pattern:(Session.id forked) ~with_:"<fork>"
    |> print_endline
  in
  show t;
  show forked;
  [%expect
    {|
    This session's link: ?session=<parent>
    This session's link: ?session=<fork>
    |}]
;;

let%expect_test
    "the transcript filter: the last one counts, on any branch; kept by reload \
     and fork"
  =
  with_dir
  @@ fun dir ->
  let t = Session.create ~dir ~cwd:"/proj" () in
  let show t = print_s [%sexp (Session.transcript_filter t : string option)] in
  show t;
  [%expect {| () |}];
  let q1 = Session.append_message t (Message.user "q1") in
  let (_ : Session.Entry.t) =
    Session.set_transcript_filter t (Some "thinking,tools")
  in
  show t;
  [%expect {| (thinking,tools) |}];
  (* Rewinding past it keeps it: it is the session's, not the branch's. *)
  Or_error.ok_exn (Session.rewind t ~to_:q1.id);
  show t;
  [%expect {| (thinking,tools) |}];
  let (_ : Session.Entry.t) = Session.append_message t (assistant "a1") in
  show (Or_error.ok_exn (Session.load (Session.path t)));
  [%expect {| (thinking,tools) |}];
  let forked = Or_error.ok_exn (Session.fork t ~at:q1.id ~dir) in
  show forked;
  show (Or_error.ok_exn (Session.load (Session.path forked)));
  print_s [%sexp (kinds forked : string list)];
  [%expect
    {|
    (thinking,tools)
    (thinking,tools)
    (user:q1)
    |}];
  let (_ : Session.Entry.t) = Session.set_transcript_filter t None in
  show t;
  show (Or_error.ok_exn (Session.load (Session.path t)));
  show (Or_error.ok_exn (Session.fork t ~dir));
  show forked;
  [%expect
    {|
    ()
    ()
    ()
    (thinking,tools)
    |}]
;;

let%expect_test "compaction references cannot reach across branches" =
  with_dir
  @@ fun dir ->
  let t = Session.create ~dir ~cwd:"/proj" () in
  let root = Session.append_message t (Message.user "root") in
  let other = Session.append_message t (Message.user "other") in
  Or_error.ok_exn (Session.rewind t ~to_:root.id);
  let kept = Session.append_message t (Message.user "kept") in
  let (_ : Session.Entry.t) =
    Session.append_compaction t ~summary:"stale" ~kept_from:other.id
  in
  print_s [%sexp (kinds t : string list)];
  let (_ : Session.Entry.t) =
    Session.append_compaction
      t
      ~summary:"current"
      ~kept_from:kept.id
      ~pinned:[ { id = other.id; shortened = false } ]
  in
  let loaded = Or_error.ok_exn (Session.load (Session.path t)) in
  List.iter [ t; loaded ] ~f:(fun s ->
    print_s
      [%sexp (Session.context_ids s |> List.filter_opt |> List.length : int)]);
  [%expect
    {|
    (user:root user:kept)
    1
    1
    |}]
;;

let%expect_test
    "a compaction's kept and pinned messages survive a fork and a reload"
  =
  with_dir
  @@ fun dir ->
  let t = Session.create ~dir ~cwd:"/proj" () in
  let task = Session.append_message t (Message.user "task") in
  let (_ : Session.Entry.t) = Session.append_message t (assistant "a1") in
  let kept = Session.append_message t (assistant "a2") in
  let (_ : Session.Entry.t) =
    Session.append_compaction
      t
      ~pinned:[ { id = task.id; shortened = false } ]
      ~summary:"S"
      ~kept_from:kept.id
  in
  let (_ : Session.Entry.t) = Session.append_message t (Message.user "q2") in
  let forked = Or_error.ok_exn (Session.fork t ~dir) in
  let reloaded = Or_error.ok_exn (Session.load (Session.path forked)) in
  print_s
    [%sexp
      { original = (kinds t : string list)
      ; forked = (kinds forked : string list)
      ; reloaded = (kinds reloaded : string list)
      ; ids =
          (List.map (Session.context_ids reloaded) ~f:Option.is_some
           : bool list)
      }];
  [%expect
    {|
    ((original
      (user:task  "user:Summary of the conversation so far:\
                 \nS"
       assistant:a2 user:q2))
     (forked
      (user:task  "user:Summary of the conversation so far:\
                 \nS"
       assistant:a2 user:q2))
     (reloaded
      (user:task  "user:Summary of the conversation so far:\
                 \nS"
       assistant:a2 user:q2))
     (ids (true false true true)))
    |}]
;;

let%expect_test "session stamps are strictly increasing" =
  with_dir
  @@ fun dir ->
  let sessions =
    let rec go n acc =
      if n = 0
      then List.rev acc
      else (
        let s = Session.create ~dir ~cwd:"/x" () in
        go (n - 1) (s :: acc))
    in
    go 5 []
  in
  let stamps =
    List.map sessions ~f:(fun s ->
      let base = Filename.basename (Session.path s) in
      List.hd_exn (String.split base ~on:'_'))
  in
  let sorted = List.sort stamps ~compare:String.compare in
  let strictly_increasing =
    List.for_all
      (List.range 0 (List.length stamps - 1))
      ~f:(fun i ->
        String.compare (List.nth_exn stamps i) (List.nth_exn stamps (i + 1)) < 0)
  in
  let ranks =
    List.map stamps ~f:(fun s ->
      fst
        (Option.value_exn (List.findi sorted ~f:(fun _ x -> String.equal x s))))
  in
  let sorted_equals_created = [%equal: string list] sorted stamps in
  print_s
    [%sexp
      { created_order = (ranks : int list)
      ; sorted_equals_created : bool
      ; strictly_increasing : bool
      }];
  [%expect
    {|
    ((created_order (0 1 2 3 4)) (sorted_equals_created true)
     (strictly_increasing true))
    |}]
;;

let%expect_test "list" =
  with_dir
  @@ fun dir ->
  print_s
    [%sexp
      (Session.list ~dir:(Filename.concat dir "none") : Session.Summary.t list)];
  [%expect {| () |}];
  let a = Session.create ~dir ~cwd:"/a" () in
  let (_ : Session.Entry.t) =
    Session.append_message a (Message.user "first question")
  in
  let (_ : Session.Entry.t) = Session.append_message a (assistant "answer") in
  let (_ : Session.t) = Session.create ~dir ~cwd:"/b" () in
  Out_channel.write_all (Filename.concat dir "junk.jsonl") ~data:"not json\n";
  print_s
    [%sexp
      (List.map (Session.list ~dir) ~f:(fun s ->
         s.cwd, s.first_prompt, s.message_count)
       : (string * string option * int) list)];
  [%expect {| ((/a ("first question") 2)) |}]
;;

let%expect_test "a session's first prompt is the user's, without the notes" =
  with_dir
  @@ fun dir ->
  let a = Session.create ~dir ~cwd:"/a" () in
  List.iter
    [ "[Plan mode is on: investigate, do not edit files.]"
    ; "[Plan mode is on: investigate, do not edit files.]\n\nfix the build"
    ]
    ~f:(fun text ->
      let (_ : Session.Entry.t) =
        Session.append_message a (Message.user text)
      in
      ());
  print_s
    [%sexp
      (List.map (Session.list ~dir) ~f:(fun s -> s.first_prompt)
       : string option list)];
  [%expect {| (("fix the build")) |}]
;;

let%expect_test "first_prompt: the first prompt, also after a compaction" =
  with_dir
  @@ fun dir ->
  let a = Session.create ~dir ~cwd:"/a" () in
  let append m = Session.append_message a m in
  let (_ : Session.Entry.t) = append (Message.user "the task") in
  let (_ : Session.Entry.t) = append (assistant "working") in
  let kept = append (Message.user "and then this") in
  let (_ : Session.Entry.t) =
    Session.append_compaction a ~summary:"did things" ~kept_from:kept.id
  in
  print_s
    [%sexp
      (List.map (Session.list ~dir) ~f:(fun s -> s.first_prompt)
       : string option list)];
  [%expect {| (("the task")) |}]
;;

let%expect_test "nothing is written until a message or a name" =
  with_dir
  @@ fun dir ->
  let t = Session.create ~dir ~cwd:"/a" () in
  let exists () = Sys_unix.file_exists_exn (Session.path t) in
  let (_ : Session.Entry.t) = Session.set_model t ~model:"m" ~thinking:Off in
  let (_ : Session.Entry.t) = Session.set_cwd t ~cwd:"/b" () in
  let (_ : Session.Entry.t) = Session.set_system_prompt t ~text:"sys" in
  print_s
    [%sexp
      { persisted = (Session.persisted t : bool)
      ; file = (exists () : bool)
      ; dir = (Sys_unix.file_exists_exn dir : bool)
      ; updated_at_is_created_at =
          (String.equal (Session.updated_at t) (Session.created_at t) : bool)
      }];
  [%expect
    {| ((persisted false) (file false) (dir true) (updated_at_is_created_at true)) |}];
  let (_ : Session.Entry.t) = Session.append_message t (Message.user "hi") in
  print_s
    [%sexp
      { persisted = (Session.persisted t : bool); file = (exists () : bool) }];
  [%expect {| ((persisted true) (file true)) |}];
  (* Everything recorded before the first message is in the file. *)
  let loaded = Or_error.ok_exn (Session.load (Session.path t)) in
  print_s
    [%sexp
      { cwd = (Session.cwd loaded : string)
      ; model = (Session.model loaded : (string * Thinking.t) option)
      ; system_prompt = (Session.system_prompt loaded : string option)
      ; messages = (kinds loaded : string list)
      ; entries = (List.length (Session.entries loaded) : int)
      }];
  [%expect
    {|
    ((cwd /b) (model ((m Off))) (system_prompt (sys)) (messages (user:hi))
     (entries 4))
    |}];
  (* A name alone is also worth keeping. *)
  let named = Session.create ~dir ~cwd:"/a" () in
  let (_ : Session.Entry.t) = Session.set_name named ~name:"keep" in
  print_s
    [%sexp
      (Session.name (Or_error.ok_exn (Session.load (Session.path named)))
       : string option)];
  [%expect {| (keep) |}]
;;

let%expect_test "a rewind before the first message is reflected when written" =
  with_dir
  @@ fun dir ->
  let t = Session.create ~dir ~cwd:"/a" () in
  let m1 = Session.set_model t ~model:"one" ~thinking:Off in
  let (_ : Session.Entry.t) = Session.set_model t ~model:"two" ~thinking:Off in
  Or_error.ok_exn (Session.rewind t ~to_:m1.id);
  let (_ : Session.Entry.t) = Session.append_message t (Message.user "hi") in
  let loaded = Or_error.ok_exn (Session.load (Session.path t)) in
  print_s
    [%sexp
      (Session.model loaded : (string * Thinking.t) option)
    , ([%equal: string option] (Session.head loaded) (Session.head t) : bool)];
  [%expect {| (((one Off)) true) |}]
;;

let%expect_test "description entry, exported as a list field" =
  with_dir
  @@ fun dir ->
  let t = Session.create ~dir ~cwd:"/a" () in
  let (_ : Session.Entry.t) = Session.append_message t (Message.user "hi") in
  print_s [%sexp (Session.description t : string option)];
  let (_ : Session.Entry.t) = Session.set_description t ~text:"Greeting" in
  let (_ : Session.Entry.t) = Session.set_description t ~text:"Greeting, v2" in
  let loaded = Or_error.ok_exn (Session.load (Session.path t)) in
  print_s
    [%sexp
      (Session.description loaded : string option)
    , (List.map (Session.list ~dir) ~f:(fun s -> s.description)
       : string option list)
    , (kinds loaded : string list)];
  [%expect
    {|
    ()
    (("Greeting, v2") (("Greeting, v2")) (user:hi))
    |}]
;;

let%expect_test "list orders by last modification, newest first" =
  with_dir
  @@ fun dir ->
  let make name =
    let t = Session.create ~dir ~cwd:"/a" () in
    let (_ : Session.Entry.t) = Session.set_name t ~name in
    t
  in
  let touch t seconds =
    Core_unix.utimes (Session.path t) ~access:seconds ~modif:seconds
  in
  let old = make "old" in
  let newest = make "newest" in
  let middle = make "middle" in
  touch old 1000.;
  touch middle 2000.;
  touch newest 3000.;
  print_s
    [%sexp
      (List.map (Session.list ~dir) ~f:(fun s -> s.name) : string option list)];
  [%expect {| ((newest) (middle) (old)) |}]
;;

let%expect_test "load errors" =
  with_dir
  @@ fun dir ->
  let bad = Filename.concat dir "bad.jsonl" in
  Out_channel.write_all bad ~data:{|["Head","x"]|};
  print_s [%sexp (Session.load bad |> Or_error.is_error : bool)];
  print_s
    [%sexp
      (Session.load (Filename.concat dir "missing.jsonl") |> Or_error.is_error
       : bool)];
  [%expect
    {|
    true
    true
    |}]
;;

let time_re =
  Re.compile (Re.Perl.re {|\d{4}-\d{2}-\d{2} \d{2}:\d{2}:\d{2}\.\d+Z|})
;;

let mask_times s = Re.replace_string time_re ~by:"<t>" s

let id_re =
  Re.compile (Re.repn (Re.alt [ Re.digit; Re.rg 'a' 'f' ]) 16 (Some 16))
;;

let at_re = Re.compile (Re.Perl.re {|"at":[0-9.eE+-]+|})

let mask_ids s =
  Re.replace_string id_re ~by:"<id>" s
  |> Re.replace_string at_re ~by:{|"at":<at>|}
;;

let%expect_test "name entry round trips through save/load" =
  with_dir
  @@ fun dir ->
  let t = Session.create ~dir ~cwd:"/proj" () in
  let (_ : Session.Entry.t) = Session.append_message t (Message.user "hi") in
  print_s [%sexp (Session.name t : string option)];
  let (_ : Session.Entry.t) = Session.set_name t ~name:"first name" in
  print_s [%sexp (Session.name t : string option)];
  print_endline
    (mask_ids (List.last_exn (In_channel.read_lines (Session.path t))));
  let last_entry = List.last_exn (Session.entries t) in
  print_s [%sexp (last_entry.payload : Session.Entry.Payload.t)];
  let loaded = Or_error.ok_exn (Session.load (Session.path t)) in
  print_s [%sexp (Session.name loaded : string option)];
  let (_ : Session.Entry.t) = Session.set_name t ~name:"renamed" in
  print_s
    [%sexp
      (Session.name (Or_error.ok_exn (Session.load (Session.path t)))
       : string option)];
  [%expect
    {|
    ()
    ("first name")
    ["Entry",{"id":"<id>","parent":"<id>","at":<at>,"payload":["Name",{"name":"first name"}]}]
    (Name (name "first name"))
    ("first name")
    (renamed)
    |}]
;;

let%expect_test "list reports name, parent, message count and updated_at" =
  with_dir
  @@ fun dir ->
  let a = Session.create ~dir ~cwd:"/a" () in
  let (_ : Session.Entry.t) = Session.append_message a (Message.user "first") in
  let (_ : Session.Entry.t) = Session.set_name a ~name:"alpha" in
  let forked = Or_error.ok_exn (Session.fork a ~dir) in
  let (_ : Session.Entry.t) = Session.set_name forked ~name:"beta" in
  print_s
    [%sexp
      (List.map (Session.list ~dir) ~f:(fun (s : Session.Summary.t) ->
         ( s.name
         , Option.equal String.equal s.parent (Some (Session.id a))
         , s.message_count
         , mask_times s.updated_at ))
       (* Both files are written within one mtime tick, so order is not
          tested here. *)
       |> List.sort ~compare:[%compare: string option * bool * int * string]
       : (string option * bool * int * string) list)];
  [%expect {| (((alpha) false 1 <t>) ((beta) true 1 <t>)) |}]
;;

let%expect_test "markdown export renders user, assistant, tool and result" =
  with_dir
  @@ fun dir ->
  let t = Session.create ~dir ~cwd:"/proj" () in
  (* 2026-10-05 14:32:10 UTC *)
  let at = 1791210730. in
  let (_ : Session.Entry.t) =
    Session.append_message t ~at (Message.user "hello")
  in
  let (_ : Session.Entry.t) =
    Session.append_message
      t
      ~at:(at +. 30.)
      (Message.Assistant
         { content =
             [ Content.Thinking { text = "let me think"; signature = None }
             ; Content.Text "hi there"
             ; Content.Tool_call
                 { Content.Tool_call.id = "c1"
                 ; name = "bash"
                 ; arguments = {|{"command":"ls -la"}|}
                 ; extra = None
                 }
             ]
         ; stop_reason = Tool_use
         ; usage = Usage.zero
         ; model = "m"
         ; account = None
         })
  in
  let (_ : Session.Entry.t) =
    Session.append_message
      t
      (Message.Tool_result
         { tool_call_id = "c1"
         ; tool_name = "bash"
         ; text = "file1\nfile2"
         ; is_error = false
         ; images = []
         })
  in
  let (_ : Session.Entry.t) =
    Session.append_message t ~at:(at +. 86400.) (assistant "done")
  in
  print_string
    (String.substr_replace_all
       (Session.to_markdown t)
       ~pattern:(Session.id t)
       ~with_:"<id>");
  [%expect
    {|
    # Session <id>

    ## User · 2026-10-05 14:32 UTC

    hello

    ## Assistant · 2026-10-05 14:32 UTC

    > let me think

    hi there

    ### Tool: bash

    ```json
    {
      "command": "ls -la"
    }
    ```

    ### Tool: bash

    ```
    file1
    file2
    ```

    ## Assistant · 2026-10-06 14:32 UTC

    done
    |}]
;;

let%expect_test "import copies a session into the sessions dir" =
  with_dir
  @@ fun dir ->
  let external_dir = Filename.concat dir "external" in
  let src = Session.create ~dir:external_dir ~cwd:"/src" () in
  let (_ : Session.Entry.t) =
    Session.append_message src (Message.user "imported")
  in
  let (_ : Session.Entry.t) = Session.set_name src ~name:"imported session" in
  let target = Filename.concat dir "sessions" in
  let imported =
    Or_error.ok_exn (Session.import ~dir:target (Session.path src))
  in
  print_s
    [%sexp
      { same_id = (String.equal (Session.id imported) (Session.id src) : bool)
      ; in_target =
          (String.is_prefix (Session.path imported) ~prefix:target : bool)
      ; name = (Session.name imported : string option)
      ; cwd = (Session.cwd imported : string)
      ; parent = (Session.parent imported : string option)
      ; messages =
          (List.map (Session.messages imported) ~f:(function
             | Message.User u -> u.text
             | Assistant _ | Tool_result _ -> "?")
           : string list)
      }];
  (* Importing the same file again collides on the id, so a fresh one is
     assigned. *)
  let second =
    Or_error.ok_exn (Session.import ~dir:target (Session.path src))
  in
  print_s
    [%sexp (not (String.equal (Session.id second) (Session.id src)) : bool)];
  [%expect
    {|
    ((same_id true) (in_target true) (name ("imported session")) (cwd /src)
     (parent ()) (messages (imported)))
    true
    |}]
;;

let%expect_test "headers written before parent existed still load" =
  with_dir
  @@ fun dir ->
  let path = Filename.concat dir "old.jsonl" in
  Out_channel.write_all
    path
    ~data:
      {|["Header",{"id":"abc","cwd":"/old","created_at":"2026-01-01 00:00:00.000000Z"}]
["Entry",{"id":"e1","parent":null,"payload":["Message",["User",{"text":"old"}]]}]
|};
  let t = Or_error.ok_exn (Session.load path) in
  print_s
    [%sexp
      (Session.parent t : string option)
    , (Session.cwd t : string)
    , (kinds t : string list)];
  [%expect {| (() /old (user:old)) |}]
;;

let%expect_test
    "entries written before times load without one; new ones get a time, kept \
     by reloads and forks"
  =
  with_dir
  @@ fun dir ->
  let path = Filename.concat dir "old.jsonl" in
  Out_channel.write_all
    path
    ~data:
      {|["Header",{"id":"abc","cwd":"/old","created_at":"2026-01-01 00:00:00.000000Z"}]
["Entry",{"id":"e1","parent":null,"payload":["Message",["User",{"text":"old"}]]}]
["Entry",{"id":"e2","parent":"e1","payload":["Message",["Assistant",{"content":[["Text","reply"]],"stop_reason":["End_turn"],"usage":{"input":0,"output":0,"cache_read":0},"model":"m"}]]}]
|};
  let t = Or_error.ok_exn (Session.load path) in
  let show t =
    List.iter (Session.entries t) ~f:(fun (e : Session.Entry.t) ->
      print_s [%sexp (e.id : string), (e.at : float option)]);
    List.iter (Session.timed_messages t) ~f:(fun m ->
      print_s [%sexp (m : Timed_message.t)])
  in
  show t;
  [%expect
    {|
    (e1 ())
    (e2 ())
    ((message (User ((text old)))) (at ()))
    ((message
      (Assistant
       ((content ((Text reply))) (stop_reason End_turn)
        (usage ((input 0) (output 0) (cache_read 0))) (model m))))
     (at ()))
    |}];
  let e3 = Session.append_message t ~at:1791210730.5 (Message.user "new") in
  print_endline (mask_ids (List.last_exn (In_channel.read_lines path)));
  [%expect
    {| ["Entry",{"id":"<id>","parent":"e2","at":<at>,"payload":["Message",["User",{"text":"new"}]]}] |}];
  let reloaded = Or_error.ok_exn (Session.load path) in
  print_s
    [%sexp
      (List.map (Session.entries reloaded) ~f:(fun e -> e.at)
       : float option list)];
  [%expect {| (() () (1791210730.5)) |}];
  let forked = Or_error.ok_exn (Session.fork reloaded ~at:e3.id ~dir) in
  print_s
    [%sexp
      (List.map (Session.entries forked) ~f:(fun e -> e.at) : float option list)];
  [%expect {| (() () (1791210730.5)) |}];
  print_string
    (String.substr_replace_all
       (Session.to_markdown forked)
       ~pattern:(Session.id forked)
       ~with_:"<id>");
  [%expect
    {|
    # Session <id>

    ## User

    old

    ## Assistant

    reply

    ## User · 2026-10-05 14:32 UTC

    new
    |}]
;;

let%expect_test "the compaction summary has no time; kept messages keep theirs" =
  with_dir
  @@ fun dir ->
  let t = Session.create ~dir ~cwd:"/proj" () in
  let (_ : Session.Entry.t) =
    Session.append_message t ~at:1. (Message.user "q1")
  in
  let kept = Session.append_message t ~at:2. (assistant "a1") in
  let (_ : Session.Entry.t) =
    Session.append_compaction t ~summary:"earlier" ~kept_from:kept.id
  in
  let (_ : Session.Entry.t) =
    Session.append_message t ~at:3. (Message.user "q2")
  in
  List.iter (Session.timed_messages t) ~f:(fun { message; at } ->
    let text =
      match message with
      | User u -> u.text
      | Assistant a -> Message.Assistant.text a
      | Tool_result r -> r.text
    in
    print_s
      [%sexp
        (String.tr text ~target:'\n' ~replacement:' ' : string)
      , (at : float option)]);
  [%expect
    {|
    ("Summary of the conversation so far: earlier" ())
    (a1 (2))
    (q2 (3))
    |}]
;;

let%expect_test "fork ~at and rewind ~to address entries by id" =
  with_dir
  @@ fun dir ->
  let t = Session.create ~dir ~cwd:"/proj" () in
  let e1 = Session.append_message t (Message.user "q1") in
  let (_ : Session.Entry.t) = Session.append_message t (assistant "a1") in
  let e3 = Session.append_message t (Message.user "q2") in
  let forked = Or_error.ok_exn (Session.fork t ~at:e1.id ~dir) in
  print_s
    [%sexp
      { forked_head_present = (Option.is_some (Session.head forked) : bool)
      ; forked_messages = (kinds forked : string list)
      }];
  Or_error.ok_exn (Session.rewind t ~to_:e3.id);
  print_s
    [%sexp
      { head_is_e3 =
          (Option.equal String.equal (Session.head t) (Some e3.id) : bool)
      ; messages = (kinds t : string list)
      }];
  [%expect
    {|
    ((forked_head_present true) (forked_messages (user:q1)))
    ((head_is_e3 true) (messages (user:q1 assistant:a1 user:q2)))
    |}]
;;

let%expect_test "Filter.matches and delete (sessions prune)" =
  with_dir
  @@ fun dir ->
  let make ~cwd prompts =
    let t = Session.create ~dir ~cwd () in
    List.iter prompts ~f:(fun p ->
      ignore (Session.append_message t (Message.user p) : Session.Entry.t);
      ignore (Session.append_message t (assistant "ok") : Session.Entry.t));
    t
  in
  let empty = make ~cwd:"/proj" [] in
  (* A name is enough to get the file written. *)
  ignore (Session.set_name empty ~name:"scratch" : Session.Entry.t);
  let short = make ~cwd:"/proj" [ "fix the bug" ] in
  let long = make ~cwd:"/other" [ "hello"; "fix it"; "thanks" ] in
  (* Pretend [long] was last touched ten days ago. *)
  let ten_days_ago = Core_unix.gettimeofday () -. (10. *. 86400.) in
  Core_unix.utimes (Session.path long) ~access:ten_days_ago ~modif:ten_days_ago;
  let now = Time_float.now () in
  let summaries = Session.list ~dir in
  let name (s : Session.Summary.t) =
    if String.equal s.id (Session.id empty)
    then "empty"
    else if String.equal s.id (Session.id short)
    then "short"
    else "long"
  in
  let show filter =
    print_s [%sexp (filter : Session.Filter.t)];
    List.filter summaries ~f:(Session.Filter.matches filter ~now)
    |> List.map ~f:name
    |> List.sort ~compare:String.compare
    |> List.iter ~f:(printf "  %s\n")
  in
  let none =
    { Session.Filter.max_messages = None
    ; cwd = None
    ; older_than_days = None
    ; prompt = None
    }
  in
  show none;
  show { none with max_messages = Some 0 };
  show { none with max_messages = Some 2 };
  show { none with cwd = Some "/proj" };
  show { none with older_than_days = Some 5. };
  show { none with older_than_days = Some 30. };
  show { none with prompt = Some "fix" };
  show { none with prompt = Some "fix"; cwd = Some "/proj" };
  [%expect
    {|
    ((max_messages ()) (cwd ()) (older_than_days ()) (prompt ()))
      empty
      long
      short
    ((max_messages (0)) (cwd ()) (older_than_days ()) (prompt ()))
      empty
    ((max_messages (2)) (cwd ()) (older_than_days ()) (prompt ()))
      empty
      short
    ((max_messages ()) (cwd (/proj)) (older_than_days ()) (prompt ()))
      empty
      short
    ((max_messages ()) (cwd ()) (older_than_days (5)) (prompt ()))
      long
    ((max_messages ()) (cwd ()) (older_than_days (30)) (prompt ()))
    ((max_messages ()) (cwd ()) (older_than_days ()) (prompt (fix)))
      short
    ((max_messages ()) (cwd (/proj)) (older_than_days ()) (prompt (fix)))
      short
    |}];
  Session.delete
    (List.find_exn summaries ~f:(fun s -> String.equal (name s) "empty"));
  List.map (Session.list ~dir) ~f:name
  |> List.sort ~compare:String.compare
  |> List.iter ~f:(printf "%s\n");
  [%expect
    {|
    long
    short
    |}]
;;

let%expect_test "cwd entries record the tool host; load restores it" =
  with_dir
  @@ fun dir ->
  let t = Session.create ~dir ~cwd:"/proj" () in
  let show t =
    print_s
      [%message
        ""
          ~cwd:(Session.cwd t : string)
          ~host:(Session.host t : Session.Host.t option)
          ~host_cwds:(Session.host_cwds t : string String.Map.t)]
  in
  let host id ~pinned = { Session.Host.id; name = id ^ "-name"; pinned } in
  show t;
  let (_ : Session.Entry.t) =
    Session.set_cwd t ~host:(host "desk" ~pinned:false) ~cwd:"/home/me" ()
  in
  let (_ : Session.Entry.t) = Session.append_message t (Message.user "hi") in
  let (_ : Session.Entry.t) =
    Session.set_cwd t ~host:(host "box" ~pinned:true) ~cwd:"/srv" ()
  in
  let (_ : Session.Entry.t) =
    Session.set_cwd t ~host:(host "desk" ~pinned:true) ~cwd:"/home/me/proj" ()
  in
  show t;
  let loaded = Or_error.ok_exn (Session.load (Session.path t)) in
  show loaded;
  (* A [cwd] entry without a host keeps the last recorded one. *)
  let (_ : Session.Entry.t) = Session.set_cwd loaded ~cwd:"/tmp" () in
  show (Or_error.ok_exn (Session.load (Session.path t)));
  (* As written: the payload of each [cwd] entry. *)
  List.iter
    (In_channel.read_lines (Session.path t))
    ~f:(fun line ->
      match Jsonaf.of_string line with
      | `Array [ `String "Entry"; entry ] ->
        (match Jsonaf.member "payload" entry with
         | Some (`Array [ `String "Cwd"; cwd ]) ->
           print_endline (Jsonaf.to_string cwd)
         | _ -> ())
      | _ -> ());
  [%expect
    {|
    ((cwd /proj) (host ()) (host_cwds ()))
    ((cwd /home/me/proj) (host (((id desk) (name desk-name) (pinned true))))
     (host_cwds ((box /srv) (desk /home/me/proj))))
    ((cwd /home/me/proj) (host (((id desk) (name desk-name) (pinned true))))
     (host_cwds ((box /srv) (desk /home/me/proj))))
    ((cwd /tmp) (host (((id desk) (name desk-name) (pinned true))))
     (host_cwds ((box /srv) (desk /home/me/proj))))
    {"cwd":"/home/me","host":{"id":"desk","name":"desk-name","pinned":false}}
    {"cwd":"/srv","host":{"id":"box","name":"box-name","pinned":true}}
    {"cwd":"/home/me/proj","host":{"id":"desk","name":"desk-name","pinned":true}}
    {"cwd":"/tmp"}
    |}]
;;

let%expect_test "files written before hosts were recorded still load" =
  with_dir
  @@ fun dir ->
  let path = dir ^/ "old.jsonl" in
  Out_channel.write_lines
    path
    [ {|["Header",{"id":"s1","cwd":"/a","created_at":"2026-01-01 00:00:00Z"}]|}
    ; {|["Entry",{"id":"e1","parent":null,"payload":["Message",["User",{"text":"hi"}]]}]|}
    ; {|["Entry",{"id":"e2","parent":"e1","payload":["Cwd",{"cwd":"/b"}]}]|}
    ];
  let t = Session.load path in
  print_s
    [%sexp
      (Or_error.map t ~f:(fun t ->
         Session.cwd t, Session.host t, Session.host_cwds t)
       : (string * Session.Host.t option * string String.Map.t) Or_error.t)];
  [%expect {| (Ok (/b () ())) |}]
;;

let%expect_test "find_summary: exact id, unique prefix, ambiguous, missing" =
  let summary id =
    { Session.Summary.id
    ; path = id ^ ".jsonl"
    ; name = None
    ; description = None
    ; cwd = "/a"
    ; host = None
    ; created_at = ""
    ; updated_at = ""
    ; first_prompt = None
    ; message_count = 0
    ; failed = false
    ; parent = None
    ; archived = None
    ; pinned = false
    ; last_activity = 0.
    ; resume_at = None
    ; bytes = 0
    ; repo = None
    ; worktrees = []
    ; home = None
    }
  in
  let all = List.map [ "abc1"; "abc12"; "abd"; "f00" ] ~f:summary in
  List.iter [ "abc1"; "abd"; "f"; " f00 "; "ab"; "zzz"; "" ] ~f:(fun key ->
    print_s
      [%sexp
        (key : string)
      , (Session.find_summary all key
         |> Or_error.map ~f:(fun (s : Session.Summary.t) -> s.id)
         : string Or_error.t)]);
  [%expect
    {|
    (abc1 (Ok abc1))
    (abd (Ok abd))
    (f (Ok f00))
    (" f00 " (Ok f00))
    (ab (Error "session \"ab\" is ambiguous: abc1, abc12, abd"))
    (zzz (Error "no session \"zzz\""))
    ("" (Error "no session id given"))
    |}]
;;

let%expect_test "a torn last line and unknown entries are skipped, not fatal" =
  with_dir
  @@ fun dir ->
  let t = Session.create ~dir ~cwd:"/proj" () in
  let (_ : Session.Entry.t) = Session.append_message t (Message.user "hi") in
  let lines = In_channel.read_lines (Session.path t) in
  let last_id =
    match Jsonaf.of_string (List.last_exn lines) with
    | `Array [ _; entry ] -> Jsonaf.member_exn "id" entry |> Jsonaf.string_exn
    | _ -> assert false
  in
  (* A newer prigh's entry in the chain, then a crash mid-line. *)
  Out_channel.with_file (Session.path t) ~append:true ~f:(fun oc ->
    Out_channel.output_string
      oc
      (sprintf
         {|["Entry",{"id":"future1","parent":"%s","payload":["Hologram",{"x":1}]}]|}
         last_id
       ^ "\n");
    Out_channel.output_string
      oc
      {|["Entry",{"id":"after1","parent":"future1","payload":["Name",{"name":"kept"}]}]|};
    Out_channel.output_string oc "\n";
    Out_channel.output_string oc {|["Entry",{"id":"torn","par|});
  let show t =
    print_s
      [%sexp
        (kinds t : string list)
      , (Session.name t : string option)
      , (Session.skipped t : string list)]
  in
  let loaded = Or_error.ok_exn (Session.load (Session.path t)) in
  show loaded;
  print_s
    [%sexp
      (List.map (Session.list ~dir) ~f:(fun s ->
         String.equal s.id (Session.id t))
       : bool list)];
  (* Appending starts a fresh line, so the next load gets it. *)
  let (_ : Session.Entry.t) =
    Session.append_message loaded (assistant "hello")
  in
  show (Or_error.ok_exn (Session.load (Session.path t)));
  [%expect
    {|
    ((user:hi) (kept)
     ("line 3: skipped a \"Hologram\" entry this version of prigh cannot read (written by a newer one?)"
      "line 5: skipped an incomplete last line (prigh probably stopped while writing it)"))
    (true)
    ((user:hi assistant:hello) (kept)
     ("line 3: skipped a \"Hologram\" entry this version of prigh cannot read (written by a newer one?)"
      "line 5: skipped a line that is not JSON"))
    |}]
;;
