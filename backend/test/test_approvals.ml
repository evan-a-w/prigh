open! Core
open! Prigh
open Tool_test_helpers
module Reply = Faux_provider.Reply

(* A job's age in job_status depends on the machine's speed. *)
let elapsed name text =
  if String.equal name "job_status"
  then Re.replace_string (Re.Perl.compile_pat {|\b[0-9]+s\b|}) ~by:"Ns" text
  else text
;;

(* An agent with the interaction tools and a background-capable subagent;
   [answer] answers confirmations and [reply] questions as they come, and
   everything worth seeing is printed in order. *)
let with_agent
      ?config
      ?(sub_replies = [])
      ?sub_script
      ?(answer =
        fun (_ : Agent.Pending_confirm.t) -> Agent.Confirm_answer.Allow)
      ?(reply = fun (_ : User_question.t list) -> User_question.Reply.Declined)
      replies
      f
  =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  Option.iter config ~f:(fun json -> write t ".prigh/config.json" json);
  let last_user = Queue.create () in
  let provider =
    Faux_provider.create
      ~on_request:(fun r ->
        List.rev r.messages
        |> List.find_map ~f:(function
          | Message.User u -> Some u.text
          | _ -> None)
        |> Option.iter ~f:(Queue.enqueue last_user))
      replies
  in
  let subagent =
    Tool_subagent.create
      ~provider:
        (Faux_provider.create
           (match sub_script with
            | Some script -> script ~dir:t.dir
            | None -> sub_replies))
      ~current_model:(fun () -> Model.default)
      ~current_thinking:(fun () -> Off)
      ~home:t.dir
      ()
  in
  let agent =
    Agent.create
      ~env:t.env
      ~sw
      ~provider
      ~tools:
        (Tools.all
         @ (subagent :: Tool_subagent.control_tools)
         @ Tool_jobs.tools
         @ Tools.interaction
         @ [ Tool_worktree.create
               ~worktrees_dir:(fun () -> Filename.concat t.dir "trees")
               ()
           ])
      ~sessions_dir:(Filename.concat t.dir "sessions")
      ~home:t.dir
      ~cwd:t.dir
      ()
  in
  let mode = ref "" in
  Agent.subscribe agent ~f:(fun e ->
    match e with
    | Loop (Tool_confirm { call_id; agent_id; name; summary; rules; kind }) ->
      printf
        "confirm %s%s %s: %s [%s]\n"
        (Option.value_map agent_id ~default:"" ~f:(fun a -> a ^ "/"))
        call_id
        name
        (mask t summary)
        (String.concat ~sep:" " rules);
      let answer =
        answer
          { Agent.Pending_confirm.call_id
          ; agent_id
          ; name
          ; summary
          ; rules
          ; kind
          }
      in
      printf
        "  -> %s\n"
        (Sexp.to_string [%sexp (answer : Agent.Confirm_answer.t)]);
      Or_error.ok_exn (Agent.respond_confirm ?agent_id agent ~call_id answer)
    | Loop (Ask_user { call_id; questions; deadline = _ }) ->
      printf "ask_user %s:\n" call_id;
      List.iter questions ~f:(fun q -> print_s [%sexp (q : User_question.t)]);
      print_s
        [%sexp
          (List.map (Agent.pending_questions agent) ~f:(fun q -> q.call_id)
           : string list)];
      let r = reply questions in
      printf "  -> %s\n" (Sexp.to_string [%sexp (r : User_question.Reply.t)]);
      print_s [%sexp (Agent.answer_question agent ~call_id r : unit Or_error.t)];
      print_s
        [%sexp
          "again", (Agent.answer_question agent ~call_id r : unit Or_error.t)]
    | Loop (Tool_end { call; result }) ->
      printf
        "%s %s -> %s%s\n"
        call.name
        (String.prefix (mask t call.arguments) 60)
        (if result.is_error then "ERROR " else "")
        (elapsed call.name (mask t (String.strip result.text)))
    | Loop (Subagent { event = Tool_end { call; result }; agent_id; _ }) ->
      printf
        "  [%s] %s -> %s%s\n"
        agent_id
        call.name
        (if result.is_error then "ERROR " else "")
        (mask t (String.strip result.text))
    | State_changed s ->
      let now =
        sprintf
          "mode=%s rules=[%s]"
          (Approval_mode.to_string s.approval_mode)
          (String.concat ~sep:" " s.session_rules)
      in
      if not (String.equal now !mode)
      then (
        mode := now;
        print_endline now)
    | _ -> ());
  (* The user messages the requests ended with, each once. *)
  let requests () =
    List.remove_consecutive_duplicates
      (Queue.to_list last_user)
      ~equal:String.equal
    |> List.iter ~f:(fun text ->
      printf "user message sent:\n%s\n" (mask t text));
    Queue.clear last_user
  in
  f t agent requests
;;

let%expect_test
    "auto-edit: edits run, bash asks; always allowing adds a rule the session \
     keeps"
  =
  with_agent
    ~answer:(fun _ -> Always)
    [ Reply.tool_call
        ~id:"c1"
        ~name:"write"
        ~arguments:{|{"path":"a.txt","content":"x\n"}|}
        ()
    ; Reply.tool_call
        ~id:"c2"
        ~name:"bash"
        ~arguments:{|{"command":"echo one && true"}|}
        ()
    ; Reply.tool_call
        ~id:"c3"
        ~name:"bash"
        ~arguments:{|{"command":"true; echo two"}|}
        ()
    ; Reply.tool_call
        ~id:"c4"
        ~name:"bash"
        ~arguments:{|{"command":"printf three"}|}
        ()
    ; Reply.text "done"
    ]
  @@ fun t agent _requests ->
  Agent.set_mode agent ~approval:Auto_edit;
  Or_error.ok_exn (Agent.prompt agent "go");
  Agent.wait_idle agent;
  let path = Session.path (Agent.session agent) in
  print_s
    [%sexp
      (Session.approval (Or_error.ok_exn (Session.load path))
       : Session.Mode.t option)
    , (Session.allow_rules (Or_error.ok_exn (Session.load path)) : string list)];
  Eio.Switch.run (fun sw ->
    let reloaded =
      Agent.create
        ~env:t.env
        ~sw
        ~provider:(Faux_provider.create [])
        ~tools:Tools.all
        ~sessions_dir:(Filename.concat t.dir "sessions")
        ~home:t.dir
        ~session:(Or_error.ok_exn (Session.load path))
        ~cwd:t.dir
        ()
    in
    let s = Agent.state reloaded in
    print_s
      [%message
        "reloaded"
          ~mode:(Approval_mode.to_string s.approval_mode)
          ~rules:(s.session_rules : string list)]);
  [%expect
    {|
    mode=auto-edit rules=[]
    write {"path":"a.txt","content":"x\n"} -> wrote 1 line to $DIR/a.txt
    confirm c2 bash: echo one && true [bash(echo:*) bash(true:*)]
      -> Always
    mode=auto-edit rules=[bash(echo:*) bash(true:*)]
    bash {"command":"echo one && true"} -> one
    bash {"command":"true; echo two"} -> two
    confirm c4 bash: printf three [bash(printf:*)]
      -> Always
    mode=auto-edit rules=[bash(echo:*) bash(true:*) bash(printf:*)]
    bash {"command":"printf three"} -> three
    ((((approval auto-edit) (chat false)))
     ("bash(echo:*)" "bash(true:*)" "bash(printf:*)"))
    (reloaded (mode auto-edit)
     (rules ("bash(echo:*)" "bash(true:*)" "bash(printf:*)")))
    |}]
;;

let%expect_test "ask: the worktree tool asks to create and remove, not to list" =
  with_agent
    ~answer:(fun _ -> Deny None)
    [ Reply.tool_call
        ~id:"c1"
        ~name:"worktree"
        ~arguments:{|{"action":"list","cwd":"repo"}|}
        ()
    ; Reply.tool_call
        ~id:"c2"
        ~name:"worktree"
        ~arguments:{|{"action":"create","branch":"feat/a","cwd":"repo"}|}
        ()
    ; Reply.tool_call
        ~id:"c3"
        ~name:"worktree"
        ~arguments:{|{"action":"remove","path":"repo","cwd":"repo"}|}
        ()
    ; Reply.text "done"
    ]
  @@ fun t agent _requests ->
  Test_worktree.init_repo t;
  Agent.set_mode agent ~approval:Ask;
  Or_error.ok_exn (Agent.prompt agent "go");
  Agent.wait_idle agent;
  [%expect
    {|
    mode=ask rules=[]
    worktree {"action":"list","cwd":"repo"} -> worktrees of $DIR/repo (new ones go in $DIR/trees/repo):
    - $DIR/repo  main  clean  [main checkout]
    confirm c2 worktree: create feat/a [worktree]
      -> (Deny())
    worktree {"action":"create","branch":"feat/a","cwd":"repo"} -> ERROR [denied by user]
    confirm c3 worktree: remove repo [worktree]
      -> (Deny())
    worktree {"action":"remove","path":"repo","cwd":"repo"} -> ERROR [denied by user]
    |}]
;;

let%expect_test "ask: denying with a reason tells the model why" =
  with_agent
    ~answer:(fun _ -> Deny (Some "use make test instead"))
    [ Reply.tool_call
        ~id:"c1"
        ~name:"bash"
        ~arguments:{|{"command":"dune test"}|}
        ()
    ; Reply.tool_call ~id:"c2" ~name:"read" ~arguments:{|{"path":"nope"}|} ()
    ; Reply.text "done"
    ]
  @@ fun _t agent _requests ->
  Agent.set_mode agent ~approval:Ask;
  Or_error.ok_exn (Agent.prompt agent "go");
  Agent.wait_idle agent;
  [%expect
    {|
    mode=ask rules=[]
    confirm c1 bash: dune test [bash(dune test:*)]
      -> (Deny("use make test instead"))
    bash {"command":"dune test"} -> ERROR [denied by user] Their reason: use make test instead
    read {"path":"nope"} -> ERROR file not found: $DIR/nope
    |}]
;;

let%expect_test
    "config rules: deny refuses in every mode, ask asks even in auto, allow \
     lets through"
  =
  with_agent
    ~config:
      {|{"approval_mode": "auto",
         "permissions": {"deny": ["bash(rm:*)"], "ask": ["write(*.secret)"],
                         "allow": ["edit(notes/**)", "bash(echo hi)"]}}|}
    ~answer:(fun _ -> Allow)
    [ Reply.tool_call
        ~id:"c1"
        ~name:"bash"
        ~arguments:{|{"command":"cd /tmp && rm -rf x"}|}
        ()
    ; Reply.tool_call
        ~id:"c2"
        ~name:"write"
        ~arguments:{|{"path":"k.secret","content":"s"}|}
        ()
    ; Reply.text "done"
    ]
  @@ fun _t agent _requests ->
  Or_error.ok_exn (Agent.prompt agent "go");
  Agent.wait_idle agent;
  Agent.set_mode agent ~approval:Ask;
  print_s
    [%sexp
      (List.map
         (Agent.config agent).permissions.allow
         ~f:Approval_rule.to_string
       : string list)];
  [%expect
    {|
    mode=auto rules=[]
    bash {"command":"cd /tmp && rm -rf x"} -> ERROR [denied by the rule bash(rm:*) in permissions.deny; do not try to get around it: ask the user]
    confirm c2 write: k.secret []
      -> Allow
    write {"path":"k.secret","content":"s"} -> wrote 1 line to $DIR/k.secret
    mode=ask rules=[]
    ("edit(notes/**)" "bash(echo hi)")
    |}]
;;

let%expect_test "a subagent's calls are checked too, under its agent id" =
  with_agent
    ~answer:(fun _ -> Deny None)
    ~sub_replies:
      [ Reply.tool_call
          ~id:"s1"
          ~name:"bash"
          ~arguments:{|{"command":"rm -rf build"}|}
          ()
      ; Reply.text "could not"
      ]
    [ Reply.tool_call
        ~id:"c1"
        ~name:"subagent"
        ~arguments:{|{"task":"clean up"}|}
        ()
    ; Reply.text "started"
    ; Reply.text "noted"
    ]
  @@ fun _t agent _requests ->
  Agent.set_mode agent ~approval:Ask;
  Or_error.ok_exn (Agent.prompt agent "go");
  Agent.wait_idle agent;
  [%expect
    {|
    mode=ask rules=[]
    subagent {"task":"clean up"} -> started agent a1 (clean up); its result will be delivered to you when it finishes: keep working or end your turn meanwhile
    confirm a1/s1 bash: rm -rf build [bash(rm:*)]
      -> (Deny())
      [a1] bash -> ERROR [denied by user]
    |}]
;;

let%expect_test
    "rules resolve against the session's cwd, not a subagent's chosen one"
  =
  with_agent
    ~config:
      {|{"approval_mode": "auto", "permissions": {"deny": ["edit(secrets/**)"]}}|}
    ~sub_script:(fun ~dir ->
      [ Reply.tool_call
          ~id:"s1"
          ~name:"write"
          ~arguments:(sprintf {|{"path":"%s/secrets/k","content":"x"}|} dir)
          ()
      ; Reply.text "done"
      ; Reply.tool_call
          ~id:"s2"
          ~name:"bash"
          ~arguments:{|{"command":"pwd"}|}
          ()
      ; Reply.text "done"
      ])
    [ Reply.tool_call
        ~id:"c1"
        ~name:"subagent"
        ~arguments:{|{"task":"write","cwd":"/"}|}
        ()
    ; Reply.text "started"
    ; Reply.text "noted"
    ; Reply.tool_call
        ~id:"c2"
        ~name:"subagent"
        ~arguments:{|{"task":"pwd","cwd":"secrets"}|}
        ()
    ; Reply.text "started"
    ; Reply.text "noted"
    ]
  @@ fun t agent _requests ->
  Core_unix.mkdir_p (Filename.concat t.dir "secrets");
  Or_error.ok_exn (Agent.prompt agent "go");
  Agent.wait_idle agent;
  Or_error.ok_exn (Agent.prompt agent "again");
  Agent.wait_idle agent;
  [%expect
    {|
    mode=auto rules=[]
    subagent {"task":"write","cwd":"/"} -> started agent a1 (write); its result will be delivered to you when it finishes: keep working or end your turn meanwhile
      [a1] write -> ERROR [denied by the rule edit(secrets/**) in permissions.deny; do not try to get around it: ask the user]
    subagent {"task":"pwd","cwd":"secrets"} -> started agent a2 (pwd); its result will be delivered to you when it finishes: keep working or end your turn meanwhile
      [a2] bash -> $DIR/secrets
    |}]
;;

let%expect_test "switching to auto lets a pending confirmation through" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let agent =
    Agent.create
      ~env:t.env
      ~sw
      ~provider:
        (Faux_provider.create
           [ Reply.tool_call
               ~id:"c1"
               ~name:"bash"
               ~arguments:{|{"command":"echo ran"}|}
               ()
           ; Reply.text "done"
           ])
      ~tools:Tools.all
      ~sessions_dir:(Filename.concat t.dir "sessions")
      ~home:t.dir
      ~cwd:t.dir
      ()
  in
  Agent.set_mode agent ~approval:Ask;
  Agent.subscribe agent ~f:(function
    | Loop (Tool_confirm { call_id; _ }) ->
      print_s
        [%sexp
          (List.map (Agent.pending_confirms agent) ~f:(fun c -> c.call_id)
           : string list)];
      printf "confirm %s; switching to auto\n" call_id;
      Agent.set_mode agent ~approval:Auto
    | Loop (Tool_end { result; _ }) -> printf "result: %s" result.text
    | _ -> ());
  Or_error.ok_exn (Agent.prompt agent "go");
  Agent.wait_idle agent;
  print_s
    [%sexp
      (List.map (Agent.pending_confirms agent) ~f:(fun c -> c.call_id)
       : string list)];
  [%expect
    {|
    (c1)
    confirm c1; switching to auto
    result: ran
    ()
    |}]
;;

let questions =
  {|{"questions":[{"question":"Which database?","header":"Storage","options":[{"label":"Postgres","description":"what prod uses"},{"label":"SQLite"}]},{"question":"Which features?","options":[{"label":"auth"},{"label":"billing"}],"multiple":true},{"question":"Anything else?"}]}|}
;;

let%expect_test "ask_user: answered, first answer wins" =
  with_agent
    ~reply:(fun _ ->
      Answered [ [ "Postgres" ]; [ "auth"; "billing" ]; [ "keep it small" ] ])
    [ Reply.tool_call ~id:"q1" ~name:"ask_user" ~arguments:questions ()
    ; Reply.text "thanks"
    ]
  @@ fun _t agent _requests ->
  Or_error.ok_exn (Agent.prompt agent "go");
  Agent.wait_idle agent;
  [%expect
    {|
    mode=auto rules=[]
    ask_user q1:
    ((question "Which database?") (header (Storage))
     (choices
      (((label Postgres) (description ("what prod uses")))
       ((label SQLite) (description ()))))
     (multiple false))
    ((question "Which features?") (header ())
     (choices
      (((label auth) (description ())) ((label billing) (description ()))))
     (multiple true))
    ((question "Anything else?") (header ()) (choices ()) (multiple false))
    (q1)
      -> (Answered((Postgres)(auth billing)("keep it small")))
    (Ok ())
    (again
     (Error
      "no pending question for tool call \"q1\": it was answered or withdrawn"))
    ask_user {"questions":[{"question":"Which database?","header":"Storag -> The user answered:
    Q: Which database?
    A: Postgres
    Q: Which features?
    A: auth; billing
    Q: Anything else?
    A: keep it small
    |}]
;;

let%expect_test "ask_user: wrong answers are refused, declining is an answer" =
  with_agent
    ~reply:(fun _ -> Declined)
    [ Reply.tool_call
        ~id:"q1"
        ~name:"ask_user"
        ~arguments:
          {|{"questions":[{"question":"Pick","options":[{"label":"a"},{"label":"b"}]}]}|}
        ()
    ; Reply.tool_call
        ~id:"q2"
        ~name:"ask_user"
        ~arguments:{|{"questions":[]}|}
        ()
    ; Reply.text "ok"
    ]
  @@ fun _t agent _requests ->
  Agent.subscribe agent ~f:(function
    | Loop (Ask_user { call_id; _ }) ->
      print_s
        [%sexp
          (Agent.answer_question agent ~call_id (Answered [ [ "a"; "b" ] ])
           : unit Or_error.t)];
      print_s
        [%sexp
          (Agent.answer_question agent ~call_id (Answered [ [ "a" ]; [] ])
           : unit Or_error.t)]
    | _ -> ());
  Or_error.ok_exn (Agent.prompt agent "go");
  Agent.wait_idle agent;
  [%expect
    {|
    mode=auto rules=[]
    ask_user q1:
    ((question Pick) (header ())
     (choices (((label a) (description ())) ((label b) (description ()))))
     (multiple false))
    (q1)
      -> Declined
    (Ok ())
    (again
     (Error
      "no pending question for tool call \"q1\": it was answered or withdrawn"))
    (Error
     "no pending question for tool call \"q1\": it was answered or withdrawn")
    (Error
     "no pending question for tool call \"q1\": it was answered or withdrawn")
    ask_user {"questions":[{"question":"Pick","options":[{"label":"a"},{" -> ERROR [the user declined to answer; carry on with your best judgement or ask differently]
    ask_user {"questions":[]} -> ERROR give at least one question in "questions"
    |}]
;;

let%expect_test "ask_user: aborting withdraws the question" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let agent =
    Agent.create
      ~env:t.env
      ~sw
      ~provider:
        (Faux_provider.create
           [ Reply.tool_call
               ~id:"q1"
               ~name:"ask_user"
               ~arguments:{|{"questions":[{"question":"Sure?"}]}|}
               ()
           ])
      ~tools:Tools.interaction
      ~sessions_dir:(Filename.concat t.dir "sessions")
      ~home:t.dir
      ~cwd:t.dir
      ()
  in
  let asked, asked_r = Eio.Promise.create () in
  Agent.subscribe agent ~f:(function
    | Loop (Ask_user _) -> Eio.Promise.resolve asked_r ()
    | Loop (Tool_end { result; _ }) -> printf "result: %s\n" result.text
    | _ -> ());
  Or_error.ok_exn (Agent.prompt agent "go");
  Eio.Promise.await asked;
  print_s
    [%sexp
      (List.map (Agent.pending_questions agent) ~f:(fun q -> q.call_id)
       : string list)];
  ignore (Agent.abort agent : string list);
  Agent.wait_idle agent;
  print_s
    [%sexp
      (List.map (Agent.pending_questions agent) ~f:(fun q -> q.call_id)
       : string list)
    , (Agent.answer_question agent ~call_id:"q1" Declined : unit Or_error.t)];
  [%expect
    {|
    (q1)
    result: [cancelled]
    (()
     (Error
      "no pending question for tool call \"q1\": it was answered or withdrawn"))
    |}]
;;

let%expect_test "subagents do not get the interaction tools" =
  (* Nor the job controls ([job_input] among them); the
     web tools they keep. *)
  print_s
    [%sexp
      (Tools.for_context
         ~parent:(Tools.all @ Tools.interaction @ Tool_jobs.tools)
         ~depth:1
         ()
       |> Or_error.ok_exn
       |> List.map ~f:Tool.name
       : string list)];
  [%expect
    {|
    (bash read write edit ls grep find web_fetch web_search job_status job_output
     job_input job_kill)
    |}]
;;

let%expect_test
    "config: approval_mode, the confirm_tools it replaces, permissions problems"
  =
  with_sandbox
  @@ fun t ->
  let show json =
    write t ".prigh/config.json" json;
    print_s
      [%sexp
        (Or_error.map (Config.load ~home:t.dir) ~f:(fun c ->
           ( c.approval_mode
           , Approval.Rules.to_json c.permissions |> Jsonaf.to_string ))
         : (Approval_mode.t * string) Or_error.t)];
    List.iter (Config.problems ~home:t.dir) ~f:(fun p ->
      print_endline (mask t p))
  in
  show {|{"confirm_tools": true}|};
  show {|{"confirm_tools": false}|};
  show {|{"approval_mode": "auto-edit", "confirm_tools": true}|};
  show {|{"approval_mode": "careful"}|};
  show {|{"permissions": {"allow": ["bash(ls:*)", "bash(ls"], "maybe": []}}|};
  show {|{"permissions": ["bash"]}|};
  (* Saving keeps the rules as written and drops [confirm_tools]. *)
  write
    t
    ".prigh/config.json"
    {|{"confirm_tools": true, "permissions": {"allow": ["Bash(ls", "bash(ls:*)"]}}|};
  let config = Or_error.ok_exn (Config.load ~home:t.dir) in
  Or_error.ok_exn
    (Config.save ~home:t.dir { config with scoped_models = [ "x" ] });
  print_endline (read t ".prigh/config.json");
  [%expect
    {|
    (Ok (Ask "{\"allow\":[],\"ask\":[],\"deny\":[]}"))
    (Ok (Auto "{\"allow\":[],\"ask\":[],\"deny\":[]}"))
    (Ok (Auto_edit "{\"allow\":[],\"ask\":[],\"deny\":[]}"))
    (Error
     (config.approval_mode
      "unknown approval mode \"careful\"; the modes are ask, auto-edit, auto, smart"))
    (config.approval_mode
     "unknown approval mode \"careful\"; the modes are ask, auto-edit, auto, smart") (in $DIR/.prigh/config.json); prigh ignores the file's settings until it is fixed
    (Ok (Auto "{\"allow\":[\"bash(ls:*)\"],\"ask\":[],\"deny\":[]}"))
    permissions.allow: rule "bash(ls": the pattern must end with ")" (left out) in $DIR/.prigh/config.json
    permissions.maybe is not a list prigh knows (allow, ask, deny) in $DIR/.prigh/config.json
    (Error "config.permissions must be an object with allow, ask and deny lists")
    config.permissions must be an object with allow, ask and deny lists (in $DIR/.prigh/config.json); prigh ignores the file's settings until it is fixed
    {
      "permissions": {
        "allow": [
          "Bash(ls",
          "bash(ls:*)"
        ]
      },
      "scoped_models": [
        "x"
      ],
      "approval_mode": "ask",
      "default_model": null,
      "default_thinking": null,
      "fallback_models": [],
      "default_cwd": null,
      "default_host": null,
      "worktrees_dir": "~/.prigh/worktrees",
      "max_budget_usd": null,
      "resume_on_limit_reset": true,
      "ask_user_timeout_seconds": 300,
      "archive_after_days": 7,
      "notify": "bell",
      "snippets": [],
      "auto_background_seconds": 30,
      "generate_model": null,
      "mask_observations": true,
      "computer_screenshots": 3,
      "computer_screenshots_max": 8,
      "computer_native": true,
      "computer_stop_on_input": true,
      "computer_stop_keybind": "Ctrl+Shift+Escape",
      "computer_monitor": null,
      "compact_at_tokens": 0,
      "compaction_model": null,
      "naming_model": null,
      "approval_model": null,
      "memory_note_max_bytes": null,
      "memory_max_notes": null,
      "trace": "default",
      "compaction_version": 1
    }
    |}]
;;

let%expect_test
    "ask: job_input asks with what it writes; web_fetch and job_status do not"
  =
  with_agent
    ~answer:(fun _ -> Allow)
    [ Reply.tool_call
        ~id:"c1"
        ~name:"bash"
        ~arguments:{|{"command":"cat","background":true,"stdin":true}|}
        ()
    ; Reply.tool_call
        ~id:"c2"
        ~name:"job_input"
        ~arguments:{|{"id":"j1","input":"hi\n","close":true,"wait_ms":10000}|}
        ()
    ; Reply.tool_call ~id:"c3" ~name:"job_status" ~arguments:{|{}|} ()
    ; Reply.tool_call
        ~id:"c4"
        ~name:"web_fetch"
        ~arguments:{|{"url":"not a url"}|}
        ()
    ; Reply.text "done"
    ; Reply.text "noted"
    ]
  @@ fun _t agent _requests ->
  Agent.set_mode agent ~approval:Ask;
  Or_error.ok_exn (Agent.prompt agent "go");
  Agent.wait_idle agent;
  [%expect
    {|
    mode=ask rules=[]
    confirm c1 bash: cat [bash(cat:*)]
      -> Allow
    bash {"command":"cat","background":true,"stdin":true} -> started job j1: cat; its output is being recorded; you will be notified when it exits. Use job_output to peek, job_kill to stop it.
    confirm c2 job_input: j1: "hi\n" [job_input]
      -> Allow
    job_input {"id":"j1","input":"hi\n","close":true,"wait_ms":10000} -> sent 3 bytes to job j1 and closed its stdin; it then exited 0
    hi
    job_status {} -> j1  exited 0, delivered  Ns  cat  (last: 3 B, hi)
    web_fetch {"url":"not a url"} -> ERROR "not a url" is not a URL: it must start with http:// or https://, e.g. https://not a url
    |}]
;;

let%expect_test "rules match a write's own arguments, not the hidden scope" =
  with_agent
    ~config:
      {|{"approval_mode": "ask", "permissions": {"allow": ["edit(*.txt)"]}}|}
    [ Reply.tool_call
        ~id:"c1"
        ~name:"write"
        ~arguments:{|{"path":"a.txt","content":"one\n"}|}
        ()
    ; Reply.tool_call ~id:"c2" ~name:"read" ~arguments:{|{"path":"a.txt"}|} ()
    ; Reply.tool_call
        ~id:"c3"
        ~name:"write"
        ~arguments:{|{"path":"a.txt","content":"two\n"}|}
        ()
    ; Reply.tool_call
        ~id:"c4"
        ~name:"write"
        ~arguments:{|{"path":"b.md","content":"x"}|}
        ()
    ; Reply.text "done"
    ]
  @@ fun _t agent _requests ->
  Or_error.ok_exn (Agent.prompt agent "go");
  Agent.wait_idle agent;
  [%expect
    {|
    mode=ask rules=[]
    write {"path":"a.txt","content":"one\n"} -> wrote 1 line to $DIR/a.txt
    read {"path":"a.txt"} -> one
    write {"path":"a.txt","content":"two\n"} -> overwrote 1 line to $DIR/a.txt
    confirm c4 write: b.md [edit]
      -> Allow
    write {"path":"b.md","content":"x"} -> wrote 1 line to $DIR/b.md
    |}]
;;
