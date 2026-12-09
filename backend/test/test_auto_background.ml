open! Core
open! Prigh
open Tool_test_helpers
module Reply = Faux_provider.Reply
module Gates = Routed_provider.Gates
module Json = Jsonaf

(* Foreground [bash] calls of the main agent that run past
   [auto_background_seconds] become jobs. *)

let message_line = Test_background_subagents.message_line
let print_messages = Test_background_subagents.print_messages
let eventually = Test_tool_host.eventually
let gated = Test_background_jobs.gated
let open_gate = Test_background_jobs.open_gate
let clean = Test_background_jobs.clean
let summaries = Test_background_jobs.summaries

let config ~seconds =
  sprintf {|{"auto_background_seconds": %s}|} (Float.to_string seconds)
;;

let log_events t agent =
  let last_state = ref "" in
  Agent.subscribe agent ~f:(fun (event : Agent.Event.t) ->
    match event with
    | Loop Agent_start -> print_endline "agent_start"
    | Loop (Agent_end _) -> print_endline "agent_end"
    | Loop (Tool_output { call_id; chunk }) ->
      printf "tool_output %s: %s\n" call_id (String.strip chunk)
    | Loop (Message_end m) -> print_endline (clean t (message_line m))
    | State_changed s ->
      let line =
        sprintf
          "state: running=%b subagents=[%s] jobs=[%s]"
          s.running
          (summaries s.subagents)
          (summaries s.jobs)
      in
      if not (String.equal line !last_state)
      then (
        last_state := line;
        print_endline line)
    | _ -> ())
;;

let with_agent
      ?(seconds = 1.)
      ?(extra_tools = [])
      ?before
      ?session
      ?(log = true)
      ~main
      children
      f
  =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  write t ".prigh/config.json" (config ~seconds);
  let provider = Routed_provider.create ?before ~main children in
  let agent =
    Agent.create
      ~env:t.env
      ~sw
      ~provider
      ~tools:(Test_background_jobs.tools ~provider @ extra_tools)
      ~sessions_dir:(Filename.concat t.dir "sessions")
      ~home:t.dir
      ?session
      ~cwd:t.dir
      ()
  in
  if log then log_events t agent;
  f t agent
;;

let bash ~id command =
  Reply.tool_call
    ~id
    ~name:"bash"
    ~arguments:(Json.to_string (`Object [ "command", `String command ]))
    ()
;;

let call ~id name arguments = Reply.tool_call ~id ~name ~arguments ()

let%expect_test
    "the main agent ends its turn with a subagent and a job running; each \
     report wakes it"
  =
  let gates = Gates.create () in
  Gates.hold gates "look";
  with_agent
    ~before:(Gates.before gates)
    ~main:
      [ Reply.tool_calls
          [ "c1", "subagent", {|{"task":"look"}|}
          ; ( "c2"
            , "bash"
            , Json.to_string
                (`Object
                    [ "command", `String (gated "echo built")
                    ; "background", `True
                    ]) )
          ]
        (* A habit from sessions that had it: an unknown tool now. *)
      ; call ~id:"w1" "job_wait" "{}"
      ; Reply.text "ending my turn"
      ; Reply.text "a1 in"
      ; Reply.text "j1 in"
      ]
    [ "look", [ Reply.text "child report" ] ]
  @@ fun t agent ->
  Or_error.ok_exn (Agent.prompt agent "go");
  Test_background_subagents.wait_turn agent;
  print_endline "--- turn over";
  Gates.release gates "look";
  ignore
    (eventually t (fun () -> not (Agent.has_running_subagents agent)) : bool);
  open_gate t;
  Agent.wait_idle agent;
  [%expect
    {|
    state: running=true subagents=[] jobs=[]
    agent_start
    user: [Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).] |  | go
    assistant:  subagent{"task":"look"} bash{"command":"while [ ! -f gate ]; do sleep 0.02; done; echo built","background":true}
    state: running=true subagents=[a1 running] jobs=[]
    tool_result subagent: started agent a1 (look); its result will be delivered to you when it finishes: keep working or end your turn meanwhile
    state: running=true subagents=[a1 running] jobs=[j1 running]
    tool_result bash: started job j1: while [ ! -f gate ]; do sleep 0.02; done; echo built; its output is being recorded; you will be notified when it exits. Use job_output to peek, job_kill to stop it.
    assistant:  job_wait{}
    tool_result job_wait: unknown tool "job_wait"
    assistant: ending my turn
    agent_end
    state: running=false subagents=[a1 running] jobs=[j1 running]
    --- turn over
    state: running=true subagents=[] jobs=[j1 running]
    agent_start
    user: [subagent a1 finished] look | child report | [subagent: 1 turns, 10 in / 5 out tokens, $0.0000]
    assistant: a1 in
    agent_end
    state: running=false subagents=[] jobs=[j1 running]
    state: running=true subagents=[] jobs=[]
    agent_start
    user: [job j1 exited 0] while [ ! -f gate ]; do sleep 0.02; done; echo built | built
    assistant: j1 in
    agent_end
    state: running=false subagents=[] jobs=[]
    |}];
  print_messages
    (List.drop_while (Agent.messages agent) ~f:(function
       | Assistant a ->
         not (String.equal (Message.Assistant.text a) "ending my turn")
       | _ -> true));
  [%expect
    {|
    --- messages
    assistant: ending my turn
    user: [subagent a1 finished] look | child report | [subagent: 1 turns, 10 in / 5 out tokens, $0.0000]
    assistant: a1 in
    user: [job j1 exited 0] while [ ! -f gate ]; do sleep 0.02; done; echo built | built
    assistant: j1 in
    |}]
;;

let%expect_test
    "a foreground command still running after the limit becomes a job; its \
     report comes once"
  =
  with_agent
    ~seconds:0.5
    ~main:
      [ bash ~id:"c1" "echo quick"
      ; bash ~id:"c2" ("echo before; " ^ gated "echo after; seq 1 3; exit 2")
      ; Reply.text "moved on"
      ; Reply.text "it exited 2"
      ]
    []
  @@ fun t agent ->
  Or_error.ok_exn (Agent.prompt agent "build it");
  Test_background_subagents.wait_turn agent;
  print_endline "--- turn over";
  open_gate t;
  Agent.wait_idle agent;
  print_endline
    (clean t (Or_error.ok_exn (Agent.job_output agent ~job_id:"j1" ~lines:10)));
  print_messages (Agent.messages agent);
  [%expect
    {|
    state: running=true subagents=[] jobs=[]
    agent_start
    user: [Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).] |  | build it
    assistant:  bash{"command":"echo quick"}
    tool_output c1: quick
    tool_result bash: quick
    assistant:  bash{"command":"echo before; while [ ! -f gate ]; do sleep 0.02; done; echo after; seq 1 3; exit 2"}
    tool_output c2: before
    state: running=true subagents=[] jobs=[j1 running]
    tool_result bash: still running after 0.Ns, so it was moved to the background as job j1 (not restarted: it keeps running). Output so far: | before | Its report ([job j1 exited ...] and its last lines) is delivered to you when it exits (it is killed if still running Ns after it started): keep working on something else or end your turn. job_output shows more output, job_kill stops it.
    assistant: moved on
    agent_end
    state: running=false subagents=[] jobs=[j1 running]
    --- turn over
    state: running=true subagents=[] jobs=[]
    agent_start
    user: [job j1 exited 2] echo before; while [ ! -f gate ]; do sleep 0.02; done; echo… | before | after | 1 | 2 | 3
    assistant: it exited 2
    agent_end
    state: running=false subagents=[] jobs=[]
    [job j1 exited 2 after Ns, 19 bytes; lines 1-5 of 5] echo before; while [ ! -f gate ]; do sleep 0.02; done; echo…
    before
    after
    1
    2
    3
    --- messages
    user: [Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).] |  | build it
    assistant:  bash{"command":"echo quick"}
    tool_result bash: quick
    assistant:  bash{"command":"echo before; while [ ! -f gate ]; do sleep 0.02; done; echo after; seq 1 3; exit 2"}
    tool_result bash: still running after 0.5s, so it was moved to the background as job j1 (not restarted: it keeps running). Output so far: | before | Its report ([job j1 exited ...] and its last lines) is delivered to you when it exits (it is killed if still running 3600s after it started): keep working on something else or end your turn. job_output shows more output, job_kill stops it.
    assistant: moved on
    user: [job j1 exited 2] echo before; while [ ! -f gate ]; do sleep 0.02; done; echo… | before | after | 1 | 2 | 3
    assistant: it exited 2
    |}]
;;

let%expect_test
    "a subagent's foreground command becomes its job; the report wakes it"
  =
  with_agent
    ~seconds:0.2
    ~main:
      [ call ~id:"c1" "subagent" {|{"task":"build"}|}
      ; Reply.text "waiting"
      ; Reply.text "a1 in"
      ]
    [ ( "build"
      , [ (* Its own timeout is kept once it is a job. *)
          call
            ~id:"b1"
            "bash"
            (Json.to_string
               (`Object
                   [ "command", `String ("echo before; " ^ gated "echo after")
                   ; "timeout", `Number "7200"
                   ]))
        ; Reply.text "it is a job now"
        ; Reply.text "built"
        ] )
    ]
  @@ fun t agent ->
  Or_error.ok_exn (Agent.prompt agent "go");
  Test_background_subagents.wait_turn agent;
  print_endline "--- main turn over";
  let a1 () =
    List.map
      (snd (Option.value_exn (Agent.subagent agent "a1")))
      ~f:(fun (m : Timed_message.t) -> m.message)
  in
  (* It ended its turn with its command moved, and waits for the report. *)
  ignore (eventually t (fun () -> List.length (a1 ()) >= 4) : bool);
  open_gate t;
  Agent.wait_idle agent;
  print_messages (a1 ());
  [%expect
    {|
    state: running=true subagents=[] jobs=[]
    agent_start
    user: [Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).] |  | go
    assistant:  subagent{"task":"build"}
    state: running=true subagents=[a1 running] jobs=[]
    tool_result subagent: started agent a1 (build); its result will be delivered to you when it finishes: keep working or end your turn meanwhile
    assistant: waiting
    agent_end
    state: running=false subagents=[a1 running] jobs=[]
    --- main turn over
    state: running=true subagents=[] jobs=[]
    agent_start
    user: [subagent a1 finished] build | built | [subagent: 3 turns, 40 in / 18 out tokens, $0.0000]
    assistant: a1 in
    agent_end
    state: running=false subagents=[] jobs=[]
    --- messages
    user: build
    assistant:  bash{"command":"echo before; while [ ! -f gate ]; do sleep 0.02; done; echo after","timeout":7200}
    tool_result bash: still running after 0.2s, so it was moved to the background as job j1 (not restarted: it keeps running). Output so far: | before | Its report ([job j1 exited ...] and its last lines) is delivered to you when it exits (it is killed if still running 7200s after it started): keep working on something else or end your turn. job_output shows more output, job_kill stops it.
    assistant: it is a job now
    user: [job j1 exited 0] echo before; while [ ! -f gate ]; do sleep 0.02; done; echo… | before | after
    assistant: built
    |}]
;;

let%expect_test
    "a foreground call never blocks past 4m50s, nor past an MCP caller's limit"
  =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let foreground = `Object [ "command", `String "make" ] in
  let after ?wait_limit setting =
    let background =
      Background_tasks.create
        ~env:t.env
        ~sw
        ~first_subagent_id:1
        ~first_job_id:1
        ()
    in
    Background_tasks.connect
      background
      ~auto_background:(fun () -> setting)
      ~emit:ignore
      ~on_change:ignore;
    let context =
      Tool.Context.create ~background ?wait_limit ~env:t.env ~cwd:t.dir ()
    in
    ( Tool_bash.auto_background context foreground
    , Tool_bash.unmovable_arguments context foreground |> Json.to_string )
  in
  let show ?wait_limit setting =
    print_s
      [%sexp
        (setting : float option)
      , (wait_limit : float option)
      , (after ?wait_limit setting : float option * string)]
  in
  show (Some 30.);
  show (Some 999.);
  show None;
  show ~wait_limit:Injected_tools.wait_limit None;
  show ~wait_limit:Injected_tools.wait_limit (Some 30.);
  [%expect
    {|
    ((30) () ((30) "{\"command\":\"make\",\"timeout\":290}"))
    ((999) () ((290) "{\"command\":\"make\",\"timeout\":290}"))
    (() () ((290) "{\"command\":\"make\",\"timeout\":290}"))
    (() (150) ((150) "{\"command\":\"make\",\"timeout\":150}"))
    ((30) (150) ((30) "{\"command\":\"make\",\"timeout\":150}"))
    |}];
  (* Where nothing can move it (on_host), its timeout is cut to 4m50s
     instead. *)
  let context = Tool.Context.create ~env:t.env ~cwd:t.dir () in
  print_s [%sexp (Tool_bash.auto_background context foreground : float option)];
  List.iter
    [ foreground
    ; `Object [ "command", `String "make"; "timeout", `Number "60" ]
    ]
    ~f:(fun args ->
      print_endline
        (Json.to_string (Tool_bash.unmovable_arguments context args)));
  (* How long a silent host is waited for: the timeout (600s by default,
     none for a job) and a grace. *)
  List.iter
    [ {|{"command":"make"}|}
    ; {|{"command":"make","timeout":7200}|}
    ; {|{"command":"make","background":true}|}
    ; {|{"command":"make","timeout":"60"}|}
    ]
    ~f:(fun args ->
      print_s
        [%sexp
          (args : string)
        , (Tool_bash.host_deadline (Json.of_string args) : float option)]);
  [%expect {|
    ()
    {"command":"make","timeout":290}
    {"command":"make","timeout":60}
    ("{\"command\":\"make\"}" (630))
    ("{\"command\":\"make\",\"timeout\":7200}" (7230))
    ("{\"command\":\"make\",\"background\":true}" ())
    ("{\"command\":\"make\",\"timeout\":\"60\"}" (630))
    |}];
  (* Timeouts are whole seconds, from 1 to 30 days. *)
  List.iter
    [ "0"; "-5"; "10.5"; {|"60"|}; "1e300"; "1e7"; "60.0" ]
    ~f:(fun timeout ->
      printf "%s: " timeout;
      Tool_test_helpers.run
        t
        Tool_bash.tool
        (sprintf {|{"command":"echo ok","timeout":%s}|} timeout));
  [%expect
    {|
    0: ERROR: invalid arguments: argument "timeout" must be from 1 to 2592000 (seconds)
    -5: ERROR: invalid arguments: argument "timeout" must be from 1 to 2592000 (seconds)
    10.5: ERROR: invalid arguments: argument "timeout" must be an integer
    "60": ERROR: invalid arguments: argument "timeout" must be an integer
    1e300: ERROR: invalid arguments: argument "timeout" is out of range
    1e7: ERROR: invalid arguments: argument "timeout" must be from 1 to 2592000 (seconds)
    60.0: ok
    |}]
;;
