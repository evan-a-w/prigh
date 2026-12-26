open! Core
open! Prigh
module E = Adapter_event
module Json = Jsonaf

(* Feeds [events] to a recorder and prints what it emits (as
   [Test_agent_loop.show_event] does, without the deltas of a stream when
   [deltas] is false), its notices, and the messages the run added. *)
let run ?(deltas = true) ?(approvals = []) ?model events =
  let recorder =
    Composer_recorder.create
      ~adapter:"codex"
      ~model
      ~cwd:"/work"
      ~emit:(fun e ->
        match e with
        | Message_update _ when not deltas -> ()
        | e -> print_endline (Test_agent_loop.show_event e))
      ~notice:(fun n -> print_endline ("notice: " ^ n))
      ~prompts:[ Message.user "do it" ]
  in
  List.iter approvals ~f:(fun (tool_id, refusal) ->
    Composer_recorder.note_refusal recorder ~tool_id refusal);
  List.iter events ~f:(Composer_recorder.feed recorder);
  let added = Composer_recorder.finish recorder in
  print_endline "--- messages";
  List.iter added ~f:(fun m -> print_s [%sexp (m : Message.t)]);
  print_s
    [%message
      ""
        ~stop:(Composer_recorder.stop recorder : E.Stop.t option)
        ~thread:(Composer_recorder.thread_id recorder : string option)
        ~cost_usd:(Composer_recorder.cost_usd recorder : float)
        ~context:(Composer_recorder.context recorder : Context_size.t)
        ~last_input:(Composer_recorder.last_input recorder : int option)
        ~compacted:(Composer_recorder.compacted recorder : bool)]
;;

let usage ?cost_usd input output =
  E.Usage
    { usage = { Usage.input; output; cache_read = 0 }
    ; scope = Request
    ; cost_usd
    ; context_tokens = Some (input + output)
    ; context_window = Some 200_000
    }
;;

let tool ?parent ?(kind = E.Tool_kind.Command) ~native_name id input =
  E.Tool_start { id; kind; native_name; title = native_name; input; parent }
;;

let done_ = E.Turn_end { turn_id = Some "t1"; stop = Done }

let%expect_test "a text turn" =
  run
    ~model:"gpt-5.5"
    [ Thread_started { thread_id = "th1"; model = None }
    ; Turn_started { turn_id = "t1" }
    ; Text_delta { item = "m1"; text = "Hel" }
    ; Text_delta { item = "m1"; text = "lo" }
    ; Text_done { item = "m1"; text = "Hello!" }
    ; usage ~cost_usd:0.01 10 5
    ; done_
    ];
  [%expect
    {|
    agent_start
    message_start user "do it"
    message_end
    turn_start
    agent_waiting Codex
    message_start assistant
      update (Text_delta Hel)
      update (Text_delta lo)
      update (Text_delta !)
    message_end assistant "Hello!"
    turn_end stop=End_turn tool_results=0
    agent_end (2 new messages)
    --- messages
    (User ((text "do it")))
    (Assistant
     ((content ((Text Hello!))) (stop_reason End_turn)
      (usage ((input 10) (output 5) (cache_read 0))) (model codex/gpt-5.5)))
    ((stop (Done)) (thread (th1)) (cost_usd 0.01)
     (context ((tokens (15)) (window (200000)))) (last_input (10))
     (compacted false))
    |}]
;;

let%expect_test "thinking, then a command with streamed output, then text" =
  run
    [ Thread_started { thread_id = "th1"; model = Some "gpt-5.5" }
    ; Turn_started { turn_id = "t1" }
    ; Thinking_delta { item = "r1"; text = "Let me look." }
    ; Text_delta { item = "m1"; text = "Listing." }
    ; tool
        ~native_name:"commandExecution"
        "c1"
        (`Object [ "command", `String "ls" ])
    ; Tool_update { id = "c1"; output = "a\n" }
    ; Tool_update { id = "c1"; output = "b\n" }
    ; Tool_end { id = "c1"; ok = true; output = ""; changes = []; images = [] }
    ; Text_delta { item = "m2"; text = "Two files." }
    ; usage 30 8
    ; done_
    ];
  [%expect
    {|
    agent_start
    message_start user "do it"
    message_end
    turn_start
    agent_waiting Codex
    message_start assistant
      update (Thinking_delta"Let me look.")
      update (Text_delta Listing.)
      update (Tool_call_start(index 0)(id c1)(name bash))
      update (Tool_call_delta(index 0)(arguments"{\"command\":\"ls\"}"))
    message_end assistant "Listing."
    tool_start bash {"command":"ls"}
      tool_output "a\n"
      tool_output "b\n"
    tool_end "a\nb\n"
    message_start tool_result c1
    message_end
    turn_end stop=Tool_use tool_results=1
    agent_waiting Codex
    turn_start
    agent_waiting Codex
    message_start assistant
      update (Text_delta"Two files.")
    message_end assistant "Two files."
    turn_end stop=End_turn tool_results=0
    agent_end (4 new messages)
    --- messages
    (User ((text "do it")))
    (Assistant
     ((content
       ((Thinking ((text "Let me look.") (signature ()))) (Text Listing.)
        (Tool_call ((id c1) (name bash) (arguments "{\"command\":\"ls\"}")))))
      (stop_reason Tool_use) (usage ((input 0) (output 0) (cache_read 0)))
      (model codex/gpt-5.5)))
    (Tool_result
     ((tool_call_id c1) (tool_name bash) (text  "a\
                                               \nb\
                                               \n") (is_error false)))
    (Assistant
     ((content ((Text "Two files."))) (stop_reason End_turn)
      (usage ((input 30) (output 8) (cache_read 0))) (model codex/gpt-5.5)))
    ((stop (Done)) (thread (th1)) (cost_usd 0)
     (context ((tokens (38)) (window (200000)))) (last_input (30))
     (compacted false))
    |}]
;;

let diff = "--- a/hello.txt\n+++ b/hello.txt\n@@ -1 +1 @@\n-hi\n+hello\n"

let%expect_test "file changes: one edit, then several files" =
  run
    ~deltas:false
    [ tool
        ~kind:File_change
        ~native_name:"Edit"
        "e1"
        (`Object
            [ "file_path", `String "hello.txt"
            ; "old_string", `String "hi"
            ; "new_string", `String "hello"
            ])
    ; Tool_end
        { id = "e1"
        ; ok = true
        ; output = "The file was updated."
        ; changes =
            [ { path = "hello.txt"; kind = Update { move_to = None }; diff } ]
        ; images = []
        }
    ; tool
        ~kind:File_change
        ~native_name:"fileChange"
        "f1"
        (`Object
            [ ( "changes"
              , `Array
                  [ `Object
                      [ "path", `String "hello.txt"
                      ; ( "kind"
                        , `Object
                            [ "type", `String "update"; "move_path", `Null ] )
                      ; "diff", `String diff
                      ]
                  ; `Object
                      [ "path", `String "new.txt"
                      ; "kind", `Object [ "type", `String "add" ]
                      ; "diff", `String "fresh\n"
                      ]
                  ; `Object
                      [ "path", `String "old.txt"
                      ; "kind", `Object [ "type", `String "delete" ]
                      ; "diff", `String ""
                      ]
                  ] )
            ])
    ; Tool_end
        { id = "f1"
        ; ok = true
        ; output = ""
        ; changes =
            [ { path = "hello.txt"; kind = Update { move_to = None }; diff }
            ; { path = "new.txt"; kind = Add; diff = "" }
            ; { path = "old.txt"; kind = Delete; diff = "" }
            ]
        ; images = []
        }
    ; done_
    ];
  [%expect
    {|
    agent_start
    message_start user "do it"
    message_end
    turn_start
    agent_waiting Codex
    message_start assistant
    message_end assistant ""
    tool_start edit {"path":"hello.txt","edits":[{"old_text":"hi","new_text":"hello"}]}
    tool_end "--- a/hello.txt\n+++ b/hello.txt\n@@ -1 +1 @@\n-hi\n+hello\n"
    message_start tool_result e1
    message_end
    turn_end stop=Tool_use tool_results=1
    turn_start
    agent_waiting Codex
    message_start assistant
    message_end assistant ""
    tool_start apply_patch {"input":"*** Begin Patch\n*** Update File: hello.txt\n@@\n-hi\n+hello\n*** Add File: new.txt\n+fresh\n*** Delete File: old.txt\n*** End Patch\n"}
    tool_end "Success. Updated the following files:\nM hello.txt\nA new.txt\nD old.txt\n\n--- a/hello.txt\n+++ b/hello.txt\n@@ -1 +1 @@\n-hi\n+hello\n"
    message_start tool_result f1
    message_end
    turn_end stop=Tool_use tool_results=1
    agent_end (5 new messages)
    --- messages
    (User ((text "do it")))
    (Assistant
     ((content
       ((Tool_call
         ((id e1) (name edit)
          (arguments
           "{\"path\":\"hello.txt\",\"edits\":[{\"old_text\":\"hi\",\"new_text\":\"hello\"}]}")))))
      (stop_reason Tool_use) (usage ((input 0) (output 0) (cache_read 0)))
      (model codex/default)))
    (Tool_result
     ((tool_call_id e1) (tool_name edit)
      (text  "--- a/hello.txt\
            \n+++ b/hello.txt\
            \n@@ -1 +1 @@\
            \n-hi\
            \n+hello\
            \n")
      (is_error false)))
    (Assistant
     ((content
       ((Tool_call
         ((id f1) (name apply_patch)
          (arguments
           "{\"input\":\"*** Begin Patch\\n*** Update File: hello.txt\\n@@\\n-hi\\n+hello\\n*** Add File: new.txt\\n+fresh\\n*** Delete File: old.txt\\n*** End Patch\\n\"}")))))
      (stop_reason Tool_use) (usage ((input 0) (output 0) (cache_read 0)))
      (model codex/default)))
    (Tool_result
     ((tool_call_id f1) (tool_name apply_patch)
      (text
        "Success. Updated the following files:\
       \nM hello.txt\
       \nA new.txt\
       \nD old.txt\
       \n\
       \n--- a/hello.txt\
       \n+++ b/hello.txt\
       \n@@ -1 +1 @@\
       \n-hi\
       \n+hello\
       \n")
      (is_error false)))
    ((stop (Done)) (thread ()) (cost_usd 0) (context ((tokens ()) (window ())))
     (last_input ()) (compacted false))
    |}]
;;

let%expect_test "canonical tools" =
  let show kind native_name input =
    let t =
      Canonical_tool.of_start ~kind ~native_name ~input:(Json.of_string input)
    in
    printf "%-16s -> %s %s\n" native_name t.name (Json.to_string t.arguments)
  in
  show Command "Bash" {|{"command":"ls -la","description":"list"}|};
  show Command "commandExecution" {|{"command":["bash","-lc","ls"]}|};
  show Command "commandExecution" {|{"command":"/bin/bash -lc 'ls -la'"}|};
  show Command "commandExecution" {|{"command":"bash -c 'echo '\\''hi'\\'''"}|};
  show Command "commandExecution" {|{"command":"/bin/bash -lc 'ls'; rm x"}|};
  show Command "commandExecution" {|{"command":"bash -lc \"echo $HOME\""}|};
  show Read "Read" {|{"file_path":"/a/b.ml","offset":3,"limit":10}|};
  show Search "Grep" {|{"pattern":"foo","path":"src"}|};
  show Search "Glob" {|{"pattern":"**/*.ml"}|};
  show Web_search "WebSearch" {|{"query":"ocaml"}|};
  show Web_search "WebFetch" {|{"url":"https://x.org","prompt":"p"}|};
  show Web_search "webSearch" {|{"url":"https://x.org/a"}|};
  show Search "grep_search" {|{"Query":"foo","SearchPath":"/w"}|};
  show Search "find_by_name" {|{"Pattern":"*.ml","SearchDirectory":"/w"}|};
  show (Mcp { server = "prigh"; tool = "ask user" }) "mcp" {|{"q":1}|};
  show
    Todo
    "TodoWrite"
    {|{"todos":[{"content":"a","status":"completed"},{"content":"b","status":"in_progress"}]}|};
  show Subagent "Task" {|{"description":"look","prompt":"Find it"}|};
  show File_change "Write" {|{"file_path":"x.txt","content":"hi\n"}|};
  show (Other "exitPlanMode") "ExitPlanMode" {|{"plan":"do"}|};
  [%expect
    {|
    Bash             -> bash {"command":"ls -la"}
    commandExecution -> bash {"command":"ls"}
    commandExecution -> bash {"command":"ls -la"}
    commandExecution -> bash {"command":"echo 'hi'"}
    commandExecution -> bash {"command":"/bin/bash -lc 'ls'; rm x"}
    commandExecution -> bash {"command":"bash -lc \"echo $HOME\""}
    Read             -> read {"path":"/a/b.ml","offset":3,"limit":10}
    Grep             -> grep {"pattern":"foo","path":"src"}
    Glob             -> find {"pattern":"**/*.ml"}
    WebSearch        -> web_search {"query":"ocaml"}
    WebFetch         -> web_fetch {"url":"https://x.org"}
    webSearch        -> web_fetch {"url":"https://x.org/a"}
    grep_search      -> grep {"pattern":"foo","path":"/w"}
    find_by_name     -> find {"pattern":"*.ml","path":"/w"}
    mcp              -> mcp__prigh__ask_user {"q":1}
    TodoWrite        -> update_plan {"plan":[{"step":"a","status":"completed"},{"step":"b","status":"in_progress"}]}
    Task             -> subagent {"task":"Find it","name":"look"}
    Write            -> write {"path":"x.txt","content":"hi\n"}
    ExitPlanMode     -> ExitPlanMode {"plan":"do"}
    |}]
;;

let%expect_test "a plan is an update_plan call" =
  run
    ~deltas:false
    [ Plan
        { explanation = None
        ; steps =
            [ { step = "read"; status = Completed }
            ; { step = "write"; status = In_progress }
            ]
        }
    ; Text_delta { item = "m1"; text = "Working." }
    ; done_
    ];
  [%expect
    {|
    agent_start
    message_start user "do it"
    message_end
    turn_start
    agent_waiting Codex
    message_start assistant
    message_end assistant ""
    tool_start update_plan {"plan":[{"step":"read","status":"completed"},{"step":"write","status":"in_progress"}]}
    tool_end "Plan updated (1 of 2 steps completed)"
    message_start tool_result plan-1
    message_end
    turn_end stop=Tool_use tool_results=1
    turn_start
    agent_waiting Codex
    message_start assistant
    message_end assistant "Working."
    turn_end stop=End_turn tool_results=0
    agent_end (4 new messages)
    --- messages
    (User ((text "do it")))
    (Assistant
     ((content
       ((Tool_call
         ((id plan-1) (name update_plan)
          (arguments
           "{\"plan\":[{\"step\":\"read\",\"status\":\"completed\"},{\"step\":\"write\",\"status\":\"in_progress\"}]}")))))
      (stop_reason Tool_use) (usage ((input 0) (output 0) (cache_read 0)))
      (model codex/default)))
    (Tool_result
     ((tool_call_id plan-1) (tool_name update_plan)
      (text "Plan updated (1 of 2 steps completed)") (is_error false)))
    (Assistant
     ((content ((Text Working.))) (stop_reason End_turn)
      (usage ((input 0) (output 0) (cache_read 0))) (model codex/default)))
    ((stop (Done)) (thread ()) (cost_usd 0) (context ((tokens ()) (window ())))
     (last_input ()) (compacted false))
    |}]
;;

let%expect_test "a usage limit fails the turn" =
  run
    ~deltas:false
    [ Text_delta { item = "m1"; text = "Start" }
    ; usage 5 1
    ; Turn_end
        { turn_id = None
        ; stop =
            Failed
              { kind = Usage_limit { resets_at = None }
              ; message = "You've hit your usage limit."
              }
        }
    ];
  [%expect
    {|
    agent_start
    message_start user "do it"
    message_end
    turn_start
    agent_waiting Codex
    message_start assistant
    message_end assistant "Start"
    turn_end stop=(Error"You've hit your usage limit. (usage limit reached)") tool_results=0
    agent_end (2 new messages)
    --- messages
    (User ((text "do it")))
    (Assistant
     ((content ((Text Start)))
      (stop_reason (Error "You've hit your usage limit. (usage limit reached)"))
      (usage ((input 5) (output 1) (cache_read 0))) (model codex/default)))
    ((stop
      ((Failed (kind (Usage_limit (resets_at ())))
        (message "You've hit your usage limit."))))
     (thread ()) (cost_usd 0) (context ((tokens (6)) (window (200000))))
     (last_input (5)) (compacted false))
    |}];
  print_endline
    (Composer_recorder.error_text
       (Auth_required { hint = "run `codex login` on laptop" })
       ~message:"Not signed in");
  print_endline
    (Composer_recorder.error_text
       (Crashed { stderr_tail = "panic: oops\n" })
       ~message:"codex exited (code 101)");
  [%expect
    {|
    Not signed in: run `codex login` on laptop
    codex exited (code 101)
    panic: oops
    |}]
;;

let%expect_test "interrupted mid-command, and a denied call" =
  run
    ~deltas:false
    ~approvals:[ "c2", Some (Tool_refusal.Denied (Some "not that")) ]
    [ tool ~native_name:"Bash" "c2" (`Object [ "command", `String "rm -rf /" ])
    ; Tool_end
        { id = "c2"; ok = false; output = "denied"; changes = []; images = [] }
    ; tool ~native_name:"Bash" "c1" (`Object [ "command", `String "sleep 100" ])
    ; Tool_update { id = "c1"; output = "zzz" }
    ];
  [%expect
    {|
    agent_start
    message_start user "do it"
    message_end
    turn_start
    agent_waiting Codex
    message_start assistant
    message_end assistant ""
    tool_start bash {"command":"rm -rf /"}
    tool_end ERROR "[denied by user] Their reason: not that"
    message_start tool_result c2
    message_end
    turn_end stop=Tool_use tool_results=1
    turn_start
    agent_waiting Codex
    message_start assistant
    message_end assistant ""
    tool_start bash {"command":"sleep 100"}
      tool_output "zzz"
    tool_end ERROR "zzz\n[cancelled]"
    message_start tool_result c1
    message_end
    turn_end stop=Tool_use tool_results=1
    agent_end (5 new messages)
    --- messages
    (User ((text "do it")))
    (Assistant
     ((content
       ((Tool_call
         ((id c2) (name bash) (arguments "{\"command\":\"rm -rf /\"}")))))
      (stop_reason Tool_use) (usage ((input 0) (output 0) (cache_read 0)))
      (model codex/default)))
    (Tool_result
     ((tool_call_id c2) (tool_name bash)
      (text "[denied by user] Their reason: not that") (is_error true)))
    (Assistant
     ((content
       ((Tool_call
         ((id c1) (name bash) (arguments "{\"command\":\"sleep 100\"}")))))
      (stop_reason Tool_use) (usage ((input 0) (output 0) (cache_read 0)))
      (model codex/default)))
    (Tool_result
     ((tool_call_id c1) (tool_name bash) (text  "zzz\
                                               \n[cancelled]")
      (is_error true)))
    ((stop (Interrupted)) (thread ()) (cost_usd 0)
     (context ((tokens ()) (window ()))) (last_input ()) (compacted false))
    |}]
;;

let%expect_test
    "Codex activity records the child name, not the event or thread id"
  =
  let show input =
    let recorder =
      Composer_recorder.create
        ~adapter:"codex"
        ~model:None
        ~cwd:"/work"
        ~emit:(function
          | Tool_start call -> printf "%s %s\n" call.name call.arguments
          | Subagent_start { name; task; _ } -> printf "%s / %s\n" name task
          | _ -> ())
        ~notice:ignore
        ~prompts:[]
    in
    List.iter
      [ tool
          ~kind:Subagent
          ~native_name:"subAgentActivity"
          "s"
          (Json.of_string input)
      ; Tool_end { id = "s"; ok = true; output = ""; changes = []; images = [] }
      ; done_
      ]
      ~f:(Composer_recorder.feed recorder);
    ignore (Composer_recorder.finish recorder : Message.t list)
  in
  show {|{"agentPath":"/root/say_hello"}|};
  show {|{"agentPath":"/root/reviewer/check-ui","model":"gpt-5.5"}|};
  show {|{"agentPath":"01a0d5ff-5f36-77f1-afa9-cc3dd93018dc"}|};
  [%expect
    {|
    subagent {"task":"Say hello","name":"Say hello","agentPath":"/root/say_hello"}
    Say hello / Say hello
    subagent {"task":"Check ui","name":"Check ui","agentPath":"/root/reviewer/check-ui","model":"gpt-5.5"}
    Check ui / Check ui
    subagent {"task":"Subagent","name":"Subagent","agentPath":"01a0d5ff-5f36-77f1-afa9-cc3dd93018dc"}
    Subagent / Subagent
    |}]
;;

let%expect_test "a subagent can report its answer without progress updates" =
  let recorder =
    Composer_recorder.create
      ~adapter:"codex"
      ~model:None
      ~cwd:"/work"
      ~emit:(function
        | Subagent { event = Message_end (Assistant a); _ } ->
          print_endline (Message.Assistant.text a)
        | _ -> ())
      ~notice:ignore
      ~prompts:[]
  in
  List.iter
    [ tool ~kind:Subagent ~native_name:"Task" "s" (`Object [])
    ; Tool_end
        { id = "s"; ok = true; output = "Found it."; changes = []; images = [] }
    ; done_
    ]
    ~f:(Composer_recorder.feed recorder);
  ignore (Composer_recorder.finish recorder : Message.t list);
  [%expect {| Found it. |}]
;;

let%expect_test "a subagent's calls are nested under it" =
  run
    ~deltas:false
    [ Text_delta { item = "m1"; text = "Delegating." }
    ; tool
        ~kind:Subagent
        ~native_name:"Task"
        "s1"
        (`Object
            [ "description", `String "explore"; "prompt", `String "Find X" ])
    ; tool
        ~parent:"s1"
        ~kind:Read
        ~native_name:"Read"
        "r1"
        (`Object [ "file_path", `String "x.ml" ])
    ; Tool_end
        { id = "r1"
        ; ok = true
        ; output = "let x = 1"
        ; changes = []
        ; images = []
        }
    ; tool
        ~parent:"s1"
        ~native_name:"Bash"
        "c1"
        (`Object [ "command", `String "make" ])
    ; Tool_update { id = "s1"; output = "Checking.\n" }
    ; Tool_update { id = "s1"; output = "X is in x.ml\n" }
    ; Tool_end
        { id = "s1"
        ; ok = true
        ; output = "X is in x.ml"
        ; changes = []
        ; images = []
        }
    ; Text_delta { item = "m2"; text = "Found it." }
    ; done_
    ];
  [%expect
    {|
    agent_start
    message_start user "do it"
    message_end
    turn_start
    agent_waiting Codex
    message_start assistant
    message_end assistant "Delegating."
    tool_start subagent {"task":"Find X","name":"explore"}
    subagent_start s1/s1 task="Find X" model=codex/default tools=[]
    subagent s1/s1: turn_start
    subagent s1/s1: message_start assistant
    subagent s1/s1: message_end assistant ""
    subagent s1/s1: tool_start read {"path":"x.ml"}
    subagent s1/s1: tool_end "let x = 1"
    subagent s1/s1: message_start tool_result r1
    subagent s1/s1: message_end
    subagent s1/s1: message_start assistant
    subagent s1/s1: message_end assistant ""
    subagent s1/s1: tool_start bash {"command":"make"}
    subagent s1/s1: message_start assistant
    subagent s1/s1: message_end assistant "Checking."
      tool_output "Checking.\n"
    subagent s1/s1: message_start assistant
    subagent s1/s1: message_end assistant "X is in x.ml"
      tool_output "X is in x.ml\n"
    subagent s1/s1: tool_end ERROR "[cancelled]"
    subagent s1/s1: message_start tool_result c1
    subagent s1/s1: message_end
    subagent_end s1/s1 turns=1 in=0 out=0 cache=0 cost=0.
    tool_end "X is in x.ml"
    message_start tool_result s1
    message_end
    turn_end stop=Tool_use tool_results=1
    turn_start
    agent_waiting Codex
    message_start assistant
    message_end assistant "Found it."
    turn_end stop=End_turn tool_results=0
    agent_end (4 new messages)
    --- messages
    (User ((text "do it")))
    (Assistant
     ((content
       ((Text Delegating.)
        (Tool_call
         ((id s1) (name subagent)
          (arguments "{\"task\":\"Find X\",\"name\":\"explore\"}")))))
      (stop_reason Tool_use) (usage ((input 0) (output 0) (cache_read 0)))
      (model codex/default)))
    (Tool_result
     ((tool_call_id s1) (tool_name subagent) (text "X is in x.ml")
      (is_error false)))
    (Assistant
     ((content ((Text "Found it."))) (stop_reason End_turn)
      (usage ((input 0) (output 0) (cache_read 0))) (model codex/default)))
    ((stop (Done)) (thread ()) (cost_usd 0) (context ((tokens ()) (window ())))
     (last_input ()) (compacted false))
    |}]
;;

let%expect_test
    "waits for the harness after a step and a steer, not after its turn"
  =
  let recorder =
    Composer_recorder.create
      ~adapter:"codex"
      ~model:None
      ~cwd:"/work"
      ~emit:(fun e ->
        match e with
        | Message_update _ | Message_start (User _) | Message_end _ -> ()
        | e -> print_endline (Test_agent_loop.show_event e))
      ~notice:(fun n -> print_endline ("notice: " ^ n))
      ~prompts:[ Message.user "do it" ]
  in
  let feed = Composer_recorder.feed recorder in
  Composer_recorder.starting recorder;
  Composer_recorder.waiting recorder;
  feed (Turn_started { turn_id = "t1" });
  feed (Text_delta { item = "m1"; text = "Looking." });
  print_endline "-- steer";
  Composer_recorder.user_message recorder (Message.user "also this");
  feed
    (tool
       ~native_name:"commandExecution"
       "c1"
       (`Object [ "command", `String "ls" ]));
  print_endline "-- tool ends";
  feed
    (Tool_end { id = "c1"; ok = true; output = "a"; changes = []; images = [] });
  feed (Text_delta { item = "m2"; text = "Done." });
  print_endline "-- turn ends";
  feed done_;
  ignore (Composer_recorder.finish recorder : Message.t list);
  [%expect
    {|
    agent_start
    agent_waiting Codex (starting)
    agent_waiting Codex
    turn_start
    agent_waiting Codex
    message_start assistant
    -- steer
    turn_end stop=End_turn tool_results=0
    agent_waiting Codex
    turn_start
    agent_waiting Codex
    message_start assistant
    -- tool ends
    tool_start bash {"command":"ls"}
    tool_end "a"
    message_start tool_result c1
    turn_end stop=Tool_use tool_results=1
    agent_waiting Codex
    turn_start
    agent_waiting Codex
    message_start assistant
    -- turn ends
    turn_end stop=End_turn tool_results=0
    agent_end (6 new messages)
    |}]
;;

let%expect_test
    "an ACP agent's thought chunks, then text: no waiting once it thinks"
  =
  let recorder =
    Composer_recorder.create
      ~adapter:"acp:antigravity"
      ~model:None
      ~cwd:"/work"
      ~emit:(fun e ->
        match e with
        | Message_start (User _) | Message_end (User _) -> ()
        | e -> print_endline (Test_agent_loop.show_event e))
      ~notice:(fun n -> print_endline ("notice: " ^ n))
      ~prompts:[ Message.user "do it" ]
  in
  let feed = Composer_recorder.feed recorder in
  Composer_recorder.waiting recorder;
  (* As [Acp_client_codec] reports [agent_thought_chunk]s and
     [agent_message_chunk]s of messages [g1] and [g2]: the thought ends when
     the text starts. *)
  List.iter
    ~f:feed
    [ E.Turn_started { turn_id = "t1" }
    ; Thinking_delta { item = "g1"; text = "Reading " }
    ; Thinking_delta { item = "g1"; text = "the code." }
    ; Thinking_done { item = "g1"; text = "Reading the code." }
    ; Text_delta { item = "g2"; text = "Let me list it." }
    ; Text_done { item = "g2"; text = "Let me list it." }
    ; tool ~native_name:"execute" "c1" (`Object [ "command", `String "ls" ])
    ; Tool_end { id = "c1"; ok = true; output = "a"; changes = []; images = [] }
    ; Thinking_delta { item = "g3"; text = "One file." }
    ; Thinking_done { item = "g3"; text = "One file." }
    ; Text_delta { item = "g4"; text = "Done." }
    ; Turn_end { turn_id = None; stop = Done }
    ];
  ignore (Composer_recorder.finish recorder : Message.t list);
  [%expect
    {|
    agent_start
    agent_waiting Antigravity
    turn_start
    agent_waiting Antigravity
    message_start assistant
      update (Thinking_delta"Reading ")
      update (Thinking_delta"the code.")
      update (Text_delta"Let me list it.")
      update (Tool_call_start(index 0)(id c1)(name bash))
      update (Tool_call_delta(index 0)(arguments"{\"command\":\"ls\"}"))
    message_end assistant "Let me list it."
    tool_start bash {"command":"ls"}
    tool_end "a"
    message_start tool_result c1
    message_end
    turn_end stop=Tool_use tool_results=1
    agent_waiting Antigravity
    turn_start
    agent_waiting Antigravity
    message_start assistant
      update (Thinking_delta"One file.")
      update (Text_delta Done.)
    message_end assistant "Done."
    turn_end stop=End_turn tool_results=0
    agent_end (4 new messages)
    |}]
;;

let%expect_test "refusals: the model's text and the harness's answer" =
  List.iter
    [ None
    ; Some Tool_refusal.Cancelled
    ; Some (Denied None)
    ; Some (Denied (Some "not that"))
    ; Some (Refused "plan mode: no edits")
    ]
    ~f:(fun refusal ->
      printf
        "%s -> %s\n"
        (Option.value_map refusal ~default:"(allowed)" ~f:Tool_refusal.text)
        (Sexp.to_string
           [%sexp
             (Adapter_event.Approval_reply.of_refusal refusal
              : Adapter_event.Approval_reply.t)]));
  [%expect
    {|
    (allowed) -> Allow
    [cancelled] -> Cancel
    [denied by user] -> (Deny())
    [denied by user] Their reason: not that -> (Deny("not that"))
    plan mode: no edits -> (Deny("plan mode: no edits"))
    |}]
;;

let%expect_test
    "a call denied, then allowed when asked again, keeps its own result"
  =
  run
    ~deltas:false
    ~approvals:[ "c2", Some (Tool_refusal.Denied None); "c2", None ]
    [ tool ~native_name:"Bash" "c2" (`Object [ "command", `String "false" ])
    ; Tool_end
        { id = "c2"; ok = false; output = "exit 1"; changes = []; images = [] }
    ; done_
    ];
  [%expect
    {|
    agent_start
    message_start user "do it"
    message_end
    turn_start
    agent_waiting Codex
    message_start assistant
    message_end assistant ""
    tool_start bash {"command":"false"}
    tool_end ERROR "exit 1"
    message_start tool_result c2
    message_end
    turn_end stop=Tool_use tool_results=1
    agent_end (3 new messages)
    --- messages
    (User ((text "do it")))
    (Assistant
     ((content
       ((Tool_call ((id c2) (name bash) (arguments "{\"command\":\"false\"}")))))
      (stop_reason Tool_use) (usage ((input 0) (output 0) (cache_read 0)))
      (model codex/default)))
    (Tool_result
     ((tool_call_id c2) (tool_name bash) (text "exit 1") (is_error true)))
    ((stop (Done)) (thread ()) (cost_usd 0) (context ((tokens ()) (window ())))
     (last_input ()) (compacted false))
    |}]
;;

let%expect_test "context size: compacted mid-turn, then a request's usage" =
  run
    [ E.Turn_started { turn_id = "t1" }
    ; usage 9000 10
    ; Compacted { tokens_before = Some 9000; tokens_after = None }
    ; E.Usage
        { usage = { Usage.input = 1200; output = 5; cache_read = 0 }
        ; scope = Request
        ; cost_usd = None
        ; context_tokens = None
        ; context_window = None
        }
    ; Turn_end { turn_id = Some "t1"; stop = Done }
    ];
  [%expect
    {|
    agent_start
    message_start user "do it"
    message_end
    notice: Codex compacted its context
    turn_start
    agent_waiting Codex
    message_start assistant
    message_end assistant ""
    turn_end stop=End_turn tool_results=0
    agent_end (2 new messages)
    --- messages
    (User ((text "do it")))
    (Assistant
     ((content ()) (stop_reason End_turn)
      (usage ((input 10200) (output 15) (cache_read 0))) (model codex/default)))
    ((stop (Done)) (thread ()) (cost_usd 0)
     (context ((tokens ()) (window (200000)))) (last_input (1200))
     (compacted true))
    |}]
;;

let%expect_test "context size: a turn's end, by what it said" =
  let open Context_size in
  let show ?(before = unknown) ?(during = unknown) ?last_input turn =
    print_s
      [%sexp
        (end_turn ~before ~during ~last_input turn ~estimate:(fun () -> 500)
         : Context_size.t)]
  in
  let said = { tokens = Some 7000; window = Some 10_000 } in
  let before = { tokens = Some 9000; window = Some 10_000 } in
  (* It said: that. *)
  show ~during:said Ran;
  (* A request's input, at most what the session holds (a turn's sum). *)
  show ~before ~last_input:400 Ran;
  show ~before ~last_input:4000 Ran;
  (* Nothing: what the session holds since it last compacted. *)
  show ~before Ran;
  (* Its compact command: what was said before is from before. *)
  show ~before ~last_input:9000 (Compaction { succeeded = true });
  show ~before (Compaction { succeeded = false });
  (* It compacted, saying to what. *)
  show
    ~before
    ~during:(compacted unknown ~tokens_after:(Some 1500))
    (Compaction { succeeded = true });
  [%expect
    {|
    ((tokens (7000)) (window (10000)))
    ((tokens (400)) (window (10000)))
    ((tokens (500)) (window (10000)))
    ((tokens (500)) (window (10000)))
    ((tokens (500)) (window (10000)))
    ((tokens (9000)) (window (10000)))
    ((tokens (1500)) (window (10000)))
    |}]
;;

let%expect_test "context size: Claude Code's /compact, then its turn's total" =
  run
    [ E.Turn_started { turn_id = "t1" }
    ; Compacted { tokens_before = Some 27445; tokens_after = Some 1192 }
    ; E.Usage
        { usage = { Usage.input = 28871; output = 830; cache_read = 27435 }
        ; scope = Turn
        ; cost_usd = None
        ; context_tokens = Some 1192
        ; context_window = Some 200_000
        }
    ; Turn_end { turn_id = Some "t1"; stop = Done }
    ];
  [%expect
    {|
    agent_start
    message_start user "do it"
    message_end
    notice: Codex compacted its context (27445 → 1192 tokens)
    turn_start
    agent_waiting Codex
    message_start assistant
    message_end assistant ""
    turn_end stop=End_turn tool_results=0
    agent_end (2 new messages)
    --- messages
    (User ((text "do it")))
    (Assistant
     ((content ()) (stop_reason End_turn)
      (usage ((input 28871) (output 830) (cache_read 27435)))
      (model codex/default)))
    ((stop (Done)) (thread ()) (cost_usd 0)
     (context ((tokens (1192)) (window (200000)))) (last_input ())
     (compacted true))
    |}]
;;

let%expect_test "unnamed Text_done items in the same turn are not dropped" =
  run
    [ E.Turn_started { turn_id = "t1" }
    ; Text_delta { item = ""; text = "first" }
    ; Text_done { item = ""; text = "first" }
    ; Text_done { item = ""; text = "second" }
    ; Turn_end { turn_id = Some "t1"; stop = Done }
    ];
  [%expect
    {|
    agent_start
    message_start user "do it"
    message_end
    turn_start
    agent_waiting Codex
    message_start assistant
      update (Text_delta first)
      update (Text_delta"\n\nsecond")
    message_end assistant "first\n\nsecond"
    turn_end stop=End_turn tool_results=0
    agent_end (2 new messages)
    --- messages
    (User ((text "do it")))
    (Assistant
     ((content ((Text  "first\
                      \n\
                      \nsecond")))
      (stop_reason End_turn) (usage ((input 0) (output 0) (cache_read 0)))
      (model codex/default)))
    ((stop (Done)) (thread ()) (cost_usd 0) (context ((tokens ()) (window ())))
     (last_input ()) (compacted false))
    |}]
;;

let%expect_test
    "steered user message flushes when an overlapping step finishes instead of \
     staying trapped until turn_end"
  =
  let recorder =
    Composer_recorder.create
      ~adapter:"codex"
      ~model:None
      ~cwd:"/work"
      ~emit:(fun e ->
        match e with
        | Message_start (User u) -> printf "emit user: %s\n" u.text
        | Message_end (Assistant a) ->
          printf "emit assistant: %s\n" (Message.Assistant.text a)
        | Tool_end { call; _ } -> printf "emit tool_end: %s\n" call.id
        | _ -> ())
      ~notice:(fun n -> printf "notice: %s\n" n)
      ~prompts:[ Message.user "start" ]
  in
  let feed = Composer_recorder.feed recorder in
  Composer_recorder.waiting recorder;
  feed (Turn_started { turn_id = "t1" });
  feed
    (tool
       ~native_name:"commandExecution"
       "c1"
       (`Object [ "command", `String "ls" ]));
  (* Tool c1 starts, then the model streams text while c1 is still running,
     and a steer arrives before c1 ends. *)
  feed (Text_delta { item = "m1"; text = "working" });
  Composer_recorder.user_message recorder (Message.user "pivot now");
  feed
    (Tool_end { id = "c1"; ok = true; output = "ok"; changes = []; images = [] });
  (* Next tool starts and finishes: the steer must flush before the final reply,
     not wait for turn_end. *)
  feed
    (tool
       ~native_name:"commandExecution"
       "c2"
       (`Object [ "command", `String "pwd" ]));
  feed
    (Tool_end
       { id = "c2"; ok = true; output = "/work"; changes = []; images = [] });
  feed (Text_delta { item = "m2"; text = "pivoted!" });
  print_endline "-- before turn_end";
  feed done_;
  ignore (Composer_recorder.finish recorder : Message.t list);
  [%expect
    {|
    emit user: start
    emit assistant: 
    emit tool_end: c1
    emit assistant: working
    emit tool_end: c2
    emit user: pivot now
    -- before turn_end
    emit assistant: pivoted!
    |}]
;;
