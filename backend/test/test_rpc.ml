open! Core
open! Prigh
open Tool_test_helpers
module Reply = Faux_provider.Reply
module Json = Jsonaf

let login_manager t ~sw =
  Login_manager.create
    ~env:t.env
    ~sw
    ~getenv:(fun _ -> None)
    ~store:(Auth_store.create ~path:(Filename.concat t.dir "auth.json"))
    ()
;;

(* A server with one connected client; [h.sent] collects what the server
   pushes to that client. *)
module H = struct
  type t =
    { server : Rpc_server.t
    ; client : Rpc_server.Client.t
    ; login : Login_manager.t
    ; sent : Json.t Queue.t
    }
end

let make_server
      ?token
      ?namespace
      ?(backend_host = true)
      ?(tools = Tools.all)
      ?host_grace
      ?host_timeout
      ?heartbeat_clock
      t
      ~sw
      ~provider
  =
  let login = login_manager t ~sw in
  let sessions_dir = Filename.concat t.dir "sessions" in
  let new_agent ?session ~cwd () =
    Agent.create
      ~env:t.env
      ~sw
      ~provider
      ~tools
      ~sessions_dir
      ~home:t.dir
      ?session
      ~backend_host
      ~cwd
      ()
  in
  let server =
    Rpc_server.create
      ~env:t.env
      ~sw
      ?token
      ?host_grace
      ?host_timeout
      ?heartbeat_clock
      ?namespace
      ~backend_host
      ~login
      ~sessions_dir
      ~cwd:t.dir
      ~new_agent
      ()
  in
  let sent = Queue.create () in
  let client = Rpc_server.connect server ~send:(Queue.enqueue sent) in
  Rpc_server.agent_of_client server client, { H.server; client; login; sent }
;;

let with_agent ?backend_host ?host_grace replies f =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let agent, h =
    make_server
      ?backend_host
      ?host_grace
      t
      ~sw
      ~provider:(Faux_provider.create replies)
  in
  f t agent h
;;

let call t (h : H.t) ?(params = "{}") meth =
  let request =
    Json.of_string
      (sprintf {|{"id": "r1", "method": "%s", "params": %s}|} meth params)
  in
  print_endline
    (mask t (Json.to_string (Rpc_server.handle h.server h.client request)))
;;

let current (h : H.t) = Rpc_server.agent_of_client h.server h.client

(* Clients start in their own session; joining [agent]'s is explicit. *)
let hello_params ~session:agent fields =
  sprintf {|{%s, "session": "%s"}|} fields (Session.id (Agent.session agent))
;;

let%expect_test "state, models, thinking, errors" =
  with_agent []
  @@ fun t _agent h ->
  call t h "ping";
  call t h "get_state";
  call t h ~params:{|{"thinking": "high"}|} "set_thinking";
  call t h ~params:{|{"thinking": "sideways"}|} "set_thinking";
  call t h ~params:{|{"model": "deepseek-v4-pro"}|} "set_model";
  call t h ~params:{|{"model": "gpt-9"}|} "set_model";
  call t h ~params:{|{"model": "GPT-6 Sol"}|} "set_model";
  call t h ~params:{|{"model": "deepseek v4 pro"}|} "set_model";
  call t h ~params:{|{"model": "claude fabl"}|} "set_model";
  call t h ~params:{|{"model": "Claude Fable 5.1"}|} "set_model";
  call t h ~params:{|{"model": "deepseek-v4-pro"}|} "set_model";
  call t h "get_state";
  call t h "nope";
  List.iter [ "set_goal"; "clear_goal"; "resume_goal" ] ~f:(fun meth ->
    call t h meth);
  call t h ~params:{|{"text": 5}|} "prompt";
  print_endline
    (Json.to_string
       (Rpc_server.handle h.server h.client (Json.of_string {|{"id": 7}|})));
  print_endline
    (Json.to_string
       (Rpc_server.handle h.server h.client (Json.of_string {|[1]|})));
  [%expect
    {|
    {"type":"response","id":"r1","ok":true,"result":"pong"}
    {"type":"response","id":"r1","ok":true,"result":{"session_id":"<id>","session_path":"$DIR/sessions/<stamp>_<id>.jsonl","session_name":null,"session_description":null,"cwd":"$DIR","git_branch":null,"model":{"id":"deepseek-flash","provider":"deepseek","key":"deepseek/deepseek-flash","name":"DeepSeek V4.1 Flash","context_window":1000000,"max_output":384000,"supports_thinking":true,"thinking_options":["off","default","low","high","max"],"thinking_default":"high","supports_images":true,"legacy":false,"image_limit":{"max_bytes":3538944,"max_dimension":8000},"cost":{"input":0.3,"output":1.2,"cache_read":0.006}},"thinking":"default","running":false,"message_count":0,"usage":{"input":0,"output":0,"cache_read":0},"cost_usd":0,"context_tokens":0,"active_host":"backend","active_host_name":"<host>","hosts":[{"id":"backend","name":"<host>","cwd":"$DIR","session_id":null,"session_name":null,"home":"$HOME"}],"subagents":[],"jobs":[],"budget_usd":null,"reminders":[],"resume_at_ms":null,"approval_mode":"auto","no_host":null,"computer_control":null,"session_rules":[]}}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":false,"error":"thinking must be one of: off, default, minimal, low, medium, high, xhigh, max"}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":false,"error":"unknown model \"gpt-9\"; did you mean: openai/gpt-5 (GPT-5), openai/gpt-4o (GPT-4o), openai/gpt-4.1 (GPT-4.1)"}
    {"type":"response","id":"r1","ok":false,"error":"model \"GPT-6 Sol\" is ambiguous; one of: openai/gpt-6-sol, openai-codex/gpt-6-sol"}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":false,"error":"model \"claude fabl\" is ambiguous; one of: anthropic/claude-fable-5, anthropic/claude-fable-5-1, anthropic/claude-fable-5-2"}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{"session_id":"<id>","session_path":"$DIR/sessions/<stamp>_<id>.jsonl","session_name":null,"session_description":null,"cwd":"$DIR","git_branch":null,"model":{"id":"deepseek-v4-pro","provider":"deepseek","key":"deepseek/deepseek-v4-pro","name":"DeepSeek V4 Pro","context_window":1000000,"max_output":384000,"supports_thinking":true,"thinking_options":["off","default","low","high","max"],"thinking_default":"high","supports_images":false,"legacy":false,"image_limit":{"max_bytes":3538944,"max_dimension":8000},"cost":{"input":1.32,"output":3.96,"cache_read":0.044}},"thinking":"high","running":false,"message_count":0,"usage":{"input":0,"output":0,"cache_read":0},"cost_usd":0,"context_tokens":0,"active_host":"backend","active_host_name":"<host>","hosts":[{"id":"backend","name":"<host>","cwd":"$DIR","session_id":null,"session_name":null,"home":"$HOME"}],"subagents":[],"jobs":[],"budget_usd":null,"reminders":[],"resume_at_ms":null,"approval_mode":"auto","no_host":null,"computer_control":null,"session_rules":[]}}
    {"type":"response","id":"r1","ok":false,"error":"unknown method \"nope\""}
    {"type":"response","id":"r1","ok":false,"error":"unknown method \"set_goal\""}
    {"type":"response","id":"r1","ok":false,"error":"unknown method \"clear_goal\""}
    {"type":"response","id":"r1","ok":false,"error":"unknown method \"resume_goal\""}
    {"type":"response","id":"r1","ok":false,"error":"param \"text\" must be a string"}
    {"type":"response","id":7,"ok":false,"error":"request must have a string \"method\""}
    {"type":"response","id":null,"ok":false,"error":"request must have a string \"method\""}
    |}]
;;

let%expect_test "prompt emits events, get_messages/get_entries reflect the run" =
  with_agent
    [ Reply.tool_call ~text:"Looking." ~id:"c1" ~name:"ls" ~arguments:"{}" ()
    ; Reply.text "Empty."
    ]
  @@ fun t agent h ->
  let events = Queue.create () in
  Agent.subscribe agent ~f:(fun e -> Queue.enqueue events (Rpc_json.event e));
  call t h ~params:{|{"text": "what is here?"}|} "prompt";
  call t h ~params:{|{"text": "again"}|} "prompt";
  Agent.wait_idle agent;
  (* Stream ids are unique in the process: they depend on the tests before. *)
  let stream_id = Re.compile (Re.Perl.re {|"stream":[0-9]+|}) in
  Queue.iter events ~f:(fun e ->
    print_endline
      (Re.replace_string
         stream_id
         ~by:{|"stream":<n>|}
         (mask t (Json.to_string e))));
  [%expect
    {|
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":false,"error":"a run is already in progress; use steer or follow_up"}
    {"type":"event","event":"state","state":{"session_id":"<id>","session_path":"$DIR/sessions/<stamp>_<id>.jsonl","session_name":null,"session_description":null,"cwd":"$DIR","git_branch":null,"model":{"id":"deepseek-flash","provider":"deepseek","key":"deepseek/deepseek-flash","name":"DeepSeek V4.1 Flash","context_window":1000000,"max_output":384000,"supports_thinking":true,"thinking_options":["off","default","low","high","max"],"thinking_default":"high","supports_images":true,"legacy":false,"image_limit":{"max_bytes":3538944,"max_dimension":8000},"cost":{"input":0.3,"output":1.2,"cache_read":0.006}},"thinking":"default","running":true,"message_count":0,"usage":{"input":0,"output":0,"cache_read":0},"cost_usd":0,"context_tokens":0,"active_host":"backend","active_host_name":"<host>","hosts":[{"id":"backend","name":"<host>","cwd":"$DIR","session_id":null,"session_name":null,"home":"$HOME"}],"subagents":[],"jobs":[],"budget_usd":null,"reminders":[],"resume_at_ms":null,"approval_mode":"auto","no_host":null,"computer_control":null,"session_rules":[]}}
    {"type":"event","event":"agent_start"}
    {"type":"event","event":"message_start","message":{"role":"user","text":"[Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).]\n\nwhat is here?","origin":{"body":"what is here?","notes":[{"kind":"client","title":"Using another client","text":"[Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).]"}]}}}
    {"type":"event","event":"message_end","message":{"role":"user","text":"[Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).]\n\nwhat is here?","origin":{"body":"what is here?","notes":[{"kind":"client","title":"Using another client","text":"[Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).]"}]}}}
    {"type":"event","event":"turn_start"}
    {"type":"event","event":"message_start","message":{"role":"assistant","content":[],"stop_reason":{"type":"end_turn"},"usage":{"input":0,"output":0,"cache_read":0},"model":"deepseek-flash"}}
    {"type":"event","event":"message_update","stream":<n>,"seq":1,"delta":{"type":"text_delta","text":"Looking.","block":0}}
    {"type":"event","event":"message_update","stream":<n>,"seq":2,"delta":{"type":"tool_call_start","index":0,"id":"c1","name":"ls","block":1}}
    {"type":"event","event":"message_update","stream":<n>,"seq":3,"delta":{"type":"tool_call_delta","index":0,"arguments":"{}","block":1}}
    {"type":"event","event":"message_end","message":{"role":"assistant","content":[{"type":"text","text":"Looking."},{"type":"tool_call","id":"c1","name":"ls","arguments":"{}"}],"stop_reason":{"type":"tool_use"},"usage":{"input":20,"output":8,"cache_read":5},"model":"deepseek-flash"}}
    {"type":"event","event":"tool_start","call":{"id":"c1","name":"ls","arguments":"{}"}}
    {"type":"event","event":"tool_end","call":{"id":"c1","name":"ls","arguments":"{}"},"result":{"role":"tool_result","tool_call_id":"c1","tool_name":"ls","text":"sessions/\n","is_error":false}}
    {"type":"event","event":"message_start","message":{"role":"tool_result","tool_call_id":"c1","tool_name":"ls","text":"sessions/\n","is_error":false}}
    {"type":"event","event":"message_end","message":{"role":"tool_result","tool_call_id":"c1","tool_name":"ls","text":"sessions/\n","is_error":false}}
    {"type":"event","event":"turn_end","assistant":{"role":"assistant","content":[{"type":"text","text":"Looking."},{"type":"tool_call","id":"c1","name":"ls","arguments":"{}"}],"stop_reason":{"type":"tool_use"},"usage":{"input":20,"output":8,"cache_read":5},"model":"deepseek-flash"},"tool_results":[{"role":"tool_result","tool_call_id":"c1","tool_name":"ls","text":"sessions/\n","is_error":false}]}
    {"type":"event","event":"turn_start"}
    {"type":"event","event":"message_start","message":{"role":"assistant","content":[],"stop_reason":{"type":"end_turn"},"usage":{"input":0,"output":0,"cache_read":0},"model":"deepseek-flash"}}
    {"type":"event","event":"message_update","stream":<n>,"seq":1,"delta":{"type":"text_delta","text":"Empty.","block":0}}
    {"type":"event","event":"message_end","message":{"role":"assistant","content":[{"type":"text","text":"Empty."}],"stop_reason":{"type":"end_turn"},"usage":{"input":10,"output":5,"cache_read":0},"model":"deepseek-flash"}}
    {"type":"event","event":"turn_end","assistant":{"role":"assistant","content":[{"type":"text","text":"Empty."}],"stop_reason":{"type":"end_turn"},"usage":{"input":10,"output":5,"cache_read":0},"model":"deepseek-flash"},"tool_results":[]}
    {"type":"event","event":"agent_end","messages":[{"role":"user","text":"[Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).]\n\nwhat is here?","origin":{"body":"what is here?","notes":[{"kind":"client","title":"Using another client","text":"[Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).]"}]}},{"role":"assistant","content":[{"type":"text","text":"Looking."},{"type":"tool_call","id":"c1","name":"ls","arguments":"{}"}],"stop_reason":{"type":"tool_use"},"usage":{"input":20,"output":8,"cache_read":5},"model":"deepseek-flash"},{"role":"tool_result","tool_call_id":"c1","tool_name":"ls","text":"sessions/\n","is_error":false},{"role":"assistant","content":[{"type":"text","text":"Empty."}],"stop_reason":{"type":"end_turn"},"usage":{"input":10,"output":5,"cache_read":0},"model":"deepseek-flash"}]}
    {"type":"event","event":"state","state":{"session_id":"<id>","session_path":"$DIR/sessions/<stamp>_<id>.jsonl","session_name":null,"session_description":null,"cwd":"$DIR","git_branch":null,"model":{"id":"deepseek-flash","provider":"deepseek","key":"deepseek/deepseek-flash","name":"DeepSeek V4.1 Flash","context_window":1000000,"max_output":384000,"supports_thinking":true,"thinking_options":["off","default","low","high","max"],"thinking_default":"high","supports_images":true,"legacy":false,"image_limit":{"max_bytes":3538944,"max_dimension":8000},"cost":{"input":0.3,"output":1.2,"cache_read":0.006}},"thinking":"default","running":false,"message_count":4,"usage":{"input":30,"output":13,"cache_read":5},"cost_usd":2.313e-05,"context_tokens":10,"active_host":"backend","active_host_name":"<host>","hosts":[{"id":"backend","name":"<host>","cwd":"$DIR","session_id":null,"session_name":null,"home":"$HOME"}],"subagents":[],"jobs":[],"budget_usd":null,"reminders":[],"resume_at_ms":null,"approval_mode":"auto","no_host":null,"computer_control":null,"session_rules":[]}}
    |}];
  call t h "get_messages";
  call t h "get_entries";
  [%expect
    {|
    {"type":"response","id":"r1","ok":true,"result":[{"role":"user","text":"[Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).]\n\nwhat is here?","origin":{"body":"what is here?","notes":[{"kind":"client","title":"Using another client","text":"[Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).]"}]},"at":<at>},{"role":"assistant","content":[{"type":"text","text":"Looking."},{"type":"tool_call","id":"c1","name":"ls","arguments":"{}"}],"stop_reason":{"type":"tool_use"},"usage":{"input":20,"output":8,"cache_read":5},"model":"deepseek-flash","at":<at>},{"role":"tool_result","tool_call_id":"c1","tool_name":"ls","text":"sessions/\n","is_error":false,"at":<at>},{"role":"assistant","content":[{"type":"text","text":"Empty."}],"stop_reason":{"type":"end_turn"},"usage":{"input":10,"output":5,"cache_read":0},"model":"deepseek-flash","at":<at>}]}
    {"type":"response","id":"r1","ok":true,"result":{"head":"<id>","entries":[{"id":"<id>","parent":null,"at":<at>,"kind":"repo"},{"id":"<id>","parent":"<id>","at":<at>,"kind":"told_environment"},{"id":"<id>","parent":"<id>","at":<at>,"kind":"message","message":{"role":"user","text":"[Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).]\n\nwhat is here?","origin":{"body":"what is here?","notes":[{"kind":"client","title":"Using another client","text":"[Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).]"}]}}},{"id":"<id>","parent":"<id>","at":<at>,"kind":"system_prompt"},{"id":"<id>","parent":"<id>","at":<at>,"kind":"message","message":{"role":"assistant","content":[{"type":"text","text":"Looking."},{"type":"tool_call","id":"c1","name":"ls","arguments":"{}"}],"stop_reason":{"type":"tool_use"},"usage":{"input":20,"output":8,"cache_read":5},"model":"deepseek-flash"}},{"id":"<id>","parent":"<id>","at":<at>,"kind":"message","message":{"role":"tool_result","tool_call_id":"c1","tool_name":"ls","text":"sessions/\n","is_error":false}},{"id":"<id>","parent":"<id>","at":<at>,"kind":"message","message":{"role":"assistant","content":[{"type":"text","text":"Empty."}],"stop_reason":{"type":"end_turn"},"usage":{"input":10,"output":5,"cache_read":0},"model":"deepseek-flash"}}]}}
    |}]
;;

(* Clients are sent each message's time ("at", ms since the epoch) with its
   events, and get it back from [get_messages]: the [message_end] and the
   session entry agree. *)
let%expect_test "message times: in message events, get_messages and get_entries"
  =
  with_agent [ Reply.text "Hi." ]
  @@ fun t agent h ->
  let before = Float.iround_down_exn (Core_unix.gettimeofday () *. 1000.) in
  call t h ~params:{|{"text": "hello"}|} "prompt";
  Agent.wait_idle agent;
  let after = Float.iround_up_exn (Core_unix.gettimeofday () *. 1000.) in
  let field name : Json.t -> Json.t option = function
    | `Object fields -> List.Assoc.find fields name ~equal:String.equal
    | _ -> None
  in
  let at json =
    match field "at" json with
    | Some (`Number n) -> Some (Int.of_string n)
    | _ -> None
  in
  let role json =
    match field "role" json with
    | Some (`String r) -> r
    | _ -> "?"
  in
  let in_run at = before <= at && at <= after in
  let ends = Queue.create () in
  Queue.iter h.sent ~f:(fun e ->
    match field "event" e, field "message" e with
    | Some (`String event), Some message ->
      let at = at message in
      printf
        "%s %s: at %s\n"
        event
        (role message)
        (Option.value_map at ~default:"missing" ~f:(fun at ->
           if in_run at then "during the run" else Int.to_string at));
      if String.equal event "message_end"
      then Queue.enqueue ends (Option.value_exn at)
    | _ -> ());
  [%expect
    {|
    {"type":"response","id":"r1","ok":true,"result":{}}
    message_start user: at during the run
    message_end user: at during the run
    message_start assistant: at during the run
    message_end assistant: at during the run
    |}];
  let messages =
    match
      Rpc_server.handle
        h.server
        h.client
        (Json.of_string {|{"id": "r1", "method": "get_messages"}|})
      |> field "result"
    with
    | Some (`Array messages) -> messages
    | _ -> []
  in
  List.iter2_exn messages (Queue.to_list ends) ~f:(fun message ended ->
    let at = Option.value_exn (at message) in
    printf
      "get_messages %s: within a second of its message_end: %b\n"
      (role message)
      (abs (at - ended) < 1000));
  [%expect
    {|
    get_messages user: within a second of its message_end: true
    get_messages assistant: within a second of its message_end: true
    |}];
  (match
     Rpc_server.handle
       h.server
       h.client
       (Json.of_string {|{"id": "r1", "method": "get_entries"}|})
     |> field "result"
     |> Option.bind ~f:(field "entries")
   with
   | Some (`Array entries) ->
     List.iter entries ~f:(fun entry ->
       printf
         "entry %s: at %b\n"
         (match field "kind" entry with
          | Some (`String k) -> k
          | _ -> "?")
         (Option.exists (at entry) ~f:in_run))
   | _ -> print_endline "no entries");
  [%expect
    {|
    entry repo: at true
    entry told_environment: at true
    entry message: at true
    entry system_prompt: at true
    entry message: at true
    |}]
;;

let%expect_test "prompt attachments are inlined into the user message" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  write t "a.txt" "hello\nworld\n";
  Core_unix.mkdir_p (Filename.concat t.dir "dir");
  let on_request (request : Provider.Request.t) =
    List.iter request.messages ~f:(function
      | Message.User u -> print_endline (mask t u.text)
      | _ -> ())
  in
  let agent, h =
    make_server
      t
      ~sw
      ~provider:(Faux_provider.create ~on_request [ Reply.text "ok" ])
  in
  call
    t
    h
    ~params:{|{"text": "look", "attachments": ["a.txt", "missing.txt", "dir"]}|}
    "prompt";
  Agent.wait_idle agent;
  [%expect
    {|
    [Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).]

    look

    <file path="a.txt">
    hello
    world
    </file>

    <file path="missing.txt" error="file not found: $DIR/missing.txt"/>

    <file path="dir" error="$DIR/dir is a directory; use ls"/>
    {"type":"response","id":"r1","ok":true,"result":{}}
    |}]
;;

let%expect_test
    "pasted texts reach the model in full as blocks; the message shows them \
     apart"
  =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  write t "a.txt" "attached\n";
  let on_request (request : Provider.Request.t) =
    List.iter request.messages ~f:(function
      | Message.User u -> print_endline (mask t u.text)
      | _ -> ())
  in
  let agent, h =
    make_server
      t
      ~sw
      ~provider:(Faux_provider.create ~on_request [ Reply.text "ok" ])
  in
  call
    t
    h
    ~params:
      {|{"text": "what is wrong here?", "pasted": ["line one\nline two\n", "x"], "attachments": ["a.txt"]}|}
    "prompt";
  Agent.wait_idle agent;
  [%expect
    {|
    [Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).]

    what is wrong here?

    <pasted_text name="Pasted text #1" lines="2">
    line one
    line two

    </pasted_text>

    <pasted_text name="Pasted text #2" lines="1">
    x
    </pasted_text>

    <file path="a.txt">
    attached
    </file>
    {"type":"response","id":"r1","ok":true,"result":{}}
    |}];
  let shown (json : Json.t) =
    match json with
    | `Array (`Object fields :: _) ->
      let text =
        match List.Assoc.find fields "text" ~equal:String.equal with
        | Some (`String s) -> s
        | _ -> ""
      in
      let origin = List.Assoc.find_exn fields "origin" ~equal:String.equal in
      print_endline (mask t (Json.to_string origin));
      (match Json.member "pasted" origin with
       | Some (`Array pasted) ->
         List.iter pasted ~f:(fun p ->
           let int name =
             match Json.member name p with
             | Some (`Number n) -> Int.of_string n
             | _ -> -1
           in
           printf
             "%S\n"
             (String.sub text ~pos:(int "start") ~len:(int "length")))
       | _ -> print_endline "no pasted")
    | _ -> print_endline "no message"
  in
  (* As frontends get it, and from the session file after a reload. *)
  shown
    (`Array
        (List.map (Agent.messages agent) ~f:Rpc_json.message
         |> List.filter ~f:(fun m ->
           match Json.member "role" m with
           | Some (`String "user") -> true
           | _ -> false)));
  let reloaded =
    Or_error.ok_exn (Session.load (Agent.state agent).session_path)
  in
  shown
    (`Array
        (List.filter_map (Session.messages reloaded) ~f:(function
           | Message.User _ as m -> Some (Rpc_json.message m)
           | _ -> None)));
  [%expect
    {|
    {"body":"what is wrong here?","notes":[{"kind":"client","title":"Using another client","text":"[Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).]"}],"pasted":[{"name":"Pasted text #1","lines":2,"start":200,"length":18},{"name":"Pasted text #2","lines":1,"start":281,"length":1}],"attachments":[{"path":"a.txt"}]}
    "line one\nline two\n"
    "x"
    {"body":"what is wrong here?","notes":[{"kind":"client","title":"Using another client","text":"[Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).]"}],"pasted":[{"name":"Pasted text #1","lines":2,"start":200,"length":18},{"name":"Pasted text #2","lines":1,"start":281,"length":1}],"attachments":[{"path":"a.txt"}]}
    "line one\nline two\n"
    "x"
    |}];
  (* Past the limit: refused, saying what to do instead. *)
  call
    t
    h
    ~params:
      (sprintf
         {|{"text": "big", "pasted": ["ok", "%s"]}|}
         (String.make (Injected.Pasted.max_bytes + 1) 'a'))
    "prompt";
  [%expect
    {| {"type":"response","id":"r1","ok":false,"error":"pasted text #2 is 2.0 MB, over the 2.0 MB a pasted text may be: attach it as a file instead (prigh-web: its + or drop it on the page; the TUI: save it and @mention its path)"} |}]
;;

let%expect_test "images: in prompts, from attachments, and refused" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let module F = Image_fixtures in
  write t "shot.png" (F.bytes F.png_3x2);
  let on_request (request : Provider.Request.t) =
    match List.last request.messages with
    | Some (Message.User u) ->
      print_endline (mask t u.text);
      List.iter u.images ~f:(fun i ->
        printf "<image %s, %d bytes>\n" i.mime_type (String.length i.data))
    | _ -> ()
  in
  let agent, h =
    make_server
      t
      ~sw
      ~provider:
        (Faux_provider.create ~on_request [ Reply.text "ok"; Reply.text "ok" ])
  in
  call
    t
    h
    ~params:
      (sprintf
         {|{"text": "compare @shot.png", "attachments": ["shot.png"], "images": [{"mime_type": "image/gif", "data": "%s"}]}|}
         F.gif_5x4)
    "prompt";
  Agent.wait_idle agent;
  [%expect
    {|
    [Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).]

    compare @shot.png

    <file path="shot.png">
    Read image file [image/png, 3x2]
    </file>
    <image image/gif, 60 bytes>
    <image image/png, 112 bytes>
    {"type":"response","id":"r1","ok":true,"result":{}}
    |}];
  call
    t
    h
    ~params:
      (sprintf
         {|{"text": "", "images": [{"mime_type": "image/bmp", "data": "%s"}]}|}
         F.bmp_2x2)
    "prompt";
  call
    t
    h
    ~params:{|{"text": "", "images": [{"mime_type": "image/png"}]}|}
    "prompt";
  call
    t
    h
    ~params:
      (sprintf
         {|{"text": "", "images": [{"mime_type": "image/png", "data": "%s"}]}|}
         F.png_3x2)
    "follow_up";
  Agent.wait_idle agent;
  [%expect
    {|
    {"type":"response","id":"r1","ok":false,"error":"unsupported image type image/bmp; models accept image/png, image/jpeg, image/gif and image/webp"}
    {"type":"response","id":"r1","ok":false,"error":"param \"images\" must contain {mime_type, data} objects"}

    <image image/png, 112 bytes>
    {"type":"response","id":"r1","ok":true,"result":{}}
    |}];
  (* The images are in the session and in what clients are sent. *)
  call t h "get_messages";
  [%expect
    {| {"type":"response","id":"r1","ok":true,"result":[{"role":"user","text":"[Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).]\n\ncompare @shot.png\n\n<file path=\"shot.png\">\nRead image file [image/png, 3x2]\n</file>","images":[{"mime_type":"image/gif","data":"R0lGODlhBQAEAPAAAAAA/wAAACH5BAAAAAAALAAAAAAFAAQAAAIEhI+ZBQA7"},{"mime_type":"image/png","data":"iVBORw0KGgoAAAANSUhEUgAAAAMAAAACAQMAAACnuvRZAAAAA1BMVEX/AAAZ4gk3AAAADElEQVQI12NgYGAAAAAEAAEnNCcKAAAAAElFTkSuQmCC"}],"origin":{"body":"compare @shot.png","notes":[{"kind":"client","title":"Using another client","text":"[Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).]"}],"attachments":[{"path":"shot.png"}]},"at":<at>},{"role":"assistant","content":[{"type":"text","text":"ok"}],"stop_reason":{"type":"end_turn"},"usage":{"input":10,"output":5,"cache_read":0},"model":"deepseek-flash","at":<at>},{"role":"user","text":"","images":[{"mime_type":"image/png","data":"iVBORw0KGgoAAAANSUhEUgAAAAMAAAACAQMAAACnuvRZAAAAA1BMVEX/AAAZ4gk3AAAADElEQVQI12NgYGAAAAAEAAEnNCcKAAAAAElFTkSuQmCC"}],"at":<at>},{"role":"assistant","content":[{"type":"text","text":"ok"}],"stop_reason":{"type":"end_turn"},"usage":{"input":10,"output":5,"cache_read":0},"model":"deepseek-flash","at":<at>}]} |}]
;;

let%expect_test "sessions: list, new, switch, fork, rewind" =
  with_agent [ Reply.text "one"; Reply.text "two" ]
  @@ fun t agent h ->
  call t h ~params:{|{"text": "first"}|} "prompt";
  Agent.wait_idle agent;
  let first = (Agent.state agent).session_path in
  call t h "new_session";
  call t h "list_sessions";
  call t h ~params:(sprintf {|{"path": "%s"}|} first) "switch_session";
  call t h ~params:{|{"path": "/nowhere.jsonl"}|} "switch_session";
  let original = Agent.session (current h) in
  let messages = Session.messages original in
  call t h "fork";
  let copy = Agent.session (current h) in
  printf
    "new session: %b, parent: %b, copied both messages: %b, original intact: %b\n"
    (not (String.equal (Session.id original) (Session.id copy)))
    (Option.equal
       String.equal
       (Session.parent copy)
       (Some (Session.id original)))
    (List.length messages = 2
     && List.equal Message.equal messages (Session.messages copy))
    (List.equal Message.equal messages (Session.messages original));
  call t h ~params:{|{"to": "bogus"}|} "rewind";
  [%expect
    {|
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{"state":{"session_id":"<id>","session_path":"$DIR/sessions/<stamp>_<id>.jsonl","session_name":null,"session_description":null,"cwd":"$DIR","git_branch":null,"model":{"id":"deepseek-flash","provider":"deepseek","key":"deepseek/deepseek-flash","name":"DeepSeek V4.1 Flash","context_window":1000000,"max_output":384000,"supports_thinking":true,"thinking_options":["off","default","low","high","max"],"thinking_default":"high","supports_images":true,"legacy":false,"image_limit":{"max_bytes":3538944,"max_dimension":8000},"cost":{"input":0.3,"output":1.2,"cache_read":0.006}},"thinking":"high","running":false,"message_count":0,"usage":{"input":0,"output":0,"cache_read":0},"cost_usd":0,"context_tokens":0,"active_host":"backend","active_host_name":"<host>","hosts":[{"id":"backend","name":"<host>","cwd":"$DIR","session_id":null,"session_name":null,"home":"$HOME"}],"subagents":[],"jobs":[],"budget_usd":null,"reminders":[],"resume_at_ms":null,"approval_mode":"auto","no_host":null,"computer_control":null,"session_rules":[]}}}
    {"type":"response","id":"r1","ok":true,"result":[{"id":"<id>","path":"$DIR/sessions/<stamp>_<id>.jsonl","name":null,"description":null,"cwd":"$DIR","created_at":"<time>","updated_at":"<time>","first_prompt":"first","message_count":2,"failed":false,"pinned":false,"parent":null,"host":null,"repo":null,"worktrees":[],"bytes":<n>,"live":false,"running":false,"background":0,"archived":false}]}
    {"type":"response","id":"r1","ok":true,"result":{"state":{"session_id":"<id>","session_path":"$DIR/sessions/<stamp>_<id>.jsonl","session_name":null,"session_description":null,"cwd":"$DIR","git_branch":null,"model":{"id":"deepseek-flash","provider":"deepseek","key":"deepseek/deepseek-flash","name":"DeepSeek V4.1 Flash","context_window":1000000,"max_output":384000,"supports_thinking":true,"thinking_options":["off","default","low","high","max"],"thinking_default":"high","supports_images":true,"legacy":false,"image_limit":{"max_bytes":3538944,"max_dimension":8000},"cost":{"input":0.3,"output":1.2,"cache_read":0.006}},"thinking":"default","running":false,"message_count":2,"usage":{"input":10,"output":5,"cache_read":0},"cost_usd":9e-06,"context_tokens":10,"active_host":"backend","active_host_name":"<host>","hosts":[{"id":"backend","name":"<host>","cwd":"$DIR","session_id":null,"session_name":null,"home":"$HOME"}],"subagents":[],"jobs":[],"budget_usd":null,"reminders":[],"resume_at_ms":null,"approval_mode":"auto","no_host":null,"computer_control":null,"session_rules":[]}}}
    {"type":"response","id":"r1","ok":false,"error":"no session \"/nowhere.jsonl\""}
    {"type":"response","id":"r1","ok":true,"result":{"state":{"session_id":"<id>","session_path":"$DIR/sessions/<stamp>_<id>.jsonl","session_name":null,"session_description":null,"cwd":"$DIR","git_branch":null,"model":{"id":"deepseek-flash","provider":"deepseek","key":"deepseek/deepseek-flash","name":"DeepSeek V4.1 Flash","context_window":1000000,"max_output":384000,"supports_thinking":true,"thinking_options":["off","default","low","high","max"],"thinking_default":"high","supports_images":true,"legacy":false,"image_limit":{"max_bytes":3538944,"max_dimension":8000},"cost":{"input":0.3,"output":1.2,"cache_read":0.006}},"thinking":"default","running":false,"message_count":2,"usage":{"input":10,"output":5,"cache_read":0},"cost_usd":9e-06,"context_tokens":10,"active_host":"backend","active_host_name":"<host>","hosts":[{"id":"backend","name":"<host>","cwd":"$DIR","session_id":null,"session_name":null,"home":"$HOME"}],"subagents":[],"jobs":[],"budget_usd":null,"reminders":[],"resume_at_ms":null,"approval_mode":"auto","no_host":null,"computer_control":null,"session_rules":[]}}}
    new session: true, parent: true, copied both messages: true, original intact: true
    {"type":"response","id":"r1","ok":false,"error":"(\"no such entry\" (to_ bogus))"}
    |}]
;;

let%expect_test
    "switch_session takes a unique prefix of an id (a session link's)"
  =
  with_agent [ Reply.text "one" ]
  @@ fun t agent h ->
  call t h ~params:{|{"text": "first"}|} "prompt";
  Agent.wait_idle agent;
  let first = (Agent.state agent).session_id in
  call t h "new_session";
  [%expect.output] |> (ignore : string -> unit);
  let switch key =
    let request =
      Json.of_string
        (sprintf
           {|{"id": "r1", "method": "switch_session", "params": {"path": %S}}|}
           key)
    in
    match Rpc_server.handle h.server h.client request with
    | `Object fields
      when Option.is_some (List.Assoc.find fields "error" ~equal:String.equal)
      -> print_endline (mask t (Json.to_string (`Object fields)))
    | (_ : Json.t) ->
      print_s
        [%sexp
          { switched_to_first =
              (String.equal (Session.id (Agent.session (current h))) first
               : bool)
          }]
  in
  switch (String.prefix first 8);
  switch "ffffffffzz";
  [%expect
    {|
    ((switched_to_first true))
    {"type":"response","id":"r1","ok":false,"error":"no session \"ffffffffzz\""}
    |}]
;;

let%expect_test
    "end to end over pipes: request/response framing, invalid JSON, EOF aborts"
  =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let agent, h =
    make_server
      t
      ~sw
      ~provider:
        (Faux_provider.create
           [ Reply.tool_call
               ~id:"c1"
               ~name:"bash"
               ~arguments:{|{"command":"sleep 5"}|}
               ()
           ])
  in
  let in_r, in_w = Eio_unix.pipe sw in
  let out_r, out_w = Eio_unix.pipe sw in
  let output = Buffer.create 4096 in
  let started, notify = Eio.Promise.create () in
  Eio.Fiber.all
    [ (fun () ->
        Rpc_router.serve_connection
          (Rpc_router.single h.server)
          ~input:in_r
          ~output:out_w;
        Rpc_server.shutdown h.server;
        Eio.Flow.close out_w)
    ; (fun () ->
        Eio.Flow.copy_string
          "{\"id\":1,\"method\":\"ping\"}\n\
           not json\n\n\
           {\"id\":2,\"method\":\"prompt\",\"params\":{\"text\":\"go\"}}\n"
          in_w;
        Eio.Promise.await started;
        Eio.Flow.close in_w)
    ; (fun () ->
        let reader = Eio.Buf_read.of_flow out_r ~max_size:(1024 * 1024) in
        try
          while true do
            let line = Eio.Buf_read.line reader in
            Buffer.add_string output (line ^ "\n");
            match Json.member "event" (Json.of_string line) with
            | Some (`String "tool_start") -> Eio.Promise.resolve notify ()
            | _ -> ()
          done
        with
        | End_of_file -> ())
    ];
  let lines = String.split_lines (Buffer.contents output) in
  List.iter lines ~f:(fun line ->
    let json = Json.of_string line in
    let field name =
      Option.value_map (Json.member name json) ~default:"" ~f:Json.to_string
    in
    match field "type" with
    | "\"response\"" ->
      printf
        "response id=%s ok=%s %s\n"
        (field "id")
        (field "ok")
        (field "error")
    | _ -> printf "event %s\n" (field "event"));
  print_s [%sexp (Agent.is_running agent : bool)];
  [%expect
    {|
    response id=1 ok=true
    response id=null ok=false "invalid JSON: json: unexpected string: 'not'"
    event "state"
    event "sessions_changed"
    event "agent_start"
    event "message_start"
    event "message_end"
    event "sessions_changed"
    event "turn_start"
    event "message_start"
    response id=2 ok=true
    event "message_update"
    event "message_update"
    event "message_end"
    event "tool_start"
    false
    |}]
;;

let%expect_test
    "interrupt checks the session and queue head, then sends one batch"
  =
  let tool id =
    Reply.tool_call ~id ~name:"bash" ~arguments:{|{"command":"echo wait"}|} ()
  in
  with_agent [ tool "c1"; tool "c2" ]
  @@ fun t agent h ->
  write t "a.txt" "attachment";
  Agent.set_mode agent ~approval:Ask;
  let first, mark_first = Eio.Promise.create () in
  let second, mark_second = Eio.Promise.create () in
  let starts = ref 0 in
  Agent.subscribe agent ~f:(function
    | Loop Agent_start -> incr starts
    | Loop (Tool_confirm { call_id; _ }) ->
      Eio.Promise.resolve
        (if String.equal call_id "c1" then mark_first else mark_second)
        ()
    | _ -> ());
  let session = Session.id (Agent.session agent) in
  let interrupt session id =
    call
      t
      h
      "interrupt"
      ~params:(sprintf {|{"session_id":"%s","interrupt_id":"%s"}|} session id)
  in
  let head () = Option.value_exn (Agent.interrupt_id agent) in
  Or_error.ok_exn (Agent.prompt agent "start");
  Eio.Promise.await first;
  Or_error.ok_exn (Agent.follow_up ~client_message_id:"follow-1" agent "first");
  assert (Option.is_none (Agent.interrupt_id agent));
  Or_error.ok_exn (Agent.steer agent "same");
  let old = head () in
  Or_error.ok_exn (Agent.steer ~client_message_id:"steer-1" agent "same");
  ignore
    (Agent.remove_queued agent ~queue:Steer ~index:0 ~text:(Some "same")
     |> Or_error.ok_exn
     : Agent.Queued.t);
  let id = head () in
  Or_error.ok_exn (Agent.follow_up agent ~attachments:[ "a.txt" ] "third");
  Or_error.ok_exn (Agent.steer agent ~pasted:[ "paste" ] "fourth");
  interrupt "another" id;
  interrupt session old;
  interrupt session id;
  interrupt session id;
  Or_error.ok_exn (Agent.steer ~client_message_id:"steer-1" agent "same");
  Eio.Promise.await second;
  Or_error.ok_exn (Agent.follow_up ~client_message_id:"follow-1" agent "first");
  Or_error.ok_exn (Agent.steer agent "same");
  interrupt session id;
  let restored = Agent.abort agent in
  Agent.wait_idle agent;
  printf "runs: %d, restored: %s\n" !starts (String.concat restored);
  let ids =
    List.filter_map (Agent.messages agent) ~f:(function
      | Message.User u -> u.client_message_id
      | _ -> None)
  in
  print_s [%sexp (ids : string list)];
  List.iter
    (List.drop (Agent.messages agent) 1)
    ~f:(function
      | User u -> print_endline u.text
      | _ -> ());
  [%expect
    {|
    {"type":"response","id":"r1","ok":false,"error":"session changed: check the queue in the intended session"}
    {"type":"response","id":"r1","ok":false,"error":"turn or oldest steer changed: check the current queue"}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":false,"error":"turn or oldest steer changed: check the current queue"}
    {"type":"response","id":"r1","ok":false,"error":"turn or oldest steer changed: check the current queue"}
    runs: 2, restored: same
    (follow-1 steer-1)
    first
    same
    third

    <file path="a.txt">
    attachment
    </file>
    fourth

    <pasted_text name="Pasted text #1" lines="1">
    paste
    </pasted_text>
    |}]
;;

let%expect_test "abort returns restored messages and emits queue_update" =
  with_agent
    [ Reply.tool_call
        ~id:"c1"
        ~name:"bash"
        ~arguments:{|{"command":"sleep 5"}|}
        ()
    ]
  @@ fun t agent h ->
  let events = Queue.create () in
  Agent.subscribe agent ~f:(fun e -> Queue.enqueue events (Rpc_json.event e));
  call t h ~params:{|{"text": "go"}|} "prompt";
  call t h ~params:{|{"text": "first steer", "pasted": ["a\nb"]}|} "steer";
  call t h ~params:{|{"text": "second follow up", "pasted": ["c"]}|} "follow_up";
  call t h "abort";
  Agent.wait_idle agent;
  Queue.iter events ~f:(fun e -> print_endline (mask t (Json.to_string e)));
  [%expect
    {|
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{"restored":["first steer","second follow up"],"pasted":[["a\nb"],["c"]]}}
    {"type":"event","event":"state","state":{"session_id":"<id>","session_path":"$DIR/sessions/<stamp>_<id>.jsonl","session_name":null,"session_description":null,"cwd":"$DIR","git_branch":null,"model":{"id":"deepseek-flash","provider":"deepseek","key":"deepseek/deepseek-flash","name":"DeepSeek V4.1 Flash","context_window":1000000,"max_output":384000,"supports_thinking":true,"thinking_options":["off","default","low","high","max"],"thinking_default":"high","supports_images":true,"legacy":false,"image_limit":{"max_bytes":3538944,"max_dimension":8000},"cost":{"input":0.3,"output":1.2,"cache_read":0.006}},"thinking":"default","running":true,"message_count":0,"usage":{"input":0,"output":0,"cache_read":0},"cost_usd":0,"context_tokens":0,"active_host":"backend","active_host_name":"<host>","hosts":[{"id":"backend","name":"<host>","cwd":"$DIR","session_id":null,"session_name":null,"home":"$HOME"}],"subagents":[],"jobs":[],"budget_usd":null,"reminders":[],"resume_at_ms":null,"approval_mode":"auto","no_host":null,"computer_control":null,"session_rules":[]}}
    {"type":"event","event":"agent_start"}
    {"type":"event","event":"message_start","message":{"role":"user","text":"[Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).]\n\ngo","origin":{"body":"go","notes":[{"kind":"client","title":"Using another client","text":"[Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).]"}]}}}
    {"type":"event","event":"message_end","message":{"role":"user","text":"[Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).]\n\ngo","origin":{"body":"go","notes":[{"kind":"client","title":"Using another client","text":"[Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).]"}]}}}
    {"type":"event","event":"turn_start"}
    {"type":"event","event":"message_start","message":{"role":"assistant","content":[],"stop_reason":{"type":"end_turn"},"usage":{"input":0,"output":0,"cache_read":0},"model":"deepseek-flash"}}
    {"type":"event","event":"queue_update","steer":1,"follow_up":0,"steer_texts":["first steer"],"follow_up_texts":[],"interrupt_id":"<id>"}
    {"type":"event","event":"queue_update","steer":1,"follow_up":1,"steer_texts":["first steer"],"follow_up_texts":["second follow up"],"interrupt_id":"<id>"}
    {"type":"event","event":"queue_update","steer":0,"follow_up":0,"steer_texts":[],"follow_up_texts":[]}
    {"type":"event","event":"message_end","message":{"role":"assistant","content":[],"stop_reason":{"type":"aborted"},"usage":{"input":20,"output":8,"cache_read":5},"model":"deepseek-flash"}}
    {"type":"event","event":"turn_end","assistant":{"role":"assistant","content":[],"stop_reason":{"type":"aborted"},"usage":{"input":20,"output":8,"cache_read":5},"model":"deepseek-flash"},"tool_results":[]}
    {"type":"event","event":"agent_end","messages":[{"role":"user","text":"[Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).]\n\ngo","origin":{"body":"go","notes":[{"kind":"client","title":"Using another client","text":"[Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).]"}]}},{"role":"assistant","content":[],"stop_reason":{"type":"aborted"},"usage":{"input":20,"output":8,"cache_read":5},"model":"deepseek-flash"}]}
    {"type":"event","event":"state","state":{"session_id":"<id>","session_path":"$DIR/sessions/<stamp>_<id>.jsonl","session_name":null,"session_description":null,"cwd":"$DIR","git_branch":null,"model":{"id":"deepseek-flash","provider":"deepseek","key":"deepseek/deepseek-flash","name":"DeepSeek V4.1 Flash","context_window":1000000,"max_output":384000,"supports_thinking":true,"thinking_options":["off","default","low","high","max"],"thinking_default":"high","supports_images":true,"legacy":false,"image_limit":{"max_bytes":3538944,"max_dimension":8000},"cost":{"input":0.3,"output":1.2,"cache_read":0.006}},"thinking":"default","running":false,"message_count":2,"usage":{"input":20,"output":8,"cache_read":5},"cost_usd":1.413e-05,"context_tokens":20,"active_host":"backend","active_host_name":"<host>","hosts":[{"id":"backend","name":"<host>","cwd":"$DIR","session_id":null,"session_name":null,"home":"$HOME"}],"subagents":[],"jobs":[],"budget_usd":null,"reminders":[],"resume_at_ms":null,"approval_mode":"auto","no_host":null,"computer_control":null,"session_rules":[]}}
    |}]
;;

let%expect_test "auth: status, login via prompt, logout" =
  with_agent []
  @@ fun t _agent h ->
  Login_manager.subscribe h.login ~f:(fun e ->
    print_endline (Json.to_string (Rpc_json.login_event e)));
  call t h "auth_status";
  call t h ~params:{|{"provider": "groq"}|} "login";
  call t h ~params:{|{"provider": "deepseek", "method": "oauth"}|} "login";
  call t h ~params:{|{"provider": "deepseek"}|} "login";
  call t h ~params:{|{"id": "p1", "value": "sk-rpc"}|} "auth_respond";
  Login_manager.wait h.login;
  call t h "auth_status";
  call t h ~params:{|{"provider": "anthropic", "method": "api_key"}|} "login";
  call t h "auth_cancel";
  Login_manager.wait h.login;
  call t h ~params:{|{"provider": "deepseek"}|} "logout";
  [%expect
    {|
    {"type":"response","id":"r1","ok":true,"result":[{"provider":"anthropic","name":"Anthropic","methods":[{"method":"oauth","label":"Anthropic (Claude Pro/Max)"},{"method":"api_key","label":"Anthropic API key"}],"configured":null,"expires_ms":null,"accounts":[]},{"provider":"openai","name":"OpenAI API","methods":[{"method":"api_key","label":"OpenAI API key"}],"configured":null,"expires_ms":null,"accounts":[]},{"provider":"openai-codex","name":"ChatGPT","methods":[{"method":"oauth","label":"ChatGPT Plus/Pro"}],"configured":null,"expires_ms":null,"accounts":[]},{"provider":"deepseek","name":"DeepSeek","methods":[{"method":"api_key","label":"DeepSeek API key"}],"configured":null,"expires_ms":null,"accounts":[]},{"provider":"google-antigravity","name":"Antigravity (Google)","methods":[{"method":"oauth","label":"Antigravity (Google account)"}],"configured":null,"expires_ms":null,"accounts":[]}]}
    {"type":"response","id":"r1","ok":false,"error":"unknown provider \"groq\" (one of: anthropic, openai, openai-codex, deepseek, google-antigravity; or custom to add an OpenAI-compatible endpoint)"}
    {"type":"response","id":"r1","ok":false,"error":"(\"login method not supported by provider\" (provider Deepseek)\n (method_ Oauth))"}
    {"type":"event","event":"auth","kind":"prompt","id":"p1","prompt":"secret","message":"Enter DeepSeek API key"}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"event","event":"auth","kind":"done","provider":"deepseek","method":"api_key","account":"main"}
    {"type":"response","id":"r1","ok":true,"result":[{"provider":"anthropic","name":"Anthropic","methods":[{"method":"oauth","label":"Anthropic (Claude Pro/Max)"},{"method":"api_key","label":"Anthropic API key"}],"configured":null,"expires_ms":null,"accounts":[]},{"provider":"openai","name":"OpenAI API","methods":[{"method":"api_key","label":"OpenAI API key"}],"configured":null,"expires_ms":null,"accounts":[]},{"provider":"openai-codex","name":"ChatGPT","methods":[{"method":"oauth","label":"ChatGPT Plus/Pro"}],"configured":null,"expires_ms":null,"accounts":[]},{"provider":"deepseek","name":"DeepSeek","methods":[{"method":"api_key","label":"DeepSeek API key"}],"configured":{"method":"api_key","source":"stored api key"},"expires_ms":null,"accounts":[{"ref":"deepseek/main","id":"main","label":"DeepSeek API key","method":"api_key","source":"stored api key","default":true,"fallback":false}]},{"provider":"google-antigravity","name":"Antigravity (Google)","methods":[{"method":"oauth","label":"Antigravity (Google account)"}],"configured":null,"expires_ms":null,"accounts":[]}]}
    {"type":"event","event":"auth","kind":"prompt","id":"p2","prompt":"secret","message":"Enter Anthropic API key"}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"event","event":"auth","kind":"failed","provider":"anthropic","error":"login cancelled"}
    {"type":"event","event":"auth","kind":"logged_out","provider":"deepseek"}
    {"type":"response","id":"r1","ok":true,"result":{}}
    |}]
;;

let%expect_test "auth: accounts (add by label, update, logout one)" =
  with_agent []
  @@ fun t agent h ->
  Login_manager.subscribe h.login ~f:(fun e ->
    print_endline (Json.to_string (Rpc_json.login_event e)));
  let accounts () =
    match
      Rpc_server.handle
        h.server
        h.client
        (Json.of_string {|{"id": "r1", "method": "auth_status"}|})
    with
    | `Object fields ->
      (match List.Assoc.find fields ~equal:String.equal "result" with
       | Some (`Array providers) ->
         List.iter providers ~f:(function
           | `Object p ->
             (match List.Assoc.find p ~equal:String.equal "accounts" with
              | Some (`Array (_ :: _ as accounts)) ->
                List.iter accounts ~f:(fun a ->
                  print_endline (Json.to_string a))
              | _ -> ())
           | _ -> ())
       | _ -> ())
    | _ -> ()
  in
  call t h ~params:{|{"provider": "deepseek"}|} "login";
  call t h ~params:{|{"id": "p1", "value": "sk-one"}|} "auth_respond";
  Login_manager.wait h.login;
  call t h ~params:{|{"provider": "deepseek", "label": "Work"}|} "login";
  call t h ~params:{|{"id": "p2", "value": "sk-two"}|} "auth_respond";
  Login_manager.wait h.login;
  call t h ~params:{|{"provider": "deepseek", "account": "Bad Id"}|} "login";
  [%expect
    {|
    {"type":"event","event":"auth","kind":"prompt","id":"p1","prompt":"secret","message":"Enter DeepSeek API key"}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"event","event":"auth","kind":"done","provider":"deepseek","method":"api_key","account":"main"}
    {"type":"event","event":"auth","kind":"prompt","id":"p2","prompt":"secret","message":"Enter DeepSeek API key"}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"event","event":"auth","kind":"done","provider":"deepseek","method":"api_key","account":"work"}
    {"type":"response","id":"r1","ok":false,"error":"\"Bad Id\" is not an account id: use 1 to 32 lowercase letters, digits and -"}
    |}];
  accounts ();
  [%expect
    {|
    {"ref":"deepseek/main","id":"main","label":"DeepSeek API key","method":"api_key","source":"stored api key","default":true,"fallback":false}
    {"ref":"deepseek/work","id":"work","label":"Work","method":"api_key","source":"stored api key","default":false,"fallback":false}
    |}];
  call
    t
    h
    ~params:
      {|{"ref": "deepseek/work", "label": "Job", "default": true, "fallback": true, "before": "deepseek/main"}|}
    "account_update";
  call
    t
    h
    ~params:{|{"ref": "deepseek/nope", "default": true}|}
    "account_update";
  call t h ~params:{|{"ref": "deepseek", "default": true}|} "account_update";
  call
    t
    h
    ~params:{|{"ref": "deepseek/job", "before": "anthropic/main"}|}
    "account_update";
  accounts ();
  [%expect
    {|
    {"type":"event","event":"accounts_changed"}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":false,"error":"DeepSeek has no account \"nope\": it has Job (work), DeepSeek API key (main)"}
    {"type":"response","id":"r1","ok":false,"error":"account ref \"deepseek\" is not <provider>/<account> (as auth_status lists it)"}
    {"type":"response","id":"r1","ok":false,"error":"Anthropic has no account \"main\": it has none"}
    {"ref":"deepseek/work","id":"work","label":"Job","method":"api_key","source":"stored api key","default":true,"fallback":true}
    {"ref":"deepseek/main","id":"main","label":"DeepSeek API key","method":"api_key","source":"stored api key","default":false,"fallback":false}
    |}];
  call t h ~params:{|{"provider": "deepseek", "account": "job"}|} "logout";
  accounts ();
  [%expect
    {|
    {"type":"event","event":"auth","kind":"logged_out","provider":"deepseek","account":"work"}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"ref":"deepseek/main","id":"main","label":"DeepSeek API key","method":"api_key","source":"stored api key","default":true,"fallback":false}
    |}];
  let model () =
    let s = Agent.state agent in
    print_s
      [%sexp (Model.key s.model : string), (s.account : Account_ref.t option)]
  in
  call t h ~params:{|{"provider": "deepseek", "label": "Spare"}|} "login";
  call t h ~params:{|{"id": "p3", "value": "sk-three"}|} "auth_respond";
  Login_manager.wait h.login;
  call t h ~params:{|{"model": "deepseek/deepseek-flash@Spare"}|} "set_model";
  model ();
  call
    t
    h
    ~params:{|{"model": "deepseek/deepseek-flash", "account": "main"}|}
    "set_model";
  model ();
  call t h ~params:{|{"model": "deepseek-flash@nobody"}|} "set_model";
  call t h ~params:{|{"model": "deepseek-flash"}|} "set_model";
  model ();
  [%expect
    {|
    {"type":"event","event":"auth","kind":"prompt","id":"p3","prompt":"secret","message":"Enter DeepSeek API key"}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"event","event":"auth","kind":"done","provider":"deepseek","method":"api_key","account":"spare"}
    {"type":"response","id":"r1","ok":true,"result":{}}
    (deepseek/deepseek-flash ((Own spare)))
    {"type":"response","id":"r1","ok":true,"result":{}}
    (deepseek/deepseek-flash ((Own main)))
    {"type":"response","id":"r1","ok":false,"error":"DeepSeek has no account \"nobody\": it has DeepSeek API key (main), Spare (spare)"}
    {"type":"response","id":"r1","ok":true,"result":{}}
    (deepseek/deepseek-flash ())
    |}]
;;

let%expect_test "session stats" =
  with_agent
    [ Reply.tool_call ~text:"Looking." ~id:"c1" ~name:"ls" ~arguments:"{}" ()
    ; Reply.text "Empty."
    ]
  @@ fun t agent h ->
  call t h ~params:{|{"model": "deepseek-v4-pro"}|} "set_model";
  call t h ~params:{|{"text": "what is here?"}|} "prompt";
  Agent.wait_idle agent;
  call t h "session_stats";
  [%expect
    {|
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{"message_count":4,"turns":2,"tool_calls":{"ls":1},"usage":{"input":30,"output":13,"cache_read":5},"cost_usd":8.47e-05,"context_percent":0.001,"model_changes":1,"compactions":0,"masks":0,"duration_seconds":<t>,"approvals_judged":0,"approvals_cost_usd":0}}
    |}]
;;

let%expect_test "trace: the session's summary, and its Perfetto export" =
  with_agent
    [ Reply.tool_call ~id:"c1" ~name:"ls" ~arguments:"{}" ()
    ; Reply.text "Empty."
    ]
  @@ fun t agent h ->
  let trace params =
    let request =
      Json.of_string
        (sprintf {|{"id": "r1", "method": "trace", "params": %s}|} params)
    in
    match Rpc_server.handle h.server h.client request with
    | `Object fields ->
      (match List.Assoc.find fields ~equal:String.equal "result" with
       | Some (`Object result) ->
         List.iter result ~f:(fun (key, value) ->
           match key, value with
           | "summary", `String s ->
             (* Durations come from the real clock. *)
             List.iter (String.split_lines s) ~f:(fun line ->
               if
                 String.is_suffix line ~suffix:"(12 spans)"
                 || String.is_prefix line ~prefix:"For a timeline"
               then print_endline (mask t line))
           | "perfetto", `Object p ->
             (match List.Assoc.find p ~equal:String.equal "traceEvents" with
              | Some (`Array events) ->
                printf
                  "perfetto: %s\n"
                  (String.concat
                     ~sep:" "
                     (List.filter_map events ~f:(function
                        | `Object e ->
                          (match
                             List.Assoc.find e ~equal:String.equal "cat"
                           with
                           | Some (`String cat) -> Some cat
                           | _ -> None)
                        | _ -> None)))
              | _ -> print_endline "perfetto: no traceEvents")
           | key, value -> printf "%s: %s\n" key (Json.to_string value))
       | _ -> print_endline (Json.to_string (`Object fields)))
    | json -> print_endline (Json.to_string json)
  in
  Or_error.ok_exn (Agent.prompt agent "what is here?");
  Agent.wait_idle agent;
  trace "{}";
  [%expect
    {|
    For a timeline (Perfetto): prigh trace <id> -perfetto trace.json
    level: "default"
    spans: 13
    |}];
  trace {|{"perfetto": true}|};
  [%expect
    {|
    For a timeline (Perfetto): prigh trace <id> -perfetto trace.json
    level: "default"
    spans: 13
    perfetto: prompt mcp_refresh turn model_request connect first_token stream tool turn model_request connect first_token stream
    |}];
  trace {|{"perfetto": 1}|};
  [%expect
    {| {"type":"response","id":"r1","ok":false,"error":"param \"perfetto\" must be a boolean"} |}]
;;

let%expect_test "import, set_session_name, export, clone, set_cwd" =
  with_agent [ Reply.text "unused" ]
  @@ fun t _agent h ->
  let external_dir = Filename.concat t.dir "external" in
  let src = Session.create ~dir:external_dir ~cwd:t.dir () in
  let (_ : Session.Entry.t) =
    Session.append_message src (Message.user "imported question")
  in
  call t h ~params:(sprintf {|{"path": "%s"}|} (Session.path src)) "import";
  call t h "get_state";
  call t h ~params:{|{"name": "imported"}|} "set_session_name";
  call t h "get_state";
  call t h ~params:{|{"format": "markdown"}|} "export";
  call t h ~params:{|{"format": "jsonl"}|} "export";
  call t h ~params:{|{"format": "html"}|} "export";
  call t h ~params:{|{"path": "/nowhere.jsonl"}|} "import";
  call t h "clone";
  let sub = Filename.concat t.dir "sub" in
  Core_unix.mkdir_p sub;
  call t h ~params:(sprintf {|{"path": "%s"}|} sub) "set_cwd";
  call t h "get_state";
  [%expect
    {|
    {"type":"response","id":"r1","ok":true,"result":{"path":"$DIR/sessions/<stamp>_<id>.jsonl"}}
    {"type":"response","id":"r1","ok":true,"result":{"session_id":"<id>","session_path":"$DIR/sessions/<stamp>_<id>.jsonl","session_name":null,"session_description":null,"cwd":"$DIR","git_branch":null,"model":{"id":"deepseek-flash","provider":"deepseek","key":"deepseek/deepseek-flash","name":"DeepSeek V4.1 Flash","context_window":1000000,"max_output":384000,"supports_thinking":true,"thinking_options":["off","default","low","high","max"],"thinking_default":"high","supports_images":true,"legacy":false,"image_limit":{"max_bytes":3538944,"max_dimension":8000},"cost":{"input":0.3,"output":1.2,"cache_read":0.006}},"thinking":"default","running":false,"message_count":1,"usage":{"input":0,"output":0,"cache_read":0},"cost_usd":0,"context_tokens":0,"active_host":"backend","active_host_name":"<host>","hosts":[{"id":"backend","name":"<host>","cwd":"$DIR","session_id":null,"session_name":null,"home":"$HOME"}],"subagents":[],"jobs":[],"budget_usd":null,"reminders":[],"resume_at_ms":null,"approval_mode":"auto","no_host":null,"computer_control":null,"session_rules":[]}}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{"session_id":"<id>","session_path":"$DIR/sessions/<stamp>_<id>.jsonl","session_name":"imported","session_description":null,"cwd":"$DIR","git_branch":null,"model":{"id":"deepseek-flash","provider":"deepseek","key":"deepseek/deepseek-flash","name":"DeepSeek V4.1 Flash","context_window":1000000,"max_output":384000,"supports_thinking":true,"thinking_options":["off","default","low","high","max"],"thinking_default":"high","supports_images":true,"legacy":false,"image_limit":{"max_bytes":3538944,"max_dimension":8000},"cost":{"input":0.3,"output":1.2,"cache_read":0.006}},"thinking":"default","running":false,"message_count":1,"usage":{"input":0,"output":0,"cache_read":0},"cost_usd":0,"context_tokens":0,"active_host":"backend","active_host_name":"<host>","hosts":[{"id":"backend","name":"<host>","cwd":"$DIR","session_id":null,"session_name":null,"home":"$HOME"}],"subagents":[],"jobs":[],"budget_usd":null,"reminders":[],"resume_at_ms":null,"approval_mode":"auto","no_host":null,"computer_control":null,"session_rules":[]}}
    {"type":"response","id":"r1","ok":true,"result":{"path":"$DIR/sessions/exports/<stamp>_<id>.md"}}
    {"type":"response","id":"r1","ok":true,"result":{"path":"$DIR/sessions/exports/<stamp>_<id>.jsonl"}}
    {"type":"response","id":"r1","ok":false,"error":"unknown export format \"html\" (expected markdown or jsonl)"}
    {"type":"response","id":"r1","ok":false,"error":"(Sys_error \"/nowhere.jsonl: No such file or directory\")"}
    {"type":"response","id":"r1","ok":true,"result":{"state":{"session_id":"<id>","session_path":"$DIR/sessions/<stamp>_<id>.jsonl","session_name":"imported","session_description":null,"cwd":"$DIR","git_branch":null,"model":{"id":"deepseek-flash","provider":"deepseek","key":"deepseek/deepseek-flash","name":"DeepSeek V4.1 Flash","context_window":1000000,"max_output":384000,"supports_thinking":true,"thinking_options":["off","default","low","high","max"],"thinking_default":"high","supports_images":true,"legacy":false,"image_limit":{"max_bytes":3538944,"max_dimension":8000},"cost":{"input":0.3,"output":1.2,"cache_read":0.006}},"thinking":"default","running":false,"message_count":1,"usage":{"input":0,"output":0,"cache_read":0},"cost_usd":0,"context_tokens":0,"active_host":"backend","active_host_name":"<host>","hosts":[{"id":"backend","name":"<host>","cwd":"$DIR","session_id":null,"session_name":null,"home":"$HOME"}],"subagents":[],"jobs":[],"budget_usd":null,"reminders":[],"resume_at_ms":null,"approval_mode":"auto","no_host":null,"computer_control":null,"session_rules":[]}}}
    {"type":"response","id":"r1","ok":true,"result":{"cwd":"$DIR/sub","created":false}}
    {"type":"response","id":"r1","ok":true,"result":{"session_id":"<id>","session_path":"$DIR/sessions/<stamp>_<id>.jsonl","session_name":"imported","session_description":null,"cwd":"$DIR/sub","git_branch":null,"model":{"id":"deepseek-flash","provider":"deepseek","key":"deepseek/deepseek-flash","name":"DeepSeek V4.1 Flash","context_window":1000000,"max_output":384000,"supports_thinking":true,"thinking_options":["off","default","low","high","max"],"thinking_default":"high","supports_images":true,"legacy":false,"image_limit":{"max_bytes":3538944,"max_dimension":8000},"cost":{"input":0.3,"output":1.2,"cache_read":0.006}},"thinking":"default","running":false,"message_count":1,"usage":{"input":0,"output":0,"cache_read":0},"cost_usd":0,"context_tokens":0,"active_host":"backend","active_host_name":"<host>","hosts":[{"id":"backend","name":"<host>","cwd":"$DIR/sub","session_id":null,"session_name":null,"home":"$HOME"}],"subagents":[],"jobs":[],"budget_usd":null,"reminders":[],"resume_at_ms":null,"approval_mode":"auto","no_host":null,"computer_control":null,"session_rules":[]}}
    |}]
;;

let%expect_test "config validates preset percentages and ignores old global caps" =
  with_agent []
  @@ fun t _agent h ->
  List.iter [ "1"; "100"; "101"; "0"; "1.5" ] ~f:(fun percent ->
    let request =
      Json.of_string
        (sprintf
           {|{"id":"r","method":"set_config","params":{"config":{"compact_at_tokens":300000,"compact_at_percent":12,"default_compact_percent":%s}}}|}
           percent)
    in
    let response = Rpc_server.handle h.server h.client request in
    let config = Or_error.ok_exn (Config.load ~home:t.dir) in
    printf "%s: %d%%\n" (Json.to_string (Option.value_exn (Json.member "ok" response)))
      (Option.value_exn config.default_compact_percent));
  [%expect
    {|
    true: 1%
    true: 100%
    false: 100%
    false: 100%
    false: 100%
    |}]
;;

let%expect_test "config: get, set, invalid, and the config_changed event" =
  with_agent []
  @@ fun t agent h ->
  Agent.subscribe agent ~f:(fun e ->
    match e with
    | State_changed s ->
      printf
        "state: approval_mode=%s\n"
        (Approval_mode.to_string s.approval_mode)
    | e -> print_endline (Json.to_string (Rpc_json.event e)));
  call t h "get_config";
  call
    t
    h
    ~params:{|{"config": {"scoped_models": ["a", "b"], "confirm_tools": true}}|}
    "set_config";
  call t h "get_config";
  call t h ~params:{|{"config": {"scoped_models": "x"}}|} "set_config";
  call t h ~params:{|{}|} "set_config";
  call t h ~params:{|{"call_id": "nope", "allow": true}|} "tool_confirm_respond";
  [%expect
    {|
    {"type":"response","id":"r1","ok":true,"result":{"scoped_models":[],"approval_mode":"auto","permissions":{"allow":[],"ask":[],"deny":[]},"default_model":null,"default_thinking":null,"fallback_models":[],"default_cwd":null,"default_host":null,"worktrees_dir":"~/.prigh/worktrees","max_budget_usd":null,"resume_on_limit_reset":true,"ask_user_timeout_seconds":300,"archive_after_days":7,"notify":"bell","snippets":[],"auto_background_seconds":30,"generate_model":null,"mask_observations":true,"computer_screenshots":3,"computer_screenshots_max":8,"computer_native":true,"computer_stop_on_input":true,"computer_stop_keybind":"Ctrl+Shift+Escape","computer_monitor":null,"compaction_model":null,"naming_model":null,"approval_model":null,"memory_note_max_bytes":null,"memory_max_notes":null,"trace":"default"}}
    {"type":"event","event":"config_changed","config":{"scoped_models":["a","b"],"approval_mode":"ask","permissions":{"allow":[],"ask":[],"deny":[]},"default_model":null,"default_thinking":null,"fallback_models":[],"default_cwd":null,"default_host":null,"worktrees_dir":"~/.prigh/worktrees","max_budget_usd":null,"resume_on_limit_reset":true,"ask_user_timeout_seconds":300,"archive_after_days":7,"notify":"bell","snippets":[],"auto_background_seconds":30,"generate_model":null,"mask_observations":true,"computer_screenshots":3,"computer_screenshots_max":8,"computer_native":true,"computer_stop_on_input":true,"computer_stop_keybind":"Ctrl+Shift+Escape","computer_monitor":null,"compaction_model":null,"naming_model":null,"approval_model":null,"memory_note_max_bytes":null,"memory_max_notes":null,"trace":"default"}}
    state: approval_mode=ask
    {"type":"response","id":"r1","ok":true,"result":{"scoped_models":["a","b"],"approval_mode":"ask","permissions":{"allow":[],"ask":[],"deny":[]},"default_model":null,"default_thinking":null,"fallback_models":[],"default_cwd":null,"default_host":null,"worktrees_dir":"~/.prigh/worktrees","max_budget_usd":null,"resume_on_limit_reset":true,"ask_user_timeout_seconds":300,"archive_after_days":7,"notify":"bell","snippets":[],"auto_background_seconds":30,"generate_model":null,"mask_observations":true,"computer_screenshots":3,"computer_screenshots_max":8,"computer_native":true,"computer_stop_on_input":true,"computer_stop_keybind":"Ctrl+Shift+Escape","computer_monitor":null,"compaction_model":null,"naming_model":null,"approval_model":null,"memory_note_max_bytes":null,"memory_max_notes":null,"trace":"default"}}
    {"type":"response","id":"r1","ok":true,"result":{"scoped_models":["a","b"],"approval_mode":"ask","permissions":{"allow":[],"ask":[],"deny":[]},"default_model":null,"default_thinking":null,"fallback_models":[],"default_cwd":null,"default_host":null,"worktrees_dir":"~/.prigh/worktrees","max_budget_usd":null,"resume_on_limit_reset":true,"ask_user_timeout_seconds":300,"archive_after_days":7,"notify":"bell","snippets":[],"auto_background_seconds":30,"generate_model":null,"mask_observations":true,"computer_screenshots":3,"computer_screenshots_max":8,"computer_native":true,"computer_stop_on_input":true,"computer_stop_keybind":"Ctrl+Shift+Escape","computer_monitor":null,"compaction_model":null,"naming_model":null,"approval_model":null,"memory_note_max_bytes":null,"memory_max_notes":null,"trace":"default"}}
    {"type":"response","id":"r1","ok":false,"error":"config.scoped_models must be an array of strings"}
    {"type":"response","id":"r1","ok":false,"error":"missing param \"config\""}
    {"type":"response","id":"r1","ok":false,"error":"no pending confirmation for tool call \"nope\""}
    |}]
;;

let%expect_test "shell runs a command, streams tool events, and adds to context"
  =
  with_agent []
  @@ fun t agent h ->
  (* How the pipe splits the output varies, so chunks are joined. *)
  let output = Buffer.create 16 in
  Agent.subscribe agent ~f:(fun e ->
    match e with
    | Loop (Tool_output { chunk; _ }) -> Buffer.add_string output chunk
    | _ ->
      if Buffer.length output > 0
      then (
        printf "tool_output (joined): %S\n" (Buffer.contents output);
        Buffer.clear output);
      print_endline (mask t (Json.to_string (Rpc_json.event e))));
  call
    t
    h
    ~params:{|{"command": "printf 'a\\nb'", "add_to_context": true}|}
    "shell";
  call t h "get_messages";
  [%expect
    {|
    {"type":"event","event":"tool_start","call":{"id":"shell-0","name":"shell","arguments":"{\"command\":\"printf 'a\\\\nb'\"}"}}
    tool_output (joined): "a\nb"
    {"type":"event","event":"tool_end","call":{"id":"shell-0","name":"shell","arguments":"{\"command\":\"printf 'a\\\\nb'\"}"},"result":{"role":"tool_result","tool_call_id":"shell-0","tool_name":"shell","text":"a\nb","is_error":false}}
    {"type":"event","event":"message_start","message":{"role":"user","text":"$ printf 'a\\nb'\na\nb","origin":{"source":{"kind":"shell","title":"Output of $ printf 'a\\nb' added to the context"}}}}
    {"type":"event","event":"message_end","message":{"role":"user","text":"$ printf 'a\\nb'\na\nb","origin":{"source":{"kind":"shell","title":"Output of $ printf 'a\\nb' added to the context"}}}}
    {"type":"event","event":"state","state":{"session_id":"<id>","session_path":"$DIR/sessions/<stamp>_<id>.jsonl","session_name":null,"session_description":null,"cwd":"$DIR","git_branch":null,"model":{"id":"deepseek-flash","provider":"deepseek","key":"deepseek/deepseek-flash","name":"DeepSeek V4.1 Flash","context_window":1000000,"max_output":384000,"supports_thinking":true,"thinking_options":["off","default","low","high","max"],"thinking_default":"high","supports_images":true,"legacy":false,"image_limit":{"max_bytes":3538944,"max_dimension":8000},"cost":{"input":0.3,"output":1.2,"cache_read":0.006}},"thinking":"default","running":false,"message_count":1,"usage":{"input":0,"output":0,"cache_read":0},"cost_usd":0,"context_tokens":0,"active_host":"backend","active_host_name":"<host>","hosts":[{"id":"backend","name":"<host>","cwd":"$DIR","session_id":null,"session_name":null,"home":"$HOME"}],"subagents":[],"jobs":[],"budget_usd":null,"reminders":[],"resume_at_ms":null,"approval_mode":"auto","no_host":null,"computer_control":null,"session_rules":[]}}
    {"type":"response","id":"r1","ok":true,"result":{"text":"a\nb","is_error":false}}
    {"type":"response","id":"r1","ok":true,"result":[{"role":"user","text":"$ printf 'a\\nb'\na\nb","origin":{"source":{"kind":"shell","title":"Output of $ printf 'a\\nb' added to the context"}},"at":<at>}]}
    |}]
;;

let%expect_test "shell without add_to_context leaves messages unchanged" =
  with_agent []
  @@ fun t _agent h ->
  call
    t
    h
    ~params:{|{"command": "printf 'a\\nb'", "add_to_context": false}|}
    "shell";
  call t h ~params:{|{"command": "exit 3", "add_to_context": false}|} "shell";
  call t h "get_messages";
  [%expect
    {|
    {"type":"response","id":"r1","ok":true,"result":{"text":"a\nb","is_error":false}}
    {"type":"response","id":"r1","ok":true,"result":{"text":"[exit code 3]","is_error":true}}
    {"type":"response","id":"r1","ok":true,"result":[]}
    |}]
;;

let%expect_test "shell refuses while a run is in progress" =
  with_agent [ Reply.text "done" ]
  @@ fun t agent h ->
  call t h ~params:{|{"text": "go"}|} "prompt";
  call t h ~params:{|{"command": "echo hi", "add_to_context": false}|} "shell";
  Agent.wait_idle agent;
  [%expect
    {|
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":false,"error":"cannot run a shell command while a run is in progress"}
    |}]
;;

let%expect_test "dequeue returns queued messages and null when empty" =
  with_agent [ Reply.text "done" ]
  @@ fun t agent h ->
  call t h ~params:{|{"text": "go"}|} "prompt";
  call t h ~params:{|{"text": "steer one"}|} "steer";
  call t h ~params:{|{"text": "follow up", "pasted": ["log"]}|} "follow_up";
  call t h "dequeue";
  call t h "dequeue";
  call t h "dequeue";
  Agent.wait_idle agent;
  [%expect
    {|
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{"text":"follow up","attachments":[],"pasted":["log"]}}
    {"type":"response","id":"r1","ok":true,"result":{"text":"steer one","attachments":[]}}
    {"type":"response","id":"r1","ok":true,"result":null}
    |}]
;;

let%expect_test "remove_queued removes a queued message by queue and index" =
  with_agent [ Reply.text "done"; Reply.text "after" ]
  @@ fun t agent h ->
  call t h ~params:{|{"text": "go"}|} "prompt";
  call t h ~params:{|{"text": "steer one"}|} "steer";
  call t h ~params:{|{"text": "steer two"}|} "steer";
  call t h ~params:{|{"text": "later"}|} "follow_up";
  call
    t
    h
    ~params:{|{"queue": "steer", "index": 1, "text": "steer two"}|}
    "remove_queued";
  call
    t
    h
    ~params:{|{"queue": "steer", "index": 1, "text": "steer two"}|}
    "remove_queued";
  call t h ~params:{|{"queue": "follow_up", "index": 0}|} "remove_queued";
  call t h ~params:{|{"queue": "later", "index": 0}|} "remove_queued";
  call t h ~params:{|{"queue": "steer", "index": -1}|} "remove_queued";
  call t h "get_pending";
  Agent.wait_idle agent;
  [%expect
    {|
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{"text":"steer two","attachments":[]}}
    {"type":"response","id":"r1","ok":false,"error":"that message is no longer queued: it was delivered or removed already"}
    {"type":"response","id":"r1","ok":true,"result":{"text":"later","attachments":[]}}
    {"type":"response","id":"r1","ok":false,"error":"param \"queue\" is \"later\": use \"steer\" or \"follow_up\""}
    {"type":"response","id":"r1","ok":false,"error":"param \"index\" must be a natural number"}
    {"type":"response","id":"r1","ok":true,"result":{"steer_texts":["steer one"],"follow_up_texts":[],"agents":[],"confirms":[],"questions":[],"interrupt_id":"<id>"}}
    |}]
;;

let%expect_test
    "steer_agent, dequeue_agent and remove_agent_queued say what is wrong"
  =
  with_agent [ Reply.text "done" ]
  @@ fun t agent h ->
  call t h ~params:{|{"agent_id": "a1", "text": "hi"}|} "steer_agent";
  call t h ~params:{|{"text": "hi"}|} "steer_agent";
  call
    t
    h
    ~params:{|{"agent_id": "a1", "text": "hi", "mode": "later"}|}
    "steer_agent";
  call t h ~params:{|{"agent_id": "a1"}|} "dequeue_agent";
  call
    t
    h
    ~params:{|{"agent_id": "a1", "queue": "steer", "index": 0}|}
    "remove_agent_queued";
  call t h "get_pending";
  Agent.wait_idle agent;
  [%expect
    {|
    {"type":"response","id":"r1","ok":false,"error":"unknown subagent \"a1\"; known: none"}
    {"type":"response","id":"r1","ok":false,"error":"missing param \"agent_id\""}
    {"type":"response","id":"r1","ok":false,"error":"param \"mode\" is \"later\": use \"steer\" or \"follow_up\""}
    {"type":"response","id":"r1","ok":false,"error":"unknown subagent \"a1\"; known: none"}
    {"type":"response","id":"r1","ok":false,"error":"unknown subagent \"a1\"; known: none"}
    {"type":"response","id":"r1","ok":true,"result":{"steer_texts":[],"follow_up_texts":[],"agents":[],"confirms":[],"questions":[]}}
    |}]
;;

let is_exec json =
  match Json.member "event" json with
  | Some (`String "tool_exec") -> true
  | _ -> false
;;

let exec_name json =
  match Json.member "name" json with
  | Some (`String name) -> name
  | _ -> ""
;;

(* Yields until the server pushes a [tool_exec] for a real tool to [sent].
   The [$instructions] lookup that every run starts with is answered on the
   host's behalf (no instruction files), printing that it happened. *)
let wait_for_exec (h : H.t) client sent =
  let rec go n =
    match Queue.find sent ~f:is_exec with
    | Some json when String.equal (exec_name json) Host_ops.instructions_op ->
      Queue.filter_inplace sent ~f:(fun j -> not (phys_equal j json));
      let exec_id =
        match Json.member "exec_id" json with
        | Some (`String id) -> id
        | _ -> ""
      in
      printf "(host answered %s)\n" Host_ops.instructions_op;
      ignore
        (Rpc_server.handle
           h.server
           client
           (Json.of_string
              (sprintf
                 {|{"id": 0, "method": "tool_exec_result", "params": {"exec_id": "%s", "text": "[]"}}|}
                 exec_id))
         : Json.t);
      go n
    | Some json -> json
    | None ->
      if n = 0 then failwith "no tool_exec";
      Eio.Fiber.yield ();
      go (n - 1)
  in
  go 1000
;;

(* A second client that advertises tools becomes the session's active host
   (tools default to the frontend); its [tool_exec] events are answered
   through [tool_exec_output]/[tool_exec_result]. *)
let%expect_test "remote tool host: exec round trip, switch, disconnect" =
  with_agent
    [ Reply.tool_call ~id:"c1" ~name:"bash" ~arguments:{|{"command":"x"}|} ()
    ; Reply.text "done"
    ; Reply.tool_call ~id:"c2" ~name:"ls" ~arguments:"{}" ()
    ; Reply.text "done again"
    ]
  @@ fun t agent h ->
  let sent = Queue.create () in
  let laptop = Rpc_server.connect h.server ~send:(Queue.enqueue sent) in
  let call_as client ?(params = "{}") meth =
    let request =
      Json.of_string
        (sprintf {|{"id": "r2", "method": "%s", "params": %s}|} meth params)
    in
    print_endline
      (mask t (Json.to_string (Rpc_server.handle h.server client request)))
  in
  call_as
    laptop
    ~params:
      (hello_params
         ~session:agent
         {|"name": "laptop", "tools": true, "cwd": "/home/me/proj"|})
    "hello";
  let state = Agent.state agent in
  print_endline (mask t (sprintf "%s %s" state.active_host state.cwd));
  (* The exec goes only to the host client. *)
  Queue.clear sent;
  Queue.clear h.sent;
  call t h ~params:{|{"text": "run it"}|} "prompt";
  let exec = wait_for_exec h laptop sent in
  let exec_id =
    match Json.member "exec_id" exec with
    | Some (`String id) -> id
    | _ -> ""
  in
  print_endline (mask t (Json.to_string exec));
  printf "default client saw tool_exec: %b\n" (Queue.exists h.sent ~f:is_exec);
  call_as
    laptop
    ~params:(sprintf {|{"exec_id": "%s", "chunk": "partial\n"}|} exec_id)
    "tool_exec_output";
  call_as
    laptop
    ~params:
      (sprintf
         {|{"exec_id": "%s", "text": "partial\nall\n", "is_error": false}|}
         exec_id)
    "tool_exec_result";
  call_as laptop ~params:{|{"exec_id": "nope", "text": ""}|} "tool_exec_result";
  Agent.wait_idle agent;
  List.iter (Agent.messages agent) ~f:(function
    | Message.Tool_result r -> printf "tool_result: %S\n" r.text
    | _ -> ());
  [%expect
    {|
    {"type":"response","id":"r2","ok":true,"result":{"client_id":"client-2","host_id":"client-2","namespace":null,"user":null,"superuser":false,"features":["pasted_text","client_message_id"],"state":{"session_id":"<id>","session_path":"$DIR/sessions/<stamp>_<id>.jsonl","session_name":null,"session_description":null,"cwd":"/home/me/proj","git_branch":null,"model":{"id":"deepseek-flash","provider":"deepseek","key":"deepseek/deepseek-flash","name":"DeepSeek V4.1 Flash","context_window":1000000,"max_output":384000,"supports_thinking":true,"thinking_options":["off","default","low","high","max"],"thinking_default":"high","supports_images":true,"legacy":false,"image_limit":{"max_bytes":3538944,"max_dimension":8000},"cost":{"input":0.3,"output":1.2,"cache_read":0.006}},"thinking":"default","running":false,"message_count":0,"usage":{"input":0,"output":0,"cache_read":0},"cost_usd":0,"context_tokens":0,"active_host":"client-2","active_host_name":"laptop","hosts":[{"id":"backend","name":"<host>","cwd":"$DIR","session_id":null,"session_name":null,"home":"$HOME"},{"id":"client-2","name":"laptop","cwd":"/home/me/proj","session_id":"<id>","session_name":null}],"subagents":[],"jobs":[],"budget_usd":null,"reminders":[],"resume_at_ms":null,"approval_mode":"auto","no_host":null,"computer_control":null,"session_rules":[]}}}
    client-2 /home/me/proj
    {"type":"response","id":"r1","ok":true,"result":{}}
    (host answered $instructions)
    {"type":"event","event":"tool_exec","host":"client-2","session_id":"<id>","exec_id":"<id>/c1-1","call_id":"c1","name":"bash","arguments":{"command":"x","timeout":3600},"cwd":"/home/me/proj"}
    default client saw tool_exec: false
    {"type":"response","id":"r2","ok":true,"result":{}}
    {"type":"response","id":"r2","ok":true,"result":{}}
    {"type":"response","id":"r2","ok":false,"error":"no tool execution \"nope\""}
    tool_result: "partial\nall\n"
    |}];
  (* Switch back to the backend, then drop the laptop: an unknown host is
     refused, the backend runs the next call itself. *)
  call t h ~params:{|{"host": "nobody"}|} "set_active_host";
  call t h ~params:{|{"host": "backend"}|} "set_active_host";
  Rpc_server.disconnect h.server laptop;
  print_endline
    (mask t (Sexp.to_string [%sexp (Agent.hosts agent : Agent.Host.t list)]));
  call t h ~params:{|{"text": "again"}|} "prompt";
  Agent.wait_idle agent;
  List.iter
    (List.drop (Agent.messages agent) 4)
    ~f:(function
      | Message.Tool_result r -> printf "tool_result: %S\n" r.text
      | _ -> ());
  [%expect
    {|
    {"type":"response","id":"r1","ok":false,"error":"unknown tool host \"nobody\""}
    {"type":"response","id":"r1","ok":true,"result":{"cwd":"$DIR","created":false}}
    (((id backend)(name <host>)(cwd $DIR)(session_id())(session_name())(home $HOME)(git_location)))
    {"type":"response","id":"r1","ok":true,"result":{}}
    tool_result: "sessions/\n"
    |}]
;;

let%expect_test "remote tool host: disconnect mid-call fails the call" =
  with_agent
    [ Reply.tool_call ~id:"c1" ~name:"bash" ~arguments:{|{"command":"x"}|} ()
    ; Reply.text "done"
    ; Reply.tool_call ~id:"c2" ~name:"bash" ~arguments:{|{"command":"y"}|} ()
    ; Reply.text "done"
    ]
  @@ fun t agent h ->
  let sent = Queue.create () in
  let laptop = Rpc_server.connect h.server ~send:(Queue.enqueue sent) in
  ignore
    (Rpc_server.handle
       h.server
       laptop
       (Json.of_string
          (sprintf
             {|{"id": 1, "method": "hello", "params": %s}|}
             (hello_params ~session:agent {|"name": "laptop", "tools": true|})))
     : Json.t);
  call t h ~params:{|{"text": "run it"}|} "prompt";
  ignore (wait_for_exec h laptop sent : Json.t);
  Rpc_server.disconnect h.server laptop;
  Agent.wait_idle agent;
  print_s [%sexp ((Agent.state agent).active_host : string)];
  List.iter (Agent.messages agent) ~f:(function
    | Message.Tool_result r -> printf "tool_result: %S\n" r.text
    | _ -> ());
  (* With the host gone, the next call fails immediately. *)
  call t h ~params:{|{"text": "and again"}|} "prompt";
  Agent.wait_idle agent;
  List.iter
    (List.drop (Agent.messages agent) 4)
    ~f:(function
      | Message.Tool_result r -> printf "tool_result: %S\n" r.text
      | _ -> ());
  [%expect
    {|
    {"type":"response","id":"r1","ok":true,"result":{}}
    (host answered $instructions)
    client-2
    tool_result: "[the tool host disconnected during this call, so its result is lost: run it again if you still need it]"
    {"type":"response","id":"r1","ok":false,"error":"tool host \"laptop\" is not connected: /host picks another"}
    |}]
;;

(* Hosts are global: a client attached to one session can run the tools of
   another, while still serving its own. *)
let%expect_test "remote tool host: attached to another session" =
  with_agent
    [ Reply.tool_call ~id:"c1" ~name:"bash" ~arguments:{|{"command":"x"}|} ()
    ; Reply.text "done"
    ; Reply.tool_call ~id:"c2" ~name:"bash" ~arguments:{|{"command":"y"}|} ()
    ; Reply.text "done"
    ]
  @@ fun t agent h ->
  let sent = Queue.create () in
  let laptop = Rpc_server.connect h.server ~send:(Queue.enqueue sent) in
  let handle_as client ?(params = "{}") meth =
    Rpc_server.handle
      h.server
      client
      (Json.of_string
         (sprintf {|{"id": "r2", "method": "%s", "params": %s}|} meth params))
  in
  let call_as client ?params meth =
    print_endline (mask t (Json.to_string (handle_as client ?params meth)))
  in
  let show_hosts label a =
    printf
      "%s: active=%s hosts=%s\n"
      label
      (Agent.active_host a)
      (mask t (Sexp.to_string [%sexp (Agent.hosts a : Agent.Host.t list)]))
  in
  ignore
    (handle_as
       laptop
       ~params:
         (hello_params
            ~session:agent
            {|"name": "laptop", "tools": true, "cwd": "/home/me/proj"|})
       "hello"
     : Json.t);
  call_as laptop "new_session";
  let other = Rpc_server.agent_of_client h.server laptop in
  call_as laptop ~params:{|{"name": "side"}|} "set_session_name";
  call_as h.client ~params:{|{"host": "client-2"}|} "set_active_host";
  show_hosts "main" agent;
  show_hosts "side" other;
  [%expect
    {|
    {"type":"response","id":"r2","ok":true,"result":{"state":{"session_id":"<id>","session_path":"$DIR/sessions/<stamp>_<id>.jsonl","session_name":null,"session_description":null,"cwd":"/home/me/proj","git_branch":null,"model":{"id":"deepseek-flash","provider":"deepseek","key":"deepseek/deepseek-flash","name":"DeepSeek V4.1 Flash","context_window":1000000,"max_output":384000,"supports_thinking":true,"thinking_options":["off","default","low","high","max"],"thinking_default":"high","supports_images":true,"legacy":false,"image_limit":{"max_bytes":3538944,"max_dimension":8000},"cost":{"input":0.3,"output":1.2,"cache_read":0.006}},"thinking":"high","running":false,"message_count":0,"usage":{"input":0,"output":0,"cache_read":0},"cost_usd":0,"context_tokens":0,"active_host":"client-2","active_host_name":"laptop","hosts":[{"id":"backend","name":"<host>","cwd":"/home/me/proj","session_id":null,"session_name":null,"home":"$HOME"},{"id":"client-2","name":"laptop","cwd":"/home/me/proj","session_id":"<id>","session_name":null}],"subagents":[],"jobs":[],"budget_usd":null,"reminders":[],"resume_at_ms":null,"approval_mode":"auto","no_host":null,"computer_control":null,"session_rules":[]}}}
    {"type":"response","id":"r2","ok":true,"result":{}}
    {"type":"response","id":"r2","ok":true,"result":{"cwd":"/home/me/proj","created":false}}
    main: active=client-2 hosts=(((id backend)(name <host>)(cwd $DIR)(session_id())(session_name())(home $HOME)(git_location))((id client-2)(name laptop)(cwd /home/me/proj)(session_id(<id>))(session_name(side))))
    side: active=client-2 hosts=(((id backend)(name <host>)(cwd /home/me/proj)(session_id())(session_name())(home $HOME)(git_location))((id client-2)(name laptop)(cwd /home/me/proj)(session_id(<id>))(session_name(side))))
    |}];
  (* The main session's exec goes to the laptop, whose reply is routed back
     by exec id rather than to its own session. *)
  let answer exec =
    let exec_id =
      match Json.member "exec_id" exec with
      | Some (`String id) -> id
      | _ -> ""
    in
    print_endline (mask t (Json.to_string exec));
    call_as
      laptop
      ~params:
        (sprintf
           {|{"exec_id": "%s", "text": "ran %s"}|}
           exec_id
           (exec_name exec))
      "tool_exec_result"
  in
  call t h ~params:{|{"text": "run it"}|} "prompt";
  answer (wait_for_exec h laptop sent);
  Agent.wait_idle agent;
  Queue.clear sent;
  call_as laptop ~params:{|{"text": "run mine"}|} "prompt";
  answer (wait_for_exec h laptop sent);
  Agent.wait_idle other;
  let results a =
    List.filter_map (Agent.messages a) ~f:(function
      | Message.Tool_result r -> Some r.text
      | _ -> None)
  in
  print_s
    [%sexp
      { main = (results agent : string list)
      ; side = (results other : string list)
      }];
  [%expect
    {|
    {"type":"response","id":"r1","ok":true,"result":{}}
    (host answered $instructions)
    {"type":"event","event":"tool_exec","host":"client-2","session_id":"<id>","exec_id":"<id>/c1-1","call_id":"c1","name":"bash","arguments":{"command":"x","timeout":3600},"cwd":"/home/me/proj"}
    {"type":"response","id":"r2","ok":true,"result":{}}
    {"type":"response","id":"r2","ok":true,"result":{}}
    (host answered $instructions)
    {"type":"event","event":"tool_exec","host":"client-2","session_id":"<id>","exec_id":"<id>/c2-1","call_id":"c2","name":"bash","arguments":{"command":"y","timeout":3600},"cwd":"/home/me/proj"}
    {"type":"response","id":"r2","ok":true,"result":{}}
    ((main ("ran bash")) (side ("ran bash")))
    |}];
  (* Dropping tools in a later hello removes the host from every session. *)
  ignore (handle_as laptop ~params:{|{"name": "laptop"}|} "hello" : Json.t);
  show_hosts "main" agent;
  show_hosts "side" other;
  [%expect
    {|
    main: active=client-2 hosts=(((id backend)(name <host>)(cwd $DIR)(session_id())(session_name())(home $HOME)(git_location)))
    side: active=client-2 hosts=(((id backend)(name <host>)(cwd /home/me/proj)(session_id())(session_name())(home $HOME)(git_location)))
    |}]
;;

(* [@] completion lists paths on the active tool host, under the session cwd:
   the backend's own filesystem by default, a connected frontend's after
   [set_active_host]. *)
let%expect_test "list_paths: on the backend, then routed to a remote host" =
  with_agent []
  @@ fun t agent h ->
  List.iter [ "src/sub"; "docs"; ".git/objects"; "_build/default" ] ~f:(fun d ->
    Core_unix.mkdir_p (Filename.concat t.dir d));
  List.iter
    [ "src/app.ml"
    ; "src/sub/deep.ml"
    ; "docs/README.md"
    ; ".git/HEAD"
    ; "_build/x"
    ]
    ~f:(fun f -> Out_channel.write_all (Filename.concat t.dir f) ~data:"");
  call t h "list_paths";
  call t h ~params:{|{"prefix": "APP"}|} "list_paths";
  call t h ~params:{|{"prefix": "zzz"}|} "list_paths";
  [%expect
    {|
    {"type":"response","id":"r1","ok":true,"result":["docs/","docs/README.md","src/","src/app.ml","src/sub/","src/sub/deep.ml"]}
    {"type":"response","id":"r1","ok":true,"result":["src/app.ml"]}
    {"type":"response","id":"r1","ok":true,"result":[]}
    |}];
  let sent = Queue.create () in
  let laptop = Rpc_server.connect h.server ~send:(Queue.enqueue sent) in
  let call_as client ?(params = "{}") meth =
    Rpc_server.handle
      h.server
      client
      (Json.of_string
         (sprintf {|{"id": "r2", "method": "%s", "params": %s}|} meth params))
  in
  ignore
    (call_as
       laptop
       ~params:
         (hello_params
            ~session:agent
            {|"name": "laptop", "tools": true, "cwd": "/home/me/proj"|})
       "hello"
     : Json.t);
  (* The request blocks until the host answers, so answer from another fiber. *)
  Eio.Fiber.both
    (fun () -> call t h ~params:{|{"prefix": "ma"}|} "list_paths")
    (fun () ->
       let rec wait () =
         match Queue.find sent ~f:is_exec with
         | Some json -> json
         | None ->
           Eio.Fiber.yield ();
           wait ()
       in
       let exec = wait () in
       print_endline (mask t (Json.to_string exec));
       let exec_id =
         match Json.member "exec_id" exec with
         | Some (`String id) -> id
         | _ -> ""
       in
       ignore
         (call_as
            laptop
            ~params:
              (sprintf
                 {|{"exec_id": "%s", "text": "[\"main.ml\",\"src/main.ml\"]", "is_error": false}|}
                 exec_id)
            "tool_exec_result"
          : Json.t));
  [%expect
    {|
    {"type":"event","event":"tool_exec","host":"client-2","session_id":"<id>","exec_id":"<id>/list_paths-0","call_id":"list_paths","name":"$list_paths","arguments":{"prefix":"ma"},"cwd":"/home/me/proj"}
    {"type":"response","id":"r1","ok":true,"result":["main.ml","src/main.ml"]}
    |}]
;;

let%expect_test "each client starts in its own, unsaved session" =
  with_agent [ Reply.text "hi" ]
  @@ fun t agent h ->
  let sent = Queue.create () in
  let other = Rpc_server.connect h.server ~send:(Queue.enqueue sent) in
  let session_of client =
    Session.id (Agent.session (Rpc_server.agent_of_client h.server client))
  in
  print_s
    [%sexp
      { same_session =
          (String.equal (session_of h.client) (session_of other) : bool)
      ; files =
          (Session.list ~dir:(Filename.concat t.dir "sessions") |> List.length
           : int)
      }];
  [%expect {| ((same_session false) (files 0)) |}];
  (* Joining an existing session by id; the abandoned empty one leaves no
     trace, while a prompt saves the shared one. *)
  ignore
    (Rpc_server.handle
       h.server
       other
       (Json.of_string
          (sprintf
             {|{"id": 1, "method": "hello", "params": %s}|}
             (hello_params ~session:agent {|"name": "second"|})))
     : Json.t);
  call t h ~params:{|{"text": "hello"}|} "prompt";
  Agent.wait_idle agent;
  print_s
    [%sexp
      { same_session =
          (String.equal (session_of h.client) (session_of other) : bool)
      ; files =
          (Session.list ~dir:(Filename.concat t.dir "sessions") |> List.length
           : int)
      }];
  [%expect
    {|
    {"type":"response","id":"r1","ok":true,"result":{}}
    ((same_session true) (files 1))
    |}];
  (* Disconnecting everyone drops the idle session from memory; it is still
     listed from disk. *)
  Rpc_server.disconnect h.server other;
  Rpc_server.disconnect h.server h.client;
  call t h "list_sessions";
  [%expect
    {| {"type":"response","id":"r1","ok":true,"result":[{"id":"<id>","path":"$DIR/sessions/<stamp>_<id>.jsonl","name":null,"description":null,"cwd":"$DIR","created_at":"<time>","updated_at":"<time>","first_prompt":"hello","message_count":2,"failed":false,"pinned":false,"parent":null,"host":null,"repo":null,"worktrees":[],"bytes":<n>,"live":false,"running":false,"background":0,"archived":false}]} |}]
;;

let%expect_test "list_dirs: on the active host, or a named one" =
  with_agent []
  @@ fun t agent h ->
  List.iter [ "alpha/one"; "alpha/two"; "beta" ] ~f:(fun d ->
    Core_unix.mkdir_p (Filename.concat t.dir d));
  call t h "list_dirs";
  call t h ~params:{|{"prefix": "alpha/"}|} "list_dirs";
  call t h ~params:{|{"host": "nope"}|} "list_dirs";
  [%expect
    {|
    {"type":"response","id":"r1","ok":true,"result":["alpha/","beta/"]}
    {"type":"response","id":"r1","ok":true,"result":["alpha/one/","alpha/two/"]}
    {"type":"response","id":"r1","ok":false,"error":"unknown tool host \"nope\""}
    |}];
  let sent = Queue.create () in
  let laptop = Rpc_server.connect h.server ~send:(Queue.enqueue sent) in
  let call_as client ?(params = "{}") meth =
    Rpc_server.handle
      h.server
      client
      (Json.of_string
         (sprintf {|{"id": "r2", "method": "%s", "params": %s}|} meth params))
  in
  ignore
    (call_as
       laptop
       ~params:
         (hello_params
            ~session:agent
            {|"name": "laptop", "tools": true, "cwd": "/home/me/proj"|})
       "hello"
     : Json.t);
  (* The laptop took over as the active host; the backend can still be
     asked for by id, and the request for the laptop is routed there with
     the session's cwd on it. *)
  call t h ~params:{|{"host": "backend", "prefix": "b"}|} "list_dirs";
  Eio.Fiber.both
    (fun () -> call t h ~params:{|{"prefix": "~/de"}|} "list_dirs")
    (fun () ->
       let rec wait () =
         match Queue.find sent ~f:is_exec with
         | Some json -> json
         | None ->
           Eio.Fiber.yield ();
           wait ()
       in
       let exec = wait () in
       print_endline (mask t (Json.to_string exec));
       let exec_id =
         match Json.member "exec_id" exec with
         | Some (`String id) -> id
         | _ -> ""
       in
       ignore
         (call_as
            laptop
            ~params:
              (sprintf
                 {|{"exec_id": "%s", "text": "[\"~/dev/\"]", "is_error": false}|}
                 exec_id)
            "tool_exec_result"
          : Json.t));
  [%expect
    {|
    {"type":"response","id":"r1","ok":true,"result":["beta/"]}
    {"type":"event","event":"tool_exec","host":"client-2","session_id":"<id>","exec_id":"<id>/list_dirs-0","call_id":"list_dirs","name":"$list_dirs","arguments":{"prefix":"~/de"},"cwd":"/home/me/proj"}
    {"type":"response","id":"r1","ok":true,"result":["~/dev/"]}
    |}]
;;

let%expect_test "change_default saves the current model and thinking level" =
  with_agent []
  @@ fun t agent h ->
  Agent.subscribe agent ~f:(function
    | Config_changed _ as e -> print_endline (Json.to_string (Rpc_json.event e))
    | _ -> ());
  call t h ~params:{|{"model": "deepseek-v4-pro"}|} "set_model";
  call t h ~params:{|{"thinking": "max"}|} "set_thinking";
  call t h "change_default";
  call t h "get_config";
  call t h "new_session";
  let s = Agent.state (current h) in
  print_s [%sexp (Model.key s.model : string), (s.thinking : Thinking.t)];
  [%expect
    {|
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"event","event":"config_changed","config":{"scoped_models":[],"approval_mode":"auto","permissions":{"allow":[],"ask":[],"deny":[]},"default_model":"deepseek/deepseek-v4-pro","default_thinking":"max","fallback_models":[],"default_cwd":null,"default_host":null,"worktrees_dir":"~/.prigh/worktrees","max_budget_usd":null,"resume_on_limit_reset":true,"ask_user_timeout_seconds":300,"archive_after_days":7,"notify":"bell","snippets":[],"auto_background_seconds":30,"generate_model":null,"mask_observations":true,"computer_screenshots":3,"computer_screenshots_max":8,"computer_native":true,"computer_stop_on_input":true,"computer_stop_keybind":"Ctrl+Shift+Escape","computer_monitor":null,"compaction_model":null,"naming_model":null,"approval_model":null,"memory_note_max_bytes":null,"memory_max_notes":null,"trace":"default"}}
    {"type":"response","id":"r1","ok":true,"result":{"scoped_models":[],"approval_mode":"auto","permissions":{"allow":[],"ask":[],"deny":[]},"default_model":"deepseek/deepseek-v4-pro","default_thinking":"max","fallback_models":[],"default_cwd":null,"default_host":null,"worktrees_dir":"~/.prigh/worktrees","max_budget_usd":null,"resume_on_limit_reset":true,"ask_user_timeout_seconds":300,"archive_after_days":7,"notify":"bell","snippets":[],"auto_background_seconds":30,"generate_model":null,"mask_observations":true,"computer_screenshots":3,"computer_screenshots_max":8,"computer_native":true,"computer_stop_on_input":true,"computer_stop_keybind":"Ctrl+Shift+Escape","computer_monitor":null,"compaction_model":null,"naming_model":null,"approval_model":null,"memory_note_max_bytes":null,"memory_max_notes":null,"trace":"default"}}
    {"type":"response","id":"r1","ok":true,"result":{"scoped_models":[],"approval_mode":"auto","permissions":{"allow":[],"ask":[],"deny":[]},"default_model":"deepseek/deepseek-v4-pro","default_thinking":"max","fallback_models":[],"default_cwd":null,"default_host":null,"worktrees_dir":"~/.prigh/worktrees","max_budget_usd":null,"resume_on_limit_reset":true,"ask_user_timeout_seconds":300,"archive_after_days":7,"notify":"bell","snippets":[],"auto_background_seconds":30,"generate_model":null,"mask_observations":true,"computer_screenshots":3,"computer_screenshots_max":8,"computer_native":true,"computer_stop_on_input":true,"computer_stop_keybind":"Ctrl+Shift+Escape","computer_monitor":null,"compaction_model":null,"naming_model":null,"approval_model":null,"memory_note_max_bytes":null,"memory_max_notes":null,"trace":"default"}}
    {"type":"response","id":"r1","ok":true,"result":{"state":{"session_id":"<id>","session_path":"$DIR/sessions/<stamp>_<id>.jsonl","session_name":null,"session_description":null,"cwd":"$DIR","git_branch":null,"model":{"id":"deepseek-v4-pro","provider":"deepseek","key":"deepseek/deepseek-v4-pro","name":"DeepSeek V4 Pro","context_window":1000000,"max_output":384000,"supports_thinking":true,"thinking_options":["off","default","low","high","max"],"thinking_default":"high","supports_images":false,"legacy":false,"image_limit":{"max_bytes":3538944,"max_dimension":8000},"cost":{"input":1.32,"output":3.96,"cache_read":0.044}},"thinking":"max","running":false,"message_count":0,"usage":{"input":0,"output":0,"cache_read":0},"cost_usd":0,"context_tokens":0,"active_host":"backend","active_host_name":"<host>","hosts":[{"id":"backend","name":"<host>","cwd":"$DIR","session_id":null,"session_name":null,"home":"$HOME"}],"subagents":[],"jobs":[],"budget_usd":null,"reminders":[],"resume_at_ms":null,"approval_mode":"auto","no_host":null,"computer_control":null,"session_rules":[]}}}
    (deepseek/deepseek-v4-pro (On (Max)))
    |}]
;;

let%expect_test
    "a login's URL and prompts go only to the client that started it"
  =
  with_agent []
  @@ fun t _agent h ->
  let other_sent = Queue.create () in
  let other = Rpc_server.connect h.server ~send:(Queue.enqueue other_sent) in
  let dump () =
    let show who q =
      Queue.iter q ~f:(fun json ->
        let line = Json.to_string json in
        if String.is_substring line ~substring:{|"event":"auth"|}
        then printf "%s: %s\n" who line);
      Queue.clear q
    in
    show "starter" h.sent;
    show "other" other_sent
  in
  Queue.clear h.sent;
  call t h ~params:{|{"provider": "deepseek"}|} "login";
  dump ();
  (* A second login while one runs fails and leaves the flow with its owner. *)
  print_endline
    (Json.to_string
       (Rpc_server.handle
          h.server
          other
          (Json.of_string
             {|{"id": "o1", "method": "login", "params": {"provider": "anthropic", "method": "api_key"}}|})));
  call t h ~params:{|{"id": "p1", "value": "sk-test"}|} "auth_respond";
  Login_manager.wait h.login;
  dump ();
  [%expect
    {|
    {"type":"response","id":"r1","ok":true,"result":{}}
    starter: {"type":"event","event":"auth","kind":"prompt","id":"p1","prompt":"secret","message":"Enter DeepSeek API key"}
    {"type":"response","id":"o1","ok":false,"error":"a login is already in progress"}
    {"type":"response","id":"r1","ok":true,"result":{}}
    starter: {"type":"event","event":"auth","kind":"done","provider":"deepseek","method":"api_key","account":"main"}
    other: {"type":"event","event":"auth","kind":"done","provider":"deepseek","method":"api_key","account":"main"}
    |}]
;;

let%expect_test "skills: list_skills, /skill: prompts, unknown names refused" =
  with_agent [ Reply.text "done" ]
  @@ fun t agent h ->
  call t h "list_skills";
  [%expect {| {"type":"response","id":"r1","ok":true,"result":{"skills":[]}} |}];
  write
    t
    ".claude/skills/frontend-design/SKILL.md"
    "---\nname: frontend-design\ndescription: distinctive UI\n---\nBe bold.\n";
  call t h "list_skills";
  [%expect
    {| {"type":"response","id":"r1","ok":true,"result":{"skills":[{"name":"frontend-design","description":"distinctive UI","path":"$DIR/.claude/skills/frontend-design/SKILL.md","model_invocable":true}]}} |}];
  call t h "prompt" ~params:{|{"text": "/skill:frontend a landing page"}|};
  call t h "steer" ~params:{|{"text": "/skill:frontend"}|};
  [%expect
    {|
    {"type":"response","id":"r1","ok":false,"error":"unknown skill \"frontend\"; did you mean: frontend-design (/skills lists them all)"}
    {"type":"response","id":"r1","ok":false,"error":"unknown skill \"frontend\"; did you mean: frontend-design (/skills lists them all)"}
    |}];
  call
    t
    h
    "prompt"
    ~params:{|{"text": "/skill:frontend-design a landing page"}|};
  Agent.wait_idle agent;
  [%expect {| {"type":"response","id":"r1","ok":true,"result":{}} |}];
  List.iter (Agent.messages agent) ~f:(function
    | User u -> print_endline (mask t u.text)
    | Assistant _ | Tool_result _ -> ());
  [%expect
    {|
    [Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).]

    <skill name="frontend-design" location="$DIR/.claude/skills/frontend-design/SKILL.md">
    References are relative to $DIR/.claude/skills/frontend-design.

    Be bold.
    </skill>

    a landing page
    |}];
  call t h "list_mcp";
  [%expect
    {| {"type":"response","id":"r1","ok":false,"error":"MCP is off in this backend (it was started with -no-tools)"} |}]
;;

let%expect_test "set_config: omitted fields keep their values" =
  with_agent []
  @@ fun t _agent h ->
  call
    t
    h
    "set_config"
    ~params:
      {|{"config": {"fallback_models": ["gpt-6-sol", "deepseek-flash"], "default_cwd": "/srv"}}|};
  call t h "set_config" ~params:{|{"config": {"confirm_tools": true}}|};
  call t h "set_config" ~params:{|{"config": {"fallback_models": ["nope"]}}|};
  Queue.clear h.sent;
  [%expect
    {|
    {"type":"response","id":"r1","ok":true,"result":{"scoped_models":[],"approval_mode":"auto","permissions":{"allow":[],"ask":[],"deny":[]},"default_model":null,"default_thinking":null,"fallback_models":["openai/gpt-6-sol","deepseek/deepseek-flash"],"default_cwd":"/srv","default_host":null,"worktrees_dir":"~/.prigh/worktrees","max_budget_usd":null,"resume_on_limit_reset":true,"ask_user_timeout_seconds":300,"archive_after_days":7,"notify":"bell","snippets":[],"auto_background_seconds":30,"generate_model":null,"mask_observations":true,"computer_screenshots":3,"computer_screenshots_max":8,"computer_native":true,"computer_stop_on_input":true,"computer_stop_keybind":"Ctrl+Shift+Escape","computer_monitor":null,"compaction_model":null,"naming_model":null,"approval_model":null,"memory_note_max_bytes":null,"memory_max_notes":null,"trace":"default"}}
    {"type":"response","id":"r1","ok":true,"result":{"scoped_models":[],"approval_mode":"ask","permissions":{"allow":[],"ask":[],"deny":[]},"default_model":null,"default_thinking":null,"fallback_models":["openai/gpt-6-sol","deepseek/deepseek-flash"],"default_cwd":"/srv","default_host":null,"worktrees_dir":"~/.prigh/worktrees","max_budget_usd":null,"resume_on_limit_reset":true,"ask_user_timeout_seconds":300,"archive_after_days":7,"notify":"bell","snippets":[],"auto_background_seconds":30,"generate_model":null,"mask_observations":true,"computer_screenshots":3,"computer_screenshots_max":8,"computer_native":true,"computer_stop_on_input":true,"computer_stop_keybind":"Ctrl+Shift+Escape","computer_monitor":null,"compaction_model":null,"naming_model":null,"approval_model":null,"memory_note_max_bytes":null,"memory_max_notes":null,"trace":"default"}}
    {"type":"response","id":"r1","ok":false,"error":"fallback_models: unknown model \"nope\"; did you mean: openai/o3 (o3), openai/gpt-5 (GPT-5), openai/o3-pro (o3-pro)"}
    |}]
;;

let%expect_test
    "set_config: only snippets, saved and broadcast; invalid ones refused"
  =
  with_agent []
  @@ fun t agent h ->
  call
    t
    h
    "set_config"
    ~params:{|{"config": {"fallback_models": ["deepseek-flash"]}}|};
  Queue.clear h.sent;
  Agent.subscribe agent ~f:(function
    | Config_changed c ->
      print_s
        [%message "config_changed" ~snippets:(c.snippets : Snippet.t list)]
    | _ -> ());
  call
    t
    h
    "set_config"
    ~params:
      {|{"config": {"snippets": [{"name": "review", "text": "Review the diff.\nBe brief."}]}}|};
  call
    t
    h
    "set_config"
    ~params:{|{"config": {"snippets": [{"name": "two words", "text": "x"}]}}|};
  call t h "get_config";
  print_s
    [%sexp
      (Or_error.map (Config.load ~home:t.dir) ~f:(fun c ->
         c.snippets, c.fallback_models)
       : (Snippet.t list * string list) Or_error.t)];
  Queue.clear h.sent;
  [%expect
    {|
    {"type":"response","id":"r1","ok":true,"result":{"scoped_models":[],"approval_mode":"auto","permissions":{"allow":[],"ask":[],"deny":[]},"default_model":null,"default_thinking":null,"fallback_models":["deepseek/deepseek-flash"],"default_cwd":null,"default_host":null,"worktrees_dir":"~/.prigh/worktrees","max_budget_usd":null,"resume_on_limit_reset":true,"ask_user_timeout_seconds":300,"archive_after_days":7,"notify":"bell","snippets":[],"auto_background_seconds":30,"generate_model":null,"mask_observations":true,"computer_screenshots":3,"computer_screenshots_max":8,"computer_native":true,"computer_stop_on_input":true,"computer_stop_keybind":"Ctrl+Shift+Escape","computer_monitor":null,"compaction_model":null,"naming_model":null,"approval_model":null,"memory_note_max_bytes":null,"memory_max_notes":null,"trace":"default"}}
    (config_changed
     (snippets (((name review) (text  "Review the diff.\
                                     \nBe brief.")))))
    {"type":"response","id":"r1","ok":true,"result":{"scoped_models":[],"approval_mode":"auto","permissions":{"allow":[],"ask":[],"deny":[]},"default_model":null,"default_thinking":null,"fallback_models":["deepseek/deepseek-flash"],"default_cwd":null,"default_host":null,"worktrees_dir":"~/.prigh/worktrees","max_budget_usd":null,"resume_on_limit_reset":true,"ask_user_timeout_seconds":300,"archive_after_days":7,"notify":"bell","snippets":[{"name":"review","text":"Review the diff.\nBe brief."}],"auto_background_seconds":30,"generate_model":null,"mask_observations":true,"computer_screenshots":3,"computer_screenshots_max":8,"computer_native":true,"computer_stop_on_input":true,"computer_stop_keybind":"Ctrl+Shift+Escape","computer_monitor":null,"compaction_model":null,"naming_model":null,"approval_model":null,"memory_note_max_bytes":null,"memory_max_notes":null,"trace":"default"}}
    {"type":"response","id":"r1","ok":false,"error":"config.snippets[0].name \"two words\" must be one word: non-empty, without spaces"}
    {"type":"response","id":"r1","ok":true,"result":{"scoped_models":[],"approval_mode":"auto","permissions":{"allow":[],"ask":[],"deny":[]},"default_model":null,"default_thinking":null,"fallback_models":["deepseek/deepseek-flash"],"default_cwd":null,"default_host":null,"worktrees_dir":"~/.prigh/worktrees","max_budget_usd":null,"resume_on_limit_reset":true,"ask_user_timeout_seconds":300,"archive_after_days":7,"notify":"bell","snippets":[{"name":"review","text":"Review the diff.\nBe brief."}],"auto_background_seconds":30,"generate_model":null,"mask_observations":true,"computer_screenshots":3,"computer_screenshots_max":8,"computer_native":true,"computer_stop_on_input":true,"computer_stop_keybind":"Ctrl+Shift+Escape","computer_monitor":null,"compaction_model":null,"naming_model":null,"approval_model":null,"memory_note_max_bytes":null,"memory_max_notes":null,"trace":"default"}}
    (Ok
     ((((name review) (text  "Review the diff.\
                            \nBe brief.")))
      (deepseek/deepseek-flash)))
    |}]
;;

let%expect_test "budget and resume: methods, state fields and events" =
  with_agent []
  @@ fun t agent h ->
  let state_fields () =
    match Rpc_json.state (Agent.state agent) with
    | `Object fields ->
      List.iter [ "budget_usd"; "resume_at_ms" ] ~f:(fun name ->
        printf
          "%s: %s\n"
          name
          (Json.to_string (List.Assoc.find_exn fields ~equal:String.equal name)))
    | _ -> ()
  in
  call t h ~params:{|{"usd": 5}|} "set_budget";
  call t h ~params:{|{"usd": -1}|} "set_budget";
  call t h ~params:{|{"usd": "lots"}|} "set_budget";
  state_fields ();
  call t h ~params:{|{"usd": null}|} "set_budget";
  call t h "cancel_resume";
  call t h "resume_now";
  state_fields ();
  [%expect
    {|
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":false,"error":"a budget must be a positive number of dollars, e.g. /budget 5 (or /budget off)"}
    {"type":"response","id":"r1","ok":false,"error":"param \"usd\" must be a number of dollars or null"}
    budget_usd: 5
    resume_at_ms: null
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":false,"error":"no run is waiting for a usage limit to reset (one is scheduled when a run stops at a limit whose reset time the provider gives)"}
    {"type":"response","id":"r1","ok":false,"error":"no run is waiting for a usage limit to reset (one is scheduled when a run stops at a limit whose reset time the provider gives)"}
    budget_usd: null
    resume_at_ms: null
    |}]
;;

let%expect_test "set_transcript_filter: kept in the session, in its state" =
  with_agent []
  @@ fun t agent h ->
  let state_field () =
    match Rpc_json.state (Agent.state agent) with
    | `Object fields ->
      print_endline
        (Option.value_map
           (List.Assoc.find fields ~equal:String.equal "transcript_filter")
           ~default:"(absent)"
           ~f:Json.to_string)
    | _ -> ()
  in
  let states () =
    let n =
      Queue.count h.sent ~f:(fun json ->
        match Json.member "event" json with
        | Some (`String "state") -> true
        | _ -> false)
    in
    Queue.clear h.sent;
    printf "state events: %d\n" n
  in
  state_field ();
  call t h ~params:{|{"filter": "thinking,tools"}|} "set_transcript_filter";
  state_field ();
  states ();
  call t h ~params:{|{"filter": 3}|} "set_transcript_filter";
  state_field ();
  call t h ~params:{|{"filter": null}|} "set_transcript_filter";
  state_field ();
  call t h ~params:{|{"filter": "user"}|} "set_transcript_filter";
  call t h "set_transcript_filter";
  state_field ();
  [%expect
    {|
    (absent)
    {"type":"response","id":"r1","ok":true,"result":{}}
    "thinking,tools"
    state events: 1
    {"type":"response","id":"r1","ok":false,"error":"param \"filter\" must be a string"}
    "thinking,tools"
    {"type":"response","id":"r1","ok":true,"result":{}}
    (absent)
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{}}
    (absent)
    |}]
;;

let%expect_test
    "a compaction inside a subagent reaches frontends as a nested event"
  =
  print_endline
    (Json.to_string
       (Rpc_json.event
          (Loop
             (Subagent
                { call_id = "c1"
                ; agent_id = "a1"
                ; event =
                    Compacted
                      { summary = "S"
                      ; usage = { input = 10; output = 5; cache_read = 0 }
                      ; cost_usd = 0.01
                      }
                }))));
  [%expect
    {| {"type":"event","event":"subagent","call_id":"c1","agent_id":"a1","inner":{"type":"event","event":"compacted","summary":"S","usage":{"input":10,"output":5,"cache_read":0},"cost_usd":0.01}} |}]
;;

let%expect_test "a session left to run a queued follow-up stays live" =
  with_agent [ Reply.text "one"; Reply.text "two" ]
  @@ fun t agent h ->
  let id = Session.id (Agent.session agent) in
  let running_in_list () =
    let reply =
      Rpc_server.handle
        h.server
        h.client
        (Json.of_string {|{"id": "l", "method": "list_sessions"}|})
    in
    match Json.member "result" reply with
    | Some (`Array sessions) ->
      List.find_map sessions ~f:(fun s ->
        match Json.member "id" s with
        | Some (`String i) when String.equal i id -> Json.member "running" s
        | _ -> None)
      |> Option.value_map ~default:"not listed" ~f:Json.to_string
    | _ -> Json.to_string reply
  in
  (* Listing may yield while the client receives replies. Observe the state
     at each message end, then print in message order once the run is idle. *)
  let observations = Queue.create () in
  Agent.subscribe agent ~f:(function
    | Loop (Message_end (User u)) ->
      Queue.enqueue observations (u.text, running_in_list ())
    | _ -> ());
  call t h ~params:{|{"text": "go"}|} "prompt";
  call t h ~params:{|{"text": "next"}|} "follow_up";
  call t h "new_session";
  Agent.wait_idle agent;
  Queue.iter observations ~f:(fun (text, running) ->
    printf "%s: running in list_sessions: %s\n" text running);
  (* The stale agent of a session reopened since does not evict the new
     one. *)
  call t h ~params:(sprintf {|{"path": "%s"}|} id) "switch_session";
  let reopened = current h in
  print_s [%sexp "reopened anew", (not (phys_equal reopened agent) : bool)];
  (* e.g. a describe or compaction of the stale agent finishing *)
  Agent.set_mode agent ~approval:Ask;
  let other = Rpc_server.connect h.server ~send:ignore in
  let request meth params =
    ignore
      (Rpc_server.handle
         h.server
         other
         (Json.of_string
            (sprintf {|{"id": "o", "method": "%s", "params": %s}|} meth params))
       : Json.t)
  in
  request "hello" "{}";
  request "switch_session" (sprintf {|{"path": "%s"}|} id);
  print_s
    [%sexp
      "another client joins the live agent"
    , (phys_equal (Rpc_server.agent_of_client h.server other) reopened : bool)];
  [%expect
    {|
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{"state":{"session_id":"<id>","session_path":"$DIR/sessions/<stamp>_<id>.jsonl","session_name":null,"session_description":null,"cwd":"$DIR","git_branch":null,"model":{"id":"deepseek-flash","provider":"deepseek","key":"deepseek/deepseek-flash","name":"DeepSeek V4.1 Flash","context_window":1000000,"max_output":384000,"supports_thinking":true,"thinking_options":["off","default","low","high","max"],"thinking_default":"high","supports_images":true,"legacy":false,"image_limit":{"max_bytes":3538944,"max_dimension":8000},"cost":{"input":0.3,"output":1.2,"cache_read":0.006}},"thinking":"high","running":false,"message_count":0,"usage":{"input":0,"output":0,"cache_read":0},"cost_usd":0,"context_tokens":0,"active_host":"backend","active_host_name":"<host>","hosts":[{"id":"backend","name":"<host>","cwd":"$DIR","session_id":null,"session_name":null,"home":"$HOME"}],"subagents":[],"jobs":[],"budget_usd":null,"reminders":[],"resume_at_ms":null,"approval_mode":"auto","no_host":null,"computer_control":null,"session_rules":[]}}}
    [Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).]

    go: running in list_sessions: true
    next: running in list_sessions: true
    {"type":"response","id":"r1","ok":true,"result":{"state":{"session_id":"<id>","session_path":"$DIR/sessions/<stamp>_<id>.jsonl","session_name":null,"session_description":null,"cwd":"$DIR","git_branch":null,"model":{"id":"deepseek-flash","provider":"deepseek","key":"deepseek/deepseek-flash","name":"DeepSeek V4.1 Flash","context_window":1000000,"max_output":384000,"supports_thinking":true,"thinking_options":["off","default","low","high","max"],"thinking_default":"high","supports_images":true,"legacy":false,"image_limit":{"max_bytes":3538944,"max_dimension":8000},"cost":{"input":0.3,"output":1.2,"cache_read":0.006}},"thinking":"default","running":false,"message_count":4,"usage":{"input":20,"output":10,"cache_read":0},"cost_usd":1.8e-05,"context_tokens":10,"active_host":"backend","active_host_name":"<host>","hosts":[{"id":"backend","name":"<host>","cwd":"$DIR","session_id":null,"session_name":null,"home":"$HOME"}],"subagents":[],"jobs":[],"budget_usd":null,"reminders":[],"resume_at_ms":null,"approval_mode":"auto","no_host":null,"computer_control":null,"session_rules":[]}}}
    ("reopened anew" true)
    ("another client joins the live agent" true)
    |}]
;;

let%expect_test "list_sessions: what waits for the user, and a failed reply" =
  with_agent
    [ Reply.tool_call ~id:"c1" ~name:"bash" ~arguments:{|{"command":"true"}|} ()
    ; Reply.error "HTTP 400: bad request"
    ]
  @@ fun t agent h ->
  let id = Session.id (Agent.session agent) in
  let listed () =
    let reply =
      Rpc_server.handle
        h.server
        h.client
        (Json.of_string {|{"id": "l", "method": "list_sessions"}|})
    in
    match Json.member "result" reply with
    | Some (`Array sessions) ->
      List.find_map sessions ~f:(fun s ->
        match Json.member "id" s with
        | Some (`String i) when String.equal i id ->
          Some
            (List.map [ "waiting"; "failed" ] ~f:(fun key ->
               key
               ^ "="
               ^ Option.value_map
                   (Json.member key s)
                   ~default:"absent"
                   ~f:Json.to_string)
             |> String.concat ~sep:" ")
        | _ -> None)
      |> Option.value ~default:"not listed"
    | _ -> Json.to_string reply
  in
  Agent.set_mode agent ~approval:Ask;
  Agent.subscribe agent ~f:(function
    | Loop (Tool_confirm { call_id; _ }) ->
      printf "confirming: %s\n" (listed ());
      Or_error.ok_exn (Agent.respond_confirm agent ~call_id Allow)
    | Loop (Tool_confirm_done _) -> printf "confirmed: %s\n" (listed ())
    | _ -> ());
  call t h ~params:{|{"text": "go"}|} "prompt";
  Agent.wait_idle agent;
  printf "after: %s\n" (listed ());
  [%expect
    {|
    {"type":"response","id":"r1","ok":true,"result":{}}
    confirming: waiting=1 failed=false
    confirmed: waiting=0 failed=false
    after: waiting=0 failed=true
    |}]
;;

let%expect_test "forget_allowed_call: one by its line, or all" =
  with_agent [ Reply.text "Hi." ]
  @@ fun t agent h ->
  Or_error.ok_exn (Agent.prompt agent "hello");
  Agent.wait_idle agent;
  let session = Agent.session agent in
  List.iter [ "make"; "ls" ] ~f:(fun command ->
    ignore
      (Session.add_allowed_call
         session
         { call =
             Allowed_call.Call.create
               ~tool:"bash"
               ~arguments:(`Object [ "command", `String command ])
               ~host:"backend"
               ~cwd:t.dir
         ; by = Allowed_call.you
         ; reason = None
         }
       : Session.Entry.t));
  let path = Session.path session in
  Agent.new_session agent;
  Or_error.ok_exn (Agent.switch_session agent ~path);
  let show () =
    List.iter (Agent.state agent).allowed_calls ~f:(fun line ->
      print_endline ("allowed: " ^ mask t line))
  in
  show ();
  let ls = List.hd_exn (Agent.state agent).allowed_calls in
  Queue.clear h.sent;
  call
    t
    h
    ~params:(Json.to_string (`Object [ "call", `String ls ]))
    "forget_allowed_call";
  show ();
  printf
    "state events: %d\n"
    (Queue.count h.sent ~f:(fun json ->
       match Json.member "event" json with
       | Some (`String "state") -> true
       | _ -> false));
  call
    t
    h
    ~params:(Json.to_string (`Object [ "call", `String ls ]))
    "forget_allowed_call";
  call t h "forget_allowed_call";
  call t h ~params:{|{"call": "x", "all": true}|} "forget_allowed_call";
  call t h ~params:{|{"all": true}|} "forget_allowed_call";
  show ();
  print_endline "--- reloaded";
  Agent.new_session agent;
  Or_error.ok_exn (Agent.switch_session agent ~path);
  show ();
  [%expect
    {|
    allowed: bash {"command":"ls"} on <host> in $DIR (by you)
    allowed: bash {"command":"make"} on <host> in $DIR (by you)
    {"type":"response","id":"r1","ok":true,"result":{}}
    allowed: bash {"command":"make"} on <host> in $DIR (by you)
    state events: 1
    {"type":"response","id":"r1","ok":false,"error":"no remembered call is \"bash {\\\"command\\\":\\\"ls\\\"} on <host> in $DIR (by you)\": /permissions lists them"}
    {"type":"response","id":"r1","ok":false,"error":"give \"call\" (a line of the state's allowed_calls) or \"all\": true"}
    {"type":"response","id":"r1","ok":false,"error":"give \"call\" (a line of the state's allowed_calls) or \"all\": true"}
    {"type":"response","id":"r1","ok":true,"result":{}}
    --- reloaded
    |}]
;;

let%expect_test "the namespace's events go only to clients that signed in" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let _agent, h =
    make_server t ~sw ~token:"sekrit" ~provider:(Faux_provider.create [])
  in
  let stranger = Queue.create () in
  let _ : Rpc_server.Client.t =
    Rpc_server.connect h.server ~send:(Queue.enqueue stranger)
  in
  call t h ~params:{|{"token": "sekrit"}|} "hello";
  Queue.clear h.sent;
  call t h ~params:{|{"name": "renamed"}|} "set_session_name";
  ignore ([%expect.output] : string);
  let events q =
    Queue.to_list q
    |> List.filter_map ~f:(fun json ->
      Option.bind (Json.member "event" json) ~f:Json.string)
  in
  print_s
    [%sexp
      { signed_in = (events h.sent : string list)
      ; stranger = (events stranger : string list)
      }];
  [%expect {| ((signed_in (state sessions_changed)) (stranger ())) |}]
;;

let%expect_test
    "client_message_id deduplicates prompt, steer, follow_up and persists \
     across session reload"
  =
  with_agent [ Reply.text "first answer"; Reply.text "second answer" ]
  @@ fun t agent h ->
  let sid = (Agent.state agent).session_id in
  let path = (Agent.state agent).session_path in
  (* Wrong session param is rejected cleanly. *)
  call
    t
    h
    ~params:{|{"text": "wrong", "client_message_id": "m1", "session": "other"}|}
    "prompt";
  (* Valid prompt with client_message_id and matching session succeeds. *)
  call
    t
    h
    ~params:
      (sprintf
         {|{"text": "hello", "client_message_id": "m1", "session": %S}|}
         sid)
    "prompt";
  Agent.wait_idle agent;
  (* Re-sending the same client_message_id is a no-op (no second reply consumed). *)
  call
    t
    h
    ~params:
      (sprintf
         {|{"text": "hello", "client_message_id": "m1", "session": %S}|}
         sid)
    "prompt";
  Agent.wait_idle agent;
  (* get_pending confirms m1 and does not confirm unknown ids. *)
  call
    t
    h
    ~params:{|{"client_message_ids": ["m1", "missing"]}|}
    "get_pending";
  (* Reload the session from disk: O(1) index rehydrates and still deduplicates m1. *)
  Agent.new_session agent;
  Or_error.ok_exn (Agent.switch_session agent ~path);
  call
    t
    h
    ~params:
      (sprintf
         {|{"text": "hello", "client_message_id": "m1", "session": %S}|}
         sid)
    "prompt";
  Agent.wait_idle agent;
  call
    t
    h
    ~params:{|{"client_message_ids": ["m1", "missing"]}|}
    "get_pending";
  (* A new client_message_id runs normally (consumes second answer). *)
  call
    t
    h
    ~params:
      (sprintf
         {|{"text": "next", "client_message_id": "m2", "session": %S}|}
         sid)
    "prompt";
  Agent.wait_idle agent;
  let user_texts =
    List.filter_map (Agent.messages agent) ~f:(function
      | Message.User { text; client_message_id; _ } ->
        Some (text, client_message_id)
      | _ -> None)
  in
  print_s [%sexp (user_texts : (string * string option) list)];
  [%expect {|
    {"type":"response","id":"r1","ok":false,"error":"session changed (attached to <id>, message was for other)"}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{"steer_texts":[],"follow_up_texts":[],"agents":[],"confirms":[],"questions":[],"confirmed_client_message_ids":["m1"]}}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{"steer_texts":[],"follow_up_texts":[],"agents":[],"confirms":[],"questions":[],"confirmed_client_message_ids":["m1"]}}
    {"type":"response","id":"r1","ok":true,"result":{}}
    (( "[Client: the user is on another client, which cannot display components: do not call render_ui; answer in text (markdown is fine).]\
      \n\
      \nhello" (m1))
     (next (m2)))
    |}]
;;

let%expect_test "client_message_id deduplicates active-run steer and follow_up" =
  with_agent
    [ Reply.tool_call
        ~id:"c1"
        ~name:"bash"
        ~arguments:{|{"command":"sleep 5"}|}
        ()
    ]
  @@ fun t agent h ->
  let sid = (Agent.state agent).session_id in
  call
    t
    h
    ~params:
      (sprintf {|{"text": "go", "client_message_id": "p1", "session": %S}|} sid)
    "prompt";
  call
    t
    h
    ~params:
      (sprintf
         {|{"text": "steer once", "client_message_id": "s1", "session": %S}|}
         sid)
    "steer";
  call
    t
    h
    ~params:
      (sprintf
         {|{"text": "steer once", "client_message_id": "s1", "session": %S}|}
         sid)
    "steer";
  call
    t
    h
    ~params:
      (sprintf
         {|{"text": "follow once", "client_message_id": "f1", "session": %S}|}
         sid)
    "follow_up";
  call
    t
    h
    ~params:
      (sprintf
         {|{"text": "follow once", "client_message_id": "f1", "session": %S}|}
         sid)
    "follow_up";
  call
    t
    h
    ~params:{|{"text": "wrong session", "client_message_id": "s2", "session": "other"}|}
    "steer";
  call
    t
    h
    ~params:{|{"client_message_ids": ["p1", "s1", "f1", "s2"]}|}
    "get_pending";
  call t h "abort";
  Agent.wait_idle agent;
  [%expect {|
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":true,"result":{}}
    {"type":"response","id":"r1","ok":false,"error":"session changed (attached to <id>, message was for other)"}
    {"type":"response","id":"r1","ok":true,"result":{"steer_texts":["steer once"],"follow_up_texts":["follow once"],"agents":[],"confirms":[],"questions":[],"interrupt_id":"<id>","confirmed_client_message_ids":["p1","s1","f1"]}}
    {"type":"response","id":"r1","ok":true,"result":{"restored":["steer once","follow once"]}}
    |}]
;;
