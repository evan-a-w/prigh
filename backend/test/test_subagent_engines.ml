open! Core
open! Prigh
open Tool_test_helpers
module Reply = Faux_provider.Reply
module Json = Jsonaf

(* Subagents across engines and tool hosts: engine/model resolution,
   explicit user opt-in approval guards, harness <-> composer 2x2 matrix,
   cross-host composer subagents, fork handoff, continuation/steering, and
   Subagent_log persistence. *)

let laptop t =
  { Agent.Host.id = "host-laptop"
  ; name = "laptop"
  ; cwd = Filename.concat t.dir "laptop"
  ; session_id = None
  ; session_name = None
  ; home = Some (Filename.concat t.dir "laptop")
  ; exec_input = true
  ; git_location = false
  ; computer = None
  }
;;

let call ?(id = "s") name args = Reply.tool_call ~id ~name ~arguments:args ()

let%expect_test "Engine_choice.names and Engines.resolve" =
  let deployed =
    Or_error.ok_exn
      (Engines.create
         ~engines:[ Harness; Composer ]
         ~adapters:[ Codex; Claude; Acp "antigravity"; Acp "gemini" ]
         ())
  in
  List.iter (Engines.choices deployed) ~f:(fun c ->
    printf
      "%s (%s): %s\n"
      (Engine_choice.key c)
      (Engine_choice.display_name c)
      (String.concat ~sep:", " (Engine_choice.names c)));
  let resolve ?(t = deployed) q =
    match Engines.resolve t q with
    | Ok c -> printf "resolve %S -> %s\n" q (Engine_choice.key c)
    | Error e -> printf "resolve %S -> ERROR %s\n" q (Error.to_string_hum e)
  in
  resolve "harness";
  resolve "prigh harness";
  resolve "codex";
  resolve "Claude Code";
  resolve "cla";
  resolve "antigravity";
  resolve "acp:antigravity";
  resolve "agy";
  resolve "gemini";
  resolve "c";
  resolve "composer";
  resolve "cursor";
  resolve ~t:Engines.default "codex";
  let single_composer =
    Or_error.ok_exn
      (Engines.create ~engines:[ Harness; Composer ] ~adapters:[ Codex ] ())
  in
  resolve ~t:single_composer "composer";
  [%expect
    {|
    harness (prigh harness): harness, prigh harness, native
    codex (Codex): codex
    claude (Claude Code): claude, claude code
    acp:antigravity (Antigravity): agy, antigravity, acp:antigravity, Antigravity
    acp:gemini (Gemini CLI): gemini, acp:gemini, Gemini CLI
    resolve "harness" -> harness
    resolve "prigh harness" -> harness
    resolve "codex" -> codex
    resolve "Claude Code" -> claude
    resolve "cla" -> claude
    resolve "antigravity" -> acp:antigravity
    resolve "acp:antigravity" -> acp:antigravity
    resolve "agy" -> acp:antigravity
    resolve "gemini" -> acp:gemini
    resolve "c" -> ERROR "c" matches several engines (codex, claude): name one of them
    resolve "composer" -> ERROR composer needs an adapter: this backend drives codex, claude, acp:antigravity, acp:gemini
    resolve "cursor" -> ERROR no engine "cursor" here: this backend runs harness, codex, claude, acp:antigravity, acp:gemini
    resolve "codex" -> ERROR no engine "codex" here: this backend runs harness
    resolve "composer" -> codex
    |}]
;;

let%expect_test "External_model.resolve" =
  let models =
    [ External_model.model ~adapter:"codex" ~name:"GPT-5.4" "gpt-5.4"
    ; External_model.model ~adapter:"codex" ~name:"GPT-5.4 Mini" "gpt-5.4-mini"
    ; External_model.model
        ~adapter:"codex"
        ~name:"Claude Sonnet 4.6"
        "claude-sonnet-4-6-20260101"
    ]
  in
  let check ?models q =
    match External_model.resolve ~adapter:"codex" ~models q with
    | Ok id -> printf "%S -> %s\n" q id
    | Error e -> printf "%S -> ERROR %s\n" q (Error.to_string_hum e)
  in
  (* Without a real catalog, the trimmed query passes through. *)
  check "gpt-5.4";
  check "codex/gpt-5.4";
  check ~models:[ External_model.pending ~adapter:"codex" ] "codex/o3";
  (* With a real catalog, matches id, adapter/id, name, same_model, prefix. *)
  check ~models "gpt-5.4";
  check ~models "codex/gpt-5.4-mini";
  check ~models "GPT-5.4 Mini";
  check ~models "sonnet-4-6";
  check ~models "gpt-5.4-m";
  check ~models "gpt-5";
  check ~models "opus";
  [%expect
    {|
    "gpt-5.4" -> gpt-5.4
    "codex/gpt-5.4" -> gpt-5.4
    "codex/o3" -> o3
    "gpt-5.4" -> gpt-5.4
    "codex/gpt-5.4-mini" -> gpt-5.4-mini
    "GPT-5.4 Mini" -> gpt-5.4-mini
    "sonnet-4-6" -> claude-sonnet-4-6-20260101
    "gpt-5.4-m" -> gpt-5.4-mini
    "gpt-5" -> ERROR model "gpt-5" is ambiguous on codex (gpt-5.4, gpt-5.4-mini): name one of them
    "opus" -> ERROR unknown model "opus" for codex (available: gpt-5.4 (GPT-5.4), gpt-5.4-mini (GPT-5.4 Mini), claude-sonnet-4-6-20260101 (Claude Sonnet 4.6))
    |}]
;;

(* A minimal in-process Codex app-server peer that logs thread/turn requests
   and replies with [reply_text]. *)
let fake_codex_peer
      ?(thread_id = "thr-codex-1")
      ?(reply_text = "codex report")
      ?(log_prompt = false)
      ?(session_name = Fn.id)
      (p : Line_transport.Peer.t)
  =
  let read () =
    Option.map (Line_transport.Peer.read_line p) ~f:(fun line ->
      Json.parse line |> Or_error.ok_exn)
  in
  let reply id result =
    Line_transport.Peer.write_line
      p
      (Json.to_string (`Object [ "id", id; "result", result ]))
  in
  let rec loop () =
    match read () with
    | None -> ()
    | Some j ->
      let id = Json.member "id" j in
      let params = Option.value (Json.member "params" j) ~default:`Null in
      (match Json.member "method" j, id with
       | Some (`String "initialize"), Some id ->
         reply id (`Object [ "userAgent", `String "codex/0.166.0" ])
       | Some (`String (("thread/start" | "thread/resume") as m)), Some id ->
         let tid =
           match Json.member "threadId" params with
           | Some (`String s) -> s
           | _ -> thread_id
         in
         printf "  [codex] %s thread=%s\n" m tid;
         reply
           id
           (`Object
               [ "thread", `Object [ "id", `String tid ]
               ; "model", `String "gpt-5.4"
               ])
       | Some (`String "turn/start"), Some id ->
         let model =
           Option.bind (Json.member "model" params) ~f:Json.string
           |> Option.value ~default:"<default>"
         in
         let effort =
           Option.bind (Json.member "effort" params) ~f:Json.string
           |> Option.value ~default:"<default>"
         in
         let text =
           match Json.member "input" params with
           | Some (`Array (`Object fields :: _)) ->
             List.Assoc.find fields "text" ~equal:String.equal
             |> Option.bind ~f:Json.string
             |> Option.value ~default:""
           | _ -> ""
         in
         printf "  [codex] turn/start model=%s effort=%s" model effort;
         if log_prompt
         then (
           printf
             " has_handoff=%b"
             (String.is_substring text ~substring:"Context handoff");
           (* The session its [sessions read] pointers name. *)
           Option.iter
             (Re.exec_opt (Re.Perl.compile_pat {|"session":"([^"]*)"|}) text)
             ~f:(fun g -> printf " reads=%s" (session_name (Re.Group.get g 1))));
         printf "\n";
         reply
           id
           (`Object
               [ ( "turn"
                 , `Object
                     [ "id", `String "tu-1"; "status", `String "inProgress" ] )
               ]);
         List.iter
           ~f:(Line_transport.Peer.write_line p)
           [ sprintf
               {|{"method":"turn/started","params":{"threadId":%S,"turn":{"id":"tu-1","items":[],"status":"inProgress"}}}|}
               thread_id
           ; sprintf
               {|{"method":"item/completed","params":{"threadId":%S,"turnId":"tu-1","item":{"type":"agentMessage","id":"m1","text":%S}}}|}
               thread_id
               reply_text
           ; sprintf
               {|{"method":"turn/completed","params":{"threadId":%S,"turn":{"id":"tu-1","items":[],"status":"completed"}}}|}
               thread_id
           ]
       | Some _, Some id -> reply id (`Object [])
       | _ -> ());
      loop ()
  in
  loop ()
;;

let deployed_engines =
  Or_error.ok_exn
    (Engines.create
       ~engines:[ Harness; Composer ]
       ~adapters:[ Codex; Claude ]
       ())
;;

let with_harness_and_engines
      ?(mode = Approval_mode.Auto)
      ?(answer = fun (_ : string) -> Agent.Confirm_answer.Allow)
      ?(codex_models =
        [ External_model.model ~adapter:"codex" ~name:"GPT-5.4" "gpt-5.4"
        ; External_model.model ~adapter:"codex" ~name:"GPT-5" "gpt-5"
        ])
      ?(peer = fun ~host:_ ~adapter:_ _ p -> fake_codex_peer p)
      ~main
      children
      f
  =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  Core_unix.mkdir_p (Filename.concat t.dir "laptop");
  let agent_ref = ref None in
  let hosts () = Option.value_map !agent_ref ~default:[] ~f:Agent.tool_hosts in
  let provider = Routed_provider.create ~main children in
  let agent =
    Agent.create
      ~env:t.env
      ~sw
      ~provider
      ~tools:
        (Tools.all
         @ (Tool_subagent.create
              ~hosts
              ~engines:(fun () ->
                Option.bind !agent_ref ~f:Agent.subagent_engines)
              ~provider
              ~current_model:(fun () -> Model.default)
              ~current_thinking:(fun () -> Off)
              ~home:t.dir
              ()
            :: Tool_subagent.control_tools)
         @ [ Tool_on_host.create ~hosts () ])
      ~sessions_dir:(Filename.concat t.dir "sessions")
      ~home:t.dir
      ~cwd:t.dir
      ()
  in
  agent_ref := Some agent;
  let ext =
    Composer_subagent.create
      ~engines:deployed_engines
      ~current:(fun () -> Agent.engine_choice agent)
      ~harness_model:(fun () -> Agent.harness_model agent)
      ~external_models:(fun ~host:_ adapter ->
        match adapter with
        | Codex -> Some codex_models
        | _ -> None)
      ~approval_mode:(fun () -> (Agent.state agent).approval_mode)
      ~plan_mode:(fun () -> (Agent.state agent).plan_mode)
      ~add_spend:(Agent.add_spend agent)
      ~notice:(Agent.notice agent)
      ~spawn:(fun ~sw ~host ~host_name ~adapter (launch : Adapter.Launch.t) ->
        printf
          "spawn %s on %s (%s) in %s\n"
          (Adapter_id.to_string adapter)
          host_name
          host
          (mask t launch.cwd);
        Ok (Line_transport.Peer.spawn ~sw (peer ~host ~adapter launch)))
      ()
  in
  Agent.set_subagent_engines agent (Some ext);
  Agent.set_mode agent ~approval:mode;
  Agent.set_hosts agent [ laptop t ];
  Agent.subscribe agent ~f:(function
    | Loop (Tool_confirm { call_id; agent_id; name; summary; _ }) ->
      printf "confirm %s: %s\n" name (mask t summary);
      Or_error.ok_exn
        (Agent.respond_confirm ?agent_id agent ~call_id (answer summary))
    | Loop (Subagent_start { agent_id; model; host; engine; continued; _ }) ->
      printf
        "subagent %s %s engine=%s host=%s model=%s\n"
        agent_id
        (if continued then "continues" else "starts")
        (Option.value engine ~default:"<same>")
        (Option.value host ~default:"<same>")
        model
    | Loop (Subagent_end { agent_id; result; _ }) ->
      printf "subagent %s ends: %s\n" agent_id (mask t result.text)
    | Loop (Tool_end { call; result }) ->
      printf
        "%s -> %s%s\n"
        call.name
        (if result.is_error then "ERROR " else "")
        (mask t (String.strip result.text))
    | _ -> ());
  f t agent
;;

let run ~prompt agent =
  Or_error.ok_exn (Agent.prompt agent prompt);
  Agent.wait_idle agent
;;

let%expect_test "harness -> Codex subagent on another host with model/thinking" =
  with_harness_and_engines
    ~main:
      [ call
          "subagent"
          {|{"task":"audit parser","engine":"codex","host":"laptop","model":"gpt-5","thinking":"high"}|}
      ; Reply.text "started"
      ; Reply.text "done"
      ]
    []
  @@ fun _t agent ->
  run agent ~prompt:"please run a codex subagent on laptop";
  [%expect
    {|
    subagent a1 starts engine=codex host=laptop model=codex/gpt-5
    spawn codex on laptop (host-laptop) in $DIR/laptop
    subagent -> started agent a1 on Codex, laptop (audit parser); its result will be delivered to you when it finishes: keep working or end your turn meanwhile
      [codex] thread/start thread=thr-codex-1
      [codex] turn/start model=gpt-5 effort=high
    subagent a1 ends: codex report
    [subagent: 1 turns, 0 in / 0 out tokens, $0.0000]
    |}]
;;

let%expect_test
    "Codex subagent without model uses Codex default, never harness model"
  =
  with_harness_and_engines
    ~main:
      [ call "subagent" {|{"task":"quick check","engine":"codex"}|}
      ; Reply.text "started"
      ; Reply.text "done"
      ]
    []
  @@ fun _t agent ->
  run agent ~prompt:"delegate this to codex";
  [%expect
    {|
    subagent a1 starts engine=codex host=<same> model=codex/gpt-5.4
    spawn codex on <host> (backend) in $DIR
    subagent -> started agent a1 on Codex (quick check); its result will be delivered to you when it finishes: keep working or end your turn meanwhile
      [codex] thread/start thread=thr-codex-1
      [codex] turn/start model=<default> effort=<default>
    subagent a1 ends: codex report
    [subagent: 1 turns, 0 in / 0 out tokens, $0.0000]
    |}]
;;

let%expect_test "unrequested engine switch asks even in Auto mode; denied fails"
  =
  with_harness_and_engines
    ~answer:(fun _ -> Deny None)
    ~main:
      [ call "subagent" {|{"task":"audit","engine":"codex"}|}; Reply.text "ok" ]
    []
  @@ fun _t agent ->
  run agent ~prompt:"audit the codebase";
  [%expect
    {|
    confirm subagent: "audit" (runs on Codex, which you haven't asked for in this session)
    subagent -> ERROR [denied by user]
    |}]
;;

let%expect_test "unrequested host AND engine asks with both reasons" =
  with_harness_and_engines
    ~answer:(fun _ -> Deny None)
    ~main:
      [ call "subagent" {|{"task":"audit","engine":"codex","host":"laptop"}|}
      ; Reply.text "ok"
      ]
    []
  @@ fun _t agent ->
  run agent ~prompt:"audit the codebase";
  [%expect
    {|
    confirm on_host: on laptop: subagent (runs on laptop, which you haven't named in this session; runs on Codex, which you haven't asked for in this session)
    subagent -> ERROR [denied by user]
    |}]
;;

let%expect_test "allowing engine permits it until forget_allowed_calls" =
  with_harness_and_engines
    ~main:
      [ call "subagent" {|{"task":"first","engine":"codex"}|}
      ; Reply.text "s1"
      ; Reply.text "r1"
      ; call "subagent" {|{"task":"second","engine":"codex"}|}
      ; Reply.text "s2"
      ; Reply.text "r2"
      ; call "subagent" {|{"task":"third","engine":"codex"}|}
      ; Reply.text "s3"
      ; Reply.text "r3"
      ]
    []
  @@ fun _t agent ->
  run agent ~prompt:"audit part 1";
  (* Second call needs no confirmation. *)
  run agent ~prompt:"audit part 2";
  (* Forgetting permissions requires confirmation again. *)
  Or_error.ok_exn (Agent.forget_allowed_calls agent None);
  run agent ~prompt:"audit part 3";
  [%expect
    {|
    confirm subagent: "first" (runs on Codex, which you haven't asked for in this session)
    subagent a1 starts engine=codex host=<same> model=codex/gpt-5.4
    spawn codex on <host> (backend) in $DIR
    subagent -> started agent a1 on Codex (first); its result will be delivered to you when it finishes: keep working or end your turn meanwhile
      [codex] thread/start thread=thr-codex-1
      [codex] turn/start model=<default> effort=<default>
    subagent a1 ends: codex report
    [subagent: 1 turns, 0 in / 0 out tokens, $0.0000]
    subagent a2 starts engine=codex host=<same> model=codex/gpt-5.4
    spawn codex on <host> (backend) in $DIR
    subagent -> started agent a2 on Codex (second); its result will be delivered to you when it finishes: keep working or end your turn meanwhile
      [codex] thread/start thread=thr-codex-1
      [codex] turn/start model=<default> effort=<default>
    subagent a2 ends: codex report
    [subagent: 1 turns, 0 in / 0 out tokens, $0.0000]
    confirm subagent: "third" (runs on Codex, which you haven't asked for in this session)
    subagent a3 starts engine=codex host=<same> model=codex/gpt-5.4
    spawn codex on <host> (backend) in $DIR
    subagent -> started agent a3 on Codex (third); its result will be delivered to you when it finishes: keep working or end your turn meanwhile
      [codex] thread/start thread=thr-codex-1
      [codex] turn/start model=<default> effort=<default>
    subagent a3 ends: codex report
    [subagent: 1 turns, 0 in / 0 out tokens, $0.0000]
    |}]
;;

let%expect_test
    "fork: true across engines hands off context, and user continuation \
     resumes thread"
  =
  let parent = ref None in
  with_harness_and_engines
    ~peer:(fun ~host:_ ~adapter:_ _ p ->
      fake_codex_peer
        ~log_prompt:true
        ~session_name:(fun id ->
          if Option.mem !parent id ~equal:String.equal then "<parent>" else id)
        p)
    ~main:
      [ call
          "subagent"
          {|{"task":"continue analysis","engine":"codex","fork":true}|}
      ; Reply.text "started"
      ; Reply.text "got first"
      ; Reply.text "got second"
      ]
    []
  @@ fun _t agent ->
  parent := Some (Session.id (Agent.session agent));
  run agent ~prompt:"use codex to fork and analyze";
  (* User continues the finished Codex subagent from its own chat: resumes
     the recorded thread without re-sending the handoff. *)
  Or_error.ok_exn
    (Agent.steer_subagent
       agent
       ~agent_id:"a1"
       ~kind:Follow_up
       "check edge cases too");
  Agent.wait_idle agent;
  [%expect
    {|
    subagent a1 starts engine=codex host=<same> model=codex/gpt-5.4
    spawn codex on <host> (backend) in $DIR
    subagent -> started agent a1 on Codex (forked: continue analysis); its result will be delivered to you when it finishes: keep working or end your turn meanwhile
      [codex] thread/start thread=thr-codex-1
      [codex] turn/start model=<default> effort=<default> has_handoff=true reads=<parent>
    subagent a1 ends: codex report
    [subagent: 1 turns, 0 in / 0 out tokens, $0.0000]
    subagent a1 continues engine=codex host=<same> model=codex/gpt-5.4
    spawn codex on <host> (backend) in $DIR
      [codex] thread/resume thread=thr-codex-1
      [codex] turn/start model=<default> effort=<default> has_handoff=false
    subagent a1 ends: codex report
    [subagent: 2 turns, 0 in / 0 out tokens, $0.0000]
    |}]
;;

(* A fake Claude Code peer that calls prigh's MCP [subagent] tool in-band. *)
let claude_calling_subagent ~calls (p : Line_transport.Peer.t) =
  let read () =
    Option.map (Line_transport.Peer.read_line p) ~f:(fun line ->
      Json.parse line |> Or_error.ok_exn)
  in
  let req_id j =
    Option.bind (Json.member "request_id" j) ~f:Json.string
    |> Option.value ~default:""
  in
  (match read () with
   | Some init ->
     Line_transport.Peer.write_line
       p
       (sprintf
          {|{"type":"control_response","response":{"subtype":"success","request_id":%S,"response":{"claude_code_version":"2.1.268","models":[],"commands":[]}}}|}
          (req_id init))
   | None -> ());
  let turn = ref 0 in
  let rec loop () =
    match read () with
    | None -> ()
    | Some _prompt ->
      incr turn;
      (match List.nth calls (!turn - 1) with
       | Some (tool_name, args_json) ->
         Line_transport.Peer.write_line
           p
           (sprintf
              {|{"type":"control_request","request_id":"r-%d","request":{"subtype":"mcp_message","server_name":"prigh","message":{"jsonrpc":"2.0","id":%d,"method":"tools/call","params":{"name":%S,"arguments":%s}}}}|}
              !turn
              !turn
              tool_name
              args_json);
         (match read () with
          | Some resp ->
            let text =
              Json.member "response" resp
              |> Option.bind ~f:(Json.member "response")
              |> Option.bind ~f:(Json.member "mcp_response")
              |> Option.bind ~f:(Json.member "result")
              |> Option.bind ~f:(Json.member "content")
              |> Option.bind ~f:(function
                | `Array (`Object fs :: _) ->
                  List.Assoc.find fs "text" ~equal:String.equal
                  |> Option.bind ~f:Json.string
                | _ -> None)
              |> Option.value ~default:(Json.to_string resp)
            in
            printf "  [claude] mcp %s -> %s\n" tool_name text
          | None -> ());
         Line_transport.Peer.write_line
           p
           {|{"type":"result","subtype":"success","is_error":false,"result":"done","session_id":"s-claude","total_cost_usd":0}|}
       | None ->
         Line_transport.Peer.write_line
           p
           {|{"type":"result","subtype":"success","is_error":false,"result":"noted","session_id":"s-claude","total_cost_usd":0}|});
      loop ()
  in
  loop ()
;;

let%expect_test
    "Composer (Claude) -> Harness subagent via MCP, and bare 'prigh' does not \
     permit harness"
  =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let agent_ref = ref None in
  let provider =
    Routed_provider.create
      ~main:[]
      [ "harness task", [ Reply.text "harness reply" ] ]
  in
  let composer =
    Composer_runner.create
      ~sw
      ~adapter:(module Claude_adapter)
      ~spawn:(fun _ ->
        Ok
          (Line_transport.Peer.spawn
             ~sw
             (claude_calling_subagent
                ~calls:
                  [ "subagent", {|{"task":"harness task","engine":"harness"}|}
                  ; "subagent", {|{"task":"harness task","engine":"harness"}|}
                  ])))
      ()
  in
  let agent =
    Agent.create
      ~env:t.env
      ~sw
      ~provider
      ~tools:
        (Tools.all
         @ (Tool_subagent.create
              ~engines:(fun () ->
                Option.bind !agent_ref ~f:Agent.subagent_engines)
              ~provider
              ~current_model:(fun () -> Model.default)
              ~current_thinking:(fun () -> Off)
              ~home:t.dir
              ()
            :: Tool_subagent.control_tools))
      ~sessions_dir:(Filename.concat t.dir "sessions")
      ~home:t.dir
      ~runner:(Composer_runner.runner composer)
      ~cwd:t.dir
      ()
  in
  agent_ref := Some agent;
  Agent.set_engine agent { engine = Composer; adapter = Some Claude };
  Agent.set_mode agent ~approval:Auto;
  let ext =
    Composer_subagent.create
      ~engines:deployed_engines
      ~current:(fun () -> Agent.engine_choice agent)
      ~harness_model:(fun () -> Agent.harness_model agent)
      ~external_models:(fun ~host:_ _ -> None)
      ~approval_mode:(fun () -> (Agent.state agent).approval_mode)
      ~plan_mode:(fun () -> (Agent.state agent).plan_mode)
      ~add_spend:(Agent.add_spend agent)
      ~notice:(Agent.notice agent)
      ~spawn:(fun ~sw:_ ~host:_ ~host_name:_ ~adapter:_ _ ->
        Error
          (Adapter.Start_error.Failed
             (Error.of_string "unexpected external spawn")))
      ()
  in
  Agent.set_subagent_engines agent (Some ext);
  Agent.subscribe agent ~f:(function
    | Loop (Tool_confirm { call_id; name; summary; _ }) ->
      printf "confirm %s: %s\n" name summary;
      Or_error.ok_exn (Agent.respond_confirm agent ~call_id (Deny None))
    | Loop (Subagent_start { agent_id; model; engine; _ }) ->
      printf
        "subagent %s starts engine=%s model=%s\n"
        agent_id
        (Option.value engine ~default:"<same>")
        model
    | Loop (Subagent_end { agent_id; result; _ }) ->
      printf "subagent %s ends: %s\n" agent_id result.text
    | _ -> ());
  (* Mentioning "prigh" alone does NOT authorize switching to the harness. *)
  run agent ~prompt:"fix this bug in prigh";
  (* Explicitly naming "harness" authorizes it without confirmation, and the
     subagent uses Agent.harness_model (deepseek-flash), not Claude's model. *)
  run agent ~prompt:"use the harness for this task";
  Composer_runner.close composer;
  [%expect
    {|
    confirm subagent: "harness task" (runs on prigh harness, which you haven't asked for in this session)
      [claude] mcp subagent -> [denied by user]
    subagent a1 starts engine=harness model=deepseek-flash
    subagent a1 ends: harness reply
    [subagent: 1 turns, 10 in / 5 out tokens, $0.0000]
      [claude] mcp subagent -> started agent a1 on prigh harness (harness task); its result will be delivered to you when it finishes: keep working or end your turn meanwhile
    |}]
;;

let%expect_test
    "Subagent_log preserves engine across save/load and handles legacy logs"
  =
  with_sandbox
  @@ fun t ->
  let dir = Filename.concat t.dir "subs" in
  let log = Subagent_log.create () in
  let start ?engine agent_id task : Agent_event.t =
    Subagent_start
      { call_id = "c-" ^ agent_id
      ; agent_id
      ; task
      ; name = Subagent_name.of_task task
      ; model = "codex/gpt-5"
      ; thinking = Off
      ; tools = []
      ; host = Some "laptop"
      ; engine
      ; cwd = "/w"
      ; worktree = None
      ; forked = false
      ; continued = false
      }
  in
  Subagent_log.load log ~dir:(fun () -> Some dir);
  Subagent_log.record log ~now:1. (start ~engine:"codex" "a1" "codex task");
  (* Append a legacy log line with no "engine" field (as written by older
     versions) alongside it. *)
  let path = Filename.concat dir "subagents.jsonl" in
  let legacy =
    In_channel.read_lines path
    |> List.hd_exn
    |> String.substr_replace_all ~pattern:{|"engine":"codex",|} ~with_:""
    |> String.substr_replace_all ~pattern:{|"a1"|} ~with_:{|"legacy"|}
    |> String.substr_replace_all ~pattern:{|"c-a1"|} ~with_:{|"c-legacy"|}
    |> String.substr_replace_all ~pattern:{|"host":"laptop",|} ~with_:""
  in
  Out_channel.with_file ~append:true path ~f:(fun oc ->
    Out_channel.output_string oc (legacy ^ "\n"));
  let reloaded = Subagent_log.create () in
  Subagent_log.load reloaded ~dir:(fun () -> Some dir);
  List.iter (Subagent_log.summaries reloaded) ~f:(fun s ->
    printf
      "%s engine=%s host=%s\n"
      s.id
      (Option.value s.engine ~default:"<none>")
      (Option.value s.host ~default:"<none>"));
  (* Rpc_json emits "engine" iff Some. *)
  let show_rpc e =
    let j = Rpc_json.event (Loop e) in
    printf
      "rpc engine=%s\n"
      (Option.value_map
         (Json.member "engine" j)
         ~default:"<omitted>"
         ~f:Json.to_string)
  in
  show_rpc (start ~engine:"codex" "a1" "x");
  show_rpc (start "a2" "y");
  [%expect
    {|
    a1 engine=codex host=laptop
    legacy engine=<none> host=<none>
    rpc engine="codex"
    rpc engine=<omitted>
    |}]
;;

let%expect_test
    "subagent_continue resumes a finished external subagent's thread"
  =
  let reply_n = ref 0 in
  with_harness_and_engines
    ~peer:(fun ~host:_ ~adapter:_ _ p ->
      incr reply_n;
      fake_codex_peer
        ~log_prompt:true
        ~reply_text:(sprintf "codex report #%d" !reply_n)
        p)
    ~main:
      [ call "subagent" {|{"task":"audit parser","engine":"codex"}|}
      ; Reply.text "started"
      ; call
          "subagent_continue"
          {|{"id":"a1","message":"also check error paths"}|}
      ; Reply.text "continued"
      ; Reply.text "all done"
      ]
    []
  @@ fun _t agent ->
  run agent ~prompt:"please run a codex subagent";
  [%expect
    {|
    subagent a1 starts engine=codex host=<same> model=codex/gpt-5.4
    spawn codex on <host> (backend) in $DIR
    subagent -> started agent a1 on Codex (audit parser); its result will be delivered to you when it finishes: keep working or end your turn meanwhile
      [codex] thread/start thread=thr-codex-1
      [codex] turn/start model=<default> effort=<default> has_handoff=false
    subagent a1 ends: codex report #1
    [subagent: 1 turns, 0 in / 0 out tokens, $0.0000]
    subagent a1 continues engine=codex host=<same> model=codex/gpt-5.4
    spawn codex on <host> (backend) in $DIR
    subagent_continue -> continuing a1; its report will be delivered to you when it finishes: keep working or end your turn meanwhile
      [codex] thread/resume thread=thr-codex-1
      [codex] turn/start model=<default> effort=<default> has_handoff=false
    subagent a1 ends: codex report #2
    [subagent: 2 turns, 0 in / 0 out tokens, $0.0000]
    |}]
;;

(* Helper to run a harness main agent that spawns ACP (antigravity) subagents
   with fast autonomous_quiet / open_work_timeout for testing. *)
let with_acp_subagents
      ?(open_work_timeout = Time_float.Span.of_sec 5.)
      ?(autonomous_quiet = Time_float.Span.of_sec 0.02)
      ~peer
      ~main
      f
  =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let agent_ref = ref None in
  let provider = Routed_provider.create ~main [] in
  let acp_engines =
    Or_error.ok_exn
      (Engines.create
         ~engines:[ Harness; Composer ]
         ~adapters:[ Acp "antigravity" ]
         ())
  in
  let agent =
    Agent.create
      ~env:t.env
      ~sw
      ~provider
      ~tools:
        (Tools.all
         @ (Tool_subagent.create
              ~engines:(fun () ->
                Option.bind !agent_ref ~f:Agent.subagent_engines)
              ~provider
              ~current_model:(fun () -> Model.default)
              ~current_thinking:(fun () -> Off)
              ~home:t.dir
              ()
            :: Tool_subagent.control_tools))
      ~sessions_dir:(Filename.concat t.dir "sessions")
      ~home:t.dir
      ~cwd:t.dir
      ()
  in
  agent_ref := Some agent;
  let ext =
    Composer_subagent.create
      ~engines:acp_engines
      ~current:(fun () -> Agent.engine_choice agent)
      ~harness_model:(fun () -> Agent.harness_model agent)
      ~external_models:(fun ~host:_ _ -> None)
      ~approval_mode:(fun () -> (Agent.state agent).approval_mode)
      ~plan_mode:(fun () -> (Agent.state agent).plan_mode)
      ~add_spend:(Agent.add_spend agent)
      ~notice:(Agent.notice agent)
      ~autonomous_quiet
      ~open_work_timeout
      ~spawn:(fun ~sw ~host:_ ~host_name:_ ~adapter:_ _launch ->
        Ok (Line_transport.Peer.spawn ~sw peer))
      ()
  in
  Agent.set_subagent_engines agent (Some ext);
  Agent.set_mode agent ~approval:Auto;
  f t agent
;;

let acp_handshake (p : Line_transport.Peer.t) ~session_id =
  let module P = Test_acp_adapter.P in
  let rec read_method () =
    match P.read p with
    | None -> failwith "unexpected EOF during handshake"
    | Some j ->
      (match P.str "method" j with
       | Some m -> m, j
       | None -> read_method ())
  in
  let m1, j1 = read_method () in
  assert (String.equal m1 "initialize");
  P.result
    p
    j1
    {|{"protocolVersion":1,"agentCapabilities":{"loadSession":true}}|};
  let m2, j2 = read_method () in
  assert (String.equal m2 "session/new");
  P.result p j2 (sprintf {|{"sessionId":%S}|} session_id)
;;

let acp_read_prompt (p : Line_transport.Peer.t) =
  let module P = Test_acp_adapter.P in
  let rec loop () =
    match P.read p with
    | None -> None
    | Some j ->
      (match P.str "method" j with
       | Some "session/prompt" -> Some j
       | _ -> loop ())
  in
  loop ()
;;

let%expect_test
    "ACP subagent stays alive for open background tool call and drives \
     autonomous wakeup"
  =
  let module P = Test_acp_adapter.P in
  let bg_settled, mark_bg_settled = Eio.Promise.create () in
  let finish_build, trigger_finish_build = Eio.Promise.create () in
  let peer_closed = ref false in
  with_acp_subagents
    ~peer:(fun p ->
      acp_handshake p ~session_id:"ses_bg";
      let req = Option.value_exn (acp_read_prompt p) in
      P.update
        p
        "ses_bg"
        {|{"sessionUpdate":"tool_call","toolCallId":"tc1","title":"dune build","kind":"execute","status":"in_progress","rawInput":{"command":"dune build"}}|};
      P.text p "ses_bg" "Build started in background.";
      P.result p req {|{"stopReason":"end_turn"}|};
      (* Wait until the test verifies the subagent is still alive, then finish
         the background command and emit the final report autonomously. *)
      Eio.Promise.await finish_build;
      P.update
        p
        "ses_bg"
        {|{"sessionUpdate":"tool_call_update","toolCallId":"tc1","status":"completed","content":[{"type":"content","content":{"type":"text","text":"Build OK"}}]}|};
      P.text p "ses_bg" "Build succeeded, all checks green!";
      ignore (P.read p : Json.t option);
      peer_closed := true)
    ~main:
      [ call "subagent" {|{"task":"run build","engine":"antigravity"}|}
      ; Reply.text "started"
      ; Reply.text "great"
      ]
  @@ fun _t agent ->
  Agent.subscribe agent ~f:(function
    | Loop (Subagent { agent_id; event = Tool_end { call; result }; _ }) ->
      printf
        "subagent %s tool_end %s: %s%S\n"
        agent_id
        call.name
        (if result.is_error then "ERROR " else "")
        result.text;
      if String.equal result.text "[running in background]"
      then ignore (Eio.Promise.try_resolve mark_bg_settled () : bool)
    | Loop (Subagent_end { agent_id; result; _ }) ->
      printf "subagent %s ends: %s\n" agent_id result.text
    | _ -> ());
  Or_error.ok_exn (Agent.prompt agent "use antigravity to run build");
  Eio.Promise.await bg_settled;
  Eio.Fiber.yield ();
  printf
    "while background cmd runs: running=%b peer_closed=%b\n"
    (Agent.has_running_subagents agent)
    !peer_closed;
  Eio.Promise.resolve trigger_finish_build ();
  Agent.wait_idle agent;
  [%expect
    {|
    subagent a1 tool_end bash: "[running in background]"
    while background cmd runs: running=true peer_closed=false
    subagent a1 tool_end bash: "Build OK"
    subagent a1 ends: Build succeeded, all checks green!
    [subagent: 4 turns, 0 in / 0 out tokens, $0.0000]
    |}]
;;

let%expect_test "a prigh job wakes a child even with open ACP work" =
  let module P = Test_acp_adapter.P in
  let gate, release = Eio.Promise.create () in
  let received = ref false in
  with_acp_subagents
    ~peer:(fun p ->
      acp_handshake p ~session_id:"child";
      let req = Option.value_exn (acp_read_prompt p) in
      P.update
        p
        "child"
        {|{"sessionUpdate":"tool_call","toolCallId":"open","title":"watch","kind":"execute","status":"in_progress","rawInput":{"command":"watch"}}|};
      P.text p "child" "waiting";
      P.result p req {|{"stopReason":"end_turn"}|};
      Option.iter (acp_read_prompt p) ~f:(fun req ->
        received
        := String.is_substring (Json.to_string req) ~substring:"job j1 exited 0";
        P.update
          p
          "child"
          {|{"sessionUpdate":"tool_call_update","toolCallId":"open","status":"completed"}|};
        P.text p "child" "done";
        P.result p req {|{"stopReason":"end_turn"}|};
        ignore (P.read p : Json.t option)))
    ~main:
      [ call "subagent" {|{"task":"work","engine":"antigravity"}|}
      ; Reply.text "started"
      ; Reply.text "ok"
      ]
  @@ fun _ agent ->
  let parent = Agent.background_tasks agent in
  let child () = Background_tasks.child parent ~agent_id:"a1" in
  let launched = ref false in
  Agent.subscribe agent ~f:(function
    | Loop (Subagent { event = Tool_end { result; _ }; _ })
      when (not !launched) && String.equal result.text "[running in background]"
      ->
      launched := true;
      let tasks = Option.value_exn (child ()) in
      let session = Option.value_exn (Background_tasks.session tasks) in
      assert (
        Option.equal
          String.equal
          session.parent
          (Some (Session.id (Agent.session agent))));
      let id =
        Background_tasks.spawn
          tasks
          ~kind:Job
          ~label:"gate"
          ~run:(fun ~id:_ ~cancel:_ ~emit:_ ~on_output:_ ->
            Eio.Promise.await gate;
            { status = "exited 0"; body = "finished"; is_error = false })
      in
      assert (String.equal id "j1");
      Eio.Promise.resolve release ()
    | _ -> ());
  Or_error.ok_exn (Agent.prompt agent "use antigravity for this work");
  Agent.wait_idle agent;
  printf
    "report received=%b child detached=%b\n"
    !received
    (Option.is_none (child ()));
  [%expect {| report received=true child detached=true |}]
;;

let%expect_test
    "ACP subagent: normal completion exits at once; steer, cancel, exit, and \
     timeout during open work"
  =
  let module P = Test_acp_adapter.P in
  (* 1. Normal completion: tool completes before end_turn, exits immediately. *)
  with_acp_subagents
    ~open_work_timeout:(Time_float.Span.of_sec 30.)
    ~peer:(fun p ->
      acp_handshake p ~session_id:"s1";
      let req = Option.value_exn (acp_read_prompt p) in
      P.update
        p
        "s1"
        {|{"sessionUpdate":"tool_call","toolCallId":"t1","title":"echo hi","kind":"execute","status":"completed","content":[{"type":"content","content":{"type":"text","text":"hi"}}]}|};
      P.text p "s1" "normal done";
      P.result p req {|{"stopReason":"end_turn"}|};
      ignore (P.read p : Json.t option))
    ~main:
      [ call "subagent" {|{"task":"normal","engine":"antigravity"}|}
      ; Reply.text "started"
      ; Reply.text "ok"
      ]
  @@ fun _t agent ->
  Agent.subscribe agent ~f:(function
    | Loop (Subagent_end { agent_id; result; _ }) ->
      printf "normal %s: %s\n" agent_id result.text
    | _ -> ());
  run agent ~prompt:"use antigravity normal";
  (* 2. Steer during open-work wait sends a follow-up Prompt turn. *)
  let waiting_steer, mark_waiting_steer = Eio.Promise.create () in
  with_acp_subagents
    ~peer:(fun p ->
      acp_handshake p ~session_id:"s2";
      let req1 = Option.value_exn (acp_read_prompt p) in
      P.update
        p
        "s2"
        {|{"sessionUpdate":"tool_call","toolCallId":"t2","title":"long cmd","kind":"execute","status":"in_progress"}|};
      P.text p "s2" "started long cmd";
      P.result p req1 {|{"stopReason":"end_turn"}|};
      Eio.Promise.resolve mark_waiting_steer ();
      let req2 = Option.value_exn (acp_read_prompt p) in
      P.update
        p
        "s2"
        {|{"sessionUpdate":"tool_call_update","toolCallId":"t2","status":"completed","content":[{"type":"content","content":{"type":"text","text":"done"}}]}|};
      P.text p "s2" "steered and done";
      P.result p req2 {|{"stopReason":"end_turn"}|};
      ignore (P.read p : Json.t option))
    ~main:
      [ call "subagent" {|{"task":"steerable","engine":"antigravity"}|}
      ; Reply.text "started"
      ; Reply.text "ok"
      ]
  @@ fun _t agent ->
  Agent.subscribe agent ~f:(function
    | Loop (Subagent_end { agent_id; result; _ }) ->
      printf "steer %s: %s\n" agent_id result.text
    | _ -> ());
  Or_error.ok_exn (Agent.prompt agent "use antigravity steerable");
  Eio.Promise.await waiting_steer;
  Or_error.ok_exn
    (Agent.steer_subagent agent ~agent_id:"a1" ~kind:Steer "wrap up now");
  Agent.wait_idle agent;
  (* 3. Cancel during open-work wait stops immediately and reports cancelled. *)
  let waiting_cancel, mark_waiting_cancel = Eio.Promise.create () in
  with_acp_subagents
    ~open_work_timeout:(Time_float.Span.of_sec 30.)
    ~peer:(fun p ->
      acp_handshake p ~session_id:"s3";
      let req = Option.value_exn (acp_read_prompt p) in
      P.update
        p
        "s3"
        {|{"sessionUpdate":"tool_call","toolCallId":"t3","title":"slow","kind":"execute","status":"in_progress"}|};
      P.text p "s3" "waiting";
      P.result p req {|{"stopReason":"end_turn"}|};
      Eio.Promise.resolve mark_waiting_cancel ();
      ignore (P.read p : Json.t option))
    ~main:
      [ call "subagent" {|{"task":"cancellable","engine":"antigravity"}|}
      ; Reply.text "started"
      ; Reply.text "ok"
      ]
  @@ fun _t agent ->
  Agent.subscribe agent ~f:(function
    | Loop (Subagent_end { agent_id; result; _ }) ->
      printf
        "cancel %s (error=%b): %s\n"
        agent_id
        result.is_error
        (String.split_lines result.text |> List.hd_exn)
    | _ -> ());
  Or_error.ok_exn (Agent.prompt agent "use antigravity cancellable");
  Eio.Promise.await waiting_cancel;
  Or_error.ok_exn (Agent.cancel_subagent agent ~agent_id:"a1");
  Agent.wait_idle agent;
  (* 4. Process exit during open-work wait stops immediately. *)
  with_acp_subagents
    ~open_work_timeout:(Time_float.Span.of_sec 30.)
    ~peer:(fun p ->
      acp_handshake p ~session_id:"s4";
      let req = Option.value_exn (acp_read_prompt p) in
      P.update
        p
        "s4"
        {|{"sessionUpdate":"tool_call","toolCallId":"t4","title":"slow","kind":"execute","status":"in_progress"}|};
      P.text p "s4" "partial before exit";
      P.result p req {|{"stopReason":"end_turn"}|})
    ~main:
      [ call "subagent" {|{"task":"exiting","engine":"antigravity"}|}
      ; Reply.text "started"
      ; Reply.text "ok"
      ]
  @@ fun _t agent ->
  Agent.subscribe agent ~f:(function
    | Loop (Subagent_end { agent_id; result; _ }) ->
      printf "exit %s: %s\n" agent_id result.text
    | _ -> ());
  run agent ~prompt:"use antigravity exiting";
  (* 5. Safety timeout on leaked open tool call stops wait with a notice. *)
  with_acp_subagents
    ~open_work_timeout:(Time_float.Span.of_sec 0.03)
    ~peer:(fun p ->
      acp_handshake p ~session_id:"s5";
      let req = Option.value_exn (acp_read_prompt p) in
      P.update
        p
        "s5"
        {|{"sessionUpdate":"tool_call","toolCallId":"t5","title":"leaked","kind":"execute","status":"in_progress"}|};
      P.text p "s5" "leaked tool";
      P.result p req {|{"stopReason":"end_turn"}|};
      ignore (P.read p : Json.t option))
    ~main:
      [ call "subagent" {|{"task":"leaked","engine":"antigravity"}|}
      ; Reply.text "started"
      ; Reply.text "ok"
      ]
  @@ fun _t agent ->
  Agent.subscribe agent ~f:(function
    | Notice n -> printf "timeout notice: %s\n" n
    | Loop (Subagent_end { agent_id; result; _ }) ->
      printf "timeout %s: %s\n" agent_id result.text
    | _ -> ());
  run agent ~prompt:"use antigravity leaked";
  [%expect
    {|
    normal a1: normal done
    [subagent: 2 turns, 0 in / 0 out tokens, $0.0000]
    steer a1: steered and done
    [subagent: 3 turns, 0 in / 0 out tokens, $0.0000]
    cancel a1 (error=true): [cancelled]
    exit a1: partial before exit
    [subagent: 2 turns, 0 in / 0 out tokens, $0.0000]
    timeout notice: acp:antigravity subagent timed out waiting for background work to finish
    timeout a1: leaked tool
    [subagent: 2 turns, 0 in / 0 out tokens, $0.0000]
    |}]
;;

(* [fork] copies the caller's own conversation, as its session records it
   when it runs on an external engine: the main session's at depth 0, its
   own (temporary, so not read back) one for a subagent. *)
let%expect_test "fork from an agent on an external engine copies its session" =
  with_sandbox
  @@ fun t ->
  let main = Session.create ~dir:t.dir ~cwd:t.dir () in
  ignore (Session.append_message main (Message.user "main's") : Session.Entry.t);
  let ext : Tool_subagent.External.t =
    { deployed = deployed_engines
    ; current = (fun () -> { engine = Composer; adapter = Some Claude })
    ; harness_model = (fun () -> Model.default)
    ; external_models = (fun ~host:_ _ -> None)
    ; approval_mode = (fun () -> Approval_mode.Auto)
    ; plan_mode = (fun () -> false)
    ; add_spend = (fun ~usage:_ ~cost_usd:_ -> ())
    ; run =
        (fun ~adapter:_
          ~host_id:_
          ~host_name:_
          ~cwd:_
          ~model:_
          ~thinking:_
          ~approval:_
          ~plan:_
          ~developer_instructions:_
          ~resume:_
          ~handoff_from
          ~fork
          ~session
          ~on_thread:_
          ~depth
          ~agent_id:_
          ~home:_
          ~tools:_
          ~context:_
          ~emit:_
          ~steer:_
          ~await_steer:_
          ~wake:_
          ~cancel:_
          ~prompts:_ ->
          print_s
            [%message
              ""
                (depth : int)
                ~copied:
                  (List.filter_map (Session.messages session) ~f:(function
                     | Message.User u -> Some u.text
                     | Assistant _ | Tool_result _ -> None)
                   : string list)
                (handoff_from : Engine_choice.t option)
                ~read_back:
                  (Option.map fork ~f:(fun (f : Handoff.Fork.t) ->
                     Option.map f.parent ~f:(fun r ->
                       ( Read_back.equal
                           r
                           (Option.value_exn (Session.read_back main))
                       , r.messages )))
                   : (bool * int) option option)];
          { messages = []; cost_usd = 0. })
    }
  in
  let tool =
    Tool_subagent.create
      ~engines:(fun () -> Some ext)
      ~provider:(Faux_provider.create [])
      ~current_model:(fun () -> Model.default)
      ~current_thinking:(fun () -> Off)
      ~home:t.dir
      ()
  in
  let fork_from ~depth session =
    let context =
      Tool.Context.create
        ~depth
        ~call_id:"c1"
        ~transcript:(Session.transcript session)
        ~env:t.env
        ~cwd:t.dir
        ()
    in
    let (_ : Tool.Result.t) =
      Tool.execute
        tool
        context
        (Json.of_string {|{"task":"look","engine":"codex","fork":true}|})
    in
    ()
  in
  fork_from ~depth:0 main;
  let own = Session.create ~dir:t.dir ~cwd:t.dir ~temporary:true () in
  ignore (Session.append_message own (Message.user "its own") : Session.Entry.t);
  fork_from ~depth:1 own;
  [%expect
    {|
    ((depth 1) (copied (main's))
     (handoff_from (((engine Composer) (adapter (Claude)))))
     (read_back (((true 1)))))
    ((depth 2) (copied ("its own"))
     (handoff_from (((engine Composer) (adapter (Claude))))) (read_back (())))
    |}]
;;

let%expect_test
    "bridge:codex subagent uses process_cwd and External_backend instructions"
  =
  with_sandbox
  @@ fun t ->
  let backend_empty = Filename.concat t.dir "backend-empty" in
  Core_unix.mkdir_p backend_empty;
  let host_project = Filename.concat t.dir "host-project" in
  Core_unix.mkdir_p host_project;
  let seen_cwd = ref "" in
  let seen_instructions = ref "" in
  let peer p =
    let read () =
      Option.map (Line_transport.Peer.read_line p) ~f:(fun l ->
        Json.parse l |> Or_error.ok_exn)
    in
    let write j = Line_transport.Peer.write_line p (Json.to_string j) in
    let reply j result =
      write
        (`Object
            [ "id", Option.value_exn (Json.member "id" j); "result", result ])
    in
    let rec loop () =
      match read () with
      | None -> ()
      | Some j ->
        (match Option.bind (Json.member "method" j) ~f:Json.string with
         | Some "initialize" ->
           reply j (`Object [ "userAgent", `String "codex/0.171.0" ])
         | Some "thread/start" ->
           let params = Json.member "params" j |> Option.value ~default:`Null in
           seen_cwd
           := Option.bind (Json.member "cwd" params) ~f:Json.string
              |> Option.value ~default:"";
           seen_instructions
           := Option.bind
                (Json.member "developerInstructions" params)
                ~f:Json.string
              |> Option.value ~default:"";
           reply
             j
             (`Object
                 [ "thread", `Object [ "id", `String "th-sub" ]
                 ; "model", `String "gpt-5.4"
                 ])
         | Some "model/list" -> reply j (`Object [ "data", `Array [] ])
         | Some "turn/start" ->
           reply
             j
             (`Object
                 [ ( "turn"
                   , `Object
                       [ "id", `String "tu-1"; "status", `String "inProgress" ]
                   )
                 ]);
           write
             (`Object
                 [ "method", `String "turn/started"
                 ; ( "params"
                   , `Object
                       [ "threadId", `String "th-sub"
                       ; "turn", `Object [ "id", `String "tu-1" ]
                       ] )
                 ]);
           write
             (`Object
                 [ "method", `String "item/completed"
                 ; ( "params"
                   , `Object
                       [ "threadId", `String "th-sub"
                       ; ( "item"
                         , `Object
                             [ "id", `String "m1"
                             ; "type", `String "agentMessage"
                             ; "text", `String "bridge subagent ok"
                             ] )
                       ] )
                 ]);
           write
             (`Object
                 [ "method", `String "turn/completed"
                 ; ( "params"
                   , `Object
                       [ "threadId", `String "th-sub"
                       ; ( "turn"
                         , `Object
                             [ "id", `String "tu-1"
                             ; "status", `String "completed"
                             ] )
                       ] )
                 ])
         | _ -> ());
        loop ()
    in
    loop ()
  in
  let ext =
    Composer_subagent.create
      ~engines:
        (Engines.create
           ~engines:[ Harness; Composer ]
           ~adapters:[ Backend Codex ]
           ()
         |> Or_error.ok_exn)
      ~current:(fun () ->
        { Engine_choice.engine = Composer; adapter = Some (Backend Codex) })
      ~harness_model:(fun () -> External_model.pending ~adapter:"backend:codex")
      ~external_models:(fun ~host:_ _ -> None)
      ~approval_mode:(fun () -> Approval_mode.Auto)
      ~plan_mode:(fun () -> false)
      ~add_spend:(fun ~usage:_ ~cost_usd:_ -> ())
      ~notice:ignore
      ~process_cwd:(fun adapter ~cwd ->
        if Adapter_id.on_backend adapter then backend_empty else cwd)
      ~spawn:(fun ~sw ~host:_ ~host_name:_ ~adapter:_ _ ->
        Ok (Line_transport.Peer.spawn ~sw peer))
      ()
  in
  let tool =
    Tool_subagent.create
      ~engines:(fun () -> Some ext)
      ~provider:(Faux_provider.create [])
      ~current_model:(fun () -> External_model.pending ~adapter:"backend:codex")
      ~current_thinking:(fun () -> Off)
      ~home:t.dir
      ()
  in
  let context =
    Tool.Context.create
      ~depth:1
      ~call_id:"c1"
      ~tools:Tools.all
      ~env:t.env
      ~cwd:host_project
      ()
  in
  (* 1. bridge:codex subagent gets backend_empty as thread/start cwd and
        External_backend system instructions referencing host_project. *)
  let res =
    Tool.execute tool context (Json.of_string {|{"task":"check files"}|})
  in
  printf
    "is_error=%b text=%s\n"
    res.is_error
    (String.split_lines res.text |> List.hd_exn);
  printf
    "thread/start cwd is backend_empty=%b\n"
    (String.equal !seen_cwd backend_empty);
  printf
    "instructions mention prigh MCP=%b\n"
    (String.is_substring !seen_instructions ~substring:"prigh MCP server");
  printf
    "instructions mention host_project=%b\n"
    (String.is_substring !seen_instructions ~substring:host_project);
  (* 2. Requesting engine=harness when no direct provider is configured gives
        a clear error instead of sending an external model to the harness. *)
  let err =
    Tool.execute
      tool
      context
      (Json.of_string {|{"task":"check","engine":"harness"}|})
  in
  printf
    "harness without direct provider: is_error=%b text=%s\n"
    err.is_error
    err.text;
  [%expect
    {|
    is_error=false text=bridge subagent ok
    thread/start cwd is backend_empty=true
    instructions mention prigh MCP=true
    instructions mention host_project=true
    harness without direct provider: is_error=true text=invalid arguments: no direct provider login is configured for harness subagents: log in to a direct provider or omit engine
    |}]
;;
