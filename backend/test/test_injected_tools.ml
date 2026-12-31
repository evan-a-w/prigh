open! Core
open! Prigh
module Json = Jsonaf

let fake name =
  { Tool.spec =
      { name
      ; description = sprintf "the %s tool" name
      ; parameters =
          `Object
            [ "type", `String "object"
            ; ( "properties"
              , `Object [ "action", `Object [ "type", `String "string" ] ] )
            ]
      ; parallel_safe = false
      ; destructive = Never
      ; on_host = false
      ; freeform = None
      ; native = None
      }
  ; run =
      (fun _ _ -> Tool_result.error "the fake runs only through the executor")
  }
;;

(* What a session offers: the file and process tools, the interaction
   tools and the backend's own, in no particular order. *)
let session_tools =
  Tools.all
  @ Tools.interaction
  @ List.map
      ~f:fake
      [ "worktree"
      ; "memory"
      ; "pull_request"
      ; "sessions"
      ; "issue"
      ; "repo"
      ; "subagent"
      ; "ask_session"
      ; "answer_session"
      ; "custom_instructions"
      ; "reply_to_comment"
      ]
;;

let%expect_test "default set" =
  let names native_questions =
    Injected_tools.select ~native_questions session_tools
    |> List.map ~f:Tool.name
  in
  print_s [%sexp (names true : string list)];
  print_s [%sexp (names false : string list)];
  [%expect
    {|
    (render_ui memory custom_instructions sessions ask_session answer_session
     pull_request issue repo worktree reply_to_comment subagent)
    (render_ui memory custom_instructions sessions ask_session answer_session
     pull_request issue repo worktree reply_to_comment subagent ask_user)
    |}];
  let canonical server tool =
    print_s
      [%sexp
        (server : string)
      , (tool : string)
      , (Injected_tools.canonical_of_mcp ~server ~tool : string option)]
  in
  canonical "prigh" "render_ui";
  canonical "prigh" "ask_user";
  canonical "prigh" "bash";
  canonical "github" "render_ui";
  [%expect
    {|
    (prigh render_ui (render_ui))
    (prigh ask_user (ask_user))
    (prigh bash ())
    (github render_ui ())
    |}]
;;

let%expect_test "Host session status follows current tool access" =
  let select names =
    Injected_tools.select ~native_questions:true (List.map names ~f:fake)
  in
  let execute _ _ ~cancel:_ = Tool_result.ok "" in
  let tools = select [ "session_status" ] in
  let host = Injected_tools.create ~tools:[] ~execute () in
  let show current =
    ignore (Injected_tools.set_tools host current : Injected_tools.Change.t);
    printf "guidance=%b\n" (Injected_tools.host_session_status host)
  in
  show (select [ "subagent_status" ]);
  show tools;
  show [];
  let restricted = Injected_tools.create ~previous:host ~tools:[] ~execute () in
  print_s
    [%sexp
      (List.map (Injected_tools.tools restricted) ~f:Tool.name : string list)];
  show tools;
  let bridge = Injected_tools.create_all ~tools ~execute () in
  printf "bridge=%b\n" (Injected_tools.host_session_status bridge);
  print_s
    [%sexp
      (Injected_tools.canonical_of_mcp ~server:"prigh" ~tool:"session_status"
       : string option)];
  [%expect
    {|
    guidance=false
    guidance=true
    guidance=false
    (subagent_status)
    guidance=true
    bridge=false
    (session_status)
    |}]
;;

let server () =
  let execute tool args ~cancel:_ =
    print_s
      [%sexp
        "executed", (Tool.name tool : string), (Json.to_string args : string)];
    match Tool.name tool with
    | "memory" -> Tool_result.ok "remembered"
    | "render_ui" ->
      Tool_result.ok
        ~images:[ { Image.mime_type = "image/png"; data = "iVBORw0KGgo=" } ]
        "Shown: chart \"Build times\"."
    | "repo" ->
      Tool_result.error "not signed in to GitHub: Settings → Git hosting"
    | "issue" -> failwith "boom"
    | _ -> Tool_result.ok ""
  in
  Injected_tools.create
    ~tools:(Injected_tools.select ~native_questions:true session_tools)
    ~execute
    ()
;;

let exchange t line =
  print_endline ("> " ^ line);
  match Injected_tools.handle_line t line with
  | None -> print_endline "< (nothing)"
  | Some reply ->
    let version = sprintf {|"version":%S|} Version.to_string in
    print_endline
      ("< "
       ^ String.substr_replace_all
           reply
           ~pattern:version
           ~with_:{|"version":"VERSION"|})
;;

let%expect_test "initialize and list" =
  let t = server () in
  exchange
    t
    {|{"jsonrpc":"2.0","id":0,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"codex","version":"0.166.0"}}}|};
  exchange t {|{"jsonrpc":"2.0","method":"notifications/initialized"}|};
  exchange t {|{"jsonrpc":"2.0","id":"p","method":"ping"}|};
  [%expect
    {|
    > {"jsonrpc":"2.0","id":0,"method":"initialize","params":{"protocolVersion":"2025-03-26","capabilities":{},"clientInfo":{"name":"codex","version":"0.166.0"}}}
    < {"jsonrpc":"2.0","id":0,"result":{"protocolVersion":"2025-03-26","capabilities":{"tools":{"listChanged":true}},"serverInfo":{"name":"prigh","version":"VERSION"},"instructions":"prigh's tools for the user's session: components shown in the chat, the user's memory, other sessions, pull requests, issues and CI through the user's sign-in, worktrees, and subagents (see the subagent tool)."}}
    > {"jsonrpc":"2.0","method":"notifications/initialized"}
    < (nothing)
    > {"jsonrpc":"2.0","id":"p","method":"ping"}
    < {"jsonrpc":"2.0","id":"p","result":{}}
    |}];
  (* An unknown revision gets ours. *)
  exchange
    t
    {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"1999-01-01"}}|};
  [%expect
    {|
    > {"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"1999-01-01"}}
    < {"jsonrpc":"2.0","id":1,"result":{"protocolVersion":"2025-06-18","capabilities":{"tools":{"listChanged":true}},"serverInfo":{"name":"prigh","version":"VERSION"},"instructions":"prigh's tools for the user's session: components shown in the chat, the user's memory, other sessions, pull requests, issues and CI through the user's sign-in, worktrees, and subagents (see the subagent tool)."}}
    |}];
  (match
     Injected_tools.handle
       t
       (Json.parse {|{"jsonrpc":"2.0","id":2,"method":"tools/list"}|}
        |> Or_error.ok_exn)
   with
   | Some (`Object fields) ->
     (match List.Assoc.find fields "result" ~equal:String.equal with
      | Some result ->
        (match Json.member "tools" result with
         | Some (`Array tools) ->
           List.iter tools ~f:(fun tool ->
             let str name =
               match Json.member name tool with
               | Some (`String s) -> s
               | _ -> "?"
             in
             let description = str "description" in
             printf
               "%s: %s%s\n"
               (str "name")
               (String.prefix description 50)
               (match Json.member "inputSchema" tool with
                | Some (`Object _) -> ""
                | _ -> " (no schema!)"))
         | _ -> print_endline "no tools")
      | None -> print_endline "no result")
   | _ -> print_endline "no response");
  [%expect
    {|
    render_ui: Shows rich components inline in the user's chat in
    memory: the memory tool
    custom_instructions: the custom_instructions tool
    sessions: the sessions tool
    ask_session: the ask_session tool
    answer_session: the answer_session tool
    pull_request: the pull_request tool
    issue: the issue tool
    repo: the repo tool
    worktree: the worktree tool
    reply_to_comment: the reply_to_comment tool
    subagent: PREFERRED: Always use this prigh subagent tool (an
    |}]
;;

let%expect_test "tools/call" =
  let t = server () in
  exchange
    t
    {|{"jsonrpc":"2.0","id":3,"method":"tools/call","params":{"name":"memory","arguments":{"action":"recall"}}}|};
  exchange
    t
    {|{"jsonrpc":"2.0","id":4,"method":"tools/call","params":{"name":"render_ui","arguments":{"components":[]}}}|};
  exchange
    t
    {|{"jsonrpc":"2.0","id":5,"method":"tools/call","params":{"name":"repo"}}|};
  exchange
    t
    {|{"jsonrpc":"2.0","id":6,"method":"tools/call","params":{"name":"issue","arguments":{}}}|};
  [%expect
    {|
    > {"jsonrpc":"2.0","id":3,"method":"tools/call","params":{"name":"memory","arguments":{"action":"recall"}}}
    (executed memory "{\"action\":\"recall\"}")
    < {"jsonrpc":"2.0","id":3,"result":{"content":[{"type":"text","text":"remembered"}],"isError":false}}
    > {"jsonrpc":"2.0","id":4,"method":"tools/call","params":{"name":"render_ui","arguments":{"components":[]}}}
    (executed render_ui "{\"components\":[]}")
    < {"jsonrpc":"2.0","id":4,"result":{"content":[{"type":"text","text":"Shown: chart \"Build times\"."},{"type":"image","data":"iVBORw0KGgo=","mimeType":"image/png"}],"isError":false}}
    > {"jsonrpc":"2.0","id":5,"method":"tools/call","params":{"name":"repo"}}
    (executed repo {})
    < {"jsonrpc":"2.0","id":5,"result":{"content":[{"type":"text","text":"not signed in to GitHub: Settings → Git hosting"}],"isError":true}}
    > {"jsonrpc":"2.0","id":6,"method":"tools/call","params":{"name":"issue","arguments":{}}}
    (executed issue {})
    < {"jsonrpc":"2.0","id":6,"result":{"content":[{"type":"text","text":"(Failure boom)"}],"isError":true}}
    |}]
;;

let%expect_test "errors" =
  let t = server () in
  exchange
    t
    {|{"jsonrpc":"2.0","id":7,"method":"tools/call","params":{"name":"bash","arguments":{"command":"ls"}}}|};
  exchange
    t
    {|{"jsonrpc":"2.0","id":8,"method":"tools/call","params":{"name":"memory","arguments":"recall"}}|};
  exchange t {|{"jsonrpc":"2.0","id":9,"method":"tools/call","params":{}}|};
  exchange t {|{"jsonrpc":"2.0","id":10,"method":"resources/list"}|};
  exchange t {|{"jsonrpc":"2.0","id":11}|};
  exchange t {|{"jsonrpc":"2.0","id":12,"result":{}}|};
  exchange t {|not json|};
  [%expect
    {|
    > {"jsonrpc":"2.0","id":7,"method":"tools/call","params":{"name":"bash","arguments":{"command":"ls"}}}
    < {"jsonrpc":"2.0","id":7,"error":{"code":-32602,"message":"unknown tool bash: prigh offers render_ui, memory, custom_instructions, sessions, ask_session, answer_session, pull_request, issue, repo, worktree, reply_to_comment, subagent"}}
    > {"jsonrpc":"2.0","id":8,"method":"tools/call","params":{"name":"memory","arguments":"recall"}}
    < {"jsonrpc":"2.0","id":8,"error":{"code":-32602,"message":"arguments must be an object"}}
    > {"jsonrpc":"2.0","id":9,"method":"tools/call","params":{}}
    < {"jsonrpc":"2.0","id":9,"error":{"code":-32602,"message":"tools/call needs a tool name"}}
    > {"jsonrpc":"2.0","id":10,"method":"resources/list"}
    < {"jsonrpc":"2.0","id":10,"error":{"code":-32601,"message":"method not found: resources/list"}}
    > {"jsonrpc":"2.0","id":11}
    < {"jsonrpc":"2.0","id":11,"error":{"code":-32600,"message":"no method"}}
    > {"jsonrpc":"2.0","id":12,"result":{}}
    < (nothing)
    > not json
    < {"jsonrpc":"2.0","id":null,"error":{"code":-32700,"message":"parse error: json: unexpected string: 'not'"}}
    |}]
;;

let%expect_test "Claude Code in-band" =
  let t = server () in
  let codec = Claude_codec.create () in
  let feed line =
    List.iter (Claude_codec.handle_line codec line) ~f:(function
      | Mcp request -> print_endline (Injected_tools.claude_reply t request)
      | other -> print_s [%sexp (other : Claude_codec.Output.t)])
  in
  feed
    {|{"type":"control_request","request_id":"r-1","request":{"subtype":"mcp_message","server_name":"prigh","message":{"jsonrpc":"2.0","id":0,"method":"ping"}}}|};
  [%expect
    {| {"type":"control_response","response":{"subtype":"success","request_id":"r-1","response":{"mcp_response":{"jsonrpc":"2.0","id":0,"result":{}}}}} |}];
  feed
    {|{"type":"control_request","request_id":"r-2","request":{"subtype":"mcp_message","server_name":"prigh","message":{"jsonrpc":"2.0","method":"notifications/initialized"}}}|};
  feed
    {|{"type":"control_request","request_id":"r-3","request":{"subtype":"mcp_message","server_name":"prigh","message":{"jsonrpc":"2.0","id":7,"method":"tools/call","params":{"name":"memory","arguments":{"action":"recall"}}}}}|};
  feed
    {|{"type":"control_request","request_id":"r-4","request":{"subtype":"mcp_message","server_name":"linear","message":{"jsonrpc":"2.0","id":8,"method":"tools/list"}}}|};
  [%expect
    {|
    {"type":"control_response","response":{"subtype":"success","request_id":"r-2","response":{"mcp_response":{"jsonrpc":"2.0","result":{}}}}}
    (executed memory "{\"action\":\"recall\"}")
    {"type":"control_response","response":{"subtype":"success","request_id":"r-3","response":{"mcp_response":{"jsonrpc":"2.0","id":7,"result":{"content":[{"type":"text","text":"remembered"}],"isError":false}}}}}
    {"type":"control_response","response":{"subtype":"success","request_id":"r-4","response":{"mcp_response":{"jsonrpc":"2.0","id":8,"error":{"code":-32601,"message":"no in-band MCP server \"linear\" here: the only one is \"prigh\""}}}}}
    |}]
;;

let%expect_test "bridge config" =
  let bridge =
    Injected_tools.Bridge.create
      ~prigh:"/nix/store/xxx-prigh/bin/prigh"
      ~socket:"/run/user/1000/prigh/mcp-3.sock"
      ~token:"t0k3n"
  in
  print_s [%sexp (bridge : Injected_tools.Bridge.t)];
  let key, value = Injected_tools.Bridge.codex_config bridge in
  print_endline (key ^ " = " ^ Json.to_string value);
  print_endline (Json.to_string (Injected_tools.Bridge.acp_server bridge));
  [%expect
    {|
    ((command /nix/store/xxx-prigh/bin/prigh) (args (mcp-bridge))
     (env
      ((PRIGH_MCP_SOCKET /run/user/1000/prigh/mcp-3.sock)
       (PRIGH_MCP_TOKEN t0k3n))))
    mcp_servers.prigh = {"command":"/nix/store/xxx-prigh/bin/prigh","args":["mcp-bridge"],"env":{"PRIGH_MCP_SOCKET":"/run/user/1000/prigh/mcp-3.sock","PRIGH_MCP_TOKEN":"t0k3n"}}
    {"name":"prigh","command":"/nix/store/xxx-prigh/bin/prigh","args":["mcp-bridge"],"env":[{"name":"PRIGH_MCP_SOCKET","value":"/run/user/1000/prigh/mcp-3.sock"},{"name":"PRIGH_MCP_TOKEN","value":"t0k3n"}]}
    |}]
;;

let%expect_test "mcp-bridge relay" =
  Eio_main.run (fun env ->
    let dir = Filename_unix.temp_dir "prigh-bridge" "" in
    let path = dir ^/ "mcp.sock" in
    Eio.Switch.run (fun sw ->
      let listening =
        Eio.Net.listen ~sw ~backlog:1 (Eio.Stdenv.net env) (`Unix path)
      in
      (* The backend's end: answers each line until the bridge's input ends,
         then says goodbye and closes. *)
      Eio.Fiber.fork ~sw (fun () ->
        Eio.Net.accept_fork ~sw listening ~on_error:raise (fun flow _ ->
          let reader = Eio.Buf_read.of_flow flow ~max_size:65536 in
          Stdlib.Seq.iter
            (fun line ->
               Eio.Flow.copy_string (sprintf "reply to %s\n" line) flow)
            (Eio.Buf_read.lines reader);
          Eio.Flow.copy_string "bye\n" flow));
      let socket = Eio.Net.connect ~sw (Eio.Stdenv.net env) (`Unix path) in
      let out = Buffer.create 64 in
      Mcp_bridge.relay
        ~stdin:(Eio.Flow.string_source "one\ntwo\n")
        ~stdout:(Eio.Flow.buffer_sink out)
        socket;
      print_string (Buffer.contents out));
    let show = function
      | Ok () -> print_endline "ok"
      | Error e ->
        print_endline
          (String.substr_replace_all
             (Error.to_string_hum e)
             ~pattern:dir
             ~with_:"$DIR")
    in
    show (Mcp_bridge.run env ~socket:None ~token:None);
    show
      (Mcp_bridge.run
         env
         ~socket:(Some (dir ^/ "gone.sock"))
         ~token:(Some "t0k3n")));
  [%expect
    {|
    reply to one
    reply to two
    bye
    $PRIGH_MCP_SOCKET or $PRIGH_MCP_TOKEN is not set: prigh mcp-bridge is started by a harness prigh runs (Codex, an ACP agent), not by hand
    cannot reach prigh's tools at $DIR/gone.sock: the session that started this harness is gone
    |}]
;;

let%expect_test "all_tools mode (backend-hosted)" =
  let names native_questions =
    Injected_tools.select_all ~native_questions session_tools
    |> List.map ~f:Tool.name
  in
  print_s [%sexp (names true : string list)];
  print_s [%sexp (names false : string list)];
  List.iter
    [ "prigh", "bash"; "prigh", "read"; "prigh", "edit"; "github", "bash" ]
    ~f:(fun (server, tool) ->
      print_s
        [%sexp
          (server : string)
        , (tool : string)
        , (Injected_tools.canonical_of_mcp_all ~server ~tool : string option)]);
  let t =
    Injected_tools.create_all
      ~tools:(Injected_tools.select_all ~native_questions:false session_tools)
      ~execute:(fun tool args ~cancel:_ ->
        Tool_result.ok (sprintf "%s:%s" (Tool.name tool) (Json.to_string args)))
      ()
  in
  exchange
    t
    {|{"jsonrpc":"2.0","id":0,"method":"initialize","params":{"protocolVersion":"2025-06-18"}}|};
  exchange
    t
    {|{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"bash","arguments":{"command":"uname -s"}}}|};
  [%expect
    {|
    (bash read write edit ls grep find web_fetch web_search render_ui worktree
     memory pull_request sessions issue repo subagent ask_session answer_session
     custom_instructions reply_to_comment)
    (bash read write edit ls grep find web_fetch web_search ask_user render_ui
     worktree memory pull_request sessions issue repo subagent ask_session
     answer_session custom_instructions reply_to_comment)
    (prigh bash (bash))
    (prigh read (read))
    (prigh edit (edit))
    (github bash ())
    > {"jsonrpc":"2.0","id":0,"method":"initialize","params":{"protocolVersion":"2025-06-18"}}
    < {"jsonrpc":"2.0","id":0,"result":{"protocolVersion":"2025-06-18","capabilities":{"tools":{"listChanged":true}},"serverInfo":{"name":"prigh","version":"VERSION"},"instructions":"prigh's complete toolset for the user's session: file, search and shell tools executed on the user's active tool host, plus components shown in the chat, the user's memory, other sessions, pull requests, issues and CI through the user's sign-in, worktrees, and subagents. Use these MCP tools for all workspace interaction."}}
    > {"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"bash","arguments":{"command":"uname -s"}}}
    < {"jsonrpc":"2.0","id":1,"result":{"content":[{"type":"text","text":"bash:{\"command\":\"uname -s\"}"}],"isError":false}}
    |}]
;;

let%expect_test "dynamic set_tools updates tools/list, tools/call and notifies" =
  let base_tools = [ fake "bash"; fake "read" ] in
  let screen : Computer_info.t =
    { backend = "fake"
    ; detail = Some "fake"
    ; platform = "linux"
    ; output = Some "fake-1"
    ; width = 1280
    ; height = 720
    ; scale = 1.0
    ; scaled_width = 1280
    ; scaled_height = 720
    ; monitors = []
    }
  in
  let computer_tool = Tool_computer.for_screen ~native:true screen in
  (* Both select and select_all include computer even when spec.native is set. *)
  let selected_all =
    Injected_tools.select_all
      ~native_questions:false
      (base_tools @ [ computer_tool ])
  in
  let selected_host =
    Injected_tools.select
      ~native_questions:false
      (base_tools @ [ computer_tool ])
  in
  print_s [%sexp (List.map selected_all ~f:Tool.name : string list)];
  print_s [%sexp (List.map selected_host ~f:Tool.name : string list)];
  let t =
    Injected_tools.create_all
      ~tools:base_tools
      ~execute:(fun tool args ~cancel:_ ->
        Tool_result.ok (sprintf "%s:%s" (Tool.name tool) (Json.to_string args)))
      ()
  in
  let notifications = ref 0 in
  Injected_tools.on_tools_changed t (fun () ->
    incr notifications;
    printf
      "notify #%d: %s\n"
      !notifications
      Injected_tools.list_changed_notification);
  let list_names () =
    match
      Injected_tools.handle
        t
        (Json.parse {|{"jsonrpc":"2.0","id":10,"method":"tools/list"}|}
         |> Or_error.ok_exn)
    with
    | Some json ->
      let names =
        Option.bind (Json.member "result" json) ~f:(Json.member "tools")
        |> Option.bind ~f:Json.list
        |> Option.value ~default:[]
        |> List.filter_map ~f:(fun tool ->
          Option.bind (Json.member "name" tool) ~f:Json.string)
      in
      print_s [%sexp (names : string list)]
    | None -> print_endline "(none)"
  in
  list_names ();
  (* Calling computer before it is added fails. *)
  exchange
    t
    {|{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"computer","arguments":{"action":"screenshot"}}}|};
  (* Setting the same tools does not fire notification. *)
  print_s
    [%sexp (Injected_tools.set_tools t base_tools : Injected_tools.Change.t)];
  (* Switching to a host with computer adds it and fires notification. *)
  print_s
    [%sexp
      (Injected_tools.set_tools t (base_tools @ [ computer_tool ])
       : Injected_tools.Change.t)];
  list_names ();
  exchange
    t
    {|{"jsonrpc":"2.0","id":2,"method":"tools/call","params":{"name":"computer","arguments":{"action":"screenshot"}}}|};
  [%expect
    {|
    (bash read computer)
    (computer)
    (bash read)
    > {"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"computer","arguments":{"action":"screenshot"}}}
    < {"jsonrpc":"2.0","id":1,"error":{"code":-32602,"message":"unknown tool computer: prigh offers bash, read"}}
    Unchanged
    notify #1: {"jsonrpc":"2.0","method":"notifications/tools/list_changed"}
    Added
    (bash read computer)
    > {"jsonrpc":"2.0","id":2,"method":"tools/call","params":{"name":"computer","arguments":{"action":"screenshot"}}}
    < {"jsonrpc":"2.0","id":2,"result":{"content":[{"type":"text","text":"computer:{\"action\":\"screenshot\"}"}],"isError":false}}
    |}]
;;

let%expect_test "set_tools: a description or schema change redefines" =
  let bash = fake "bash" in
  let t =
    Injected_tools.create_all
      ~tools:[ bash ]
      ~execute:(fun _ _ ~cancel:_ -> Tool_result.ok "")
      ()
  in
  Injected_tools.on_tools_changed t (fun () -> print_endline "notified");
  let set label tools =
    printf
      "%s: %s\n"
      label
      (Sexp.to_string
         [%sexp (Injected_tools.set_tools t tools : Injected_tools.Change.t)])
  in
  set "same" [ fake "bash" ];
  set
    "description"
    [ { bash with spec = { bash.spec with description = "runs commands" } } ];
  set
    "schema"
    [ { bash with
        spec =
          { bash.spec with
            description = "runs commands"
          ; parameters = `Object [ "type", `String "object" ]
          }
      }
    ];
  set
    "same again"
    [ { bash with
        spec =
          { bash.spec with
            description = "runs commands"
          ; parameters = `Object [ "type", `String "object" ]
          }
      }
    ];
  (* The same MCP server on two hosts, in two versions: switching between
     them redefines it, never adds a tool. *)
  let on host =
    let tool = fake "mcp__fs__read" in
    { tool with spec = { tool.spec with description = "reads, " ^ host } }
  in
  set "on mac" [ bash; on "v1" ];
  set "on linux" [ bash; on "v2" ];
  set "back on mac" [ bash; on "v1" ];
  [%expect
    {|
    same: Unchanged
    notified
    description: Redefined
    notified
    schema: Redefined
    same again: Unchanged
    notified
    on mac: Added
    notified
    on linux: Redefined
    notified
    back on mac: Redefined
    |}]
;;

let%expect_test "served tools grow only: a dropped one stays listed, refused" =
  let schema keys =
    `Object
      (List.map keys ~f:(fun key ->
         match key with
         | "type" -> "type", `String "object"
         | key -> key, `Object [ "a", `Number "1"; "b", `Number "2" ]))
  in
  let tool ?(keys = [ "type"; "properties" ]) name =
    let tool = fake name in
    { tool with spec = { tool.spec with parameters = schema keys } }
  in
  let t =
    Injected_tools.create_all
      ~tools:[ tool "bash"; tool "computer" ]
      ~execute:(fun tool _ ~cancel:_ -> Tool_result.ok (Tool.name tool))
      ()
  in
  let set label tools =
    printf
      "%s: %s\n"
      label
      (Sexp.to_string
         [%sexp (Injected_tools.set_tools t tools : Injected_tools.Change.t)])
  in
  let names t = List.map (Injected_tools.tools t) ~f:Tool.name in
  set
    "reordered keys"
    [ tool ~keys:[ "properties"; "type" ] "bash"; tool "computer" ];
  set "computer gone" [ tool "bash" ];
  print_s [%sexp (names t : string list)];
  List.iter [ "bash"; "computer"; "nope" ] ~f:(fun name ->
    printf
      "unavailable %s: %s\n"
      name
      (match Injected_tools.unavailable t name with
       | None -> "no"
       | Some refusal -> Tool_refusal.text refusal));
  exchange
    t
    {|{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"computer","arguments":{}}}|};
  set "back" [ tool "bash"; tool "computer" ];
  exchange
    t
    {|{"jsonrpc":"2.0","id":2,"method":"tools/call","params":{"name":"computer","arguments":{}}}|};
  set "grown" [ tool "bash"; tool "computer"; tool "read" ];
  (* The next process on the thread serves what this one did. *)
  let next =
    Injected_tools.create_all
      ~previous:t
      ~tools:[ tool "bash" ]
      ~execute:(fun tool _ ~cancel:_ -> Tool_result.ok (Tool.name tool))
      ()
  in
  print_s [%sexp (names next : string list)];
  [%expect
    {|
    reordered keys: Unchanged
    computer gone: Unchanged
    (bash computer)
    unavailable bash: no
    unavailable computer: computer is not available in this session now: what offered it (the active tool host, an MCP server, the session's mode) no longer does. Do without it, or ask the user.
    unavailable nope: no
    > {"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"computer","arguments":{}}}
    < {"jsonrpc":"2.0","id":1,"result":{"content":[{"type":"text","text":"computer is not available in this session now: what offered it (the active tool host, an MCP server, the session's mode) no longer does. Do without it, or ask the user."}],"isError":true}}
    back: Unchanged
    > {"jsonrpc":"2.0","id":2,"method":"tools/call","params":{"name":"computer","arguments":{}}}
    < {"jsonrpc":"2.0","id":2,"result":{"content":[{"type":"text","text":"computer"}],"isError":false}}
    grown: Added
    (bash computer read)
    |}]
;;

let%expect_test "result_to_mcp sends a tool's own bounded output whole" =
  Tool_test_helpers.with_sandbox
  @@ fun t ->
  Tool_test_helpers.write
    t
    "big.txt"
    (List.init 2001 ~f:(fun i -> sprintf "line %d\n" (i + 1)) |> String.concat);
  let context = Tool.Context.create ~env:t.env ~cwd:t.dir () in
  let result =
    Tool.execute Tool_read.tool context (`Object [ "path", `String "big.txt" ])
  in
  let sent =
    Injected_tools.result_to_mcp result
    |> Json.member "content"
    |> Option.bind ~f:Json.list
    |> Option.bind ~f:List.hd
    |> Option.bind ~f:(Json.member "text")
    |> Option.bind ~f:Json.string
    |> Option.value_exn
  in
  let lines = String.split_lines sent in
  printf
    "same=%b lines=%d omitted=%b\n%s\n%s\n"
    (String.equal sent result.text)
    (List.length lines)
    (List.exists lines ~f:(String.is_prefix ~prefix:"[... "))
    (List.nth_exn lines 1999)
    (List.last_exn lines);
  [%expect
    {|
    same=true lines=2002 omitted=false
    line 2000
    [showing lines 1-2000 of 2001; use offset=2001 to continue]
    |}]
;;

let%expect_test "Injected_calls: matched by arguments, key order aside" =
  let calls = Injected_calls.create () in
  let args json = Json.parse json |> Or_error.ok_exn in
  Injected_calls.add calls ~tool:"bash" ~args:(args {|{"a":1,"b":2}|}) "first";
  Injected_calls.add calls ~tool:"bash" ~args:(args {|{"c":3}|}) "second";
  Injected_calls.add calls ~tool:"read" ~args:(args {|{}|}) "third";
  let take ?oldest tool json =
    printf
      "%s %s -> %s\n"
      tool
      json
      (Option.value
         (Injected_calls.take ?oldest calls ~tool ~args:(args json))
         ~default:"-")
  in
  take "bash" {|{"c":3}|};
  take "bash" {|{"c":3}|};
  take "bash" {|{"x":0}|};
  take ~oldest:true "bash" {|{"x":0}|};
  take "read" {|{}|};
  printf "empty=%b\n" (Injected_calls.is_empty calls);
  Injected_calls.add calls ~tool:"bash" ~args:(args {|{"b":2,"a":1}|}) "again";
  take "bash" {|{"a":1,"b":2}|};
  [%expect
    {|
    bash {"c":3} -> second
    bash {"c":3} -> -
    bash {"x":0} -> -
    bash {"x":0} -> first
    read {} -> third
    empty=true
    bash {"a":1,"b":2} -> again
    |}]
;;

let%expect_test "notifications/cancelled cancels the call it names" =
  Eio_mock.Backend.run
  @@ fun () ->
  let t =
    Injected_tools.create
      ~tools:(Injected_tools.select ~native_questions:true session_tools)
      ~execute:(fun tool _ ~cancel ->
        printf "%s running\n" (Tool.name tool);
        Cancellation.await cancel;
        Tool_result.error "[cancelled]")
      ()
  in
  let call id =
    sprintf
      {|{"jsonrpc":"2.0","id":%s,"method":"tools/call","params":{"name":"memory","arguments":{}}}|}
      id
  in
  Eio.Fiber.all
    [ (fun () -> exchange t (call "7"))
    ; (fun () -> exchange t (call {|"s"|}))
    ; (fun () ->
        (* Another id, then neither: nothing happens. *)
        exchange
          t
          {|{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":8}}|};
        exchange
          t
          {|{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":7,"reason":"timed out"}}|};
        exchange
          t
          {|{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":"s"}}|})
    ];
  [%expect
    {|
    > {"jsonrpc":"2.0","id":7,"method":"tools/call","params":{"name":"memory","arguments":{}}}
    memory running
    > {"jsonrpc":"2.0","id":"s","method":"tools/call","params":{"name":"memory","arguments":{}}}
    memory running
    > {"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":8}}
    < (nothing)
    > {"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":7,"reason":"timed out"}}
    < (nothing)
    > {"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":"s"}}
    < (nothing)
    < {"jsonrpc":"2.0","id":7,"result":{"content":[{"type":"text","text":"[cancelled]"}],"isError":true}}
    < {"jsonrpc":"2.0","id":"s","result":{"content":[{"type":"text","text":"[cancelled]"}],"isError":true}}
    |}]
;;
