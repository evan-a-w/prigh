open! Core
open! Prigh
open Eio.Std
module Server = Fake_http_server
module T = Openai_responses.For_testing
module Json = Jsonaf

let codex_model = Option.value_exn (Model.default_for Openai_codex)
let openai_model = Option.value_exn (Model.default_for Openai)

let tools =
  [ { Tool_spec.name = "bash"
    ; parallel_safe = false
    ; on_host = true
    ; freeform = None
    ; native = None
    ; destructive = Always
    ; description = "Run a command"
    ; parameters =
        `Object
          [ "type", `String "object"
          ; ( "properties"
            , `Object [ "cmd", `Object [ "type", `String "string" ] ] )
          ]
    }
  ]
;;

let request
      ?(model = codex_model)
      ?(thinking = Thinking.Off)
      ?(tools = tools)
      ?system
      ?max_tokens
      ?cache_key
      ?account
      messages
  =
  { Provider.Request.model
  ; system
  ; messages
  ; tools
  ; thinking
  ; max_tokens
  ; cache_key
  ; account
  }
;;

let reasoning_item =
  {|{"type":"reasoning","id":"rs_1","summary":[{"type":"summary_text","text":"Plan"}],"encrypted_content":"ENC"}|}
;;

let conversation =
  [ Message.user "list files"
  ; Assistant
      { content =
          [ Content.thinking ~signature:reasoning_item "Plan"
          ; Text "Listing."
          ; Tool_call
              { id = "call_1"
              ; name = "bash"
              ; arguments = {|{"cmd":"ls"}|}
              ; extra = None
              }
          ]
      ; stop_reason = Tool_use
      ; usage = Usage.zero
      ; model = Model.key codex_model
      ; account = None
      }
  ; Tool_result
      { tool_call_id = "call_1"
      ; tool_name = "bash"
      ; text = "a\nb"
      ; is_error = false
      ; images = []
      }
  ; Assistant
      { content =
          [ Content.thinking ~signature:"foreign" "x"
          ; Content.thinking "unsigned"
          ; Text "Done."
          ; Text "Really."
          ]
      ; stop_reason = End_turn
      ; usage = Usage.zero
      ; model = "anthropic/claude-opus-4-6"
      ; account = None
      }
  ]
;;

let%expect_test
    "codex request body: instructions, replayed reasoning, function calls, \
     tools"
  =
  print_endline
    (Json.to_string_hum
       (T.request_body
          ~endpoint:(Codex { access_token = "t"; account_id = "acct" })
          (request ~system:"Be brief." ~thinking:(On (Some Max)) conversation)));
  [%expect
    {|
    {
      "model": "gpt-6.1-sol",
      "stream": true,
      "store": false,
      "instructions": "Be brief.",
      "input": [
        {
          "type": "message",
          "role": "user",
          "content": [
            {
              "type": "input_text",
              "text": "list files"
            }
          ]
        },
        {
          "type": "reasoning",
          "id": "rs_1",
          "summary": [
            {
              "type": "summary_text",
              "text": "Plan"
            }
          ],
          "encrypted_content": "ENC"
        },
        {
          "type": "message",
          "role": "assistant",
          "id": "msg_prigh_1",
          "status": "completed",
          "content": [
            {
              "type": "output_text",
              "text": "Listing.",
              "annotations": []
            }
          ]
        },
        {
          "type": "function_call",
          "call_id": "call_1",
          "name": "bash",
          "arguments": "{\"cmd\":\"ls\"}"
        },
        {
          "type": "function_call_output",
          "call_id": "call_1",
          "output": "a\nb"
        },
        {
          "type": "message",
          "role": "assistant",
          "id": "msg_prigh_3",
          "status": "completed",
          "content": [
            {
              "type": "output_text",
              "text": "Done.",
              "annotations": []
            }
          ]
        },
        {
          "type": "message",
          "role": "assistant",
          "id": "msg_prigh_3_1",
          "status": "completed",
          "content": [
            {
              "type": "output_text",
              "text": "Really.",
              "annotations": []
            }
          ]
        }
      ],
      "include": [
        "reasoning.encrypted_content"
      ],
      "tool_choice": "auto",
      "parallel_tool_calls": true,
      "tools": [
        {
          "type": "function",
          "name": "bash",
          "description": "Run a command",
          "parameters": {
            "type": "object",
            "properties": {
              "cmd": {
                "type": "string"
              }
            }
          },
          "strict": false
        }
      ],
      "reasoning": {
        "effort": "max",
        "summary": "auto"
      },
      "text": {
        "verbosity": "low"
      }
    }
    |}]
;;

let%expect_test
    "openai request body: max_output_tokens, default instructions, thinking off"
  =
  let body =
    T.request_body
      ~endpoint:(Openai { api_key = "k" })
      (request
         ~model:openai_model
         ~max_tokens:500
         ~tools:[]
         [ Message.user "hi" ])
  in
  print_endline (Json.to_string body);
  [%expect
    {| {"model":"gpt-5.5","stream":true,"store":false,"instructions":"You are a helpful assistant.","input":[{"type":"message","role":"user","content":[{"type":"input_text","text":"hi"}]}],"include":["reasoning.encrypted_content"],"tool_choice":"auto","parallel_tool_calls":true,"reasoning":{"effort":"none"},"max_output_tokens":500} |}]
;;

let%expect_test
    "prompt_cache_key: sent to OpenAI and Codex, not to custom servers"
  =
  let cache_key_of endpoint ~cache_key =
    match
      Json.member
        "prompt_cache_key"
        (T.request_body
           ~endpoint
           (request ?cache_key ~tools:[] [ Message.user "hi" ]))
    with
    | Some json -> Json.to_string json
    | None -> "(absent)"
  in
  List.iter
    [ "openai", Openai_responses.Endpoint.Openai { api_key = "k" }
    ; "codex", Codex { access_token = "t"; account_id = "a" }
    ; ( "custom"
      , Custom { provider = Custom "local"; api_key = None; headers = [] } )
    ]
    ~f:(fun (name, endpoint) ->
      printf
        "%s: %s, without a key: %s\n"
        name
        (cache_key_of endpoint ~cache_key:(Some "session-1"))
        (cache_key_of endpoint ~cache_key:None));
  [%expect
    {|
    openai: "session-1", without a key: (absent)
    codex: "session-1", without a key: (absent)
    custom: (absent), without a key: (absent)
    |}]
;;

let%expect_test "headers" =
  List.iter
    (T.headers (Openai { api_key = "sk-k" }))
    ~f:(fun (k, v) -> printf "%s: %s\n" k v);
  print_endline "--";
  List.iter
    (T.headers (Codex { access_token = "tok"; account_id = "acct-1" }))
    ~f:(fun (k, v) -> printf "%s: %s\n" k v);
  [%expect
    {|
    Authorization: Bearer sk-k
    --
    Authorization: Bearer tok
    chatgpt-account-id: acct-1
    originator: prigh
    OpenAI-Beta: responses=experimental
    User-Agent: prigh/0.1.0
    |}]
;;

let stream_fixture =
  [ {|{"type":"response.created","response":{"id":"resp_1"}}|}
  ; {|{"type":"response.output_item.added","output_index":0,"item":{"type":"reasoning","id":"rs_1","summary":[]}}|}
  ; {|{"type":"response.reasoning_summary_part.added","output_index":0,"summary_index":0}|}
  ; {|{"type":"response.reasoning_summary_text.delta","output_index":0,"delta":"Think"}|}
  ; {|{"type":"response.reasoning_summary_part.added","output_index":0,"summary_index":1}|}
  ; {|{"type":"response.reasoning_summary_text.delta","output_index":0,"delta":"more"}|}
  ; {|{"type":"response.output_item.done","output_index":0,"item":{"type":"reasoning","id":"rs_1","summary":[{"type":"summary_text","text":"Think"},{"type":"summary_text","text":"more"}],"encrypted_content":"ENC1"}}|}
  ; {|{"type":"response.output_item.added","output_index":1,"item":{"type":"message","id":"msg_1","role":"assistant"}}|}
  ; {|{"type":"response.output_text.delta","output_index":1,"delta":"Running"}|}
  ; {|{"type":"response.output_text.delta","output_index":1,"delta":" ls."}|}
  ; {|{"type":"response.output_item.done","output_index":1,"item":{"type":"message"}}|}
  ; {|{"type":"response.output_item.added","output_index":2,"item":{"type":"function_call","id":"fc_1","call_id":"call_9","name":"bash","arguments":""}}|}
  ; {|{"type":"response.function_call_arguments.delta","output_index":2,"delta":"{\"cmd\":"}|}
  ; {|{"type":"response.function_call_arguments.delta","output_index":2,"delta":"\"ls\"}"}|}
  ; {|{"type":"response.output_item.done","output_index":2,"item":{"type":"function_call","call_id":"call_9","name":"bash","arguments":"{\"cmd\":\"ls\"}"}}|}
  ; {|{"type":"response.output_item.added","output_index":3,"item":{"type":"function_call","id":"fc_2","call_id":"call_10","name":"bash","arguments":""}}|}
  ; {|{"type":"response.output_item.done","output_index":3,"item":{"type":"function_call","call_id":"call_10","name":"bash","arguments":"{\"cmd\":\"pwd\"}"}}|}
  ; {|{"type":"response.completed","response":{"id":"resp_1","usage":{"input_tokens":100,"input_tokens_details":{"cached_tokens":80},"output_tokens":20}}}|}
  ]
;;

let%expect_test
    "parse events: reasoning summary parts, signature, text, tool calls with \
     and without deltas"
  =
  let events, stop, usage = T.parse_events stream_fixture in
  print_s [%sexp (events : Assistant_event.t list)];
  print_s [%sexp (stop : Stop_reason.t), (usage : Usage.t)];
  [%expect
    {|
    ((Thinking_delta Think) (Thinking_delta  "\
                                            \n\
                                            \n")
     (Thinking_delta more)
     (Thinking_signature
      "{\"type\":\"reasoning\",\"id\":\"rs_1\",\"summary\":[{\"type\":\"summary_text\",\"text\":\"Think\"},{\"type\":\"summary_text\",\"text\":\"more\"}],\"encrypted_content\":\"ENC1\"}")
     (Text_delta Running) (Text_delta " ls.")
     (Tool_call_start (index 0) (id call_9) (name bash))
     (Tool_call_delta (index 0) (arguments "{\"cmd\":"))
     (Tool_call_delta (index 0) (arguments "\"ls\"}"))
     (Tool_call_start (index 1) (id call_10) (name bash))
     (Tool_call_delta (index 1) (arguments "{\"cmd\":\"pwd\"}")))
    (Tool_use ((input 100) (output 20) (cache_read 80)))
    |}];
  let show events =
    let events, stop, _ = T.parse_events events in
    print_s [%sexp (events : Assistant_event.t list), (stop : Stop_reason.t)]
  in
  show
    [ {|{"type":"response.output_text.delta","output_index":0,"delta":"partial"}|}
    ; {|{"type":"response.incomplete","response":{"incomplete_details":{"reason":"max_output_tokens"},"usage":{"input_tokens":1,"output_tokens":2}}}|}
    ];
  show
    [ {|{"type":"response.failed","response":{"error":{"code":"server_error","message":"boom"}}}|}
    ];
  show [ {|{"type":"error","code":"usage_limit_reached","message":"limit"}|} ];
  (* Completed, with [incomplete_details: null]: not cut short. *)
  show
    [ {|{"type":"response.output_text.delta","output_index":0,"delta":"done"}|}
    ; {|{"type":"response.completed","response":{"incomplete_details":null,"usage":{"input_tokens":1,"output_tokens":2}}}|}
    ];
  show
    [ {|{"type":"response.incomplete","response":{"incomplete_details":{"reason":"content_filter"}}}|}
    ];
  show
    [ {|{"type":"response.incomplete","response":{"incomplete_details":null}}|}
    ];
  (* The status decides, whichever event carries it. *)
  show
    [ {|{"type":"response.completed","response":{"status":"incomplete","incomplete_details":{"reason":"max_output_tokens"}}}|}
    ];
  show [ {|{"type":"response.completed","response":{"status":"cancelled"}}|} ];
  (* No terminal event: the connection closed mid-response. *)
  show
    [ {|{"type":"response.output_text.delta","output_index":0,"delta":"half"}|}
    ];
  [%expect
    {|
    (((Text_delta partial)) Length)
    (() (Error boom))
    (() (Error "limit (usage limit reached)"))
    (((Text_delta done)) End_turn)
    (() (Error "the response was cut short (content_filter)"))
    (() (Error "the response was cut short (no reason given)"))
    (() Length)
    (() (Error "the response was cancelled"))
    (((Text_delta half)) (Error "the stream ended before the response finished"))
    |}]
;;

let%expect_test "failed responses retain partial output and reported usage" =
  let events, stop, usage =
    Openai_responses.For_testing.parse_events
      [ {|{"type":"response.output_text.delta","delta":"half"}|}
      ; {|{"type":"response.failed","response":{"usage":{"input_tokens":5,"output_tokens":1},"error":{"message":"boom"}}}|}
      ]
  in
  print_s [%sexp (events : Assistant_event.t list), (stop : Stop_reason.t)];
  printf "%d %d\n" usage.input usage.output;
  [%expect
    {|
    (((Text_delta half)) (Error boom))
    5 1
    |}]
;;

let%expect_test
    "Responses: every byte split including UTF-8, CRLF and a final error at EOF"
  =
  let wire =
    "data: {\"type\":\"response.output_text.delta\",\r\n\
     data: \"delta\":\"café\"}\r\n\
     \r\n\
     data: {\"type\":\"error\",\"message\":\"boom\"}"
  in
  let parse i =
    let parser = Sse.create () in
    let first = Sse.feed parser (String.prefix wire i) in
    let second = Sse.feed parser (String.drop_prefix wire i) in
    let events = first @ second @ Option.to_list (Sse.finish parser) in
    let deltas, stop, _ =
      T.parse_events (List.map events ~f:(fun e -> e.data))
    in
    match deltas, stop with
    | [ Text_delta text ], Error message -> text ^ ": " ^ message
    | _ -> failwithf "unexpected stream at byte %d" i ()
  in
  List.init (String.length wire + 1) ~f:parse
  |> List.dedup_and_sort ~compare:String.compare
  |> List.iter ~f:print_endline;
  [%expect {| café: boom |}]
;;

let sse events =
  String.concat
    (List.map events ~f:(fun data ->
       let type_ =
         Json.string_exn
           (Option.value_exn (Json.member "type" (Json.of_string data)))
       in
       sprintf "event: %s\ndata: %s\n\n" type_ data))
;;

let%expect_test "stream end to end against the codex endpoint" =
  Eio_main.run
  @@ fun env ->
  Switch.run
  @@ fun sw ->
  let server =
    Server.start ~sw ~env ~handler:(fun _ ->
      { status = 200
      ; headers = [ "Content-Type", "text/event-stream" ]
      ; chunks = [ 0., sse stream_fixture ]
      })
  in
  let provider =
    Openai_responses.create
      ~env
      ~base_url:(Server.url server "")
      ~endpoint:(Codex { access_token = "tok"; account_id = "acct-1" })
      ()
  in
  let message =
    provider.stream
      (request ~thinking:(On None) [ Message.user "hi" ])
      ~cancel:Cancellation.never
      ~on_event:ignore
  in
  print_s [%sexp (message : Message.Assistant.t)];
  let r = List.hd_exn (Server.requests server) in
  print_endline r.request_line;
  List.iter
    [ "authorization"; "chatgpt-account-id"; "openai-beta"; "originator" ]
    ~f:(fun h ->
      printf
        "%s: %s\n"
        h
        (Option.value (Server.Request.header r h) ~default:"-"));
  print_endline
    (Json.to_string
       (Option.value_exn (Json.member "reasoning" (Json.of_string r.body))));
  [%expect
    {|
    ((content
      ((Thinking
        ((text  "Think\
               \n\
               \nmore")
         (signature
          ("{\"type\":\"reasoning\",\"id\":\"rs_1\",\"summary\":[{\"type\":\"summary_text\",\"text\":\"Think\"},{\"type\":\"summary_text\",\"text\":\"more\"}],\"encrypted_content\":\"ENC1\"}"))))
       (Text "Running ls.")
       (Tool_call ((id call_9) (name bash) (arguments "{\"cmd\":\"ls\"}")))
       (Tool_call ((id call_10) (name bash) (arguments "{\"cmd\":\"pwd\"}")))))
     (stop_reason Tool_use) (usage ((input 100) (output 20) (cache_read 80)))
     (model openai-codex/gpt-6.1-sol))
    POST /codex/responses HTTP/1.1
    authorization: Bearer tok
    chatgpt-account-id: acct-1
    openai-beta: responses=experimental
    originator: prigh
    {"summary":"auto"}
    |}]
;;

let%expect_test "images: in prompts and tool results" =
  let body =
    T.request_body
      ~endpoint:(Codex { access_token = "t"; account_id = "acct" })
      (request (Image_fixtures.conversation ~model:(Model.key codex_model)))
  in
  print_endline (Json.to_string_hum (Json.member_exn "input" body));
  [%expect
    {|
    [
      {
        "type": "message",
        "role": "user",
        "content": [
          {
            "type": "input_text",
            "text": "what is this?"
          },
          {
            "type": "input_image",
            "detail": "auto",
            "image_url": "data:image/png;base64,SHOT"
          }
        ]
      },
      {
        "type": "message",
        "role": "user",
        "content": [
          {
            "type": "input_image",
            "detail": "auto",
            "image_url": "data:image/jpeg;base64,PHOTO"
          }
        ]
      },
      {
        "type": "function_call",
        "call_id": "call_1",
        "name": "read",
        "arguments": "{\"path\":\"a.png\"}"
      },
      {
        "type": "function_call_output",
        "call_id": "call_1",
        "output": [
          {
            "type": "input_text",
            "text": "Read image file [image/png, 3x2]"
          },
          {
            "type": "input_image",
            "detail": "auto",
            "image_url": "data:image/png;base64,READ"
          }
        ]
      }
    ]
    |}]
;;

let%expect_test
    "freeform tools: sent as custom tools, replayed as custom tool calls, \
     streamed into an [input] argument"
  =
  let patch_tool = Tool_apply_patch.tool.spec in
  let messages =
    [ Message.user "fix it"
    ; Assistant
        { content =
            [ Tool_call
                { id = "call_1"
                ; name = "apply_patch"
                ; arguments =
                    {|{"input":"*** Begin Patch\n*** Delete File: a\n*** End Patch"}|}
                ; extra = None
                }
            ; Tool_call
                { id = "call_2"
                ; name = "bash"
                ; arguments = {|{"cmd":"ls"}|}
                ; extra = None
                }
            ]
        ; stop_reason = Tool_use
        ; usage = Usage.zero
        ; model = Model.key codex_model
        ; account = None
        }
    ; Tool_result
        { tool_call_id = "call_1"
        ; tool_name = "apply_patch"
        ; text = "Success. Updated the following files:\nD a"
        ; is_error = false
        ; images = []
        }
    ; Tool_result
        { tool_call_id = "call_2"
        ; tool_name = "bash"
        ; text = "b"
        ; is_error = false
        ; images = []
        }
    ]
  in
  let body =
    T.request_body
      ~endpoint:(Codex { access_token = "t"; account_id = "a" })
      (request ~tools:(tools @ [ patch_tool ]) messages)
  in
  let member name json = Option.value_exn (Json.member name json) in
  let rec elide : Json.t -> Json.t = function
    | `String s when String.length s > 50 -> `String (String.prefix s 50 ^ "...")
    | `Object fields -> `Object (List.map fields ~f:(fun (k, v) -> k, elide v))
    | `Array items -> `Array (List.map items ~f:elide)
    | json -> json
  in
  let show_object json = print_endline (Json.to_string (elide json)) in
  List.iter (Json.list_exn (member "tools" body)) ~f:show_object;
  List.iter (Json.list_exn (member "input" body)) ~f:show_object;
  print_endline
    (String.split_lines
       (Json.string_exn
          (member
             "description"
             (List.last_exn (Json.list_exn (member "tools" body)))))
     |> List.last_exn);
  [%expect
    {|
    {"type":"function","name":"bash","description":"Run a command","parameters":{"type":"object","properties":{"cmd":{"type":"string"}}},"strict":false}
    {"type":"custom","name":"apply_patch","description":"Use the `apply_patch` tool to edit files.\nYour pat...","format":{"type":"grammar","syntax":"lark","definition":"start: begin_patch hunk+ end_patch\nbegin_patch: \"*..."}}
    {"type":"message","role":"user","content":[{"type":"input_text","text":"fix it"}]}
    {"type":"custom_tool_call","call_id":"call_1","name":"apply_patch","input":"*** Begin Patch\n*** Delete File: a\n*** End Patch"}
    {"type":"function_call","call_id":"call_2","name":"bash","arguments":"{\"cmd\":\"ls\"}"}
    {"type":"custom_tool_call_output","call_id":"call_1","output":"Success. Updated the following files:\nD a"}
    {"type":"function_call_output","call_id":"call_2","output":"b"}
    This is a FREEFORM tool: send the input as plain text, not wrapped in JSON.
    |}];
  let events, stop, _ =
    T.parse_events
      [ {|{"type":"response.output_item.added","output_index":0,"item":{"type":"custom_tool_call","call_id":"call_3","name":"apply_patch","input":""}}|}
      ; {|{"type":"response.custom_tool_call_input.delta","output_index":0,"delta":"*** Begin Patch\n*** Add File: \"q\".txt\n"}|}
      ; {|{"type":"response.custom_tool_call_input.delta","output_index":0,"delta":"+caf\u00e9 \\ tab\t\n*** End Patch"}|}
      ; {|{"type":"response.output_item.done","output_index":0,"item":{"type":"custom_tool_call","call_id":"call_3","name":"apply_patch","input":"ignored: deltas were seen"}}|}
      ; {|{"type":"response.output_item.added","output_index":1,"item":{"type":"custom_tool_call","call_id":"call_4","name":"apply_patch","input":""}}|}
      ; {|{"type":"response.output_item.done","output_index":1,"item":{"type":"custom_tool_call","call_id":"call_4","name":"apply_patch","input":"whole \"input\""}}|}
      ; {|{"type":"response.completed","response":{"status":"completed"}}|}
      ]
  in
  print_s [%sexp (events : Assistant_event.t list), (stop : Stop_reason.t)];
  let builder = Assistant_builder.create ~model:"m" in
  List.iter events ~f:(Assistant_builder.apply builder);
  let message =
    Assistant_builder.finish builder ~stop_reason:stop ~usage:Usage.zero
  in
  List.iter (Message.Assistant.tool_calls message) ~f:(fun call ->
    print_s [%sexp (Content.Tool_call.parse_arguments call : Json.t Or_error.t)]);
  [%expect
    {|
    (((Tool_call_start (index 0) (id call_3) (name apply_patch))
      (Tool_call_delta (index 0) (arguments "{\"input\":\""))
      (Tool_call_delta (index 0)
       (arguments "*** Begin Patch\\n*** Add File: \\\"q\\\".txt\\n"))
      (Tool_call_delta (index 0)
       (arguments "+caf\195\169 \\\\ tab\\t\\n*** End Patch"))
      (Tool_call_delta (index 0) (arguments "\"}"))
      (Tool_call_start (index 1) (id call_4) (name apply_patch))
      (Tool_call_delta (index 1) (arguments "{\"input\":\""))
      (Tool_call_delta (index 1) (arguments "whole \\\"input\\\""))
      (Tool_call_delta (index 1) (arguments "\"}")))
     Tool_use)
    (Ok
     (Object
      ((input
        (String
          "*** Begin Patch\
         \n*** Add File: \"q\".txt\
         \n+caf\195\169 \\ tab\t\
         \n*** End Patch")))))
    (Ok (Object ((input (String "whole \"input\"")))))
    |}]
;;

let%expect_test
    "reasoning per model and setting (clamped to the model's options first)"
  =
  let settings : Thinking.t list =
    Off
    :: On None
    :: List.map Thinking.Level.all ~f:(fun l -> Thinking.On (Some l))
  in
  let show ~endpoint key =
    let model = ok_exn (Model.resolve key) in
    printf "%s:\n" key;
    List.iter settings ~f:(fun thinking ->
      let body =
        T.request_body
          ~endpoint
          { (request ~model [ Message.user "hi" ]) with thinking }
      in
      printf
        "  %-8s reasoning=%s\n"
        (Thinking.to_string thinking)
        (Option.value_map
           (Json.member "reasoning" body)
           ~default:"-"
           ~f:Json.to_string))
  in
  show ~endpoint:(Openai { api_key = "k" }) "openai/gpt-5";
  show ~endpoint:(Openai { api_key = "k" }) "openai/gpt-5.5";
  show ~endpoint:(Openai { api_key = "k" }) "openai/gpt-5-pro";
  show ~endpoint:(Openai { api_key = "k" }) "openai/gpt-4.1";
  show
    ~endpoint:(Codex { access_token = "t"; account_id = "acct" })
    "openai-codex/gpt-6.1-sol";
  [%expect
    {|
    openai/gpt-5:
      off      reasoning={"summary":"auto"}
      default  reasoning={"summary":"auto"}
      minimal  reasoning={"effort":"minimal","summary":"auto"}
      low      reasoning={"effort":"low","summary":"auto"}
      medium   reasoning={"effort":"medium","summary":"auto"}
      high     reasoning={"effort":"high","summary":"auto"}
      xhigh    reasoning={"effort":"high","summary":"auto"}
      max      reasoning={"effort":"high","summary":"auto"}
    openai/gpt-5.5:
      off      reasoning={"effort":"none"}
      default  reasoning={"summary":"auto"}
      minimal  reasoning={"effort":"low","summary":"auto"}
      low      reasoning={"effort":"low","summary":"auto"}
      medium   reasoning={"effort":"medium","summary":"auto"}
      high     reasoning={"effort":"high","summary":"auto"}
      xhigh    reasoning={"effort":"xhigh","summary":"auto"}
      max      reasoning={"effort":"xhigh","summary":"auto"}
    openai/gpt-5-pro:
      off      reasoning={"summary":"auto"}
      default  reasoning={"summary":"auto"}
      minimal  reasoning={"effort":"high","summary":"auto"}
      low      reasoning={"effort":"high","summary":"auto"}
      medium   reasoning={"effort":"high","summary":"auto"}
      high     reasoning={"effort":"high","summary":"auto"}
      xhigh    reasoning={"effort":"high","summary":"auto"}
      max      reasoning={"effort":"high","summary":"auto"}
    openai/gpt-4.1:
      off      reasoning=-
      default  reasoning=-
      minimal  reasoning=-
      low      reasoning=-
      medium   reasoning=-
      high     reasoning=-
      xhigh    reasoning=-
      max      reasoning=-
    openai-codex/gpt-6.1-sol:
      off      reasoning={"summary":"auto"}
      default  reasoning={"summary":"auto"}
      minimal  reasoning={"effort":"low","summary":"auto"}
      low      reasoning={"effort":"low","summary":"auto"}
      medium   reasoning={"effort":"medium","summary":"auto"}
      high     reasoning={"effort":"high","summary":"auto"}
      xhigh    reasoning={"effort":"xhigh","summary":"auto"}
      max      reasoning={"effort":"max","summary":"auto"}
    |}]
;;

let%expect_test "reasoning is replayed only to the account that wrote it" =
  let id s = Or_error.ok_exn (Account_ref.of_string s) in
  let replayed ~written ~to_ =
    let conversation =
      List.map conversation ~f:(function
        | Message.Assistant a when String.equal a.model (Model.key codex_model)
          -> Message.Assistant { a with account = written }
        | m -> m)
    in
    let body =
      T.request_body
        ~endpoint:(Codex { access_token = "t"; account_id = "acct" })
        (request ?account:to_ conversation)
    in
    String.is_substring (Json.to_string body) ~substring:"ENC"
  in
  print_s
    [%sexp
      ([ replayed ~written:None ~to_:None
       ; replayed ~written:None ~to_:(Some Account_ref.main)
       ; replayed ~written:(Some "work") ~to_:(Some (id "work"))
       ; replayed ~written:(Some "work") ~to_:None
       ; replayed ~written:None ~to_:(Some (id "work"))
       ; replayed ~written:(Some "work") ~to_:(Some (id "home"))
       ]
       : bool list)];
  [%expect {| (true true true false false false) |}]
;;

let%expect_test
    "Chatgpt_plan endpoint: url, headers, request body, and SIWC errors"
  =
  let endpoint =
    Openai_responses.Endpoint.Chatgpt_plan { access_token = "tok" }
  in
  printf "base_url=%s\n" (Openai_responses.Endpoint.default_base_url endpoint);
  List.iter (T.headers endpoint) ~f:(fun (k, v) -> printf "  %s: %s\n" k v);
  let computer_tool =
    { (List.hd_exn tools) with
      name = Tool_computer.name
    ; native = Some (Tool_spec.Native.Computer { width = 1024; height = 768 })
    }
  in
  let body =
    T.request_body
      ~endpoint
      (request
         ~model:codex_model
         ~system:"Be concise."
         ~max_tokens:1024
         ~cache_key:"ck-1"
         ~tools:(tools @ [ computer_tool ])
         [ Message.user "hello" ])
  in
  let has field = Option.is_some (Json.member field body) in
  let str field =
    Option.value_map (Json.member field body) ~default:"-" ~f:Json.to_string
  in
  let tool_types =
    match Json.member "tools" body with
    | Some (`Array ts) ->
      List.filter_map ts ~f:(fun t ->
        Option.bind (Json.member "type" t) ~f:Json.string)
    | _ -> []
  in
  printf
    "store=%s stream=%s has_max_output_tokens=%b has_text=%b \
     prompt_cache_key=%s tool_types=%s\n"
    (str "store")
    (str "stream")
    (has "max_output_tokens")
    (has "text")
    (str "prompt_cache_key")
    (String.concat ~sep:"," tool_types);
  (* Streaming response.failed with subscription_sharing_usage_limit_exceeded *)
  let _, stop, _ =
    T.parse_events
      [ {|{"type":"response.failed","response":{"error":{"code":"subscription_sharing_usage_limit_exceeded","message":"App weekly limit reached."}}}|}
      ]
  in
  print_s [%sexp "stream_stop", (stop : Stop_reason.t)];
  (* HTTP 429 structured SIWC usage limit & HTTP 403 {"detail":"..."} admission error *)
  print_endline
    (Sse_request.error_message_of_body
       ~status:429
       {|{"error":{"code":"subscription_sharing_usage_limit_exceeded","message":"Weekly cap hit"}}|});
  print_endline
    (Sse_request.error_message_of_body
       ~status:403
       {|{"detail":"Direct routing not permitted in this region"}|});
  [%expect
    {|
    base_url=https://api.openai.com/v1
      Authorization: Bearer tok
      User-Agent: prigh/0.1.0
    store=false stream=true has_max_output_tokens=false has_text=false prompt_cache_key="ck-1" tool_types=function,function
    (stream_stop
     (Error
      "App weekly limit reached. (manage app usage limits at https://chatgpt.com/settings/usage) (usage limit reached)"))
    HTTP 429: Weekly cap hit (manage app usage limits at https://chatgpt.com/settings/usage) (usage limit reached)
    HTTP 403: Direct routing not permitted in this region
    |}]
;;
