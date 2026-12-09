open! Core
open! Import

let server_name = "prigh"

let default_names ~native_questions =
  [ Tool_render_ui.name
  ; Tool_memory.name
  ; Tool_custom_instructions.name
  ; Tool_sessions.name
  ; Tool_ask_session.name
  ; Tool_answer_session.name
  ; Tool_pull_request.name
  ; Tool_issue.name
  ; Tool_repo.name
  ; Tool_worktree.name
  ; Tool_review_reply.name
  ; Tool_computer.name
  ; Goal.tool_name
  ; Tool_subagent.name
  ]
  @ List.map Tool_subagent.control_tools ~f:Tool.name
  @ if native_questions then [] else [ Tool_ask_user.name ]
;;

let select ~native_questions tools =
  List.filter_map (default_names ~native_questions) ~f:(fun name ->
    List.find tools ~f:(fun t -> String.equal (Tool.name t) name))
;;

let select_all ~native_questions tools =
  List.filter tools ~f:(fun (t : Tool.t) ->
    not (native_questions && String.equal (Tool.name t) Tool_ask_user.name))
;;

let canonical_of_mcp ~server ~tool =
  if
    String.equal server server_name
    && List.mem (default_names ~native_questions:false) tool ~equal:String.equal
  then Some tool
  else None
;;

let canonical_of_mcp_all ~server ~tool =
  if String.equal server server_name then Some tool else None
;;

let result_to_mcp (result : Tool_result.t) =
  let text =
    if String.is_empty result.text && not (List.is_empty result.images)
    then []
    else (
      let shown = Truncate.head_and_tail result.text in
      [ `Object [ "type", `String "text"; "text", `String shown.text ] ])
  in
  let images =
    List.map result.images ~f:(fun (image : Image.t) ->
      `Object
        [ "type", `String "image"
        ; "data", `String image.data
        ; "mimeType", `String image.mime_type
        ])
  in
  `Object
    [ "content", `Array (text @ images)
    ; ("isError", if result.is_error then `True else `False)
    ]
;;

let image_limit = Image.Limit.tighten Image.Limit.default

let fit_images ~env ?cancel ?search_path (result : Tool_result.t) =
  match result.images with
  | [] -> result
  | images ->
    let images, _ =
      Image_fit.images ~env ?cancel ?search_path image_limit images
    in
    { result with images }
;;

type t =
  { mutable tools : Tool.t list
  ; execute : Tool.t -> Json.t -> Tool_result.t
  ; all_tools : bool
  ; mutable on_tools_changed : (unit -> unit) list
  }

let create ~tools ~execute =
  { tools; execute; all_tools = false; on_tools_changed = [] }
;;

let create_all ~tools ~execute =
  { tools; execute; all_tools = true; on_tools_changed = [] }
;;

let tools t = t.tools

let list_changed_notification =
  Json.to_string
    (`Object
        [ "jsonrpc", `String "2.0"
        ; "method", `String "notifications/tools/list_changed"
        ])
;;

let on_tools_changed t f = t.on_tools_changed <- f :: t.on_tools_changed

(* MCP revisions we can speak; the client's is echoed when it is one. *)
let protocol_versions = [ "2025-06-18"; "2025-03-26"; "2024-11-05" ]

module Rpc_error = struct
  let parse = -32700
  let invalid_request = -32600
  let method_not_found = -32601
  let invalid_params = -32602
end

let response ~id result =
  `Object [ "jsonrpc", `String "2.0"; "id", id; "result", result ]
;;

let error ~id code message =
  `Object
    [ "jsonrpc", `String "2.0"
    ; "id", id
    ; ( "error"
      , `Object
          [ "code", `Number (Int.to_string code); "message", `String message ] )
    ]
;;

let string_member name json =
  match Json.member name json with
  | Some (`String s) -> Some s
  | _ -> None
;;

let initialize t params =
  let version =
    match Option.bind params ~f:(string_member "protocolVersion") with
    | Some v when List.mem protocol_versions v ~equal:String.equal -> v
    | Some _ | None -> List.hd_exn protocol_versions
  in
  let instructions =
    if t.all_tools
    then
      "prigh's complete toolset for the user's session: file, search and shell \
       tools executed on the user's active tool host, plus components shown in \
       the chat, the user's memory, other sessions, pull requests, issues and \
       CI through the user's sign-in, worktrees, and subagents. Use these MCP \
       tools for all workspace interaction."
    else
      "prigh's tools for the user's session: components shown in the chat, the \
       user's memory, other sessions, pull requests, issues and CI through the \
       user's sign-in, worktrees, and subagents. Always use prigh's subagent \
       (and subagent_*) tools — not your own built-in or native subagent, \
       agent, task or swarm tools — when spawning or managing subagents, so \
       they run in prigh's UI with live progress, worktree tracking and \
       steering (defaults to this session's engine, model and host; only \
       switch engine, model or host when the user explicitly asks)."
  in
  `Object
    [ "protocolVersion", `String version
    ; "capabilities", `Object [ "tools", `Object [ "listChanged", `True ] ]
    ; ( "serverInfo"
      , `Object
          [ "name", `String server_name; "version", `String Version.to_string ]
      )
    ; "instructions", `String instructions
    ]
;;

let subagent_mcp_prefix =
  "PREFERRED: Always use this prigh subagent tool (and subagent_*) instead of \
   any built-in or native subagent, invoke_subagent, Agent, Task or swarm \
   tool, so subagents appear in prigh's UI with live progress, worktree \
   tracking and steering. "
;;

let tool_json (tool : Tool.t) =
  let description =
    if String.equal tool.spec.name Tool_subagent.name
    then subagent_mcp_prefix ^ tool.spec.description
    else tool.spec.description
  in
  `Object
    [ "name", `String tool.spec.name
    ; "description", `String description
    ; "inputSchema", tool.spec.parameters
    ]
;;

(* What [tools/list] serves changed: a name, a description or a schema. *)
let set_tools t tools =
  let changed =
    not
      (List.equal
         Json.exactly_equal
         (List.map t.tools ~f:tool_json)
         (List.map tools ~f:tool_json))
  in
  t.tools <- tools;
  if changed then List.iter (List.rev t.on_tools_changed) ~f:(fun f -> f ());
  changed
;;

let call t ~id params =
  let name = Option.bind params ~f:(string_member "name") in
  let arguments =
    match Option.bind params ~f:(Json.member "arguments") with
    | None | Some `Null -> Ok (`Object [])
    | Some (`Object _ as args) -> Ok args
    | Some _ -> Error "arguments must be an object"
  in
  match name, arguments with
  | None, _ -> error ~id Rpc_error.invalid_params "tools/call needs a tool name"
  | Some _, Error message -> error ~id Rpc_error.invalid_params message
  | Some name, Ok arguments ->
    (match
       List.find t.tools ~f:(fun tool -> String.equal (Tool.name tool) name)
     with
     | None ->
       error
         ~id
         Rpc_error.invalid_params
         (sprintf
            "unknown tool %s: prigh offers %s"
            name
            (String.concat ~sep:", " (List.map t.tools ~f:Tool.name)))
     | Some tool ->
       let result =
         match t.execute tool arguments with
         | result -> result
         | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
         | exception exn -> Tool_result.error (Exn.to_string exn)
       in
       response ~id (result_to_mcp result))
;;

let handle t (message : Json.t) =
  let id = Json.member "id" message in
  let method_ = string_member "method" message in
  let params = Json.member "params" message in
  match method_, id with
  | None, _ ->
    (* A response to a request we never send, or garbage: nothing to say
       unless it carries an id we could answer. *)
    (match id, Json.member "result" message, Json.member "error" message with
     | Some id, None, None ->
       Some (error ~id Rpc_error.invalid_request "no method")
     | _ -> None)
  | Some _, None -> None (* notifications: initialized, cancelled, ... *)
  | Some method_, Some id ->
    Some
      (match method_ with
       | "initialize" -> response ~id (initialize t params)
       | "ping" -> response ~id (`Object [])
       | "tools/list" ->
         response
           ~id
           (`Object [ "tools", `Array (List.map t.tools ~f:tool_json) ])
       | "tools/call" -> call t ~id params
       | other ->
         error ~id Rpc_error.method_not_found ("method not found: " ^ other))
;;

let handle_line t line =
  match Json.parse line with
  | Ok json -> Option.map (handle t json) ~f:Json.to_string
  | Error err ->
    Some
      (Json.to_string
         (error
            ~id:`Null
            Rpc_error.parse
            ("parse error: " ^ Error.to_string_hum err)))
;;

let claude_reply t (request : Claude_codec.Mcp_request.t) =
  let reply =
    if String.equal request.server server_name
    then handle t request.message
    else (
      match Json.member "id" request.message with
      | None -> None
      | Some id ->
        Some
          (error
             ~id
             Rpc_error.method_not_found
             (sprintf
                "no in-band MCP server %S here: the only one is %S"
                request.server
                server_name)))
  in
  Claude_codec.mcp_reply ~request_id:request.request_id reply
;;

module Bridge = struct
  type t =
    { command : string
    ; args : string list
    ; env : (string * string) list
    }
  [@@deriving sexp_of]

  let create ~prigh ~socket ~token =
    { command = prigh
    ; args = [ "mcp-bridge" ]
    ; env = [ Mcp_bridge.socket_env, socket; Mcp_bridge.token_env, token ]
    }
  ;;

  let with_route t ~route =
    { t with
      env =
        List.map t.env ~f:(fun (k, v) ->
          if String.equal k Mcp_bridge.token_env
          then k, v ^ ":" ^ route
          else k, v)
    }
  ;;

  let server_json t =
    `Object
      [ "command", `String t.command
      ; "args", `Array (List.map t.args ~f:(fun a -> `String a))
      ; "env", `Object (List.map t.env ~f:(fun (k, v) -> k, `String v))
      ]
  ;;

  let codex_config t = "mcp_servers." ^ server_name, server_json t

  let acp_server t =
    `Object
      [ "name", `String server_name
      ; "command", `String t.command
      ; "args", `Array (List.map t.args ~f:(fun a -> `String a))
      ; ( "env"
        , `Array
            (List.map t.env ~f:(fun (name, value) ->
               `Object [ "name", `String name; "value", `String value ])) )
      ]
  ;;
end
