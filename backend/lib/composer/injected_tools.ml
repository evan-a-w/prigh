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
    else [ `Object [ "type", `String "text"; "text", `String result.text ] ]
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

(* A call by the client it came from and its JSON-RPC id. *)
module Call_key = struct
  module T = struct
    type t = int * string [@@deriving compare, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)

  let create ~client id = client, Json.to_string id
end

(* Antigravity gives up on an MCP call after 180s. *)
let wait_limit = 150.

(* A day. *)
let client_timeout_seconds = 86_400

type t =
  { mutable tools : Tool.t list
  ; execute : Tool.t -> Json.t -> cancel:Cancellation.t -> Tool_result.t
  ; in_flight : Cancellation.t list Call_key.Table.t (** the calls running *)
  ; all_tools : bool
  ; mutable on_tools_changed : (unit -> unit) list
  }

let create ~tools ~execute =
  { tools
  ; execute
  ; in_flight = Call_key.Table.create ()
  ; all_tools = false
  ; on_tools_changed = []
  }
;;

let create_all ~tools ~execute =
  { tools
  ; execute
  ; in_flight = Call_key.Table.create ()
  ; all_tools = true
  ; on_tools_changed = []
  }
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

let set_tools t tools =
  let old_names = List.map t.tools ~f:Tool.name in
  let new_names = List.map tools ~f:Tool.name in
  t.tools <- tools;
  let changed = not (List.equal String.equal old_names new_names) in
  if changed then List.iter (List.rev t.on_tools_changed) ~f:(fun f -> f ());
  changed
;;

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

let call t ~client ~id params =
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
       let key = Call_key.create ~client id in
       let cancel = Cancellation.create () in
       Hashtbl.add_multi t.in_flight ~key ~data:cancel;
       let result =
         Exn.protect
           ~finally:(fun () ->
             Hashtbl.change t.in_flight key ~f:(fun calls ->
               match
                 List.filter (Option.value calls ~default:[]) ~f:(fun c ->
                   not (phys_equal c cancel))
               with
               | [] -> None
               | calls -> Some calls))
           ~f:(fun () ->
             match t.execute tool arguments ~cancel with
             | result -> result
             | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
             | exception exn -> Tool_result.error (Exn.to_string exn))
       in
       response ~id (result_to_mcp result))
;;

(* The client gave up on a call: it stops, and its result goes unread. *)
let cancelled t ~client params =
  Option.iter
    (Option.bind params ~f:(Json.member "requestId"))
    ~f:(fun id ->
      List.iter
        (Hashtbl.find_multi t.in_flight (Call_key.create ~client id))
        ~f:Cancellation.cancel)
;;

let handle ?(client = 0) t (message : Json.t) =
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
  | Some "notifications/cancelled", None ->
    cancelled t ~client params;
    None
  | Some _, None -> None (* other notifications: initialized, ... *)
  | Some method_, Some id ->
    Some
      (match method_ with
       | "initialize" -> response ~id (initialize t params)
       | "ping" -> response ~id (`Object [])
       | "tools/list" ->
         response
           ~id
           (`Object [ "tools", `Array (List.map t.tools ~f:tool_json) ])
       | "tools/call" -> call t ~client ~id params
       | other ->
         error ~id Rpc_error.method_not_found ("method not found: " ^ other))
;;

let handle_line ?client t line =
  match Json.parse line with
  | Ok json -> Option.map (handle ?client t json) ~f:Json.to_string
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
