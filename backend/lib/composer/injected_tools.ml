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
  ; Subagent_spec.name
  ]
  @ Tool_artifact.names
  @ Subagent_spec.control_names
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

let image_limit = Image.Limit.tighten Image.Limit.default

let fit_images ~env ?cancel ?search_path (result : Tool_result.t) =
  match result.images with
  | [] -> result
  | images ->
    let images, (outcome : Image_fit.Outcome.t) =
      Image_fit.images ~env ?cancel ?search_path image_limit images
    in
    (match outcome.unfit with
     | [] -> { result with images }
     | whys ->
       (* Over the default limit, no model takes it: it would only break the
          harness's thread. *)
       let images, left_out =
         List.partition_tf images ~f:(fun image ->
           not (Image.exceeds Image.Limit.default image))
       in
       let note =
         sprintf
           "[%d image(s) could not be made smaller (%s)%s]"
           (List.length whys)
           (String.concat
              ~sep:"; "
              (List.dedup_and_sort whys ~compare:String.compare))
           (match List.length left_out with
            | 0 -> ""
            | n ->
              sprintf
                ": %d over %s left out"
                n
                (Image.Limit.describe Image.Limit.default))
       in
       { result with
         images
       ; text =
           (if String.is_empty result.text
            then note
            else result.text ^ "\n" ^ note)
       })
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
  { mutable served : Tool.t list
  ; mutable current : Tool.t list
  ; execute : Tool.t -> Json.t -> cancel:Cancellation.t -> Tool_result.t
  ; in_flight : Cancellation.t list Call_key.Table.t (** the calls running *)
  ; all_tools : bool
  ; mutable on_tools_changed : (unit -> unit) list
  }

let same_name a b = String.equal (Tool.name a) (Tool.name b)

(* What is served once [tools] are current: what was served, each in its
   current definition when it has one, then the tools new to it. *)
let grow ~served tools =
  List.map served ~f:(fun old ->
    Option.value (List.find tools ~f:(same_name old)) ~default:old)
  @ List.filter tools ~f:(fun tool ->
    not (List.exists served ~f:(same_name tool)))
;;

let is_session_status tool =
  String.equal (Tool.name tool) Subagent_spec.session_status_name
;;

let make ~all_tools ?previous ~tools ~execute () =
  let served =
    match previous with
    | Some previous ->
      let served =
        if all_tools || List.exists tools ~f:is_session_status
        then previous.served
        else
          (* Host reopens on a status change. Do not carry a withdrawn
             status tool into the new process with its old instructions. *)
          List.filter previous.served ~f:(Fn.non is_session_status)
      in
      grow ~served tools
    | None -> tools
  in
  { served
  ; current = tools
  ; execute
  ; in_flight = Call_key.Table.create ()
  ; all_tools
  ; on_tools_changed = []
  }
;;

let create ?previous ~tools ~execute () =
  make ~all_tools:false ?previous ~tools ~execute ()
;;

let create_all ?previous ~tools ~execute () =
  make ~all_tools:true ?previous ~tools ~execute ()
;;

let tools t = t.served

let host_session_status t =
  (not t.all_tools) && List.exists t.current ~f:is_session_status
;;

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
       user's sign-in, worktrees, and subagents (see the subagent tool)."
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
    if String.equal tool.spec.name Subagent_spec.name
    then subagent_mcp_prefix ^ tool.spec.description
    else tool.spec.description
  in
  `Object
    [ "name", `String tool.spec.name
    ; "description", `String description
    ; "inputSchema", tool.spec.parameters
    ]
;;

module Change = struct
  type t =
    | Unchanged
    | Redefined
    | Added
  [@@deriving sexp_of, equal]
end

(* The served tools grow only: a harness may read [tools/list] once for its
   process (Antigravity), and a tool dropped from it would cost a new
   process and its prompt cache to take back. A served definition changed
   (compared canonically: key order aside) is served from now on, but only
   a tool added is a reason to start a new process: a tool redefined (the
   same MCP server's on another host) runs as it is now even where the old
   definition is what the harness read. *)
let set_tools t tools =
  let served = grow ~served:t.served tools in
  let change : Change.t =
    if List.length served > List.length t.served
    then Added
    else if
      List.equal
        Json_canonical.equal
        (List.map t.served ~f:tool_json)
        (List.map served ~f:tool_json)
    then Unchanged
    else Redefined
  in
  t.served <- served;
  t.current <- tools;
  (match change with
   | Unchanged -> ()
   | Redefined | Added ->
     List.iter (List.rev t.on_tools_changed) ~f:(fun f -> f ()));
  change
;;

let withdrawn name =
  Tool_refusal.Refused
    (sprintf
       "%s is not available in this session now: what offered it (the active \
        tool host, an MCP server, the session's mode) no longer does. Do \
        without it, or ask the user."
       name)
;;

let unavailable t name =
  let has tools =
    List.exists tools ~f:(fun tool -> String.equal (Tool.name tool) name)
  in
  Option.some_if (has t.served && not (has t.current)) (withdrawn name)
;;

let call t ~client ~id params =
  let name = Option.bind params ~f:(string_member "name") in
  let arguments =
    match Option.bind params ~f:(Json.member "arguments") with
    | None | Some `Null -> Ok (`Object [])
    | Some (`Object _ as args) -> Ok args
    | Some _ -> Error "arguments must be an object"
  in
  let find tools name =
    List.find tools ~f:(fun tool -> String.equal (Tool.name tool) name)
  in
  match name, arguments with
  | None, _ -> error ~id Rpc_error.invalid_params "tools/call needs a tool name"
  | Some _, Error message -> error ~id Rpc_error.invalid_params message
  | Some name, Ok arguments ->
    (match find t.current name, find t.served name with
     | None, None ->
       error
         ~id
         Rpc_error.invalid_params
         (sprintf
            "unknown tool %s: prigh offers %s"
            name
            (String.concat ~sep:", " (List.map t.current ~f:Tool.name)))
     | None, Some _ ->
       response ~id (result_to_mcp (Tool_refusal.to_result (withdrawn name)))
     | Some tool, _ ->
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
           (`Object [ "tools", `Array (List.map t.served ~f:tool_json) ])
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
