open! Core
open! Import

let default_base_url = "https://api.anthropic.com"
let api_version = "2023-06-01"
let claude_code_version = "2.1.322"

let claude_code_identity =
  "You are Claude Code, Anthropic's official CLI for Claude."
;;

let oauth_betas = [ "claude-code-20250219"; "oauth-2025-04-20" ]
let interleaved_thinking_beta = "interleaved-thinking-2025-05-14"

(* Claude Code 2.x tool names; OAuth requests must use this casing. *)
let claude_code_tools =
  [ "Read"
  ; "Write"
  ; "Edit"
  ; "Bash"
  ; "Grep"
  ; "Glob"
  ; "AskUserQuestion"
  ; "EnterPlanMode"
  ; "ExitPlanMode"
  ; "KillShell"
  ; "NotebookEdit"
  ; "Skill"
  ; "Task"
  ; "TaskOutput"
  ; "TodoWrite"
  ; "WebFetch"
  ; "WebSearch"
  ]
;;

let to_claude_code_name name =
  List.find claude_code_tools ~f:(String.Caseless.equal name)
  |> Option.value ~default:name
;;

let from_claude_code_name ~(tools : Tool_spec.t list) name =
  List.find_map tools ~f:(fun t ->
    Option.some_if (String.Caseless.equal t.name name) t.name)
  |> Option.value ~default:name
;;

let is_oauth_token token = String.is_substring token ~substring:"sk-ant-oat"

module Auth = struct
  type t =
    | Api_key of string
    | Oauth of string
    | Gateway of string option
end

let cache_control = "cache_control", `Object [ "type", `String "ephemeral" ]

let text_block ?(cached = false) text =
  `Object
    ([ "type", `String "text"; "text", `String text ]
     @ if cached then [ cache_control ] else [])
;;

let redacted_prefix = "redacted:"
let is_computer name = String.equal name Tool_computer.name

let computer_tool_use
      ~(computer : Native_computer.t option)
      (call : Content.Tool_call.t)
  =
  let tool_use ?toolset name input =
    `Object
      ([ "type", `String "tool_use"
       ; "id", `String call.id
       ; "name", `String name
       ]
       @ Option.value_map toolset ~default:[] ~f:(fun t ->
         [ "toolset_name", `String t ])
       @ [ "input", input ])
  in
  match computer with
  | Some Anthropic_toolset ->
    let name, input =
      Computer_native.to_anthropic ~toolset:true call.arguments
    in
    tool_use ~toolset:Tool_computer.name name input
  | Some (Anthropic_tool _) ->
    let name, input =
      Computer_native.to_anthropic ~toolset:false call.arguments
    in
    tool_use name input
  | Some Openai | None ->
    tool_use
      call.name
      (match Json.parse (Computer_native.generic call.arguments) with
       | Ok (`Object _ as json) -> json
       | Ok _ | Error _ -> `Object [])
;;

let assistant_block ~oauth ~replay_thinking ~computer (block : Content.t) =
  match block with
  | Content.Text "" | Server_tool _ -> None
  | Text text -> Some (`Object [ "type", `String "text"; "text", `String text ])
  | Thinking { signature = None; _ } -> None
  | Thinking { text; signature = Some signature } ->
    if not replay_thinking
    then None
    else if String.is_prefix signature ~prefix:redacted_prefix
    then
      Some
        (`Object
            [ "type", `String "redacted_thinking"
            ; ( "data"
              , `String
                  (String.chop_prefix_exn signature ~prefix:redacted_prefix) )
            ])
    else
      Some
        (`Object
            [ "type", `String "thinking"
            ; "thinking", `String text
            ; "signature", `String signature
            ])
  | Tool_call call when is_computer call.name ->
    Some (computer_tool_use ~computer call)
  | Tool_call call ->
    let input =
      match Content.Tool_call.parse_arguments call with
      | Ok json -> json
      | Error _ -> `Object []
    in
    Some
      (`Object
          [ "type", `String "tool_use"
          ; "id", `String call.id
          ; ( "name"
            , `String
                (if oauth then to_claude_code_name call.name else call.name) )
          ; "input", input
          ])
;;

(* A search is replayed as the provider sent it (its results carry
   encrypted content the model needs for citations); another provider's
   becomes text. One without a result yet is only replayed to continue the
   turn it is in ([continuing], after a [pause_turn]); otherwise it is
   dropped: a [server_tool_use] needs its result. *)
let server_tool_blocks ~same_provider ~continuing (tool : Content.Server_tool.t)
  =
  let as_text () = [ text_block (Content.Server_tool.as_text tool) ] in
  let use input =
    `Object
      [ "type", `String "server_tool_use"
      ; "id", `String tool.id
      ; "name", `String tool.name
      ; "input", input
      ]
  in
  match tool.raw, tool.output with
  | Some raw, _ when same_provider ->
    (match Json.parse tool.input, Json.parse raw with
     | Ok input, Ok result -> [ use input; result ]
     | _ -> as_text ())
  | None, None when same_provider ->
    (match Json.parse tool.input with
     | Ok input when continuing -> [ use input ]
     | Ok _ | Error _ -> [])
  | Some _, _ | None, _ -> as_text ()
;;

let assistant_blocks
      ~oauth
      ~replay_thinking
      ~computer
      ?(continuing = false)
      (a : Message.Assistant.t)
  =
  List.concat_map a.content ~f:(fun block ->
    match block with
    | Content.Server_tool tool ->
      server_tool_blocks ~same_provider:replay_thinking ~continuing tool
    | Text _ | Thinking _ | Tool_call _ ->
      Option.to_list (assistant_block ~oauth ~replay_thinking ~computer block))
;;

let image_block (image : Image.t) =
  `Object
    [ "type", `String "image"
    ; ( "source"
      , `Object
          [ "type", `String "base64"
          ; "media_type", `String image.mime_type
          ; "data", `String image.data
          ] )
    ]
;;

(* Text blocks may not be empty. *)
let user_blocks
      ({ text; images; origin = _; client_message_id = _ } : Message.User.t)
  =
  (if String.is_empty text && not (List.is_empty images)
   then []
   else [ text_block text ])
  @ List.map images ~f:image_block
;;

let tool_result_block
      ~(computer : Native_computer.t option)
      (r : Message.Tool_result.t)
  =
  let text = if String.is_empty r.text then "(no output)" else r.text in
  `Object
    ([ "type", `String "tool_result"
     ; "tool_use_id", `String r.tool_call_id
     ; ( "content"
       , match r.images with
         | [] -> `String text
         | images -> `Array (text_block text :: List.map images ~f:image_block)
       )
     ; ("is_error", if r.is_error then `True else `False)
     ]
     @
     match computer with
     | Some Anthropic_toolset when is_computer r.tool_name ->
       [ "toolset_name", `String Tool_computer.name ]
     | _ -> [])
;;

let same_provider ~provider ~account (a : Message.Assistant.t) =
  Model.written_by a.model provider && Account_ref.same a.account account
;;

(* Not on thinking or a [server_tool_use], which a continued turn (after a
   [pause_turn]) may end with. *)
let cacheable = function
  | `Object fields ->
    (match List.Assoc.find fields ~equal:String.equal "type" with
     | Some (`String ("text" | "image" | "tool_use" | "tool_result")) -> true
     | _ -> false)
  | _ -> false
;;

let add_cache_control = function
  | `Object fields -> `Object (fields @ [ cache_control ])
  | other -> other
;;

(* Consecutive same-role turns are merged. Two cache breakpoints: the end of
   the conversation, and the end of the request before this one (what comes
   before the last assistant reply), whose prefix the provider has cached.
   The provider only looks about 20 blocks back from a breakpoint for a
   cached prefix, so with the end alone a turn that adds more blocks (many
   parallel tool calls and their results) would miss the cache and process
   the whole context again. *)
let wire_messages
      ~oauth
      ~provider
      ~account
      ~computer
      (messages : Message.t list)
  =
  let last = List.length messages - 1 in
  let first_screenshot =
    List.findi messages ~f:(fun _ m ->
      match m with
      | Tool_result r -> is_computer r.tool_name && not (List.is_empty r.images)
      | User _ | Assistant _ -> false)
    |> Option.map ~f:fst
  in
  let previous_end =
    List.foldi messages ~init:(-1) ~f:(fun i acc m ->
      match m with
      | Assistant _ -> i - 1
      | User _ | Tool_result _ -> acc)
  in
  let blocks =
    List.concat_mapi messages ~f:(fun i m ->
      let role, blocks =
        match m with
        | User u -> "user", user_blocks u
        | Tool_result r -> "user", [ tool_result_block ~computer r ]
        | Assistant a ->
          ( "assistant"
          , assistant_blocks
              ~oauth
              ~computer
              ~replay_thinking:(same_provider ~provider ~account a)
              ~continuing:(i = last)
              a )
      in
      List.map blocks ~f:(fun block -> i, role, block))
  in
  let last_cacheable ~upto =
    List.foldi blocks ~init:None ~f:(fun pos acc (i, _, block) ->
      if i <= upto && cacheable block then Some pos else acc)
  in
  let breakpoints =
    List.filter_opt
      [ Option.bind first_screenshot ~f:(fun i -> last_cacheable ~upto:(i - 1))
      ; last_cacheable ~upto:previous_end
      ; last_cacheable ~upto:last
      ]
    |> List.dedup_and_sort ~compare:Int.compare
  in
  let merged =
    List.foldi blocks ~init:[] ~f:(fun pos acc (_, role, block) ->
      let block =
        if List.mem breakpoints pos ~equal:Int.equal
        then add_cache_control block
        else block
      in
      match acc with
      | (prev_role, prev_blocks) :: rest when String.equal prev_role role ->
        (role, block :: prev_blocks) :: rest
      | _ -> (role, [ block ]) :: acc)
  in
  List.rev_map merged ~f:(fun (role, blocks) ->
    `Object [ "role", `String role; "content", `Array (List.rev blocks) ])
;;

let web_search_max_uses = 5

let wire_tool ~oauth ~computer (t : Tool_spec.t) =
  match computer, t.native with
  | Some Native_computer.Anthropic_toolset, Some (Tool_spec.Native.Computer _)
    -> `Object [ "type", `String "computer_toolset_20260801" ]
  | ( Some (Anthropic_tool { version; beta = _; zoom })
    , Some (Computer { width; height }) ) ->
    `Object
      ([ "type", `String version
       ; "name", `String t.name
       ; "display_width_px", `Number (Int.to_string width)
       ; "display_height_px", `Number (Int.to_string height)
       ]
       @ if zoom then [ "enable_zoom", `True ] else [])
  | _ ->
    if Tool_web_search.is_spec t
    then
      `Object
        [ "type", `String "web_search_20250305"
        ; "name", `String Tool_web_search.name
        ; "max_uses", `Number (Int.to_string web_search_max_uses)
        ]
    else
      `Object
        [ "name", `String (if oauth then to_claude_code_name t.name else t.name)
        ; "description", `String t.description
        ; "input_schema", t.parameters
        ]
;;

let thinking_budget ~max_tokens (thinking : Thinking.t) =
  Option.map (Thinking.budget_tokens thinking) ~f:(fun b ->
    Int.max 1_024 (Int.min b (max_tokens - 1_024)))
;;

(* The thinking-related fields of the request. Budget models get
   [thinking.enabled] with a token budget (pi's older Claude path), and Claude
   Opus 4.5 the effort in [output_config] as well; adaptive
   models get [thinking.adaptive] and the effort in [output_config] (none for
   the provider's default), or [thinking.disabled] ([between_tools] on Claude
   Sonnet 5.5) when off. Adaptive thinking asks for the summarized text: newer
   models omit it by default, which leaves minutes of thought with nothing to
   show. [r.thinking] is already clamped to what the model takes. *)
let thinking_fields ~max_tokens (model : Model.t) (thinking : Thinking.t) =
  if not (Model.supports_thinking model)
  then []
  else (
    let adaptive ~off =
      match thinking with
      | Off ->
        if model.can_disable_thinking
        then [ "thinking", `Object [ "type", `String off ] ]
        else []
      | On level ->
        ( "thinking"
        , `Object
            [ "type", `String "adaptive"; "display", `String "summarized" ] )
        :: Option.value_map level ~default:[] ~f:(fun level ->
          [ ( "output_config"
            , `Object [ "effort", `String (Thinking.Level.to_string level) ] )
          ])
    in
    match model.thinking_style with
    | (Budget _ | Effort _) as style ->
      (match thinking_budget ~max_tokens thinking with
       | None -> []
       | Some budget_tokens ->
         [ ( "thinking"
           , `Object
               [ "type", `String "enabled"
               ; "budget_tokens", `Number (Int.to_string budget_tokens)
               ] )
         ]
         @
           (match style, thinking with
           | Budget { effort = true }, On (Some level) ->
             [ ( "output_config"
               , `Object [ "effort", `String (Thinking.Level.to_string level) ]
               )
             ]
           | _ -> []))
    | Adaptive -> adaptive ~off:"disabled"
    | Adaptive_between_tools -> adaptive ~off:"between_tools")
;;

(* Only budget models need the beta; adaptive thinking is interleaved
   already. *)
let thinking_on (model : Model.t) (thinking : Thinking.t) =
  match model.thinking_style with
  | Budget _ | Effort _ ->
    not (Thinking.equal (Model.clamp_thinking model thinking) Off)
  | Adaptive | Adaptive_between_tools -> false
;;

(* The model's built-in computer tool, when it has one and the request offers
   [computer] in that form. *)
let native_computer (r : Provider.Request.t) =
  match r.model.native_computer with
  | Some (Anthropic_toolset | Anthropic_tool _) as native
    when List.exists r.tools ~f:(fun t -> Option.is_some t.native) -> native
  | Some (Anthropic_toolset | Anthropic_tool _ | Openai) | None -> None
;;

let request_body ~oauth (r : Provider.Request.t) : Json.t =
  let r = Provider.Request.prepare r in
  let computer = native_computer r in
  let max_tokens = Option.value r.max_tokens ~default:r.model.max_output in
  (* One breakpoint at the end of the system prompt (tools come before
     it); the identity alone would gain nothing from another. *)
  let system =
    match oauth, r.system with
    | false, None -> []
    | false, Some s -> [ text_block ~cached:true s ]
    | true, None -> [ text_block ~cached:true claude_code_identity ]
    | true, Some s ->
      [ text_block claude_code_identity; text_block ~cached:true s ]
  in
  let thinking = thinking_fields ~max_tokens r.model r.thinking in
  `Object
    (List.concat
       [ [ "model", `String r.model.id
         ; "max_tokens", `Number (Int.to_string max_tokens)
         ; "stream", `True
         ]
       ; (if List.is_empty system then [] else [ "system", `Array system ])
       ; [ ( "messages"
           , `Array
               (wire_messages
                  ~oauth
                  ~provider:r.model.provider
                  ~account:r.account
                  ~computer
                  r.messages) )
         ]
       ; (if List.is_empty r.tools
          then []
          else
            [ "tools", `Array (List.map r.tools ~f:(wire_tool ~oauth ~computer))
            ])
       ; thinking
       ])
;;

let headers ?(betas = []) ~(auth : Auth.t) ~thinking_on () =
  let betas =
    (match auth with
     | Oauth _ -> oauth_betas
     | Api_key _ | Gateway _ -> [])
    @ (if thinking_on then [ interleaved_thinking_beta ] else [])
    @ betas
  in
  List.concat
    [ [ "anthropic-version", api_version ]
    ; (match auth with
       | Api_key key -> [ "x-api-key", key ]
       | Gateway None -> []
       | Gateway (Some key) ->
         [ "x-api-key", key; "Authorization", "Bearer " ^ key ]
       | Oauth token ->
         [ "Authorization", "Bearer " ^ token
         ; "user-agent", "claude-cli/" ^ claude_code_version
         ; "x-app", "cli"
         ])
    ; (if List.is_empty betas
       then []
       else [ "anthropic-beta", String.concat ~sep:"," betas ])
    ]
;;

module Stream_state = struct
  type t =
    { mutable block_types : (int * [ `Text | `Thinking | `Tool_use ]) list
    ; mutable tool_index : int
    ; mutable tool_indices : (int * int) list (* content index -> tool index *)
    ; mutable server_tools : (int * (string * string * Buffer.t)) list
      (* content index -> id, name, input so far *)
    ; mutable thinking_signatures : (int * Buffer.t) list
      (* content index -> signature chunks so far *)
    ; mutable stop_reason : string option
    ; mutable message_stop : bool
    ; mutable input : int
    ; mutable cache_read : int
    ; mutable output : int
    ; mutable computer_calls : (int * (int * string option * Buffer.t)) list
      (* content index -> tool index, toolset member, input so far *)
    ; mutable error : string option
    }

  let create () =
    { block_types = []
    ; tool_index = 0
    ; tool_indices = []
    ; server_tools = []
    ; thinking_signatures = []
    ; stop_reason = None
    ; message_stop = false
    ; input = 0
    ; cache_read = 0
    ; output = 0
    ; computer_calls = []
    ; error = None
    }
  ;;
end

let member = Sse_request.member_string
let int_member name json = Option.bind (Json.member name json) ~f:Json.int

let apply_usage (state : Stream_state.t) usage =
  let get name = Option.value (int_member name usage) ~default:0 in
  let input = get "input_tokens" in
  let cache_read = get "cache_read_input_tokens" in
  let cache_write = get "cache_creation_input_tokens" in
  if Json.member "input_tokens" usage |> Option.is_some
  then (
    state.input <- input + cache_read + cache_write;
    state.cache_read <- cache_read);
  Option.iter (int_member "output_tokens" usage) ~f:(fun n -> state.output <- n)
;;

(* The readable output of a [web_search_tool_result] block's [content]: the
   results, or the error code. *)
let search_result (content : Json.t option) =
  match content with
  | Some (`Array results) ->
    ( Tool_web_search.results_text
        (List.filter_map results ~f:(fun r ->
           Option.map (member "url" r) ~f:(fun url ->
             ( Option.value (member "title" r) ~default:""
             , url
             , member "page_age" r ))))
    , false )
  | Some json ->
    ( sprintf
        "search failed: %s"
        (Option.value (member "error_code" json) ~default:(Json.to_string json))
    , true )
  | None -> "search failed: no results in the reply", true
;;

(* A [tool_use] block of the model's built-in computer tool: [Some member]
   for a toolset member, [Some None] for the [computer] tool's. *)
let native_computer_call ~(computer : Native_computer.t option) block =
  match computer, member "toolset_name" block, member "name" block with
  | Some Anthropic_toolset, Some toolset, Some name
    when String.equal toolset Tool_computer.name -> Some (Some name)
  | Some (Anthropic_tool _), None, Some name when is_computer name -> Some None
  | _ -> None
;;

(* Returns the assistant events for one SSE event and records usage/stop
   reason in [state]. *)
let parse_event ~tools ~computer (state : Stream_state.t) (event : Sse.Event.t)
  : Assistant_event.t list
  =
  match Json.parse event.data with
  | Error e ->
    state.error
    <- Some (sprintf "bad JSON in stream: %s" (Error.to_string_hum e));
    []
  | Ok json ->
    let index () = Option.value (int_member "index" json) ~default:0 in
    (match Option.value (member "type" json) ~default:"" with
     | "message_start" ->
       Option.iter (Json.member "message" json) ~f:(fun m ->
         Option.iter (Json.member "usage" m) ~f:(apply_usage state));
       []
     | "content_block_start" ->
       let index = index () in
       (match Json.member "content_block" json with
        | None -> []
        | Some block ->
          (match Option.value (member "type" block) ~default:"" with
           | "text" ->
             state.block_types <- (index, `Text) :: state.block_types;
             []
           | "thinking" ->
             (* Shown as soon as it starts: with [display] omitted (the
                default of newer models) its text stays empty, and nothing
                else arrives until it ends. *)
             state.block_types <- (index, `Thinking) :: state.block_types;
             state.thinking_signatures
             <- (index, Buffer.create 64) :: state.thinking_signatures;
             [ Assistant_event.Thinking_delta "" ]
           | "redacted_thinking" ->
             let data = Option.value (member "data" block) ~default:"" in
             [ Assistant_event.Thinking_delta ""
             ; Thinking_signature (redacted_prefix ^ data)
             ]
           | "server_tool_use" ->
             let input = Buffer.create 64 in
             (match Json.member "input" block with
              | Some (`Object (_ :: _) as json) ->
                Buffer.add_string input (Json.to_string json)
              | _ -> ());
             state.server_tools
             <- ( index
                , ( Option.value (member "id" block) ~default:""
                  , Option.value (member "name" block) ~default:""
                  , input ) )
                :: state.server_tools;
             []
           | "web_search_tool_result" ->
             let output, is_error =
               search_result (Json.member "content" block)
             in
             [ Server_tool_result
                 { id = Option.value (member "tool_use_id" block) ~default:""
                 ; output
                 ; is_error
                 ; raw = Some (Json.to_string block)
                 }
             ]
           | "tool_use"
             when Option.is_some (native_computer_call ~computer block) ->
             let tool_index = state.tool_index in
             state.tool_index <- tool_index + 1;
             state.computer_calls
             <- ( index
                , ( tool_index
                  , Option.value_exn (native_computer_call ~computer block)
                  , Buffer.create 64 ) )
                :: state.computer_calls;
             [ Tool_call_start
                 { index = tool_index
                 ; id = Option.value (member "id" block) ~default:""
                 ; name = Tool_computer.name
                 }
             ]
           | "tool_use" ->
             let tool_index = state.tool_index in
             state.tool_index <- tool_index + 1;
             state.tool_indices <- (index, tool_index) :: state.tool_indices;
             state.block_types <- (index, `Tool_use) :: state.block_types;
             [ Tool_call_start
                 { index = tool_index
                 ; id = Option.value (member "id" block) ~default:""
                 ; name =
                     from_claude_code_name
                       ~tools
                       (Option.value (member "name" block) ~default:"")
                 }
             ]
           | _ -> []))
     | "content_block_delta" ->
       let index = index () in
       (match Json.member "delta" json with
        | None -> []
        | Some delta ->
          (match Option.value (member "type" delta) ~default:"" with
           | "text_delta" ->
             Option.value_map (member "text" delta) ~default:[] ~f:(fun s ->
               [ Assistant_event.Text_delta s ])
           | "thinking_delta" ->
             Option.value_map (member "thinking" delta) ~default:[] ~f:(fun s ->
               [ Assistant_event.Thinking_delta s ])
           | "signature_delta" ->
             Option.iter (member "signature" delta) ~f:(fun s ->
               match
                 List.Assoc.find
                   state.thinking_signatures
                   ~equal:Int.equal
                   index
               with
               | Some buf -> Buffer.add_string buf s
               | None ->
                 let buf = Buffer.create (String.length s) in
                 Buffer.add_string buf s;
                 state.thinking_signatures
                 <- (index, buf) :: state.thinking_signatures);
             []
           | "input_json_delta"
             when List.Assoc.mem state.computer_calls ~equal:Int.equal index ->
             let _, _, input =
               List.Assoc.find_exn state.computer_calls ~equal:Int.equal index
             in
             Option.iter
               (member "partial_json" delta)
               ~f:(Buffer.add_string input);
             []
           | "input_json_delta"
             when List.Assoc.mem state.server_tools ~equal:Int.equal index ->
             let _, _, input =
               List.Assoc.find_exn state.server_tools ~equal:Int.equal index
             in
             Option.iter
               (member "partial_json" delta)
               ~f:(Buffer.add_string input);
             []
           | "input_json_delta" ->
             (match
                ( List.Assoc.find state.tool_indices ~equal:Int.equal index
                , member "partial_json" delta )
              with
              | Some tool_index, Some arguments
                when not (String.is_empty arguments) ->
                [ Tool_call_delta { index = tool_index; arguments } ]
              | _ -> [])
           | _ -> []))
     | "content_block_stop"
       when List.Assoc.mem state.computer_calls ~equal:Int.equal (index ()) ->
       let tool_index, member, input =
         List.Assoc.find_exn state.computer_calls ~equal:Int.equal (index ())
       in
       let input =
         match Json.parse (Buffer.contents input) with
         | Ok json -> json
         | Error _ -> `Object []
       in
       let arguments =
         match member with
         | Some name -> Computer_native.of_anthropic ~toolset:true ~name input
         | None ->
           Computer_native.of_anthropic
             ~toolset:false
             ~name:Tool_computer.name
             input
       in
       [ Tool_call_delta { index = tool_index; arguments } ]
     | "content_block_stop"
       when List.Assoc.mem state.thinking_signatures ~equal:Int.equal (index ())
       ->
       let buf =
         List.Assoc.find_exn
           state.thinking_signatures
           ~equal:Int.equal
           (index ())
       in
       if Buffer.length buf = 0
       then []
       else [ Assistant_event.Thinking_signature (Buffer.contents buf) ]
     | "content_block_stop" ->
       (match
          List.Assoc.find state.server_tools ~equal:Int.equal (index ())
        with
        | None -> []
        | Some (id, name, input) ->
          [ Server_tool_use
              { id
              ; name
              ; input =
                  (if Buffer.length input = 0
                   then "{}"
                   else Buffer.contents input)
              }
          ])
     | "message_delta" ->
       Option.iter (Json.member "delta" json) ~f:(fun d ->
         Option.iter (member "stop_reason" d) ~f:(fun r ->
           state.stop_reason <- Some r));
       Option.iter (Json.member "usage" json) ~f:(apply_usage state);
       []
     | "message_stop" ->
       state.message_stop <- true;
       []
     | "error" ->
       (* Typed, so that a transient one (overloaded_error, api_error) is
          retried. *)
       let error = Json.member "error" json in
       let message =
         Option.bind error ~f:(member "message")
         |> Option.value ~default:event.data
       in
       state.error
       <- Some
            (match Option.bind error ~f:(member "type") with
             | Some type_ -> sprintf "%s: %s" type_ message
             | None -> message);
       []
     | _ -> [])
;;

let stop_reason_of_string ~message_stop = function
  | Some "tool_use" -> Stop_reason.Tool_use
  | Some "max_tokens" -> Length
  | Some ("end_turn" | "stop_sequence" | "pause_turn") -> End_turn
  | Some "refusal" -> Error "refusal"
  | Some other -> Error ("unexpected stop_reason: " ^ other)
  | None ->
    if message_stop
    then End_turn
    else Error "the stream ended before the response finished"
;;

(* How many times a turn the API paused ([pause_turn], e.g. during long
   server-side searches) is sent back to continue. *)
let max_continuations = 10

let stream
      ~env
      ~url
      ~extra_headers
      ~timeout
      ~(auth : Auth.t)
      (request : Provider.Request.t)
      ~cancel
      ~on_event
  =
  let oauth =
    match auth with
    | Oauth _ -> true
    | Api_key _ | Gateway _ -> false
  in
  let builder = Assistant_builder.create ~model:(Model.key request.model) in
  let thinking_on = thinking_on request.model request.thinking in
  let usage = ref Usage.zero in
  let tool_index = ref 0 in
  let original = request.messages in
  (* A paused turn is continued by sending what it has so far back as the
     last (assistant) message; its blocks go on in the same message. *)
  let rec go (request : Provider.Request.t) ~continuations =
    let state = Stream_state.create () in
    state.tool_index <- !tool_index;
    let outcome =
      Sse_request.run
        ~env
        ?timeout
        ~cancel
        ~url
        ~headers:
          (headers
             ~betas:
               (match native_computer request with
                | Some (Anthropic_tool { beta; _ }) -> [ beta ]
                | Some (Anthropic_toolset | Openai) | None -> [])
             ~auth
             ~thinking_on
             ()
           @ extra_headers)
        ~body:
          (Trace.span ~detailed:true "request_build" (fun () ->
             Json.to_string (request_body ~oauth request)))
        ~on_event:(fun event ->
          List.iter
            (parse_event
               ~tools:request.tools
               ~computer:(native_computer request)
               state
               event)
            ~f:(fun e ->
              Assistant_builder.apply builder e;
              on_event e))
        ()
    in
    tool_index := state.tool_index;
    usage
    := Usage.add
         !usage
         { input = state.input
         ; output = state.output
         ; cache_read = state.cache_read
         };
    let stop_reason : Stop_reason.t =
      match outcome with
      | Aborted -> Aborted
      | Failed e -> Error e
      | Completed ->
        (match state.error with
         | Some e -> Error e
         | None ->
           stop_reason_of_string
             ~message_stop:state.message_stop
             state.stop_reason)
    in
    match stop_reason, state.stop_reason with
    | End_turn, Some "pause_turn"
      when continuations < max_continuations
           && not (Cancellation.is_cancelled cancel) ->
      let paused =
        { (Assistant_builder.snapshot builder) with
          account =
            Option.bind request.account ~f:(fun account ->
              Option.some_if
                (not (Account_ref.equal account Account_ref.main))
                (Account_ref.to_string account))
        }
      in
      go
        { request with messages = original @ [ Assistant paused ] }
        ~continuations:(continuations + 1)
    | _ -> stop_reason
  in
  let stop_reason = go request ~continuations:0 in
  Assistant_builder.finish builder ~stop_reason ~usage:!usage
;;

let auth_of_token ~(method_ : Provider_auth.Method.t) token : Auth.t =
  match method_ with
  | Oauth -> Oauth token
  | Api_key -> if is_oauth_token token then Oauth token else Api_key token
;;

let create
      ~env
      ?(base_url = default_base_url)
      ?(path = "/v1/messages")
      ?(extra_headers = [])
      ?timeout
      ~auth
      ()
  =
  { Provider.name = "anthropic"
  ; stream = stream ~env ~url:(base_url ^ path) ~extra_headers ~timeout ~auth
  }
;;

module For_testing = struct
  let thinking_on = thinking_on
  let request_body = request_body
  let headers = headers
  let native_computer = native_computer

  let parse_events ?computer ~tools events =
    let state = Stream_state.create () in
    let events =
      List.concat_map events ~f:(fun data ->
        parse_event
          ~tools
          ~computer
          state
          { Sse.Event.event = None; data; id = None })
    in
    ( events
    , `Stop_reason state.stop_reason
    , `Usage
        { Usage.input = state.input
        ; output = state.output
        ; cache_read = state.cache_read
        }
    , `Error state.error )
  ;;
end
