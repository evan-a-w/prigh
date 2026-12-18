open! Core
open! Import

module Config = struct
  type t =
    { model : Model.t
    ; thinking : Thinking.t
    ; system : string option
    ; tools : Tool.t list
    ; max_turns : int option
    ; max_tokens : int option
    ; retries : int
    ; cache_key : string option
    ; compaction : Compaction_settings.t
    }

  let default_retries = 5

  let compaction_prompt t =
    { Compaction.Prompt.system = t.system
    ; tools = Tools.specs t.tools
    ; thinking = t.thinking
    ; cache_key = t.cache_key
    }
  ;;
end

let is_retryable_error message =
  List.exists
    [ "HTTP 408"
    ; "HTTP 429"
    ; "HTTP 500"
    ; "HTTP 502"
    ; "HTTP 503"
    ; "HTTP 504"
    ; "HTTP 529"
    ; "overloaded_error"
    ; "api_error"
    ; "rate_limit_error"
    ; "connection failed"
    ; "connection lost"
    ; "timed out"
    ]
    ~f:(fun prefix -> String.is_prefix message ~prefix)
  && not (Usage_limit.unavailable message)
;;

let cancelled_result (call : Content.Tool_call.t) =
  { Message.Tool_result.tool_call_id = call.id
  ; tool_name = call.name
  ; text = "[cancelled]"
  ; is_error = true
  ; images = []
  }
;;

let rec tool_summary ~name (args : Json.t) =
  match args with
  | `Object fields ->
    let find name = List.Assoc.find fields ~equal:String.equal name in
    (match find "command", find "path", find "input" with
     | _ when String.equal name Tool_on_host.name ->
       (match Tool_on_host.inner args with
        | Some (host, tool, args) ->
          String.strip
            (sprintf "on %s: %s %s" host tool (tool_summary ~name:tool args))
        | None ->
          (match find "host" with
           | Some (`String host) -> "on " ^ host
           | _ -> "hosts"))
     | _ when String.equal name "worktree" ->
       let text key =
         match find key with
         | Some (`String s) -> [ s ]
         | _ -> []
       in
       String.concat ~sep:" " (text "action" @ text "branch" @ text "path")
     | _
       when List.mem
              [ "pull_request"; "issue"; "repo" ]
              name
              ~equal:String.equal ->
       let text key =
         match find key with
         | Some (`String s) -> [ s ]
         | _ -> []
       in
       let number =
         match Option.bind (find "number") ~f:Json.int with
         | Some n -> [ sprintf "#%d" n ]
         | None ->
           (match Option.bind (find "run") ~f:Json.int with
            | Some n -> [ sprintf "run %d" n ]
            | None ->
              (match Option.bind (find "job") ~f:Json.int with
               | Some n -> [ sprintf "job %d" n ]
               | None -> []))
       in
       String.concat
         ~sep:" "
         (text "action" @ text "state" @ number @ text "title")
     | _
       when String.equal name Tool_memory.name
            || String.equal name Tool_custom_instructions.name ->
       let text key =
         match find key with
         | Some (`String s) ->
           [ String.concat ~sep:" " (String.split_lines (String.strip s)) ]
         | _ -> []
       in
       String.concat
         ~sep:" "
         (text "action"
          @ (match text "title", text "text" with
             | [ title ], [ body ] -> [ title ^ ":"; body ]
             | title, body -> title @ body)
          @ text "query"
          @ text "id")
     | Some (`String s), _, _ -> s
     | _, Some (`String s), _ -> s
     | _, _, Some (`String patch) when String.equal name "apply_patch" ->
       String.concat ~sep:", " (Apply_patch.paths patch)
     | _, _, Some (`String input) when String.equal name "job_input" ->
       (match find "id" with
        | Some (`String id) -> sprintf "%s: %S" id input
        | _ -> sprintf "%S" input)
     | _ -> "")
  | _ -> ""
;;

let tool_attrs (call : Content.Tool_call.t) : (string * Trace.Value.t) list =
  let summary =
    match Content.Tool_call.parse_arguments call with
    | Ok args -> tool_summary ~name:call.name args
    | Error _ -> ""
  in
  [ "tool", Trace.Value.String call.name; "call_id", String call.id ]
  @ (if String.is_empty summary then [] else [ "summary", Trace.short summary ])
  @ [ "where", String "local" ]
;;

let execute_tool
      ~env
      ~(config : Config.t)
      ~cwd
      ~cancel
      ~emit
      ~depth
      ~(agent_id : string option)
      ~halt
      ?approve
      ?ask_user
      ?ui
      ?chat
      ?host
      ?execute
      ?background
      ?transcript
      ~conversation
      (call : Content.Tool_call.t)
  =
  let result : Tool.Result.t =
    match
      List.find config.tools ~f:(fun t -> String.equal (Tool.name t) call.name)
    with
    | None -> Tool.Result.error (sprintf "unknown tool %S" call.name)
    | Some tool ->
      (match Content.Tool_call.parse_arguments call with
       | Error e ->
         Tool.Result.error ("invalid arguments: " ^ Error.to_string_hum e)
       | Ok args ->
         let context =
           Tool.Context.create
             ~cancel
             ?execute
             ?approve
             ?ask_user
             ?ui
             ?chat
             ?host
             ~on_output:(fun chunk ->
               emit (Agent_event.Tool_output { call_id = call.id; chunk }))
             ~emit
             ~depth
             ?agent_id
             ~call_id:call.id
             ?cache_key:config.cache_key
             ~halt
             ~tools:config.tools
             ~conversation
             ?background
             ?transcript
             ~env
             ~cwd
             ()
         in
         (match context.approve context tool args with
          | Some refusal -> Tool_refusal.to_result refusal
          | None -> Tool.execute_via context tool args))
  in
  { Message.Tool_result.tool_call_id = call.id
  ; tool_name = call.name
  ; text = result.text
  ; is_error = result.is_error
  ; images = result.images
  }
;;

(* Seconds before attempt [attempt + 1]: 1, 2, 4, 8, 16, at most 30. *)
let backoff ~attempt = Float.min 30. (2. ** Float.of_int (attempt - 1))
let overflow_attempts = 2

(* A repeated overflow keeps less of the conversation's end. *)
let overflow_keep ~attempt =
  if attempt <= 1
  then Compaction.default_keep_recent_tokens
  else Compaction.default_keep_recent_tokens / 4
;;

let unrecoverable_overflow message ~reason =
  Stop_reason.Error
    (sprintf
       "%s (%s; a message too big to compact may be what does not fit: /rewind \
        to before it, /new, or /model a model with a larger context window)"
       message
       reason)
;;

(* Anthropic's computer toolset asks for exactly this. *)
let computer_halted =
  "Not executed: an earlier computer action in this turn failed."
;;

let image_attempts = 2

(* An image the provider refused as too large that cannot be made smaller. *)
let unfit_image message ~(model : Model.t) ~reason =
  Stop_reason.Error
    (sprintf
       "%s (an image is too large for %s and prigh could not downsize it: %s; \
        or remove the image: /rewind to before it)"
       message
       model.name
       reason)
;;

let refused_image message ~(model : Model.t) ~limit =
  Stop_reason.Error
    (sprintf
       "%s (%s still refused the images downsized to %s: /downsize-images \
        makes them smaller and tries again)"
       message
       model.name
       (Image.Limit.describe limit))
;;

(* The run's context, appended to message by message: kept newest first,
   the list in order made again only when asked for after an append. *)
module Context = struct
  type t =
    { mutable rev : Message.t list
    ; mutable length : int
    ; mutable in_order : Message.t list option
    }

  let create messages =
    { rev = List.rev messages
    ; length = List.length messages
    ; in_order = Some messages
    }
  ;;

  let set t messages =
    t.rev <- List.rev messages;
    t.length <- List.length messages;
    t.in_order <- Some messages
  ;;

  let append t m =
    t.rev <- m :: t.rev;
    t.length <- t.length + 1;
    t.in_order <- None
  ;;

  let length t = t.length

  let to_list t =
    match t.in_order with
    | Some messages -> messages
    | None ->
      let messages = List.rev t.rev in
      t.in_order <- Some messages;
      messages
  ;;

  (* Those after the first [n], newest first. *)
  let rev_after t n = List.take t.rev (t.length - n)
end

let streams = ref 0

let next_stream () =
  incr streams;
  !streams
;;

let run
      ~env
      ~(provider : Provider.t)
      ~(config : Config.t)
      ~cwd
      ?(cancel = Cancellation.never)
      ?image_tools
      ?(depth = 0)
      ?agent_id
      ?(steer = fun () -> [])
      ?(wake = fun () -> [])
      ?(emit = ignore)
      ?approve
      ?ask_user
      ?ui
      ?chat
      ?host
      ?execute
      ?background
      ?transcript
      ?sleep
      ?compact
      ?complete_external
      ?mask
      ?(halt = fun () -> None)
      ?(on_context = ignore)
      ~context
      ~prompts
      ()
  =
  let messages = Context.create (context @ prompts) in
  let added = ref (List.rev prompts) in
  let append m =
    Context.append messages m;
    added := m :: !added;
    emit (Agent_event.Message_start m);
    emit (Message_end m)
  in
  emit Agent_start;
  List.iter prompts ~f:(fun m ->
    emit (Message_start m);
    emit (Message_end m));
  let sleep =
    match sleep with
    | Some f -> f
    | None -> Eio.Time.sleep (Eio.Stdenv.clock env)
  in
  let compact =
    match compact with
    | Some f -> f
    | None ->
      fun ~summariser ~keep_recent_tokens ~overflowed ~cancel messages ->
        Compaction.compact_messages
          ~summariser
          ~overflowed
          ~keep_recent_tokens
          ~cancel
          ~cwd
          messages
  in
  (* Tokens of the latest response's request and reply, while they still
     describe the context (until it is compacted). *)
  let last_tokens = ref None in
  let compact_context ~keep_recent_tokens ~overflowed =
    let%bind.Or_error summariser =
      Compaction_settings.summariser
        config.compaction
        config.model
        ~provider
        ~prompt:(Config.compaction_prompt config)
        ~complete_external
        ~cwd
    in
    Or_error.map
      (compact
         ~summariser
         ~keep_recent_tokens
         ~overflowed
         ~cancel
         (Context.to_list messages))
      ~f:(fun (context, (outcome : Compaction.Outcome.t)) ->
        Context.set messages context;
        last_tokens := None;
        emit
          (Compacted
             { summary = outcome.summary
             ; usage = outcome.usage
             ; cost_usd = outcome.cost_usd
             }))
  in
  let mask =
    match mask with
    | Some f -> f
    | None ->
      fun ~through messages -> Ok (Observation_mask.apply ~through messages)
  in
  (* Masks old tool outputs when [Compaction_settings.worth_masking] says so,
     returning the tokens it saved. *)
  let mask_context ~input_tokens ~overflowed =
    if not config.compaction.mask_observations
    then None
    else (
      let context = Context.to_list messages in
      match Observation_mask.plan context with
      | Some plan
        when Compaction_settings.worth_masking
               config.compaction
               config.model
               ~input_tokens
               ~overflowed
               plan ->
        (match
           Trace.span
             "mask"
             ~attrs:
               [ "tokens_before", Int input_tokens
               ; "tokens_saved", Int plan.tokens_saved
               ; "masked", Int plan.masked
               ]
             (fun () -> mask ~through:plan.through context)
         with
         | Error _ -> None
         | Ok context ->
           Context.set messages context;
           last_tokens
           := Option.map !last_tokens ~f:(fun (tokens, since) ->
                tokens - plan.tokens_saved, since);
           emit
             (Masked { masked = plan.masked; tokens_saved = plan.tokens_saved });
           Some plan.tokens_saved)
      | Some _ | None -> None)
  in
  let compaction_failed = ref false in
  let compact_if_large () =
    match !last_tokens with
    | Some (tokens, since) ->
      let tokens =
        tokens + Message.estimate_tokens (Context.rev_after messages since)
      in
      let should_compact tokens =
        Compaction_settings.should_compact
          config.compaction
          config.model
          ~input_tokens:tokens
      in
      let tokens =
        match mask_context ~input_tokens:tokens ~overflowed:false with
        | Some saved -> tokens - saved
        | None -> tokens
      in
      if (not !compaction_failed) && should_compact tokens
      then (
        match
          compact_context
            ~keep_recent_tokens:Compaction.default_keep_recent_tokens
            ~overflowed:false
        with
        | Ok () -> ()
        | Error _ -> compaction_failed := true)
    | None -> ()
  in
  let turns = ref 0 in
  let continue_ = ref true in
  while !continue_ do
    match halt () with
    | Some _ -> continue_ := false
    | None ->
      if !turns > 0 then compact_if_large ();
      incr turns;
      emit Turn_start;
      let turn_span = Trace.start "turn" ~attrs:[ "turn", Int !turns ] in
      Trace.within turn_span
      @@ fun () ->
      (* Images over the model's limit are sent downscaled. *)
      let fit_images () =
        let messages =
          Computer_screenshots.prune
            ~drop_stale_thinking:(Model.binds_thinking_to_prefix config.model)
            ~min:config.compaction.computer_screenshots
            ~max:config.compaction.computer_screenshots_max
            (Context.to_list messages)
        in
        let limit =
          Image_limit.for_request
            config.model
            ~images:(Image_fit.count messages)
        in
        if not config.model.supports_images
        then messages, limit, { Image_fit.Outcome.downscaled = 0; unfit = [] }
        else (
          let sent, outcome =
            Image_fit.messages
              ~env
              ~cancel
              ?search_path:image_tools
              limit
              messages
          in
          sent, limit, outcome)
      in
      let stream () =
        let sent, limit, _ = fit_images () in
        let request =
          { Provider.Request.model = config.model
          ; system = config.system
          ; messages = sent
          ; tools = Tools.specs config.tools
          ; thinking = config.thinking
          ; max_tokens = config.max_tokens
          ; cache_key = config.cache_key
          ; account = None
          }
        in
        let builder = Assistant_builder.create ~model:config.model.id in
        let stream = next_stream () in
        let seq = ref 0 in
        let partial () = Assistant_builder.snapshot builder in
        emit (Message_start (Assistant (partial ())));
        let assistant =
          Model_trace.stream provider request ~cancel ~on_event:(fun delta ->
            let block = Assistant_builder.apply_block builder delta in
            incr seq;
            emit (Message_update { delta; block; stream; seq = !seq; partial }))
        in
        assistant, sent, limit
      in
      (* An overflowing request is masked, if there is anything to mask, or
         else compacted, and sent again, compacting up to
         [overflow_attempts] times; the failed reply is dropped. *)
      let rec attempt ?(images = 0) n ~overflows =
        let assistant, sent, current = stream () in
        match assistant.stop_reason with
        (* An image refused as too large: what the provider said its limit
           is (or a stricter one) is learned for the model, and the request
           sent again with the images downscaled to it. *)
        | Error message
          when Image_limit.matches message
               && config.model.supports_images
               && Image_fit.count sent > 0
               && not (Cancellation.is_cancelled cancel) ->
          (* Don't silently tighten once more before the manual retry. *)
          if images >= image_attempts
          then
            { assistant with
              stop_reason =
                refused_image message ~model:config.model ~limit:current
            }
          else (
            Option.iter (Image_limit.of_error message ~current) ~f:(fun limit ->
              Image_limit.learn config.model limit);
            let _, limit, outcome = fit_images () in
            match outcome.unfit with
            | reason :: _ ->
              { assistant with
                stop_reason = unfit_image message ~model:config.model ~reason
              }
            | [] ->
              emit
                (Retry
                   { attempt = images + 2
                   ; max_attempts = image_attempts + 1
                   ; error =
                       sprintf
                         "%s; downsizing the images to %s"
                         message
                         (Image.Limit.describe limit)
                   ; delay = 0.
                   });
              attempt ~images:(images + 1) n ~overflows)
        | Error message
          when Context_overflow.matches message
               && not (Cancellation.is_cancelled cancel) ->
          if Option.is_some (mask_context ~input_tokens:0 ~overflowed:true)
          then attempt ~images n ~overflows
          else if overflows >= overflow_attempts
          then
            { assistant with
              stop_reason =
                unrecoverable_overflow
                  message
                  ~reason:
                    (sprintf
                       "still too long after compacting %d times"
                       overflows)
            }
          else (
            match
              compact_context
                ~keep_recent_tokens:(overflow_keep ~attempt:(overflows + 1))
                ~overflowed:true
            with
            | Ok () -> attempt ~images n ~overflows:(overflows + 1)
            | Error e ->
              { assistant with
                stop_reason =
                  unrecoverable_overflow
                    message
                    ~reason:
                      ("compacting to make it fit failed: "
                       ^ Error.to_string_hum e)
              })
        | Error message
          when n <= config.retries
               && is_retryable_error message
               && not (Cancellation.is_cancelled cancel) ->
          let delay = backoff ~attempt:n in
          emit
            (Retry
               { attempt = n + 1
               ; max_attempts = config.retries + 1
               ; error = message
               ; delay
               });
          (match
             Trace.span
               "retry_wait"
               ~attrs:[ "attempt", Int (n + 1); "delay", Float delay ]
               (fun () ->
                  Cancellation.protect cancel ~f:(fun () -> sleep delay))
           with
           | Some () -> attempt ~images (n + 1) ~overflows
           | None -> { assistant with stop_reason = Aborted })
        | _ -> assistant
      in
      let assistant = attempt 1 ~overflows:0 in
      let calls = Message.Assistant.tool_calls assistant in
      (* A late approval for one call could authorise another even if
         executed sequentially. Reject the batch before asking. *)
      let assistant =
        match assistant.stop_reason with
        | Error _ | Aborted -> assistant
        | End_turn | Tool_use | Length ->
          if
            List.contains_dup
              (List.map calls ~f:(fun c -> c.id))
              ~compare:String.compare
          then
            { assistant with
              stop_reason =
                Error "duplicate tool call ids; no tools ran, try again"
            }
          else assistant
      in
      Context.append messages (Assistant assistant);
      added := Assistant assistant :: !added;
      emit (Message_end (Assistant assistant));
      (match assistant.stop_reason with
       | Error _ | Aborted -> ()
       | End_turn | Tool_use | Length ->
         last_tokens
         := Some
              ( assistant.usage.input + assistant.usage.output
              , Context.length messages ));
      let conversation =
        { Conversation.model = config.model
        ; thinking = config.thinking
        ; system = config.system
        ; messages = Context.to_list messages
        }
      in
      let execute call =
        if Cancellation.is_cancelled cancel
        then cancelled_result call
        else (
          emit (Tool_start call);
          let span = Trace.start "tool" ~attrs:(tool_attrs call) in
          let result =
            Trace.within span (fun () ->
              execute_tool
                ~env
                ~config
                ~cwd
                ~cancel
                ~emit
                ~depth
                ~agent_id
                ~halt
                ?approve
                ?ask_user
                ?ui
                ?chat
                ?host
                ?execute
                ?background
                ?transcript
                ~conversation
                call)
          in
          Trace.finish
            span
            ~status:
              (if Cancellation.is_cancelled cancel
               then Cancelled
               else if result.is_error
               then Error
               else Ok)
            ~attrs:
              [ "result_bytes", Int (String.length result.text)
              ; "is_error", Bool result.is_error
              ];
          emit (Tool_end { call; result });
          result)
      in
      let parallel =
        List.length calls > 1
        && List.for_all calls ~f:(fun call ->
          match
            List.find config.tools ~f:(fun t ->
              String.equal (Tool.name t) call.name)
          with
          | Some tool -> tool.spec.parallel_safe
          | None -> false)
      in
      let tool_results =
        match assistant.stop_reason with
        | Aborted | Error _ ->
          (* Keep the context valid: every tool call needs a result. *)
          List.map calls ~f:(fun call ->
            let result = cancelled_result call in
            append (Tool_result result);
            result)
        | End_turn | Tool_use | Length ->
          if parallel
          then (
            let results = Fiber.List.map execute calls in
            List.map results ~f:(fun result ->
              append (Tool_result result);
              result))
          else (
            (* A batch of computer actions stops at the first that fails:
               the later ones assumed it worked. *)
            let computer_failed = ref false in
            List.map calls ~f:(fun call ->
              let is_computer = String.equal call.name Tool_computer.name in
              let result =
                if is_computer && !computer_failed
                then
                  { Message.Tool_result.tool_call_id = call.id
                  ; tool_name = call.name
                  ; text = computer_halted
                  ; is_error = true
                  ; images = []
                  }
                else execute call
              in
              if is_computer && result.is_error then computer_failed := true;
              append (Tool_result result);
              result))
      in
      emit (Turn_end { assistant; tool_results });
      Trace.finish
        turn_span
        ~status:
          (match assistant.stop_reason with
           | _ when Cancellation.is_cancelled cancel -> Cancelled
           | Aborted -> Cancelled
           | Error _ -> Error
           | End_turn | Tool_use | Length -> Ok)
        ~attrs:[ "tool_calls", Int (List.length calls) ];
      let over_limit =
        match config.max_turns with
        | Some n -> !turns >= n
        | None -> false
      in
      if
        over_limit
        || Cancellation.is_cancelled cancel
        || Option.is_some (halt ())
      then continue_ := false
      else (
        match assistant.stop_reason, calls with
        | (Aborted | Error _ | Length), _ -> continue_ := false
        | (End_turn | Tool_use), [] ->
          (match wake () with
           | [] -> continue_ := false
           | messages -> List.iter messages ~f:append)
        | (End_turn | Tool_use), _ :: _ -> List.iter (steer ()) ~f:append)
  done;
  let added = List.rev !added in
  on_context (Context.to_list messages);
  emit (Agent_end added);
  added
;;
