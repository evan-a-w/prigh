open! Core
open! Import

module Config = struct
  type t =
    { discord_token : string
    ; address : Backend_address.t
    ; credentials : Web_connect.Credentials.t
    ; allow_users : String.Set.t option
    ; sessions_file : string
    }
  [@@deriving sexp_of]
end

type pending_approval =
  { call_id : string
  ; agent_id : string option
  }

type pending_question = { call_id : string }

type channel_ctx =
  { channel_id : string
  ; mutex : Eio.Mutex.t
  ; mutable rpc : Prigh_rpc.t option
  ; mutable session_id : string option
  ; mutable running : bool
  ; text_buf : Buffer.t
  ; mutable last_turn_text : string
  ; mutable pending_approval : pending_approval option
  ; mutable pending_question : pending_question option
  ; mutable typing_active : bool
  }

type t =
  { env : Env.t
  ; sw : Switch.t
  ; log : string -> unit
  ; config : Config.t
  ; store : Discord_store.t
  ; channels : channel_ctx String.Table.t
  ; channels_mutex : Eio.Mutex.t
  ; known_threads : String.Hash_set.t
  ; threads_mutex : Eio.Mutex.t
  }

let send t ~channel_id content =
  if not (String.is_empty (String.strip content))
  then (
    match
      Discord_api.send_message
        ~env:t.env
        ~token:t.config.discord_token
        ~channel_id
        ~content
    with
    | Ok () -> ()
    | Error err ->
      t.log
        (sprintf
           "Failed to send Discord message to %s: %s"
           channel_id
           (Error.to_string_hum err)))
;;

let is_known_thread t channel_id =
  Eio.Mutex.use_ro t.threads_mutex (fun () ->
    Hash_set.mem t.known_threads channel_id)
;;

let mark_known_thread t channel_id =
  Eio.Mutex.use_rw ~protect:true t.threads_mutex (fun () ->
    Hash_set.add t.known_threads channel_id)
;;

let get_or_create_channel t channel_id =
  Eio.Mutex.use_rw ~protect:true t.channels_mutex (fun () ->
    Hashtbl.find_or_add t.channels channel_id ~default:(fun () ->
      { channel_id
      ; mutex = Eio.Mutex.create ()
      ; rpc = None
      ; session_id = Discord_store.find t.store channel_id
      ; running = false
      ; text_buf = Buffer.create 1024
      ; last_turn_text = ""
      ; pending_approval = None
      ; pending_question = None
      ; typing_active = false
      }))
;;

let start_typing_loop t (ch : channel_ctx) =
  if not ch.typing_active
  then (
    ch.typing_active <- true;
    Fiber.fork ~sw:t.sw (fun () ->
      let clock = Eio.Stdenv.clock t.env in
      let rec loop () =
        let still_running = Eio.Mutex.use_ro ch.mutex (fun () -> ch.running) in
        if not still_running
        then
          Eio.Mutex.use_rw ~protect:true ch.mutex (fun () ->
            ch.typing_active <- false)
        else (
          (match
             Discord_api.trigger_typing
               ~env:t.env
               ~token:t.config.discord_token
               ~channel_id:ch.channel_id
           with
           | Ok () -> ()
           | Error _ -> ());
          Eio.Time.sleep clock 8.0;
          loop ())
      in
      loop ()))
;;

let handle_rpc_event t (ch : channel_ctx) (ev : Prigh_rpc.Event.t) =
  match ev with
  | Text_delta delta ->
    Eio.Mutex.use_rw ~protect:true ch.mutex (fun () ->
      Buffer.add_string ch.text_buf delta)
  | Tool_start _ -> ()
  | Turn_end { text; stop_reason = _ } ->
    Eio.Mutex.use_rw ~protect:true ch.mutex (fun () ->
      if not (String.is_empty (String.strip text))
      then ch.last_turn_text <- text)
  | Agent_end { texts } ->
    let reply =
      Eio.Mutex.use_rw ~protect:true ch.mutex (fun () ->
        ch.running <- false;
        ch.pending_approval <- None;
        ch.pending_question <- None;
        let streamed = String.strip (Buffer.contents ch.text_buf) in
        Buffer.clear ch.text_buf;
        let fallback_turn = String.strip ch.last_turn_text in
        ch.last_turn_text <- "";
        if not (String.is_empty streamed)
        then streamed
        else if not (String.is_empty fallback_turn)
        then fallback_turn
        else String.concat ~sep:"\n\n" texts |> String.strip)
    in
    if not (String.is_empty reply)
    then Fiber.fork ~sw:t.sw (fun () -> send t ~channel_id:ch.channel_id reply)
  | Approval_request { call_id; agent_id; name; summary } ->
    Eio.Mutex.use_rw ~protect:true ch.mutex (fun () ->
      ch.pending_approval <- Some { call_id; agent_id });
    let msg =
      sprintf "Approval needed for `%s`: %s\nReply `yes` or `no`." name summary
    in
    Fiber.fork ~sw:t.sw (fun () -> send t ~channel_id:ch.channel_id msg)
  | Question { call_id; questions } ->
    Eio.Mutex.use_rw ~protect:true ch.mutex (fun () ->
      ch.pending_question <- Some { call_id });
    let body =
      match questions with
      | [] -> "The agent has a question. Reply to answer."
      | qs ->
        "Question from prigh:\n"
        ^ String.concat ~sep:"\n" (List.map qs ~f:(fun q -> "- " ^ q))
    in
    Fiber.fork ~sw:t.sw (fun () -> send t ~channel_id:ch.channel_id body)
  | State state ->
    Eio.Mutex.use_rw ~protect:true ch.mutex (fun () ->
      if not (String.is_empty state.session_id)
      then ch.session_id <- Some state.session_id;
      ch.running <- state.running)
  | Error msg ->
    Fiber.fork ~sw:t.sw (fun () ->
      send t ~channel_id:ch.channel_id (sprintf "Error: %s" msg))
  | Disconnected _ ->
    Eio.Mutex.use_rw ~protect:true ch.mutex (fun () ->
      ch.rpc <- None;
      ch.running <- false;
      ch.pending_approval <- None;
      ch.pending_question <- None)
;;

let ensure_rpc_locked t (ch : channel_ctx) =
  match ch.rpc with
  | Some rpc when not (Prigh_rpc.is_closed rpc) -> Ok rpc
  | _ ->
    let%bind.Or_error rpc =
      Prigh_rpc.connect
        ~env:t.env
        ~sw:t.sw
        ~address:t.config.address
        ~credentials:t.config.credentials
        ~on_event:(handle_rpc_event t ch)
    in
    ch.rpc <- Some rpc;
    (match ch.session_id with
     | Some sid ->
       (match Prigh_rpc.switch_session rpc ~path:sid with
        | Ok state ->
          ch.session_id <- Some state.session_id;
          Discord_store.set
            t.store
            ~channel_id:ch.channel_id
            ~session_id:state.session_id;
          Ok rpc
        | Error _ ->
          (* Saved session no longer exists; start a fresh one. *)
          let%map.Or_error state = Prigh_rpc.new_session rpc () in
          ch.session_id <- Some state.session_id;
          Discord_store.set
            t.store
            ~channel_id:ch.channel_id
            ~session_id:state.session_id;
          rpc)
     | None ->
       let%map.Or_error state = Prigh_rpc.new_session rpc () in
       ch.session_id <- Some state.session_id;
       Discord_store.set
         t.store
         ~channel_id:ch.channel_id
         ~session_id:state.session_id;
       rpc)
;;

let engine_args_of_input raw =
  match String.lowercase (String.strip raw) with
  | "native" | "harness" -> Some "harness", None
  | "composer" -> Some "composer", None
  | other -> Some "composer", Some other
;;

let format_status (state : Prigh_rpc.State.t) =
  let host_str =
    match state.active_host_name with
    | Some name -> sprintf "%s (`%s`)" name state.active_host
    | None -> sprintf "`%s`" state.active_host
  in
  String.concat
    ~sep:"\n"
    [ sprintf "**Session**: `%s`" state.session_id
    ; sprintf "**Engine**: `%s`" (Prigh_rpc.State.engine_display state)
    ; sprintf "**Model**: `%s` (%s)" state.model_key state.model_name
    ; sprintf "**Thinking**: `%s`" state.thinking
    ; sprintf "**Host**: %s" host_str
    ; sprintf "**Running**: %b" state.running
    ]
;;

let handle_command t (ch : channel_ctx) (cmd : Discord_format.Command.t) =
  match cmd with
  | Help -> send t ~channel_id:ch.channel_id Discord_format.help_text
  | _ ->
    let reply =
      Eio.Mutex.use_rw ~protect:true ch.mutex (fun () ->
        match ensure_rpc_locked t ch with
        | Error err ->
          sprintf "Error connecting to prigh: %s" (Error.to_string_hum err)
        | Ok rpc ->
          (match cmd with
           | Help -> Discord_format.help_text
           | New engine_opt ->
             let engine, adapter =
               match engine_opt with
               | None -> None, None
               | Some e -> engine_args_of_input e
             in
             (match Prigh_rpc.new_session rpc ?engine ?adapter () with
              | Error err ->
                sprintf
                  "Failed to start new session: %s"
                  (Error.to_string_hum err)
              | Ok state ->
                ch.session_id <- Some state.session_id;
                ch.running <- false;
                Buffer.clear ch.text_buf;
                ch.last_turn_text <- "";
                ch.pending_approval <- None;
                ch.pending_question <- None;
                Discord_store.set
                  t.store
                  ~channel_id:ch.channel_id
                  ~session_id:state.session_id;
                sprintf
                  "Started new session `%s` (`%s`, model `%s`)."
                  state.session_id
                  (Prigh_rpc.State.engine_display state)
                  state.model_key)
           | Model None ->
             let cur =
               match Prigh_rpc.get_state rpc with
               | Ok s ->
                 sprintf "**Current model**: `%s` (%s)" s.model_key s.model_name
               | Error _ -> "**Current model**: unknown"
             in
             (match Prigh_rpc.list_models rpc with
              | Error err ->
                sprintf
                  "%s\nFailed to list models: %s"
                  cur
                  (Error.to_string_hum err)
              | Ok models ->
                let lines =
                  List.map models ~f:(fun (m : Prigh_rpc.Model_info.t) ->
                    let origin =
                      Discord_format.format_model_origin ~provider:m.provider
                    in
                    sprintf "- `%s` (%s) %s" m.key m.name origin)
                in
                cur
                ^ "\n**Available models**:\n"
                ^ String.concat ~sep:"\n" lines)
           | Model (Some query) ->
             let q = String.lowercase (String.strip query) in
             let resolved =
               match Prigh_rpc.list_models rpc with
               | Ok models ->
                 List.find models ~f:(fun (m : Prigh_rpc.Model_info.t) ->
                   String.equal (String.lowercase m.key) q
                   || String.equal (String.lowercase m.id) q)
                 |> (function
                  | Some (m : Prigh_rpc.Model_info.t) -> m.key
                  | None ->
                    List.find models ~f:(fun (m : Prigh_rpc.Model_info.t) ->
                      String.is_substring (String.lowercase m.key) ~substring:q
                      || String.is_substring
                           (String.lowercase m.name)
                           ~substring:q)
                    |> Option.value_map
                         ~default:query
                         ~f:(fun (m : Prigh_rpc.Model_info.t) -> m.key))
               | Error _ -> query
             in
             (match Prigh_rpc.set_model rpc ~model:resolved with
              | Ok () -> sprintf "Switched model to `%s`." resolved
              | Error err ->
                sprintf "Failed to switch model: %s" (Error.to_string_hum err))
           | Engine None ->
             (match Prigh_rpc.get_state rpc with
              | Ok s ->
                sprintf
                  "Current engine: `%s`.\n\
                   Use `/engine native` or `/engine <adapter>` to switch."
                  (Prigh_rpc.State.engine_display s)
              | Error err ->
                sprintf "Failed to get state: %s" (Error.to_string_hum err))
           | Engine (Some name) ->
             let adapter =
               match String.lowercase (String.strip name) with
               | "native" | "harness" -> "harness"
               | other -> other
             in
             (match Prigh_rpc.set_adapter rpc ~adapter with
              | Ok state ->
                sprintf
                  "Switched engine to `%s` (model `%s`)."
                  (Prigh_rpc.State.engine_display state)
                  state.model_key
              | Error err ->
                sprintf "Failed to switch engine: %s" (Error.to_string_hum err))
           | Thinking None ->
             (match Prigh_rpc.get_state rpc with
              | Ok s ->
                sprintf
                  "Current thinking level: `%s`.\n\
                   Use `/thinking off|low|medium|high|xhigh`."
                  s.thinking
              | Error err ->
                sprintf "Failed to get state: %s" (Error.to_string_hum err))
           | Thinking (Some level) ->
             (match Prigh_rpc.set_thinking rpc ~thinking:level with
              | Ok () -> sprintf "Set thinking level to `%s`." level
              | Error err ->
                sprintf "Failed to set thinking: %s" (Error.to_string_hum err))
           | Host None ->
             (match Prigh_rpc.get_state rpc with
              | Ok s ->
                let hosts =
                  List.map s.hosts ~f:(fun (id, name) ->
                    let marker =
                      if String.equal id s.active_host then " (active)" else ""
                    in
                    sprintf "- **%s** (`%s`)%s" name id marker)
                in
                "**Tool hosts**:\n" ^ String.concat ~sep:"\n" hosts
              | Error err ->
                sprintf "Failed to get hosts: %s" (Error.to_string_hum err))
           | Host (Some target) ->
             let host_id =
               match Prigh_rpc.get_state rpc with
               | Ok s ->
                 let q = String.lowercase (String.strip target) in
                 List.find s.hosts ~f:(fun (id, name) ->
                   String.equal (String.lowercase id) q
                   || String.equal (String.lowercase name) q)
                 |> Option.value_map ~default:target ~f:fst
               | Error _ -> target
             in
             (match Prigh_rpc.set_host rpc ~host:host_id with
              | Ok () -> sprintf "Switched active tool host to `%s`." host_id
              | Error err ->
                sprintf "Failed to switch host: %s" (Error.to_string_hum err))
           | Abort ->
             (match Prigh_rpc.abort rpc with
              | Ok () ->
                ch.running <- false;
                "Aborted current turn."
              | Error err ->
                sprintf "Failed to abort: %s" (Error.to_string_hum err))
           | Status ->
             (match Prigh_rpc.get_state rpc with
              | Ok s -> format_status s
              | Error err ->
                sprintf "Failed to get status: %s" (Error.to_string_hum err))))
    in
    send t ~channel_id:ch.channel_id reply
;;

let handle_bound_input t ~channel_id text =
  let text = String.strip text in
  if String.is_empty text
  then ()
  else (
    let ch = get_or_create_channel t channel_id in
    match Discord_format.parse_command text with
    | Some cmd -> handle_command t ch cmd
    | None ->
      let err_or_note =
        Eio.Mutex.use_rw ~protect:true ch.mutex (fun () ->
          match
            ch.pending_approval, Discord_format.parse_approval_reply text
          with
          | Some { call_id; agent_id }, Some allow ->
            ch.pending_approval <- None;
            (match ensure_rpc_locked t ch with
             | Error err -> Some (sprintf "Error: %s" (Error.to_string_hum err))
             | Ok rpc ->
               (match Prigh_rpc.approve rpc ~call_id ?agent_id ~allow () with
                | Ok () -> Some (if allow then "Approved." else "Denied.")
                | Error err ->
                  Some
                    (sprintf
                       "Failed to send approval: %s"
                       (Error.to_string_hum err))))
          | _ ->
            (match ch.pending_question with
             | Some { call_id } ->
               ch.pending_question <- None;
               (match ensure_rpc_locked t ch with
                | Error err ->
                  Some (sprintf "Error: %s" (Error.to_string_hum err))
                | Ok rpc ->
                  (match
                     Prigh_rpc.answer_question
                       rpc
                       ~call_id
                       ~answers:[ [ text ] ]
                   with
                   | Ok () -> None
                   | Error err ->
                     Some
                       (sprintf
                          "Failed to answer question: %s"
                          (Error.to_string_hum err))))
             | None ->
               (match ensure_rpc_locked t ch with
                | Error err ->
                  Some
                    (sprintf
                       "Error connecting to prigh: %s"
                       (Error.to_string_hum err))
                | Ok rpc ->
                  if ch.running
                  then (
                    match Prigh_rpc.steer rpc ~text with
                    | Ok () -> None
                    | Error err ->
                      Some
                        (sprintf
                           "Failed to steer: %s"
                           (Error.to_string_hum err)))
                  else (
                    Buffer.clear ch.text_buf;
                    ch.last_turn_text <- "";
                    ch.running <- true;
                    start_typing_loop t ch;
                    match Prigh_rpc.prompt rpc ~text with
                    | Ok () -> None
                    | Error err ->
                      ch.running <- false;
                      Some (sprintf "Error: %s" (Error.to_string_hum err))))))
      in
      Option.iter err_or_note ~f:(send t ~channel_id))
;;

let is_allowed t user_id =
  match t.config.allow_users with
  | None -> true
  | Some set -> Set.mem set user_id
;;

let handle_message t ~bot_user_id (msg : Discord_gateway.Message_create.t) =
  if msg.author_is_bot || String.equal msg.author_id bot_user_id
  then ()
  else if not (is_allowed t msg.author_id)
  then ()
  else (
    match msg.guild_id with
    | None ->
      (* Direct message: always works without mention. *)
      handle_bound_input t ~channel_id:msg.channel_id msg.content
    | Some _ ->
      (match Discord_store.find t.store msg.channel_id with
       | Some _ ->
         (* Already bound thread/channel: no mention needed, strip if present. *)
         let text =
           Option.value
             (Discord_format.strip_mention ~bot_id:bot_user_id msg.content)
             ~default:msg.content
         in
         handle_bound_input t ~channel_id:msg.channel_id text
       | None ->
         (* Unbound guild channel or thread: require @mention. *)
         (match
            Discord_format.strip_mention ~bot_id:bot_user_id msg.content
          with
          | None -> ()
          | Some prompt_text ->
            let target_channel =
              if is_known_thread t msg.channel_id
              then msg.channel_id
              else (
                let thread_name =
                  Discord_format.thread_name_of_prompt prompt_text
                in
                match
                  Discord_api.create_thread_from_message
                    ~env:t.env
                    ~token:t.config.discord_token
                    ~channel_id:msg.channel_id
                    ~message_id:msg.id
                    ~name:thread_name
                    ()
                with
                | Ok thread_id ->
                  mark_known_thread t thread_id;
                  thread_id
                | Error err ->
                  (* If the message was already in an unbound thread, Discord
                     rejects creating a thread on it; bind the channel directly. *)
                  t.log
                    (sprintf
                       "Could not create thread on channel %s (%s); binding \
                        channel directly"
                       msg.channel_id
                       (Error.to_string_hum err));
                  msg.channel_id)
            in
            let prompt_text =
              if String.is_empty prompt_text then "/help" else prompt_text
            in
            handle_bound_input t ~channel_id:target_channel prompt_text)))
;;

let run ~env ~sw ~log (config : Config.t) =
  let store = Discord_store.load ~path:config.sessions_file in
  let t =
    { env
    ; sw
    ; log
    ; config
    ; store
    ; channels = String.Table.create ()
    ; channels_mutex = Eio.Mutex.create ()
    ; known_threads = String.Hash_set.create ()
    ; threads_mutex = Eio.Mutex.create ()
    }
  in
  Discord_gateway.run
    ~env
    ~sw
    ~token:config.discord_token
    ~log
    ~on_ready:(fun ready ->
      log
        (sprintf
           "Discord bot ready (bot_user_id=%s, session_id=%s)"
           ready.bot_user_id
           ready.session_id))
    ~on_thread:(mark_known_thread t)
    ~on_message:(handle_message t)
    ()
;;
