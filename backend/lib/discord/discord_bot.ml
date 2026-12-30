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

let sort_by_last_used_desc channels =
  List.sort channels ~compare:(fun (id1, t1) (id2, t2) ->
    match Float.compare t2 t1 with
    | 0 -> String.compare id1 id2
    | c -> c)
;;

let compute_lru_positions ~channels ~touched_channel_id ~now =
  let sorted_before = sort_by_last_used_desc channels in
  let already_at_top =
    match sorted_before with
    | (top_id, _) :: _ when String.equal top_id touched_channel_id -> true
    | [] -> true
    | _ -> false
  in
  if already_at_top
  then None
  else (
    let updated =
      (touched_channel_id, now)
      :: List.filter channels ~f:(fun (id, _) ->
        not (String.equal id touched_channel_id))
    in
    if List.length updated <= 1
    then None
    else (
      let sorted_after = sort_by_last_used_desc updated in
      Some (List.mapi sorted_after ~f:(fun i (id, _) -> id, i))))
;;

module Init_server = struct
  let expiry_seconds = 120.0

  type stage =
    | Awaiting_layer1 of
        { guild_id : string
        ; guild_name : string
        ; expires_at : float
        }
    | Awaiting_layer2 of
        { guild_id : string
        ; guild_name : string
        ; expires_at : float
        }

  type t = { pending : stage String.Table.t }

  type start_result =
    | Rejected of string
    | Need_layer1 of string
  [@@deriving sexp_of, equal]

  type reply_result =
    | Not_pending
    | Expired of string
    | Cancelled of string
    | Rejected of string
    | Need_layer2 of string
    | Confirmed of
        { guild_id : string
        ; guild_name : string
        }
  [@@deriving sexp_of, equal]

  let create () = { pending = String.Table.create () }
  let key ~guild_id ~user_id = guild_id ^ ":" ^ user_id

  let is_default_channel (c : Discord_api.Channel.t) =
    let name = String.lowercase c.name in
    match c.kind with
    | 0 | 2 -> String.equal name "general"
    | 4 ->
      String.equal name "text channels" || String.equal name "voice channels"
    | _ -> false
  ;;

  let describe_channels (channels : Discord_api.Channel.t list) =
    match channels with
    | [] -> "(none)"
    | cs ->
      List.take cs 15
      |> List.map ~f:(fun (c : Discord_api.Channel.t) ->
        let prefix =
          match c.kind with
          | 0 -> "#"
          | 2 -> "voice:"
          | 4 -> "category:"
          | _ -> ""
        in
        sprintf "`%s%s`" prefix c.name)
      |> String.concat ~sep:", "
  ;;

  let start
        t
        ~(guild : Discord_api.Guild.t)
        ~channels
        ~user_id
        ~already_initialized
        ~force
        ~now
    : start_result
    =
    if not (String.equal user_id guild.owner_id)
    then Rejected "Only the server owner can run `/init-server`."
    else if already_initialized
    then
      Rejected
        (sprintf
           "Server **%s** (`%s`) is already initialized as a prigh server."
           guild.name
           guild.id)
    else (
      let text_or_voice =
        List.filter channels ~f:(fun (c : Discord_api.Channel.t) ->
          c.kind = 0 || c.kind = 2)
      in
      let non_default =
        List.filter channels ~f:(fun c -> not (is_default_channel c))
      in
      if
        ((not (List.is_empty non_default)) || List.length text_or_voice > 2)
        && not force
      then
        Rejected
          (sprintf
             "Server **%s** (`%s`) does not look empty.\n\
              Existing channels found: %s\n\
              To avoid modifying an existing server by mistake, `/init-server` \
              refuses to proceed by default.\n\
              If you are sure, re-run `/init-server --force` (existing \
              channels will be kept untouched and never deleted)."
             guild.name
             guild.id
             (describe_channels channels))
      else (
        Hashtbl.set
          t.pending
          ~key:(key ~guild_id:guild.id ~user_id)
          ~data:
            (Awaiting_layer1
               { guild_id = guild.id
               ; guild_name = guild.name
               ; expires_at = now +. expiry_seconds
               });
        Need_layer1
          (sprintf
             "**Initialize prigh server — Confirmation 1/2**\n\
              - **Server**: %s (`%s`)\n\
              - **Existing channels**: %s\n\
              - **Actions**: ensure a `#general` discussion channel exists, \
              and enable per-user private session categories & LRU-ordered \
              private text channels. Existing channels will **not** be \
              deleted.\n\n\
              Reply within 2 minutes with:\n\
              `confirm init %s`\n\
              (or `cancel` to abort)"
             guild.name
             guild.id
             (describe_channels channels)
             guild.name)))
  ;;

  let handle_reply t ~guild_id ~user_id ~content ~now : reply_result =
    let k = key ~guild_id ~user_id in
    match Hashtbl.find t.pending k with
    | None -> Not_pending
    | Some stage ->
      let expires_at =
        match stage with
        | Awaiting_layer1 { expires_at; _ } | Awaiting_layer2 { expires_at; _ }
          -> expires_at
      in
      if Float.( > ) now expires_at
      then (
        Hashtbl.remove t.pending k;
        Expired
          "Server initialization confirmation expired. Run `/init-server` to \
           start again.")
      else (
        let trimmed = String.strip content in
        if String.equal (String.lowercase trimmed) "cancel"
        then (
          Hashtbl.remove t.pending k;
          Cancelled "Server initialization cancelled.")
        else (
          match stage with
          | Awaiting_layer1 { guild_id; guild_name; _ } ->
            let expected = sprintf "confirm init %s" guild_name in
            if String.equal trimmed expected
            then (
              Hashtbl.set
                t.pending
                ~key:k
                ~data:
                  (Awaiting_layer2
                     { guild_id
                     ; guild_name
                     ; expires_at = now +. expiry_seconds
                     });
              Need_layer2
                (sprintf
                   "**Final confirmation (2/2)**: this will configure **%s** \
                    (`%s`) as a prigh server (ensuring `#general` and enabling \
                    per-user private session categories & LRU-ordered private \
                    text channels; existing channels will not be deleted).\n\n\
                    Reply within 2 minutes with:\n\
                    `yes initialize %s`\n\
                    (or `cancel` to abort)"
                   guild_name
                   guild_id
                   guild_id))
            else
              Rejected
                (sprintf
                   "Confirmation did not match. Reply with `%s` to continue, \
                    or `cancel` to abort."
                   expected)
          | Awaiting_layer2 { guild_id; guild_name; _ } ->
            let expected = sprintf "yes initialize %s" guild_id in
            if String.equal trimmed expected
            then (
              Hashtbl.remove t.pending k;
              Confirmed { guild_id; guild_name })
            else
              Rejected
                (sprintf
                   "Final confirmation did not match. Reply with `%s` to \
                    initialize, or `cancel` to abort."
                   expected)))
  ;;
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
  ; init_server : Init_server.t
  ; init_mutex : Eio.Mutex.t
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

let remove_channel_ctx t channel_id =
  let ch_opt =
    Eio.Mutex.use_rw ~protect:true t.channels_mutex (fun () ->
      Hashtbl.find_and_remove t.channels channel_id)
  in
  Option.iter ch_opt ~f:(fun ch ->
    Eio.Mutex.use_rw ~protect:true ch.mutex (fun () ->
      ch.running <- false;
      Option.iter ch.rpc ~f:Prigh_rpc.close;
      ch.rpc <- None))
;;

let with_ephemeral_rpc t ~f =
  (* Shutdown alone leaves the descriptor owned by the switch. Don't keep
     one socket per session listing until the bot exits. *)
  Eio.Switch.run
  @@ fun sw ->
  match
    Prigh_rpc.connect
      ~env:t.env
      ~sw
      ~address:t.config.address
      ~credentials:t.config.credentials
      ~on_event:(fun _ -> ())
  with
  | Error err -> Error err
  | Ok rpc ->
    Exn.protect ~finally:(fun () -> Prigh_rpc.close rpc) ~f:(fun () -> f rpc)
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
    if not (String.is_empty reply) then send t ~channel_id:ch.channel_id reply
  | Approval_request { call_id; agent_id; name; summary } ->
    Eio.Mutex.use_rw ~protect:true ch.mutex (fun () ->
      ch.pending_approval <- Some { call_id; agent_id });
    let msg =
      sprintf "Approval needed for `%s`: %s\nReply `yes` or `no`." name summary
    in
    send t ~channel_id:ch.channel_id msg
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
    send t ~channel_id:ch.channel_id body
  | State state ->
    Eio.Mutex.use_rw ~protect:true ch.mutex (fun () ->
      if not (String.is_empty state.session_id)
      then ch.session_id <- Some state.session_id;
      ch.running <- state.running)
  | Error msg -> send t ~channel_id:ch.channel_id (sprintf "Error: %s" msg)
  | Disconnected _ ->
    Eio.Mutex.use_rw ~protect:true ch.mutex (fun () ->
      if
        not (Option.exists ch.rpc ~f:(fun rpc -> not (Prigh_rpc.is_closed rpc)))
      then (
        ch.rpc <- None;
        ch.running <- false;
        ch.pending_approval <- None;
        ch.pending_question <- None))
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
     | Some sid when not (String.is_empty sid) ->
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
     | _ ->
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
  | "api" | "native" | "harness" -> Some "harness", None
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

let private_channel_overwrites ~guild_id ~user_id ~bot_user_id =
  [ { Discord_api.Permission_overwrite.id = guild_id
    ; kind = 0
    ; allow = "0"
    ; deny = "1024"
    }
  ; { Discord_api.Permission_overwrite.id = user_id
    ; kind = 1
    ; allow = "101376"
    ; deny = "0"
    }
  ; { Discord_api.Permission_overwrite.id = bot_user_id
    ; kind = 1
    ; allow = "101392"
    ; deny = "0"
    }
  ]
;;

let reorder_lru_async t ~guild_id ~positions =
  Fiber.fork ~sw:t.sw (fun () ->
    match
      Discord_api.modify_channel_positions
        ~env:t.env
        ~token:t.config.discord_token
        ~guild_id
        ~positions
    with
    | Ok () -> ()
    | Error err ->
      t.log
        (sprintf
           "Failed to reorder channels in guild %s: %s"
           guild_id
           (Error.to_string_hum err)))
;;

let touch_and_reorder_lru t ~guild_id ~user_id ~channel_id =
  let now = Core_unix.gettimeofday () in
  let existing =
    Discord_store.channels_for_user_in_guild t.store ~guild_id ~user_id
    |> List.map ~f:(fun (id, (m : Discord_store.Channel_meta.t)) ->
      id, m.last_used)
  in
  let lru_update =
    compute_lru_positions ~channels:existing ~touched_channel_id:channel_id ~now
  in
  Discord_store.touch_channel t.store ~channel_id ~now;
  Option.iter lru_update ~f:(fun positions ->
    reorder_lru_async t ~guild_id ~positions)
;;

let create_user_category t ~guild_id ~user_id ~username ~bot_user_id =
  let name = Discord_format.category_name_of_user ~username ~user_id in
  let overwrites = private_channel_overwrites ~guild_id ~user_id ~bot_user_id in
  let%map.Or_error cat =
    Discord_api.create_guild_channel
      ~env:t.env
      ~token:t.config.discord_token
      ~guild_id
      ~name
      ~kind:4
      ~permission_overwrites:overwrites
      ()
  in
  Discord_store.set_user_category t.store ~guild_id ~user_id ~category_id:cat.id;
  cat.id
;;

let create_private_channel t ~guild_id ~user_id ~username ~bot_user_id ~slug =
  let overwrites = private_channel_overwrites ~guild_id ~user_id ~bot_user_id in
  let create_in cat_id =
    Discord_api.create_guild_channel
      ~env:t.env
      ~token:t.config.discord_token
      ~guild_id
      ~name:slug
      ~kind:0
      ~parent_id:cat_id
      ~permission_overwrites:overwrites
      ()
  in
  match Discord_store.find_user_category t.store ~guild_id ~user_id with
  | Some cat_id ->
    (match create_in cat_id with
     | Ok ch -> Ok ch
     | Error _ ->
       (* Category may have been manually deleted; recreate and retry once. *)
       let%bind.Or_error new_cat_id =
         create_user_category t ~guild_id ~user_id ~username ~bot_user_id
       in
       create_in new_cat_id)
  | None ->
    let%bind.Or_error cat_id =
      create_user_category t ~guild_id ~user_id ~username ~bot_user_id
    in
    create_in cat_id
;;

let handle_archive t ~reply ~channel_id ~guild_id =
  match guild_id with
  | None ->
    reply
      "`/archive` can only be used in a server session channel (DMs cannot be \
       deleted). Use `/new` or `/session` to switch sessions."
  | Some _ ->
    remove_channel_ctx t channel_id;
    Discord_store.remove t.store channel_id;
    (match
       Discord_api.delete_channel
         ~env:t.env
         ~token:t.config.discord_token
         ~channel_id
     with
     | Ok () -> ()
     | Error err ->
       reply
         (sprintf
            "Unbound session, but failed to delete channel: %s"
            (Error.to_string_hum err)))
;;

let handle_command
      t
      ~reply
      ~guild_id
      (ch : channel_ctx)
      (cmd : Discord_format.Command.t)
  =
  match cmd with
  | Help -> reply Discord_format.help_text
  | Archive -> handle_archive t ~reply ~channel_id:ch.channel_id ~guild_id
  | Init_server _ ->
    reply "`/init-server` must be run in an unbound server channel."
  | _ ->
    let response =
      Eio.Mutex.use_rw ~protect:true ch.mutex (fun () ->
        match ensure_rpc_locked t ch with
        | Error err ->
          sprintf "Error connecting to prigh: %s" (Error.to_string_hum err)
        | Ok rpc ->
          (match cmd with
           | Help | Archive | Init_server _ -> ""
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
           | Sessions ->
             (match Prigh_rpc.list_sessions rpc with
              | Error err ->
                sprintf "Failed to list sessions: %s" (Error.to_string_hum err)
              | Ok sessions ->
                Discord_format.format_sessions_list
                  ~current_session_id:ch.session_id
                  sessions)
           | Session None ->
             "Usage: `/session <index|id>` (run `/sessions` to see recent \
              sessions)."
           | Session (Some query) ->
             (match Prigh_rpc.list_sessions rpc with
              | Error err ->
                sprintf "Failed to list sessions: %s" (Error.to_string_hum err)
              | Ok sessions ->
                (match Discord_format.resolve_session_query ~sessions query with
                 | Error err -> Error.to_string_hum err
                 | Ok target ->
                   (match Prigh_rpc.switch_session rpc ~path:target.path with
                    | Error err ->
                      sprintf
                        "Failed to switch session: %s"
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
                        "Switched to session `%s` (%s)."
                        state.session_id
                        (Prigh_rpc.Session_info.display_title target))))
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
                   Use `/engine api` or `/engine <adapter>` to switch."
                  (Prigh_rpc.State.engine_display s)
              | Error err ->
                sprintf "Failed to get state: %s" (Error.to_string_hum err))
           | Engine (Some name) ->
             let adapter =
               match String.lowercase (String.strip name) with
               | "api" | "native" | "harness" -> "harness"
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
    reply response
;;

let handle_bound_input t ?reply ?(commands = true) ~guild_id ~channel_id text =
  let text = String.strip text in
  if String.is_empty text
  then ()
  else (
    let ch = get_or_create_channel t channel_id in
    let reply = Option.value reply ~default:(send t ~channel_id) in
    match if commands then Discord_format.parse_command text else None with
    | Some cmd -> handle_command t ~reply ~guild_id ch cmd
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
      Option.iter err_or_note ~f:reply)
;;

let open_new_private_session
      t
      ~guild_id
      ~reply
      ~bot_user_id
      ~user_id
      ~username
      ~prompt
  =
  let fallback = sprintf "session-%04x" (Random.int 0x10000) in
  let slug =
    match prompt with
    | Some p when not (String.is_empty (String.strip p)) ->
      Discord_format.channel_slug_of_prompt ~fallback p
    | _ -> fallback
  in
  match
    create_private_channel t ~guild_id ~user_id ~username ~bot_user_id ~slug
  with
  | Error err ->
    reply
      (sprintf
         "Failed to create private session channel (does the bot have **Manage \
          Channels** permission?): %s"
         (Error.to_string_hum err))
  | Ok new_ch ->
    let now = Core_unix.gettimeofday () in
    let existing =
      Discord_store.channels_for_user_in_guild t.store ~guild_id ~user_id
      |> List.map ~f:(fun (id, (m : Discord_store.Channel_meta.t)) ->
        id, m.last_used)
    in
    let lru_update =
      compute_lru_positions
        ~channels:existing
        ~touched_channel_id:new_ch.id
        ~now
    in
    Discord_store.set_channel
      t.store
      ~channel_id:new_ch.id
      { session_id = ""
      ; owner_user_id = Some user_id
      ; guild_id = Some guild_id
      ; last_used = now
      };
    Option.iter lru_update ~f:(fun positions ->
      reorder_lru_async t ~guild_id ~positions);
    reply (sprintf "Created <#%s>." new_ch.id);
    (match prompt with
     | Some p when not (String.is_empty (String.strip p)) ->
       handle_bound_input
         t
         ~commands:false
         ~guild_id:(Some guild_id)
         ~channel_id:new_ch.id
         p
     | _ ->
       let ch_ctx = get_or_create_channel t new_ch.id in
       let note =
         Eio.Mutex.use_rw ~protect:true ch_ctx.mutex (fun () ->
           match ensure_rpc_locked t ch_ctx with
           | Ok _ ->
             sprintf
               "Started new private session `%s`."
               (Option.value ch_ctx.session_id ~default:"unknown")
           | Error err ->
             sprintf "Error connecting to prigh: %s" (Error.to_string_hum err))
       in
       send t ~channel_id:new_ch.id note)
;;

let open_existing_private_session
      t
      ~guild_id
      ~reply
      ~bot_user_id
      ~user_id
      ~username
      ~query
  =
  match with_ephemeral_rpc t ~f:Prigh_rpc.list_sessions with
  | Error err ->
    reply (sprintf "Failed to list sessions: %s" (Error.to_string_hum err))
  | Ok sessions ->
    (match Discord_format.resolve_session_query ~sessions query with
     | Error err -> reply (Error.to_string_hum err)
     | Ok target ->
       (match
          Discord_store.find_channel_for_session
            t.store
            ~guild_id
            ~user_id
            ~session_id:target.id
        with
        | Some existing_ch_id ->
          touch_and_reorder_lru t ~guild_id ~user_id ~channel_id:existing_ch_id;
          reply
            (sprintf
               "Session `%s` is already open in <#%s>."
               (String.prefix target.id 8)
               existing_ch_id)
        | None ->
          let fallback = sprintf "session-%s" (String.prefix target.id 8) in
          let title = Prigh_rpc.Session_info.display_title target in
          let slug = Discord_format.channel_slug_of_prompt ~fallback title in
          (match
             create_private_channel
               t
               ~guild_id
               ~user_id
               ~username
               ~bot_user_id
               ~slug
           with
           | Error err ->
             reply
               (sprintf
                  "Failed to create private session channel: %s"
                  (Error.to_string_hum err))
           | Ok new_ch ->
             let now = Core_unix.gettimeofday () in
             let existing =
               Discord_store.channels_for_user_in_guild
                 t.store
                 ~guild_id
                 ~user_id
               |> List.map ~f:(fun (id, (m : Discord_store.Channel_meta.t)) ->
                 id, m.last_used)
             in
             let lru_update =
               compute_lru_positions
                 ~channels:existing
                 ~touched_channel_id:new_ch.id
                 ~now
             in
             Discord_store.set_channel
               t.store
               ~channel_id:new_ch.id
               { session_id = target.id
               ; owner_user_id = Some user_id
               ; guild_id = Some guild_id
               ; last_used = now
               };
             Option.iter lru_update ~f:(fun positions ->
               reorder_lru_async t ~guild_id ~positions);
             reply
               (sprintf
                  "Opened session `%s` in <#%s>."
                  (String.prefix target.id 8)
                  new_ch.id);
             send
               t
               ~channel_id:new_ch.id
               (sprintf "Reopened session `%s` (%s)." target.id title))))
;;

let start_init_server t ~reply ~guild_id ~user_id ~force =
  match
    Discord_api.get_guild ~env:t.env ~token:t.config.discord_token ~guild_id
  with
  | Error err ->
    reply (sprintf "Failed to fetch server info: %s" (Error.to_string_hum err))
  | Ok guild ->
    (match
       Discord_api.get_guild_channels
         ~env:t.env
         ~token:t.config.discord_token
         ~guild_id
     with
     | Error err ->
       reply
         (sprintf
            "Failed to fetch server channels: %s"
            (Error.to_string_hum err))
     | Ok channels ->
       let already_initialized =
         Option.is_some (Discord_store.find_guild t.store guild_id)
       in
       let res =
         Eio.Mutex.use_rw ~protect:true t.init_mutex (fun () ->
           Init_server.start
             t.init_server
             ~guild
             ~channels
             ~user_id
             ~already_initialized
             ~force
             ~now:(Core_unix.gettimeofday ()))
       in
       (match res with
        | Rejected msg | Need_layer1 msg -> reply msg))
;;

let complete_init_server t ~guild_id ~guild_name ~channel_id =
  match
    Discord_api.get_guild_channels
      ~env:t.env
      ~token:t.config.discord_token
      ~guild_id
  with
  | Error err ->
    send
      t
      ~channel_id
      (sprintf
         "Failed to inspect channels during initialization: %s"
         (Error.to_string_hum err))
  | Ok channels ->
    let general_res =
      match
        List.find channels ~f:(fun (c : Discord_api.Channel.t) ->
          c.kind = 0 && String.equal (String.lowercase c.name) "general")
      with
      | Some existing -> Ok existing.id
      | None ->
        Discord_api.create_guild_channel
          ~env:t.env
          ~token:t.config.discord_token
          ~guild_id
          ~name:"general"
          ~kind:0
          ()
        |> Or_error.map ~f:(fun (c : Discord_api.Channel.t) -> c.id)
    in
    (match general_res with
     | Error err ->
       send
         t
         ~channel_id
         (sprintf
            "Failed to ensure `#general` channel (does the bot have **Manage \
             Channels** permission?): %s"
            (Error.to_string_hum err))
     | Ok general_channel_id ->
       Discord_store.set_guild
         t.store
         { guild_id; general_channel_id; user_categories = [] };
       send
         t
         ~channel_id
         (sprintf
            "Initialized **%s** as a prigh server!\n\
             - Discussion channel: <#%s>\n\
             - Run `/new [prompt]` (or `@mention` me) in <#%s> to open a \
             private session channel in your personal category (auto-ordered \
             by most recently used).\n\
             - Run `/sessions` and `/session <index|id>` to reopen saved \
             sessions.\n\
             - Run `/archive` inside a private session channel to close and \
             delete it while keeping the prigh session saved."
            guild_name
            general_channel_id
            general_channel_id))
;;

let is_allowed t user_id =
  match t.config.allow_users with
  | None -> true
  | Some set -> Set.mem set user_id
;;

let dispatch_message
      t
      ?interaction_reply
      ~bot_user_id
      (msg : Discord_gateway.Message_create.t)
  =
  let reply =
    Option.value interaction_reply ~default:(send t ~channel_id:msg.channel_id)
  in
  let is_interaction = Option.is_some interaction_reply in
  if msg.author_is_bot || String.equal msg.author_id bot_user_id
  then ()
  else if not (is_allowed t msg.author_id)
  then (
    if is_interaction then reply "You aren’t allowed to use this prigh bot.")
  else (
    match msg.guild_id with
    | None ->
      (* Direct message: always works without mention. *)
      (match Discord_format.parse_command msg.content with
       | Some (Init_server _) ->
         reply
           "`/init-server` can only be run inside a Discord server channel, \
            not in DMs."
       | _ ->
         handle_bound_input
           t
           ~reply
           ~guild_id:None
           ~channel_id:msg.channel_id
           msg.content)
    | Some guild_id ->
      let stripped_opt =
        Discord_format.strip_mention ~bot_id:bot_user_id msg.content
      in
      let effective_text = Option.value stripped_opt ~default:msg.content in
      let command = Discord_format.parse_command effective_text in
      (match command with
       | Some (Init_server { force }) ->
         if
           is_interaction
           && Option.is_some (Discord_store.find_channel t.store msg.channel_id)
         then
           reply
             "Run `/init-server` in a server channel that isn’t bound to a \
              prigh session."
         else start_init_server t ~reply ~guild_id ~user_id:msg.author_id ~force
       | Some Help when is_interaction -> reply Discord_format.help_text
       | _ ->
         let init_reply =
           if is_interaction
           then Init_server.Not_pending
           else
             Eio.Mutex.use_rw ~protect:true t.init_mutex (fun () ->
               Init_server.handle_reply
                 t.init_server
                 ~guild_id
                 ~user_id:msg.author_id
                 ~content:effective_text
                 ~now:(Core_unix.gettimeofday ()))
         in
         (match init_reply with
          | Expired m | Cancelled m | Rejected m | Need_layer2 m ->
            send t ~channel_id:msg.channel_id m
          | Confirmed { guild_id; guild_name } ->
            complete_init_server
              t
              ~guild_id
              ~guild_name
              ~channel_id:msg.channel_id
          | Not_pending ->
            (match Discord_store.find_channel t.store msg.channel_id with
             | Some meta ->
               (* Bound thread or private session channel. *)
               (match meta.owner_user_id, command with
                | Some owner, _ when not (String.equal owner msg.author_id) ->
                  reply
                    "Only the owner of this private session channel can \
                     interact with it."
                | None, Some Archive when is_interaction ->
                  reply
                    "`/archive` is only available in a private session channel."
                | _ ->
                  (match meta.guild_id, meta.owner_user_id with
                   | Some gid, Some uid
                     when Option.is_some (Discord_store.find_guild t.store gid)
                     ->
                     touch_and_reorder_lru
                       t
                       ~guild_id:gid
                       ~user_id:uid
                       ~channel_id:msg.channel_id
                   | _ -> ());
                  handle_bound_input
                    t
                    ~reply
                    ~guild_id:(Some guild_id)
                    ~channel_id:msg.channel_id
                    effective_text)
             | None ->
               (* Unbound guild channel: initialized server vs legacy thread mode. *)
               (match Discord_store.find_guild t.store guild_id with
                | Some _ ->
                  (* Initialized prigh server: support /new, /sessions, /session, /help, or @mention. *)
                  (match command with
                   | Some (New prompt) ->
                     open_new_private_session
                       t
                       ~guild_id
                       ~reply
                       ~bot_user_id
                       ~user_id:msg.author_id
                       ~username:msg.author_username
                       ~prompt
                   | Some Sessions ->
                     (match with_ephemeral_rpc t ~f:Prigh_rpc.list_sessions with
                      | Error err ->
                        reply
                          (sprintf
                             "Failed to list sessions: %s"
                             (Error.to_string_hum err))
                      | Ok sessions ->
                        reply
                          (Discord_format.format_sessions_list
                             ~current_session_id:None
                             sessions))
                   | Some (Session None) ->
                     reply
                       "Usage: `/session <index|id>` (run `/sessions` to see \
                        recent sessions)."
                   | Some (Session (Some query)) ->
                     open_existing_private_session
                       t
                       ~guild_id
                       ~reply
                       ~bot_user_id
                       ~user_id:msg.author_id
                       ~username:msg.author_username
                       ~query
                   | Some Help -> reply Discord_format.help_text
                   | _ when is_interaction ->
                     reply
                       "Run this command inside a prigh session channel or in \
                        a DM."
                   | _ ->
                     (match stripped_opt with
                      | None -> ()
                      | Some prompt_text ->
                        if String.is_empty prompt_text
                        then
                          send
                            t
                            ~channel_id:msg.channel_id
                            Discord_format.help_text
                        else
                          open_new_private_session
                            t
                            ~guild_id
                            ~reply
                            ~bot_user_id
                            ~user_id:msg.author_id
                            ~username:msg.author_username
                            ~prompt:(Some prompt_text)))
                | None when is_interaction ->
                  reply
                    "Mention the bot to start a session thread, or run \
                     `/init-server` to set up private session channels."
                | None ->
                  (* Non-initialized guild: existing @mention -> Discord thread behaviour. *)
                  (match stripped_opt with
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
                           t.log
                             (sprintf
                                "Could not create thread on channel %s (%s); \
                                 binding channel directly"
                                msg.channel_id
                                (Error.to_string_hum err));
                           msg.channel_id)
                     in
                     let prompt_text =
                       if String.is_empty prompt_text
                       then "/help"
                       else prompt_text
                     in
                     handle_bound_input
                       t
                       ~guild_id:(Some guild_id)
                       ~channel_id:target_channel
                       prompt_text))))))
;;

let handle_message t ~bot_user_id msg = dispatch_message t ~bot_user_id msg

let handle_interaction t ~bot_user_id (i : Discord_commands.interaction) =
  match Discord_api.interaction_defer ~env:t.env i with
  | Error err ->
    t.log ("Could not acknowledge slash command: " ^ Error.to_string_hum err)
  | Ok () ->
    let send_reply = Discord_api.interaction_reply ~env:t.env i in
    let replied = ref false in
    let reply content =
      replied := true;
      match send_reply content with
      | Ok () -> ()
      | Error err ->
        t.log ("Could not reply to slash command: " ^ Error.to_string_hum err)
    in
    (try
       match i.command with
       | None -> reply "Unknown prigh command. Try `/help`."
       | Some content ->
         dispatch_message
           t
           ~interaction_reply:reply
           ~bot_user_id
           { id = i.id
           ; channel_id = i.channel_id
           ; guild_id = i.guild_id
           ; author_id = i.user_id
           ; author_username = i.username
           ; author_is_bot = false
           ; content
           }
     with
     | Eio.Cancel.Cancelled _ as exn -> raise exn
     | _ ->
       reply
         "Could not finish the prigh command. Check the bot logs and try again.");
    if not !replied then reply "Done."
;;

let run ~env ~sw ~log (config : Config.t) =
  let store = Discord_store.load ~path:config.sessions_file in
  let t =
    { env
    ; sw
    ; log
    ; config
    ; store
    ; init_server = Init_server.create ()
    ; init_mutex = Eio.Mutex.create ()
    ; channels = String.Table.create ()
    ; channels_mutex = Eio.Mutex.create ()
    ; known_threads = String.Hash_set.create ()
    ; threads_mutex = Eio.Mutex.create ()
    }
  in
  let registered = ref false in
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
           ready.session_id);
      if not !registered
      then (
        registered := true;
        match ready.application_id with
        | None ->
          log
            "Discord READY had no application ID; slash commands were not \
             registered"
        | Some application_id ->
          Fiber.fork ~sw (fun () ->
            match
              Discord_api.register_commands
                ~env
                ~token:config.discord_token
                ~application_id
            with
            | Ok () -> log "Registered Discord slash commands"
            | Error err ->
              log
                ("Could not register Discord slash commands: "
                 ^ Error.to_string_hum err))))
    ~on_thread:(mark_known_thread t)
    ~on_message:(handle_message t)
    ~on_interaction:(handle_interaction t)
    ()
;;
