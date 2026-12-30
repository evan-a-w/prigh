open! Core
open Prigh
module Json = Jsonaf

let%expect_test
    "RPC replies bypass blocked event delivery without reordering events"
  =
  Eio_main.run (fun env ->
    Eio.Switch.run (fun sw ->
      let listener =
        Eio.Net.listen
          ~sw
          ~backlog:1
          (Eio.Stdenv.net env)
          (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
      in
      let port =
        match Eio.Net.listening_addr listener with
        | `Tcp (_, port) -> port
        | `Unix _ -> assert false
      in
      let release, resolve_release = Eio.Promise.create () in
      let waiting, mark_waiting = Eio.Promise.create () in
      let eof, mark_eof = Eio.Promise.create () in
      let events = Eio.Stream.create 3 in
      Eio.Fiber.fork_daemon ~sw (fun () ->
        let flow, _ = Eio.Net.accept ~sw listener in
        let reader = Eio.Buf_read.of_flow flow ~max_size:4096 in
        List.iter [ "hello"; "prompt"; "steer" ] ~f:(fun meth ->
          let request = Json.of_string (Eio.Buf_read.line reader) in
          let get key =
            match request with
            | `Object fields ->
              List.Assoc.find_exn fields ~equal:String.equal key
            | _ -> assert false
          in
          (match get "method" with
           | `String actual when String.equal actual meth -> ()
           | _ ->
             failwithf
               "expected RPC %s, got %s"
               meth
               (Json.to_string request)
               ());
          let event =
            `Object
              [ "type", `String "event"
              ; "event", `String "message_update"
              ; ( "delta"
                , `Object [ "type", `String "text_delta"; "text", `String meth ]
                )
              ]
          in
          let reply = `Object [ "id", get "id"; "ok", `True ] in
          Eio.Flow.copy_string
            (Json.to_string event ^ "\n" ^ Json.to_string reply ^ "\n")
            flow);
        ignore (Eio.Buf_read.line reader : string);
        Eio.Promise.resolve mark_waiting ();
        assert (Option.is_none (Eio.Buf_read.peek_char reader));
        Eio.Promise.resolve mark_eof ();
        `Stop_daemon);
      Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 2. (fun () ->
        let rpc =
          Prigh_rpc.connect
            ~env
            ~sw
            ~address:
              (Backend_address.parse (sprintf "127.0.0.1:%d" port)
               |> Or_error.ok_exn)
            ~credentials:{ token = None; user = None }
            ~on_event:(function
              | Text_delta text ->
                Eio.Promise.await release;
                Eio.Stream.add events text
              | Disconnected _ ->
                Eio.Stream.add events "disconnected";
                failwith "a handler failure must not bring down the bot"
              | _ -> ())
          |> Or_error.ok_exn
        in
        Prigh_rpc.prompt rpc ~text:"test" |> Or_error.ok_exn;
        Prigh_rpc.steer rpc ~text:"test" |> Or_error.ok_exn;
        print_endline "hello, prompt and steer acknowledged";
        Eio.Promise.resolve resolve_release ();
        for _ = 1 to 3 do
          print_endline (Eio.Stream.take events)
        done;
        Eio.Fiber.both
          (fun () ->
             let result = Prigh_rpc.abort rpc in
             assert (Result.is_error result))
          (fun () ->
             Eio.Promise.await waiting;
             Prigh_rpc.close rpc);
        Prigh_rpc.close rpc;
        Eio.Promise.await eof;
        print_endline (Eio.Stream.take events))));
  [%expect
    {|
    hello, prompt and steer acknowledged
    hello
    prompt
    steer
    disconnected
    |}]
;;

let%expect_test "chunk_message preserves newlines and code fences within limit" =
  let short = "Hello world" in
  print_s [%sexp (Discord_format.chunk_message ~max_len:50 short : string list)];
  [%expect {| ("Hello world") |}];
  let fenced =
    String.concat
      ~sep:"\n"
      [ "Here is some OCaml:"
      ; "```ocaml"
      ; "let x = 1"
      ; "let y = 2"
      ; "let z = x + y"
      ; "let w = z * 2"
      ; "```"
      ; "All done."
      ]
  in
  let chunks = Discord_format.chunk_message ~max_len:45 fenced in
  List.iteri chunks ~f:(fun i c ->
    assert (String.length c <= 45);
    printf "--- chunk %d (len=%d) ---\n%s\n" i (String.length c) c);
  [%expect
    {|
    --- chunk 0 (len=42) ---
    Here is some OCaml:
    ```ocaml
    let x = 1
    ```
    --- chunk 1 (len=36) ---
    ```ocaml
    let y = 2
    let z = x + y
    ```
    --- chunk 2 (len=36) ---
    ```ocaml
    let w = z * 2
    ```
    All done.
    |}]
;;

let%expect_test "mention stripping, thread naming, commands, and approvals" =
  let bot_id = "123456" in
  print_s
    [%sexp
      (Discord_format.strip_mention ~bot_id "<@123456> fix the bug"
       : string option)];
  print_s
    [%sexp
      (Discord_format.strip_mention ~bot_id "hey <@!123456>   /status  "
       : string option)];
  print_s
    [%sexp (Discord_format.strip_mention ~bot_id "no mention" : string option)];
  [%expect
    {|
    ("fix the bug")
    ("hey    /status")
    ()
    |}];
  print_endline
    (Discord_format.thread_name_of_prompt
       ~max_len:30
       "  Fix\n  the   discord bot   threading   logic please  ");
  print_endline (Discord_format.thread_name_of_prompt "   ");
  [%expect
    {|
    Fix the discord bot threading
    prigh session
    |}];
  print_endline (Discord_format.format_model_origin ~provider:"anthropic");
  print_endline (Discord_format.format_model_origin ~provider:"backend:claude");
  [%expect
    {|
    @ API
    @ bridge
    |}];
  let cmds =
    [ "/new"
    ; "/new api"
    ; "/new native"
    ; "/engine api"
    ; "/sessions"
    ; "/session 2"
    ; "/open abc123"
    ; "/session"
    ; "/archive"
    ; "/init-server"
    ; "/init-server --force"
    ; "/model opus"
    ; "/engine bridge"
    ; "/thinking high"
    ; "/host laptop"
    ; "/stop"
    ; "/abort"
    ; "/status"
    ; "/help"
    ; "/unknown foo"
    ; "hello world"
    ]
  in
  List.iter cmds ~f:(fun s ->
    print_s
      [%sexp
        (s : string)
      , (Discord_format.parse_command s : Discord_format.Command.t option)]);
  [%expect
    {|
    (/new ((New ())))
    ("/new api" ((New (api))))
    ("/new native" ((New (native))))
    ("/engine api" ((Engine (api))))
    (/sessions (Sessions))
    ("/session 2" ((Session (2))))
    ("/open abc123" ((Session (abc123))))
    (/session ((Session ())))
    (/archive (Archive))
    (/init-server ((Init_server (force false))))
    ("/init-server --force" ((Init_server (force true))))
    ("/model opus" ((Model (opus))))
    ("/engine bridge" ((Engine (bridge))))
    ("/thinking high" ((Thinking (high))))
    ("/host laptop" ((Host (laptop))))
    (/stop (Abort))
    (/abort (Abort))
    (/status (Status))
    (/help (Help))
    ("/unknown foo" ())
    ("hello world" ())
    |}];
  List.iter [ "yes"; "Y"; "allow"; "no"; "N"; "deny"; "maybe" ] ~f:(fun s ->
    print_s
      [%sexp
        (s : string), (Discord_format.parse_approval_reply s : bool option)]);
  [%expect
    {|
    (yes (true))
    (Y (true))
    (allow (true))
    (no (false))
    (N (false))
    (deny (false))
    (maybe ())
    |}]
;;

let%expect_test "discord gateway JSON codec" =
  let module Codec = Discord_gateway.Codec in
  print_endline
    (Codec.encode_identify
       ~token:"tok"
       ~intents:Discord_gateway.default_intents);
  print_endline (Codec.encode_resume ~token:"tok" ~session_id:"sess-1" ~seq:42);
  print_endline (Codec.encode_heartbeat None);
  print_endline (Codec.encode_heartbeat (Some 7));
  [%expect
    {|
    {"op":2,"d":{"token":"tok","intents":37377,"properties":{"os":"linux","browser":"prigh","device":"prigh"}}}
    {"op":6,"d":{"token":"tok","session_id":"sess-1","seq":42}}
    {"op":1,"d":null}
    {"op":1,"d":7}
    |}];
  let hello =
    Codec.decode_payload {|{"op":10,"d":{"heartbeat_interval":41250}}|}
  in
  print_s [%sexp (hello : Codec.Payload.t Or_error.t)];
  let ack = Codec.decode_payload {|{"op":11,"d":null}|} in
  print_s [%sexp (ack : Codec.Payload.t Or_error.t)];
  let invalid = Codec.decode_payload {|{"op":9,"d":false}|} in
  print_s [%sexp (invalid : Codec.Payload.t Or_error.t)];
  [%expect
    {|
    (Ok (Hello (heartbeat_interval_ms 41250)))
    (Ok Heartbeat_ack)
    (Ok (Invalid_session (resumable false)))
    |}];
  let ready_raw =
    {|{"op":0,"s":1,"t":"READY","d":{"user":{"id":"999"},"application":{"id":"999"},"session_id":"gw-sess","resume_gateway_url":"wss://resume.discord.gg"}}|}
  in
  (match Codec.decode_payload ready_raw with
   | Ok (Dispatch { seq; event_type = "READY"; data }) ->
     print_s
       [%sexp
         (seq : int)
       , (Codec.parse_ready data : Discord_gateway.Ready.t Or_error.t)]
   | other -> print_s [%sexp (other : Codec.Payload.t Or_error.t)]);
  let msg_raw =
    {|{"op":0,"s":2,"t":"MESSAGE_CREATE","d":{"id":"m1","channel_id":"c1","guild_id":"g1","author":{"id":"u1","username":"lloyd","bot":false},"content":"<@999> hi"}}|}
  in
  (match Codec.decode_payload msg_raw with
   | Ok (Dispatch { seq; event_type = "MESSAGE_CREATE"; data }) ->
     print_s
       [%sexp
         (seq : int)
       , (Codec.parse_message_create data
          : Discord_gateway.Message_create.t Or_error.t)]
   | other -> print_s [%sexp (other : Codec.Payload.t Or_error.t)]);
  [%expect
    {|
    (1
     (Ok
      ((bot_user_id 999) (application_id (999)) (session_id gw-sess)
       (resume_gateway_url (wss://resume.discord.gg)))))
    (2
     (Ok
      ((id m1) (channel_id c1) (guild_id (g1)) (author_id u1)
       (author_username lloyd) (author_is_bot false) (content "<@999> hi"))))
    |}]
;;

let%expect_test "channel slugging, session listing, and resolution" =
  print_endline
    (Discord_format.channel_slug_of_prompt
       ~fallback:"session-1234"
       "Fix the Discord Bot: LRU & Auth!!!");
  print_endline
    (Discord_format.channel_slug_of_prompt ~fallback:"session-1234" "   !!!  ");
  print_endline
    (Discord_format.category_name_of_user ~username:"Lloyd_AU" ~user_id:"u1");
  print_endline
    (Discord_format.category_name_of_user ~username:"   " ~user_id:"u1");
  [%expect
    {|
    fix-the-discord-bot-lru-auth
    session-1234
    prigh-Lloyd_AU
    prigh-u1
    |}];
  let sessions : Prigh_rpc.Session_info.t list =
    [ { id = "aaaa1111bbbb"
      ; path = "/tmp/aaaa1111bbbb.jsonl"
      ; name = Some "Discord bot"
      ; description = None
      ; first_prompt = Some "build bot"
      ; updated_at = "2026-11-30"
      ; message_count = 4
      ; archived = false
      ; running = false
      }
    ; { id = "bbbb2222cccc"
      ; path = "/tmp/bbbb2222cccc.jsonl"
      ; name = None
      ; description = None
      ; first_prompt = Some "Refactor RPC server"
      ; updated_at = "2026-11-29"
      ; message_count = 2
      ; archived = false
      ; running = false
      }
    ]
  in
  print_endline
    (Discord_format.format_sessions_list
       ~current_session_id:(Some "aaaa1111bbbb")
       sessions);
  [%expect
    {|
    **Recent sessions**
    1. `aaaa1111` — Discord bot *(current)*
    2. `bbbb2222` — Refactor RPC server
    Use `/session <index|id>` to switch or open a session.
    |}];
  List.iter [ "1"; "2"; "bbbb"; "zzzz" ] ~f:(fun q ->
    let res =
      Discord_format.resolve_session_query ~sessions q
      |> Or_error.map ~f:(fun s -> s.id)
    in
    print_s [%sexp (q : string), (res : string Or_error.t)]);
  [%expect
    {|
    (1 (Ok aaaa1111bbbb))
    (2 (Ok bbbb2222cccc))
    (bbbb (Ok bbbb2222cccc))
    (zzzz (Error "No session matching `zzzz`."))
    |}]
;;

let%expect_test "init-server multi-layer confirmation state machine" =
  let module Init = Discord_bot.Init_server in
  let st = Init.create () in
  let guild : Discord_api.Guild.t =
    { id = "g100"; name = "Prigh Lab"; owner_id = "owner-1" }
  in
  let default_channels : Discord_api.Channel.t list =
    [ { id = "c-cat1"
      ; name = "Text Channels"
      ; kind = 4
      ; parent_id = None
      ; position = 0
      }
    ; { id = "c-gen"
      ; name = "general"
      ; kind = 0
      ; parent_id = Some "c-cat1"
      ; position = 0
      }
    ; { id = "c-vc"
      ; name = "General"
      ; kind = 2
      ; parent_id = None
      ; position = 1
      }
    ]
  in
  let non_empty_channels : Discord_api.Channel.t list =
    default_channels
    @ [ { id = "c-rand"
        ; name = "random"
        ; kind = 0
        ; parent_id = Some "c-cat1"
        ; position = 1
        }
      ]
  in
  (* Non-owner rejected *)
  (match
     Init.start
       st
       ~guild
       ~channels:default_channels
       ~user_id:"not-owner"
       ~already_initialized:false
       ~force:false
       ~now:1000.0
   with
   | Rejected msg -> printf "non-owner: %s\n" msg
   | Need_layer1 _ -> assert false);
  (* Non-empty server warns and refuses without --force *)
  (match
     Init.start
       st
       ~guild
       ~channels:non_empty_channels
       ~user_id:"owner-1"
       ~already_initialized:false
       ~force:false
       ~now:1000.0
   with
   | Rejected msg ->
     printf
       "non-empty rejected: has_force_hint=%b\n"
       (String.is_substring msg ~substring:"--force")
   | Need_layer1 _ -> assert false);
  (* Force succeeds to Layer 1 *)
  (match
     Init.start
       st
       ~guild
       ~channels:non_empty_channels
       ~user_id:"owner-1"
       ~already_initialized:false
       ~force:true
       ~now:1000.0
   with
   | Need_layer1 msg ->
     printf
       "layer1 prompt: has_expected=%b\n"
       (String.is_substring msg ~substring:"confirm init Prigh Lab")
   | Rejected _ -> assert false);
  (* Wrong Layer 1 confirmation text rejected *)
  (match
     Init.handle_reply
       st
       ~guild_id:"g100"
       ~user_id:"owner-1"
       ~content:"confirm init Wrong Name"
       ~now:1010.0
   with
   | Rejected _ -> print_endline "layer1 wrong: rejected"
   | _ -> assert false);
  (* Correct Layer 1 advances to Layer 2 *)
  (match
     Init.handle_reply
       st
       ~guild_id:"g100"
       ~user_id:"owner-1"
       ~content:"confirm init Prigh Lab"
       ~now:1020.0
   with
   | Need_layer2 msg ->
     printf
       "layer2 prompt: has_expected=%b\n"
       (String.is_substring msg ~substring:"yes initialize g100")
   | _ -> assert false);
  (* Wrong Layer 2 confirmation text rejected *)
  (match
     Init.handle_reply
       st
       ~guild_id:"g100"
       ~user_id:"owner-1"
       ~content:"yes initialize g999"
       ~now:1030.0
   with
   | Rejected _ -> print_endline "layer2 wrong: rejected"
   | _ -> assert false);
  (* Correct Layer 2 confirms initialization *)
  print_s
    [%sexp
      (Init.handle_reply
         st
         ~guild_id:"g100"
         ~user_id:"owner-1"
         ~content:"yes initialize g100"
         ~now:1040.0
       : Init.reply_result)];
  (* Subsequent message is Not_pending *)
  print_s
    [%sexp
      (Init.handle_reply
         st
         ~guild_id:"g100"
         ~user_id:"owner-1"
         ~content:"hello"
         ~now:1050.0
       : Init.reply_result)];
  [%expect
    {|
    non-owner: Only the server owner can run `/init-server`.
    non-empty rejected: has_force_hint=true
    layer1 prompt: has_expected=true
    layer1 wrong: rejected
    layer2 prompt: has_expected=true
    layer2 wrong: rejected
    (Confirmed (guild_id g100) (guild_name "Prigh Lab"))
    Not_pending
    |}]
;;

let%expect_test "LRU channel ordering calculation" =
  (* Already at top -> None (no API call) *)
  print_s
    [%sexp
      (Discord_bot.compute_lru_positions
         ~channels:[ "c1", 200.0; "c2", 100.0 ]
         ~touched_channel_id:"c1"
         ~now:300.0
       : (string * int) list option)];
  (* Touch older channel -> moves to position 0 *)
  print_s
    [%sexp
      (Discord_bot.compute_lru_positions
         ~channels:[ "c1", 200.0; "c2", 100.0; "c3", 50.0 ]
         ~touched_channel_id:"c3"
         ~now:300.0
       : (string * int) list option)];
  (* Brand-new channel when others exist -> moves to position 0 *)
  print_s
    [%sexp
      (Discord_bot.compute_lru_positions
         ~channels:[ "c1", 200.0; "c2", 100.0 ]
         ~touched_channel_id:"c3"
         ~now:300.0
       : (string * int) list option)];
  (* First channel ever -> None *)
  print_s
    [%sexp
      (Discord_bot.compute_lru_positions
         ~channels:[]
         ~touched_channel_id:"c1"
         ~now:100.0
       : (string * int) list option)];
  [%expect
    {|
    ()
    (((c3 0) (c1 1) (c2 2)))
    (((c3 0) (c1 1) (c2 2)))
    ()
    |}]
;;

let%expect_test "discord_store round-trip and backwards compatibility" =
  Eio_main.run
  @@ fun _env ->
  let dir = Filename_unix.temp_dir "prigh_discord_store" "" in
  let path = Filename.concat dir "discord-sessions.json" in
  let legacy_flat_path = Filename.concat dir "legacy-flat.json" in
  let legacy_sessions_path = Filename.concat dir "legacy-sessions.json" in
  Exn.protect
    ~finally:(fun () ->
      List.iter [ path; legacy_flat_path; legacy_sessions_path ] ~f:(fun p ->
        try Core_unix.unlink p with
        | _ -> ());
      try Core_unix.rmdir dir with
      | _ -> ())
    ~f:(fun () ->
      (* 1. Backwards compat: legacy flat JSON *)
      Out_channel.write_all legacy_flat_path ~data:{|{"chan-old": "sess-old"}|};
      let flat = Discord_store.load ~path:legacy_flat_path in
      print_s
        [%sexp
          (Discord_store.find flat "chan-old" : string option)
        , (Discord_store.find_channel flat "chan-old"
           : Discord_store.Channel_meta.t option)];
      (* 2. Backwards compat: legacy sessions-only JSON *)
      Out_channel.write_all
        legacy_sessions_path
        ~data:{|{"sessions": {"chan-s": "sess-s"}}|};
      let sess_only = Discord_store.load ~path:legacy_sessions_path in
      print_s [%sexp (Discord_store.find sess_only "chan-s" : string option)];
      (* 3. Full v2 round-trip with channel metadata and guild config *)
      let store = Discord_store.load ~path in
      Discord_store.set store ~channel_id:"chan-1" ~session_id:"sess-a";
      Discord_store.set_channel
        store
        ~channel_id:"chan-2"
        { session_id = "sess-b"
        ; owner_user_id = Some "u1"
        ; guild_id = Some "g1"
        ; last_used = 1234.5
        };
      Discord_store.set_guild
        store
        { guild_id = "g1"; general_channel_id = "c-gen"; user_categories = [] };
      Discord_store.set_user_category
        store
        ~guild_id:"g1"
        ~user_id:"u1"
        ~category_id:"cat-1";
      Discord_store.remove store "chan-1";
      let reloaded = Discord_store.load ~path in
      print_s [%sexp (Discord_store.find reloaded "chan-1" : string option)];
      print_s
        [%sexp
          (Discord_store.find_channel reloaded "chan-2"
           : Discord_store.Channel_meta.t option)];
      print_s
        [%sexp
          (Discord_store.find_guild reloaded "g1"
           : Discord_store.Guild_config.t option)];
      print_s
        [%sexp
          (Discord_store.find_channel_for_session
             reloaded
             ~guild_id:"g1"
             ~user_id:"u1"
             ~session_id:"sess-b"
           : string option)];
      print_s [%sexp (Discord_store.to_alist reloaded : (string * string) list)]);
  [%expect
    {|
    ((sess-old)
     (((session_id sess-old) (owner_user_id ()) (guild_id ()) (last_used 0))))
    (sess-s)
    ()
    (((session_id sess-b) (owner_user_id (u1)) (guild_id (g1))
      (last_used 1234.5)))
    (((guild_id g1) (general_channel_id c-gen) (user_categories ((u1 cat-1)))))
    (chan-2)
    ((chan-2 sess-b))
    |}]
;;
