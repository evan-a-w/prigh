open! Core
open Prigh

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
  let cmds =
    [ "/new"
    ; "/new native"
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
    ("/new native" ((New (native))))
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
    {|{"op":0,"s":1,"t":"READY","d":{"user":{"id":"999"},"session_id":"gw-sess","resume_gateway_url":"wss://resume.discord.gg"}}|}
  in
  (match Codec.decode_payload ready_raw with
   | Ok (Dispatch { seq; event_type = "READY"; data }) ->
     print_s
       [%sexp
         (seq : int)
       , (Codec.parse_ready data : Discord_gateway.Ready.t Or_error.t)]
   | other -> print_s [%sexp (other : Codec.Payload.t Or_error.t)]);
  let msg_raw =
    {|{"op":0,"s":2,"t":"MESSAGE_CREATE","d":{"id":"m1","channel_id":"c1","guild_id":"g1","author":{"id":"u1","bot":false},"content":"<@999> hi"}}|}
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
      ((bot_user_id 999) (session_id gw-sess)
       (resume_gateway_url (wss://resume.discord.gg)))))
    (2
     (Ok
      ((id m1) (channel_id c1) (guild_id (g1)) (author_id u1)
       (author_is_bot false) (content "<@999> hi"))))
    |}]
;;

let%expect_test "discord_store round-trip" =
  Eio_main.run
  @@ fun _env ->
  let dir = Filename_unix.temp_dir "prigh_discord_store" "" in
  let path = Filename.concat dir "discord-sessions.json" in
  Exn.protect
    ~finally:(fun () ->
      (try Core_unix.unlink path with
       | _ -> ());
      try Core_unix.rmdir dir with
      | _ -> ())
    ~f:(fun () ->
      let store = Discord_store.load ~path in
      Discord_store.set store ~channel_id:"chan-1" ~session_id:"sess-a";
      Discord_store.set store ~channel_id:"chan-2" ~session_id:"sess-b";
      Discord_store.remove store "chan-1";
      let reloaded = Discord_store.load ~path in
      print_s [%sexp (Discord_store.find reloaded "chan-1" : string option)];
      print_s [%sexp (Discord_store.find reloaded "chan-2" : string option)];
      print_s [%sexp (Discord_store.to_alist reloaded : (string * string) list)]);
  [%expect
    {|
    ()
    (sess-b)
    ((chan-2 sess-b))
    |}]
;;
