open! Core
open! Prigh
open Tool_test_helpers
module Reply = Faux_provider.Reply

let%expect_test "timeout: the config's; the call's only shortens it" =
  List.iter
    [ Some 600., None
    ; Some 600., Some 120
    ; Some 600., Some 5
    ; Some 600., Some 1_000_000
    ; Some 60., Some 200
    ; None, None
    ; None, Some 60
    ]
    ~f:(fun (config, requested) ->
      print_s
        [%sexp
          (config : float option)
        , (requested : int option)
        , "->"
        , (User_question.timeout ~config ~requested : float option)]);
  [%expect
    {|
    ((600) () -> (600))
    ((600) (120) -> (120))
    ((600) (5) -> (30))
    ((600) (1000000) -> (300))
    ((60) (200) -> (60))
    (() () -> ())
    (() (60) -> (60))
    |}];
  List.iter [ 0.; 45.; 60.; 570.; 600.; 3600.; 3900.; 86400. ] ~f:(fun s ->
    print_endline (User_question.duration_hum s));
  [%expect
    {|
    0s
    45s
    1m
    9m 30s
    10m
    1h
    1h 05m
    24h
    |}]
;;

(* [sleep_until] waits until [fire]; cancelling it (an answer came first, or
   the run was aborted) is printed. *)
let manual_clock t ~ready =
  let waiting = ref None in
  let sleep_until at =
    let p, u = Eio.Promise.create () in
    waiting := Some u;
    printf "timer: due in %.0fs\n" (at -. Eio.Time.now (Eio.Stdenv.clock t.env));
    ready ();
    match Eio.Promise.await p with
    | () -> ()
    | exception (Eio.Cancel.Cancelled _ as exn) ->
      waiting := None;
      print_endline "timer: cancelled";
      raise exn
  in
  let fire () =
    match !waiting with
    | Some u ->
      waiting := None;
      print_endline "timer: fires";
      Eio.Promise.resolve u ()
    | None -> print_endline "timer: nothing waiting"
  in
  sleep_until, fire
;;

let ask ?timeout_seconds id =
  Reply.tool_call
    ~id
    ~name:"ask_user"
    ~arguments:
      (sprintf
         {|{"questions":[{"question":"Which database?","options":[{"label":"Postgres"},{"label":"SQLite"}]}]%s}|}
         (Option.value_map timeout_seconds ~default:"" ~f:(fun s ->
            sprintf {|,"timeout_seconds":%d|} s)))
    ()
;;

(* An agent with [ask_user] on a manual clock. The events about questions,
   tool results and what the model is sent back are printed; nobody answers
   unless the test does. *)
let with_agent ?config replies f =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  Option.iter config ~f:(fun json -> write t ".prigh/config.json" json);
  let waiting = Eio.Stream.create 1 in
  let ready () = Eio.Stream.add waiting () in
  let sleep_until, fire = manual_clock t ~ready in
  let provider =
    Faux_provider.create
      ~on_request:(fun r ->
        match List.last r.messages with
        | Some (Tool_result r) ->
          printf
            "model reads: %s%s\n"
            (if r.is_error then "ERROR " else "")
            r.text
        | _ -> ())
      replies
  in
  let agent =
    Agent.create
      ~env:t.env
      ~sw
      ~provider
      ~tools:Tools.interaction
      ~sessions_dir:(Filename.concat t.dir "sessions")
      ~home:t.dir
      ~cwd:t.dir
      ~sleep_until
      ()
  in
  let now () = Eio.Time.now (Eio.Stdenv.clock t.env) in
  Agent.subscribe agent ~f:(function
    | Loop (Ask_user { call_id; questions = _; deadline }) ->
      printf
        "ask_user %s, %s\n"
        call_id
        (match deadline with
         | None -> "no deadline"
         | Some at -> sprintf "deadline in %.0fs" (at -. now ()));
      print_s
        [%sexp
          (List.map (Agent.pending_questions agent) ~f:(fun q ->
             ( q.call_id
             , Option.map q.deadline ~f:(fun at -> Float.round (at -. now ())) ))
           : (string * float option) list)];
      if Option.is_none deadline then ready ()
    | Loop (Ask_user_done { call_id; timed_out }) ->
      printf "ask_user_done %s, timed_out=%b\n" call_id timed_out
    | Notice text -> printf "notice: %s\n" text
    | _ -> ());
  (* A question is ready once its timer is armed, or it has no deadline. *)
  let settle () = Eio.Stream.take waiting in
  f agent ~fire ~settle
;;

let%expect_test "unanswered, the question times out and the model carries on" =
  with_agent [ ask "q1"; Reply.text "went with Postgres" ]
  @@ fun agent ~fire ~settle ->
  Or_error.ok_exn (Agent.prompt agent "go");
  settle ();
  fire ();
  Agent.wait_idle agent;
  print_s
    [%sexp
      (Agent.answer_question agent ~call_id:"q1" (Answered [ [ "SQLite" ] ])
       : unit Or_error.t)];
  [%expect
    {|
    ask_user q1, deadline in 300s
    ((q1 (300)))
    timer: due in 300s
    timer: fires
    ask_user_done q1, timed_out=true
    notice: the question was not answered within 5m; the agent carries on without it
    model reads: ERROR [the user did not answer within 5m; carry on with your best judgement and say what you assumed]
    (Error
     "no pending question for tool call \"q1\": it was answered or withdrawn")
    |}]
;;

let%expect_test "answered before the timeout: the timer is cancelled" =
  with_agent [ ask "q1"; Reply.text "ok" ]
  @@ fun agent ~fire ~settle ->
  Or_error.ok_exn (Agent.prompt agent "go");
  settle ();
  print_s
    [%sexp
      (Agent.answer_question agent ~call_id:"q1" (Answered [ [ "SQLite" ] ])
       : unit Or_error.t)];
  Agent.wait_idle agent;
  fire ();
  [%expect
    {|
    ask_user q1, deadline in 300s
    ((q1 (300)))
    timer: due in 300s
    (Ok ())
    timer: cancelled
    ask_user_done q1, timed_out=false
    model reads: The user answered:
    Q: Which database?
    A: SQLite

    timer: nothing waiting
    |}]
;;

let%expect_test "declining is not timing out" =
  with_agent [ ask "q1"; Reply.text "ok" ]
  @@ fun agent ~fire:_ ~settle ->
  Or_error.ok_exn (Agent.prompt agent "go");
  settle ();
  print_s
    [%sexp
      (Agent.answer_question agent ~call_id:"q1" Declined : unit Or_error.t)];
  Agent.wait_idle agent;
  [%expect
    {|
    ask_user q1, deadline in 300s
    ((q1 (300)))
    timer: due in 300s
    (Ok ())
    timer: cancelled
    ask_user_done q1, timed_out=false
    model reads: ERROR [the user declined to answer; carry on with your best judgement or ask differently]
    |}]
;;

let%expect_test "aborting withdraws the question and stops the timer" =
  with_agent [ ask "q1" ]
  @@ fun agent ~fire ~settle ->
  Or_error.ok_exn (Agent.prompt agent "go");
  settle ();
  ignore (Agent.abort agent : string list);
  Agent.wait_idle agent;
  fire ();
  [%expect
    {|
    ask_user q1, deadline in 300s
    ((q1 (300)))
    timer: due in 300s
    timer: cancelled
    ask_user_done q1, timed_out=false
    timer: nothing waiting
    |}]
;;

let%expect_test "the call's timeout_seconds can only shorten the wait" =
  with_agent
    [ ask ~timeout_seconds:120 "q1"
    ; ask ~timeout_seconds:1 "q2"
    ; ask ~timeout_seconds:1000 "q3"
    ; ask ~timeout_seconds:0 "q4"
    ; ask ~timeout_seconds:(-5) "q5"
    ; Reply.text "ok"
    ]
  @@ fun agent ~fire ~settle ->
  Or_error.ok_exn (Agent.prompt agent "go");
  settle ();
  fire ();
  settle ();
  fire ();
  settle ();
  fire ();
  Agent.wait_idle agent;
  [%expect
    {|
    ask_user q1, deadline in 120s
    ((q1 (120)))
    timer: due in 120s
    timer: fires
    ask_user_done q1, timed_out=true
    notice: the question was not answered within 2m; the agent carries on without it
    model reads: ERROR [the user did not answer within 2m; carry on with your best judgement and say what you assumed]
    ask_user q2, deadline in 30s
    ((q2 (30)))
    timer: due in 30s
    timer: fires
    ask_user_done q2, timed_out=true
    notice: the question was not answered within 30s; the agent carries on without it
    model reads: ERROR [the user did not answer within 30s; carry on with your best judgement and say what you assumed]
    ask_user q3, deadline in 300s
    ((q3 (300)))
    timer: due in 300s
    timer: fires
    ask_user_done q3, timed_out=true
    notice: the question was not answered within 5m; the agent carries on without it
    model reads: ERROR [the user did not answer within 5m; carry on with your best judgement and say what you assumed]
    model reads: ERROR timeout_seconds must be a number of seconds from 30 to 300; only the user can turn the timeout off (leave timeout_seconds out to use their setting)
    model reads: ERROR timeout_seconds must be a number of seconds from 30 to 300; only the user can turn the timeout off (leave timeout_seconds out to use their setting)
    |}]
;;

let%expect_test "0 in the config waits until answered; only the user sets it" =
  let run ?config ?timeout_seconds () =
    with_agent ?config [ ask ?timeout_seconds "q1"; Reply.text "ok" ]
    @@ fun agent ~fire ~settle ->
    Or_error.ok_exn (Agent.prompt agent "go");
    settle ();
    fire ();
    (match Agent.pending_questions agent with
     | [ { deadline = None; _ } ] ->
       Or_error.ok_exn
         (Agent.answer_question
            agent
            ~call_id:"q1"
            (Answered [ [ "Postgres" ] ]))
     | _ -> ());
    Agent.wait_idle agent
  in
  run ~config:{|{"ask_user_timeout_seconds": 0}|} ();
  [%expect
    {|
    ask_user q1, no deadline
    ((q1 ()))
    timer: nothing waiting
    ask_user_done q1, timed_out=false
    model reads: The user answered:
    Q: Which database?
    A: Postgres
    |}];
  (* The model can still give one question a deadline: that only shortens
     the wait. *)
  run ~config:{|{"ask_user_timeout_seconds": 0}|} ~timeout_seconds:60 ();
  [%expect
    {|
    ask_user q1, deadline in 60s
    ((q1 (60)))
    timer: due in 60s
    timer: fires
    ask_user_done q1, timed_out=true
    notice: the question was not answered within 1m; the agent carries on without it
    model reads: ERROR [the user did not answer within 1m; carry on with your best judgement and say what you assumed]
    |}];
  (* Nor can it wait longer than the user's setting. *)
  run ~config:{|{"ask_user_timeout_seconds": 60}|} ~timeout_seconds:200 ();
  [%expect
    {|
    ask_user q1, deadline in 60s
    ((q1 (60)))
    timer: due in 60s
    timer: fires
    ask_user_done q1, timed_out=true
    notice: the question was not answered within 1m; the agent carries on without it
    model reads: ERROR [the user did not answer within 1m; carry on with your best judgement and say what you assumed]
    |}];
  run ~config:{|{"ask_user_timeout_seconds": 90}|} ();
  [%expect
    {|
    ask_user q1, deadline in 90s
    ((q1 (90)))
    timer: due in 90s
    timer: fires
    ask_user_done q1, timed_out=true
    notice: the question was not answered within 1m 30s; the agent carries on without it
    model reads: ERROR [the user did not answer within 1m 30s; carry on with your best judgement and say what you assumed]
    |}]
;;

let%expect_test "an answer that comes in as the timer fires still counts" =
  with_agent [ ask "q1"; Reply.text "ok" ]
  @@ fun agent ~fire ~settle ->
  Or_error.ok_exn (Agent.prompt agent "go");
  settle ();
  fire ();
  print_s
    [%sexp
      (Agent.answer_question agent ~call_id:"q1" (Answered [ [ "SQLite" ] ])
       : unit Or_error.t)];
  Agent.wait_idle agent;
  [%expect
    {|
    ask_user q1, deadline in 300s
    ((q1 (300)))
    timer: due in 300s
    timer: fires
    (Ok ())
    ask_user_done q1, timed_out=false
    model reads: The user answered:
    Q: Which database?
    A: SQLite
    |}]
;;
