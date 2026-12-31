open! Core
open! Prigh
open Tool_test_helpers
module Reply = Faux_provider.Reply
module Json = Jsonaf

(* A server whose sessions can ask each other, as [prigh]'s are set up: each
   session answers the model's requests from its own script, whichever runs
   first. *)
module World = struct
  type t =
    { sandbox : Tool_test_helpers.t
    ; server : Rpc_server.t
    ; questions : Session_questions.t
    ; scripts : Provider.t String.Table.t (** by session id *)
    ; names : string String.Table.t (** what session ids are printed as *)
    ; gate : unit Eio.Promise.t * unit Eio.Promise.u
    }

  let sessions_dir sandbox = Filename.concat sandbox.dir "sessions"

  (* [gate] keeps a run busy until the test opens it. *)
  let gate_tool (gate, _) =
    { Tool.spec =
        { Tool_spec.name = "gate"
        ; description = "Waits for the test."
        ; parameters = Tool_args.schema ~required:[] []
        ; parallel_safe = true
        ; destructive = Never
        ; on_host = false
        ; freeform = None
        ; native = None
        }
    ; run =
        (fun context _ ->
          match
            Cancellation.protect context.cancel ~f:(fun () ->
              Eio.Promise.await gate)
          with
          | Some () -> Tool.Result.ok "the gate opened"
          | None -> Tool.Result.error "cancelled")
    }
  ;;

  let create ?children sandbox ~sw =
    let questions = Session_questions.create () in
    let scripts = String.Table.create () in
    let gate = Eio.Promise.create () in
    let provider =
      { Provider.name = "scripts"
      ; stream =
          (fun request ~cancel ~on_event ->
            let script : Provider.t =
              Hashtbl.find_exn scripts (Option.value_exn request.cache_key)
            in
            script.stream request ~cancel ~on_event)
      }
    in
    let sessions_dir = sessions_dir sandbox in
    let login = Test_rpc.login_manager sandbox ~sw in
    let new_agent ?session ~cwd () =
      let agent_ref = ref None in
      let current () =
        Option.map !agent_ref ~f:(fun agent ->
          let session = Agent.session agent in
          { Session_questions.Party.id = Session.id session
          ; name = Session.name session
          })
      in
      let delegation =
        match children with
        | None -> []
        | Some replies ->
          Option.iter session ~f:(fun s ->
            if
              (Session.work s).delegated
              && not (Hashtbl.mem scripts (Session.id s))
            then
              Hashtbl.set
                scripts
                ~key:(Session.id s)
                ~data:(Faux_provider.create (replies s)));
          Tool_subagent.for_sessions
            ~current:(fun () -> !agent_ref)
            ~questions
            ~models:(Login_manager.models login)
            ~sessions_dir
            ~worktrees_dir:(fun () -> sandbox.dir)
      in
      let agent =
        Agent.create
          ~env:sandbox.env
          ~sw
          ~provider
          ~tools:
            (delegation
             @ [ Tool_ls.tool
               ; gate_tool gate
               ; Tool_ask_session.create
                   ~sessions_dir:(fun () -> sessions_dir)
                   ~current
                   ~questions
                   ()
               ; Tool_answer_session.create ~current ~questions ()
               ])
          ~sessions_dir
          ~home:sandbox.dir
          ?session
          ~questions
          ~cwd
          ()
      in
      agent_ref := Some agent;
      agent
    in
    let server =
      Rpc_server.create
        ~env:sandbox.env
        ~sw
        ~login
        ~sessions_dir
        ~cwd:sandbox.dir
        ~new_agent
        ()
    in
    Rpc_server.serve_questions server questions;
    { sandbox
    ; server
    ; questions
    ; scripts
    ; names = String.Table.create ()
    ; gate
    }
  ;;

  (* What the session's model says from now on. *)
  let script t agent replies =
    Hashtbl.set
      t.scripts
      ~key:(Session.id (Agent.session agent))
      ~data:(Faux_provider.create replies)
  ;;

  (* A client in a new session called [name], which has said hello, so that
     its file exists, and goes on with [replies]. *)
  let session t name replies =
    let client = Rpc_server.connect t.server ~send:ignore in
    let agent = Rpc_server.agent_of_client t.server client in
    Hashtbl.set t.names ~key:(Session.id (Agent.session agent)) ~data:name;
    Agent.set_session_name agent name;
    script t agent [ Reply.text ("Hello from " ^ name) ];
    Or_error.ok_exn (Agent.prompt agent "hello");
    Agent.wait_idle agent;
    script t agent replies;
    client, agent
  ;;

  let named t text =
    Hashtbl.fold t.names ~init:text ~f:(fun ~key:id ~data:name text ->
      String.substr_replace_all text ~pattern:id ~with_:("<" ^ name ^ ">"))
    |> mask t.sandbox
  ;;

  (* The session's messages after its hello, as its file has them. *)
  let print_transcript t session =
    let session = Or_error.ok_exn (Session.load (Session.path session)) in
    List.iter
      (List.drop (Session.messages session) 2)
      ~f:(fun message ->
        (match message with
         | User u ->
           sprintf
             "user%s: %s"
             (match u.origin with
              | Some { source = Some source; _ } ->
                sprintf " {%s}" (Injected.Source.title source)
              | Some _ | None -> "")
             u.text
         | Assistant a ->
           sprintf
             "assistant: %s%s%s"
             (Message.Assistant.text a)
             (String.concat
                (List.map (Message.Assistant.tool_calls a) ~f:(fun c ->
                   sprintf " [%s %s]" c.name c.arguments)))
             (match a.stop_reason with
              | Error e -> sprintf " (error: %s)" e
              | Aborted -> " (aborted)"
              | End_turn | Tool_use | Length -> "")
         | Tool_result r ->
           sprintf "result%s: %s" (if r.is_error then " (error)" else "") r.text)
        |> named t
        |> String.split_lines
        |> List.iteri ~f:(fun i line ->
          print_endline (if i = 0 then line else "  | " ^ line)))
  ;;

  let print t name agent =
    printf "--- %s ---\n" name;
    print_transcript t (Agent.session agent)
  ;;
end

let wait_until ~what f =
  let rec go n =
    if f ()
    then ()
    else if n = 0
    then failwithf "timed out waiting for %s" what ()
    else (
      Eio.Fiber.yield ();
      go (n - 1))
  in
  go 100_000
;;

(* [agent] took the answer (or anything else) and its run is over. *)
let wait_for_message ~what agent ~substring =
  wait_until ~what (fun () ->
    (not (Agent.is_running agent))
    && List.exists (Agent.messages agent) ~f:(function
      | User u -> String.is_substring u.text ~substring
      | Assistant _ | Tool_result _ -> false))
;;

let at_the_gate agent () =
  Agent.is_running agent
  &&
  match List.last (Agent.messages agent) with
  | Some (Assistant a) -> not (List.is_empty (Message.Assistant.tool_calls a))
  | Some (User _ | Tool_result _) | None -> false
;;

let with_world ?children f =
  with_sandbox
  @@ fun sandbox ->
  Eio.Switch.run
  @@ fun sw ->
  let world = World.create ?children sandbox ~sw in
  f world;
  Rpc_server.shutdown world.server
;;

let ask_call ?(id = "c1") target question =
  Reply.tool_call
    ~id
    ~name:"ask_session"
    ~arguments:
      (Json.to_string
         (`Object [ "session", `String target; "question", `String question ]))
    ()
;;

let answer_call ?(call = "d2") id answer =
  Reply.tool_call
    ~id:call
    ~name:"answer_session"
    ~arguments:
      (Json.to_string (`Object [ "id", `String id; "answer", `String answer ]))
    ()
;;

let id agent = Session.id (Agent.session agent)

let%expect_test
    "an idle session is asked: it works with its tools, answers with \
     answer_session, and the asker is woken with the answer"
  =
  with_world
  @@ fun w ->
  let _, b =
    World.session
      w
      "B"
      [ Reply.tool_call ~text:"Looking." ~id:"d1" ~name:"ls" ~arguments:"{}" ()
      ; answer_call "q1" "The cache is in sessions/."
      ; Reply.text "Answered."
      ]
  in
  let _, a =
    World.session
      w
      "A"
      [ ask_call (id b) "Where is the cache?"
      ; Reply.text "Asked B; waiting."
      ; Reply.text "B says the cache is in sessions/."
      ]
  in
  Or_error.ok_exn (Agent.prompt a "ask B where the cache is");
  wait_for_message ~what:"the answer" a ~substring:"answered q1";
  Agent.wait_idle b;
  World.print w "A" a;
  World.print w "B" b;
  printf
    !"open questions: %{sexp: Session_questions.Question.t list}\n"
    (Session_questions.asked w.questions ~session:(id b));
  [%expect
    {|
    --- A ---
    user: ask B where the cache is
    assistant:  [ask_session {"session":"<B>","question":"Where is the cache?"}]
    result: asked <B> [B](?session=<B>) as q1; its answer arrives later as a message: keep working on what does not depend on it, or end your turn
    assistant: Asked B; waiting.
    user {Session B answered (q1)}: [session <B> (B) answered q1]
      |
      | The cache is in sessions/.
      |
      | [link to it: [B](?session=<B>)]
    assistant: B says the cache is in sessions/.
    --- B ---
    user {Session A asks (q1)}: [session <A> (A) asks q1]
      |
      | Where is the cache?
      |
      | [Answer with answer_session (id q1), using your tools first if it takes them: the answer goes to that session, not to the user. Then carry on with your work.]
    assistant: Looking. [ls {}]
    result: sessions/
    assistant:  [answer_session {"id":"q1","answer":"The cache is in sessions/."}]
    result: sent
    assistant: Answered.
    open questions: ()
    |}]
;;

let%expect_test
    "a busy session gets the question at its next step, answers, and carries \
     on with its task"
  =
  with_world
  @@ fun w ->
  let _, b =
    World.session
      w
      "B"
      [ Reply.tool_call
          ~text:"Refactoring."
          ~id:"d1"
          ~name:"gate"
          ~arguments:"{}"
          ()
      ; answer_call "q1" "Half way: the parser is done."
      ; Reply.text "The refactor is finished."
      ]
  in
  let _, a =
    World.session
      w
      "A"
      [ ask_call (id b) "How far is the refactor?"
      ; Reply.text "Asked."
      ; Reply.text "B is half way."
      ]
  in
  Or_error.ok_exn (Agent.prompt b "refactor the parser");
  wait_until ~what:"B to be at the gate" (at_the_gate b);
  Or_error.ok_exn (Agent.prompt a "ask B how far it is");
  Agent.wait_idle a;
  printf "B is running: %b\n" (Agent.is_running b);
  World.print w "A, before B's step ends" a;
  Eio.Promise.resolve (snd w.gate) ();
  wait_for_message ~what:"the answer" a ~substring:"answered q1";
  Agent.wait_idle b;
  World.print w "A" a;
  World.print w "B" b;
  [%expect
    {|
    B is running: true
    --- A, before B's step ends ---
    user: ask B how far it is
    assistant:  [ask_session {"session":"<B>","question":"How far is the refactor?"}]
    result: asked <B> [B](?session=<B>) as q1; its answer arrives later as a message: keep working on what does not depend on it, or end your turn
    assistant: Asked.
    --- A ---
    user: ask B how far it is
    assistant:  [ask_session {"session":"<B>","question":"How far is the refactor?"}]
    result: asked <B> [B](?session=<B>) as q1; its answer arrives later as a message: keep working on what does not depend on it, or end your turn
    assistant: Asked.
    user {Session B answered (q1)}: [session <B> (B) answered q1]
      |
      | Half way: the parser is done.
      |
      | [link to it: [B](?session=<B>)]
    assistant: B is half way.
    --- B ---
    user: refactor the parser
    assistant: Refactoring. [gate {}]
    result: the gate opened
    user {Session A asks (q1)}: [session <A> (A) asks q1]
      |
      | How far is the refactor?
      |
      | [Answer with answer_session (id q1), using your tools first if it takes them: the answer goes to that session, not to the user. Then carry on with your work.]
    assistant:  [answer_session {"id":"q1","answer":"Half way: the parser is done."}]
    result: sent
    assistant: The refactor is finished.
    |}]
;;

let%expect_test
    "a session that is not loaded is loaded to answer, and so is an asker that \
     was closed meanwhile"
  =
  with_world
  @@ fun w ->
  let b_client, b =
    World.session
      w
      "B"
      [ Reply.tool_call ~id:"d1" ~name:"gate" ~arguments:"{}" ()
      ; answer_call "q1" "42."
      ; Reply.text "Answered."
      ]
  in
  let b_session = Agent.session b in
  Rpc_server.disconnect w.server b_client;
  let a_client, a =
    World.session
      w
      "A"
      [ ask_call (id b) "What is the number?"
      ; Reply.text "Asked."
      ; Reply.text "It is 42."
      ]
  in
  let a_session = Agent.session a in
  Or_error.ok_exn (Agent.prompt a "ask B for the number");
  Agent.wait_idle a;
  Rpc_server.disconnect w.server a_client;
  Eio.Promise.resolve (snd w.gate) ();
  let said session text =
    match Session.load (Session.path session) with
    | Error _ -> false
    | Ok session ->
      List.exists (Session.messages session) ~f:(function
        | Assistant a -> String.equal (Message.Assistant.text a) text
        | User _ | Tool_result _ -> false)
  in
  wait_until ~what:"both sessions to finish" (fun () ->
    said a_session "It is 42." && said b_session "Answered.");
  printf "--- A ---\n";
  World.print_transcript w a_session;
  printf "--- B ---\n";
  World.print_transcript w b_session;
  [%expect
    {|
    --- A ---
    user: ask B for the number
    assistant:  [ask_session {"session":"<B>","question":"What is the number?"}]
    result: asked <B> [B](?session=<B>) as q1; its answer arrives later as a message: keep working on what does not depend on it, or end your turn
    assistant: Asked.
    user {Session B answered (q1)}: [session <B> (B) answered q1]
      |
      | 42.
      |
      | [link to it: [B](?session=<B>)]
    assistant: It is 42.
    --- B ---
    user {Session A asks (q1)}: [session <A> (A) asks q1]
      |
      | What is the number?
      |
      | [Answer with answer_session (id q1), using your tools first if it takes them: the answer goes to that session, not to the user. Then carry on with your work.]
    assistant:  [gate {}]
    result: the gate opened
    assistant:  [answer_session {"id":"q1","answer":"42."}]
    result: sent
    assistant: Answered.
    |}]
;;

(* The second answer is there before the asker's next step, which takes it
   without a run of its own. *)
let%expect_test
    "a run that ends without answer_session answers with its last message; a \
     failed and an aborted one say so"
  =
  with_world
  @@ fun w ->
  let _, b =
    World.session
      w
      "B"
      [ Reply.text "It lives in lib/cache."
      ; Reply.error "provider down"
      ; Reply.tool_call ~id:"d1" ~name:"gate" ~arguments:"{}" ()
      ]
  in
  let _, a =
    World.session
      w
      "A"
      [ ask_call (id b) "Where does it live?"
      ; Reply.text "Asked."
      ; ask_call ~id:"c2" (id b) "And the tests?"
      ; ask_call ~id:"c3" (id b) "And the docs?"
      ; Reply.text "Asked once more."
      ; Reply.text "Enough."
      ]
  in
  Or_error.ok_exn (Agent.prompt a "ask B");
  wait_for_message ~what:"the first answer" a ~substring:"did not answer q1";
  wait_for_message ~what:"the second answer" a ~substring:"did not answer q2";
  wait_until ~what:"B to be at the gate" (at_the_gate b);
  ignore (Agent.abort b : string list);
  wait_for_message ~what:"the third answer" a ~substring:"did not answer q3";
  Agent.wait_idle b;
  World.print w "A" a;
  World.print w "B" b;
  [%expect
    {|
    --- A ---
    user: ask B
    assistant:  [ask_session {"session":"<B>","question":"Where does it live?"}]
    result: asked <B> [B](?session=<B>) as q1; its answer arrives later as a message: keep working on what does not depend on it, or end your turn
    assistant: Asked.
    user {Session B did not answer (q1)}: [session <B> (B) did not answer q1]
      |
      | Its run ended without answer_session; its last message:
      |
      | It lives in lib/cache.
      |
      | [link to it: [B](?session=<B>)]
    assistant:  [ask_session {"session":"<B>","question":"And the tests?"}]
    result: asked <B> [B](?session=<B>) as q2; its answer arrives later as a message: keep working on what does not depend on it, or end your turn
    user {Session B did not answer (q2)}: [session <B> (B) did not answer q2]
      |
      | Its run failed before it answered: provider down
      |
      | [link to it: [B](?session=<B>)]
    assistant:  [ask_session {"session":"<B>","question":"And the docs?"}]
    result: asked <B> [B](?session=<B>) as q3; its answer arrives later as a message: keep working on what does not depend on it, or end your turn
    assistant: Asked once more.
    user {Session B did not answer (q3)}: [session <B> (B) did not answer q3]
      |
      | Its run was aborted before it answered.
      |
      | [link to it: [B](?session=<B>)]
    assistant: Enough.
    --- B ---
    user {Session A asks (q1)}: [session <A> (A) asks q1]
      |
      | Where does it live?
      |
      | [Answer with answer_session (id q1), using your tools first if it takes them: the answer goes to that session, not to the user. Then carry on with your work.]
    assistant: It lives in lib/cache.
    user {Session A asks (q2)}: [session <A> (A) asks q2]
      |
      | And the tests?
      |
      | [Answer with answer_session (id q2), using your tools first if it takes them: the answer goes to that session, not to the user. Then carry on with your work.]
    assistant:  (error: provider down)
    user {Session A asks (q3)}: [session <A> (A) asks q3]
      |
      | And the docs?
      |
      | [Answer with answer_session (id q3), using your tools first if it takes them: the answer goes to that session, not to the user. Then carry on with your work.]
    assistant:  [gate {}]
    result (error): cancelled
    |}]
;;

let%expect_test
    "what cannot be asked or answered: this session, unknown ids, paths, an \
     empty question, too many open questions, questions nobody asked"
  =
  with_world
  @@ fun w ->
  let _, b =
    World.session
      w
      "B"
      [ Reply.tool_call ~id:"d1" ~name:"gate" ~arguments:"{}" ()
      ; answer_call "q9" "A guess."
      ; Reply.text "Never mind."
      ]
  in
  let _, a = World.session w "A" [] in
  let ask call session question =
    ( call
    , "ask_session"
    , Json.to_string
        (`Object [ "session", `String session; "question", `String question ]) )
  in
  World.script
    w
    a
    [ Reply.tool_calls
        [ ask "s1" (id a) "Who am I?"
        ; ask "s2" "nosuch" "Anyone?"
        ; ask "s3" (Session.path (Agent.session b)) "By path?"
        ; ask "s4" (id b) " "
        ; "s5", "answer_session", {|{"id": "q1", "answer": "Nobody asked."}|}
        ]
    ; Reply.text "None of that worked."
    ; Reply.tool_calls
        (List.init (Session_questions.max_open + 1) ~f:(fun i ->
           ask (sprintf "c%d" i) (id b) (sprintf "Question %d?" i)))
    ; Reply.text "Asked."
    ; Reply.text "One came back."
    ; Reply.text "The rest came back."
    ];
  Or_error.ok_exn (Agent.prompt a "try what cannot work");
  Agent.wait_idle a;
  Or_error.ok_exn (Agent.prompt a "ask B a lot");
  wait_until ~what:"B to be at the gate" (at_the_gate b);
  Agent.wait_idle a;
  World.print w "A" a;
  [%expect
    {|
    --- A ---
    user: try what cannot work
    assistant:  [ask_session {"session":"<A>","question":"Who am I?"}] [ask_session {"session":"nosuch","question":"Anyone?"}] [ask_session {"session":"$DIR/sessions/<stamp>_<B>.jsonl","question":"By path?"}] [ask_session {"session":"<B>","question":" "}] [answer_session {"id": "q1", "answer": "Nobody asked."}]
    result (error): that is this session: its conversation is your own context, so answer from it
    result (error): no session "nosuch"; action search of the sessions tool finds sessions and their ids
    result (error): "$DIR/sessions/<stamp>_<B>.jsonl" is a path: give the session's id (action search of the sessions tool finds it)
    result (error): question is empty: say what you want to know
    result (error): no question "q1" is open: no session waits for an answer of this one
    assistant: None of that worked.
    user: ask B a lot
    assistant:  [ask_session {"session":"<B>","question":"Question 0?"}] [ask_session {"session":"<B>","question":"Question 1?"}] [ask_session {"session":"<B>","question":"Question 2?"}] [ask_session {"session":"<B>","question":"Question 3?"}] [ask_session {"session":"<B>","question":"Question 4?"}]
    result: asked <B> [B](?session=<B>) as q1; its answer arrives later as a message: keep working on what does not depend on it, or end your turn
    result: asked <B> [B](?session=<B>) as q2; its answer arrives later as a message: keep working on what does not depend on it, or end your turn
    result: asked <B> [B](?session=<B>) as q3; its answer arrives later as a message: keep working on what does not depend on it, or end your turn
    result: asked <B> [B](?session=<B>) as q4; its answer arrives later as a message: keep working on what does not depend on it, or end your turn
    result (error): <B> was not asked: 4 questions of this session are still open (q1, q2, q3, q4): wait for their answers, which arrive as messages
    assistant: Asked.
    |}];
  Eio.Promise.resolve (snd w.gate) ();
  wait_for_message ~what:"the last answer" a ~substring:"did not answer q4";
  Agent.wait_idle b;
  World.print w "B" b;
  printf "--- A's answers ---\n";
  List.iter (Agent.messages a) ~f:(function
    | User { origin = Some { source = Some source; _ }; _ } ->
      print_endline (World.named w (Injected.Source.title source))
    | User _ | Assistant _ | Tool_result _ -> ());
  [%expect
    {|
    --- B ---
    user {Session A asks (q1)}: [session <A> (A) asks q1]
      |
      | Question 0?
      |
      | [Answer with answer_session (id q1), using your tools first if it takes them: the answer goes to that session, not to the user. Then carry on with your work.]
    assistant:  [gate {}]
    result: the gate opened
    user {Session A asks (q2)}: [session <A> (A) asks q2]
      |
      | Question 1?
      |
      | [Answer with answer_session (id q2), using your tools first if it takes them: the answer goes to that session, not to the user. Then carry on with your work.]
    user {Session A asks (q3)}: [session <A> (A) asks q3]
      |
      | Question 2?
      |
      | [Answer with answer_session (id q3), using your tools first if it takes them: the answer goes to that session, not to the user. Then carry on with your work.]
    user {Session A asks (q4)}: [session <A> (A) asks q4]
      |
      | Question 3?
      |
      | [Answer with answer_session (id q4), using your tools first if it takes them: the answer goes to that session, not to the user. Then carry on with your work.]
    assistant:  [answer_session {"id":"q9","answer":"A guess."}]
    result (error): no question "q9" is open; open: q1, q2, q3, q4
    assistant: Never mind.
    --- A's answers ---
    Session B did not answer (q1)
    Session B did not answer (q2)
    Session B did not answer (q3)
    Session B did not answer (q4)
    |}]
;;

let%expect_test
    "without a server nothing is asked, a session that cannot be woken is not \
     asked, and an answer nobody can take is dropped"
  =
  let party id = { Session_questions.Party.id; name = None } in
  let show questions =
    printf
      !"open: %{sexp: Session_questions.Question.t list}, mail for b: %b, for \
        a: %b\n"
      (Session_questions.asked questions ~session:"b")
      (Session_questions.has_mail questions ~session:"b")
      (Session_questions.has_mail questions ~session:"a")
  in
  let ask questions =
    Session_questions.ask
      questions
      ~asker:(party "a")
      ~target:(party "b")
      ~question:"Well?"
    |> Or_error.map ~f:(fun (q : Session_questions.Question.t) -> q.id)
  in
  let questions = Session_questions.create () in
  print_s [%sexp (ask questions : string Or_error.t)];
  show questions;
  Session_questions.set_wake questions (fun ~session ->
    if String.equal session "b"
    then Ok ()
    else Or_error.errorf "no session %S" session);
  print_s [%sexp (ask questions : string Or_error.t)];
  show questions;
  Out_channel.flush stdout;
  print_s
    [%sexp
      (Session_questions.answer questions ~session:"b" ~id:"q2" "Fine."
       : unit Or_error.t)];
  show questions;
  Session_questions.set_wake questions (fun ~session:_ ->
    Or_error.error_string "its file is gone");
  print_s [%sexp (ask questions : string Or_error.t)];
  show questions;
  [%expect
    {|
    (Error
     "sessions cannot reach each other in this mode of prigh: read that session with the sessions tool instead")
    open: (), mail for b: false, for a: false
    (Ok q2)
    open: (((id q2) (asker ((id a) (name ()))) (target ((id b) (name ())))
      (question Well?))), mail for b: true, for a: false
    prigh: the answer to q2 of session a is dropped: no session "a"
    (Ok ())
    open: (), mail for b: true, for a: false
    (Error "its file is gone")
    open: (), mail for b: true, for a: false
    |}]
;;

let%expect_test "subagents neither ask nor answer other sessions" =
  List.iter [ "ask_session"; "answer_session"; "sessions" ] ~f:(fun name ->
    printf
      "%s: as a subagent: %s\n"
      name
      (Option.value (Tools.unavailable ~depth:1 name) ~default:"available"));
  [%expect
    {|
    ask_session: as a subagent: sessions ask and answer each other through the main agent, and you are a subagent: read the other session with the sessions tool, or put the question in your report
    answer_session: as a subagent: sessions ask and answer each other through the main agent, and you are a subagent: read the other session with the sessions tool, or put the question in your report
    sessions: as a subagent: available
    |}]
;;

let%expect_test
    "delegation creates a switchable session with independent settings"
  =
  with_world ~children:(fun _ ->
    [ Reply.tool_call
        ~id:"status"
        ~name:"session_status"
        ~arguments:{|{"status":"blocked","reason":"Need input"}|}
        ()
    ; Reply.text "Child report"
    ])
  @@ fun w ->
  let client, parent =
    World.session
      w
      "Parent"
      [ Reply.tool_call
          ~id:"catalogue"
          ~name:"subagent_models"
          ~arguments:"{}"
          ()
      ; Reply.tool_call
          ~id:"spawn"
          ~name:"subagent"
          ~arguments:{|{"task":"Check this","name":"Review"}|}
          ()
      ; Reply.text "Waiting"
      ; Reply.text "Received"
      ]
  in
  Or_error.ok_exn (Agent.prompt parent "delegate");
  wait_for_message ~what:"report" parent ~substring:"Child report";
  let service = Option.value_exn (Session_questions.service w.questions) in
  let current = (Agent.state parent).model in
  let option =
    Json.to_string
      (`Object
          [ "engine", `String "harness"
          ; "model", `String (Model.key current)
          ; ( "thinking"
            , `Array
                (List.map (Model.thinking_options current) ~f:(fun v ->
                   `String (Thinking.to_string v))) )
          ])
  in
  printf
    "catalogue matches the validator: %b\n"
    (List.exists (Agent.messages parent) ~f:(function
       | Tool_result r ->
         String.equal r.tool_name "subagent_models"
         && String.is_substring r.text ~substring:option
       | _ -> false));
  let child = List.nth_exn (service.family (id parent)) 1 in
  printf
    "%s: %s (%s)\n"
    child.name
    (Session_tree.Status.label child.work.status)
    child.work.reason;
  let rpc meth params =
    Rpc_server.handle
      w.server
      client
      (`Object
          [ "id", `String "r"
          ; "method", `String meth
          ; "params", `Object params
          ])
    |> Json.to_string
  in
  printf
    "hidden: %b\n"
    (not (String.is_substring (rpc "list_sessions" []) ~substring:child.id));
  printf
    "reject hide on parent: %b\n"
    (String.is_substring
       (rpc "set_hidden" [ "hidden", `True ])
       ~substring:"Open a child session");
  Agent.report_status parent Working "Checking CI";
  printf
    "sidebar status: %b\n"
    (String.is_substring
       (rpc "list_sessions" [])
       ~substring:{|"work_status":"Partially blocked"|});
  ignore (rpc "switch_session" [ "path", `String child.id ] : string);
  let agent = Rpc_server.agent_of_client w.server client in
  let visibility hidden =
    ignore (rpc "set_hidden" [ "hidden", hidden ] : string);
    let saved =
      Or_error.ok_exn (Session.load (Session.path (Agent.session agent)))
    in
    printf
      "listed: %b, searchable: %b, persisted visible: %b, linked: %b\n"
      (String.is_substring (rpc "list_sessions" []) ~substring:child.id)
      (String.is_substring
         (rpc "search_sessions" [ "query", `String "Child report" ])
         ~substring:(sprintf {|"id":"%s"|} child.id))
      (Session_tree.visible (Session.work saved))
      (Option.equal String.equal (Session.node saved).parent (Some (id parent)))
  in
  visibility `False;
  visibility `True;
  let finish target = rpc "subagent_finish" [ "id", `String target ] in
  printf
    "reject parent: %b\n"
    (String.is_substring (finish (id parent)) ~substring:"direct child");
  ignore (rpc "switch_session" [ "path", `String (id parent) ] : string);
  Agent.report_status agent Partially_blocked "Still working";
  printf
    "reject active: %b\n"
    (String.is_substring (finish child.id) ~substring:"Wait for the child");
  Agent.report_status agent Blocked "Need input";
  Session_questions.set_wake w.questions (fun ~session:_ -> Ok ());
  Or_error.ok_exn
    (Session_questions.send
       w.questions
       ~from:{ Session_questions.Party.id = id parent; name = None }
       ~session:child.id
       ~text:"Queued");
  let rejected =
    String.is_substring (finish child.id) ~substring:"Wait for the child"
  in
  printf
    "reject queued: %b, mail kept: %b\n"
    rejected
    (Session_questions.has_mail w.questions ~session:child.id);
  ignore
    (Session_questions.take_mail w.questions ~session:child.id : Message.t list);
  for _ = 1 to 2 do
    printf
      "finished: %b\n"
      (String.is_substring (finish child.id) ~substring:{|"result":{}|})
  done;
  printf
    "sidebar cleared: %b\n"
    (not
       (String.is_substring
          (rpc "list_sessions" [])
          ~substring:"Partially blocked"));
  ignore (rpc "switch_session" [ "path", `String child.id ] : string);
  let original = Model.key (Agent.state parent).model in
  let model =
    List.find_exn Model.all ~f:(fun m ->
      not (String.equal (Model.key m) original))
  in
  ignore (rpc "set_model" [ "model", `String (Model.key model) ] : string);
  let restored =
    Or_error.ok_exn (Session.load (Session.path (Agent.session agent)))
  in
  printf
    "opened: %b, linked: %b, persisted: %b, parent unchanged: %b\n"
    (String.equal (id agent) child.id)
    (Option.equal
       String.equal
       (Session.node restored).parent
       (Some (id parent)))
    (Option.exists (Session.model restored) ~f:(fun (key, _) ->
       String.equal key (Model.key model)))
    (String.equal (Model.key (Agent.state parent).model) original);
  [%expect
    {|
    catalogue matches the validator: true
    Review: Blocked (Need input)
    hidden: true
    reject hide on parent: true
    sidebar status: true
    listed: true, searchable: true, persisted visible: true, linked: true
    listed: false, searchable: false, persisted visible: false, linked: true
    reject parent: true
    reject active: true
    reject queued: true, mail kept: true
    finished: true
    finished: true
    sidebar cleared: true
    opened: true, linked: true, persisted: true, parent unchanged: true
    |}]
;;

let%expect_test "only active work and mixed blockers propagate to the sidebar" =
  let open Session_tree.Status in
  let children = function
    | "root" -> String.Set.of_list [ "a"; "b" ]
    | "a" -> String.Set.singleton "leaf"
    | _ -> String.Set.empty
  in
  let show own a b leaf =
    let status = function
      | "a" -> a
      | "b" -> b
      | _ -> leaf
    in
    Session_tree.sidebar_status ~children ~status ~id:"root" own
    |> label
    |> print_endline
  in
  show Done Done Done Working;
  show Done Done Done Partially_blocked;
  show Done Blocked Working Done;
  show Done Done Working Blocked;
  show Done Blocked Blocked Done;
  show Blocked Done Done Done;
  show Blocked Working Done Done;
  show Working Done Done Blocked;
  show Done Done Done Done;
  [%expect
    {|
    Working
    Partially blocked
    Partially blocked
    Partially blocked
    Done
    Blocked
    Partially blocked
    Partially blocked
    Done
    |}]
;;

let%expect_test "restored delegation stops at a fork and keeps Activity local" =
  with_world
  @@ fun w ->
  let saved ?parent ?(delegated = false) name =
    let s =
      Session.create
        ~dir:(World.sessions_dir w.sandbox)
        ~cwd:w.sandbox.dir
        ?parent
        ()
    in
    ignore (Session.append_message s (Message.user name) : Session.Entry.t);
    ignore (Session.set_name s ~name : Session.Entry.t);
    Session.set_work s { Session_tree.idle with delegated };
    Session.id s
  in
  let original = saved "Original" in
  let root = saved ~parent:original "Fork" in
  let parent = saved ~parent:root ~delegated:true "dave" in
  let child = saved ~parent ~delegated:true "jane" in
  Rpc_server.restore_resumes w.server;
  let client = Rpc_server.connect w.server ~send:ignore in
  let state =
    Rpc_server.handle
      w.server
      client
      (`Object
          [ "id", `String "r"
          ; "method", `String "switch_session"
          ; "params", `Object [ "path", `String child ]
          ])
    |> Json.member_exn "result"
    |> Json.member_exn "state"
  in
  List.iter [ "session_ancestors"; "session_tree" ] ~f:(fun field ->
    let names =
      Json.member_exn field state
      |> Json.list_exn
      |> List.map ~f:(fun node ->
        Json.member_exn "name" node |> Json.string_exn)
    in
    printf "%s: %s\n" field (String.concat ~sep:" / " names));
  [%expect
    {|
    session_ancestors: Fork / dave
    session_tree: jane / dave
    |}]
;;

let%expect_test "finish a saved child without opening it, then resume it" =
  with_world ~children:(fun _ ->
    [ Reply.tool_call ~id:"gate" ~name:"gate" ~arguments:"{}" ()
    ; Reply.text "Resumed"
    ])
  @@ fun w ->
  let _, parent = World.session w "Parent" [] in
  let child =
    Session.create
      ~dir:(World.sessions_dir w.sandbox)
      ~cwd:w.sandbox.dir
      ~parent:(id parent)
      ()
  in
  let child_id = Session.id child in
  ignore (Session.append_message child (Message.user "Task") : Session.Entry.t);
  Session.set_work
    child
    { Session_tree.idle with
      delegated = true
    ; status = Blocked
    ; reason = "Waiting"
    };
  Rpc_server.restore_resumes w.server;
  World.script
    w
    parent
    [ Reply.tool_call
        ~id:"finish"
        ~name:"subagent_finish"
        ~arguments:(sprintf {|{"id":"%s"}|} child_id)
        ()
    ; Reply.text "Finished"
    ; Reply.text "Received"
    ];
  Or_error.ok_exn (Agent.prompt parent "Finish");
  Agent.wait_idle parent;
  let saved = Session.load (Session.path child) |> Or_error.ok_exn in
  let service = Option.value_exn (Session_questions.service w.questions) in
  let node = List.nth_exn (service.family (id parent)) 1 in
  printf
    "%s %S, saved: %b, messages: %d, opened: %b\n"
    (Session_tree.Status.label node.work.status)
    node.work.reason
    (Session_tree.equal node.work (Session.work saved))
    (List.length (Session.messages saved))
    (Hashtbl.mem w.scripts child_id);
  Or_error.ok_exn
    (Session_questions.send
       w.questions
       ~from:{ Session_questions.Party.id = id parent; name = None }
       ~session:child_id
       ~text:"Resume");
  let client = Rpc_server.connect w.server ~send:ignore in
  ignore
    (Rpc_server.handle
       w.server
       client
       (`Object
           [ "id", `String "r"
           ; "method", `String "switch_session"
           ; "params", `Object [ "path", `String child_id ]
           ])
     : Json.t);
  let agent = Rpc_server.agent_of_client w.server client in
  wait_until ~what:"child running" (at_the_gate agent);
  Agent.report_status agent Blocked "Waiting for tool";
  printf
    "reject running: %b\n"
    (Result.is_error (service.finish ~parent:(id parent) child_id));
  Eio.Promise.resolve (snd w.gate) ();
  wait_for_message ~what:"resumed child" parent ~substring:"Resumed";
  [%expect
    {|
    Done "", saved: true, messages: 1, opened: false
    reject running: true
    |}]
;;

let%expect_test "failed wake rolls back the exact message" =
  let q = Session_questions.create () in
  let from = { Session_questions.Party.id = "parent"; name = None } in
  Session_questions.set_wake q (fun ~session:_ ->
    Or_error.error_string "offline");
  let sent = Session_questions.send q ~from ~session:"child" ~text:"old" in
  printf
    "failed: %b, queued: %b\n"
    (Result.is_error sent)
    (Session_questions.has_mail q ~session:"child");
  [%expect {| failed: true, queued: false |}]
;;

let%expect_test
    "recovery resumes unfinished work once and leaves blocked and done \
     sessions alone"
  =
  with_world
  @@ fun w ->
  let saved status =
    let s =
      Session.create ~dir:(World.sessions_dir w.sandbox) ~cwd:w.sandbox.dir ()
    in
    ignore
      (Session.append_message s (Message.user "old task") : Session.Entry.t);
    Session.set_work s { Session_tree.idle with status; reason = "progress" };
    Hashtbl.set
      w.scripts
      ~key:(Session.id s)
      ~data:(Faux_provider.create [ Reply.text "Resumed" ]);
    s
  in
  let working = saved Working in
  let partial = saved Partially_blocked in
  let blocked = saved Blocked in
  let done_ = saved Done in
  let client = Rpc_server.connect w.server ~send:ignore in
  ignore
    (Rpc_server.handle
       w.server
       client
       (`Object
           [ "id", `String "r"
           ; "method", `String "switch_session"
           ; "params", `Object [ "path", `String (Session.id working) ]
           ])
     : Json.t);
  let load s = Or_error.ok_exn (Session.load (Session.path s)) in
  Rpc_server.restore_resumes w.server;
  wait_until ~what:"recovery" (fun () ->
    List.for_all [ working; partial ] ~f:(fun s ->
      Session_tree.Status.equal (Session.work (load s)).status Done));
  Rpc_server.restore_resumes w.server;
  List.iter [ working; partial; blocked; done_ ] ~f:(fun s ->
    let s = load s in
    printf
      "%s: %d messages\n"
      (Session_tree.Status.label (Session.work s).status)
      (List.length (Session.messages s)));
  [%expect
    {|
    Done: 3 messages
    Done: 3 messages
    Blocked: 1 messages
    Done: 1 messages
    |}]
;;

let%expect_test "delegation through three generations uses the same factory" =
  let delegate name =
    Reply.tool_call
      ~id:"spawn"
      ~name:"subagent"
      ~arguments:(sprintf {|{"task":"Next","name":"%s"}|} name)
      ()
  in
  let children s =
    let steps =
      match Session.name s with
      | Some "First" -> [ delegate "Second" ]
      | Some "Second" -> [ delegate "Third" ]
      | _ -> []
    in
    steps @ List.init 8 ~f:(fun _ -> Reply.text "Report")
  in
  with_world ~children
  @@ fun w ->
  let _, root =
    World.session
      w
      "Root"
      (delegate "First" :: List.init 10 ~f:(fun _ -> Reply.text "OK"))
  in
  Or_error.ok_exn (Agent.prompt root "delegate");
  Rpc_server.wait_idle w.server;
  let service = Option.value_exn (Session_questions.service w.questions) in
  let rec show id =
    let nodes = service.family id in
    let self = List.hd_exn nodes in
    print_endline self.name;
    List.iter nodes ~f:(fun n ->
      if Option.equal String.equal n.parent (Some id) then show n.id)
  in
  show (id root);
  [%expect
    {|
    Root
    First
    Second
    Third
    |}]
;;
