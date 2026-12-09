open! Core
open! Prigh
open Tool_test_helpers

(* An engine that answers every run with one scripted reply, printing what it
   was given. *)
module Scripted = struct
  type t = { reply : string }

  let engine = Engine_id.Composer

  let capabilities (_ : t) =
    { Capabilities.harness with
      fork = By_handoff
    ; rewind = Unsupported
    ; compact = Auto_only
    ; subagents = Observe
    }
  ;;

  let models _ = None
  let context _ = None, None

  let run_turn
        t
        (services : Engine_intf.Services.t)
        ~cancel:_
        (input : Engine_intf.Turn.Input.t)
    =
    let text m =
      match (m : Message.t) with
      | User u -> Message.User.body u
      | Assistant a -> Message.Assistant.text a
      | Tool_result r -> r.text
    in
    print_s
      [%message
        "run_turn"
          ~context:(List.map input.context ~f:text : string list)
          ~prompts:(List.map input.prompts ~f:text : string list)
          ~chat:(input.chat : bool)];
    services.notice "scripted engine at work";
    let reply =
      Message.Assistant
        { content = [ Text t.reply ]
        ; stop_reason = End_turn
        ; usage = { input = 3; output = 2; cache_read = 0 }
        ; model = "scripted/model"
        ; account = None
        }
    in
    services.emit (Message_start reply);
    services.emit (Message_end reply);
    [ reply ]
  ;;
end

let with_agent ?runner f =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let agent =
    Agent.create
      ~env:t.env
      ~sw
      ~provider:(Faux_provider.create [])
      ~tools:[]
      ~sessions_dir:(Filename.concat t.dir "sessions")
      ~home:t.dir
      ?runner
      ~cwd:t.dir
      ()
  in
  Agent.subscribe agent ~f:(function
    | Loop (Message_end (Assistant a)) ->
      print_endline ("assistant: " ^ Message.Assistant.text a)
    | Notice n -> print_endline ("notice: " ^ n)
    | State_changed s ->
      printf "state: running=%b messages=%d\n" s.running s.message_count
    | _ -> ());
  f agent
;;

let print_engine agent =
  print_s
    [%message
      ""
        ~engine:(Agent.engine agent : Engine_id.t)
        ~capabilities:(Agent.capabilities agent : Capabilities.t)]
;;

let%expect_test "an agent's runs go to its runner" =
  let runner = Runner.create (module Scripted) { reply = "done it" } in
  with_agent ~runner
  @@ fun agent ->
  print_engine agent;
  [%expect
    {|
    ((engine Composer)
     (capabilities
      ((fork By_handoff) (rewind Unsupported) (context_edit true)
       (compact Auto_only) (steer In_run) (plan_mode true) (btw true)
       (subagents Observe) (model_fallback true) (images true) (ask_user true))))
    |}];
  Or_error.ok_exn (Agent.prompt agent "first");
  Agent.wait_idle agent;
  Or_error.ok_exn (Agent.prompt agent "second");
  Agent.wait_idle agent;
  print_s [%sexp ((Agent.state agent).message_count : int)];
  [%expect
    {|
    state: running=true messages=0
    (run_turn (context ()) (prompts (first)) (chat false))
    notice: scripted engine at work
    assistant: done it
    state: running=false messages=2
    state: running=true messages=2
    (run_turn (context (first "done it")) (prompts (second)) (chat false))
    notice: scripted engine at work
    assistant: done it
    state: running=false messages=4
    4
    |}]
;;

let%expect_test "without a runner, the agent is the harness" =
  with_agent
  @@ fun agent ->
  print_engine agent;
  [%expect
    {|
    ((engine Harness)
     (capabilities
      ((fork Native) (rewind Native) (context_edit true) (compact Native)
       (steer In_run) (plan_mode true) (btw true) (subagents Full)
       (model_fallback true) (images true) (ask_user true))))
    |}]
;;

(* An external engine that prints the tools it is given, then calls
   [reply_to_comment] and [computer] as an MCP client would. *)
module Tool_lister = struct
  type t = { mutable call_computer : bool }

  let engine = Scripted.engine
  let capabilities (_ : t) = Scripted.capabilities { reply = "" }
  let models (_ : t) = None
  let context (_ : t) = None, None

  let run_turn
        t
        (services : Engine_intf.Services.t)
        ~cancel:_
        (input : Engine_intf.Turn.Input.t)
    =
    printf
      "chat=%b tools: %s\n"
      input.chat
      (String.concat ~sep:" " (List.map services.tools ~f:Tool.name));
    let context = Tool.Context.create ~env:services.env ~cwd:services.cwd () in
    let call name args =
      let tool =
        List.find_exn services.tools ~f:(fun t ->
          String.equal (Tool.name t) name)
      in
      let args = Jsonaf.parse args |> Or_error.ok_exn in
      let (result : Tool_result.t) =
        match services.approve context tool args with
        | Some refusal -> Tool_refusal.to_result refusal
        | None -> tool.run context args
      in
      printf "  %s -> %s\n" name result.text
    in
    call Tool_review_reply.name {|{"id":"c1","text":"done"}|};
    if t.call_computer then call Tool_computer.name {|{"action":"screenshot"}|};
    []
  ;;
end

let%expect_test
    "an external engine keeps its tools: those that do not apply refuse"
  =
  let lister = { Tool_lister.call_computer = false } in
  let runner = Runner.create (module Tool_lister) lister in
  with_agent ~runner
  @@ fun agent ->
  let host computer =
    { Agent.Host.id = "h"
    ; name = "desk"
    ; cwd = "/"
    ; session_id = None
    ; session_name = None
    ; home = None
    ; exec_input = true
    ; git_location = false
    ; computer
    }
  in
  let screen : Computer_info.t =
    { backend = "fake"
    ; detail = None
    ; platform = "linux"
    ; output = None
    ; width = 1280
    ; height = 720
    ; scale = 1.0
    ; scaled_width = 1280
    ; scaled_height = 720
    ; monitors = []
    }
  in
  let turn () =
    Or_error.ok_exn (Agent.prompt agent "go");
    Agent.wait_idle agent
  in
  turn ();
  Agent.set_hosts agent [ host (Some screen) ];
  ignore
    (Or_error.ok_exn (Agent.set_active_host agent "h" ~cwd:None)
     : Dir_change.Outcome.t);
  turn ();
  Agent.set_hosts agent [ host None ];
  lister.call_computer <- true;
  turn ();
  Agent.set_mode agent ~chat:true;
  turn ();
  [%expect
    {|
    state: running=true messages=0
    chat=false tools: reply_to_comment goal_complete
      reply_to_comment -> the user has made no review comments in this session, so there is nothing to reply to: answer in your message instead
    state: running=false messages=1
    state: running=false messages=1
    notice: tools now run on desk in /
    state: running=false messages=1
    state: running=true messages=1
    chat=false tools: computer reply_to_comment goal_complete
      reply_to_comment -> the user has made no review comments in this session, so there is nothing to reply to: answer in your message instead
    state: running=false messages=2
    state: running=false messages=2
    state: running=true messages=2
    chat=false tools: computer reply_to_comment goal_complete
      reply_to_comment -> the user has made no review comments in this session, so there is nothing to reply to: answer in your message instead
      computer -> computer use is off on this tool host: start it with -computer (prigh tool-host -computer, prigh desktop -computer, or programs.prigh.desktop .computerUse in Home Manager)
    state: running=false messages=3
    state: running=false messages=3
    state: running=true messages=3
    chat=true tools: computer reply_to_comment goal_complete
      reply_to_comment -> reply_to_comment is not available: this is a chat (chat mode), with no access to any machine. Answer without it; only the user can leave chat mode.
      computer -> computer is not available: this is a chat (chat mode), with no access to any machine. Answer without it; only the user can leave chat mode.
    state: running=false messages=4
    |}]
;;
