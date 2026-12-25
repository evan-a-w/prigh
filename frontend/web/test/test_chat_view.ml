open! Core
open Prigh_web

let assistant
      ?(stop = {|{"type":"end_turn"}|})
      ?(usage = {|{"input":0,"output":0,"cache_read":0}|})
      content
  =
  sprintf
    {|{"role":"assistant","content":[%s],"stop_reason":%s,"usage":%s,"model":"claude-opus-5-5"}|}
    (String.concat ~sep:"," content)
    stop
    usage
;;

let update ?stop content =
  sprintf
    {|{"event":"message_update","partial":%s,"delta":{"type":"text_delta","text":""}}|}
    (assistant ?stop content)
;;

let message_end ?stop ?usage content =
  sprintf
    {|{"event":"message_end","message":%s}|}
    (assistant ?stop ?usage content)
;;

let text s = sprintf {|{"type":"text","text":%S}|} s
let thinking s = sprintf {|{"type":"thinking","text":%S}|} s

let%expect_test
    "a reply as it streams: waiting, thinking live, text with open spans"
  =
  let chat = Chat_harness.chat ~running:true [ update [] ] in
  Chat_harness.show chat;
  [%expect
    {|
    <div class="entries">
      <div class="assistant msg streaming">
        <div class="pending">
          <span aria-hidden="true" class="lamp"> </span>
          <span class="label"> Waiting for the model… </span>
          <span class="stop-hint">
            <kbd data-slot="kbd"
                 class="[&_svg:not([class*='size-'])]:size-3 bg-muted dark:in-data-[slot=tooltip-content]:bg-background/10 font-medium font-sans gap-1 h-5 in-data-[slot=tooltip-content]:bg-background/20 in-data-[slot=tooltip-content]:text-background inline-flex items-center justify-center min-w-5 pointer-events-none px-1 rounded-sm select-none text-muted-foreground text-xs w-fit"> Esc </kbd>
             to stop
          </span>
        </div>
      </div>
    </div>
    |}];
  let chat =
    Chat_harness.apply
      chat
      (update [ thinking "Let me look.\nFirst the **files**." ])
  in
  Chat_harness.show chat;
  [%expect
    {|
    <div class="entries">
      <div class="assistant msg streaming">
        <div class="live thinking">
          <div class="thinking-head">
            <span aria-hidden="true" class="lamp"> </span>
            <span class="label"> Thinking… </span>
          </div>
          <div class="thinking-text"> Let me look.
    First the **files**. </div>
        </div>
      </div>
    </div>
    |}];
  let chat =
    Chat_harness.apply
      chat
      (update
         [ thinking "Let me look.\nFirst the **files**."
         ; text "Here **is the `pla"
         ])
  in
  Chat_harness.show ~selector:".msg.assistant" chat;
  [%expect
    {|
    <div class="assistant msg streaming">
      <details class="thinking">
        <summary>
          <span class="label"> Thought </span>
          <span class="preview"> Let me look. </span>
        </summary>
        <div class="thinking-text">
          <div class="markdown">
            <div class="md-part">
              <p dir="auto">
                Let me look.
                <br/>
                First the
                <strong> files </strong>
                .
              </p>
            </div>
          </div>
        </div>
      </details>
      <div class="markdown">
        <div class="md-part">
          <p dir="auto">
            Here
            <strong>
              is the
              <code> pla </code>
            </strong>
          </p>
        </div>
      </div>
    </div>
    |}];
  Chat_harness.show
    ~selector:".msg.assistant"
    (Chat_harness.apply
       chat
       (message_end
          ~usage:{|{"input":57200,"output":345,"cache_read":56000}|}
          [ thinking "Let me look.\nFirst the **files**."
          ; text "Here **is the `plan`**."
          ]));
  [%expect
    {|
    <div class="assistant msg">
      <details class="thinking">
        <summary>
          <span class="label"> Thought </span>
          <span class="preview"> Let me look. </span>
        </summary>
        <div class="thinking-text">
          <div class="markdown">
            <div class="md-part">
              <p dir="auto">
                Let me look.
                <br/>
                First the
                <strong> files </strong>
                .
              </p>
            </div>
          </div>
        </div>
      </details>
      <div class="markdown">
        <div class="md-part">
          <p dir="auto">
            Here
            <strong>
              is the
              <code> plan </code>
            </strong>
            .
          </p>
        </div>
      </div>
      <div class="meta">
        <span> Claude Opus 5 5 </span>
        <span> 57.2k in </span>
        <span> 56.0k cached </span>
        <span> 345 out </span>
      </div>
    </div>
    |}]
;;

let%expect_test "how a reply stopped: error, interrupted, length" =
  Chat_harness.show
    (Chat_harness.chat
       [ message_end
           ~stop:
             {|{"type":"error","message":"429 rate limited: try again in 20s"}|}
           []
       ; message_end ~stop:{|{"type":"aborted"}|} [ text "I was saying" ]
       ; message_end ~stop:{|{"type":"length"}|} [ text "A long" ]
       ]);
  [%expect
    {|
    <div class="entries">
      <div data-entry="0" class="assistant msg">
        <div data-slot="alert"
             class="*:[svg:not([class*='size-'])]:size-4 *:[svg]:row-span-2 *:[svg]:text-current *:[svg]:translate-y-0.5 *:data-[slot=alert-description]:text-destructive/90 bg-card border error flex flex-col gap-1 group/alert has-[>svg]:gap-x-2 has-[>svg]:grid-cols-[auto_1fr] has-data-[slot=alert-action]:pr-18 has-data-[slot=alert-action]:relative loon px-3.5 py-2.5 relative rounded-lg stop text-destructive text-left text-sm w-full">
          <span class="title"> The model returned an error </span>
          <div class="detail"> 429 rate limited: try again in 20s </div>
          <span class="hint"> Send a message to retry, or switch model. </span>
        </div>
      </div>
      <div class="assistant msg">
        <div class="markdown">
          <div class="md-part">
            <p dir="auto"> I was saying </p>
          </div>
        </div>
        <div class="aborted stop">
          <span aria-hidden="true" class="mark stopped">
            <icon class="square"> </icon>
          </span>
          Interrupted
        </div>
      </div>
      <div class="assistant msg">
        <div class="markdown">
          <div class="md-part">
            <p dir="auto"> A long </p>
          </div>
        </div>
        <div class="length stop">
          <span aria-hidden="true" class="mark warn">
            <icon class="warning"> </icon>
          </span>
          Stopped at the output token limit: ask it to continue.
        </div>
      </div>
    </div>
    |}]
;;

let%expect_test
    "times: under user messages and in replies' footers; days marked where \
     they change"
  =
  let user ?at text =
    sprintf
      {|{"event":"message_start","message":{"role":"user","text":%S%s}}|}
      text
      (Option.value_map at ~default:"" ~f:(sprintf {|,"at":%s|}))
  in
  let reply ?(stop = {|{"type":"end_turn"}|}) ~at content =
    sprintf
      {|{"event":"message_end","message":{"role":"assistant","content":[%s],"stop_reason":%s,"usage":{"input":1200,"output":40,"cache_read":0},"model":"m","at":%s}}|}
      (String.concat ~sep:"," content)
      stop
      at
  in
  (* Read on Monday 5 October 2026 at 15:00, two hours ahead of UTC. Times
     are strings: under js_of_ocaml an [int] has 32 bits. *)
  let chat =
    Chat_harness.chat
      [ user ~at:"1767218340000" "New year's eve" (* 2025-12-31 21:59Z *)
      ; reply ~at:"1767225660000" [ text "Happy new year" ]
        (* 2026-01-01 00:01Z *)
      ; user "Written before sessions kept times"
      ; user ~at:"1791021600000" "Saturday" (* 2026-10-03 10:00Z *)
      ; reply
          ~stop:{|{"type":"tool_use"}|}
          ~at:"1791147600000" (* 2026-10-04 21:00Z: 23:00 local *)
          [ text "Working late" ]
      ; reply ~at:"1791153000000" [ text "Past midnight" ] (* 00:30 local *)
      ; reply
          ~stop:{|{"type":"aborted"}|}
          ~at:"1791205170000" (* 14:59:30 local *)
          [ text "Stopped" ]
      ]
  in
  Chat_harness.text chat;
  [%expect
    {| New year's eve 31 Dec 2025 23:59 Thu 1 Jan Happy new year m 1.2k in 40 out 1 Jan 02:01 Written before sessions kept times Sat 3 Oct Saturday 3 Oct 12:00 Yesterday Working late Today Past midnight m 1.2k in 40 out 00:30 Stopped ■ Interrupted 14:59 |}];
  Chat_harness.show ~selector:".msg.user" chat;
  [%expect
    {|
    <div data-entry="0" class="msg user">
      <div dir="auto" class="bubble"> New year's eve </div>
      <time title="Wednesday 31 December 2025, 23:59:00" datetime="2025-12-31T21:59:00Z" class="time"> 31 Dec 2025 23:59 </time>
    </div>
    <div data-entry="2" class="msg user">
      <div dir="auto" class="bubble"> Written before sessions kept times </div>
    </div>
    <div data-entry="3" class="msg user">
      <div dir="auto" class="bubble"> Saturday </div>
      <time title="Saturday 3 October 2026, 12:00:00" datetime="2026-10-03T10:00:00Z" class="time"> 3 Oct 12:00 </time>
    </div>
    |}];
  Chat_harness.show ~selector:".meta" chat;
  [%expect
    {|
    <div class="meta">
      <span> m </span>
      <span> 1.2k in </span>
      <span> 40 out </span>
      <time title="Thursday 1 January 2026, 02:01:00" datetime="2026-01-01T00:01:00Z" class="time"> 1 Jan 02:01 </time>
    </div>
    <div class="meta">
      <span> m </span>
      <span> 1.2k in </span>
      <span> 40 out </span>
      <time title="Monday 5 October 2026, 00:30:00" datetime="2026-10-04T22:30:00Z" class="time"> 00:30 </time>
    </div>
    <div class="meta">
      <time title="Monday 5 October 2026, 14:59:30" datetime="2026-10-05T12:59:30Z" class="time"> 14:59 </time>
    </div>
    |}];
  Chat_harness.show ~selector:".day-sep" chat;
  [%expect
    {|
    <div @key=day1 role="separator" class="day-sep">
      <span> Thu 1 Jan </span>
    </div>
    <div @key=day3 role="separator" class="day-sep">
      <span> Sat 3 Oct </span>
    </div>
    <div @key=day4 role="separator" class="day-sep">
      <span> Yesterday </span>
    </div>
    <div @key=day5 role="separator" class="day-sep">
      <span> Today </span>
    </div>
    |}]
;;

let%expect_test
    "live messages without a time get the one the page received them at"
  =
  let at = Time_ns.of_string_with_utc_offset "2026-10-05 12:59:00Z" in
  List.iter
    [ {|{"event":"message_start","message":{"role":"user","text":"no time"}}|}
    ; {|{"event":"message_end","message":{"role":"user","text":"sent","at":1791194280000}}|}
    ; {|{"event":"subagent","call_id":"c1","agent_id":"a1","inner":{"event":"message_end","message":{"role":"tool_result","tool_call_id":"c2","tool_name":"ls","text":"","is_error":false}}}|}
    ; {|{"event":"tool_output","call_id":"c1","chunk":"x"}|}
    ]
    ~f:(fun json ->
      let event =
        Prigh_protocol.Event.of_json (Jsonaf.of_string json) |> Or_error.ok_exn
      in
      print_s [%sexp (Chat.received event ~at : Prigh_protocol.Event.t)]);
  [%expect
    {|
    (Message_start (User ((text "no time") (at "2026-10-05 12:59:00Z"))))
    (Message_end (User ((text sent) (at "2026-10-05 09:58:00Z"))))
    (Subagent (call_id c1) (agent_id a1)
     (event
      (Message_end
       (Tool_result
        ((tool_call_id c2) (tool_name ls) (text "") (is_error false)
         (at "2026-10-05 12:59:00Z"))))))
    (Tool_output (call_id c1) (chunk x))
    |}]
;;

let%expect_test "nothing but whitespace renders nothing" =
  Chat_harness.show
    (Chat_harness.chat [ message_end [ text "  \n"; thinking "" ] ]);
  [%expect
    {|
    <div class="entries">
      <Vdom.Node.none-widget> </Vdom.Node.none-widget>
    </div>
    |}]
;;

(* What virtual_dom compares to skip an entry: the lazy value its thunk
   holds, the same object while the entry is unchanged. *)
let thunks (node : Virtual_dom.Vdom.Node.t) =
  let node =
    match node with
    | Lazy { t; _ } -> Lazy.force t
    | node -> node
  in
  let raw = Js_of_ocaml.Js.Unsafe.inject (Virtual_dom.Vdom.Node.to_raw node) in
  Js_of_ocaml.Js.to_array (Js_of_ocaml.Js.Unsafe.get raw "children")
  |> Array.map ~f:(fun child -> Js_of_ocaml.Js.Unsafe.get child "args")
;;

let%expect_test "re-rendering reuses the entries that did not change" =
  let bash =
    {|{"type":"event","event":"tool_start","call":{"id":"c1","name":"bash","arguments":"{\"command\":\"ls\"}"}}|}
  in
  let chat =
    Chat_harness.chat
      ~running:true
      [ {|{"event":"message_start","message":{"role":"user","text":"one"}}|}
      ; message_end [ text "first" ]
      ; bash
      ; {|{"event":"message_start","message":{"role":"user","text":"two"}}|}
      ; update [ text "str" ]
      ]
  in
  let compare before after =
    let before = thunks (Chat_view.view Chat_harness.times before)
    and after = thunks (Chat_view.view Chat_harness.times after) in
    print_s
      [%sexp
        (Array.map2_exn before after ~f:(fun a b ->
           if phys_equal a b then "same" else "rendered")
         : string array)]
  in
  print_s
    [%sexp
      (phys_equal
         (Chat_view.view Chat_harness.times chat)
         (Chat_view.view Chat_harness.times chat)
       : bool)];
  [%expect {| true |}];
  (* A streamed delta: only the streaming message. *)
  let chat' = Chat_harness.apply chat (update [ text "streaming" ]) in
  compare chat chat';
  [%expect {| (same same same same rendered) |}];
  (* A tool's output: only its card. *)
  let chat'' =
    Chat_harness.apply
      chat'
      {|{"event":"tool_output","call_id":"c1","chunk":"a.ml\n"}|}
  in
  compare chat' chat'';
  [%expect {| (same same rendered same same) |}];
  (* The run ends: the card of a call left without a result changes (it
     will never get one), the others stay. *)
  let ended =
    Chat_harness.apply chat'' {|{"event":"agent_end","messages":[]}|}
  in
  compare chat'' ended;
  [%expect {| (same same rendered same same) |}]
;;

let%expect_test "delivery of a subagent that ran out of turns" =
  Chat_harness.text
    (Chat_harness.chat
       [ {|{"type":"event","event":"message_start","message":{"role":"user","text":"[subagent a1 out of turns] Fix the parser\nsubagent hit the 1-turn limit without finishing\n[subagent: 1 turns, 20 in / 8 out tokens, $0.0000]\n[out of turns: call subagent_continue with id a1 (optionally max_turns, default 1, and a message) to give it more turns: it carries on from where it stopped; or subagent_cancel it, or leave it]","origin":{"source":{"kind":"delivery","title":"Reports"}}}}|}
       ]);
  [%expect
    {| ↩ Subagent: Fix the parser out of turns Open › Report subagent hit the 1-turn limit without finishing subagent hit the 1-turn limit without finishing [subagent: 1 turns, 20 in / 8 out tokens, $0.0000] [out of turns: call subagent_continue with id a1 (optionally max_turns, default 1, and a message) to give it more turns: it carries on from where it stopped; or subagent_cancel it, or leave it] |}]
;;

let%expect_test "an image the model refused as too large: downsize and retry" =
  let failed =
    Chat_harness.chat
      [ message_end
          ~stop:
            {|{"type":"error","message":"HTTP 400: invalid_request_error: messages.12.content.0: image exceeds 5 MB maximum"}|}
          []
      ]
  in
  let view chat =
    let index = Message_index.create ~paging:Paging.all chat in
    Chat_view.view ~index Chat_harness.times chat
  in
  Render.html ~selector:".stop" (view failed);
  [%expect
    {|
        <div data-slot="alert"
             class="*:[svg:not([class*='size-'])]:size-4 *:[svg]:row-span-2 *:[svg]:text-current *:[svg]:translate-y-0.5 *:data-[slot=alert-description]:text-destructive/90 bg-card border error flex flex-col gap-1 group/alert has-[>svg]:gap-x-2 has-[>svg]:grid-cols-[auto_1fr] has-data-[slot=alert-action]:pr-18 has-data-[slot=alert-action]:relative loon px-3.5 py-2.5 relative rounded-lg stop text-destructive text-left text-sm w-full">
          <span class="title"> The model returned an error </span>
          <div class="detail">
            HTTP 400: invalid_request_error: messages.12.content.0: image exceeds 5 MB maximum
          </div>
          <span class="hint">
            An image is too large for the model. prigh can send the conversation's images smaller and try again (the originals stay in the session).
          </span>
          <button type="button"
                  data-run="/downsize-images"
                  class="[&_svg:not([class*='size-'])]:size-4 [&_svg]:pointer-events-none [&_svg]:shrink-0 active:not-aria-[haspopup]:translate-y-px aria-expanded:bg-muted aria-expanded:text-foreground aria-invalid:border-destructive aria-invalid:ring-3 aria-invalid:ring-destructive/20 bg-background bg-clip-padding border border-destructive/40 dark:aria-invalid:border-destructive/50 dark:aria-invalid:ring-destructive/40 dark:bg-input/30 dark:border-destructive/40 dark:hover:bg-destructive/10 disabled:opacity-50 disabled:pointer-events-none focus-visible:border-ring focus-visible:ring-3 focus-visible:ring-ring/50 font-medium gap-1.5 group/button h-8 has-data-[icon=inline-end]:pr-2 has-data-[icon=inline-start]:pl-2 hover:bg-destructive/10 hover:text-destructive inline-flex items-center justify-center mt-1 outline-none pointer-coarse:h-11 px-2.5 rounded-lg select-none self-start shrink-0 stop-action text-destructive text-sm transition-all whitespace-nowrap"> Downsize images and retry </button>
        </div>
    |}];
  let counts node =
    let count selector = List.length (Render.select ~selector node) in
    printf "errors: %d, actions: %d\n" (count ".error") (count ".stop-action")
  in
  let running = Chat.apply failed Agent_start in
  let success = Chat_harness.apply running (message_end [ text "OK" ]) in
  counts (view running);
  counts (view (Chat.apply success (Agent_end [])));
  counts (Chat_view.view Chat_harness.times failed);
  [%expect
    {|
    errors: 1, actions: 0
    errors: 1, actions: 0
    errors: 1, actions: 0
    |}]
;;

let%expect_test "tool offsets use the current prompt and reset on a new turn" =
  let prompt at =
    sprintf
      {|{"event":"message_start","message":{"role":"user","text":"Check","at":%s}}|}
      at
  in
  let call id at =
    sprintf
      {|{"event":"message_end","message":{"role":"assistant","at":%s,"content":[{"type":"tool_call","name":"read","id":"%s","arguments":"{}"}],"stop_reason":{"type":"tool_use"},"usage":{"input":1,"output":1,"cache_read":0},"model":"m"}}|}
      at
      id
  in
  Chat_harness.chat
    [ prompt "1791194280000"
    ; call "a" "1791194285000"
    ; {|{"event":"message_end","message":{"role":"assistant","at":1791194291000,"content":[{"type":"server_tool","name":"web_search","id":"search","input":"{}","output":"[]"}],"stop_reason":{"type":"tool_use"},"usage":{"input":1,"output":1,"cache_read":0},"model":"m"}}|}
    ; call "b" "1791194342000"
    ; prompt "1791194350000"
    ; call "c" "1791194351000"
    ; call "d" "1791194349000"
    ]
  |> Chat_view.view
       ~fold:
         (Fold.create
            ~cards_open:true
            ~verbosity:Normal
            ~toggled:String.Set.empty
            ())
       Chat_harness.times
  |> Render.select ~selector:".tool"
  |> List.iter ~f:(function
    | Virtual_dom_test_helpers.Node_helpers.Element e ->
      print_endline
        (Option.value
           (List.Assoc.find e.attributes ~equal:String.equal "data-elapsed")
           ~default:"-")
    | _ -> ());
  [%expect
    {|
    0:05
    0:11
    1:02
    0:01
    -
    |}]
;;
