open! Core
module H = Harness

(* Every component render_ui has, as the model sends them (e2e/ui.mjs shows
   the same call). *)
let components =
  {|{"components":[{"type":"callout","tone":"info","title":"Build health","text":"Builds got **18% faster** since `dune 3.22`."},{"type":"grid","columns":3,"children":[{"type":"stat","label":"Median build","value":42.5,"unit":"s","delta":"-18%","trend":"down","good":"down","caption":"last 30 days","spark":[60,58,55,51,49,47,44,42.5]},{"type":"stat","label":"Pass rate","value":"97.2%","delta":"+1.4","trend":"up","good":"up"},{"type":"stat","label":"Flaky tests","value":3,"trend":"flat"}]},{"type":"chart","kind":"line","title":"Build times by week","unit":"s","labels":["W1","W2","W3","W4","W5","W6"],"series":[{"name":"main","values":[61,58,null,51,47,44]},{"name":"PRs","values":[70,66,63,60,55,52]}]},{"type":"card","title":"Breakdown","subtitle":"Where the time goes","children":[{"type":"chart","kind":"donut","slices":[{"label":"Compile","value":24},{"label":"Link","value":9},{"label":"Tests","value":12}]},{"type":"progress","label":"Coverage","value":78,"tone":"success","caption":"target 80%"}]},{"type":"table","id":"slow","title":"Slowest tests","columns":[{"key":"name","label":"Test"},{"key":"time","label":"Time","format":"number","decimals":1},{"key":"share","label":"Share","format":"percent"},{"key":"ok","label":"Passing"}],"rows":[{"name":"e2e/mobile","time":31.2,"share":0.21,"ok":true},{"name":"tmux/agents","time":18.04,"share":0.12,"ok":false},{"name":"web/test","time":9.5,"share":0.064,"ok":true}]},{"type":"tabs","tabs":[{"label":"Steps","children":[{"type":"steps","items":[{"title":"Profile","status":"done"},{"title":"Cache deps","status":"current","text":"Use `nix` binary cache"},{"title":"Split e2e","status":"todo"}]}]},{"label":"Timeline","children":[{"type":"timeline","items":[{"title":"Started","time":"09:12"},{"title":"Regression found","time":"10:40","tone":"danger","text":"in `tmux` tests"}]}]}]},{"type":"kv","title":"Machine","items":[{"key":"CPU","value":"16 cores"},{"key":"OS","value":"NixOS"}]},{"type":"badges","items":[{"text":"ocaml"},{"text":"passing","tone":"success"},{"text":"flaky","tone":"warning"}]},{"type":"calculator","title":"Cache savings","inputs":[{"name":"builds","label":"Builds a day","default":40,"min":0,"max":200,"step":1,"slider":true},{"name":"minutes","label":"Minutes saved","default":1.5,"unit":"min"}],"outputs":[{"label":"Hours a month","expr":"builds * minutes * 30 / 60","decimals":1,"unit":"h"},{"label":"Worth it","expr":"builds * minutes > 30 ? 1 : 0","format":"integer"}]},{"type":"quiz","questions":[{"question":"Which tool formats OCaml?","options":["ocamlformat","prettier"],"answer":0,"explanation":"`ocamlformat`."}]},{"type":"flashcards","cards":[{"front":"What is **Eio**?","back":"Effects-based IO for OCaml 5."},{"front":"Bonsai?","back":"Incremental UI."}]},{"type":"choices","id":"next","prompt":"What next?","options":[{"label":"Cache deps","description":"fastest win"},{"label":"Split e2e","tone":"warning"}]},{"type":"form","id":"deploy","title":"Deploy options","fields":[{"name":"env","label":"Environment","kind":"select","options":["staging","prod"],"default":"staging"},{"name":"replicas","label":"Replicas","kind":"number","default":2,"min":1,"max":9},{"name":"notify","label":"Notify team","kind":"toggle","default":true},{"name":"note","label":"Note","kind":"textarea","placeholder":"Optional"}],"submit":"Deploy"},{"type":"checklist","title":"Before release","items":[{"text":"Run `./test --full`","checked":true},{"text":"Update docs"}]},{"type":"accordion","items":[{"title":"Code","open":true,"children":[{"type":"code","lang":"sh","title":"Run the tests","code":"dune build @runtest"}]},{"title":"Diff","children":[{"type":"diff","diff":"--- a/x\n+++ b/x\n@@ -1 +1 @@\n-old\n+new\n"}]}]},{"type":"tree","entries":[{"path":"frontend/"},{"path":"frontend/web/lib/ui_view.ml","note":"new","tone":"success"},{"path":"backend/"}]},{"type":"divider"},{"type":"markdown","text":"That's all \u2014 see the **table** above."},{"type":"sparkle"}]}|}
;;

let call ?(id = "u1") arguments =
  sprintf
    {|{"id":"%s","name":"render_ui","arguments":%s}|}
    id
    (Jsonaf.to_string (`String arguments))
;;

let assistant ?(id = "u1") arguments =
  sprintf
    {|{"role":"assistant","content":[{"type":"tool_call","id":"%s","name":"render_ui","arguments":%s}],"stop_reason":{"type":"tool_use"},"usage":{"input":0,"output":0,"cache_read":0},"model":"m"}|}
    id
    (Jsonaf.to_string (`String arguments))
;;

let result ?(id = "u1") ?(is_error = false) text =
  sprintf
    {|{"role":"tool_result","tool_call_id":"%s","tool_name":"render_ui","text":%s,"is_error":%b}|}
    id
    (Jsonaf.to_string (`String text))
    is_error
;;

(* The model shows [arguments]; the backend accepts them. *)
let shown ?id ?(finish = true) h arguments =
  H.event h {|{"event":"agent_start"}|};
  H.event
    h
    (sprintf {|{"event":"message_end","message":%s}|} (assistant ?id arguments));
  H.event h (sprintf {|{"event":"tool_start","call":%s}|} (call ?id arguments));
  H.event
    h
    (sprintf
       {|{"event":"tool_end","call":%s,"result":%s}|}
       (call ?id arguments)
       (result ?id "Shown."));
  if finish then H.event h {|{"event":"agent_end","messages":[]}|}
;;

let one json = sprintf {|{"components":[%s]}|} json

let%expect_test "every component, as text" =
  let h = H.create () in
  shown h components;
  H.text h ~selector:".tool-ui";
  [%expect
    {|
    Build health
    Builds got 18% faster since dune 3.22 .
    Median build
    42.5 s ↓ -18%
    last 30 days
    Pass rate
    97.2% ↑ +1.4
    Flaky tests
    3
    Build times by week
    s
    40 45 50 55 60 65 70
    W1
    main 61 s
    PRs 70 s
    W2
    main 58 s
    PRs 66 s
    W3
    main —
    PRs 63 s
    W4
    main 51 s
    PRs 60 s
    W5
    main 47 s
    PRs 55 s
    W6
    main 44 s
    PRs 52 s
    W1 W2 W3 W4 W5 W6
    main
    PRs
    Build times by week
    main PRs
    W1 61 s 70 s
    W2 58 s 66 s
    W3 63 s
    W4 51 s 60 s
    W5 47 s 55 s
    W6 44 s 52 s
    Breakdown
    Where the time goes
    45 Total
    Compile 24 53.3%
    Link 9 20.0%
    Tests 12 26.7%
    Compile 24 53.3%
    Link 9 20.0%
    Tests 12 26.7%
    Donut chart
    Value Share
    Compile 24 53.3%
    Link 9 20.0%
    Tests 12 26.7%
    Coverage 78%
    target 80%
    Slowest tests
    (Test ▲) (Time ▲) (Share ▲) (Passing ▲)
    e2e/mobile 31.2 21% ✓
    tmux/agents 18.0 12% ✗
    web/test 9.5 6.4% ✓
    (Steps) (Timeline)
    ✓
    Profile
    ▸
    Cache deps
    Use nix binary cache
    ○
    Split e2e
    Machine
    CPU
    16 cores
    OS
    NixOS
    ocaml passing flaky
    Cache savings
    Builds a day
    [40]
    [40]
    Minutes saved
    [1.5] min
    Hours a month
    30.0 h
    Worth it
    1
    1 question
    1
    Which tool formats OCaml?
    (A ocamlformat) (B prettier)
    (Question What is Eio ? Answer Effects-based IO for OCaml 5.)
    (‹ Prev) 1 / 2 (Next ›)
    What next?
    (Cache deps fastest win) (Split e2e)
    Deploy options
    Environment
    staging prod
    Replicas
    [2]
    Notify team ()
    Note
    []
    (Deploy)
    Before release
    1/2
    (☑ Run ./test --full)
    (☐ Update docs)
    (Code)
    Run the tests sh (Copy)
    dune build @runtest
    (Diff)
    frontend/
    web/
    lib/
    ui_view.ml
    new
    backend/
    That's all — see the table above.
    A "sparkle" component this page can't show: update prigh-web
    |}]
;;

let%expect_test "tree rows imply directories" =
  let rows paths =
    Prigh_web.Ui_tree.rows (List.map paths ~f:(fun p -> p, ()))
    |> List.iter ~f:(fun (r : _ Prigh_web.Ui_tree.Row.t) ->
      printf
        "%s%s%s\n"
        (String.make (2 * r.depth) ' ')
        r.name
        (if Option.is_none r.info then "  (implied)" else ""))
  in
  rows
    [ "frontend/"
    ; "frontend/web/lib/ui_view.ml"
    ; "backend/"
    ; "frontend/web/x.ml"
    ];
  rows [ "/home/u/p/a.png"; "/home/u/q/" ];
  [%expect
    {|
    frontend/
      web/  (implied)
        lib/  (implied)
          ui_view.ml
        x.ml
    backend/
    home/  (implied)
      u/  (implied)
        p/  (implied)
          a.png
        q/
    |}]
;;

let table =
  one
    {|{"type":"table","title":"Slowest","columns":[{"key":"name","label":"Test"},{"key":"time","label":"Time","format":"number","decimals":1}],"rows":[{"name":"b","time":3},{"name":"a","time":10},{"name":"c","time":null}]}|}
;;

let%expect_test "sorting a table" =
  let h = H.create () in
  shown h table;
  let rows () = H.text h ~selector:".ui-table tbody" in
  rows ();
  [%expect
    {|
    b 3.0
    a 10.0
    c —
    |}];
  H.click h ~nth:1 ~selector:".ui-sort";
  rows ();
  H.elements h ~selector:"th[aria-sort=ascending]";
  [%expect
    {|
    (Ui (Set (key u1/0/sort) (value time:desc)))
    a 10.0
    b 3.0
    c —
    |}];
  H.click h ~nth:1 ~selector:".ui-sort";
  rows ();
  H.elements h ~selector:"th[aria-sort=descending]";
  [%expect
    {|
    (Ui (Set (key u1/0/sort) (value time:asc)))
    b 3.0
    a 10.0
    c —
    |}];
  H.click h ~selector:".ui-sort";
  rows ();
  [%expect
    {|
    (Ui (Set (key u1/0/sort) (value name:asc)))
    a 10.0
    b 3.0
    c —
    |}]
;;

let calculator =
  one
    {|{"type":"calculator","title":"Loan","inputs":[{"name":"p","label":"Principal","default":1000,"min":0,"max":5000,"step":100,"slider":true},{"name":"r","label":"Rate","default":5,"unit":"%"}],"outputs":[{"label":"Interest","expr":"p * r / 100","format":"currency"},{"label":"Big?","expr":"p > 2000 ? 1 : 0","format":"integer"},{"label":"Odd","expr":"p / (r - 5)"}]}|}
;;

let%expect_test "a calculator works out as you type" =
  let h = H.create () in
  shown h calculator;
  let out () = H.text h ~selector:".ui-calc-outputs" in
  out ();
  [%expect
    {|
    Interest
    $50.00
    Big?
    0
    Odd
    — division by zero
    |}];
  H.input h ~selector:".ui-calc-field input" "3000";
  out ();
  H.show h ~selector:".ui-slider";
  [%expect
    {|
    (Ui (Set (key u1/0/in.p) (value 3000)))
    Interest
    $150.00
    Big?
    1
    Odd
    — division by zero
    <input type="range"
           aria-label="Principal"
           min="0"
           max="5000"
           step="100"
           class="ui-slider"
           #value="3000"
           @on_input/>
    |}];
  H.input h ~nth:1 ~selector:".ui-calc-field input" "7.5";
  out ();
  [%expect
    {|
    (Ui (Set (key u1/0/in.r) (value 7.5)))
    Interest
    $225.00
    Big?
    1
    Odd
    1,200
    |}];
  H.input h ~nth:1 ~selector:".ui-calc-field input" "abc";
  out ();
  [%expect
    {|
    (Ui (Set (key u1/0/in.r) (value abc)))
    Interest
    — enter a number for Rate
    Big?
    1
    Odd
    — enter a number for Rate
    |}]
;;

let%expect_test "flashcards flip and move on" =
  let h = H.create () in
  shown
    h
    (one
       {|{"type":"flashcards","cards":[{"front":"One","back":"Uno"},{"front":"Two","back":"Dos"}]}|});
  let card () =
    H.names h ~selector:".ui-flash-card";
    H.elements h ~selector:".ui-flash-card";
    H.text h ~selector:".ui-count"
  in
  card ();
  [%expect
    {|
    button "Card 1 of 2: front. Flip"
    <button class="ui-flash-card">
    1 / 2
    |}];
  H.click h ~selector:".ui-flash-card";
  card ();
  [%expect
    {|
    (Ui (Set (key u1/0/flip) (value 1)))
    button "Card 1 of 2: back. Flip"
    <button class="flipped ui-flash-card">
    1 / 2
    |}];
  H.click h ~selector:"[aria-label='Next card']";
  card ();
  H.text h ~selector:".ui-face.front";
  [%expect
    {|
    (Ui (Set (key u1/0/i) (value 1)))
    (Ui (Set (key u1/0/flip) (value 0)))
    button "Card 2 of 2: front. Flip"
    <button class="ui-flash-card">
    2 / 2
    Question
    Two
    |}]
;;

let%expect_test "a quiz grades each answer and keeps score" =
  let h = H.create () in
  shown
    h
    (one
       {|{"type":"quiz","title":"OCaml","questions":[{"question":"2+2?","options":["3","4"],"answer":1,"explanation":"Arithmetic."},{"question":"Capital of France?","options":["Paris","Rome","Oslo"],"answer":0}]}|});
  H.click h ~selector:".ui-option";
  H.text h ~selector:".ui-quiz";
  [%expect
    {|
    (Ui (Set (key u1/0/q0) (value 0)))
    OCaml
    0 / 1 correct · 1 left (Retry)
    1
    2+2?
    (A 3 ✗) (B 4 ✓)
    Not quite.
    Arithmetic.
    2
    Capital of France?
    (A Paris) (B Rome) (C Oslo)
    |}];
  H.click h ~nth:2 ~selector:".ui-option";
  H.text h ~selector:".ui-quiz";
  H.elements h ~selector:".ui-option";
  [%expect
    {|
    (Ui (Set (key u1/0/q1) (value 0)))
    OCaml
    1 / 2 correct (Retry)
    1
    2+2?
    (A 3 ✗) (B 4 ✓)
    Not quite.
    Arithmetic.
    2
    Capital of France?
    (A Paris ✓) (B Rome) (C Oslo)
    Correct.
    <button class="ui-option wrong">
    <button class="correct ui-option">
    <button class="correct ui-option">
    <button class="other ui-option">
    <button class="other ui-option">
    |}]
;;

let%expect_test "tabs and accordions" =
  let h = H.create () in
  shown
    h
    (one
       {|{"type":"tabs","tabs":[{"label":"A","children":[{"type":"markdown","text":"first"}]},{"label":"B","children":[{"type":"markdown","text":"second"}]}]}|});
  H.text h ~selector:".ui-tabs";
  H.click h ~nth:1 ~selector:".ui-tab";
  H.text h ~selector:".ui-tabs";
  H.names h ~selector:"[role=tab][aria-selected=true]";
  [%expect
    {|
    (A) (B)
    first
    (Ui (Set (key u1/0/tab) (value 1)))
    (A) (B)
    second
    [tab] button "B"
    |}];
  let h = H.create () in
  shown
    h
    (one
       {|{"type":"accordion","items":[{"title":"One","children":[{"type":"markdown","text":"inside"}]}]}|});
  H.text h ~selector:".ui-accordion";
  H.click h ~selector:".ui-acc-head";
  H.text h ~selector:".ui-accordion";
  [%expect
    {|
    (One)
    (Ui (Set (key u1/0/open0) (value 1)))
    (One)
    inside
    |}]
;;

let choices =
  one
    {|{"type":"choices","id":"next","prompt":"What next?","options":[{"label":"Cache deps","value":"cache"},{"label":"Split e2e"}]}|}
;;

let%expect_test "a choice is sent with ui_action, then shows as sent" =
  let h = H.create () in
  shown h choices;
  H.click h ~selector:".ui-choice";
  H.text h ~selector:".ui-choices";
  [%expect
    {|
    (Ui
     (Send ((call_id u1) (component next) (title "What next?") (values cache))))
    Scroll_to_bottom
    (Rpc (method_ prompt)
     (params
      ((text "")
       (ui_action
        ((call_id u1) (component next) (title "What next?") (values cache)))))
     (tag (Ui_sent (session s1) (call_id u1) (component next))))
    What next?
    ✓ Sent
    (Cache deps) (Split e2e)
    |}];
  (* The backend's message for it marks it sent for good. *)
  H.reply h "prompt" "{}";
  H.event
    h
    {|{"event":"message_start","message":{"role":"user","text":"The user responded through \"What next?\" (render_ui call u1, component next):\n\"cache\"","origin":{"source":{"kind":"ui_action","title":"Sent \"What next?\": cache"}}}}|};
  H.text h ~selector:".entries";
  H.elements h ~selector:".ui-choice[disabled]";
  [%expect
    {|
    What next?
    ✓ Sent
    (Cache deps) (Split e2e)
    ↵ Sent "What next?": cache
    The user responded through "What next?" (render_ui call u1, component next):
    "cache"
    <button class="on tone-neutral ui-choice">
    <button class="tone-neutral ui-choice">
    |}]
;;

let%expect_test "while the agent works, a reply is a follow-up" =
  let h = H.create () in
  shown ~finish:false h choices;
  H.event
    h
    (sprintf
       {|{"event":"state","state":%s}|}
       (H.state_json ~fields:[ "running", `True ] ()));
  H.click h ~nth:1 ~selector:".ui-choice";
  [%expect
    {|
    (Ui
     (Send
      ((call_id u1) (component next) (title "What next?") (values "Split e2e"))))
    Scroll_to_bottom
    (Rpc (method_ follow_up)
     (params
      ((text "")
       (ui_action
        ((call_id u1) (component next) (title "What next?") (values "Split e2e")))))
     (tag (Ui_sent (session s1) (call_id u1) (component next))))
    |}]
;;

let%expect_test "a failed send can be sent again" =
  let h = H.create () in
  shown h choices;
  H.click h ~selector:".ui-choice";
  H.fail h "prompt" "no such render_ui call: u1";
  H.text h ~selector:".ui-choices";
  [%expect
    {|
    (Ui
     (Send ((call_id u1) (component next) (title "What next?") (values cache))))
    Scroll_to_bottom
    (Rpc (method_ prompt)
     (params
      ((text "")
       (ui_action
        ((call_id u1) (component next) (title "What next?") (values cache)))))
     (tag (Ui_sent (session s1) (call_id u1) (component next))))
    What next?
    (Cache deps) (Split e2e)
    |}]
;;

let form =
  one
    {|{"type":"form","id":"deploy","title":"Deploy options","fields":[{"name":"env","label":"Environment","kind":"select","options":["staging","prod"],"default":"staging"},{"name":"replicas","label":"Replicas","kind":"number","default":2},{"name":"notify","label":"Notify","kind":"toggle"},{"name":"tags","label":"Tags","kind":"checkbox","options":["a","b"]},{"name":"who","label":"Who","kind":"text","required":true}],"submit":"Deploy"}|}
;;

let%expect_test "a form checks required fields and sends typed values" =
  let h = H.create () in
  shown h form;
  H.click h ~selector:".ui-actions .ui-btn";
  H.text h ~selector:".ui-actions";
  [%expect
    {|
    (Ui (Set (key u1/0/tried) (value 1)))
    Who is required (Deploy)
    |}];
  H.change h ~selector:"select.ui-input" "prod";
  H.input h ~selector:"input[name=replicas]" "5";
  H.click h ~selector:".ui-switch";
  H.change h ~nth:1 ~selector:".ui-group input" "on";
  H.input h ~selector:"input[name=who]" "me";
  H.click h ~selector:".ui-actions .ui-btn";
  H.text h ~selector:".ui-form";
  [%expect
    {|
    (Ui (Set (key u1/0/f.env) (value prod)))
    (Ui (Set (key u1/0/f.replicas) (value 5)))
    (Ui (Set (key u1/0/f.notify) (value true)))
    (Ui (Set (key u1/0/f.tags) (value "[\"b\"]")))
    (Ui (Set (key u1/0/f.who) (value me)))
    (Ui
     (Send
      ((call_id u1) (component deploy) (title "Deploy options")
       (values ((env prod) (replicas 5) (notify true) (tags (b)) (who me))))))
    Scroll_to_bottom
    (Rpc (method_ prompt)
     (params
      ((text "")
       (ui_action
        ((call_id u1) (component deploy) (title "Deploy options")
         (values ((env prod) (replicas 5) (notify true) (tags (b)) (who me)))))))
     (tag (Ui_sent (session s1) (call_id u1) (component deploy))))
    Deploy options
    ✓ Sent
    Environment
    staging prod
    Replicas
    [5]
    Notify ()
    Tags
    [] a
    [] b
    Who *
    [me]
    |}]
;;

let%expect_test "after a reload, answered components show what was sent" =
  let h = H.create () in
  (* What a reload loads: the newest page, with the reply in it. *)
  H.act
    h
    (Reply
       ( H.newest "s1"
       , Ok
           (Jsonaf.of_string
              (H.page
                 (sprintf
                    {|[%s,%s,{"role":"user","text":"The user responded through \"Deploy options\" (render_ui call u1, component deploy):\n{\"env\":\"prod\",\"replicas\":3,\"notify\":true,\"tags\":[\"b\"],\"who\":\"ops\"}","origin":{"source":{"kind":"ui_action","title":"Sent \"Deploy options\": env = prod, replicas = 3"}}}]|}
                    (assistant form)
                    (result "Shown: form \"Deploy options\".")))) ));
  H.text h ~selector:".entries";
  H.elements h ~selector:".ui-form [disabled]";
  H.show h ~selector:".ui-switch, .ui-group input";
  [%expect.unreachable]
[@@expect.uncaught_exn
  {|
  ("Soup.Parse_error(\"expected tag name or '*'\")")
  Trailing output
  ---------------
  Scroll_to_bottom
  Deploy options
  ✓ Sent
  Environment
  staging prod
  Replicas
  [3]
  Notify ()
  Tags
  [] a
  [] b
  Who *
  [ops]
  ↵ Sent "Deploy options": env = prod, replicas = 3
  The user responded through "Deploy options" (render_ui call u1, component deploy):
  {"env":"prod","replicas":3,"notify":true,"tags":["b"],"who":"ops"}
  <select class="appearance-none aria-invalid:border-destructive aria-invalid:ring-3 aria-invalid:ring-destructive/20 bg-transparent border border-input dark:aria-invalid:border-destructive/50 dark:aria-invalid:ring-destructive/40 dark:bg-input/30 dark:disabled:bg-input/80 disabled:bg-input/50 disabled:cursor-not-allowed disabled:opacity-50 disabled:pointer-events-none file:bg-transparent file:border-0 file:font-medium file:h-6 file:inline-flex file:text-foreground file:text-sm focus-visible:border-ring focus-visible:ring-3 focus-visible:ring-ring/50 h-8 md:text-sm min-w-0 narrow:text-base outline-none placeholder:text-muted-foreground pr-8 px-2.5 py-1 rounded-lg text-base transition-colors ui-input ui-select w-full">
  <input class="aria-invalid:border-destructive aria-invalid:ring-3 aria-invalid:ring-destructive/20 bg-transparent border border-input dark:aria-invalid:border-destructive/50 dark:aria-invalid:ring-destructive/40 dark:bg-input/30 dark:disabled:bg-input/80 disabled:bg-input/50 disabled:cursor-not-allowed disabled:opacity-50 disabled:pointer-events-none file:bg-transparent file:border-0 file:font-medium file:h-6 file:inline-flex file:text-foreground file:text-sm focus-visible:border-ring focus-visible:ring-3 focus-visible:ring-ring/50 h-8 md:text-sm min-w-0 narrow:text-base outline-none placeholder:text-muted-foreground px-2.5 py-1 rounded-lg text-base transition-colors ui-input w-full">
  <button class="after:-inset-x-3 after:-inset-y-2 after:absolute aria-invalid:border-destructive aria-invalid:ring-3 aria-invalid:ring-destructive/20 border border-transparent dark:aria-invalid:border-destructive/50 dark:aria-invalid:ring-destructive/40 dark:data-unchecked:bg-input/80 data-[size=default]:h-[18.4px] data-[size=default]:w-[32px] data-[size=sm]:h-[14px] data-[size=sm]:w-[24px] data-checked:bg-primary data-disabled:cursor-not-allowed data-disabled:opacity-50 data-unchecked:bg-input focus-visible:border-ring focus-visible:ring-3 focus-visible:ring-ring/50 group-has-[:focus-visible]/field-label:border-transparent group-has-[:focus-visible]/field-label:ring-0 group/switch inline-flex items-center outline-none peer relative rounded-full shrink-0 transition-all ui-switch">
  <input class="">
  <input class="">
  <input class="aria-invalid:border-destructive aria-invalid:ring-3 aria-invalid:ring-destructive/20 bg-transparent border border-input dark:aria-invalid:border-destructive/50 dark:aria-invalid:ring-destructive/40 dark:bg-input/30 dark:disabled:bg-input/80 disabled:bg-input/50 disabled:cursor-not-allowed disabled:opacity-50 disabled:pointer-events-none file:bg-transparent file:border-0 file:font-medium file:h-6 file:inline-flex file:text-foreground file:text-sm focus-visible:border-ring focus-visible:ring-3 focus-visible:ring-ring/50 h-8 md:text-sm min-w-0 narrow:text-base outline-none placeholder:text-muted-foreground px-2.5 py-1 rounded-lg text-base transition-colors ui-input w-full">
  |}]
;;

let%expect_test "streaming, refused and cancelled calls" =
  let h = H.create () in
  H.event h {|{"event":"agent_start"}|};
  H.event
    h
    (sprintf
       {|{"event":"message_update","partial":%s,"delta":{"type":"tool_call_delta","index":0,"arguments":""}}|}
       (assistant {|{"components":[{"type":"ch|}));
  H.show h ~selector:".tool-ui";
  [%expect
    {|
    <div class="tool-ui">
      <div role="status" aria-label="Preparing components" class="genui ui-skeleton">
        <div class="short ui-skel-line"> </div>
        <div class="ui-skel-block"> </div>
        <div class="ui-skel-line"> </div>
      </div>
    </div>
    |}];
  let h = H.create () in
  H.event h {|{"event":"agent_start"}|};
  H.event h (sprintf {|{"event":"message_end","message":%s}|} (assistant table));
  H.event
    h
    (sprintf
       {|{"event":"tool_end","call":%s,"result":%s}|}
       (call table)
       (result ~is_error:true "components[0].rows[2].time: give a number"));
  H.event h {|{"event":"agent_end","messages":[]}|};
  H.text h ~selector:".entries";
  H.elements h ~selector:".tool-ui";
  [%expect
    {|
    (✕ render_ui)
    components[0].rows[2].time: give a number
    |}];
  (* A refusal shows nothing even when it is not flagged as an error. *)
  let h = H.create () in
  H.event h {|{"event":"agent_start"}|};
  H.event h (sprintf {|{"event":"message_end","message":%s}|} (assistant table));
  H.event
    h
    (sprintf
       {|{"event":"tool_end","call":%s,"result":%s}|}
       (call table)
       (result
          "Nothing was shown. Fix this and call render_ui again:\n\
           - components[0]: give rows."));
  H.event h {|{"event":"agent_end","messages":[]}|};
  H.text h ~selector:".entries";
  H.elements h ~selector:".tool-ui";
  [%expect
    {|
    (✕ render_ui)
    Nothing was shown. Fix this and call render_ui again:
    - components[0]: give rows.
    |}]
;;

let%expect_test "images ask for a link as they show, and open in the viewer" =
  let h = H.create () in
  shown
    h
    (one
       {|{"type":"gallery","title":"Shots","images":[{"path":"/p/a.png","caption":"Before"},{"path":"/p/b.png","alt":"After"}]}|});
  H.show h ~selector:".ui-gallery";
  [%expect
    {|
    (Rpc (method_ fs_preview) (params ((path /p/a.png)))
     (tag (Ui_image (session s1) (path /p/a.png))))
    (Rpc (method_ fs_preview) (params ((path /p/b.png)))
     (tag (Ui_image (session s1) (path /p/b.png))))
    <div data-viewer-group="" class="ui-gallery">
      <figure class="ui-image">
        <div role="img" aria-label="Loading a.png" aria-busy="true" class="loading ui-image-frame"> </div>
        <figcaption class="ui-caption">
          <div class="ui-md">
            <div class="markdown">
              <div class="md-part">
                <p dir="auto"> Before </p>
              </div>
            </div>
          </div>
        </figcaption>
      </figure>
      <figure class="ui-image">
        <div role="img" aria-label="Loading After" aria-busy="true" class="loading ui-image-frame"> </div>
        <Vdom.Node.none-widget> </Vdom.Node.none-widget>
      </figure>
    </div>
    |}];
  H.reply
    h
    "fs_preview"
    {|{"path":"/p/a.png","name":"a.png","size":10,"kind":"image","mime":"image/png","url":"/files/download?ticket=t1"}|};
  H.fail h "fs_preview" "no such file: /p/b.png";
  H.show h ~selector:".ui-gallery";
  [%expect
    {|
    <div data-viewer-group="" class="ui-gallery">
      <figure class="ui-image">
        <button type="button"
                title="/p/a.png"
                aria-label="View a.png"
                data-viewer=""
                class="ui-image-frame">
          <img src="/files/download?ticket=t1" alt="a.png" loading="lazy"/>
        </button>
        <figcaption class="ui-caption">
          <div class="ui-md">
            <div class="markdown">
              <div class="md-part">
                <p dir="auto"> Before </p>
              </div>
            </div>
          </div>
        </figcaption>
      </figure>
      <figure class="ui-image">
        <div role="img" aria-label="After" class="failed ui-image-frame">
          <span class="ui-image-error"> no such file: /p/b.png </span>
          <span class="ui-image-path"> /p/b.png </span>
        </div>
        <Vdom.Node.none-widget> </Vdom.Node.none-widget>
      </figure>
    </div>
    |}]
;;
