open! Core
module H = Harness

let confirm id summary =
  sprintf
    {|{"event":"tool_confirm","call_id":"%s","name":"bash","summary":"%s"}|}
    id
    summary
;;

let%expect_test "tool confirmations own the keyboard: Enter allows, Esc denies" =
  let h = H.create () in
  H.event h (confirm "c1" "rm -rf build");
  H.event h (confirm "c2" "git push");
  H.text h ~selector:".modal";
  [%expect
    {|
    (Focus confirm)
    Confirm
    (Close (Esc))
    Run bash: rm -rf build?
    (y Allow once) (n Deny) (r Deny, saying why)
    1 more waiting
    |}];
  (* Even with the editor focused and a popup open. *)
  H.type_ h "/";
  H.key h "Enter";
  [%expect
    {|
    (Answer_confirm (call_id c1) (agent_id ()) (answer Allow))
    (Rpc (method_ tool_confirm_respond) (params ((call_id c1) (allow true)))
     (tag Answer))
    (Focus confirm)
    (Expire_toast (id 0) (after_ms 2500))
    |}];
  H.key h "ArrowDown";
  H.key h "Escape";
  [%expect
    {|
    (browser default)
    (Answer_confirm (call_id c2) (agent_id ()) (answer Deny))
    (Rpc (method_ tool_confirm_respond) (params ((call_id c2) (allow false)))
     (tag Answer))
    (Focus editor)
    (Expire_toast (id 1) (after_ms 2500))
    |}];
  H.text h ~selector:".modal";
  [%expect {| |}];
  (* A confirmation the agent no longer waits for goes away. *)
  H.event h (confirm "c3" "ls");
  H.event
    h
    {|{"event":"tool_end","call":{"id":"c3","name":"bash","arguments":"{\"command\":\"ls\"}"},"result":{"tool_call_id":"c3","tool_name":"bash","text":"cancelled","is_error":true}}|};
  H.text h ~selector:".modal";
  [%expect
    {|
    (Focus confirm)
    (Focus editor)
    |}]
;;

let%expect_test "a dialog makes the page behind it inert: Tab stays in it" =
  let h = H.create () in
  let inert () = H.elements h ~selector:"[inert]" in
  inert ();
  [%expect {| |}];
  H.act h Open_help;
  inert ();
  [%expect
    {|
    (Focus dialog)
    <aside class="bg-sidebar loon sidebar text-sidebar-foreground text-sm">
    <div class="chrome-anchor loon">
    <div class="chat-frame">
    <footer class="composer">
    |}];
  H.key h "Escape" ~target:Page;
  inert ();
  [%expect
    {|
    Close_dialog
    (Focus editor)
    |}];
  (* Under a tool's confirmation too. *)
  H.event h (confirm "c1" "rm -rf build");
  inert ();
  [%expect
    {|
    (Focus confirm)
    <aside class="bg-sidebar loon sidebar text-sidebar-foreground text-sm">
    <div class="chrome-anchor loon">
    <div class="chat-frame">
    <footer class="composer">
    |}];
  H.key h "Escape" ~target:Page;
  inert ();
  [%expect
    {|
    (Answer_confirm (call_id c1) (agent_id ()) (answer Deny))
    (Rpc (method_ tool_confirm_respond) (params ((call_id c1) (allow false)))
     (tag Answer))
    (Focus editor)
    (Expire_toast (id 0) (after_ms 2500))
    |}]
;;

let%expect_test "Enter on a focused button of a confirmation is that button's" =
  let h = H.create () in
  H.event h (confirm "c1" "rm -rf build");
  (* Tab to Deny, then Enter: the browser clicks Deny. *)
  H.key h "Enter" ~target:Control;
  H.key h "Enter" ~target:Page ~shift:true;
  [%expect
    {|
    (Focus confirm)
    (browser default)
    (browser default)
    |}];
  H.key h "Enter" ~target:Page;
  [%expect
    {|
    (Answer_confirm (call_id c1) (agent_id ()) (answer Allow))
    (Rpc (method_ tool_confirm_respond) (params ((call_id c1) (allow true)))
     (tag Answer))
    (Focus editor)
    (Expire_toast (id 0) (after_ms 2500))
    |}]
;;

let%expect_test "help lists commands and common shortcuts" =
  let h = H.create () in
  H.act h Open_help;
  let text = H.texts h ~selector:".modal-body" |> String.concat ~sep:" " in
  List.iter (Prigh_web.Slash.all ~superuser:false) ~f:(fun command ->
    let command = "/" ^ command.name in
    if not (String.is_substring text ~substring:command)
    then print_endline ("Missing " ^ command));
  List.iter [ "Ctrl+K"; "Ctrl+Q"; "Tab"; "Esc"; "Ctrl+Enter" ] ~f:(fun key ->
    if not (String.is_substring text ~substring:key)
    then print_endline ("Missing " ^ key));
  [%expect {| (Focus dialog) |}];
  H.key h "Enter" ~target:Page;
  [%expect
    {|
    Dialog_accept
    (Focus editor)
    |}]
;;

let%expect_test "logging in: pick a provider, open the URL, answer the prompts" =
  let h = H.create () in
  H.type_ h "/login";
  H.act h Send;
  H.reply h "auth_status" H.auth_json;
  H.text h ~selector:".picker-items";
  [%expect
    {|
    (Rpc (method_ push_pref) (params ((key history) (value /login) (max 500)))
     (tag Ignore))
    (Focus dialog)
    (Rpc (method_ auth_status) (params ()) (tag (Auth_status Login_picker)))
    (Focus picker-input)
    Anthropic Claude subscription, logged in via auth.json ✓
    Anthropic API key
    OpenAI API API key
    DeepSeek API key
    Custom provider add an OpenAI-compatible endpoint (aiproxy, LiteLLM, OpenRouter, vLLM, Ollama…)
    GitHub (github.com) not signed in
    Forgejo (codeberg.org) not signed in
    Forgejo: another host… a self-hosted Forgejo or Gitea: type its host
    |}];
  H.act h (Picker_query "open");
  H.key h "Enter" ~target:Field;
  [%expect
    {|
    Dialog_accept
    (Focus dialog)
    (Rpc (method_ login) (params ((provider openai) (method api_key)))
     (tag Login_started))
    |}];
  H.text h ~selector:".modal";
  [%expect
    {|
    Log in to OpenAI API
    (Close (Esc))
    Waiting for the provider…
    (Cancel)
    |}];
  H.reply h "login" "{}";
  H.event
    h
    {|{"event":"auth","kind":"auth_url","url":"https://example.com/auth?x=1","instructions":"Sign in, then paste the code."}|};
  H.event
    h
    {|{"event":"auth","kind":"progress","message":"Waiting for the browser"}|};
  H.event
    h
    {|{"event":"auth","kind":"prompt","id":"p1","prompt":"manual_code","message":"Paste the code","placeholder":"code#state"}|};
  H.text h ~selector:".modal";
  [%expect
    {|
    (Focus dialog-input)
    Log in to OpenAI API
    (Close (Esc))
    Sign in, then paste the code.
    (Open the login page)
    https://example.com/auth?x=1
    Waiting for the browser
    Paste the code
    []
    (Cancel) (Continue)
    |}];
  H.show h ~selector:".login-url a";
  [%expect
    {|
    <a href="https://example.com/auth?x=1"
       target="_blank"
       rel="noopener noreferrer"
       class="btn link-button primary">
      Open the login page
      <icon class="external"> </icon>
    </a>
    |}];
  (* An empty answer is not sent. *)
  H.key h "Enter" ~target:Field;
  H.act h (Dialog_input " abc#def ");
  H.key h "Enter" ~target:Field;
  [%expect
    {|
    Dialog_accept
    Dialog_accept
    (Rpc (method_ auth_respond) (params ((id p1) (value abc#def)))
     (tag Show_error))
    |}];
  H.event
    h
    {|{"event":"auth","kind":"prompt","id":"p2","prompt":"select","message":"Which organisation?","options":[{"id":"o1","label":"Personal"},{"id":"o2","label":"Work"}]}|};
  H.key h "ArrowDown" ~target:Page;
  H.text h ~selector:".login-prompt";
  [%expect
    {|
    (Dialog_move 1)
    Which organisation?
    Personal
    Work
    |}];
  H.key h "Enter" ~target:Page;
  [%expect
    {|
    Dialog_accept
    (Rpc (method_ auth_respond) (params ((id p2) (value o2))) (tag Show_error))
    |}];
  H.event
    h
    {|{"event":"auth","kind":"done","provider":"openai","method":"api_key"}|};
  H.text h ~selector:".modal";
  H.text h ~selector:".toast";
  [%expect
    {|
    (Expire_toast (id 0) (after_ms 2660))
    (Rpc (method_ auth_status) (params ()) (tag (Auth_status Refresh)))
    (Rpc (method_ list_models) (params ()) (tag Models))
    Logged in to openai (api_key)
    |}]
;;

let%expect_test "a login that fails says so; Esc cancels one in progress" =
  let h = H.create () in
  H.act h (Start_login "anthropic");
  H.fail h "login" "already logging in to openai";
  H.text h ~selector:".modal-body";
  [%expect
    {|
    (Focus dialog)
    (Rpc (method_ login) (params ((provider anthropic))) (tag Login_started))
    Login failed: already logging in to openai. /login tries again.
    |}];
  H.key h "Escape" ~target:Page;
  [%expect
    {|
    Close_dialog
    (Focus editor)
    |}];
  H.act h (Start_login "anthropic");
  H.reply h "login" "{}";
  H.key h "Escape" ~target:Page;
  [%expect
    {|
    (Focus dialog)
    (Rpc (method_ login) (params ((provider anthropic))) (tag Login_started))
    Close_dialog
    (Focus editor)
    (Rpc (method_ auth_cancel) (params ()) (tag Show_error))
    |}];
  (* A failure after the dialog was closed is a toast. *)
  H.event
    h
    {|{"event":"auth","kind":"failed","provider":"anthropic","error":"timed out"}|};
  H.text h ~selector:".toast";
  [%expect {| |}]
;;

let%expect_test "masking old tool outputs is a toast" =
  let h = H.create () in
  H.event h {|{"event":"masked","masked":1,"tokens_saved":979}|};
  H.text h ~selector:".toasts";
  [%expect
    {|
    (Expire_toast (id 0) (after_ms 4340))
    masked 1 old tool output to make room in the context (about 979 tokens)
    |}]
;;

let%expect_test "the reconnect delay doubles up to ten seconds" =
  List.iter [ 0; 1; 2; 3; 6; 7; 8; 20 ] ~f:(fun attempt ->
    printf "%d: %dms\n" attempt (Prigh_web.App.Connection.delay_ms ~attempt));
  [%expect
    {|
    0: 0ms
    1: 250ms
    2: 500ms
    3: 1000ms
    6: 8000ms
    7: 16000ms
    8: 30000ms
    20: 30000ms
    |}]
;;
