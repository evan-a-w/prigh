open! Core
open! Prigh_web
module H = Harness

(* The harness's additions to the conversation (environment notes, attached
   files, hand-overs, /review, ...) as margin notes rather than the
   user's words, and the commands that look at the working tree: /diff,
   /review and /init. *)

let run h command =
  H.type_ h command;
  H.act h Send
;;

let%expect_test "historical tool results remain readable as ordinary output" =
  let chat =
    Chat_harness.chat
      [ Agent_events.tool_end ~id:"old1" ~name:"update_plan" "Check the build"
      ; Agent_events.tool_end ~id:"old2" ~name:"goal_complete" "Tests passed"
      ]
  in
  Chat_harness.text ~selector:".tool-body" chat;
  [%expect
    {|
    Check the build
    Tests passed
    |}]
;;

let host_note =
  "[Environment: the tool host is now laptop, so tools run there and its \
   filesystem may differ from the one described above.]"
;;

let noted =
  sprintf
    {|{"type":"event","event":"message_start","message":{"role":"user","text":%s,"origin":{"body":"fix the build","notes":[{"kind":"host","title":"Tools now run on laptop","text":%s}],"attachments":[{"path":"Makefile"}]},"at":1791194280000}}|}
    (Jsonaf.to_string
       (`String
           (host_note
            ^ "\n\nfix the build\n\n<file path=\"Makefile\">\nall:\n</file>")))
    (Jsonaf.to_string (`String host_note))
;;

let source ~kind ~title text =
  sprintf
    {|{"type":"event","event":"message_start","message":{"role":"user","text":%s,"origin":{"source":{"kind":"%s","title":"%s"}}}}|}
    (Jsonaf.to_string (`String text))
    kind
    title
;;

let%expect_test
    "notes stand in the margin above the prompt, which shows only what the \
     user wrote"
  =
  let chat = Chat_harness.chat [ noted ] in
  Chat_harness.show chat;
  [%expect
    {|
    <div class="entries">
      <div data-entry="0" class="msg noted">
        <details data-kind="host" class="note">
          <summary>
            <span aria-hidden="true" class="glyph"> ⇄ </span>
            <span class="title"> Tools now run on laptop </span>
          </summary>
          <pre class="note-text">
            [Environment: the tool host is now laptop, so tools run there and its filesystem may differ from the one described above.]
          </pre>
        </details>
        <div class="msg user">
          <div class="attachments">
            <span title="Attached file" class="attachment">
              @Makefile
              <button type="button"
                      data-artifact-path="Makefile"
                      title="Create artifact"
                      aria-label="Create artifact"
                      class="artifact-promote">
                <icon class="package"> </icon>
              </button>
            </span>
          </div>
          <div dir="auto" class="bubble"> fix the build </div>
          <time title="Monday 5 October 2026, 11:58:00" datetime="2026-10-05T09:58:00Z" class="time"> 11:58 </time>
        </div>
      </div>
    </div>
    |}]
;;

let%expect_test "tools a model change added or removed, also an older backend's"
  =
  let notes kind title text =
    sprintf
      {|{"type":"event","event":"message_start","message":{"role":"user","text":%s,"origin":{"body":"go on","notes":[{"kind":"%s","title":"%s","text":%s}]}}}|}
      (Jsonaf.to_string (`String (text ^ "\n\ngo on")))
      kind
      title
      (Jsonaf.to_string (`String text))
  in
  let chat =
    Chat_harness.chat
      [ notes
          "tools"
          "Tools changed: web_search removed"
          "[Tools: the tools changed with the model. No longer available: \
           web_search.]"
      ; notes
          "editor"
          "File edits now use edit instead of apply_patch"
          "[Tools: edit replaces apply_patch for editing files; apply_patch is \
           no longer available.]"
      ]
  in
  Chat_harness.show ~selector:"details.note summary" chat;
  [%expect
    {|
    <summary>
      <span aria-hidden="true" class="glyph"> ± </span>
      <span class="title"> Tools changed: web_search removed </span>
    </summary>
    <summary>
      <span aria-hidden="true" class="glyph"> ± </span>
      <span class="title"> File edits now use edit instead of apply_patch </span>
    </summary>
    |}]
;;

let%expect_test
    "the harness's own messages are notes, the summary is the compaction fold"
  =
  let chat =
    Chat_harness.chat
      [ source
          ~kind:"goal_continuation"
          ~title:"Goal: continuing (3/20)"
          "[prigh goal: continuation 3 of 20] Continue working toward the goal"
      ; source
          ~kind:"reminder"
          ~title:"Reminder: disk"
          "[prigh reminder: disk, every 40 turns] Clean up disk space."
      ; source
          ~kind:"resume"
          ~title:"Usage limit reset: carrying on"
          "[prigh: the usage limit has reset.]"
      ; source
          ~kind:"review"
          ~title:"Review of changes against main"
          "[prigh review] Review the changes"
      ; source
          ~kind:"init"
          ~title:"Write or improve AGENTS.md"
          "[prigh init] Write an AGENTS.md"
      ; source
          ~kind:"shell"
          ~title:"Output of $ ls added to the context"
          "$ ls\na.ml"
      ; source
          ~kind:"summary"
          ~title:"Summary of the earlier conversation"
          "Summary of the conversation so far:\nWe fixed **the parser**."
      ]
  in
  Chat_harness.text chat;
  [%expect
    {|
    • Goal: continuing (3/20) [prigh goal: continuation 3 of 20] Continue working toward the goal ※ Reminder: disk [prigh reminder: disk, every 40 turns] Clean up disk space. ↻ Usage limit reset: carrying on [prigh: the usage limit has reset.] ⚑ Review of changes against main [prigh review] Review the changes ▤ Write or improve AGENTS.md [prigh init] Write an AGENTS.md $ Output of $ ls added to the context $ ls
    a.ml Context compacted We fixed the parser. We fixed the parser .
    |}]
;;

let diff_json =
  {|{"root":"/work","against":"HEAD","truncated":false,"diff":"diff --git a/src/a.ml b/src/a.ml\nindex 1..2 100644\n--- a/src/a.ml\n+++ b/src/a.ml\n@@ -1,2 +1,2 @@\n let x = 1\n-let y = 2\n+let y = 3\ndiff --git a/notes.txt b/notes.txt\nnew file mode 100644\nindex 0..1\n--- /dev/null\n+++ b/notes.txt\n@@ -0,0 +1 @@\n+hello\n"}|}
;;

let%expect_test
    "/diff opens the changes file by file; none, or not a repository, is a \
     toast"
  =
  let h = H.create () in
  run h "/diff";
  H.reply h "git_diff" diff_json;
  H.show h ~selector:".diff-dialog";
  [%expect
    {|
    (Rpc (method_ push_pref) (params ((key history) (value /diff) (max 500)))
     (tag Ignore))
    (Expire_toast (id 0) (after_ms 2500))
    (Rpc (method_ git_diff) (params ()) (tag Git_diff))
    (Focus dialog)
    <div id="dialog"
         data-slot="dialog-content"
         role="dialog"
         aria-modal="true"
         aria-label="Changes"
         tabindex="-1"
         class="diff-dialog modal">
      <header data-slot="dialog-header" class="modal-head">
        <h2 data-slot="dialog-title"> Changes </h2>
        <button type="button" title="Close (Esc)" aria-label="Close" class="btn ghost icon" @on_click>
          <icon class="close"> </icon>
        </button>
      </header>
      <div class="modal-body">
        <p class="dialog-note">
          <span class="root"> /work </span>
           against HEAD
          <span class="summary"> 2 files changed, +2 −1 </span>
        </p>
        <details class="diff-file" #open="true">
          <summary>
            <span class="path"> src/a.ml </span>
            <span class="add count"> +1 </span>
            <span class="count del"> −1 </span>
          </summary>
          <div class="diff-view">
            <table class="diff">
              <tbody>
                <tr class="hunk">
                  <td colspan="3">
                    <span class="hunk-range"> @@ -1,2 +1,2 @@ </span>
                  </td>
                </tr>
                <tr class="same">
                  <td class="ln"> 1 </td>
                  <td aria-hidden="true" class="sign">   </td>
                  <td class="text">
                    <span class="hl-kw"> let </span>
                     x =
                    <span class="hl-num"> 1 </span>
                  </td>
                </tr>
                <tr class="del">
                  <td class="ln old"> 2 </td>
                  <td aria-hidden="true" class="sign"> - </td>
                  <td class="text">
                    <span class="hl-kw"> let </span>
                     y =
                    <span class="wd">
                      <span class="hl-num"> 2 </span>
                    </span>
                  </td>
                </tr>
                <tr class="add">
                  <td class="ln"> 2 </td>
                  <td aria-hidden="true" class="sign"> + </td>
                  <td class="text">
                    <span class="hl-kw"> let </span>
                     y =
                    <span class="wd">
                      <span class="hl-num"> 3 </span>
                    </span>
                  </td>
                </tr>
              </tbody>
            </table>
          </div>
        </details>
        <details class="diff-file" #open="true">
          <summary>
            <span class="path"> notes.txt </span>
            <span data-slot="badge"
                  class="[&>svg]:pointer-events-none [&>svg]:size-3! [a]:hover:bg-muted [a]:hover:text-muted-foreground aria-invalid:border-destructive aria-invalid:ring-destructive/20 border border-border chip dark:aria-invalid:ring-destructive/40 focus-visible:border-ring focus-visible:ring-[3px] focus-visible:ring-ring/50 font-medium gap-1 group/badge h-5 has-data-[icon=inline-end]:pr-1.5 has-data-[icon=inline-start]:pl-1.5 inline-flex items-center justify-center overflow-hidden px-2 py-0.5 rounded-4xl shrink-0 text-foreground text-xs transition-all w-fit whitespace-nowrap"> new </span>
            <span class="add count"> +1 </span>
            <span class="count del"> −0 </span>
          </summary>
          <div class="diff-view">
            <table class="diff">
              <tbody>
                <tr class="hunk">
                  <td colspan="3">
                    <span class="hunk-range"> @@ -0,0 +1 @@ </span>
                  </td>
                </tr>
                <tr class="add">
                  <td class="ln"> 1 </td>
                  <td aria-hidden="true" class="sign"> + </td>
                  <td class="text"> hello </td>
                </tr>
              </tbody>
            </table>
          </div>
        </details>
      </div>
      <footer data-slot="dialog-footer" class="modal-buttons">
        <span class="keys-hint"> /diff PATH shows one file or directory </span>
        <button type="button"
                title="Approve and comment file by file (Alt+R, /review)"
                class="btn small"
                @on_click> Review </button>
        <button type="button" class="btn primary" @on_click> Done </button>
      </footer>
    </div>
    |}];
  H.act h Close_dialog;
  run h "/diff src";
  H.reply
    h
    "git_diff"
    {|{"root":"/work","against":"HEAD","truncated":false,"diff":""}|};
  run h "/diff";
  H.fail
    h
    "git_diff"
    "not a git repository: /work (git init starts one, or /cd into one)";
  H.text h ~selector:".toast";
  [%expect
    {|
    (Focus editor)
    (Rpc (method_ list_paths) (params ((prefix src))) (tag (Paths src)))
    (Rpc (method_ push_pref)
     (params ((key history) (value "/diff src") (max 500))) (tag Ignore))
    (Expire_toast (id 1) (after_ms 2500))
    (Rpc (method_ git_diff) (params ((path src))) (tag Git_diff))
    (Expire_toast (id 2) (after_ms 2780))
    (Rpc (method_ push_pref) (params ((key history) (value /diff) (max 500)))
     (tag Ignore))
    (Expire_toast (id 3) (after_ms 2500))
    (Rpc (method_ git_diff) (params ()) (tag Git_diff))
    No changes in /work against HEAD
    Not a git repository: /work (git init starts one, or /cd into one) (Dismiss)
    |}]
;;

let%expect_test
    "/review and /init: refused ones go back to the editor; a busy agent \
     queues them"
  =
  let h = H.create () in
  run h "/review main look at errors";
  H.fail h "review" "nothing to review: no changes against main in /work";
  H.text h ~selector:".toast";
  H.text h ~selector:".composer";
  [%expect
    {|
    (Rpc (method_ push_pref)
     (params ((key history) (value "/review main look at errors") (max 500)))
     (tag Ignore))
    (Expire_toast (id 0) (after_ms 2780))
    (Rpc (method_ review) (params ((args "main look at errors")))
     (tag (Command_prompt "/review main look at errors")))
    Nothing to review: no changes against main in /work. /review main look at errors is back in the editor. (Dismiss)
    [/review main look at errors]
    (Add files or images (or paste, or drop them here))
    (Opus 5.5)
    (Send (Enter))
    (/work work) (main) (Temporary)
    (backend)
    (0%) Ready
    Context 0 / 200k
    0% used · compacts at 160k (80%)
    This session $0.00
    Tokens 0 in · 0 out
    Status Ready
    Reasoning Medium
    Mode Auto: never asks
    Model Claude Opus 5.5
    Branch main
    /compact to free context (Details)
    |}];
  H.quiet h (fun () -> H.act h (Set_draft ""));
  H.event
    h
    (sprintf
       {|{"event":"state","state":%s}|}
       (H.state_json ~fields:[ "running", `True ] ()));
  run h "/init";
  H.reply h "init" "{}";
  H.text h ~selector:".toast";
  [%expect
    {|
    (Rpc (method_ push_pref) (params ((key history) (value /init) (max 500)))
     (tag Ignore))
    (Rpc (method_ init) (params ()) (tag (Command_prompt /init)))
    (Expire_toast (id 2) (after_ms 3220))
    Queued: it starts when the current run ends
    |}]
;;

let%expect_test
    "notifications: asked for from /notify on, raised only while the tab is \
     hidden, counted in the title until it is seen"
  =
  let h = H.create () in
  H.act h (Set_notification_permission "default");
  run h "/notify";
  H.text h ~selector:".toast";
  [%expect
    {|
    (Rpc (method_ push_pref) (params ((key history) (value /notify) (max 500)))
     (tag Ignore))
    (Expire_toast (id 0) (after_ms 4700))
    Notifications are on, but the browser has not been asked yet: /notify on asks it
    |}];
  run h "/notify on";
  H.act h (Notification_permission "granted");
  H.text h ~selector:".toast";
  [%expect
    {|
    (Rpc (method_ push_pref)
     (params ((key history) (value "/notify on") (max 500))) (tag Ignore))
    (Cache_prefs (((key web.notify) (value (true)))))
    (Rpc (method_ set_prefs) (params ((prefs ((web.notify true)))))
     (tag Show_error))
    Request_notification_permission
    (Expire_toast (id 1) (after_ms 6000))
    Notifications are on, but the browser has not been asked yet: /notify on asks it
    Notifications are on: the browser tells you when a turn ends, a tool waits for you or background work finishes while this tab is hidden
    |}];
  let finish () =
    H.event
      h
      {|{"event":"agent_end","messages":[{"role":"assistant","content":[{"type":"text","text":"All tests pass."}],"stop_reason":{"type":"end_turn"},"usage":{"input":1,"output":1,"cache_read":0},"model":"m"}]}|}
  in
  (* Seen: nothing. *)
  finish ();
  [%expect {| |}];
  H.act h (Page_hidden true);
  finish ();
  H.event
    h
    {|{"event":"tool_confirm","call_id":"c1","name":"bash","summary":"rm -rf build"}|};
  H.event
    h
    {|{"event":"ask_user","call_id":"q1","questions":[{"question":"Which database?","options":[{"label":"SQLite"}]}]}|};
  [%expect
    {|
    (Set_title "(1) prigh")
    (Notify ((title "prigh: done in work") (body "All tests pass.")))
    (Focus confirm)
    (Set_title "(2) prigh")
    (Notify
     ((title "prigh: waiting for you in work")
      (body "Allow bash: rm -rf build?")))
    (Set_title "(3) prigh")
    (Notify
     ((title "prigh: a question for you in work") (body "Which database?")))
    |}];
  H.act h (Page_hidden false);
  [%expect
    {|
    (Set_title prigh)
    Probe_connection
    |}];
  (* Off: the title still counts, no notification. *)
  run h "/notify off";
  H.act h (Page_hidden true);
  finish ();
  H.act h (Page_hidden false);
  [%expect
    {|
    (Rpc (method_ push_pref)
     (params ((key history) (value "/notify off") (max 500))) (tag Ignore))
    (Cache_prefs (((key web.notify) (value (false)))))
    (Rpc (method_ set_prefs) (params ((prefs ((web.notify false)))))
     (tag Show_error))
    (Expire_toast (id 2) (after_ms 3220))
    (Set_title "(1) prigh")
    (Set_title prigh)
    Probe_connection
    |}]
;;

let%expect_test
    "notifications the browser refuses say how to allow them; the account menu \
     turns them on and off"
  =
  let h = H.create () in
  H.act
    h
    (Restore_prefs
       { prefs = [ { key = Pref_sync.Key.notify; value = Some `False } ]
       ; legacy = false
       });
  H.act h (Set_notification_permission "denied");
  H.act h Open_accounts;
  H.act h (Picker_choose "notify on");
  H.text h ~selector:".toast";
  [%expect
    {|
    (Apply_theme
     ((name Original) (accent (Preset Orange)) (radius Default) (sans Recursive)
      (mono Recursive)))
    (Focus dialog)
    (Focus editor)
    (Focus editor)
    (Cache_prefs (((key web.notify) (value (true)))))
    (Rpc (method_ set_prefs) (params ((prefs ((web.notify true)))))
     (tag Show_error))
    The browser blocks notifications for this page: allow them in its site settings (the icon left of the address), then /notify on (Dismiss)
    |}];
  H.act h (Set_notification_permission "unsupported");
  run h "/notify";
  run h "/notify loud";
  H.text h ~selector:".toast";
  [%expect
    {|
    (Rpc (method_ push_pref) (params ((key history) (value /notify) (max 500)))
     (tag Ignore))
    (Expire_toast (id 1) (after_ms 6000))
    (Rpc (method_ push_pref)
     (params ((key history) (value "/notify loud") (max 500))) (tag Ignore))
    This browser cannot show notifications here (they need https or localhost); the tab's title still counts what happened
    Unknown /notify argument “loud”: /notify on or /notify off (/notify alone says what is on) (Dismiss)
    |}]
;;

let%expect_test "the note that the user changed client is the model's alone" =
  let client_note =
    "[Client: the user is on prigh-web, which renders render_ui components \
     inline.]"
  in
  let message notes =
    sprintf
      {|{"type":"event","event":"message_start","message":{"role":"user","text":%s,"origin":{"body":"hello","notes":[%s]}}}|}
      (Jsonaf.to_string (`String (client_note ^ "\n\nhello")))
      (String.concat ~sep:"," notes)
  in
  let note kind title =
    sprintf
      {|{"kind":"%s","title":"%s","text":%s}|}
      kind
      title
      (Jsonaf.to_string (`String client_note))
  in
  let chat =
    Chat_harness.chat
      [ message [ note "client" "Using prigh-web" ]
      ; message
          [ note "client" "Using prigh-web"
          ; note "host" "Tools now run on laptop"
          ]
      ]
  in
  Chat_harness.show chat;
  [%expect
    {|
    <div class="entries">
      <div data-entry="0" class="msg user">
        <div dir="auto" class="bubble"> hello </div>
      </div>
      <div data-entry="1" class="msg noted">
        <details data-kind="host" class="note">
          <summary>
            <span aria-hidden="true" class="glyph"> ⇄ </span>
            <span class="title"> Tools now run on laptop </span>
          </summary>
          <pre class="note-text">
            [Client: the user is on prigh-web, which renders render_ui components inline.]
          </pre>
        </details>
        <div class="msg user">
          <div dir="auto" class="bubble"> hello </div>
        </div>
      </div>
    </div>
    |}]
;;

let%expect_test
    "in a subagent's transcript, what the user sent it is a plain prompt; the \
     main agent's message keeps its note"
  =
  let message ~title body =
    sprintf
      {|{"type":"event","event":"message_start","message":{"role":"user","text":%s,"origin":{"body":%s,"notes":[{"kind":"steer","title":"%s","text":"[A message for you.]"}]}}}|}
      (Jsonaf.to_string (`String ("[A message for you.]\n\n" ^ body)))
      (Jsonaf.to_string (`String body))
      title
  in
  let chat =
    Chat_harness.chat
      [ message ~title:"Main agent (steer)" "count to three"
      ; message ~title:"You (steer)" "now count to five"
      ]
  in
  Chat_harness.show chat;
  [%expect
    {|
    <div class="entries">
      <div data-entry="0" class="msg noted">
        <details data-kind="steer" class="note">
          <summary>
            <span aria-hidden="true" class="glyph"> → </span>
            <span class="title"> Main agent (steer) </span>
          </summary>
          <pre class="note-text"> [A message for you.] </pre>
        </details>
        <div class="msg user">
          <div dir="auto" class="bubble"> count to three </div>
        </div>
      </div>
      <div data-entry="1" class="msg user">
        <div dir="auto" class="bubble"> now count to five </div>
      </div>
    </div>
    |}]
;;
