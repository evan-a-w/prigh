open! Core
open Prigh_web

let show ?running events =
  Chat_harness.show ~selector:".tool" (Chat_harness.chat ?running events)
;;

let%expect_test "bash: arguments streaming, then running with live output" =
  let chat =
    Chat_harness.chat
      ~running:true
      [ {|{"event":"message_update","partial":{"role":"assistant","content":[{"type":"tool_call","id":"c1","name":"bash","arguments":"{\"command\":\"ls && ec"}],"stop_reason":{"type":"end_turn"},"usage":{"input":0,"output":0,"cache_read":0},"model":"m"},"delta":{"type":"tool_call_delta","index":0,"arguments":"ls && ec"}}|}
      ]
  in
  Chat_harness.show ~selector:".tool" chat;
  [%expect
    {|
    <div class="running tool tool-bash">
      <div class="tool-head">
        <span aria-hidden="true" class="lamp"> </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="terminal"> </icon>
        </span>
        <span class="name"> bash </span>
        <span class="arg command"> ls && ec </span>
      </div>
    </div>
    |}];
  let chat =
    List.fold
      ~init:chat
      ~f:Chat_harness.apply
      [ {|{"event":"message_end","message":{"role":"assistant","content":[{"type":"tool_call","id":"c1","name":"bash","arguments":"{\"command\":\"ls && echo done\"}"}],"stop_reason":{"type":"tool_use"},"usage":{"input":0,"output":0,"cache_read":0},"model":"m"}}|}
      ; {|{"type":"event","event":"tool_start","call":{"id":"c1","name":"bash","arguments":"{\"command\":\"ls && echo done\"}"}}|}
      ; {|{"type":"event","event":"tool_output","call_id":"c1","chunk":"app.ml.orig\nhome\nnotes.md\npic.png\npw\nscript.json\nscript-stream.json\nserver.log\nserve.sh\nshoot.sh\nshots\nsrc\n"}|}
      ]
  in
  Chat_harness.show ~selector:".tool" chat;
  [%expect
    {|
    <div data-slot="collapsible" data-state="open" class="open running tool tool-bash">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c1#open"
              aria-expanded="true"
              class="tool-head">
        <span aria-hidden="true" class="lamp"> </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="terminal"> </icon>
        </span>
        <span class="name"> bash </span>
        <span class="arg command"> ls && echo done </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div class="clipped from-end live output">
          <div class="earlier"> 6 earlier lines </div>
          <pre> script-stream.json
    server.log
    serve.sh
    shoot.sh
    shots
    src </pre>
        </div>
      </div>
    </div>
    |}];
  Chat_harness.show
    ~selector:".tool"
    (Chat_harness.apply
       chat
       {|{"type":"event","event":"tool_end","call":{"id":"c1","name":"bash","arguments":"{\"command\":\"ls && echo done\"}"},"result":{"role":"tool_result","tool_call_id":"c1","tool_name":"bash","text":"app.ml.orig\nhome\nnotes.md\npic.png\npw\nscript.json\nscript-stream.json\nserver.log\nserve.sh\nshoot.sh\nshots\nsrc\ndone\n","is_error":false}}|});
  [%expect
    {|
    <div data-slot="collapsible" data-state="open" class="ok open tool tool-bash">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c1#open"
              aria-expanded="true"
              class="tool-head">
        <span title="Done" role="img" aria-label="Done" class="done mark">
          <icon class="check"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="terminal"> </icon>
        </span>
        <span class="name"> bash </span>
        <span class="arg command"> ls && echo done </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div class="clipped from-start output">
          <pre> app.ml.orig
    home
    notes.md
    pic.png
    pw
    script.json </pre>
          <button type="button" data-fold="c1" aria-expanded="false" class="fold">
            <span class="chev"> </span>
            <span>
              Show all
              <span class="count"> 13 </span>
               lines
            </span>
          </button>
        </div>
      </div>
    </div>
    |}]
;;

let%expect_test
    "bash: a failure shows how it ended; multi-line commands in full"
  =
  show
    [ {|{"type":"event","event":"tool_end","call":{"id":"c9","name":"bash","arguments":"{\"command\":\"cat missing.txt\"}"},"result":{"role":"tool_result","tool_call_id":"c9","tool_name":"bash","text":"cat: missing.txt: No such file or directory\n[exit code 1]","is_error":true}}|}
    ; {|{"type":"event","event":"tool_end","call":{"id":"c2","name":"bash","arguments":"{\"command\":\"cd src\nmake\",\"timeout\":5}"},"result":{"role":"tool_result","tool_call_id":"c2","tool_name":"bash","text":"building\n[timed out after 5s]","is_error":true}}|}
    ];
  [%expect
    {|
    <div data-slot="collapsible" data-state="open" class="error open tool tool-bash">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c9#open"
              aria-expanded="true"
              class="tool-head">
        <span title="Failed" role="img" aria-label="Failed" class="failed mark">
          <icon class="cross"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="terminal"> </icon>
        </span>
        <span class="name"> bash </span>
        <span class="arg command"> cat missing.txt </span>
        <span class="bad chip"> exit code 1 </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div class="error output">
          <pre> cat: missing.txt: No such file or directory </pre>
        </div>
      </div>
    </div>
    <div data-slot="collapsible" data-state="open" class="error open tool tool-bash">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c2#open"
              aria-expanded="true"
              class="tool-head">
        <span title="Failed" role="img" aria-label="Failed" class="failed mark">
          <icon class="cross"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="terminal"> </icon>
        </span>
        <span class="name"> bash </span>
        <span class="arg command"> cd src … </span>
        <span class="bad chip"> timed out after 5s </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <pre class="command"> cd src
    make </pre>
        <div class="error output">
          <pre> building </pre>
        </div>
      </div>
    </div>
    |}]
;;

let%expect_test "bash in the background: the job it started" =
  show
    ~running:true
    [ {|{"type":"event","event":"tool_start","call":{"id":"c10","name":"bash","arguments":"{\"command\":\"sleep 1; echo bg finished\",\"background\":true}"}}|}
    ];
  [%expect
    {|
    <div class="running tool tool-bash">
      <div class="tool-head">
        <span aria-hidden="true" class="lamp"> </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="terminal"> </icon>
        </span>
        <span class="name"> bash </span>
        <span class="arg command"> sleep 1; echo bg finished </span>
      </div>
    </div>
    |}];
  show
    [ {|{"type":"event","event":"tool_end","call":{"id":"c10","name":"bash","arguments":"{\"command\":\"sleep 1; echo bg finished\",\"background\":true}"},"result":{"role":"tool_result","tool_call_id":"c10","tool_name":"bash","text":"started job j1: sleep 1; echo bg finished; its output is being recorded; you will be notified when it exits. Use job_output to peek, job_kill to stop it.","is_error":false}}|}
    ];
  [%expect
    {|
    <div class="ok tool tool-bash">
      <div class="tool-head">
        <span title="Done" role="img" aria-label="Done" class="done mark">
          <icon class="check"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="terminal"> </icon>
        </span>
        <span class="name"> bash </span>
        <span class="arg command"> sleep 1; echo bg finished </span>
      </div>
      <button type="button" data-inspect-job="j1"> Inspect j1 </button>
    </div>
    |}]
;;

let%expect_test "a foreground bash moved to the background: its job and output" =
  show
    [ {|{"type":"event","event":"tool_end","call":{"id":"c11","name":"bash","arguments":"{\"command\":\"make all\"}"},"result":{"role":"tool_result","tool_call_id":"c11","tool_name":"bash","text":"still running after 30s, so it was moved to the background as job j3 (not restarted: it keeps running). Output so far (last 2 of 40 lines):\nbuilding 39\nbuilding 40\nIts report ([job j3 exited ...] and its last lines) is delivered to you when it exits: keep working on something else or end your turn. job_output shows more output, job_kill stops it.","is_error":false}}|}
    ];
  [%expect
    {|
    <div data-slot="collapsible" data-state="open" class="ok open tool tool-bash">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c11#open"
              aria-expanded="true"
              title="moved to the background after 30s"
              class="tool-head">
        <span title="Done" role="img" aria-label="Done" class="done mark">
          <icon class="check"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="terminal"> </icon>
        </span>
        <span class="name"> bash </span>
        <span class="arg command"> make all </span>
        <span class="chev">  </span>
      </button>
      <button type="button" data-inspect-job="j3"> Inspect j3 </button>
      <div data-slot="collapsible-content" class="tool-body">
        <span class="details"> moved to the background after 30s </span>
        <div class="output">
          <pre> building 39
    building 40 </pre>
        </div>
      </div>
    </div>
    |}]
;;

let%expect_test "long output: the middle folds behind \"N more lines\"" =
  let text = List.init 30 ~f:(sprintf "line %d") |> String.concat ~sep:"\\n" in
  show
    [ sprintf
        {|{"event":"tool_end","call":{"id":"c1","name":"bash","arguments":"{\"command\":\"seq\"}"},"result":{"role":"tool_result","tool_call_id":"c1","tool_name":"bash","text":"%s","is_error":false}}|}
        text
    ];
  [%expect
    {|
    <div data-slot="collapsible" data-state="open" class="ok open tool tool-bash">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c1#open"
              aria-expanded="true"
              class="tool-head">
        <span title="Done" role="img" aria-label="Done" class="done mark">
          <icon class="check"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="terminal"> </icon>
        </span>
        <span class="name"> bash </span>
        <span class="arg command"> seq </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div class="clipped from-start output">
          <pre> line 0
    line 1
    line 2
    line 3
    line 4
    line 5 </pre>
          <button type="button" data-fold="c1" aria-expanded="false" class="fold">
            <span class="chev"> </span>
            <span>
              Show all
              <span class="count"> 30 </span>
               lines
            </span>
          </button>
        </div>
      </div>
    </div>
    |}]
;;

let%expect_test "read: text folded, images as thumbnails, ranges, errors" =
  show
    [ {|{"type":"event","event":"tool_end","call":{"id":"c2","name":"read","arguments":"{\"path\":\"notes.md\"}"},"result":{"role":"tool_result","tool_call_id":"c2","tool_name":"read","text":"# Notes\nSome notes about the project.\n","is_error":false}}|}
    ; {|{"type":"event","event":"tool_end","call":{"id":"c3","name":"read","arguments":"{\"path\":\"pic.png\"}"},"result":{"role":"tool_result","tool_call_id":"c3","tool_name":"read","text":"Read image file [image/png, 320x200]","is_error":false,"images":[{"mime_type":"image/png","data":"iVBORw0KGgo="}]}}|}
    ; {|{"event":"tool_end","call":{"id":"c4","name":"read","arguments":"{\"path\":\"big.ml\",\"offset\":10,\"limit\":20}"},"result":{"role":"tool_result","tool_call_id":"c4","tool_name":"read","text":"x","is_error":false}}|}
    ; {|{"event":"tool_end","call":{"id":"c5","name":"read","arguments":"{\"path\":\"nope.txt\"}"},"result":{"role":"tool_result","tool_call_id":"c5","tool_name":"read","text":"file not found: nope.txt","is_error":true}}|}
    ];
  [%expect
    {|
    <div data-slot="collapsible" data-state="open" class="ok open tool tool-read">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c2#open"
              aria-expanded="true"
              class="tool-head">
        <span title="Done" role="img" aria-label="Done" class="done mark">
          <icon class="check"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="file_text"> </icon>
        </span>
        <span class="name"> read </span>
        <span class="arg path"> notes.md </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div class="clipped from-start output">
          <button type="button" data-fold="c2" aria-expanded="false" class="fold">
            <span class="chev"> </span>
            <span>
              Show
              <span class="count"> 2 </span>
               lines
            </span>
          </button>
        </div>
      </div>
    </div>
    <div data-slot="collapsible" data-state="open" class="ok open tool tool-read">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c3#open"
              aria-expanded="true"
              class="tool-head">
        <span title="Done" role="img" aria-label="Done" class="done mark">
          <icon class="check"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="file_text"> </icon>
        </span>
        <span class="name"> read </span>
        <span class="arg path"> pic.png </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div data-viewer-group="" class="images">
          <button type="button"
                  title="[image: image/png, 8 B]"
                  aria-label="View [image: image/png, 8 B]"
                  data-viewer=""
                  data-viewer-draw=""
                  class="image">
            <img src="data:image/png;base64,iVBORw0KGgo=" alt="[image: image/png, 8 B]" class="thumb"/>
          </button>
        </div>
        <span class="caption"> Read image file [image/png, 320x200] </span>
      </div>
    </div>
    <div data-slot="collapsible" data-state="open" class="ok open tool tool-read">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c4#open"
              aria-expanded="true"
              title="lines 10–29"
              class="tool-head">
        <span title="Done" role="img" aria-label="Done" class="done mark">
          <icon class="check"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="file_text"> </icon>
        </span>
        <span class="name"> read </span>
        <span class="arg path"> big.ml </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <span class="details"> lines 10–29 </span>
        <div class="output">
          <pre> x </pre>
        </div>
      </div>
    </div>
    <div data-slot="collapsible" data-state="open" class="error open tool tool-read">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c5#open"
              aria-expanded="true"
              class="tool-head">
        <span title="Failed" role="img" aria-label="Failed" class="failed mark">
          <icon class="cross"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="file_text"> </icon>
        </span>
        <span class="name"> read </span>
        <span class="arg path"> nope.txt </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div class="error output">
          <pre> file not found: nope.txt </pre>
        </div>
      </div>
    </div>
    |}]
;;

let%expect_test "write: the path, a preview, whether it replaced a file" =
  show
    [ {|{"type":"event","event":"tool_end","call":{"id":"c4","name":"write","arguments":"{\"path\":\"hello.py\",\"content\":\"import sys\\n\\nprint('hello', sys.argv[1:])\\n\"}"},"result":{"role":"tool_result","tool_call_id":"c4","tool_name":"write","text":"wrote 3 lines to /tmp/chatT/hello.py","is_error":false}}|}
    ; {|{"event":"tool_end","call":{"id":"c5","name":"write","arguments":"{\"path\":\"a.txt\",\"content\":\"x\"}"},"result":{"role":"tool_result","tool_call_id":"c5","tool_name":"write","text":"overwrote 1 line to /w/a.txt","is_error":false}}|}
    ];
  [%expect
    {|
    <div data-slot="collapsible" data-state="open" class="ok open tool tool-write">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c4#open"
              aria-expanded="true"
              class="tool-head">
        <span title="Done" role="img" aria-label="Done" class="done mark">
          <icon class="check"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="file_pen"> </icon>
        </span>
        <span class="name"> write </span>
        <span class="arg path"> hello.py </span>
        <span class="chip"> 3 lines </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div class="output">
          <pre> import sys

    print('hello', sys.argv[1:]) </pre>
        </div>
      </div>
    </div>
    <div data-slot="collapsible" data-state="open" class="ok open tool tool-write">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c5#open"
              aria-expanded="true"
              title="overwrote the file"
              class="tool-head">
        <span title="Done" role="img" aria-label="Done" class="done mark">
          <icon class="check"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="file_pen"> </icon>
        </span>
        <span class="name"> write </span>
        <span class="arg path"> a.txt </span>
        <span class="chip"> 1 line </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <span class="details"> overwrote the file </span>
        <div class="output">
          <pre> x </pre>
        </div>
      </div>
    </div>
    |}]
;;

let%expect_test "write: content shown as it streams" =
  show
    ~running:true
    [ {|{"event":"message_update","partial":{"role":"assistant","content":[{"type":"tool_call","id":"c1","name":"write","arguments":"{\"path\":\"notes.txt\",\"content\":\"one\\ntwo\\nthr"}],"stop_reason":{"type":"end_turn"},"usage":{"input":0,"output":0,"cache_read":0},"model":"m"},"delta":{"type":"tool_call_delta","index":0,"arguments":"thr"}}|}
    ];
  [%expect
    {|
    <div data-slot="collapsible" data-state="open" class="open running tool tool-write">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c1#open"
              aria-expanded="true"
              class="tool-head">
        <span aria-hidden="true" class="lamp"> </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="file_pen"> </icon>
        </span>
        <span class="name"> write </span>
        <span class="arg path"> notes.txt </span>
        <span class="chip"> 3 lines </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div class="live output">
          <pre> one
    two
    thr </pre>
        </div>
      </div>
    </div>
    |}]
;;

let%expect_test "edit: the diff it returned, or its edits before it has run" =
  let call =
    {|{"id":"c5","name":"edit","arguments":"{\"path\":\"src/app.ml\",\"edits\":[{\"old_text\":\"let greet name = \\\"Hello, \\\" ^ name\",\"new_text\":\"let salute name = \\\"Hi, \\\" ^ name\"},{\"old_text\":\"  print_endline (greet \\\"world\\\");\",\"new_text\":\"  print_endline (salute \\\"world\\\");\"}]}"}|}
  in
  show ~running:true [ sprintf {|{"event":"tool_start","call":%s}|} call ];
  [%expect
    {|
    <div data-slot="collapsible" data-state="open" class="open running tool tool-edit">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c5#open"
              aria-expanded="true"
              class="tool-head">
        <span aria-hidden="true" class="lamp"> </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="file_pen"> </icon>
        </span>
        <span class="name"> edit </span>
        <span class="arg path"> src/app.ml </span>
        <span class="add chip"> +2 </span>
        <span class="chip del"> −2 </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div class="diff-view">
          <table class="diff">
            <tbody>
              <tr class="hunk">
                <td colspan="2"> edit 1 </td>
              </tr>
              <tr class="del">
                <td aria-hidden="true" class="sign"> - </td>
                <td class="text">
                  <span class="hl-kw"> let </span>

                  <span class="wd"> greet </span>
                   name =
                  <span class="hl-str"> " </span>
                  <span class="wd">
                    <span class="hl-str"> Hello </span>
                  </span>
                  <span class="hl-str"> , " </span>
                   ^ name
                </td>
              </tr>
              <tr class="add">
                <td aria-hidden="true" class="sign"> + </td>
                <td class="text">
                  <span class="hl-kw"> let </span>

                  <span class="wd"> salute </span>
                   name =
                  <span class="hl-str"> " </span>
                  <span class="wd">
                    <span class="hl-str"> Hi </span>
                  </span>
                  <span class="hl-str"> , " </span>
                   ^ name
                </td>
              </tr>
              <tr class="hunk">
                <td colspan="2"> edit 2 </td>
              </tr>
              <tr class="del">
                <td aria-hidden="true" class="sign"> - </td>
                <td style="--hang: 4ch" class="text">
                    print_endline (
                  <span class="wd"> greet </span>

                  <span class="hl-str"> "world" </span>
                  );
                </td>
              </tr>
              <tr class="add">
                <td aria-hidden="true" class="sign"> + </td>
                <td style="--hang: 4ch" class="text">
                    print_endline (
                  <span class="wd"> salute </span>

                  <span class="hl-str"> "world" </span>
                  );
                </td>
              </tr>
            </tbody>
          </table>
        </div>
      </div>
    </div>
    |}];
  show
    [ sprintf
        {|{"type":"event","event":"tool_end","call":%s,"result":{"role":"tool_result","tool_call_id":"c5","tool_name":"edit","text":"--- a/src/app.ml\n+++ b/src/app.ml\n@@ -1,5 +1,5 @@\n-let greet name = \"Hello, \" ^ name\n+let salute name = \"Hi, \" ^ name\n \n let main () =\n-  print_endline (greet \"world\");\n+  print_endline (salute \"world\");\n   exit 0\n","is_error":false}}|}
        call
    ];
  [%expect
    {|
    <div data-slot="collapsible" data-state="open" class="ok open tool tool-edit">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c5#open"
              aria-expanded="true"
              class="tool-head">
        <span title="Done" role="img" aria-label="Done" class="done mark">
          <icon class="check"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="file_pen"> </icon>
        </span>
        <span class="name"> edit </span>
        <span class="arg path"> src/app.ml </span>
        <span class="add chip"> +2 </span>
        <span class="chip del"> −2 </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div class="diff-view">
          <table class="diff">
            <tbody>
              <tr class="hunk">
                <td colspan="3">
                  <span class="hunk-range"> @@ -1,5 +1,5 @@ </span>
                </td>
              </tr>
              <tr class="del">
                <td class="ln old"> 1 </td>
                <td aria-hidden="true" class="sign"> - </td>
                <td class="text">
                  <span class="hl-kw"> let </span>

                  <span class="wd"> greet </span>
                   name =
                  <span class="hl-str"> " </span>
                  <span class="wd">
                    <span class="hl-str"> Hello </span>
                  </span>
                  <span class="hl-str"> , " </span>
                   ^ name
                </td>
              </tr>
              <tr class="add">
                <td class="ln"> 1 </td>
                <td aria-hidden="true" class="sign"> + </td>
                <td class="text">
                  <span class="hl-kw"> let </span>

                  <span class="wd"> salute </span>
                   name =
                  <span class="hl-str"> " </span>
                  <span class="wd">
                    <span class="hl-str"> Hi </span>
                  </span>
                  <span class="hl-str"> , " </span>
                   ^ name
                </td>
              </tr>
              <tr class="same">
                <td class="ln"> 2 </td>
                <td aria-hidden="true" class="sign">   </td>
                <td class="text"> </td>
              </tr>
              <tr class="same">
                <td class="ln"> 3 </td>
                <td aria-hidden="true" class="sign">   </td>
                <td class="text">
                  <span class="hl-kw"> let </span>
                   main () =
                </td>
              </tr>
              <tr class="del">
                <td class="ln old"> 4 </td>
                <td aria-hidden="true" class="sign"> - </td>
                <td style="--hang: 4ch" class="text">
                    print_endline (
                  <span class="wd"> greet </span>

                  <span class="hl-str"> "world" </span>
                  );
                </td>
              </tr>
              <tr class="add">
                <td class="ln"> 4 </td>
                <td aria-hidden="true" class="sign"> + </td>
                <td style="--hang: 4ch" class="text">
                    print_endline (
                  <span class="wd"> salute </span>

                  <span class="hl-str"> "world" </span>
                  );
                </td>
              </tr>
              <tr class="same">
                <td class="ln"> 5 </td>
                <td aria-hidden="true" class="sign">   </td>
                <td style="--hang: 4ch" class="text">
                    exit
                  <span class="hl-num"> 0 </span>
                </td>
              </tr>
            </tbody>
          </table>
        </div>
      </div>
    </div>
    |}];
  show
    [ sprintf
        {|{"event":"tool_end","call":%s,"result":{"role":"tool_result","tool_call_id":"c5","tool_name":"edit","text":"edit 2: old_text not found in file","is_error":true}}|}
        call
    ];
  [%expect
    {|
    <div data-slot="collapsible" data-state="open" class="error open tool tool-edit">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c5#open"
              aria-expanded="true"
              class="tool-head">
        <span title="Failed" role="img" aria-label="Failed" class="failed mark">
          <icon class="cross"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="file_pen"> </icon>
        </span>
        <span class="name"> edit </span>
        <span class="arg path"> src/app.ml </span>
        <span class="add chip"> +2 </span>
        <span class="chip del"> −2 </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div class="error output">
          <pre> edit 2: old_text not found in file </pre>
        </div>
        <div class="diff-view">
          <table class="diff">
            <tbody>
              <tr class="hunk">
                <td colspan="2"> edit 1 </td>
              </tr>
              <tr class="del">
                <td aria-hidden="true" class="sign"> - </td>
                <td class="text">
                  <span class="hl-kw"> let </span>

                  <span class="wd"> greet </span>
                   name =
                  <span class="hl-str"> " </span>
                  <span class="wd">
                    <span class="hl-str"> Hello </span>
                  </span>
                  <span class="hl-str"> , " </span>
                   ^ name
                </td>
              </tr>
              <tr class="add">
                <td aria-hidden="true" class="sign"> + </td>
                <td class="text">
                  <span class="hl-kw"> let </span>

                  <span class="wd"> salute </span>
                   name =
                  <span class="hl-str"> " </span>
                  <span class="wd">
                    <span class="hl-str"> Hi </span>
                  </span>
                  <span class="hl-str"> , " </span>
                   ^ name
                </td>
              </tr>
              <tr class="hunk">
                <td colspan="2"> edit 2 </td>
              </tr>
              <tr class="del">
                <td aria-hidden="true" class="sign"> - </td>
                <td style="--hang: 4ch" class="text">
                    print_endline (
                  <span class="wd"> greet </span>

                  <span class="hl-str"> "world" </span>
                  );
                </td>
              </tr>
              <tr class="add">
                <td aria-hidden="true" class="sign"> + </td>
                <td style="--hang: 4ch" class="text">
                    print_endline (
                  <span class="wd"> salute </span>

                  <span class="hl-str"> "world" </span>
                  );
                </td>
              </tr>
            </tbody>
          </table>
        </div>
      </div>
    </div>
    |}]
;;

let%expect_test "ls, grep, find" =
  show
    [ {|{"type":"event","event":"tool_end","call":{"id":"c6","name":"ls","arguments":"{}"},"result":{"role":"tool_result","tool_call_id":"c6","tool_name":"ls","text":"hello.py\nsrc/\n","is_error":false}}|}
    ; {|{"type":"event","event":"tool_end","call":{"id":"c7","name":"grep","arguments":"{\"pattern\":\"salute\",\"path\":\"src\",\"glob\":\"*.ml\",\"ignore_case\":true}"},"result":{"role":"tool_result","tool_call_id":"c7","tool_name":"grep","text":"src/app.ml:1:let salute name = \"Hi, \" ^ name\nsrc/app.ml:4:  print_endline (salute \"world\");\n","is_error":false}}|}
    ; {|{"type":"event","event":"tool_end","call":{"id":"c8","name":"find","arguments":"{\"pattern\":\"*.ml\"}"},"result":{"role":"tool_result","tool_call_id":"c8","tool_name":"find","text":"src/app.ml\n","is_error":false}}|}
    ];
  [%expect
    {|
    <div data-slot="collapsible" data-state="open" class="ok open tool tool-ls">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c6#open"
              aria-expanded="true"
              class="tool-head">
        <span title="Done" role="img" aria-label="Done" class="done mark">
          <icon class="check"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="folder_search"> </icon>
        </span>
        <span class="name"> ls </span>
        <span class="arg path"> . </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div class="output">
          <pre> hello.py
    src/ </pre>
        </div>
      </div>
    </div>
    <div data-slot="collapsible" data-state="open" class="ok open tool tool-grep">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c7#open"
              aria-expanded="true"
              title="in src · files *.ml · ignoring case"
              class="tool-head">
        <span title="Done" role="img" aria-label="Done" class="done mark">
          <icon class="check"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="text_search"> </icon>
        </span>
        <span class="name"> grep </span>
        <span class="arg pattern"> salute </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <span class="details"> in src · files *.ml · ignoring case </span>
        <div class="output">
          <pre>
            src/app.ml:1:let salute name = "Hi, " ^ name
    src/app.ml:4:  print_endline (salute "world");
          </pre>
        </div>
      </div>
    </div>
    <div data-slot="collapsible" data-state="open" class="ok open tool tool-find">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c8#open"
              aria-expanded="true"
              class="tool-head">
        <span title="Done" role="img" aria-label="Done" class="done mark">
          <icon class="check"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="folder_search"> </icon>
        </span>
        <span class="name"> find </span>
        <span class="arg pattern"> *.ml </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div class="output">
          <pre> src/app.ml </pre>
        </div>
      </div>
    </div>
    |}]
;;

let subagent_start =
  {|{"type":"event","event":"subagent_start","call_id":"c12","agent_id":"a1","task":"Count the lines in src/app.ml and report back.\nBe brief.","model":"deepseek-flash","tools":["bash","read"]}|}
;;

let subagent_call =
  {|{"id":"c12","name":"subagent","arguments":"{\"task\":\"Count the lines in src/app.ml and report back.\\nBe brief.\"}"}|}
;;

let inner json =
  sprintf
    {|{"event":"subagent","call_id":"c12","agent_id":"a1","inner":%s}|}
    json
;;

let subagent_running =
  [ sprintf {|{"event":"tool_start","call":%s}|} subagent_call
  ; subagent_start
  ; inner {|{"type":"event","event":"agent_start"}|}
  ; inner {|{"type":"event","event":"turn_start"}|}
  ; inner
      {|{"type":"event","event":"message_start","message":{"role":"user","text":"Count the lines in src/app.ml and report back.\nBe brief."}}|}
  ; inner
      {|{"type":"event","event":"message_end","message":{"role":"assistant","content":[{"type":"text","text":"Counting."},{"type":"tool_call","id":"s1","name":"bash","arguments":"{\"command\":\"wc -l src/app.ml\"}"}],"stop_reason":{"type":"tool_use"},"usage":{"input":0,"output":0,"cache_read":0},"model":"deepseek-flash"}}|}
  ; inner
      {|{"type":"event","event":"tool_start","call":{"id":"s1","name":"bash","arguments":"{\"command\":\"wc -l src/app.ml\"}"}}|}
  ]
;;

let subagent_done =
  subagent_running
  @ [ inner
        {|{"type":"event","event":"tool_end","call":{"id":"s1","name":"bash","arguments":"{\"command\":\"wc -l src/app.ml\"}"},"result":{"role":"tool_result","tool_call_id":"s1","tool_name":"bash","text":"5 src/app.ml\n","is_error":false}}|}
    ; inner {|{"type":"event","event":"turn_start"}|}
    ; inner
        {|{"type":"event","event":"message_end","message":{"role":"assistant","content":[{"type":"text","text":"src/app.ml has **5 lines**."}],"stop_reason":{"type":"end_turn"},"usage":{"input":0,"output":0,"cache_read":0},"model":"deepseek-flash"}}|}
    ; inner {|{"type":"event","event":"agent_end","messages":[]}|}
    ; {|{"type":"event","event":"subagent_end","call_id":"c12","agent_id":"a1","usage":{"input":0,"output":0,"cache_read":0},"turns":2,"cost_usd":0.0123,"result":{"text":"src/app.ml has **5 lines**.\n[subagent: 2 turns, 0 in / 0 out tokens, $0.0123]","is_error":false}}|}
    ]
;;

let show_subagent ?running events =
  Chat_harness.show
    ~selector:".tool-subagent"
    (Chat_harness.chat ?running events)
;;

let%expect_test "subagent: running shows its latest step" =
  show_subagent ~running:true subagent_running;
  [%expect
    {|
    <div data-call="c12" class="running tool tool-subagent">
      <div data-agent="a1"
           title="agent a1 · deepseek-flash · 1 turn · open its chat"
           class="tool-head">
        <span aria-hidden="true" class="lamp"> </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="bot"> </icon>
        </span>
        <span class="kind"> subagent </span>
        <span class="agent-name"> Count the lines in src/app.ml and report back. … </span>
        <button type="button" aria-label="Open its chat" title="Open its chat" class="open-agent">
          <icon class="external"> </icon>
        </button>
      </div>
      <Vdom.Node.none-widget> </Vdom.Node.none-widget>
    </div>
    |}]
;;

let%expect_test "subagent: done, with its report and its transcript folded" =
  let chat = Chat_harness.chat subagent_done in
  Chat_harness.show ~selector:".tool-subagent > .tool-head" chat;
  Chat_harness.show ~selector:".tool-subagent .report" chat;
  Chat_harness.text ~selector:".tool-subagent .transcript" chat;
  [%expect
    {|
    <div data-agent="a1"
         title="agent a1 · deepseek-flash · 2 turns · $0.01 · open its chat"
         class="tool-head">
      <span title="Done" role="img" aria-label="Done" class="done mark">
        <icon class="check"> </icon>
      </span>
      <span aria-hidden="true" class="tool-icon">
        <icon class="bot"> </icon>
      </span>
      <span class="kind"> subagent </span>
      <span class="agent-name"> Count the lines in src/app.ml and report back. … </span>
      <button type="button" aria-label="Open its chat" title="Open its chat" class="open-agent">
        <icon class="external"> </icon>
      </button>
    </div>
    |}]
;;

let%expect_test
    "subagent in the background: the agent it started, still running after the \
     turn"
  =
  show_subagent
    (subagent_running
     @ [ sprintf
           {|{"type":"event","event":"tool_end","call":%s,"result":{"role":"tool_result","tool_call_id":"c12","tool_name":"subagent","text":"started agent a1 (Count the lines in src/app.ml and report back.); its result will be delivered to you when it finishes: keep working or end your turn meanwhile","is_error":false}}|}
           subagent_call
       ]);
  [%expect
    {|
    <div data-call="c12" class="running tool tool-subagent">
      <div data-agent="a1"
           title="agent a1 · deepseek-flash · 1 turn · open its chat"
           class="tool-head">
        <span aria-hidden="true" class="lamp"> </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="bot"> </icon>
        </span>
        <span class="kind"> subagent </span>
        <span class="agent-name"> Count the lines in src/app.ml and report back. … </span>
        <button type="button" aria-label="Open its chat" title="Open its chat" class="open-agent">
          <icon class="external"> </icon>
        </button>
      </div>
      <Vdom.Node.none-widget> </Vdom.Node.none-widget>
    </div>
    |}]
;;

let%expect_test "subagent: failed" =
  show_subagent
    [ sprintf {|{"event":"tool_start","call":%s}|} subagent_call
    ; subagent_start
    ; {|{"event":"subagent_end","call_id":"c12","agent_id":"a1","usage":{"input":0,"output":0,"cache_read":0},"turns":1,"cost_usd":0,"result":{"text":"subagent failed: 529 overloaded\n[subagent: 1 turns, 0 in / 0 out tokens, $0.0000]","is_error":true}}|}
    ];
  [%expect
    {|
    <div data-call="c12" class="error tool tool-subagent">
      <div data-agent="a1"
           title="agent a1 · deepseek-flash · 1 turn · $0.00 · open its chat"
           class="tool-head">
        <span title="Failed" role="img" aria-label="Failed" class="failed mark">
          <icon class="cross"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="bot"> </icon>
        </span>
        <span class="kind"> subagent </span>
        <span class="agent-name"> Count the lines in src/app.ml and report back. … </span>
        <button type="button" aria-label="Open its chat" title="Open its chat" class="open-agent">
          <icon class="external"> </icon>
        </button>
      </div>
      <div class="tool-body">
        <div class="error output">
          <pre> subagent failed: 529 overloaded </pre>
        </div>
      </div>
    </div>
    |}]
;;

let%expect_test "subagent from a reloaded session: no events, only its result" =
  let chat =
    Chat.of_messages
      [ Assistant
          { content =
              [ Tool_call
                  (Prigh_protocol.Tool_call.of_json
                     (Jsonaf.of_string subagent_call)
                   |> Or_error.ok_exn)
              ]
          ; stop_reason = Tool_use
          ; usage = Prigh_protocol.Usage.zero
          ; model = "m"
          ; at = None
          }
      ; Tool_result
          { tool_call_id = "c12"
          ; tool_name = "subagent"
          ; text =
              "There are 5 lines.\n\
               [subagent: 2 turns, 10 in / 5 out tokens, $0.0010]"
          ; is_error = false
          ; images = []
          ; at = None
          ; elided = None
          }
      ]
  in
  Chat_harness.show ~selector:".tool" chat;
  [%expect
    {|
    <div data-call="c12" class="ok tool tool-subagent">
      <div class="tool-head">
        <span title="Done" role="img" aria-label="Done" class="done mark">
          <icon class="check"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="bot"> </icon>
        </span>
        <span class="kind"> subagent </span>
        <span class="agent-name"> Count the lines in src/app.ml and report back. … </span>
      </div>
      <div class="tool-body">
        <details class="report">
          <summary>
            <span class="label"> Report </span>
            <span class="preview"> There are 5 lines. </span>
          </summary>
          <div class="markdown">
            <div class="md-part">
              <p dir="auto"> There are 5 lines. </p>
            </div>
          </div>
        </details>
      </div>
    </div>
    |}]
;;

let%expect_test
    "jobs: status, kill (its report as a card), output; an old session's \
     job_wait renders like any tool"
  =
  show
    [ {|{"type":"event","event":"tool_end","call":{"id":"c11","name":"job_status","arguments":"{}"},"result":{"role":"tool_result","tool_call_id":"c11","tool_name":"job_status","text":"j1  running  0s  sleep 1; echo bg finished  (last: 0 B, no output)","is_error":false}}|}
    ; {|{"type":"event","event":"tool_end","call":{"id":"c13","name":"job_wait","arguments":"{\"ids\":[\"j1\",\"j2\"]}"},"result":{"role":"tool_result","tool_call_id":"c13","tool_name":"job_wait","text":"[job j1 exited 0] sleep 1; echo bg finished\nbg finished\n\ntimed out; still running: j2 (sleep 100)","is_error":false}}|}
    ; {|{"event":"tool_end","call":{"id":"c14","name":"job_kill","arguments":"{\"id\":\"j2\"}"},"result":{"role":"tool_result","tool_call_id":"c14","tool_name":"job_kill","text":"[job j2 killed] sleep 100","is_error":false}}|}
    ; {|{"event":"tool_end","call":{"id":"c15","name":"job_output","arguments":"{\"id\":\"j3\"}"},"result":{"role":"tool_result","tool_call_id":"c15","tool_name":"job_output","text":"[job j3 running after 3s, 12 bytes; lines 1-2 of 2] make\nstep 1\nstep 2","is_error":false}}|}
    ; {|{"event":"tool_end","call":{"id":"c16","name":"job_wait","arguments":"{}"},"result":{"role":"tool_result","tool_call_id":"c16","tool_name":"job_wait","text":"no jobs to wait for","is_error":false}}|}
    ];
  [%expect
    {|
    <div data-slot="collapsible" data-state="open" class="ok open tool tool-job_status">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c11#open"
              aria-expanded="true"
              class="tool-head">
        <span title="Done" role="img" aria-label="Done" class="done mark">
          <icon class="check"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="package"> </icon>
        </span>
        <span class="name"> job_status </span>
        <span class="chev">  </span>
      </button>
      <button type="button" data-inspect-job="j1"> Inspect j1 </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div class="output">
          <pre> j1  running  0s  sleep 1; echo bg finished  (last: 0 B, no output) </pre>
        </div>
      </div>
    </div>
    <div data-slot="collapsible" data-state="open" class="ok open tool tool-job_wait">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c13#open"
              aria-expanded="true"
              class="tool-head">
        <span title="Done" role="img" aria-label="Done" class="done mark">
          <icon class="check"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="package"> </icon>
        </span>
        <span class="name"> job_wait </span>
        <span class="arg"> j1 j2 </span>
        <span class="chev">  </span>
      </button>
      <button type="button" data-inspect-job="j1"> Inspect j1 </button>
      <button type="button" data-inspect-job="j2"> Inspect j2 </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div class="output">
          <pre>
            [job j1 exited 0] sleep 1; echo bg finished
    bg finished

    timed out; still running: j2 (sleep 100)
          </pre>
        </div>
      </div>
    </div>
    <div data-slot="collapsible" data-state="open" class="ok open tool tool-job_kill">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c14#open"
              aria-expanded="true"
              class="tool-head">
        <span title="Done" role="img" aria-label="Done" class="done mark">
          <icon class="check"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="terminal"> </icon>
        </span>
        <span class="name"> job_kill </span>
        <span class="arg"> j2 </span>
        <span class="chev">  </span>
      </button>
      <button type="button" data-inspect-job="j2"> Inspect j2 </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div class="delivery">
          <div class="bad delivery-section">
            <div title="job j2" class="delivery-head">
              <span class="icon"> ↩ </span>
              <span class="kind"> Job j2: </span>
              <span class="task"> sleep 100 </span>
              <span class="bad chip"> killed </span>
            </div>
          </div>
        </div>
      </div>
    </div>
    <div data-slot="collapsible" data-state="open" class="ok open tool tool-job_output">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c15#open"
              aria-expanded="true"
              class="tool-head">
        <span title="Done" role="img" aria-label="Done" class="done mark">
          <icon class="check"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="terminal"> </icon>
        </span>
        <span class="name"> job_output </span>
        <span class="arg"> j3 </span>
        <span class="chev">  </span>
      </button>
      <button type="button" data-inspect-job="j3"> Inspect j3 </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div class="output">
          <pre> [job j3 running after 3s, 12 bytes; lines 1-2 of 2] make
    step 1
    step 2 </pre>
        </div>
      </div>
    </div>
    <div data-slot="collapsible" data-state="open" class="ok open tool tool-job_wait">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c16#open"
              aria-expanded="true"
              class="tool-head">
        <span title="Done" role="img" aria-label="Done" class="done mark">
          <icon class="check"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="package"> </icon>
        </span>
        <span class="name"> job_wait </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div class="output">
          <pre> no jobs to wait for </pre>
        </div>
      </div>
    </div>
    |}]
;;

let%expect_test "a call that never got a result: the agent stopped" =
  show
    [ {|{"event":"tool_start","call":{"id":"c1","name":"bash","arguments":"{\"command\":\"sleep 100\"}"}}|}
    ];
  [%expect
    {|
    <div class="interrupted tool tool-bash">
      <div class="tool-head">
        <span title="Interrupted" role="img" aria-label="Interrupted" class="mark stopped">
          <icon class="square"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="terminal"> </icon>
        </span>
        <span class="name"> bash </span>
        <span class="arg command"> sleep 100 </span>
        <span class="chip"> no result </span>
      </div>
    </div>
    |}]
;;

let%expect_test "cancelled calls: what they did, not as errors" =
  show
    [ {|{"type":"event","event":"tool_end","call":{"id":"c1","name":"bash","arguments":"{\"command\":\"for i in 1 2 3 4 5 6; do echo step $i; sleep 0.6; done\"}"},"result":{"role":"tool_result","tool_call_id":"c1","tool_name":"bash","text":"step 1\nstep 2\n[cancelled]","is_error":true}}|}
    ; {|{"event":"tool_end","call":{"id":"c2","name":"grep","arguments":"{\"pattern\":\"x\"}"},"result":{"role":"tool_result","tool_call_id":"c2","tool_name":"grep","text":"[cancelled]","is_error":true}}|}
    ];
  [%expect
    {|
    <div data-slot="collapsible" data-state="open" class="interrupted open tool tool-bash">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c1#open"
              aria-expanded="true"
              class="tool-head">
        <span title="Interrupted" role="img" aria-label="Interrupted" class="mark stopped">
          <icon class="square"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="terminal"> </icon>
        </span>
        <span class="name"> bash </span>
        <span class="arg command"> for i in 1 2 3 4 5 6; do echo step $i; sleep 0.6; done </span>
        <span class="chip"> cancelled </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div class="output">
          <pre> step 1
    step 2 </pre>
        </div>
      </div>
    </div>
    <div class="interrupted tool tool-grep">
      <div class="tool-head">
        <span title="Interrupted" role="img" aria-label="Interrupted" class="mark stopped">
          <icon class="square"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="text_search"> </icon>
        </span>
        <span class="name"> grep </span>
        <span class="arg pattern"> x </span>
        <span class="chip"> cancelled </span>
      </div>
    </div>
    |}]
;;

let%expect_test "other tools: their main argument and output" =
  show
    [ {|{"event":"tool_end","call":{"id":"c1","name":"web_fetch","arguments":"{\"url\":\"https://x\"}"},"result":{"role":"tool_result","tool_call_id":"c1","tool_name":"web_fetch","text":"fetched","is_error":false}}|}
    ];
  [%expect
    {|
    <div data-slot="collapsible" data-state="open" class="ok open tool tool-web_fetch">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="c1#open"
              aria-expanded="true"
              class="tool-head">
        <span title="Done" role="img" aria-label="Done" class="done mark">
          <icon class="check"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="globe"> </icon>
        </span>
        <span class="name"> web_fetch </span>
        <span class="arg url"> https://x </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div class="output">
          <pre> fetched </pre>
        </div>
      </div>
    </div>
    |}]
;;

let patch_call ?(id = "p1") input =
  let arguments =
    Prigh_protocol.Json.to_string (`Object [ "input", `String input ])
  in
  Prigh_protocol.Json.to_string
    (`Object
        [ "id", `String id
        ; "name", `String "apply_patch"
        ; "arguments", `String arguments
        ])
;;

let patch_end ?(is_error = false) ?id input text =
  sprintf
    {|{"event":"tool_end","call":%s,"result":{"role":"tool_result","tool_call_id":"p1","tool_name":"apply_patch","text":%s,"is_error":%b}}|}
    (patch_call ?id input)
    (Prigh_protocol.Json.to_string (`String text))
    is_error
;;

let multi_patch =
  "*** Begin Patch\n\
   *** Add File: src/new.ml\n\
   +let x = 1\n\
   +let y = 2\n\
   *** Update File: src/a.ml\n\
   *** Move to: src/b.ml\n\
   @@ let f x =\n\
   -  x\n\
   +  x + 1\n\
   *** Delete File: src/old.ml\n\
   *** End Patch\n"
;;

let%expect_test "apply_patch: one file's diff, like edit" =
  let input =
    "*** Begin Patch\n\
     *** Update File: src/retry.ml\n\
     @@ let delay attempt =\n\
     -  0.1 *. float attempt\n\
     +  0.1 *. (2. ** float attempt)\n\
     *** End Patch\n"
  in
  show
    [ patch_end
        input
        "Success. Updated the following files:\n\
         M src/retry.ml\n\n\
         --- a/src/retry.ml\n\
         +++ b/src/retry.ml\n\
         @@ -3,2 +3,2 @@\n\
        \ let delay attempt =\n\
         -  0.1 *. float attempt\n\
         +  0.1 *. (2. ** float attempt)\n"
    ];
  [%expect
    {|
    <div data-slot="collapsible" data-state="open" class="ok open tool tool-apply_patch">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="p1#open"
              aria-expanded="true"
              class="tool-head">
        <span title="Done" role="img" aria-label="Done" class="done mark">
          <icon class="check"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="file_pen"> </icon>
        </span>
        <span class="name"> apply_patch </span>
        <span class="arg path"> src/retry.ml </span>
        <span class="add chip"> +1 </span>
        <span class="chip del"> −1 </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div class="diff-view">
          <table class="diff">
            <tbody>
              <tr class="hunk">
                <td colspan="3">
                  <span class="hunk-range"> @@ -3,2 +3,2 @@ </span>
                </td>
              </tr>
              <tr class="same">
                <td class="ln"> 3 </td>
                <td aria-hidden="true" class="sign">   </td>
                <td class="text">
                  <span class="hl-kw"> let </span>
                   delay attempt =
                </td>
              </tr>
              <tr class="del">
                <td class="ln old"> 4 </td>
                <td aria-hidden="true" class="sign"> - </td>
                <td style="--hang: 4ch" class="text">

                  <span class="hl-num"> 0.1 </span>
                   *.
                  <span class="hl-ty"> float </span>
                   attempt
                </td>
              </tr>
              <tr class="add">
                <td class="ln"> 4 </td>
                <td aria-hidden="true" class="sign"> + </td>
                <td style="--hang: 4ch" class="text">

                  <span class="hl-num"> 0.1 </span>
                   *.
                  <span class="wd">
                    (
                    <span class="hl-num"> 2. </span>
                     **
                  </span>
                  <span class="hl-ty"> float </span>
                   attempt
                  <span class="wd"> ) </span>
                </td>
              </tr>
            </tbody>
          </table>
        </div>
      </div>
    </div>
    |}]
;;

let%expect_test "apply_patch: several files, each named above its diff" =
  show
    [ patch_end
        multi_patch
        "Success. Updated the following files:\n\
         A src/new.ml\n\
         M src/b.ml\n\
         D src/old.ml\n\n\
         --- a/src/b.ml\n\
         +++ b/src/b.ml\n\
         @@ -1,2 +1,2 @@\n\
        \ let f x =\n\
         -  x\n\
         +  x + 1\n"
    ];
  [%expect
    {|
    <div data-slot="collapsible" data-state="open" class="ok open tool tool-apply_patch">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="p1#open"
              aria-expanded="true"
              class="tool-head">
        <span title="Done" role="img" aria-label="Done" class="done mark">
          <icon class="check"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="file_pen"> </icon>
        </span>
        <span class="name"> apply_patch </span>
        <span class="arg path"> src/new.ml </span>
        <span class="chip"> 3 files </span>
        <span class="add chip"> +3 </span>
        <span class="chip del"> −1 </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div class="add patch-file">
          <span class="kind"> A </span>
          <span class="path"> src/new.ml </span>
        </div>
        <div class="diff-view">
          <table class="diff">
            <tbody>
              <tr class="hunk">
                <td colspan="3">
                  <span class="hunk-range"> @@ -0,0 +1,2 @@ </span>
                </td>
              </tr>
              <tr class="add">
                <td class="ln"> 1 </td>
                <td aria-hidden="true" class="sign"> + </td>
                <td class="text">
                  <span class="hl-kw"> let </span>
                   x =
                  <span class="hl-num"> 1 </span>
                </td>
              </tr>
              <tr class="add">
                <td class="ln"> 2 </td>
                <td aria-hidden="true" class="sign"> + </td>
                <td class="text">
                  <span class="hl-kw"> let </span>
                   y =
                  <span class="hl-num"> 2 </span>
                </td>
              </tr>
            </tbody>
          </table>
        </div>
        <div class="patch-file update">
          <span class="kind"> M </span>
          <span class="path"> src/a.ml → src/b.ml </span>
        </div>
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
                   f x =
                </td>
              </tr>
              <tr class="del">
                <td class="ln old"> 2 </td>
                <td aria-hidden="true" class="sign"> - </td>
                <td style="--hang: 4ch" class="text">   x </td>
              </tr>
              <tr class="add">
                <td class="ln"> 2 </td>
                <td aria-hidden="true" class="sign"> + </td>
                <td style="--hang: 4ch" class="text">
                    x +
                  <span class="hl-num"> 1 </span>
                </td>
              </tr>
            </tbody>
          </table>
        </div>
        <div class="del patch-file">
          <span class="kind"> D </span>
          <span class="path"> src/old.ml </span>
        </div>
      </div>
    </div>
    |}]
;;

let%expect_test "apply_patch: an error, with the patch it tried" =
  show
    [ patch_end
        ~is_error:true
        multi_patch
        "Failed to find expected lines in src/a.ml:\n  x"
    ];
  [%expect
    {|
    <div data-slot="collapsible" data-state="open" class="error open tool tool-apply_patch">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="p1#open"
              aria-expanded="true"
              class="tool-head">
        <span title="Failed" role="img" aria-label="Failed" class="failed mark">
          <icon class="cross"> </icon>
        </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="file_pen"> </icon>
        </span>
        <span class="name"> apply_patch </span>
        <span class="arg path"> src/new.ml </span>
        <span class="chip"> 3 files </span>
        <span class="add chip"> +3 </span>
        <span class="chip del"> −1 </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div class="error output">
          <pre> Failed to find expected lines in src/a.ml:
      x </pre>
        </div>
        <div class="add patch-file">
          <span class="kind"> A </span>
          <span class="path"> src/new.ml </span>
        </div>
        <div class="diff-view">
          <table class="diff">
            <tbody>
              <tr class="add">
                <td aria-hidden="true" class="sign"> + </td>
                <td class="text">
                  <span class="hl-kw"> let </span>
                   x =
                  <span class="hl-num"> 1 </span>
                </td>
              </tr>
              <tr class="add">
                <td aria-hidden="true" class="sign"> + </td>
                <td class="text">
                  <span class="hl-kw"> let </span>
                   y =
                  <span class="hl-num"> 2 </span>
                </td>
              </tr>
            </tbody>
          </table>
        </div>
        <div class="patch-file update">
          <span class="kind"> M </span>
          <span class="path"> src/a.ml → src/b.ml </span>
        </div>
        <div class="diff-view">
          <table class="diff">
            <tbody>
              <tr class="hunk">
                <td colspan="2"> @@ let f x = </td>
              </tr>
              <tr class="del">
                <td aria-hidden="true" class="sign"> - </td>
                <td style="--hang: 4ch" class="text">   x </td>
              </tr>
              <tr class="add">
                <td aria-hidden="true" class="sign"> + </td>
                <td style="--hang: 4ch" class="text">
                    x +
                  <span class="hl-num"> 1 </span>
                </td>
              </tr>
            </tbody>
          </table>
        </div>
        <div class="del patch-file">
          <span class="kind"> D </span>
          <span class="path"> src/old.ml </span>
        </div>
      </div>
    </div>
    |}]
;;

let%expect_test "apply_patch: the files streamed so far" =
  let arguments =
    {|{"input":"*** Begin Patch\n*** Add File: src/new.ml\n+let x = 1\n*** Update File: src/a.ml\n*** Move to: src/b|}
  in
  show
    ~running:true
    [ sprintf
        {|{"event":"message_update","partial":{"role":"assistant","content":[{"type":"tool_call","id":"p1","name":"apply_patch","arguments":%s}],"stop_reason":{"type":"end_turn"},"usage":{"input":0,"output":0,"cache_read":0},"model":"m"},"delta":{"type":"tool_call_delta","index":0,"arguments":"x"}}|}
        (Prigh_protocol.Json.to_string (`String arguments))
    ];
  [%expect
    {|
    <div data-slot="collapsible" data-state="open" class="open running tool tool-apply_patch">
      <button data-slot="collapsible-trigger"
              type="button"
              data-fold="p1#open"
              aria-expanded="true"
              class="tool-head">
        <span aria-hidden="true" class="lamp"> </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="file_pen"> </icon>
        </span>
        <span class="name"> apply_patch </span>
        <span class="arg path"> src/new.ml </span>
        <span class="chip"> 2 files </span>
        <span class="add chip"> +1 </span>
        <span class="chip del"> −0 </span>
        <span class="chev">  </span>
      </button>
      <div data-slot="collapsible-content" class="tool-body">
        <div class="add patch-file">
          <span class="kind"> A </span>
          <span class="path"> src/new.ml </span>
        </div>
        <div class="diff-view">
          <table class="diff">
            <tbody>
              <tr class="add">
                <td aria-hidden="true" class="sign"> + </td>
                <td class="text">
                  <span class="hl-kw"> let </span>
                   x =
                  <span class="hl-num"> 1 </span>
                </td>
              </tr>
            </tbody>
          </table>
        </div>
        <div class="patch-file update">
          <span class="kind"> M </span>
          <span class="path"> src/a.ml → src/b </span>
        </div>
      </div>
    </div>
    |}]
;;

let%expect_test "sessions and ask_session: what they look into" =
  let call name arguments =
    sprintf
      {|{"event":"message_end","message":{"role":"assistant","content":[{"type":"tool_call","id":"c1","name":%S,"arguments":%S}],"stop_reason":{"type":"tool_use"},"usage":{"input":0,"output":0,"cache_read":0},"model":"m"}}|}
      name
      arguments
  in
  show
    ~running:true
    [ call
        "sessions"
        {|{"action":"read","session":"3f2a9c1e5d6b7a80","from":40}|}
    ];
  [%expect
    {|
    <div class="running tool tool-sessions">
      <div class="tool-head">
        <span aria-hidden="true" class="lamp"> </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="package"> </icon>
        </span>
        <span class="name"> sessions </span>
        <span class="arg"> read 3f2a9c1e from 40 </span>
      </div>
    </div>
    |}];
  show
    ~running:true
    [ call
        "ask_session"
        {|{"session":"3f2a9c1e5d6b7a80","question":"Where does the cache live?"}|}
    ];
  show
    ~running:true
    [ call "answer_session" {|{"id":"q3","answer":"In lib/cache."}|} ];
  [%expect
    {|
    <div class="running tool tool-ask_session">
      <div class="tool-head">
        <span aria-hidden="true" class="lamp"> </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="package"> </icon>
        </span>
        <span class="name"> ask_session </span>
        <span class="arg"> 3f2a9c1e "Where does the cache live?" </span>
      </div>
    </div>
    <div class="running tool tool-answer_session">
      <div class="tool-head">
        <span aria-hidden="true" class="lamp"> </span>
        <span aria-hidden="true" class="tool-icon">
          <icon class="package"> </icon>
        </span>
        <span class="name"> answer_session </span>
        <span class="arg"> q3 "In lib/cache." </span>
      </div>
    </div>
    |}]
;;

let%expect_test
    "a finished call shows how long it took, from its message's end; not 0.0s"
  =
  let call id command =
    sprintf
      {|{"type":"tool_call","id":"%s","name":"bash","arguments":"{\"command\":\"%s\"}"}|}
      id
      command
  in
  let ended id command at =
    sprintf
      {|{"type":"event","event":"tool_end","call":{"id":"%s","name":"bash","arguments":"{\"command\":\"%s\"}"},"result":{"role":"tool_result","tool_call_id":"%s","tool_name":"bash","text":"ok","is_error":false,"at":%s}}|}
      id
      command
      id
      at
  in
  let started id command =
    sprintf
      {|{"type":"event","event":"tool_start","call":{"id":"%s","name":"bash","arguments":"{\"command\":\"%s\"}"}}|}
      id
      command
  in
  let chat =
    Chat_harness.chat
      [ sprintf
          {|{"event":"message_end","message":{"role":"assistant","content":[%s,%s,%s,%s],"stop_reason":{"type":"tool_use"},"usage":{"input":0,"output":0,"cache_read":0},"model":"m","at":1791194280000}}|}
          (call "a" "true")
          (call "b" "make")
          (call "c" "./test")
          (call "d" "ls")
      ; started "a" "true"
      ; started "b" "make"
      ; started "c" "./test"
      ; ended "a" "true" "1791194280120"
      ; ended "b" "make" "1791194321500"
      ; ended "c" "./test" "1791194342000"
      ; started "d" "ls"
      ; ended "d" "ls" "1791194280000"
      ]
  in
  Chat_harness.show ~selector:".tool-head" chat;
  [%expect
    {|
    <button data-slot="collapsible-trigger"
            type="button"
            data-fold="a#open"
            aria-expanded="true"
            class="tool-head">
      <span title="Done" role="img" aria-label="Done" class="done mark">
        <icon class="check"> </icon>
      </span>
      <span aria-hidden="true" class="tool-icon">
        <icon class="terminal"> </icon>
      </span>
      <span class="name"> bash </span>
      <span class="arg command"> true </span>
      <span data-took="0.1s" title="Took 0.1s" class="took"> </span>
      <span class="chev">  </span>
    </button>
    <button data-slot="collapsible-trigger"
            type="button"
            data-fold="b#open"
            aria-expanded="true"
            class="tool-head">
      <span title="Done" role="img" aria-label="Done" class="done mark">
        <icon class="check"> </icon>
      </span>
      <span aria-hidden="true" class="tool-icon">
        <icon class="terminal"> </icon>
      </span>
      <span class="name"> bash </span>
      <span class="arg command"> make </span>
      <span data-took="41s" title="Took 41s" class="took"> </span>
      <span class="chev">  </span>
    </button>
    <button data-slot="collapsible-trigger"
            type="button"
            data-fold="c#open"
            aria-expanded="true"
            class="tool-head">
      <span title="Done" role="img" aria-label="Done" class="done mark">
        <icon class="check"> </icon>
      </span>
      <span aria-hidden="true" class="tool-icon">
        <icon class="terminal"> </icon>
      </span>
      <span class="name"> bash </span>
      <span class="arg command"> ./test </span>
      <span data-took="1m 2s" title="Took 1m 2s" class="took"> </span>
      <span class="chev">  </span>
    </button>
    <button data-slot="collapsible-trigger"
            type="button"
            data-fold="d#open"
            aria-expanded="true"
            class="tool-head">
      <span title="Done" role="img" aria-label="Done" class="done mark">
        <icon class="check"> </icon>
      </span>
      <span aria-hidden="true" class="tool-icon">
        <icon class="terminal"> </icon>
      </span>
      <span class="name"> bash </span>
      <span class="arg command"> ls </span>
      <span class="chev">  </span>
    </button>
    |}]
;;

let%expect_test "a subagent's row: its name, a way into it, then its task" =
  Chat_harness.text
    ~selector:".tool-subagent > .tool-head"
    (Chat_harness.chat ~running:true subagent_running);
  [%expect {| subagent Count the lines in src/app.ml and report back. … |}];
  (* Named, its task follows the name. *)
  Chat_harness.text
    ~selector:".tool-subagent > .tool-head"
    (Chat_harness.chat
       ~running:true
       (List.map
          subagent_running
          ~f:
            (String.substr_replace_all
               ~pattern:{|{\"task\":|}
               ~with_:{|{\"name\":\"Line count\",\"task\":|})));
  [%expect
    {| subagent Line count Count the lines in src/app.ml and report back. … |}];
  Chat_harness.show
    ~selector:".tool-subagent > .tool-head"
    (Chat_harness.chat ~running:true subagent_running);
  [%expect
    {|
    <div data-agent="a1"
         title="agent a1 · deepseek-flash · 1 turn · open its chat"
         class="tool-head">
      <span aria-hidden="true" class="lamp"> </span>
      <span aria-hidden="true" class="tool-icon">
        <icon class="bot"> </icon>
      </span>
      <span class="kind"> subagent </span>
      <span class="agent-name"> Count the lines in src/app.ml and report back. … </span>
      <button type="button" aria-label="Open its chat" title="Open its chat" class="open-agent">
        <icon class="external"> </icon>
      </button>
    </div>
    |}]
;;
