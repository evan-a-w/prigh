open! Core
module H = Harness

(* Queued steers and follow-ups, listed above the composer while they wait. *)

let running =
  sprintf
    {|{"event":"state","state":%s}|}
    (H.state_json ~fields:[ "running", `True ] ())
;;

let queue_update ~steer ~follow_up =
  let texts l =
    Jsonaf.to_string (`Array (List.map l ~f:(fun t -> `String t)))
  in
  sprintf
    {|{"event":"queue_update","steer":%d,"follow_up":%d,"steer_texts":%s,"follow_up_texts":%s}|}
    (List.length steer)
    (List.length follow_up)
    (texts steer)
    (texts follow_up)
;;

let queue h = H.text h ~selector:".queue"

let%expect_test "one action slot while drafting, sending and waiting" =
  let h = H.create () in
  let slot () = H.names h ~selector:".composer-buttons button" in
  H.quiet h (fun () -> H.event h running);
  slot ();
  H.type_ h " ";
  slot ();
  H.type_ h "keep going";
  slot ();
  H.quiet h (fun () -> H.click h ~selector:".composer-buttons .send");
  slot ();
  H.quiet h (fun () -> H.reply h "steer" "{}");
  slot ();
  [%expect
    {|
    button "Stop" -- Stop (Esc)
    button "Steer" -- Steer (Enter)
    button "Steer" -- Steer (Enter)
    Send
    button "Sending" -- Sending…
    button "Stop" -- Stop (Esc)
    |}]
;;

let%expect_test
    "interrupt uses the current head once and waits for confirmation"
  =
  let h = H.create () in
  let update =
    {|{"event":"queue_update","steer":2,"follow_up":1,"steer_texts":["one","two"],"follow_up_texts":["last"],"interrupt_id":"head"}|}
  in
  H.quiet h (fun () ->
    H.event h running;
    H.event h update);
  H.names h ~selector:".queued-interrupt";
  H.act h (Interrupt ("other", "head"));
  H.act h (Interrupt ("s1", "old"));
  H.click h ~selector:".queued:first-child .queued-interrupt";
  H.event h update;
  H.act h (Interrupt ("s1", "head"));
  H.names h ~selector:".queued-interrupt";
  H.text h ~selector:".queued-text";
  [%expect
    {|
    button "Interrupt"
    (Interrupt s1 head)
    (Rpc (method_ interrupt) (params ((session_id s1) (interrupt_id head)))
     (tag (Interrupt_requested s1 head)))
    one
    two
    last
    |}];
  H.quiet h (fun () -> H.fail h "interrupt" "no longer available");
  H.names h ~selector:".queued-interrupt";
  H.quiet h (fun () -> H.click h ~selector:".queued-edit");
  H.names h ~selector:".queued-interrupt";
  H.event h (queue_update ~steer:[ "two" ] ~follow_up:[ "last" ]);
  H.names h ~selector:".queued-interrupt";
  [%expect
    {|
    button "Interrupt"
    (Edit_queued Main ((kind Steer) (index 0) (text one)))
    |}]
;;

let%expect_test
    "queued messages are listed with their kind, and can be edited or removed"
  =
  let h = H.create () in
  H.quiet h (fun () -> H.event h running);
  H.elements h ~selector:".queue";
  [%expect {| |}];
  H.type_ h "also check the docs";
  H.act h Send;
  H.type_ h "then write the changelog";
  H.act h Send_follow_up;
  H.quiet h (fun () ->
    H.event
      h
      (queue_update
         ~steer:[ "also check the docs" ]
         ~follow_up:[ "then write the changelog"; "and a\nsecond line" ]);
    H.reply h "steer" "{}";
    H.reply h "follow_up" "{}");
  queue h;
  H.show h ~selector:".queued:first-child";
  [%expect
    {|
    (Rpc (method_ push_pref)
     (params ((key history) (value "also check the docs") (max 500)))
     (tag Ignore))
    Scroll_to_bottom
    (Rpc (method_ steer) (params ((text "also check the docs")))
     (tag (Sent (text "also check the docs") (images ()))))
    (Rpc (method_ push_pref)
     (params ((key history) (value "then write the changelog") (max 500)))
     (tag Ignore))
    Scroll_to_bottom
    (Rpc (method_ follow_up) (params ((text "then write the changelog")))
     (tag (Sent (text "then write the changelog") (images ()))))
    Steer also check the docs
    (Edit) (Remove from the queue)
    Queued then write the changelog
    (Edit) (Remove from the queue)
    Queued and a
    second line
    (Edit) (Remove from the queue)
    <li class="bg-card border border-border flex gap-2 h-9 items-center max-w-[min(100%,36rem)] min-w-0 narrow:h-11 pl-3 pr-1 queued rounded-full shadow-xs steer text-[13px]">
      <svg xmlns="http://www.w3.org/2000/svg"
           width="24"
           height="24"
           viewBox="0 0 24 24"
           fill="none"
           stroke="currentColor"
           stroke-width="2"
           stroke-linecap="round"
           stroke-linejoin="round"
           class="lucide lucide-clock shrink-0 size-3.5 text-muted-foreground">
        <circle cx="12" cy="12" r="10"> </circle>
        <polyline points="12 6 12 12 16 14"> </polyline>
      </svg>
      <span title="Reaches the agent after its current tool calls, in this turn"
            class="font-medium in-[.steer]:text-primary queued-tag shrink-0 text-foreground"> Steer </span>
      <span dir="auto"
            title="also check the docs"
            class="min-w-0 queued-text text-muted-foreground truncate"> also check the docs </span>
      <div class="flex items-center queued-actions shrink-0">
        <Vdom.Node.none-widget> </Vdom.Node.none-widget>
        <button type="button"
                title="Edit: take it back into the editor"
                class="flex hover:bg-accent hover:text-foreground items-center justify-center narrow:size-11 queued-edit rounded-full shrink-0 size-7 text-muted-foreground"
                @on_click>
          <svg xmlns="http://www.w3.org/2000/svg"
               width="24"
               height="24"
               viewBox="0 0 24 24"
               fill="none"
               stroke="currentColor"
               stroke-width="2"
               stroke-linecap="round"
               stroke-linejoin="round"
               class="lucide lucide-pencil size-3.5">
            <path d="M21.174 6.812a1 1 0 0 0-3.986-3.987L3.842 16.174a2 2 0 0 0-.5.83l-1.321 4.352a.5.5 0 0 0 .623.622l4.353-1.32a2 2 0 0 0 .83-.497z"> </path>
            <path d="m15 5 4 4"> </path>
          </svg>
          <span class="sr-only"> Edit </span>
        </button>
        <button type="button"
                title="Remove from the queue"
                class="flex hover:bg-accent hover:text-destructive items-center justify-center narrow:size-11 queued-remove rounded-full shrink-0 size-7 text-muted-foreground"
                @on_click>
          <svg xmlns="http://www.w3.org/2000/svg"
               width="24"
               height="24"
               viewBox="0 0 24 24"
               fill="none"
               stroke="currentColor"
               stroke-width="2"
               stroke-linecap="round"
               stroke-linejoin="round"
               class="lucide lucide-x size-3.5">
            <path d="M18 6 6 18"> </path>
            <path d="m6 6 12 12"> </path>
          </svg>
          <span class="sr-only"> Remove from the queue </span>
        </button>
      </div>
    </li>
    |}];
  (* Remove: gone at once, acknowledged once the backend took it out. *)
  H.click h ~nth:1 ~selector:".queued-remove";
  queue h;
  [%expect
    {|
    (Remove_queued Main
     ((kind Follow_up) (index 0) (text "then write the changelog")))
    (Rpc (method_ remove_queued)
     (params ((queue follow_up) (index 0) (text "then write the changelog")))
     (tag (Unqueued "then write the changelog")))
    Steer also check the docs
    (Edit) (Remove from the queue)
    Queued and a
    second line
    (Edit) (Remove from the queue)
    |}];
  H.event
    h
    (queue_update
       ~steer:[ "also check the docs" ]
       ~follow_up:[ "and a\nsecond line" ]);
  H.reply
    h
    "remove_queued"
    {|{"text":"then write the changelog","attachments":[]}|};
  H.text h ~selector:".toast";
  [%expect
    {|
    (Expire_toast (id 0) (after_ms 3420))
    Removed from the queue: then write the changelog
    |}];
  (* Edit: back into the editor, before what is being written. *)
  H.type_ h "draft";
  H.click h ~selector:".queued-edit";
  H.event h (queue_update ~steer:[] ~follow_up:[ "and a\nsecond line" ]);
  H.reply h "remove_queued" {|{"text":"also check the docs","attachments":[]}|};
  print_endline (H.model h).draft;
  queue h;
  [%expect
    {|
    (Edit_queued Main ((kind Steer) (index 0) (text "also check the docs")))
    (Rpc (method_ remove_queued)
     (params ((queue steer) (index 0) (text "also check the docs")))
     (tag Dequeued))
    (Focus editor)
    also check the docs

    draft
    Queued and a
    second line
    (Edit) (Remove from the queue)
    |}]
;;

let%expect_test
    "a message delivered meanwhile: said, and the list is the backend's again"
  =
  let h = H.create () in
  H.quiet h (fun () ->
    H.event h running;
    H.event h (queue_update ~steer:[ "a"; "b" ] ~follow_up:[]));
  H.click h ~nth:1 ~selector:".queued-remove";
  queue h;
  [%expect
    {|
    (Remove_queued Main ((kind Steer) (index 1) (text b)))
    (Rpc (method_ remove_queued) (params ((queue steer) (index 1) (text b)))
     (tag (Unqueued b)))
    Steer a
    (Edit) (Remove from the queue)
    |}];
  H.fail
    h
    "remove_queued"
    "that message is no longer queued: it was delivered or removed already";
  H.reply
    h
    "get_pending"
    {|{"steer_texts":["b"],"follow_up_texts":[],"confirms":[],"questions":[]}|};
  H.text h ~selector:".toast";
  queue h;
  [%expect
    {|
    (Rpc (method_ get_pending) (params ()) (tag Pending))
    That message is no longer queued: it was delivered or removed already (Dismiss)
    Steer b
    (Edit) (Remove from the queue)
    |}]
;;

let%expect_test "steers arrive silently, follow-ups are acknowledged" =
  let h = H.create () in
  H.quiet h (fun () ->
    H.event h running;
    H.event h (queue_update ~steer:[ "steer me" ] ~follow_up:[ "after that" ]));
  (* The steer leaves the queue, then reaches the transcript. *)
  H.event h (queue_update ~steer:[] ~follow_up:[ "after that" ]);
  H.elements h ~selector:".toast";
  [%expect {| |}];
  H.event
    h
    {|{"event":"message_start","message":{"role":"user","text":"steer me"}}|};
  H.elements h ~selector:".toast";
  queue h;
  [%expect
    {|
    Queued after that
    (Edit) (Remove from the queue)
    |}];
  (* The run ends; the follow-up starts the next one. *)
  H.event h {|{"event":"agent_end","messages":[]}|};
  H.event h (queue_update ~steer:[] ~follow_up:[]);
  H.event
    h
    {|{"event":"message_start","message":{"role":"user","text":"after that"}}|};
  H.text h ~selector:".toast:last-child";
  H.elements h ~selector:".queue";
  [%expect
    {|
    (Expire_toast (id 0) (after_ms 2740))
    Follow-up delivered: after that
    |}]
;;

let%expect_test "interrupt acknowledges a follow-up once before identical text" =
  let h = H.create () in
  let follow_up =
    {|{"event":"message_start","message":{"role":"user","text":"after that"}}|}
  in
  H.quiet h (fun () ->
    H.event h running;
    H.event h (queue_update ~steer:[ "first" ] ~follow_up:[ "after that" ]);
    H.event h {|{"event":"agent_end","messages":[]}|};
    H.event h {|{"event":"agent_start"}|};
    H.event
      h
      {|{"event":"message_start","message":{"role":"user","text":"first"}}|};
    H.event h follow_up);
  H.event h (queue_update ~steer:[] ~follow_up:[]);
  H.text h ~selector:".toast:last-child";
  [%expect
    {|
    (Expire_toast (id 0) (after_ms 2740))
    Follow-up delivered: after that
    |}];
  H.event h follow_up;
  [%expect {| |}]
;;

let%expect_test "stopping the run: what was queued is not called delivered" =
  let h = H.create () in
  H.quiet h (fun () ->
    H.event h running;
    H.event h (queue_update ~steer:[ "steer me" ] ~follow_up:[]));
  H.act h Abort;
  H.event h (queue_update ~steer:[] ~follow_up:[]);
  H.event h {|{"event":"agent_end","messages":[]}|};
  H.reply h "abort" {|{"restored":["steer me"]}|};
  (* Sent again later as a prompt of its own: not a delivery. *)
  H.event
    h
    {|{"event":"message_start","message":{"role":"user","text":"steer me"}}|};
  H.text h ~selector:".toast";
  [%expect
    {|
    (Rpc (method_ abort) (params ()) (tag Restored))
    (Expire_toast (id 0) (after_ms 3260))
    (Focus editor)
    Stopped; 1 queued message back in the editor
    |}]
;;
