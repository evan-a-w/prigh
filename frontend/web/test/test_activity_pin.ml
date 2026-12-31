open! Core
module H = Harness

let show h =
  let card = (H.model h).session_card in
  let count selector = List.length (H.node h ~selector ()) in
  printf
    "open=%b pinned=%b panels=%d pinned panels=%d\n"
    card.sheet
    card.pinned
    (count ".session-card")
    (count ".activity-pinned")
;;

let%expect_test "pin keeps Activity open through sending, Escape clears it" =
  let h = H.create () in
  H.act h Toggle_session_card;
  H.click h ~selector:".activity-pin";
  H.quiet h (fun () ->
    H.type_ h "Keep going";
    H.key h "Enter");
  show h;
  H.key h "Escape";
  show h;
  [%expect
    {|
    (Session_card Toggle_pin)
    Send
    open=true pinned=true panels=1 pinned panels=1
    (Session_card (Sheet false))
    open=false pinned=false panels=0 pinned panels=0
    |}]
;;

let%expect_test "one panel across breakpoints, unpin restores the phone sheet" =
  let h = H.create () in
  H.quiet h (fun () ->
    H.event h {|{"event":"agent_start"}|};
    H.event h (Agent_events.start ~call:"s1" ~agent:"a1" "Review");
    H.act h (Set_narrow true);
    H.act h Toggle_session_card);
  H.click h ~selector:".activity-pin";
  show h;
  H.act h (Set_narrow false);
  show h;
  H.act h (Set_narrow true);
  H.click h ~selector:".activity-pin";
  show h;
  H.act h (Set_narrow false);
  show h;
  [%expect
    {|
    (Session_card Toggle_pin)
    open=true pinned=true panels=1 pinned panels=1
    open=true pinned=true panels=1 pinned panels=1
    (Session_card Toggle_pin)
    open=true pinned=false panels=1 pinned panels=0
    open=false pinned=false panels=0 pinned panels=0
    |}]
;;

let%expect_test "close, session change and user change each forget the pin" =
  let h = H.create () in
  let pin () =
    H.act h Toggle_session_card;
    H.act h (Session_card Toggle_pin)
  in
  pin ();
  H.click h ~selector:{|[aria-label="Close session activity"]|};
  show h;
  pin ();
  H.quiet h (fun () ->
    H.event
      h
      (sprintf
         {|{"event":"state","state":%s}|}
         (H.state_json ~fields:[ "session_id", `String "s2" ] ())));
  show h;
  pin ();
  H.quiet h (fun () ->
    H.act
      h
      (Reply
         ( User_switched
         , Ok
             (Jsonaf.of_string
                {|{"client_id":"c1","namespace":"bob","user":"alice"}|}) )));
  show h;
  [%expect
    {|
    (Session_card (Sheet false))
    open=false pinned=false panels=0 pinned panels=0
    open=false pinned=false panels=0 pinned panels=0
    open=false pinned=false panels=0 pinned panels=0
    |}]
;;
