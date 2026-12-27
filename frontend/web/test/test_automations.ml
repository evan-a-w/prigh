open! Core
module H = Harness
module Form = Prigh_web.Automation_form

let%expect_test
    "automation row opens the session dialog; review alone never schedules"
  =
  let session count =
    let fields = [ "automations", `Array []; "message_count", `Number count ] in
    let h = H.create ~state:(H.state_json ~fields ()) () in
    H.quiet h (fun () -> H.click h ~selector:"#quick-look-trigger");
    h
  in
  H.text (session "0") ~selector:".session-card-automations";
  [%expect {| (Session_card (Sheet true)) |}];
  let h = session "1" in
  H.text h ~selector:".session-card-automations";
  H.quiet h (fun () -> H.click h ~selector:".session-card-automations");
  H.text h ~selector:".automation-dialog h2";
  H.act h (Automation_edit (Message "Check results"));
  H.act h (Automation_edit Review);
  H.text h ~selector:".automation-dialog .primary";
  [%expect
    {|
    (Session_card (Sheet true))
    (Automations)
    (Session_card (Sheet false))
    Open_automations
    Automations
    (Confirm schedule)
    |}]
;;

let%expect_test
    "local end time, whole intervals and explicit recurring confirmation"
  =
  let update d action = Form.update d ~now:0. action in
  let d =
    { Form.empty with
      message = "Check"
    ; ending = Until
    ; until = "2040-09-01T11:15"
    }
  in
  let reviewed, request = update d Review in
  assert (reviewed.review && Option.is_none request);
  let pending, request = update reviewed Create in
  let fields = Option.value_exn request in
  let field key = List.Assoc.find_exn fields key ~equal:String.equal in
  assert (
    match field "until" with
    | `Number s -> Float.(of_string s > 2147483647.)
    | _ -> false);
  assert (
    match field "confirmed" with
    | `True -> true
    | _ -> false);
  assert (Option.is_none (snd (update pending Create)));
  let invalid, _ = update { d with count = "0" } Review in
  print_endline (Option.value_exn invalid.error);
  [%expect {| Use a whole interval from one minute to one year. |}]
;;
