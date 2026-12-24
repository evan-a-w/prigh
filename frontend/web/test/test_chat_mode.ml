module H = Harness

let%expect_test
    "Code is the only start action and a missing host keeps the draft"
  =
  let state =
    H.state_json
      ~fields:
        [ "no_host", `String "no tool host connected"; "chat_mode", `True ]
      ()
  in
  let h = H.create ~state () in
  H.text h ~selector:".sidebar-actions";
  H.text h ~selector:".no-host-banner";
  H.type_ h "keep this draft";
  H.act h Send;
  H.text h ~selector:".toast";
  H.click h ~selector:".no-host-banner-host";
  print_endline (H.model h).draft;
  [%expect {| |}]
;;
