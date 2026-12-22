open! Core
module H = Harness

(* Settings' "Archive after": the config's [archive_after_days], what
   [/auto-archive] sets; every client lists the sessions again after it. *)

let config days =
  Jsonaf.to_string
    (`Object [ "scoped_models", `Array []; "archive_after_days", `Number days ])
;;

let settings () =
  let h = H.create () in
  H.quiet h (fun () ->
    H.act h Open_settings;
    H.act h (Settings_section Sessions));
  h
;;

let row h = H.text h ~selector:".setting.auto-archive"

let run h command =
  H.type_ h command;
  H.act h Send
;;

let%expect_test "/auto-archive: shows, sets, refuses; the list follows" =
  let h = H.create () in
  let toast () = H.text h ~selector:".toast:last-child" in
  H.quiet h (fun () -> run h "/auto-archive");
  toast ();
  run h "/auto-archive 2.5d";
  H.reply h "set_config" (config "2.5");
  toast ();
  [%expect
    {|
    Sessions are archived after 7 days without activity (/auto-archive DAYS|off)
    (Rpc (method_ push_pref)
     (params ((key history) (value "/auto-archive 2.5d") (max 500)))
     (tag Ignore))
    (Rpc (method_ set_config) (params ((config ((archive_after_days 2.5)))))
     (tag Auto_archive_saved))
    (Expire_toast (id 1) (after_ms 4620))
    Sessions are archived after 2.5 days without activity (/auto-archive DAYS|off)
    |}];
  H.quiet h (fun () -> run h "/auto-archive soon");
  toast ();
  run h "/auto-archive off";
  H.fail h "set_config" "nope";
  toast ();
  [%expect
    {|
    "soon" is not a number of days from 0 to 365 (off: never archive by age); usage: /auto-archive or /auto-archive DAYS|off (Dismiss)
    (Rpc (method_ push_pref)
     (params ((key history) (value "/auto-archive off") (max 500))) (tag Ignore))
    (Rpc (method_ set_config) (params ((config ((archive_after_days 0)))))
     (tag Auto_archive_saved))
    (Rpc (method_ get_config) (params ()) (tag Config))
    Couldn't set when sessions are archived: nope (Dismiss)
    |}];
  (* The backend tells every client after a change. *)
  H.event h {|{"event":"sessions_changed"}|};
  [%expect {| (Rpc (method_ list_sessions) (params ()) (tag Sessions)) |}]
;;

let%expect_test "switched on with nothing to restore: the default, 7 days" =
  let h = settings () in
  H.quiet h (fun () ->
    H.event
      h
      (sprintf
         {|{"type":"event","event":"config_changed","config":%s}|}
         (config "0")));
  row h;
  H.click h ~selector:".setting.auto-archive .switch";
  [%expect
    {|
    Archive after
    Sessions without activity this many days move to Archived (pinned and running ones never do). Off: sessions are archived only by hand.
    (Archive sessions without activity (/auto-archive DAYS))
    (Switch_number Archive_days true)
    (Rpc (method_ set_config) (params ((config ((archive_after_days 7)))))
     (tag Auto_archive_saved))
    |}]
;;
