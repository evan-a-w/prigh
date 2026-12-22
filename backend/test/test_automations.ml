open! Core
open! Prigh
open Tool_test_helpers

let%expect_test
    "automations: session-scoped, claim once, skip downtime and honour a pause \
     during wake"
  =
  with_sandbox (fun t ->
    let run now f =
      Eio.Switch.run (fun sw ->
        let s = Automations.create ~sessions_dir:t.dir in
        Automations.start s ~sw ~now;
        f s)
    in
    let tick ?(wake = ignore) s now =
      Automations.tick
        s
        ~now:(fun () -> now)
        ~changed:ignore
        ~prepare:(fun session ->
          wake session;
          fun message ->
            printf "%s: %s\n" session message;
            "Sent")
    in
    let change s now fields =
      Automations.change
        s
        ~session:"a"
        ~now
        (`Object (("session", `String "a") :: fields))
    in
    let create =
      [ "action", `String "create"
      ; "message", `String "check"
      ; "minutes", `Number "1"
      ; "end", `String "until"
      ; "until", `Number "600"
      ]
    in
    run 0. (fun s ->
      assert (Result.is_error (change s 0. create));
      Or_error.ok_exn (change s 0. (("confirmed", `True) :: create));
      assert (
        match Automations.json s "b" with
        | `Array [] -> true
        | _ -> false);
      tick s 59.;
      tick s 61.;
      tick s 62.);
    run 300. (fun s ->
      let entry () =
        match Automations.json s "a" with
        | `Array [ a ] -> a
        | _ -> assert false
      in
      let action name =
        Or_error.ok_exn
          (change
             s
             360.
             [ "id", Option.value_exn (Jsonaf.member "id" (entry ()))
             ; "action", `String name
             ])
      in
      tick s 300.;
      tick s 360. ~wake:(fun _ -> action "pause");
      action "resume";
      tick s 420.;
      tick s 480.;
      tick s 540.;
      tick s 600.;
      tick s 660.;
      assert (
        match Jsonaf.member "next" (entry ()) with
        | Some `Null -> true
        | _ -> false);
      action "delete";
      assert (
        match Automations.json s "a" with
        | `Array [] -> true
        | _ -> false)));
  [%expect
    {|
    a: check
    a: check
    a: check
    a: check
    a: check |}]
;;
