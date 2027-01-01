open! Core
open! Prigh
open Tool_test_helpers

let%expect_test "malformed password requests never quote the parser input" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let server = Test_nix_store.make_server t ~sw () in
  let input =
    Queue.of_list
      [ {|{"method":"credentials_set","params":{"password":synthetic}}|} ]
  in
  ignore
    (Rpc_server.serve_lines
       server
       ~read_line:(fun () -> Queue.dequeue input)
       ~write_line:print_endline
     : (Jsonaf.t * string) option);
  [%expect
    {|
    {"type":"response","id":null,"ok":false,"error":"invalid JSON: check the request object"}
  |}]
;;

let%expect_test
    "credentials require the original superuser, a current preview and \
     explicit admin transfer"
  =
  with_sandbox
  @@ fun t ->
  let home = t.dir in
  let lock sw = Credentials_admin.lock ~home ~sw in
  Eio.Switch.run (fun sw ->
    Or_error.ok_exn (Credentials_admin.lock_single ~sw ~home);
    Or_error.ok_exn (Credentials_admin.lock_single ~sw ~home);
    printf "shared blocks exclusive %b\n" (Result.is_error (lock sw)));
  let open_server sw =
    Or_error.ok_exn (lock sw);
    let parse spec = Or_error.ok_exn (Namespace.parse_spec spec) in
    let access =
      User_access.create_persistent
        ~home
        ~allow_signup:false
        (parse "old=test-1,new=test-2")
        ~host_tokens:(parse "old=test-3")
        ~superusers:[ "old" ]
      |> Or_error.ok_exn
    in
    let service =
      Credentials_admin.start ~home ~access ~pull:None |> Or_error.ok_exn
    in
    access, service
  in
  let login access token =
    User_access.authenticate access (Some token) |> Or_error.ok_exn |> fst
  in
  let old = ".prigh/namespaces/old/.prigh/prefs.json" in
  let dest = ".prigh/namespaces/new/.prigh/prefs.json" in
  write t old {|{"web.theme":"old"}|};
  write t dest {|{"web.theme":"new"}|};
  Eio.Switch.run (fun sw ->
    let access, service = open_server sw in
    printf
      "locked %b\n"
      (Result.is_error (lock sw)
       && Result.is_error (Credentials_admin.lock_single ~sw ~home));
    let request token namespace meth fields =
      Credentials_admin.dispatch
        (Some service)
        ~namespace:(Some namespace)
        ~signed_in:(Some (login access token))
        ~meth
        ~params:(`Object fields)
    in
    List.iter
      [ "test-1", "new"; "test-2", "new"; "test-3", "old" ]
      ~f:(fun (token, user) ->
        printf
          "hidden %b\n"
          (Option.is_none (request token user "credentials_list" [])));
    let call meth fields =
      request "test-1" "old" meth fields |> Option.value_exn
    in
    let pair = [ "source", `String "old"; "target", `String "new" ] in
    let get_token () =
      match Or_error.ok_exn (call "credentials_preview" pair) with
      | `Object fields -> List.Assoc.find_exn fields ~equal:String.equal "token"
      | _ -> assert false
    in
    let queue token confirmation transfer =
      let result =
        call
          "credentials_merge"
          (pair
           @ [ "confirmation", `String confirmation
             ; "transfer_admin", transfer
             ; "token", token
             ])
      in
      printf "queued %b\n" (Result.is_ok result)
    in
    let phrase = "MERGE old INTO new" in
    let stale = get_token () in
    let token = get_token () in
    queue stale phrase `True;
    queue token "MERGE new INTO old" `True;
    queue token phrase `False;
    queue token phrase `True;
    queue token phrase `True;
    printf
      "single refused %b, destination unchanged %b\n"
      (Result.is_error (Credentials_admin.check_single ~home))
      (String.equal
         (In_channel.read_all (home ^/ dest))
         {|{"web.theme":"new"}|}));
  Eio.Switch.run (fun sw ->
    let access, _ = open_server sw in
    printf
      "admin %b, old credentials retired %b, settings transferred %b\n"
      (login access "test-2").superuser
      (List.for_all [ "test-1"; "test-3" ] ~f:(fun token ->
         Result.is_error (User_access.authenticate access (Some token))))
      (String.is_substring
         (In_channel.read_all (home ^/ dest))
         ~substring:"old"));
  [%expect
    {|
    shared blocks exclusive true
    locked true
    hidden true
    hidden true
    hidden true
    queued false
    queued false
    queued false
    queued true
    queued false
    single refused true, destination unchanged true
    admin true, old credentials retired true, settings transferred true
  |}]
;;
