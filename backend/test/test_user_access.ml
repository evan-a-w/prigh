open! Core
open! Prigh
open Tool_test_helpers
module Signed = User_access.Signed_in

let access home ~allow_signup =
  User_access.create_persistent
    ~home
    ~allow_signup
    (Namespace.parse_spec "default=legacy,other=other-token" |> Or_error.ok_exn)
    ~host_tokens:(Namespace.parse_spec "default=host" |> Or_error.ok_exn)
    ~superusers:[ "default" ]
  |> Or_error.ok_exn
;;

let signed access token =
  User_access.authenticate access (Some token) |> Or_error.ok_exn |> fst
;;

let%test_unit
    "missing account metadata does not reopen setup on an existing volume"
  =
  with_sandbox
  @@ fun t ->
  Core_unix.mkdir_p (t.dir ^/ ".prigh/namespaces/old");
  assert (
    Result.is_error
      (User_access.create_persistent
         ~home:t.dir
         ~allow_signup:false
         []
         ~host_tokens:[]
         ~superusers:[]))
;;

let%test_unit
    "first Authentik account is the only initial admin across restarts"
  =
  with_sandbox
  @@ fun t ->
  let load allow_signup =
    User_access.create_persistent
      ~home:t.dir
      ~allow_signup
      []
      ~host_tokens:[]
      ~superusers:[]
    |> Or_error.ok_exn
  in
  let login a sub =
    User_access.login_oidc a ~issuer:"https://issuer.test/" ~sub ~email:None
  in
  let admin a sub =
    let _, token = login a sub |> Or_error.ok_exn in
    (signed a token).superuser
  in
  let a = load false in
  assert (User_access.allow_signup a);
  assert (admin a "first");
  assert (not (User_access.allow_signup a));
  assert (Result.is_error (login a "second"));
  let a = load true in
  assert (admin a "first");
  assert (not (admin a "second"));
  assert (not (User_access.allow_signup (load false)))
;;

let%test_unit "paired Authentik hosts use a separate non-admin credential" =
  with_sandbox
  @@ fun t ->
  let a = access t.dir ~allow_signup:true in
  let user, _ =
    User_access.login_oidc
      a
      ~issuer:"https://issuer.test/"
      ~sub:"host-owner"
      ~email:None
    |> Or_error.ok_exn
  in
  User_access.retire a ~source:"default" ~target:user ~transfer_admin:true
  |> Or_error.ok_exn;
  let _, login =
    User_access.login_oidc
      a
      ~issuer:"https://issuer.test/"
      ~sub:"host-owner"
      ~email:None
    |> Or_error.ok_exn
  in
  let admin = signed a login in
  assert admin.superuser;
  let owner, token = Signed.pair_host admin |> Or_error.ok_exn in
  assert (String.equal owner user && not (String.equal login token));
  let host = signed a token in
  assert (host.via_host_token && not host.superuser);
  assert (Result.is_error (Signed.pair_host host))
;;

let%expect_test
    "OIDC key, import, explicit admin transfer, and durable retirement"
  =
  with_sandbox
  @@ fun t ->
  let load = access t.dir in
  let a = load ~allow_signup:false in
  let root = signed a "legacy"
  and host = signed a "host" in
  let issuer = "https://issuer.test/"
  and email = Some "same@example.test" in
  let import actor =
    Signed.import_oidc actor ~issuer [ "1", email; "2", email; "1", None ]
  in
  let login a sub = User_access.login_oidc a ~issuer ~sub ~email in
  assert (Result.is_error (login a "1"));
  assert (Result.is_error (import host));
  print_s [%sexp (import root : (int * int) Or_error.t)];
  let target, token = login a "1" |> Or_error.ok_exn in
  let second, _ = login a "2" |> Or_error.ok_exn in
  assert (not (String.equal target second));
  assert (not (signed a token).superuser);
  assert (
    Result.is_error
      (User_access.login_oidc a ~issuer:"https://other.test/" ~sub:"1" ~email));
  let retire a ~transfer_admin =
    User_access.retire a ~source:"default" ~target ~transfer_admin
  in
  assert (Result.is_error (retire a ~transfer_admin:false));
  retire a ~transfer_admin:true |> Or_error.ok_exn;
  assert (not (Signed.valid root || Signed.valid host));
  assert (Result.is_error (User_access.check_single ~home:t.dir));
  let a = load ~allow_signup:true in
  retire a ~transfer_admin:true |> Or_error.ok_exn;
  List.iter [ "legacy"; "host"; token ] ~f:(fun token ->
    assert (Result.is_error (User_access.authenticate a (Some token))));
  let user, token =
    User_access.login_oidc a ~issuer ~sub:"1" ~email:None |> Or_error.ok_exn
  in
  assert (String.equal user target);
  let admin = signed a token in
  printf "transferred admin: %b\n" admin.superuser;
  User_access.retire a ~source:second ~target:"other" ~transfer_admin:false
  |> Or_error.ok_exn;
  let a = load ~allow_signup:true in
  assert (Result.is_error (login a "2"));
  let _, token = login a "1" |> Or_error.ok_exn in
  print_s [%sexp (import (signed a token) : (int * int) Or_error.t)];
  [%expect
    {|
    (Ok (2 1))
    transferred admin: true
    (Ok (0 3))
  |}]
;;

let%expect_test
    "password registration stores Argon2id and disabling invalidates issued \
     sessions"
  =
  with_sandbox
  @@ fun t ->
  let user = "new"
  and email = "New@Example.test"
  and password = "synthetic test passphrase" in
  let register a = User_access.register_password a ~user ~email ~password in
  assert (Result.is_error (register (access t.dir ~allow_signup:false)));
  let a = access t.dir ~allow_signup:true in
  let _, token = register a |> Or_error.ok_exn in
  let identity = signed a token in
  let file = In_channel.read_all (t.dir ^/ ".prigh/accounts.json") in
  assert (String.is_substring file ~substring:"$argon2id$");
  List.iter [ password; token; "other-token" ] ~f:(fun substring ->
    assert (not (String.is_substring file ~substring)));
  let inventory = User_access.accounts a |> Or_error.ok_exn in
  let json = Jsonaf.to_string (`Array inventory) in
  assert (not (String.is_substring json ~substring:"$argon2id$"));
  assert (String.is_substring json ~substring:"new@example.test");
  let disable s =
    Signed.manage s (`Object [ "user", `String user; "disable", `True ])
  in
  assert (Result.is_error (disable identity));
  assert (Result.is_error (disable (signed a "host")));
  ignore (disable (signed a "legacy") |> Or_error.ok_exn : Jsonaf.t);
  printf "valid after disable: %b\n" (Signed.valid identity);
  assert (Result.is_error (User_access.authenticate a (Some token)));
  assert (
    Result.is_error
      (User_access.validate_retirement
         a
         ~source:"other"
         ~target:user
         ~transfer_admin:false));
  [%expect {| valid after disable: false |}]
;;

let%test_unit "password verification, reset and stale login rejection" =
  with_sandbox
  @@ fun t ->
  let user = "local"
  and email = "local@example.test" in
  let store =
    Account_store.create ~home:(Some t.dir) ~legacy:[] |> Or_error.ok_exn
  in
  (* A synthetic libsodium fixture with low memory cost for this test only. *)
  let hash =
    "$argon2id$v=19$m=1024,t=2,p=1$68f8LZZ95qm9i1UXMZzOUw$VMA/kS3PFW0heQa+5egFYvqoO2BFGXcUV7H884rxU8M"
  in
  Account_store.update
    store
    [ { (Account_store.Account.make user) with
        email = Some email
      ; password = Some hash
      }
    ]
  |> Or_error.ok_exn;
  let a = access t.dir ~allow_signup:false in
  let login password =
    User_access.login_password a ~email:(String.uppercase email) ~password
  in
  assert (Result.is_error (login "different password"));
  let who, token = login "synthetic password" |> Or_error.ok_exn in
  assert (String.equal user who);
  let identity = signed a token in
  let params =
    `Object
      [ "user", `String user
      ; "email", `String email
      ; "create", `False
      ; "password", `String "updated synthetic value"
      ]
  in
  ignore
    (Signed.manage (signed a "legacy") params |> Or_error.ok_exn : Jsonaf.t);
  assert (not (Signed.valid identity));
  assert (Result.is_error (User_access.authenticate a (Some token)))
;;

let%test_unit "managed user names reserve default, tokens and existing worlds" =
  with_sandbox
  @@ fun t ->
  Core_unix.mkdir_p (t.dir ^/ ".prigh/namespaces/old");
  let store =
    Account_store.create ~home:(Some t.dir) ~legacy:[ "admin" ]
    |> Or_error.ok_exn
  in
  List.iter [ "default"; "admin"; "old"; "../bad"; "" ] ~f:(fun user ->
    assert (not (Account_store.available store user)));
  assert (Account_store.available store "new-user")
;;
