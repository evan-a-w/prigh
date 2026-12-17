open! Core
open! Prigh
open Tool_test_helpers
module Json = Jsonaf

let show_credential r = print_s [%sexp (r : Credential.t Or_error.t)]

let%expect_test "credential json: api key, oauth, legacy string, errors" =
  let round_trip s =
    let c = Credential.of_json (Json.of_string s) in
    show_credential c;
    Result.iter c ~f:(fun c ->
      print_endline (Json.to_string (Credential.to_json c)))
  in
  round_trip {|{"type":"api_key","key":"sk-1"}|};
  [%expect
    {|
    (Ok (Api_key sk-1))
    {"type":"api_key","key":"sk-1"}
    |}];
  round_trip
    {|{"type":"oauth","access":"a","refresh":"r","expires":1700000000000,"accountId":"acct"}|};
  [%expect
    {|
    (Ok
     (Oauth
      ((access a) (refresh r) (expires_ms 1700000000000) (account_id (acct)))))
    {"type":"oauth","access":"a","refresh":"r","expires":1700000000000,"accountId":"acct"}
    |}];
  round_trip {|{"type":"oauth","access":"a","refresh":"r","expires":1.7e12}|};
  [%expect
    {|
    (Ok
     (Oauth ((access a) (refresh r) (expires_ms 1700000000000) (account_id ()))))
    {"type":"oauth","access":"a","refresh":"r","expires":1700000000000}
    |}];
  round_trip {|"sk-legacy"|};
  [%expect
    {|
    (Ok (Api_key sk-legacy))
    {"type":"api_key","key":"sk-legacy"}
    |}];
  round_trip {|{"type":"oauth","access":"a"}|};
  round_trip {|{"type":"magic"}|};
  round_trip {|[1]|};
  [%expect
    {|
    (Error "credential: missing string \"refresh\"")
    (Error "credential: unknown type \"magic\"")
    (Error "credential must be an object")
    |}]
;;

let%expect_test "oauth_needs_refresh uses a five minute margin" =
  let o =
    { Credential.Oauth.access = "a"
    ; refresh = "r"
    ; expires_ms = 1_000_000
    ; account_id = None
    ; client_id = None
    ; id_token = None
    ; scopes = []
    }
  in
  List.iter [ 0; 699_999; 700_000; 2_000_000 ] ~f:(fun now_ms ->
    printf "%d -> %b\n" now_ms (Credential.oauth_needs_refresh ~now_ms o));
  [%expect
    {|
    0 -> false
    699999 -> false
    700000 -> true
    2000000 -> true
    |}]
;;

let%expect_test
    "a failed update leaves the store usable and ignores stale temp files"
  =
  with_sandbox
  @@ fun t ->
  let path = Filename.concat t.dir "auth.json" in
  let store = Auth_store.create ~path in
  Out_channel.write_all (path ^ ".tmp") ~data:"unrelated";
  Or_error.ok_exn (Auth_store.set store Deepseek (Api_key "old"));
  (match Auth_store.modify store Deepseek ~f:(fun _ -> failwith "refresh") with
   | exception Failure _ -> ()
   | _ -> failwith "expected failure");
  print_s
    [%sexp (Auth_store.read store Deepseek : Credential.t option Or_error.t)];
  Or_error.ok_exn (Auth_store.set store Deepseek (Api_key "new"));
  print_endline (In_channel.read_all (path ^ ".tmp"));
  [%expect
    {|
    (Ok ((Api_key old)))
    unrelated
    |}]
;;

let%expect_test "store: set/read/list/remove, unknown providers preserved" =
  with_sandbox
  @@ fun t ->
  let path = Filename.concat t.dir "cfg/auth.json" in
  let store = Auth_store.create ~path in
  print_s
    [%sexp
      (Auth_store.list store : (Provider_id.t * Credential.t) list Or_error.t)];
  [%expect {| (Ok ()) |}];
  Or_error.ok_exn (Auth_store.set store Deepseek (Api_key "sk-ds"));
  Or_error.ok_exn
    (Auth_store.set
       store
       Anthropic
       (Oauth
          { access = "acc"
          ; refresh = "ref"
          ; expires_ms = 42
          ; account_id = None
          ; client_id = None
          ; id_token = None
          ; scopes = []
          }));
  print_string (In_channel.read_all path);
  [%expect
    {|
    {
      "deepseek": {
        "type": "api_key",
        "key": "sk-ds"
      },
      "anthropic": {
        "type": "oauth",
        "access": "acc",
        "refresh": "ref",
        "expires": 42
      }
    }
    |}];
  printf "%o\n" ((Core_unix.stat path).st_perm land 0o777);
  [%expect {| 600 |}];
  print_s
    [%sexp (Auth_store.read store Deepseek : Credential.t option Or_error.t)];
  print_s
    [%sexp (Auth_store.read store Openai : Credential.t option Or_error.t)];
  [%expect
    {|
    (Ok ((Api_key sk-ds)))
    (Ok ())
    |}];
  (* Hand-edited file with a foreign provider and the legacy string form. *)
  Out_channel.write_all
    path
    ~data:{|{"deepseek": "sk-legacy", "groq": {"type":"api_key","key":"g"}}|};
  print_s
    [%sexp
      (Auth_store.list store : (Provider_id.t * Credential.t) list Or_error.t)];
  [%expect {| (Ok ((Deepseek (Api_key sk-legacy)))) |}];
  Or_error.ok_exn (Auth_store.set store Openai (Api_key "sk-oa"));
  Or_error.ok_exn (Auth_store.remove store Deepseek);
  print_string (In_channel.read_all path);
  [%expect
    {|
    {
      "groq": {
        "type": "api_key",
        "key": "g"
      },
      "openai": {
        "type": "api_key",
        "key": "sk-oa"
      }
    }
    |}];
  (* modify sees the current value and can leave it unchanged. *)
  let mtime () = (Core_unix.stat path).st_mtime in
  let before = mtime () in
  let result =
    Auth_store.modify store Openai ~f:(fun current ->
      print_s [%sexp (current : Credential.t option)];
      Ok current)
  in
  print_s [%sexp (result : Credential.t option Or_error.t)];
  printf "rewritten: %b\n" Float.(mtime () <> before);
  [%expect
    {|
    ((Api_key sk-oa))
    (Ok ((Api_key sk-oa)))
    rewritten: false
    |}];
  Out_channel.write_all path ~data:"not json";
  print_s [%sexp (Or_error.is_error (Auth_store.list store) : bool)];
  Out_channel.write_all path ~data:{|{"openai": {"type":"oauth"}}|};
  print_endline
    (mask_sexp
       t
       [%sexp (Auth_store.read store Openai : Credential.t option Or_error.t)]);
  [%expect
    {|
    true
    (Error
     "$DIR/cfg/auth.json: the openai credential is unreadable (credential: missing string \"access\"): log in to openai again")
    |}]
;;

let%expect_test "store through a symlink (sharing pi's auth.json)" =
  with_sandbox
  @@ fun t ->
  let real = Filename.concat t.dir "pi/auth.json" in
  Core_unix.mkdir_p (Filename.dirname real);
  Out_channel.write_all
    real
    ~data:{|{"anthropic": {"type":"api_key","key":"pi"}}|};
  let link = Filename.concat t.dir "prigh/auth.json" in
  Core_unix.mkdir_p (Filename.dirname link);
  Core_unix.symlink ~target:real ~link_name:link;
  let store = Auth_store.create ~path:link in
  print_endline (mask t (Auth_store.path store));
  [%expect {| $DIR/pi/auth.json |}];
  let lock = Lock_dir.lock_path ~file:real in
  Or_error.ok_exn
    (Auth_store.modify store Anthropic ~f:(fun current ->
       print_s [%sexp (current : Credential.t option)];
       printf
         "lock next to the real file: %b\n"
         (Sys_unix.is_directory_exn lock);
       Ok (Some (Api_key "rotated")))
     |> Or_error.ignore_m);
  [%expect
    {|
    ((Api_key pi))
    lock next to the real file: true
    |}];
  printf
    "still a symlink: %b\n"
    (match (Core_unix.lstat link).st_kind with
     | S_LNK -> true
     | _ -> false);
  print_string (In_channel.read_all real);
  [%expect
    {|
    still a symlink: true
    {
      "anthropic": {
        "type": "api_key",
        "key": "rotated"
      }
    }
    |}];
  (* A path that does not exist yet is used as given. *)
  let fresh = Filename.concat t.dir "new/auth.json" in
  print_endline (mask t (Auth_store.path (Auth_store.create ~path:fresh)));
  [%expect {| $DIR/new/auth.json |}]
;;

let%expect_test
    "SIWC credential fields round-trip and stay backwards-compatible"
  =
  let siwc =
    Credential.Oauth
      { access = "siwc-acc"
      ; refresh = "siwc-ref"
      ; expires_ms = 1_700_003_600_000
      ; account_id = Some "sub-1"
      ; client_id = Some "oaiapp_abc"
      ; id_token = Some "hdr.pay.sig"
      ; scopes = [ "openid"; "offline_access"; "chatgpt.tokens.use.direct" ]
      }
  in
  let json = Credential.to_json siwc in
  print_endline (Json.to_string_hum json);
  print_s
    [%sexp
      (Credential.equal (Or_error.ok_exn (Credential.of_json json)) siwc : bool)];
  (* Legacy JSON without clientId/idToken/scopes parses with None/[]. *)
  let legacy_json =
    Json.of_string
      {|{"type":"oauth","access":"old-a","refresh":"old-r","expires":42,"accountId":"acct-old"}|}
  in
  let legacy = Or_error.ok_exn (Credential.of_json legacy_json) in
  print_endline (Json.to_string (Credential.to_json legacy));
  [%expect
    {|
    {
      "type": "oauth",
      "access": "siwc-acc",
      "refresh": "siwc-ref",
      "expires": 1700003600000,
      "accountId": "sub-1",
      "clientId": "oaiapp_abc",
      "idToken": "hdr.pay.sig",
      "scopes": [
        "openid",
        "offline_access",
        "chatgpt.tokens.use.direct"
      ]
    }
    true
    {"type":"oauth","access":"old-a","refresh":"old-r","expires":42,"accountId":"acct-old"}
    |}]
;;
