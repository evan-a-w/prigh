open! Core
open! Prigh
module Importer = Authentik_import.For_testing

let group = "01234567-89ab-4cde-a123-0123456789ab"
let issuer = "https://id.example.org/application/o/prigh/"
let getenv entries key = List.Assoc.find entries key ~equal:String.equal
let read _ = "fixture-token\n"

let oidc =
  Authentik.For_testing.config
    ~getenv:
      (getenv
         [ "PRIGH_AUTHENTIK_ISSUER", issuer
         ; "PRIGH_AUTHENTIK_CLIENT_ID", "prigh"
         ; "PRIGH_AUTHENTIK_CLIENT_SECRET", "fixture-client"
         ; ( "PRIGH_AUTHENTIK_REDIRECT_URI"
           , "https://example.org/auth/authentik/callback" )
         ])
    ~read
  |> Or_error.ok_exn
;;

let scope = "PRIGH_AUTHENTIK_IMPORT_GROUP", group
let file = "PRIGH_AUTHENTIK_API_TOKEN_FILE", "fixture"
let token = "PRIGH_AUTHENTIK_API_TOKEN", "fixture-token"

let%expect_test
    "directory access requires OIDC, a group UUID and one API secret"
  =
  let check oidc entries =
    match Importer.config ~getenv:(getenv entries) ~read oidc with
    | Ok None -> print_endline "disabled"
    | Ok (Some _) -> print_endline "configured"
    | Error _ -> print_endline "rejected"
  in
  check oidc [];
  check None [ scope; token ];
  check oidc [ scope ];
  check oidc [ token ];
  check oidc [ fst scope, "staff"; file ];
  check oidc [ scope; token; file ];
  check oidc [ scope; fst token, "bad\r\nheader" ];
  check oidc [ scope; token ];
  check oidc [ scope; file ];
  [%expect
    {|
    disabled
    rejected
    rejected
    rejected
    rejected
    rejected
    rejected
    configured
    configured |}]
;;

let uuid n = sprintf "aaaaaaaa-bbbb-4ccc-8ddd-%012d" n

let user ?(active = true) ?(member = true) n kind =
  `Object
    [ "uuid", `String (uuid n)
    ; "uid", `String "unrelated"
    ; "type", `String kind
    ; "is_superuser", `True
    ; ("is_active", if active then `True else `False)
    ; "email", `String "same@example.org"
    ; "groups", `Array [ `String (if member then group else uuid 42) ]
    ]
;;

let page first rows =
  `Object
    [ ( "pagination"
      , `Object
          [ "count", `Number "5"
          ; "current", `Number (if first then "1" else "2")
          ; "next", `Number (if first then "2" else "0")
          ; "total_pages", `Number "2"
          ] )
    ; "results", `Array rows
    ]
;;

let%expect_test
    "admin-only, all pages before import, UUID identity with signup off"
  =
  Tool_test_helpers.with_sandbox (fun sandbox ->
    let access =
      User_access.create_persistent
        ~home:sandbox.dir
        ~allow_signup:false
        (Namespace.parse_spec "admin=a,guest=g" |> Or_error.ok_exn)
        ~host_tokens:(Namespace.parse_spec "admin=h" |> Or_error.ok_exn)
        ~superusers:[ "admin" ]
      |> Or_error.ok_exn
    in
    let signed token =
      User_access.authenticate access (Some token) |> Or_error.ok_exn |> fst
    in
    let config =
      Importer.config ~getenv:(getenv [ scope; file ]) ~read oidc
      |> Or_error.ok_exn
      |> Option.value_exn
    in
    let pull token request = Importer.pull ~request config (signed token) in
    let never ~url:_ = failwith "unexpected API request" in
    List.iter [ "g"; "h" ] ~f:(fun token ->
      assert (Result.is_error (pull token never)));
    let first =
      page
        true
        [ user 1 "internal"
        ; user ~active:false 2 "internal"
        ; user 3 "service_account"
        ]
    in
    let request second ~url =
      let expected n =
        sprintf
          "https://id.example.org/api/v3/core/users/?groups_by_pk=%s&page_size=100&page=%d&include_groups=false"
          group
          n
      in
      if String.equal url (expected 1)
      then Ok first
      else (
        assert (String.equal url (expected 2));
        second)
    in
    List.iter
      [ Or_error.error_string "private API response"
      ; Ok (page false [ user 4 "internal"; `Object [] ])
      ; Ok (page false [ user 4 "internal"; user 1 "internal" ])
      ; Ok (page false [])
      ]
      ~f:(fun second ->
        let error =
          pull "a" (request second) |> Result.error |> Option.value_exn
        in
        assert (
          not
            (String.is_substring
               (Error.to_string_hum error)
               ~substring:"private")));
    let login n =
      User_access.login_oidc
        access
        ~issuer
        ~sub:(uuid n)
        ~email:(Some "same@example.org")
      |> function
      | Error _ -> false
      | Ok (_, bearer) ->
        assert (not (signed bearer).superuser);
        true
    in
    printf "after failures: %b\n" (login 1);
    let second =
      page false [ user 4 "external"; user ~member:false 5 "internal" ]
    in
    for _ = 1 to 2 do
      pull "a" (request (Ok second))
      |> Or_error.ok_exn
      |> Jsonaf.to_string
      |> print_endline
    done;
    print_s [%sexp (List.filter [ 1; 2; 3; 4; 5 ] ~f:login : int list)]);
  [%expect
    {|
    after failures: false
    {"created":2,"skipped":3}
    {"created":0,"skipped":5}
    (1 4) |}]
;;
