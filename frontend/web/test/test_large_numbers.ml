open! Core
module H = Harness
module P = Prigh_protocol

(* Under js_of_ocaml [int] has 32 bits: token totals, byte sizes, epoch
   milliseconds and GitHub's ids pass 2^31 in real use. Native tests (the
   TUI's) cannot catch it; these run on the 32-bit runtime. *)

let parse s = Or_error.ok_exn (P.Json.parse s)

let%expect_test "the runtime's int has 32 bits" =
  print_s [%sexp (Int.max_value : int)];
  [%expect {| 2147483647 |}]
;;

(* The production failure: an account's 7- and 30-day totals passed 2^31
   and Settings could not read [auth_status]. *)
let auth_json =
  let totals ~requests ~input ~output =
    sprintf
      {|{"requests":%d,"input":%s,"output":%s,"cache_read":2500000000,"cost_usd":12345.67}|}
      requests
      input
      output
  in
  sprintf
    {|[{"provider":"anthropic","name":"Anthropic","methods":[{"method":"api_key","label":"API key"}],"configured":{"method":"api_key","source":"auth.json"},"expires_ms":1789820702579,"accounts":[{"ref":"anthropic/main","id":"main","label":"Work","method":"api_key","source":"auth.json","default":true,"fallback":true,"usage":{"today":%s,"last_7_days":%s,"last_30_days":%s}}]}]|}
    (totals ~requests:120 ~input:"98000000" ~output:"1200000")
    (totals ~requests:4100 ~input:"2253812977" ~output:"25000000")
    (totals ~requests:15000 ~input:"3067778662" ~output:"2500000000")
;;

let%expect_test "an account's token totals past 2^31: decoded and shown" =
  let auth =
    Or_error.ok_exn (P.Json.list (parse auth_json) ~f:P.Auth_status.of_json)
  in
  let usage =
    Option.value_exn (List.hd_exn (List.hd_exn auth).accounts).usage
  in
  print_s [%sexp (usage.last_30_days : P.Login_usage.Totals.t)];
  List.iter
    (Prigh_ui.Login_usage_text.period_lines ~cost:true (Some usage))
    ~f:print_endline;
  [%expect
    {|
    ((requests 15000) (input 3067778662) (output 2500000000)
     (cache_read 2500000000) (cost_usd 12345.67))
    today    120 requests, 99M tokens, $12345.67
    7 days   4100 requests, 2.3B tokens, $12345.67
    30 days  15000 requests, 5.6B tokens, $12345.67
    |}];
  List.iter
    [ 999L; 9_999L; 999_400L; 9_999_999L; 999_999_999L; 9_999_999_999L ]
    ~f:(fun n -> printf "%Ld %s\n" n (Prigh_ui.Login_usage_text.tokens n));
  [%expect
    {|
    999 999
    9999 10.0k
    999400 999k
    9999999 10.0M
    999999999 1000M
    9999999999 10.0B
    |}];
  let h = H.create () in
  H.quiet h (fun () ->
    H.act h (Clock H.now);
    H.act h (Reply (Auth_status Refresh, Ok (Jsonaf.of_string auth_json))));
  H.act h (Settings_section Models);
  H.text h ~selector:".provider-login";
  [%expect
    {|
    (Focus dialog)
    (Rpc (method_ auth_status) (params ()) (tag (Auth_status Refresh)))
    (Rpc (method_ usage_limits) (params ()) (tag Usage_loaded))
    Work
    API key, default, takes over at usage limits.
    (Manage)
    Today 120 req 99M tok $12345.67
    7 days 4100 req 2.3B tok $12345.67
    30 days 15000 req 5.6B tok $12345.67
    |}]
;;

let%expect_test "byte sizes past 2^31: sessions, files, jobs, uploads" =
  let session ~id ~bytes =
    parse
      (sprintf
         {|{"id":"%s","path":"/s/%s","cwd":"/w","created_at":"2026-12-10T00:00:00Z","message_count":3,"bytes":%s}|}
         id
         id
         bytes)
  in
  let sessions =
    List.map
      [ session ~id:"a" ~bytes:"5000000000"
      ; session ~id:"b" ~bytes:"2147483648"
      ]
      ~f:(fun j -> Or_error.ok_exn (P.Session_summary.of_json j))
  in
  List.iter sessions ~f:(fun s ->
    printf "%Ld %s\n" s.bytes (P.Session_summary.size_string s.bytes));
  printf
    "total %s\n"
    (P.Session_summary.size_string (P.Session_summary.total_bytes sessions));
  [%expect
    {|
    5000000000 4.7 GB
    2147483648 2.0 GB
    total 6.7 GB
    |}];
  let deleted =
    P.Delete_result.of_json
      (parse
         {|{"deleted":[{"path":"/s/a","id":"a","bytes":5000000000},{"path":"/s/b","id":"b","bytes":2147483648}],"refused":[]}|})
  in
  print_s
    [%sexp
      (Or_error.map deleted ~f:P.Delete_result.summary : string Or_error.t)];
  [%expect {| (Ok "Deleted 2 sessions (6.7 GB)") |}];
  let listing =
    P.File_listing.of_json
      (parse
         {|{"path":"/data","home":"/home/u","entries":[{"name":"disk.img","kind":"file","size":5000000000,"mtime":1789820702579}],"total":1,"hidden":0}|})
  in
  print_s
    [%sexp
      (Or_error.map listing ~f:(fun l ->
         List.map l.entries ~f:(fun e -> e.name, e.size))
       : (string * Int64.t option) list Or_error.t)];
  [%expect {| (Ok ((disk.img (5000000000)))) |}];
  let job =
    P.Job_info.of_json
      (parse
         {|{"id":"j1","command":"yes","running":true,"delivered":false,"elapsed":3600.5,"bytes":12884901888}|})
  in
  print_s [%sexp (Or_error.map job ~f:(fun j -> j.bytes) : Int64.t Or_error.t)];
  [%expect {| (Ok 12884901888) |}];
  (* An upload's progress: [sent * 100] passed 2^31 from 21 MB. *)
  printf
    "%d%% %d%%\n"
    (Prigh_web.Files.percent ~sent:3_000_000_000L ~total:5_000_000_000L)
    (Prigh_web.Files.percent ~sent:30_000_000L ~total:60_000_000L);
  [%expect {| 60% 50% |}]
;;

let%expect_test "GitHub's run and job ids past 2^31 in a repo call" =
  let summary arguments =
    Prigh_ui.Tool_summary.repo
      (Prigh_ui.Tool_args.of_call { id = "c1"; name = "repo"; arguments })
  in
  print_s
    [%sexp
      ([ summary {|{"action":"run","run":12345678901}|}
       ; summary {|{"action":"logs","job":34567890123}|}
       ]
       : string option list)];
  [%expect {| (("run run 12345678901") ("logs job 34567890123")) |}]
;;

let%expect_test "token counts past 2^31 in usage, charts and progress" =
  print_s
    [%sexp
      (P.Usage.of_json
         (parse {|{"input":3067778662,"output":2500000000,"cache_read":0}|})
       : P.Usage.t Or_error.t)];
  [%expect {| (Ok ((input 3067778662) (output 2500000000) (cache_read 0))) |}];
  print_endline (Prigh_web.Status_view.tokens 3_067_778_662.);
  print_endline (Loon_ui.Chart_scale.num 5_000_000_000.);
  print_endline (Loon_ui.Chart_scale.num (-0.));
  [%expect
    {|
    3.1B
    5000000000
    0
    |}];
  (* [int_field] fails cleanly past 2^31: such a field is [int64_field]'s. *)
  let j = parse {|{"n":3067778662,"f":3.0e9}|} in
  print_s
    [%sexp
      (P.Json.int_field j "n" : int Or_error.t)
    , (P.Json.int64_field j "n" : Int64.t Or_error.t)
    , (P.Json.int64_field j "f" : Int64.t Or_error.t)];
  [%expect
    {|
    ((Error "field \"n\": integer \"3067778662\" out of range") (Ok 3067778662)
     (Ok 3000000000))
    |}];
  List.iter
    [ {|-3067778662|}; {|9223372036854775807|}; {|1e20|}; {|"12"|} ]
    ~f:(fun n ->
      let j = parse (sprintf {|{"n":%s}|} n) in
      print_s
        [%sexp
          (P.Json.int64_field j "n" : Int64.t Or_error.t)
        , (Option.map (P.Json.field j "n") ~f:P.Json.to_int64
           : Int64.t Or_error.t option)]);
  print_s [%sexp (P.Json.to_int64 (`Number "1.5x") : Int64.t Or_error.t)];
  [%expect {|
    ((Ok -3067778662) ((Ok -3067778662)))
    ((Ok 9223372036854775807) ((Ok 9223372036854775807)))
    ((Error "field \"n\": integer \"1e20\" out of range")
     ((Error "integer \"1e20\" out of range")))
    ((Error "field \"n\": expected number, got \"12\"")
     ((Error "expected number, got \"12\"")))
    (Error "bad integer \"1.5x\"")
    |}];
  List.iter
    Prigh_ui.Token_count.Style.[ Short; Status; Detail; Thousands ]
    ~f:(fun style ->
      print_endline (Prigh_ui.Token_count.to_string ~style 3_067_778_662.));
  [%expect {|
    3.1B
    3.1B
    3.1B
    3.1B
    |}]
;;

let%expect_test "a reply that cannot be read: which item, and what to do" =
  let h = H.create () in
  H.quiet h (fun () -> H.act h (Clock H.now));
  H.act
    h
    (Reply
       ( Auth_status Refresh
       , Ok
           (Jsonaf.of_string
              {|[{"provider":"a","name":"A","methods":[]},{"provider":"b","name":"B","methods":[],"accounts":[{"ref":"b/x"}]}]|})
       ));
  H.text h ~selector:".toast";
  [%expect
    {| Could not read the backend's reply: (in [1] (in accounts[0] "missing field \"id\"")). Reload the page; if this persists, prigh-web and the backend may be different versions. (Dismiss) |}]
;;
