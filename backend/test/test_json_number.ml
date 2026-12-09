open! Core
open! Prigh

let%expect_test "floats are strict JSON numbers that read back to 15 digits" =
  List.iter
    [ 1234.56
    ; 1_000_000.0
    ; 1_234_567.89
    ; 0.0
    ; -0.0
    ; 1e21
    ; 1e-7
    ; -2.5
    ; 0.1 +. 0.2
    ; 1765000000.0
    ; 1765000000.123
    ; Float.max_finite_value
    ; Float.min_positive_subnormal_value
    ; Float.nan
    ; Float.infinity
    ; Float.neg_infinity
    ]
    ~f:(fun f ->
      let json = Json_number.of_float f in
      let text = Jsonaf.to_string json in
      let reads_back =
        match json with
        | `Number n ->
          Json_number.is_valid n
          && Float.(abs (of_string n - f) <= abs f * 1e-14)
          && Result.is_ok (Jsonaf.parse text)
        | `Null -> not (Float.is_finite f)
        | _ -> false
      in
      printf "%-24s %-24s %b\n" (Float.to_string f) text reads_back);
  [%expect
    {|
    1234.56                  1234.56                  true
    1000000.                 1000000                  true
    1234567.89               1234567.89               true
    0.                       0                        true
    -0.                      0                        true
    1e+21                    1e+21                    true
    1e-07                    1e-07                    true
    -2.5                     -2.5                     true
    0.30000000000000004      0.3                      true
    1765000000.              1765000000               true
    1765000000.123           1765000000.123           true
    1.7976931348623157e+308  1.7976931348623157e+308  true
    4.94065645841247e-324    4.94065645841247e-324    true
    nan                      null                     true
    inf                      null                     true
    -inf                     null                     true
    |}]
;;

let%expect_test "decimals round, without trailing zeros or separators" =
  List.iter
    [ 3, 1.5
    ; 3, 0.0004
    ; 3, -0.0004
    ; 3, 2.
    ; 6, 1234.5678912
    ; 6, 1_234_567.89
    ; 2, 1e21
    ; 0, 2.5
    ; -1, 1234.5
    ; 6, Float.nan
    ]
    ~f:(fun (decimals, f) ->
      printf
        "%d %s -> %s\n"
        decimals
        (Float.to_string f)
        (Jsonaf.to_string (Json_number.of_float ~decimals f)));
  [%expect
    {|
    3 1.5 -> 1.5
    3 0.0004 -> 0
    3 -0.0004 -> 0
    3 2. -> 2
    6 1234.5678912 -> 1234.567891
    6 1234567.89 -> 1234567.89
    2 1e+21 -> 1000000000000000000000
    0 2.5 -> 2
    -1 1234.5 -> 1234
    6 nan -> null
    |}]
;;

let%expect_test "is_valid follows RFC 8259" =
  List.iter
    [ "0"
    ; "-0"
    ; "12"
    ; "1.5"
    ; "1e5"
    ; "1E+5"
    ; "-1.5e-5"
    ; "1_234.5"
    ; "1."
    ; ".5"
    ; "01"
    ; "+1"
    ; "1e"
    ; "-"
    ; ""
    ; "nan"
    ; "inf"
    ; "0x10"
    ]
    ~f:(fun s -> printf "%-8S %b\n" s (Json_number.is_valid s));
  [%expect
    {|
    "0"      true
    "-0"     true
    "12"     true
    "1.5"    true
    "1e5"    true
    "1E+5"   true
    "-1.5e-5" true
    "1_234.5" false
    "1."     false
    ".5"     false
    "01"     false
    "+1"     false
    "1e"     false
    "-"      false
    ""       false
    "nan"    false
    "inf"    false
    "0x10"   false
    |}]
;;

let%expect_test "of_float_exact reads back as the same float" =
  List.iter
    [ 1765000000.123456
    ; 0.1 +. 0.2
    ; 42.
    ; -0.
    ; Float.max_finite_value
    ; Float.min_positive_subnormal_value
    ; Float.nan
    ]
    ~f:(fun f ->
      match Json_number.of_float_exact f with
      | `Number n ->
        printf
          "%s %b %b\n"
          n
          (Json_number.is_valid n)
          (Float.equal (Float.of_string n) f)
      | json -> print_endline (Jsonaf.to_string json));
  [%expect {|
    1765000000.123456 true true
    0.30000000000000004 true true
    42 true true
    0 true true
    1.7976931348623157e+308 true true
    4.94065645841247e-324 true true
    null
    |}]
;;
