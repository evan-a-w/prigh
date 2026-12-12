open! Core
open! Prigh

let show t = print_s [%sexp (t : Truncate.t)]

let%expect_test
    "byte budgets keep whole characters, including at extreme limits"
  =
  let s = "a😀éz" in
  List.iter [ Int.min_value; 0; 1; 2; 3; 5; Int.max_value ] ~f:(fun max_bytes ->
    printf
      "%s|%s\n"
      (Truncate.head ~max_bytes s).text
      (Truncate.tail ~max_bytes s).text);
  print_endline (Truncate.head_and_tail ~max_bytes:6 s).text;
  printf "%S\n" (Truncate.tail ~max_lines:0 s).text;
  printf "%S\n" (Truncate.head_and_tail ~max_lines:(-1) "").text;
  [%expect
    {|
    |
    |
    a|z
    a|z
    a|éz
    a😀|éz
    a😀éz|a😀éz
    a[... 0 lines (4 bytes) omitted ...]
    éz
    ""
    ""
    |}]
;;

let%expect_test
    "job tails: exact fits, compaction, single long lines and byte offsets"
  =
  let tail = Output_tail.create ~capacity:4 () in
  List.iter [ "x\nabc\n"; "before\ndef\n"; "123456"; "😀ab" ] ~f:(fun chunk ->
    Output_tail.add tail chunk;
    print_s [%sexp (Output_tail.lines tail : string list)]);
  printf
    "%d %s\n"
    (Output_tail.total_bytes tail)
    (Output_tail.since tail (Output_tail.total_bytes tail - 2));
  let small = Output_tail.create ~capacity:3 () in
  Output_tail.add small "hello";
  print_endline (Output_tail.since small Int.min_value);
  [%expect
    {|
    (abc)
    (def)
    (3456)
    (ab)
    29 ab
    llo
    |}]
;;

let%expect_test "exact byte windows, original endings and a split long line" =
  printf "%S\n" (Truncate.tail ~max_bytes:4 "x\nabc\n").text;
  printf "%S\n" (Truncate.tail ~max_bytes:4 "abcdef\n").text;
  printf "%S\n" (Truncate.tail ~max_lines:1 "a\r\nb").text;
  printf "%S\n" (Truncate.head ~max_lines:1 "a\r\nb").text;
  print_endline (Truncate.head_and_tail ~max_bytes:6 "abcdefgh").text;
  [%expect
    {|
    "abc\n"
    "def\n"
    "b"
    "a\r\n"
    ab[... 0 lines (2 bytes) omitted ...]
    efgh
    |}]
;;

let%expect_test "count_lines" =
  print_s
    [%sexp
      (List.map [ ""; "a"; "a\n"; "a\nb"; "a\nb\n" ] ~f:Truncate.count_lines
       : int list)];
  [%expect {| (0 1 1 2 2) |}]
;;

let%expect_test "head/tail by lines" =
  let s = "1\n2\n3\n4\n5\n" in
  show (Truncate.head ~max_lines:2 s);
  show (Truncate.tail ~max_lines:2 s);
  show (Truncate.head ~max_lines:10 s);
  [%expect
    {|
    ((text  "1\
           \n2\
           \n") (truncated true) (total_lines 5) (total_bytes 10))
    ((text  "4\
           \n5\
           \n") (truncated true) (total_lines 5) (total_bytes 10))
    ((text  "1\
           \n2\
           \n3\
           \n4\
           \n5\
           \n")
     (truncated false) (total_lines 5) (total_bytes 10))
    |}]
;;

let%expect_test "head/tail by bytes cut at line boundaries" =
  let s = "aaaa\nbbbb\ncccc\n" in
  show (Truncate.head ~max_bytes:7 s);
  show (Truncate.tail ~max_bytes:7 s);
  show (Truncate.head ~max_bytes:3 "no-newline-here");
  [%expect
    {|
    ((text "aaaa\n") (truncated true) (total_lines 3) (total_bytes 15))
    ((text "cccc\n") (truncated true) (total_lines 3) (total_bytes 15))
    ((text no-) (truncated true) (total_lines 1) (total_bytes 15))
    |}]
;;
