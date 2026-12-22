open! Core

(* js_of_ocaml's stack is small: a long session's replies must still parse. *)
let%expect_test "big JSON arrays parse in the browser" =
  let n = 200_000 in
  let json = Buffer.create (n * 40) in
  Buffer.add_char json '[';
  for i = 0 to n - 1 do
    if i > 0 then Buffer.add_char json ',';
    bprintf json {|{"id":"e%d","text":"hello \u00e9"}|} i
  done;
  Buffer.add_char json ']';
  (match Prigh_protocol.Json.parse (Buffer.contents json) with
   | Ok (`Array l) -> printf "%d items\n" (List.length l)
   | Ok _ -> print_endline "not an array"
   | Error e -> print_s [%sexp (e : Error.t)]);
  [%expect {| 200000 items |}]
;;
