open! Core
open! Import

type t =
  { text : string
  ; truncated : bool
  ; total_lines : int
  ; total_bytes : int
  }
[@@deriving sexp_of]

let default_max_lines = 2000
let default_max_bytes = 50 * 1024

let count_lines s =
  if String.is_empty s
  then 0
  else
    String.count s ~f:(Char.equal '\n')
    + if Char.equal s.[String.length s - 1] '\n' then 0 else 1
;;

(* Scan only the byte windows, keeping original offsets even for CRLF and
   unterminated lines. Splitting the full input can dwarf the output itself. *)
let prefix s ~max_lines ~max_bytes =
  let stop = Int.min (String.length s) max_bytes in
  let rec scan i lines boundary =
    if lines >= max_lines
    then i
    else if i >= stop
    then if i < String.length s && boundary > 0 then boundary else i
    else if Char.equal s.[i] '\n'
    then scan (i + 1) (lines + 1) (i + 1)
    else scan (i + 1) lines boundary
  in
  String.prefix s (fst (Utf8.boundaries s (scan 0 0 0)))
;;

let suffix s ~max_lines ~max_bytes =
  let n = String.length s in
  let start = Int.max 0 (n - Int.max 0 max_bytes) in
  let rec scan i lines boundary =
    if lines >= max_lines
    then i
    else if i <= start
    then
      if i > 0 && boundary < n && not (Char.equal s.[i - 1] '\n')
      then boundary
      else i
    else if i < n && Char.equal s.[i - 1] '\n'
    then if lines + 1 >= max_lines then i else scan (i - 1) (lines + 1) i
    else scan (i - 1) lines boundary
  in
  String.drop_prefix s (snd (Utf8.boundaries s (scan n 0 n)))
;;

let head ?(max_lines = default_max_lines) ?(max_bytes = default_max_bytes) s =
  let total_lines = count_lines s in
  let total_bytes = String.length s in
  let text = prefix s ~max_lines ~max_bytes in
  { text
  ; truncated = String.length text < total_bytes
  ; total_lines
  ; total_bytes
  }
;;

let tail ?(max_lines = default_max_lines) ?(max_bytes = default_max_bytes) s =
  let total_lines = count_lines s in
  let total_bytes = String.length s in
  let text = suffix s ~max_lines ~max_bytes in
  { text
  ; truncated = String.length text < total_bytes
  ; total_lines
  ; total_bytes
  }
;;

let head_and_tail
      ?(max_lines = default_max_lines)
      ?(max_bytes = default_max_bytes)
      s
  =
  let max_lines = Int.max 0 max_lines in
  let max_bytes = Int.max 0 max_bytes in
  let total_lines = count_lines s in
  let total_bytes = String.length s in
  if total_lines <= max_lines && total_bytes <= max_bytes
  then { text = s; truncated = false; total_lines; total_bytes }
  else (
    let head = prefix ~max_lines:(max_lines / 3) ~max_bytes:(max_bytes / 3) s in
    let head_lines = count_lines head in
    let tail =
      suffix
        ~max_lines:(max_lines - head_lines)
        ~max_bytes:(max_bytes - String.length head)
        s
    in
    let omitted_lines =
      Int.max 0 (total_lines - head_lines - count_lines tail)
    in
    let omitted_bytes = total_bytes - String.length head - String.length tail in
    { text =
        sprintf
          "%s[... %d lines (%d bytes) omitted ...]\n%s"
          head
          omitted_lines
          omitted_bytes
          tail
    ; truncated = true
    ; total_lines
    ; total_bytes
    })
;;
