open! Core

type t =
  { capacity : int
  ; buffer : Buffer.t
  ; mutable total_bytes : int
  }

let create ?(capacity = 1_048_576) () =
  { capacity = Int.max 0 capacity
  ; buffer = Buffer.create 1024
  ; total_bytes = 0
  }
;;

(* Trimming at twice the capacity keeps [add] amortised O(chunk). *)
let add t chunk =
  t.total_bytes <- t.total_bytes + String.length chunk;
  Buffer.add_string t.buffer chunk;
  let len = Buffer.length t.buffer in
  if len - t.capacity > Int.max 4 t.capacity
  then (
    (* Keep enough lookbehind for a newline or a split UTF-8 character. *)
    let kept =
      Buffer.To_string.sub
        t.buffer
        ~pos:(len - t.capacity - 4)
        ~len:(t.capacity + 4)
    in
    Buffer.clear t.buffer;
    Buffer.add_string t.buffer kept)
;;

let total_bytes t = t.total_bytes

let lines t =
  let len = Buffer.length t.buffer in
  let start = Int.max 0 (len - t.capacity) in
  let text =
    if start = 0
    then Buffer.contents t.buffer
    else (
      let pos = Int.max 0 (start - 4) in
      let window = Buffer.To_string.sub t.buffer ~pos ~len:(len - pos) in
      (Truncate.tail ~max_lines:Int.max_value ~max_bytes:t.capacity window).text)
  in
  let lines = String.split text ~on:'\n' in
  let lines =
    match List.last lines with
    | Some "" -> List.drop_last_exn lines
    | _ -> lines
  in
  List.map lines ~f:(fun line ->
    Utf8.sanitize (String.chop_suffix_if_exists line ~suffix:"\r"))
;;

let since t offset =
  let len = Buffer.length t.buffer in
  let offset = Int.clamp_exn offset ~min:0 ~max:t.total_bytes in
  let pos = len - Int.min t.capacity (t.total_bytes - offset) in
  Buffer.To_string.sub t.buffer ~pos ~len:(len - pos)
;;

let last_line t =
  List.rev (lines t)
  |> List.find ~f:(fun line -> not (String.is_empty (String.strip line)))
;;
