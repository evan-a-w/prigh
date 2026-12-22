open! Core
open! Import

module Event = struct
  type t =
    { event : string option
    ; data : string
    ; id : string option
    }
  [@@deriving sexp_of]
end

type t =
  { pending : Buffer.t
  ; mutable event : string option
  ; mutable data : string list
  ; mutable id : string option
  }

let create () =
  { pending = Buffer.create 1024; event = None; data = []; id = None }
;;

let reset t =
  t.event <- None;
  t.data <- [];
  t.id <- None
;;

(* WHATWG §9.2.6: a block with no [data:] lines is ignored (keepalive frames
   such as [event: ping\n\n] must not be dispatched as empty events). *)
let take_event t =
  if List.is_empty t.data
  then (
    reset t;
    None)
  else (
    let event =
      { Event.event = t.event
      ; data = String.concat ~sep:"\n" (List.rev t.data)
      ; id = t.id
      }
    in
    reset t;
    Some event)
;;

let handle_field t ~name ~value =
  match name with
  | "data" -> t.data <- value :: t.data
  | "event" -> t.event <- Some value
  | "id" -> t.id <- Some value
  | _ -> ()
;;

let handle_line t line =
  if String.is_empty line
  then take_event t
  else if Char.equal line.[0] ':'
  then None
  else (
    let name, value =
      match String.lsplit2 line ~on:':' with
      | None -> line, ""
      | Some (name, value) ->
        name, String.chop_prefix_if_exists value ~prefix:" "
    in
    handle_field t ~name ~value;
    None)
;;

let strip_cr line = String.chop_suffix_if_exists line ~suffix:"\r"

let feed t chunk =
  (* Scan only new bytes, even when a long line spans many reads. *)
  let rec loop pos events =
    match String.index_from chunk pos '\n' with
    | None ->
      Buffer.add_substring t.pending chunk ~pos ~len:(String.length chunk - pos);
      List.rev events
    | Some stop ->
      let len = stop - pos in
      let line =
        if Buffer.length t.pending = 0
        then String.sub chunk ~pos ~len
        else (
          Buffer.add_substring t.pending chunk ~pos ~len;
          let line = Buffer.contents t.pending in
          Buffer.clear t.pending;
          line)
      in
      let events =
        match handle_line t (strip_cr line) with
        | None -> events
        | Some event -> event :: events
      in
      loop (stop + 1) events
  in
  loop 0 []
;;

let finish t =
  let rest = Buffer.contents t.pending in
  Buffer.clear t.pending;
  if not (String.is_empty rest)
  then ignore (handle_line t (strip_cr rest) : Event.t option);
  take_event t
;;
