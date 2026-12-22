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
  ; mutable after_cr : bool
  ; mutable event : string option
  ; mutable data : string list
  ; mutable id : string option
  }

let create () =
  { pending = Buffer.create 1024
  ; after_cr = false
  ; event = None
  ; data = []
  ; id = None
  }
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
      ; data =
          (match t.data with
           | [ value ] -> value
           | values -> String.concat ~sep:"\n" (List.rev values))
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
      match String.index line ':' with
      | None -> line, ""
      | Some colon ->
        (* Skip the optional space before copying a possibly large value. *)
        let pos = colon + 1 in
        let pos =
          if pos < String.length line && Char.equal line.[pos] ' '
          then pos + 1
          else pos
        in
        String.prefix line colon, String.drop_prefix line pos
    in
    handle_field t ~name ~value;
    None)
;;

let feed t chunk =
  (* Scan only new bytes. A CR ends the line immediately, even if its
     optional LF arrives in the next chunk. *)
  let start = ref 0 in
  let events = ref [] in
  String.iteri chunk ~f:(fun i c ->
    let skip = t.after_cr && Char.equal c '\n' in
    t.after_cr <- Char.equal c '\r';
    if skip
    then start := i + 1
    else if t.after_cr || Char.equal c '\n'
    then (
      let pos = !start in
      let len = i - pos in
      let line =
        if Buffer.length t.pending = 0
        then String.sub chunk ~pos ~len
        else (
          Buffer.add_substring t.pending chunk ~pos ~len;
          let line = Buffer.contents t.pending in
          Buffer.clear t.pending;
          line)
      in
      start := i + 1;
      Option.iter (handle_line t line) ~f:(fun e -> events := e :: !events)));
  Buffer.add_substring
    t.pending
    chunk
    ~pos:!start
    ~len:(String.length chunk - !start);
  List.rev !events
;;

let finish t =
  let rest = Buffer.contents t.pending in
  Buffer.clear t.pending;
  t.after_cr <- false;
  if not (String.is_empty rest)
  then ignore (handle_line t rest : Event.t option);
  take_event t
;;
