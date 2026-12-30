open! Core
open! Import

let guid = "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"

let accept_key key =
  Base64.encode_exn
    (Digestif.SHA1.to_raw_string (Digestif.SHA1.digest_string (key ^ guid)))
;;

module Opcode = struct
  type t =
    | Continuation
    | Text
    | Binary
    | Close
    | Ping
    | Pong
  [@@deriving sexp_of, equal]

  let of_int = function
    | 0 -> Some Continuation
    | 1 -> Some Text
    | 2 -> Some Binary
    | 8 -> Some Close
    | 9 -> Some Ping
    | 10 -> Some Pong
    | _ -> None
  ;;

  let to_int = function
    | Continuation -> 0
    | Text -> 1
    | Binary -> 2
    | Close -> 8
    | Ping -> 9
    | Pong -> 10
  ;;
end

module Frame = struct
  type t =
    { fin : bool
    ; opcode : Opcode.t
    ; payload : string
    }
  [@@deriving sexp_of, equal]
end

let apply_mask ~mask payload =
  String.mapi payload ~f:(fun i c ->
    Char.of_int_exn (Char.to_int c lxor Char.to_int mask.[i land 3]))
;;

let encode ?mask (frame : Frame.t) =
  let buf = Buffer.create (String.length frame.payload + 14) in
  Buffer.add_char
    buf
    (Char.of_int_exn
       ((if frame.fin then 0x80 else 0) lor Opcode.to_int frame.opcode));
  let len = String.length frame.payload in
  let mask_bit = if Option.is_some mask then 0x80 else 0 in
  if len < 126
  then Buffer.add_char buf (Char.of_int_exn (mask_bit lor len))
  else if len < 65536
  then (
    Buffer.add_char buf (Char.of_int_exn (mask_bit lor 126));
    Buffer.add_char buf (Char.of_int_exn (len lsr 8));
    Buffer.add_char buf (Char.of_int_exn (len land 0xff)))
  else (
    Buffer.add_char buf (Char.of_int_exn (mask_bit lor 127));
    for shift = 7 downto 0 do
      Buffer.add_char buf (Char.of_int_exn ((len lsr (shift * 8)) land 0xff))
    done);
  (match mask with
   | None -> Buffer.add_string buf frame.payload
   | Some mask ->
     Buffer.add_string buf mask;
     Buffer.add_string buf (apply_mask ~mask frame.payload));
  Buffer.contents buf
;;

exception Protocol_error of string

let max_payload = 64 * 1024 * 1024

let read_frame reader : Frame.t =
  let b0 = Char.to_int (Eio.Buf_read.any_char reader) in
  let b1 = Char.to_int (Eio.Buf_read.any_char reader) in
  let fin = b0 land 0x80 <> 0 in
  if b0 land 0x70 <> 0 then raise (Protocol_error "unexpected reserved bits");
  let opcode =
    match Opcode.of_int (b0 land 0x0f) with
    | Some op -> op
    | None ->
      raise (Protocol_error (sprintf "unknown opcode %d" (b0 land 0x0f)))
  in
  let masked = b1 land 0x80 <> 0 in
  if b0 land 8 <> 0 && ((not fin) || b1 land 0x7f > 125)
  then raise (Protocol_error "invalid control frame");
  if Opcode.equal opcode Close && b1 land 0x7f = 1
  then raise (Protocol_error "invalid close payload");
  let len =
    match b1 land 0x7f with
    | 126 -> Eio.Buf_read.BE.uint16 reader
    | 127 ->
      let n = Eio.Buf_read.BE.uint64 reader in
      if Int64.(n < 0L || n > of_int max_payload)
      then raise (Protocol_error "frame too large")
      else Int64.to_int_exn n
    | n -> n
  in
  if len > max_payload then raise (Protocol_error "frame too large");
  let mask = if masked then Some (Eio.Buf_read.take 4 reader) else None in
  let payload = Eio.Buf_read.take len reader in
  let payload =
    match mask with
    | None -> payload
    | Some mask -> apply_mask ~mask payload
  in
  { fin; opcode; payload }
;;

module Message = struct
  type t =
    | Text of string
    | Binary of string
    | Close of int option
    | Ping of string
    | Pong of string
  [@@deriving sexp_of, equal]
end

let close_code payload =
  if String.length payload >= 2
  then Some ((Char.to_int payload.[0] lsl 8) lor Char.to_int payload.[1])
  else None
;;

module Message_reader = struct
  type t =
    { reader : Eio.Buf_read.t
    ; mutable partial : (Opcode.t * Buffer.t) option
    }

  let create reader = { reader; partial = None }

  let data opcode payload : Message.t =
    match opcode with
    | Opcode.Text -> Text payload
    | _ -> Binary payload
  ;;

  (* Reassembles fragmented data messages; control frames may interleave. *)
  let step t : Message.t =
    let frame = read_frame t.reader in
    match frame.opcode, t.partial with
    | Close, _ -> Close (close_code frame.payload)
    | Ping, _ -> Ping frame.payload
    | Pong, _ -> Pong frame.payload
    | (Text | Binary), Some _ ->
      raise (Protocol_error "data frame while a fragmented message is pending")
    | Continuation, None ->
      raise (Protocol_error "continuation frame without a start")
    | (Text | Binary), None ->
      if frame.fin
      then data frame.opcode frame.payload
      else (
        let buf = Buffer.create (String.length frame.payload) in
        Buffer.add_string buf frame.payload;
        t.partial <- Some (frame.opcode, buf);
        raise_notrace Exit)
    | Continuation, Some (opcode, buf) ->
      if String.length frame.payload > max_payload - Buffer.length buf
      then raise (Protocol_error "message too large");
      Buffer.add_string buf frame.payload;
      if frame.fin
      then (
        t.partial <- None;
        data opcode (Buffer.contents buf))
      else raise_notrace Exit
  ;;

  let rec next t =
    match step t with
    | message -> message
    | exception Exit -> next t
  ;;
end

let close_payload code =
  String.of_char_list
    [ Char.of_int_exn ((code lsr 8) land 0xff)
    ; Char.of_int_exn (code land 0xff)
    ]
;;

type t =
  { reader : Message_reader.t
  ; flow : Eio.Flow.sink_ty Eio.Resource.t
  ; write_mutex : Eio.Mutex.t
  ; mutable closed : bool
  ; mask : unit -> string option
  ; mutable heard_seq : int
    (** incremented whenever an inbound frame arrives from the peer *)
  ; mutable write_seq : int (** incremented when an outbound write starts *)
  ; mutable writing : bool
  }

let write t frame =
  Eio.Mutex.use_rw ~protect:false t.write_mutex (fun () ->
    if not t.closed
    then (
      t.write_seq <- t.write_seq + 1;
      t.writing <- true;
      Exn.protect
        ~f:(fun () ->
          match
            Eio.Flow.copy_string (encode ?mask:(t.mask ()) frame) t.flow
          with
          | () -> ()
          | exception (Eio.Cancel.Cancelled _ as exn) ->
            t.closed <- true;
            raise exn
          | exception _ -> t.closed <- true)
        ~finally:(fun () -> t.writing <- false)))
;;

let create ?(role = `Server) ~reader ~flow () =
  let mask =
    match role with
    | `Server -> fun () -> None
    | `Client ->
      fun () ->
        Some (String.init 4 ~f:(fun _ -> Char.of_int_exn (Random.int 256)))
  in
  { reader = Message_reader.create reader
  ; flow :> Eio.Flow.sink_ty Eio.Resource.t
  ; write_mutex = Eio.Mutex.create ()
  ; closed = false
  ; mask
  ; heard_seq = 0
  ; write_seq = 0
  ; writing = false
  }
;;

module Refusal = struct
  type t =
    { status : string
    ; headers : (string * string) list
    }
  [@@deriving sexp_of]

  let header t name =
    List.Assoc.find t.headers ~equal:String.Caseless.equal name
  ;;

  let code t =
    match String.lsplit2 t.status ~on:' ' with
    | Some (code, _) -> Int.of_string_opt code
    | None -> Int.of_string_opt t.status
  ;;

  let to_string t =
    match code t with
    | Some _ -> "HTTP " ^ t.status
    | None -> t.status
  ;;
end

let connect ?(headers = []) ~reader ~flow ~host ~target () =
  let key =
    Base64.encode_exn
      (String.init 16 ~f:(fun _ -> Char.of_int_exn (Random.int 256)))
  in
  Eio.Flow.copy_string
    (sprintf
       "GET %s HTTP/1.1\r\n\
        Host: %s\r\n\
        Upgrade: websocket\r\n\
        Connection: Upgrade\r\n\
        Sec-WebSocket-Key: %s\r\n\
        Sec-WebSocket-Version: 13\r\n\
        %s\r\n"
       target
       host
       key
       (String.concat
          (List.map headers ~f:(fun (name, value) ->
             sprintf "%s: %s\r\n" name value))))
    flow;
  let status = Eio.Buf_read.line reader in
  let rec headers acc =
    match Eio.Buf_read.line reader with
    | "" -> List.rev acc
    | line ->
      (match String.lsplit2 line ~on:':' with
       | Some (name, value) ->
         headers ((String.strip name, String.strip value) :: acc)
       | None -> headers acc)
  in
  let headers = headers [] in
  let accept =
    List.Assoc.find headers ~equal:String.Caseless.equal "Sec-WebSocket-Accept"
  in
  match String.lsplit2 status ~on:' ' with
  | Some (_, rest) when String.is_prefix rest ~prefix:"101" ->
    if Option.equal String.equal accept (Some (accept_key key))
    then Ok (create ~role:`Client ~reader ~flow ())
    else
      Error
        { Refusal.status =
            "a WebSocket handshake with the wrong Sec-WebSocket-Accept"
        ; headers
        }
  | Some (_, rest) -> Error { Refusal.status = String.strip rest; headers }
  | None ->
    Error
      { Refusal.status = sprintf "%S, not HTTP" (String.prefix status 80)
      ; headers = []
      }
;;

let send_text t text = write t { fin = true; opcode = Text; payload = text }
let send_binary t data = write t { fin = true; opcode = Binary; payload = data }

let close ?(code = 1000) t =
  if not t.closed
  then (
    (try
       write t { fin = true; opcode = Close; payload = close_payload code }
     with
     | Eio.Cancel.Cancelled _ -> ());
    t.closed <- true)
;;

let rec read t =
  if t.closed
  then None
  else (
    match (Message_reader.next t.reader : Message.t) with
    | exception (End_of_file | Eio.Io _ | Eio.Buf_read.Buffer_limit_exceeded) ->
      t.closed <- true;
      None
    | exception Protocol_error _ ->
      close ~code:1002 t;
      None
    | message ->
      t.heard_seq <- t.heard_seq + 1;
      (match message with
       | Text text -> Some (`Text text)
       | Binary data -> Some (`Binary data)
       | Ping payload ->
         write t { fin = true; opcode = Pong; payload };
         read t
       | Pong _ -> read t
       | Close code ->
         close ?code t;
         None))
;;

let rec read_text t =
  match read t with
  | None -> None
  | Some (`Text text) -> Some text
  | Some (`Binary _) -> read_text t
;;

let is_closed t = t.closed

let mono_seconds clock =
  Int64.to_float (Mtime.to_uint64_ns (Eio.Time.Mono.now clock)) /. 1e9
;;

let keepalive
      t
      ~clock
      ~shutdown
      ?(interval = 15.)
      ?(timeout = 45.)
      ?(write_timeout = 300.)
      ()
  =
  let start = mono_seconds clock in
  let last_heard_seq = ref t.heard_seq in
  let last_heard = ref start in
  let tracked_write_seq = ref t.write_seq in
  let writing_since = ref (if t.writing then Some start else None) in
  let watch_interval = Float.min interval 5. in
  let prev_check = ref start in
  (* Bounded ping grace after a scheduler/host stall: granted at most once
     per silence streak and cleared only when [t.heard_seq] advances. *)
  let grace_until = ref None in
  let grace_granted = ref false in
  let poll_state now =
    if t.heard_seq <> !last_heard_seq
    then (
      last_heard_seq := t.heard_seq;
      last_heard := now;
      grace_until := None;
      grace_granted := false);
    if t.writing
    then (
      if Option.is_none !writing_since || t.write_seq <> !tracked_write_seq
      then (
        tracked_write_seq := t.write_seq;
        writing_since := Some now))
    else writing_since := None
  in
  let send_ping () =
    if (not t.closed) && not t.writing
    then write t { fin = true; opcode = Ping; payload = "" }
  in
  let gone ~sw =
    let now = mono_seconds clock in
    let elapsed = now -. !prev_check in
    prev_check := now;
    poll_state now;
    let write_stuck =
      Option.exists !writing_since ~f:(fun since ->
        Float.(now - since > write_timeout))
    in
    let silent = Float.(now - !last_heard > timeout) in
    let in_grace =
      Option.exists !grace_until ~f:(fun until -> Float.(now <= until))
    in
    if write_stuck
    then true
    else if not silent
    then false
    else if in_grace
    then false
    else if
      (not t.writing)
      && (not !grace_granted)
      && Heartbeat.recheck
           ~interval:watch_interval
           ~elapsed
           ~checking:false
           ~log:(fun _ -> ())
    then (
      grace_granted := true;
      grace_until := Some (now +. interval);
      Fiber.fork_daemon ~sw (fun () ->
        send_ping ();
        `Stop_daemon);
      false)
    else true
  in
  Switch.run
  @@ fun sw ->
  Fiber.fork_daemon ~sw (fun () ->
    while true do
      Eio.Time.Mono.sleep clock interval;
      send_ping ()
    done;
    `Stop_daemon);
  let rec watch () =
    Eio.Time.Mono.sleep clock watch_interval;
    if t.closed
    then Fiber.await_cancel ()
    else if gone ~sw
    then (
      t.closed <- true;
      (* Also ends a write stuck on a peer that is not reading. *)
      shutdown ())
    else watch ()
  in
  watch ()
;;
