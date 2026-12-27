open! Core

let generate () =
  let raw = Bytes.of_string (Pkce.random_bytes 16) in
  let b6 = Char.to_int (Bytes.get raw 6) in
  Bytes.set raw 6 (Char.of_int_exn (b6 land 0x0f lor 0x40));
  let b8 = Char.to_int (Bytes.get raw 8) in
  Bytes.set raw 8 (Char.of_int_exn (b8 land 0x3f lor 0x80));
  let hex = Ohex.encode (Bytes.to_string raw) in
  sprintf
    "urn:uuid:%s-%s-%s-%s-%s"
    (String.sub hex ~pos:0 ~len:8)
    (String.sub hex ~pos:8 ~len:4)
    (String.sub hex ~pos:12 ~len:4)
    (String.sub hex ~pos:16 ~len:4)
    (String.sub hex ~pos:20 ~len:12)
;;

let valid s =
  let is_hex c =
    Char.(
      (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F'))
  in
  String.is_prefix s ~prefix:"urn:uuid:"
  && String.length s = 45
  && String.for_alli (String.drop_prefix s 9) ~f:(fun i c ->
    match i with
    | 8 | 13 | 18 | 23 -> Char.equal c '-'
    | _ -> is_hex c)
;;

let read_valid path =
  match Sys_unix.file_exists_exn path with
  | false -> None
  | true ->
    let s = String.strip (In_channel.read_all path) in
    Option.some_if (valid s) s
;;

let load_or_create ~path () =
  Or_error.try_with (fun () ->
    match read_valid path with
    | Some id -> id
    | None ->
      let id = generate () in
      let dir = Filename.dirname path in
      Core_unix.mkdir_p ~perm:0o700 dir;
      let tmp =
        Filename_unix.temp_file ~perm:0o600 ~in_dir:dir "uuid-" ".tmp"
      in
      let cleanup () =
        try Core_unix.unlink tmp with
        | Core_unix.Unix_error _ -> ()
      in
      (try
         Out_channel.write_all tmp ~data:(id ^ "\n");
         match Core_unix.link ~target:tmp ~link_name:path () with
         | () ->
           cleanup ();
           id
         | exception Core_unix.Unix_error (Core_unix.EEXIST, _, _) ->
           (match read_valid path with
            | Some winner ->
              cleanup ();
              winner
            | None ->
              Core_unix.rename ~src:tmp ~dst:path;
              id)
         | exception Core_unix.Unix_error _ ->
           Core_unix.rename ~src:tmp ~dst:path;
           id
       with
       | exn ->
         cleanup ();
         raise exn))
;;
