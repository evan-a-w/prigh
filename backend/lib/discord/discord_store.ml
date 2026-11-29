open! Core
open! Import

type t =
  { path : string
  ; mutex : Eio.Mutex.t
  ; table : string String.Table.t
  }

let default_path ~home =
  Filename.concat (Filename.concat home ".prigh") "discord-sessions.json"
;;

let ensure_parent_dir path =
  let dir = Filename.dirname path in
  let rec mkdir_p d =
    if not (String.is_empty d || String.equal d "/" || String.equal d ".")
    then (
      match Core_unix.access d [ `Exists ] with
      | Ok () -> ()
      | Error _ ->
        mkdir_p (Filename.dirname d);
        (try Core_unix.mkdir d ~perm:0o700 with
         | Core_unix.Unix_error (EEXIST, _, _) -> ()))
  in
  mkdir_p dir
;;

let save_locked t =
  ensure_parent_dir t.path;
  let pairs =
    Hashtbl.to_alist t.table
    |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
    |> List.map ~f:(fun (k, v) -> k, `String v)
  in
  let content = Json.to_string_hum (`Object pairs) ^ "\n" in
  let tmp =
    sprintf
      "%s.tmp.%d.%d"
      t.path
      (Pid.to_int (Core_unix.getpid ()))
      (Random.int 1_000_000)
  in
  Out_channel.write_all tmp ~data:content;
  Core_unix.rename ~src:tmp ~dst:t.path
;;

let load ~path =
  let table = String.Table.create () in
  (match Core_unix.access path [ `Exists ] with
   | Error _ -> ()
   | Ok () ->
     (try
        let data = In_channel.read_all path in
        match Json.parse data with
        | Ok (`Object pairs) ->
          List.iter pairs ~f:(function
            | k, `String v -> Hashtbl.set table ~key:k ~data:v
            | _ -> ())
        | _ -> ()
      with
      | _ -> ()));
  { path; mutex = Eio.Mutex.create (); table }
;;

let find t channel_id =
  Eio.Mutex.use_ro t.mutex (fun () -> Hashtbl.find t.table channel_id)
;;

let set t ~channel_id ~session_id =
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
    Hashtbl.set t.table ~key:channel_id ~data:session_id;
    save_locked t)
;;

let remove t channel_id =
  Eio.Mutex.use_rw ~protect:true t.mutex (fun () ->
    Hashtbl.remove t.table channel_id;
    save_locked t)
;;

let to_alist t =
  Eio.Mutex.use_ro t.mutex (fun () ->
    Hashtbl.to_alist t.table
    |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b))
;;
