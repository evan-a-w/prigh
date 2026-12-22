open! Core
open! Import

type t =
  { path : string
  ; mutex : Eio.Mutex.t
  }

let default_path () =
  let config_home =
    match Sys.getenv "XDG_CONFIG_HOME" with
    | Some dir when not (String.is_empty dir) -> dir
    | _ ->
      Filename.concat (Option.value (Sys.getenv "HOME") ~default:".") ".config"
  in
  Filename.concat config_home "prigh/auth.json"
;;

(* A symlink (e.g. to pi's ~/.pi/agent/auth.json) is followed so that the
   lock sits next to the real file and [save]'s rename replaces the file
   rather than the link. *)
let create ~path =
  let path =
    match Filename_unix.realpath path with
    | real -> real
    | exception Core_unix.Unix_error (ENOENT, _, _) -> path
  in
  { path; mutex = Eio.Mutex.create () }
;;

let path t = t.path

let load t : (string * Json.t) list Or_error.t =
  match Sys_unix.file_exists_exn t.path with
  | false -> Ok []
  | true ->
    let contents = In_channel.read_all t.path in
    if String.is_empty (String.strip contents)
    then Ok []
    else (
      match Json.parse contents with
      | Ok (`Object fields) -> Ok fields
      | Ok _ ->
        Or_error.errorf
          "%s must be a JSON object of credentials: fix it, or move it aside \
           and log in again"
          t.path
      | Error e ->
        Or_error.errorf
          "%s is not valid JSON (%s): fix it, or move it aside and log in again"
          t.path
          (Error.to_string_hum e))
;;

let bad_credential ~file provider e =
  Or_error.errorf
    "%s: the %s credential is unreadable (%s): log in to %s again"
    file
    (Provider_id.to_string provider)
    (Error.to_string_hum e)
    (Provider_id.to_string provider)
;;

let save t fields =
  let dir = Filename.dirname t.path in
  Core_unix.mkdir_p ~perm:0o700 dir;
  let contents = Json.to_string_hum (`Object fields) ^ "\n" in
  let tmp = Filename_unix.temp_file ~perm:0o600 ~in_dir:dir "auth-" ".tmp" in
  try
    Out_channel.write_all tmp ~data:contents;
    Core_unix.rename ~src:tmp ~dst:t.path
  with
  | exn ->
    (try Core_unix.unlink tmp with
     | Core_unix.Unix_error _ -> ());
    raise exn
;;

(* Fibers of one process are serialised with the mutex, processes with the
   lock directory. *)
let with_lock t ~f =
  (* The mutex guards no mutable memory. A failed refresh or rename must
     release it without poisoning subsequent attempts. *)
  Eio.Mutex.use_ro t.mutex
  @@ fun () ->
  Core_unix.mkdir_p ~perm:0o700 (Filename.dirname t.path);
  Lock_dir.with_lock ~file:t.path ~f ()
;;

let parse_entry ~file (provider, json) =
  match Provider_id.of_builtin_string provider with
  | None -> None
  | Some provider ->
    (match Credential.of_json json with
     | Ok c -> Some (Ok (provider, c))
     | Error e -> Some (bad_credential ~file provider e))
;;

let list t =
  Or_error.bind (load t) ~f:(fun fields ->
    List.filter_map fields ~f:(parse_entry ~file:t.path)
    |> Or_error.all
    |> Or_error.map ~f:(List.sort ~compare:[%compare: Provider_id.t * _]))
;;

(* Only the provider's own entry is parsed: other tools (pi) may keep
   entries prigh cannot read under other names. *)
let read t provider =
  Or_error.bind (load t) ~f:(fun fields ->
    match
      List.Assoc.find
        fields
        ~equal:String.equal
        (Provider_id.to_string provider)
    with
    | None -> Ok None
    | Some json ->
      (match Credential.of_json json with
       | Ok c -> Ok (Some c)
       | Error e -> bad_credential ~file:t.path provider e))
;;

let mem t name =
  Or_error.map (load t) ~f:(fun fields ->
    List.Assoc.mem fields ~equal:String.equal name)
;;

let modify_entry t key ~f =
  with_lock t ~f:(fun () ->
    let open Or_error.Let_syntax in
    let%bind fields = load t in
    let current = List.Assoc.find fields ~equal:String.equal key in
    let%map next = f current in
    if not (Option.equal Json.exactly_equal current next)
    then (
      let fields = List.Assoc.remove fields ~equal:String.equal key in
      let fields =
        match next with
        | None -> fields
        | Some json -> fields @ [ key, json ]
      in
      save t fields);
    next)
;;

let read_entry t key =
  Or_error.map (load t) ~f:(fun fields ->
    List.Assoc.find fields ~equal:String.equal key)
;;

let entries t ~prefix =
  Or_error.map (load t) ~f:(fun fields ->
    List.filter fields ~f:(fun (key, _) -> String.is_prefix key ~prefix))
;;

let modify t provider ~f =
  let current = ref None in
  let%map.Or_error _ =
    modify_entry t (Provider_id.to_string provider) ~f:(fun json ->
      let open Or_error.Let_syntax in
      let%bind credential =
        match json with
        | None -> Ok None
        | Some json -> Or_error.map (Credential.of_json json) ~f:Option.some
      in
      let%map next = f credential in
      current := next;
      if [%equal: Credential.t option] credential next
      then json
      else Option.map next ~f:Credential.to_json)
  in
  !current
;;

let set t provider credential =
  Or_error.ignore_m (modify t provider ~f:(fun _ -> Ok (Some credential)))
;;

let remove t provider =
  Or_error.ignore_m (modify t provider ~f:(fun _ -> Ok None))
;;

let modify_all t ~f =
  with_lock t ~f:(fun () ->
    let open Or_error.Let_syntax in
    let%bind fields = load t in
    let%map next = f fields in
    if
      not
        (List.equal
           (fun (k1, v1) (k2, v2) ->
              String.equal k1 k2 && Json.exactly_equal v1 v2)
           fields
           next)
    then save t next)
;;
