open! Core
open! Import

module File = struct
  type t =
    { path : string
    ; key : string
    ; bytes : int
    }
  [@@deriving jsonaf]
end

module Version = struct
  type t =
    { number : int
    ; created : int
    ; entry : string
    ; files : File.t list
    ; deps : string list
    }
  [@@deriving jsonaf]
end

module Item = struct
  type t =
    { id : string
    ; title : string
    ; owner : string
    ; readers : string list
    ; everyone : bool
    ; versions : Version.t list
    }
  [@@deriving jsonaf]
end

type t =
  { root : string
  ; origin : string
  ; quota : int
  ; lock : Eio.Mutex.t
  }

let limit = 16 * 1024 * 1024

let create ~home ~origin ~quota =
  let root = home ^/ ".prigh/artifacts" in
  Backup_files.private_dir root;
  { root; origin; quota; lock = Eio.Mutex.create () }
;;

exception Invalid of string

let reject msg = raise (Invalid msg)
let check cond msg = if not cond then reject msg

let unavailable () =
  reject "Artifact unavailable. Check the link or ask the owner for access."
;;

let run t f =
  Eio.Mutex.use_ro t.lock (fun () ->
    Eio_unix.run_in_systhread (fun () ->
      try Ok (f ()) with
      | Invalid msg -> Or_error.error_string msg
      | _ ->
        Or_error.error_string
          "Artifact storage unavailable. Check disk space and permissions."))
;;

let valid_id s = String.length s = 32 && String.for_all s ~f:Char.is_hex_digit

let dir t id =
  if not (valid_id id) then unavailable ();
  t.root ^/ id
;;

let manifest t id = dir t id ^/ "manifest.json"

let load t id =
  let path = manifest t id in
  if not (Sys_unix.file_exists_exn path) then unavailable ();
  [%of_jsonaf: Item.t] (Json.parse (In_channel.read_all path) |> Or_error.ok_exn)
;;

let all t =
  Sys_unix.ls_dir t.root
  |> List.filter_map ~f:(fun id ->
    if valid_id id && Sys_unix.file_exists_exn (manifest t id)
    then Some (load t id)
    else None)
;;

let save t (item : Item.t) =
  Backup_files.save
    (manifest t item.id)
    (Json.to_string ([%jsonaf_of: Item.t] item))
;;

let owns ~user (a : Item.t) = String.equal a.owner user

let visible ~user (a : Item.t) =
  owns ~user a || a.everyone || List.mem a.readers user ~equal:String.equal
;;

let owner t ~user id =
  let a = load t id in
  if not (owns ~user a) then unavailable ();
  a
;;

let resolve t ~user id version =
  let a = load t id in
  if not (visible ~user a) then unavailable ();
  let v =
    List.find a.versions ~f:(fun v ->
      String.equal version "latest"
      || String.equal version ("v" ^ Int.to_string v.number))
  in
  match v with
  | Some v -> a, v
  | None -> unavailable ()
;;

let num i = `Number (Int.to_string i)

let describe t ~user (a : Item.t) (v : Version.t) =
  let url = t.origin ^ "/" ^ a.id in
  `Object
    ([ "id", `String a.id
     ; "title", `String a.title
     ; "owner", `String a.owner
     ; "url", `String (url ^ "/v" ^ Int.to_string v.number)
     ; "latest", `String (url ^ "/latest")
     ; "version", num v.number
     ; "count", num (List.hd_exn a.versions).number
     ; "created", num v.created
     ; "entry", `String v.entry
     ; "deps", [%jsonaf_of: string list] v.deps
     ; ( "files"
       , `Array
           (List.map v.files ~f:(fun f ->
              `Object [ "path", `String f.path; "bytes", num f.bytes ])) )
     ]
     @
     if owns ~user a
     then
       [ "readers", [%jsonaf_of: string list] a.readers
       ; "everyone", [%jsonaf_of: bool] a.everyone
       ]
     else [])
;;

let list t ~user =
  run t (fun () ->
    `Array
      (List.filter_map (all t) ~f:(fun a ->
         if visible ~user a
         then Some (describe t ~user a (List.hd_exn a.versions))
         else None)))
;;

let inspect t ~user ~id ~version =
  run t (fun () ->
    let a, v = resolve t ~user id version in
    v.number, describe t ~user a v)
;;

let dependency t ~user dep =
  match String.split dep ~on:'/' with
  | [ id; version ] -> resolve t ~user id version
  | _ -> reject "Use ID/v1 or ID/latest for dependencies."
;;

let read t ~user ~id ~version ~path =
  run t (fun () ->
    let a, v = resolve t ~user id version in
    let path = Option.value path ~default:v.entry in
    let a, v, path =
      match String.split path ~on:'/' with
      | "deps" :: id :: rest ->
        let dep =
          match List.find v.deps ~f:(String.is_prefix ~prefix:(id ^ "/")) with
          | None -> unavailable ()
          | Some dep -> dep
        in
        let da, dv = dependency t ~user dep in
        da, dv, String.concat ~sep:"/" rest
      | _ -> a, v, path
    in
    match List.find v.files ~f:(fun f -> String.equal f.path path) with
    | None -> unavailable ()
    | Some f -> path, In_channel.read_all (dir t a.id ^/ f.key))
;;

let safe s =
  (not (String.is_empty s))
  && not (String.exists s ~f:(fun c -> Char.to_int c < 32 || Char.equal c '\\'))
;;

let publish t ~user ~id ~title ~entry ~deps files =
  run t (fun () ->
    check
      (List.length files <= 128 && not (List.is_empty files))
      "Choose 1–128 files.";
    let paths = List.map files ~f:fst in
    List.iter paths ~f:(fun p ->
      check
        (String.length p <= 512
         && (not (String.is_prefix p ~prefix:"deps/"))
         && List.for_all (String.split p ~on:'/') ~f:(fun s ->
           safe s && not (String.is_prefix s ~prefix:".")))
        "Use relative file names without hidden or parent directories. deps/ \
         is reserved.");
    check
      (not (List.contains_dup paths ~compare:String.compare))
      "Choose distinct file names.";
    let entry =
      Option.value
        entry
        ~default:
          (if List.mem paths "index.html" ~equal:String.equal
           then "index.html"
           else List.hd_exn paths)
    in
    check
      (List.mem paths entry ~equal:String.equal)
      "Choose an entry file in this version.";
    check (List.length deps <= 32) "Choose up to 32 dependencies.";
    let deps =
      List.map deps ~f:(fun dep ->
        let a, v = dependency t ~user dep in
        a.id ^ "/v" ^ Int.to_string v.number)
    in
    check
      (not
         (List.contains_dup
            (List.map deps ~f:(fun d -> String.prefix d 32))
            ~compare:String.compare))
      "Choose one version per dependency.";
    let size =
      List.sum (module Int) files ~f:(fun (_, data) -> String.length data)
    in
    check (size <= limit) "Choose up to 16 MiB per version.";
    let used =
      List.sum
        (module Int)
        (all t)
        ~f:(fun a ->
          if not (owns ~user a)
          then 0
          else
            List.sum
              (module Int)
              a.versions
              ~f:(fun v -> List.sum (module Int) v.files ~f:(fun f -> f.bytes)))
    in
    check
      (used + size <= t.quota)
      "Artifact quota reached. Delete unused artifacts or contact the \
       administrator.";
    let a : Item.t =
      match id with
      | Some id -> owner t ~user id
      | None ->
        let title =
          String.strip (Option.value title ~default:(Filename.basename entry))
        in
        check
          (safe title && String.length title <= 160)
          "Enter a title of 1–160 bytes.";
        let id = Pkce.random_hex 16 in
        Core_unix.mkdir (dir t id) ~perm:0o700;
        { id
        ; title
        ; owner = user
        ; readers = []
        ; everyone = false
        ; versions = []
        }
    in
    let number = 1 + List.length a.versions in
    let files =
      List.map files ~f:(fun (path, data) ->
        let key = Pkce.random_hex 16 in
        Backup_files.save (dir t a.id ^/ key) data;
        { File.path; key; bytes = String.length data })
    in
    let v =
      { Version.number; created = Credential.now_ms (); entry; files; deps }
    in
    let a = { a with versions = v :: a.versions } in
    save t a;
    describe t ~user a v)
;;

let share t ~user ~id ~readers ~everyone =
  run t (fun () ->
    let a = owner t ~user id in
    let a = { a with readers; everyone } in
    save t a;
    describe t ~user a (List.hd_exn a.versions))
;;

let delete t ~user ~id =
  run t (fun () ->
    let a = owner t ~user id in
    let path = dir t a.id in
    Core_unix.unlink (manifest t id);
    List.iter (Sys_unix.ls_dir path) ~f:(fun name ->
      Core_unix.unlink (path ^/ name));
    Core_unix.rmdir path)
;;
