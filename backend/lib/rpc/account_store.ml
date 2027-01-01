module U = Unix
open! Core
open! Import

module Account = struct
  type t =
    { user : string
    ; legacy : bool
    ; email : string option
    ; password : string option
    ; oidc : (string * string) option
    ; admin : bool
    ; retired_into : string option
    }
  [@@deriving jsonaf]

  let make user =
    { user
    ; legacy = false
    ; email = None
    ; password = None
    ; oidc = None
    ; admin = false
    ; retired_into = None
    }
  ;;
end

type t =
  { home : string option
  ; mutable rows : Account.t list
  ; mutable index : Account.t String.Map.t
  ; mutable snapshot : string option
  }

let all t = t.rows
let find t user = Map.find t.index user
let path home = home ^/ ".prigh/accounts.json"

let valid user =
  (not (String.is_empty user))
  && String.for_all user ~f:(fun c ->
    Char.is_alphanum c || Char.equal c '_' || Char.equal c '-')
;;

let available t user =
  valid user
  && String.length user <= 64
  && (not (String.equal user "default"))
  && Option.is_none (find t user)
  && Option.for_all t.home ~f:(fun home ->
    match U.lstat (home ^/ ".prigh/namespaces" ^/ user) with
    | exception U.Unix_error (ENOENT, _, _) -> true
    | _ | (exception _) -> false)
;;

let read path =
  match U.lstat path with
  | exception U.Unix_error (ENOENT, _, _) -> None
  | stat ->
    if
      not
        (Poly.equal stat.st_kind U.S_REG
         && stat.st_uid = U.geteuid ()
         && stat.st_perm land 0o077 = 0)
    then failwith "unsafe accounts file";
    Some (In_channel.read_all path)
;;

let storage_error () =
  Or_error.error_string
    "Cannot update accounts. Check ~/.prigh/accounts.json and its permissions, \
     then restart."
;;

let index rows =
  let passwords = String.Hash_set.create () in
  let subjects = String.Hash_set.create () in
  let unique set key =
    if Hash_set.mem set key then failwith "duplicate identity";
    Hash_set.add set key
  in
  List.iter
    (rows : Account.t list)
    ~f:(fun a ->
      if
        (not (valid a.user)) || ((not a.legacy) && String.equal a.user "default")
      then failwith "invalid account";
      Option.iter a.oidc ~f:(fun (issuer, sub) ->
        if String.is_empty issuer || String.is_empty sub
        then failwith "invalid subject";
        unique
          subjects
          ([%jsonaf_of: string * string] (issuer, sub) |> Json.to_string));
      Option.iter a.password ~f:(fun hash ->
        if not (String.is_prefix hash ~prefix:"$argon2id$")
        then failwith "invalid verifier";
        unique passwords (Option.value_exn a.email |> String.lowercase)));
  String.Map.of_alist_exn (List.map rows ~f:(fun a -> a.user, a))
;;

let update t rows =
  try
    let index = index rows in
    Option.iter t.home ~f:(fun home ->
      let file = path home in
      Core_unix.mkdir_p ~perm:0o700 (Filename.dirname file);
      let fd =
        U.openfile (file ^ ".lock") [ O_CREAT; O_RDWR; O_CLOEXEC ] 0o600
      in
      Exn.protect
        ~finally:(fun () -> U.close fd)
        ~f:(fun () ->
          U.lockf fd F_TLOCK 0;
          if not (Option.equal String.equal (read file) t.snapshot)
          then failwith "accounts changed";
          let data = Json.to_string ([%jsonaf_of: Account.t list] rows) in
          Backup_files.save file data;
          t.snapshot <- Some data));
    t.index <- index;
    t.rows <- rows;
    Ok ()
  with
  | _ -> storage_error ()
;;

let create ~home ~legacy =
  try
    let snapshot = Option.bind home ~f:(fun home -> read (path home)) in
    let rows =
      Option.value_map snapshot ~default:[] ~f:(fun contents ->
        [%of_jsonaf: Account.t list] (Json.parse contents |> Or_error.ok_exn))
    in
    let names = String.Set.of_list legacy in
    let t = { home; rows; index = index rows; snapshot } in
    let additions =
      List.filter_map legacy ~f:(fun user ->
        Option.some_if
          (Option.is_none (find t user))
          { (Account.make user) with legacy = true })
    in
    if List.exists rows ~f:(fun a -> (not a.legacy) && Set.mem names a.user)
    then
      Or_error.error_string
        "Invalid accounts or -tokens conflicts with a managed account. Check \
         accounts.json."
    else if List.is_empty additions
    then Ok t
    else Or_error.map (update t (rows @ additions)) ~f:(fun () -> t)
  with
  | _ -> storage_error ()
;;

external password_op : string -> string -> string = "prigh_password"

(* Bound concurrent Argon2 memory use. Never hold a store lock across a yield. *)
let password_mutex = Eio.Mutex.create ()

let run password verifier =
  Eio.Mutex.use_ro password_mutex (fun () ->
    Eio_unix.run_in_systhread (fun () ->
      try Some (password_op password verifier) with
      | Failure _ -> None))
;;

let hash password =
  if String.length password < 12 || String.length password > 1024
  then Or_error.error_string "Choose a password of 12 to 1024 bytes."
  else
    Or_error.of_option
      (run password "")
      ~error:(Error.of_string "Could not hash password. Try again.")
;;

let verify ~password verifier =
  String.length password <= 1024
  &&
  match run password (Option.value verifier ~default:"") with
  | Some result -> Option.is_some verifier && not (String.is_empty result)
  | None -> false
;;
