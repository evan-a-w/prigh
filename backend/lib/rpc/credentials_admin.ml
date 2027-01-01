module U = Unix
open! Core
open! Import
open Or_error.Let_syntax

module Plan = struct
  type t =
    { source : string
    ; target : string
    ; actor : string
    ; transfer_admin : bool
    ; confirmation : string
    }
  [@@deriving sexp, equal]

  let phrase t = sprintf "MERGE %s INTO %s" t.source t.target
end

module Pending = struct
  type t =
    | Queued of Plan.t
    | Applying of Plan.t
  [@@deriving sexp]
end

type t =
  { home : string
  ; access : User_access.t
  ; pull : (User_access.Signed_in.t -> Json.t Or_error.t) option
  ; mutex : Eio.Mutex.t
  ; previews : (string * Plan.t) String.Table.t
  }

let methods =
  [ "credentials_list"
  ; "credentials_set"
  ; "credentials_disable_password"
  ; "credentials_pull"
  ; "credentials_preview"
  ; "credentials_merge"
  ]
;;

let root home = home ^/ ".prigh" ^/ "credentials-admin"
let path home = root home ^/ "pending"

let acquire ~sw ~home command =
  let%bind acquired =
    Or_error.try_with (fun () ->
      let dir = root home in
      Core_unix.mkdir_p (Filename.dirname dir) ~perm:0o700;
      Backup_files.private_dir dir;
      let fd = Core_unix.openfile dir ~mode:[ O_RDONLY; O_CLOEXEC ] in
      Eio.Switch.on_release sw (fun () -> Core_unix.close fd);
      Core_unix.flock fd command)
  in
  if acquired
  then Ok ()
  else Or_error.error_string "Stop the other server using this home and retry."
;;

let lock ~sw ~home =
  let%bind () = acquire ~sw ~home Core_unix.Flock_command.lock_exclusive in
  Account_merge.recover ~home
;;

let lock_single ~sw ~home =
  let%bind () = acquire ~sw ~home Core_unix.Flock_command.lock_shared in
  let%bind incomplete =
    Or_error.try_with (fun () ->
      match U.lstat (home ^/ ".prigh/account-merges/pending") with
      | exception U.Unix_error (ENOENT, _, _) -> false
      | _ -> true)
  in
  if incomplete
  then
    Or_error.error_string
      "Restart with the account configuration to recover the interrupted merge."
  else Ok ()
;;

let pending home =
  Or_error.try_with (fun () ->
    match U.lstat (path home) with
    | exception U.Unix_error (ENOENT, _, _) -> None
    | { st_kind = S_REG; st_nlink = 1; _ } ->
      Option.t_of_sexp Pending.t_of_sexp (Sexp.load_sexp (path home))
    | _ -> failwith "Invalid account merge queue. Check the server home.")
;;

let save home state =
  Or_error.try_with (fun () ->
    Backup_files.save
      (path home)
      (Sexp.to_string (Option.sexp_of_t Pending.sexp_of_t state)))
;;

let check_single ~home =
  let%bind state = pending home in
  match state with
  | None -> User_access.check_single ~home
  | Some _ ->
    Or_error.error_string
      "Restart with the account configuration to finish the pending merge."
;;

let get json name =
  match json with
  | `Object fields -> List.Assoc.find fields ~equal:String.equal name
  | _ -> None
;;

let field params name =
  match get params name with
  | Some (`String s) when not (String.is_empty s) -> Ok s
  | _ -> Or_error.errorf "Provide a non-empty %s." name
;;

let admin accounts user =
  match
    List.find accounts ~f:(fun a ->
      Poly.equal (get a "user") (Some (`String user)))
  with
  | Some a ->
    (match get a "superuser" with
     | Some `True -> Ok true
     | Some `False -> Ok false
     | _ -> Or_error.error_string "Cannot determine the account's privileges.")
  | None ->
    Or_error.error_string
      "Refresh the account list and select an existing account."
;;

let preview t ~source ~target ~actor =
  if String.equal source target
  then Or_error.error_string "Choose two different accounts."
  else (
    let%bind accounts = User_access.accounts t.access in
    let%bind authorised = admin accounts actor in
    let%bind transfer_admin = admin accounts source in
    let%bind () =
      User_access.validate_retirement t.access ~source ~target ~transfer_admin
    in
    if transfer_admin && not (String.equal actor source)
    then
      Or_error.error_string
        "Only the source administrator can merge their own account."
    else if not authorised
    then Or_error.error_string User_access.unauthorised
    else (
      let%map summary = Account_merge.preview ~home:t.home ~source ~target in
      ( { Plan.source
        ; target
        ; actor
        ; transfer_admin
        ; confirmation = summary.confirmation
        }
      , summary )))
;;

(* After [Applying] is durable, replay both idempotent steps even if one
   already changed the inventory. Never start a server halfway through. *)
let apply t (p : Plan.t) =
  let { Plan.source; target; transfer_admin; confirmation; _ } = p in
  let%bind () =
    User_access.validate_retirement t.access ~source ~target ~transfer_admin
  in
  let%bind _ = Account_merge.apply ~home:t.home ~source ~target ~confirmation in
  let%bind () = User_access.retire t.access ~source ~target ~transfer_admin in
  save t.home None
;;

let start ~home ~access ~pull =
  let t =
    { home
    ; access
    ; pull
    ; mutex = Eio.Mutex.create ()
    ; previews = String.Table.create ()
    }
  in
  let%bind state = pending home in
  let%map () =
    match state with
    | None -> Ok ()
    | Some (Applying plan) -> apply t plan
    | Some (Queued ({ source; target; actor; _ } as plan)) ->
      (match preview t ~source ~target ~actor with
       | Ok (current, _) when Plan.equal current plan ->
         let%bind () = save home (Some (Applying plan)) in
         apply t plan
       | _ ->
         eprintf
           "Account merge cancelled. Preview the accounts again and retry.\n%!";
         save home None)
  in
  t
;;

let bool b = if b then `True else `False
let number n = `Number (Int.to_string n)

let run t (s : User_access.Signed_in.t) ~meth ~params =
  let actor = s.user in
  let%bind state = pending t.home in
  match meth with
  | "credentials_list" ->
    let%map accounts = User_access.accounts t.access in
    let pending =
      match state with
      | Some (Queued plan | Applying plan) -> `String (Plan.phrase plan)
      | None -> `Null
    in
    `Object
      [ "accounts", `Array accounts
      ; "pull_enabled", bool (Option.is_some t.pull)
      ; "pending", pending
      ]
  | _ when Option.is_some state ->
    Or_error.error_string
      "Restart the server to finish the queued account merge first."
  | "credentials_set" -> User_access.Signed_in.manage s params
  | "credentials_disable_password" ->
    let%bind user = field params "user" in
    User_access.Signed_in.manage
      s
      (`Object [ "user", `String user; "disable", `True ])
  | "credentials_pull" ->
    (match t.pull with
     | Some pull -> pull s
     | None ->
       Or_error.error_string "Configure Authentik import on the server first.")
  | "credentials_preview" ->
    let%bind source = field params "source" in
    let%bind target = field params "target" in
    let%map plan, summary = preview t ~source ~target ~actor in
    let token = Pkce.random_hex 32 in
    Hashtbl.set t.previews ~key:actor ~data:(token, plan);
    `Object
      [ "sessions", number summary.sessions
      ; "settings", number summary.settings
      ; ( "exclusions"
        , `Array (List.map Account_merge.exclusions ~f:(fun x -> `String x)) )
      ; "token", `String token
      ; "confirmation", `String (Plan.phrase plan)
      ; "transfer_admin", bool plan.transfer_admin
      ]
  | "credentials_merge" ->
    let%bind source = field params "source" in
    let%bind target = field params "target" in
    let%bind confirmation = field params "confirmation" in
    let%bind token = field params "token" in
    (match Hashtbl.find t.previews actor with
     | Some (expected, plan)
       when String.equal token expected
            && String.equal plan.source source
            && String.equal plan.target target
            && String.equal (Plan.phrase plan) confirmation
            && Poly.equal
                 (get params "transfer_admin")
                 (Some (bool plan.transfer_admin)) ->
       let%bind current, _ = preview t ~source ~target ~actor in
       if not (Plan.equal plan current)
       then Or_error.error_string "Accounts changed. Preview the merge again."
       else (
         let%map () = save t.home (Some (Queued plan)) in
         Hashtbl.clear t.previews;
         `Object [])
     | _ ->
       Or_error.error_string
         "Preview again and confirm the exact merge and privileges.")
  | _ -> Or_error.error_string "Unknown credentials method."
;;

let dispatch
      t
      ~namespace
      ~(signed_in : User_access.Signed_in.t option)
      ~meth
      ~params
  =
  match t, signed_in, namespace with
  | Some t, Some s, Some user
    when s.superuser
         && (not s.via_host_token)
         && phys_equal s.access t.access
         && String.equal s.user user ->
    Eio.Mutex.use_ro t.mutex (fun () ->
      if User_access.Signed_in.valid s
      then Some (run t s ~meth ~params)
      else None)
  | _ -> None
;;
