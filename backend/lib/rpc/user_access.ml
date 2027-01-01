open! Core
open! Import
module Account = Account_store.Account

module Bearer = struct
  type t =
    { user : string
    ; expires : float
    ; host : bool
    }
end

type t =
  { store : Account_store.t
  ; allow_signup : bool
  ; sessions : Bearer.t String.Table.t
  ; namespaces : Namespace.t list
  ; host_tokens : Namespace.t list
  ; superusers : String.Set.t
  }

let parse_names spec =
  String.split spec ~on:','
  |> List.map ~f:String.strip
  |> List.filter ~f:(Fn.non String.is_empty)
;;

let known namespaces name =
  List.exists namespaces ~f:(fun (n : Namespace.t) -> String.equal n.name name)
;;

let build home allow_signup namespaces ~host_tokens ~superusers =
  let unknown flag names =
    List.find names ~f:(Fn.non (known namespaces))
    |> Option.map ~f:(fun name -> Or_error.errorf "%s: no user %S" flag name)
  in
  let tokens =
    List.map namespaces ~f:(fun (n : Namespace.t) -> n.token)
    @ List.map host_tokens ~f:(fun (n : Namespace.t) -> n.token)
  in
  match
    ( unknown "-superusers" superusers
    , unknown
        "-host-tokens"
        (List.map host_tokens ~f:(fun (n : Namespace.t) -> n.name)) )
  with
  | Some e, _ | None, Some e -> e
  | None, None ->
    if List.contains_dup tokens ~compare:String.compare
    then Or_error.error_string "-host-tokens: a host token is not unique"
    else
      Or_error.map
        (Account_store.create
           ~home
           ~legacy:(List.map namespaces ~f:(fun n -> n.name)))
        ~f:(fun store ->
          { store
          ; allow_signup
          ; sessions = String.Table.create ()
          ; namespaces
          ; host_tokens
          ; superusers = String.Set.of_list superusers
          })
;;

let create namespaces ~host_tokens ~superusers =
  build None false namespaces ~host_tokens ~superusers
;;

let create_persistent ~home ~allow_signup namespaces ~host_tokens ~superusers =
  let open Or_error.Let_syntax in
  let%bind access =
    build (Some home) allow_signup namespaces ~host_tokens ~superusers
  in
  if not (List.is_empty (Account_store.all access.store))
  then Ok access
  else (
    (* Missing account metadata on a populated volume is not a new deployment. *)
    let dir = home ^/ ".prigh/namespaces" in
    match Sys_unix.file_exists dir with
    | `No -> Ok access
    | `Yes | `Unknown ->
      (match Sys_unix.ls_dir dir with
       | [] -> Ok access
       | _ | (exception _) ->
         Or_error.error_string
           "Found existing namespaces without accounts. Restore accounts.json \
            or start with the original -tokens."))
;;

let check_single ~home =
  let open Or_error.Let_syntax in
  let%bind store = Account_store.create ~home:(Some home) ~legacy:[] in
  match Account_store.find store "default" with
  | Some a when Option.is_some a.retired_into || not a.legacy ->
    Or_error.error_string
      "The default account is unavailable. Start in multi-user mode."
  | _ -> Ok ()
;;

let rows t = Account_store.all t.store
let first_account t = List.is_empty (rows t)
let allow_signup t = t.allow_signup || first_account t
let active (a : Account.t) = Option.is_none a.retired_into
let has_token t user = known t.namespaces user

let visible t (a : Account.t) =
  active a && ((not a.legacy) || has_token t a.user || Option.is_some a.password)
;;

let admin t (a : Account.t) =
  active a && (a.admin || Set.mem t.superusers a.user)
;;

let current t user =
  Option.filter (Account_store.find t.store user) ~f:(visible t)
;;

let namespaces t =
  List.filter_map (rows t) ~f:(fun a ->
    if visible t a
    then
      Some
        (match
           List.find t.namespaces ~f:(fun n -> String.equal n.name a.user)
         with
         | Some n -> n
         | None -> { Namespace.name = a.user; token = Pkce.random_hex 32 })
    else None)
;;

let accounts t =
  let bool x = if x then `True else `False in
  Ok
    (List.filter_map (rows t) ~f:(fun a ->
       Option.some_if
         (active a)
         (`Object
             [ "user", `String a.user
             ; ( "email"
               , Option.value_map a.email ~default:`Null ~f:(fun x -> `String x)
               )
             ; "password", bool (Option.is_some a.password)
             ; "oidc", bool (Option.is_some a.oidc)
             ; "token", bool (has_token t a.user)
             ; "host_token", bool (known t.host_tokens a.user)
             ; "superuser", bool (admin t a)
             ])))
;;

let revoke t user =
  Hashtbl.filter_inplace t.sessions ~f:(fun s ->
    not (String.equal s.Bearer.user user))
;;

let validate_retirement t ~source ~target ~transfer_admin =
  match Account_store.find t.store source, current t target with
  | Some a, _ when Option.equal String.equal a.retired_into (Some target) ->
    Ok ()
  | Some a, Some b when visible t a && not (String.equal source target) ->
    if not (Bool.equal (admin t a) transfer_admin)
    then Or_error.error_string "Admin status changed. Preview the merge again."
    else if
      not
        (has_token t target
         || Option.is_some b.password
         || Option.is_some b.oidc)
    then Or_error.error_string "Enable a login on the target before merging."
    else Ok ()
  | _ -> Or_error.error_string "Choose two different active accounts."
;;

let retire t ~source ~target ~transfer_admin =
  let open Or_error.Let_syntax in
  let%bind () = validate_retirement t ~source ~target ~transfer_admin in
  match Account_store.find t.store source with
  | Some a when active a ->
    let%map () =
      Account_store.update
        t.store
        (List.map (rows t) ~f:(fun row ->
           if String.equal row.user source
           then
             { row with
               retired_into = Some target
             ; password = None
             ; email = None
             ; admin = false
             }
           else if transfer_admin && String.equal row.user target
           then { row with admin = true }
           else row))
    in
    revoke t source;
    revoke t target
  | _ -> Ok ()
;;

let unauthorised = "unauthorised: bad user name or password"
let no_users = "user switching needs users (prigh serve -tokens)"
let denied () = Or_error.error_string unauthorised

let now () =
  Time_float.now () |> Time_float.to_span_since_epoch |> Time_float.Span.to_sec
;;

let digest = Pkce.challenge_of_verifier

let issue ?(host = false) t user =
  let time = now () in
  Hashtbl.filter_inplace t.sessions ~f:(fun s -> Float.(s.expires > time));
  let token = Pkce.random_hex 32 in
  Hashtbl.set
    t.sessions
    ~key:(digest token)
    ~data:{ Bearer.user; expires = time +. 86400.; host };
  Ok (user, token)
;;

let normalise email = String.lowercase (String.strip email)

let by_email t email =
  List.find (rows t) ~f:(fun a ->
    active a
    && Option.is_some a.password
    && Option.equal String.equal a.email (Some email))
;;

let login_password t ~email ~password =
  let email = normalise email in
  let row = by_email t email in
  let verifier = Option.bind row ~f:(fun a -> a.password) in
  if Account_store.verify ~password verifier
  then (
    match row, by_email t email with
    | Some a, Some b when phys_equal a b -> issue t a.user
    | _ -> denied ())
  else denied ()
;;

let signup_error () =
  Or_error.error_string "Signup is disabled. Contact an administrator."
;;

let store_password t ~user ~email ~password ~create ~authorised =
  let open Or_error.Let_syntax in
  let email = normalise email in
  let valid_email =
    String.length email <= 254
    && String.for_all email ~f:(fun c ->
      Char.to_int c > 32 && Char.to_int c < 127)
    &&
    match String.split email ~on:'@' with
    | [ local; domain ] -> not (String.is_empty local || String.is_empty domain)
    | _ -> false
  in
  if not valid_email
  then Or_error.error_string "Enter a valid email address."
  else (
    let%bind hash = Account_store.hash password in
    let%bind () = authorised () in
    let%bind row =
      match
        create, Option.filter (Account_store.find t.store user) ~f:active
      with
      | true, None when Account_store.available t.store user ->
        Ok { (Account.make user) with admin = first_account t }
      | false, Some a -> Ok a
      | _ ->
        Or_error.error_string
          "Choose an available user name or select an existing account."
    in
    if
      Option.exists (by_email t email) ~f:(fun a ->
        not (String.equal user a.user))
    then Or_error.error_string "Choose a different email address."
    else (
      let updated = { row with email = Some email; password = Some hash } in
      let%map () =
        Account_store.update
          t.store
          (if create
           then rows t @ [ updated ]
           else
             List.map (rows t) ~f:(fun a ->
               if String.equal a.user user then updated else a))
      in
      revoke t user))
;;

let register_password t ~user ~email ~password =
  if not (allow_signup t)
  then signup_error ()
  else
    Or_error.bind
      (store_password
         t
         ~user
         ~email
         ~password
         ~create:true
         ~authorised:(fun () ->
           (* Password hashing yields. Another login may have completed setup. *)
           if allow_signup t then Ok () else signup_error ()))
      ~f:(fun () -> issue t user)
;;

let oidc_key (a : Account.t) = a.oidc

let matches issuer sub a =
  Option.equal [%equal: string * string] (oidc_key a) (Some (issuer, sub))
;;

let oidc_account t issuer sub email =
  let user = "oidc_" ^ Pkce.random_hex 12 in
  if Account_store.available t.store user
  then Ok { (Account.make user) with oidc = Some (issuer, sub); email }
  else Or_error.error_string "Cannot allocate a user name. Try again."
;;

let login_oidc t ~issuer ~sub ~email =
  let open Or_error.Let_syntax in
  if String.is_empty issuer || String.is_empty sub
  then denied ()
  else (
    match List.find (rows t) ~f:(matches issuer sub) with
    | Some a when active a -> issue t a.user
    | Some _ -> denied ()
    | None when not (allow_signup t) -> signup_error ()
    | None ->
      let%bind row = oidc_account t issuer sub email in
      let row = { row with admin = first_account t } in
      let%bind () = Account_store.update t.store (rows t @ [ row ]) in
      issue t row.user)
;;

module Signed_in = struct
  type access = t

  type t =
    { access : access
    ; user : string
    ; superuser : bool
    ; valid_login : unit -> bool
    ; via_host_token : bool
    }

  let valid t = t.valid_login ()

  let pair_host t =
    if valid t && not t.via_host_token
    then issue ~host:true t.access t.user
    else denied ()
  ;;

  let require_admin t =
    if valid t && t.superuser && not t.via_host_token
    then Ok ()
    else Or_error.error_string "Sign in as a superuser to manage credentials."
  ;;

  let import_oidc t ~issuer identities =
    let open Or_error.Let_syntax in
    let%bind () = require_admin t in
    let access = t.access in
    let seen = String.Hash_set.create () in
    List.iter (rows access) ~f:(fun a ->
      match a.oidc with
      | Some (id, sub) when String.equal id issuer -> Hash_set.add seen sub
      | _ -> ());
    let%bind additions =
      Or_error.all
        (List.filter_map identities ~f:(fun (sub, email) ->
           if
             String.is_empty issuer
             || String.is_empty sub
             || Hash_set.mem seen sub
           then None
           else (
             Hash_set.add seen sub;
             Some (oidc_account access issuer sub email))))
    in
    let%map () =
      if List.is_empty additions
      then Ok ()
      else Account_store.update access.store (rows access @ additions)
    in
    let count = List.length additions in
    count, List.length identities - count
  ;;

  let manage t params =
    let open Or_error.Let_syntax in
    let%bind () = require_admin t in
    let access = t.access in
    let string name =
      match Option.bind (Json.member name params) ~f:Json.string with
      | Some s -> Ok s
      | None -> Or_error.errorf "Provide %s." name
    in
    let%bind user = string "user" in
    let authorised () =
      let%bind () = require_admin t in
      if
        (not (String.equal user t.user))
        && Option.exists
             (Account_store.find access.store user)
             ~f:(admin access)
      then
        Or_error.error_string
          "Another administrator must manage their own credentials."
      else Ok ()
    in
    let%bind () = authorised () in
    let%map () =
      match Json.member "disable" params with
      | Some `True ->
        (match current access user with
         | Some a when Option.is_some a.password ->
           if
             admin access a
             && not (has_token access user || Option.is_some a.oidc)
           then
             Or_error.error_string
               "Keep a login enabled for this administrator."
           else (
             let%map () =
               Account_store.update
                 access.store
                 (List.map (rows access) ~f:(fun row ->
                    if String.equal row.user user
                    then { row with password = None }
                    else row))
             in
             revoke access user)
         | _ -> Or_error.error_string "Choose an account with a password.")
      | _ ->
        let%bind email = string "email" in
        let%bind password = string "password" in
        (match Option.bind (Json.member "create" params) ~f:Json.bool with
         | None -> Or_error.error_string "Specify whether to create an account."
         | Some create ->
           store_password access ~user ~email ~password ~create ~authorised)
    in
    `Object []
  ;;

  let switch t as_user =
    if not (valid t)
    then denied ()
    else if String.equal as_user t.user
    then Ok as_user
    else if not t.superuser
    then Or_error.errorf "unauthorised: %s is not a superuser" t.user
    else if Option.is_some (current t.access as_user)
    then Ok as_user
    else Or_error.errorf "no user %S" as_user
  ;;

  let users t =
    if valid t && t.superuser
    then
      Ok
        (List.filter_map (rows t.access) ~f:(fun a ->
           Option.some_if (visible t.access a) a.user))
    else Or_error.errorf "unauthorised: %s is not a superuser" t.user
  ;;
end

let authenticate t ?user ?as_user token =
  let by_token namespaces =
    List.find namespaces ~f:(fun (n : Namespace.t) ->
      Option.exists token ~f:(String.equal n.token)
      && Option.for_all user ~f:(String.equal n.name))
  in
  let signed_in =
    let sign user via_host_token valid_login =
      match current t user with
      | Some a when valid_login () ->
        Ok
          { Signed_in.access = t
          ; user
          ; superuser = (not via_host_token) && admin t a
          ; via_host_token
          ; valid_login
          }
      | _ -> denied ()
    in
    let legacy (n : Namespace.t) host =
      sign n.name host (fun () -> Option.is_some (current t n.name))
    in
    match by_token t.namespaces, by_token t.host_tokens, token with
    | Some n, _, _ -> legacy n false
    | None, Some n, _ -> legacy n true
    | None, None, Some token ->
      let key = digest token in
      (match Hashtbl.find t.sessions key with
       | Some s when Option.for_all user ~f:(String.equal s.user) ->
         sign s.user s.host (fun () ->
           Float.(s.expires > now ()) && Hashtbl.mem t.sessions key)
       | _ -> denied ())
    | None, None, None -> denied ()
  in
  Or_error.bind signed_in ~f:(fun signed_in ->
    match Option.filter as_user ~f:(Fn.non String.is_empty) with
    | None -> Ok (signed_in, signed_in.user)
    | Some as_user ->
      Or_error.map (Signed_in.switch signed_in as_user) ~f:(fun user ->
        signed_in, user))
;;
