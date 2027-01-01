open! Core
open! Import
open Credential_reply

module Page = struct
  type t =
    | Accounts
    | Edit of Account.t option
    | Disable of Account.t
    | Pull
    | Choose of Account.t
    | Review of Account.t * Account.t * Preview.t
  [@@deriving sexp_of]
end

module Action = struct
  type t =
    | Refresh
    | Filter of string
    | Back
    | Create
    | Manage of string
    | Save of
        { user : string
        ; email : string
        ; password : (string[@sexp.opaque])
        }
    | Disable_password
    | Pull_accounts
    | Confirm
    | Merge
    | Preview of string
    | Type of string
    | Transfer of bool
    | Queue
  [@@deriving sexp_of]
end

module Pending = struct
  type t =
    | Load
    | Save
    | Disable
    | Pull
    | Preview of Account.t * Account.t
    | Merge
  [@@deriving sexp_of]
end

type t =
  { inventory : Inventory.t option
  ; page : Page.t
  ; query : string
  ; typed : string
  ; transfer : bool
  ; pending : Pending.t option
  ; seq : int
  ; error : string option
  ; notice : string option
  }
[@@deriving sexp_of]

let empty =
  { inventory = None
  ; page = Accounts
  ; query = ""
  ; typed = ""
  ; transfer = false
  ; pending = None
  ; seq = 0
  ; error = None
  ; notice = None
  }
;;

let reset t = { empty with seq = t.seq }

let send t pending (method_ : Request.Method.t) =
  { t with pending = Some pending; seq = t.seq + 1; error = None }, Some method_
;;

let load t = send (reset t) Load Credentials_list

let can_merge t =
  match t.page with
  | Review (_, _, p) ->
    Option.is_none t.pending
    && String.equal p.confirmation t.typed
    && (not (String.is_empty t.typed))
    && ((not p.transfer_admin) || t.transfer)
  | _ -> false
;;

let update t (action : Action.t) =
  let stay = t, None in
  let show page =
    ( { t with
        page
      ; query = ""
      ; typed = ""
      ; transfer = false
      ; error = None
      ; notice = None
      }
    , None )
  in
  match t.pending, action, t.inventory with
  | Some _, _, _ -> stay
  | _, Refresh, _ -> load t
  | _, _, None -> stay
  | None, _, Some inventory ->
    let find user =
      List.find inventory.accounts ~f:(fun a -> String.equal a.user user)
    in
    (match action, t.page with
     | Back, _ -> show Accounts
     | Filter query, (Accounts | Choose _) -> { t with query }, None
     | _ when Option.is_some inventory.pending -> stay
     | Create, Accounts -> show (Edit None)
     | Manage user, Accounts ->
       Option.value_map (find user) ~default:stay ~f:(fun a ->
         show (Edit (Some a)))
     | Save { user; email; password }, Edit account ->
       let user =
         Option.value_map account ~default:(String.strip user) ~f:(fun a ->
           a.user)
       in
       send
         t
         Save
         (Credentials_set
            { user
            ; email = String.strip email
            ; password
            ; create = Option.is_none account
            })
     | Disable_password, Edit (Some a) when a.password -> show (Disable a)
     | Confirm, Disable a ->
       send t Disable (Credentials_disable_password { user = a.user })
     | Pull_accounts, Accounts when inventory.pull_enabled -> show Pull
     | Confirm, Pull -> send t Pull Credentials_pull
     | Merge, Edit (Some a) when Option.is_none inventory.pending ->
       show (Choose a)
     | Preview user, Choose a when not (String.equal user a.user) ->
       (match find user with
        | None -> stay
        | Some b ->
          send
            t
            (Preview (a, b))
            (Credentials_preview { source = a.user; target = b.user }))
     | Type typed, Review _ -> { t with typed }, None
     | Transfer transfer, Review _ -> { t with transfer }, None
     | Queue, Review (a, b, p) when can_merge t ->
       send
         t
         Merge
         (Credentials_merge
            { source = a.user
            ; target = b.user
            ; confirmation = t.typed
            ; token = p.token
            ; transfer_admin = p.transfer_admin && t.transfer
            })
     | _ -> stay)
;;

let reply t seq result =
  match t.pending with
  | None -> t, None
  | Some _ when seq <> t.seq -> t, None
  | Some pending ->
    let t = { t with pending = None } in
    let fail message =
      let t =
        match t.page with
        | Review (a, _, _) ->
          { t with page = Choose a; typed = ""; transfer = false }
        | _ -> t
      in
      { t with error = Some message }, None
    in
    let decode json f next =
      match f json with
      | Ok x -> next x
      | Error _ ->
        fail "Unexpected reply. Refresh accounts and check the backend version."
    in
    let refresh notice =
      let t, cmd = load t in
      { t with notice = Some notice }, cmd
    in
    (match result with
     | Error message -> fail message
     | Ok json ->
       (match pending with
        | Load ->
          decode json Inventory.of_json (fun inventory ->
            { t with inventory = Some inventory }, None)
        | Save -> refresh "Password saved."
        | Disable -> refresh "Password disabled."
        | Merge -> refresh "Merge queued for the next backend restart."
        | Pull ->
          decode json Pull.of_json (fun p ->
            refresh
              (sprintf
                 "Authentik import complete. Created %d, skipped %d."
                 p.created
                 p.skipped))
        | Preview (a, b) ->
          decode json Preview.of_json (fun p ->
            if
              (a.superuser && not p.transfer_admin)
              || not
                   (String.equal
                      p.confirmation
                      (sprintf "MERGE %s INTO %s" a.user b.user))
            then
              fail
                "Account details changed. Refresh accounts and preview again."
            else { t with page = Review (a, b, p) }, None)))
;;
