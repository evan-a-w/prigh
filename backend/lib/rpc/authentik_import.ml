open! Core
open! Import

type t =
  { issuer : string
  ; users_url : string
  ; group : string
  ; token : string
  }

let valid_uuid s =
  match String.split s ~on:'-' with
  | [ a; b; c; d; e ] ->
    List.for_all
      [ a, 8; b, 4; c, 4; d, 4; e, 12 ]
      ~f:(fun (part, length) ->
        String.length part = length && String.for_all part ~f:Char.is_hex_digit)
  | _ -> false
;;

let token_key = "PRIGH_AUTHENTIK_API_TOKEN"
let file_key = "PRIGH_AUTHENTIK_API_TOKEN_FILE"
let group_key = "PRIGH_AUTHENTIK_IMPORT_GROUP"

let config ~getenv ~read oidc =
  let invalid () =
    Or_error.error_string
      "Configure Authentik OIDC, PRIGH_AUTHENTIK_IMPORT_GROUP (group UUID) and \
       exactly one of PRIGH_AUTHENTIK_API_TOKEN or readable \
       PRIGH_AUTHENTIK_API_TOKEN_FILE"
  in
  match getenv token_key, getenv file_key, getenv group_key, oidc with
  | None, None, None, _ -> Ok None
  | token, file, Some group, Some oidc when valid_uuid group ->
    let token =
      match token, file with
      | Some token, None -> Some token
      | None, Some file -> Option.try_with (fun () -> String.strip (read file))
      | _ -> None
    in
    (match token with
     | Some token
       when (not (String.is_empty token))
            && String.for_all token ~f:(Char.between ~low:'!' ~high:'~') ->
       let issuer = Authentik.Config.issuer oidc in
       let users_url =
         Uri.with_path (Uri.of_string issuer) "/api/v3/core/users/"
         |> Uri.to_string
       in
       Ok (Some { issuer; users_url; token; group = String.lowercase group })
     | _ -> invalid ())
  | _ -> invalid ()
;;

let config_from_env oidc =
  Exn.protect
    ~f:(fun () -> config ~getenv:Sys.getenv ~read:In_channel.read_all oidc)
    ~finally:(fun () ->
      List.iter [ token_key; file_key; group_key ] ~f:Core_unix.unsetenv)
;;

let failed () =
  Or_error.error_string
    "Authentik import failed. Check API access, group UUID and directory \
     response (user UUIDs required, at most 10,000 entries), then retry."
;;

exception Oversized

let request ~env t ~url =
  let body = Buffer.create 4096 in
  let on_chunk chunk =
    if Buffer.length body + String.length chunk > 4 * 1024 * 1024
    then raise Oversized;
    Buffer.add_string body chunk
  in
  let headers =
    [ "Accept", "application/json"; "Authorization", "Bearer " ^ t.token ]
  in
  let timeout = Time_ns.Span.of_sec 15. in
  match Http_client.get_stream ~env ~url ~headers ~timeout ~on_chunk () with
  | Ok { status = 200; _ } -> Json.parse (Buffer.contents body)
  | Ok _ | Error _ -> failed ()
  | exception Oversized -> failed ()
;;

let field row key = Json.member key row |> Option.value_exn
let int row key = Json.int (field row key) |> Option.value_exn

let candidate t seen row =
  let uuid =
    match field row "uuid" with
    | `String uuid when valid_uuid uuid -> String.lowercase uuid
    | _ -> failwith "missing user UUID"
  in
  if Hash_set.mem seen uuid then failwith "duplicate user UUID";
  Hash_set.add seen uuid;
  let member =
    match field row "groups" with
    | `Array groups ->
      List.exists groups ~f:(function
        | `String group -> String.Caseless.equal group t.group
        | _ -> false)
    | _ -> failwith "missing groups"
  in
  match member, field row "is_active", field row "type" with
  | true, `True, `String ("internal" | "external") ->
    let email =
      match Json.member "email" row with
      | Some (`String email) when not (String.is_empty (String.strip email)) ->
        Some email
      | _ -> None
    in
    Some (uuid, email)
  | _ -> None
;;

let directory ~request t =
  let open Or_error.Let_syntax in
  let seen = String.Hash_set.create () in
  let rec loop page expected acc =
    (* Only the page number changes. Never forward bearer credentials to a
       URL supplied in a directory response. *)
    let url =
      sprintf
        "%s?groups_by_pk=%s&page_size=100&page=%d&include_groups=false"
        t.users_url
        t.group
        page
    in
    match request ~url with
    | Error _ -> failed ()
    | Ok json ->
      let%bind count, pages, acc =
        Or_error.try_with (fun () ->
          let pagination = field json "pagination" in
          let count = int pagination "count" in
          let pages = int pagination "total_pages" in
          if
            (not (Int.between count ~low:0 ~high:10000))
            || (not (Int.between pages ~low:page ~high:100))
            || (not
                  (Option.for_all expected ~f:(fun (n, p) ->
                     n = count && p = pages)))
            || int pagination "current" <> page
            || int pagination "next" <> if page = pages then 0 else page + 1
          then failwith "invalid pagination";
          match field json "results" with
          | `Array rows when List.length rows <= 100 ->
            let users = List.filter_map rows ~f:(candidate t seen) in
            count, pages, List.rev_append users acc
          | _ -> failwith "invalid results")
      in
      if page < pages
      then loop (page + 1) (Some (count, pages)) acc
      else if Hash_set.length seen <> count
      then failed ()
      else Ok (List.rev acc, count - List.length acc)
  in
  loop 1 None []
;;

let run ~request t (admin : User_access.Signed_in.t) =
  let open Or_error.Let_syntax in
  if
    (not admin.superuser)
    || admin.via_host_token
    || not (User_access.Signed_in.valid admin)
  then
    Or_error.error_string
      "Sign in as an administrator to import Authentik users"
  else (
    let%bind users, filtered =
      match directory ~request t with
      | Ok _ as result -> result
      | Error _ -> failed ()
    in
    let%map created, skipped =
      User_access.Signed_in.import_oidc admin ~issuer:t.issuer users
    in
    `Object
      [ "created", `Number (Int.to_string created)
      ; "skipped", `Number (Int.to_string (skipped + filtered))
      ])
;;

let pull ~env t = run ~request:(request ~env t) t

module For_testing = struct
  let config = config
  let pull = run
end
