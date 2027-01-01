open! Core
open! Import
module R = Web_server.Request

module Ticket = struct
  type t =
    { login : User_access.Signed_in.t
    ; id : string
    ; version : string
    ; expires : int
    }
end

type t =
  { store : Artifacts.t
  ; access : User_access.t
  ; app : string
  ; origin : string
  ; tickets : Ticket.t String.Table.t
  }

let tools t ~user = Tool_artifact.create t.store ~user
let authority url = String.drop_prefix (snd (String.lsplit2_exn url ~on:':')) 2

let valid url =
  let uri = Uri.of_string url in
  let host = Option.value (Uri.host uri) ~default:"" in
  let scheme = Option.value (Uri.scheme uri) ~default:"" in
  (String.equal scheme "https"
   || (String.equal scheme "http"
       && List.mem [ "localhost"; "127.0.0.1" ] host ~equal:String.equal))
  && (not (String.is_empty host))
  && String.for_all host ~f:(fun c ->
    Char.is_alphanum c || Char.equal c '.' || Char.equal c '-')
  && (not (String.is_suffix host ~suffix:"."))
  && String.equal
       url
       (scheme
        ^ "://"
        ^ host
        ^ Option.value_map (Uri.port uri) ~default:"" ~f:(sprintf ":%d"))
;;

let configure ~home access =
  let env name = Option.filter (Sys.getenv name) ~f:(Fn.non String.is_empty) in
  match env "PRIGH_ARTIFACT_ORIGIN", env "PRIGH_APP_ORIGIN", access with
  | None, _, _ -> Ok None
  | Some origin, Some app, Some access
    when valid origin
         && valid app
         && not
              (Option.equal
                 String.Caseless.equal
                 (Uri.host (Uri.of_string app))
                 (Uri.host (Uri.of_string origin))) ->
    Or_error.try_with (fun () ->
      let quota =
        Option.value_map
          (env "PRIGH_ARTIFACT_QUOTA_MIB")
          ~default:1024
          ~f:Int.of_string
      in
      if quota < 1 || quota > 1000000
      then failwith "PRIGH_ARTIFACT_QUOTA_MIB must be 1–1000000";
      Some
        { origin
        ; app
        ; access
        ; store = Artifacts.create ~home ~origin ~quota:(quota * 1024 * 1024)
        ; tickets = String.Table.create ()
        })
  | _ ->
    Or_error.error_string
      "Artifacts require -accounts or -tokens and distinct HTTPS hosts for \
       PRIGH_APP_ORIGIN and PRIGH_ARTIFACT_ORIGIN (no path or trailing slash)."
;;

let host (request : R.t) url =
  Option.equal
    String.Caseless.equal
    (R.header request "Host")
    (Some (authority url))
;;

let response ?(status = 200) ?(reason = "OK") headers body
  : Static_site.Response.t
  =
  { status
  ; reason
  ; headers =
      [ "Cache-Control", "private, no-store"
      ; "X-Content-Type-Options", "nosniff"
      ; "Referrer-Policy", "no-referrer"
      ]
      @ headers
  ; body
  ; content_length = Some (String.length body)
  }
;;

let missing () =
  response
    ~status:404
    ~reason:"Not Found"
    [ "Content-Type", "text/plain" ]
    "Unavailable. Reopen the artifact from Prigh."
;;

let json value =
  response [ "Content-Type", "application/json" ] (Json.to_string value)
;;

let error msg = json (`Object [ "error", `String msg ])

let mime path =
  match
    String.lowercase
      (Option.value (snd (Filename.split_extension path)) ~default:"")
  with
  | "html" | "htm" -> "text/html; charset=utf-8"
  | "js" | "mjs" -> "text/javascript"
  | "css" -> "text/css"
  | "svg" -> "image/svg+xml"
  | "mp4" -> "video/mp4"
  | "webm" -> "video/webm"
  | "mp3" -> "audio/mpeg"
  | "wav" -> "audio/wav"
  | "ogg" -> "audio/ogg"
  | "woff2" -> "font/woff2"
  | "wasm" -> "application/wasm"
  | _ -> File_http.content_type path
;;

let issue t login id number =
  let now = Credential.now_ms () in
  Hashtbl.filter_inplace t.tickets ~f:(fun ticket ->
    ticket.expires > now && User_access.Signed_in.valid ticket.login);
  if Hashtbl.length t.tickets >= 4096
  then raise (Tool_args.Invalid "Too many previews. Retry in five minutes.");
  let key = Pkce.random_hex 32 in
  Hashtbl.set
    t.tickets
    ~key
    ~data:
      { Ticket.login
      ; id
      ; version = "v" ^ Int.to_string number
      ; expires = now + 300000
      };
  t.origin ^ "/view/" ^ key ^ "/"
;;

let file t ticket path download =
  match Hashtbl.find t.tickets ticket with
  | Some { login; id; version; expires }
    when expires > Credential.now_ms () && User_access.Signed_in.valid login ->
    (match
       Artifacts.read t.store ~user:login.user ~id ~version ~path:(Some path)
     with
     | Error _ -> missing ()
     | Ok (path, data) ->
       let content = mime path in
       let inline =
         not (download || String.equal content "application/octet-stream")
       in
       let base = t.origin ^ "/view/" ^ ticket ^ "/" in
       let policy =
         if String.equal content "application/pdf"
         then sprintf "default-src 'none'; frame-ancestors %s" t.app
         else
           sprintf
             "sandbox allow-scripts; default-src 'none'; script-src \
              'unsafe-inline' %s; style-src 'unsafe-inline' %s; img-src data: \
              blob: %s; media-src blob: %s; font-src data: %s; connect-src %s; \
              base-uri 'none'; form-action 'none'; frame-ancestors %s"
             base
             base
             base
             base
             base
             base
             t.app
       in
       response
         [ "Content-Type", content
         ; "Content-Security-Policy", policy
         ; "Access-Control-Allow-Origin", "null"
         ; ( "Content-Disposition"
           , File_http.content_disposition ~inline (Filename.basename path) )
         ]
         data)
  | _ -> missing ()
;;

let isolate t (request : R.t) =
  if host request t.app
  then None
  else
    Some
      (fun _ ~reader:_ flow ->
        let result =
          if not (host request t.origin && String.equal request.meth "GET")
          then missing ()
          else (
            match String.split request.path ~on:'/' with
            | "" :: "view" :: ticket :: parts ->
              file
                t
                ticket
                (String.concat ~sep:"/" (List.map parts ~f:Uri.pct_decode))
                (List.Assoc.mem request.query "download" ~equal:String.equal)
            | ([ ""; id ] | [ ""; id; _ ])
              when String.length id = 32
                   && String.for_all id ~f:Char.is_hex_digit ->
              let version =
                Option.value
                  (List.nth (String.split request.path ~on:'/') 2)
                  ~default:"latest"
              in
              if
                String.equal version "latest"
                || (String.length version > 1
                    && String.is_prefix version ~prefix:"v"
                    && String.for_all
                         (String.drop_prefix version 1)
                         ~f:Char.is_digit)
              then
                response
                  ~status:303
                  ~reason:"See Other"
                  [ "Location", t.app ^ "/?artifact=" ^ id ^ "/" ^ version ]
                  ""
              else missing ()
            | _ -> missing ())
        in
        Web_server.respond flow result)
;;

let dispatch_action t (login : User_access.Signed_in.t) args =
  let open Or_error.Let_syntax in
  let user = login.user in
  let opt = Tool_args.string_opt args
  and str = Tool_args.string args in
  let strings name =
    Option.value (Tool_args.string_list_opt args name) ~default:[]
  in
  match str "action" with
  | "list" ->
    let%map items = Artifacts.list t.store ~user in
    `Object [ "items", items; "user", `String user ]
  | "open" ->
    let id = str "id" in
    let%map number, item =
      Artifacts.inspect
        t.store
        ~user
        ~id
        ~version:(Option.value (opt "version") ~default:"latest")
    in
    `Object [ "item", item; "base", `String (issue t login id number) ]
  | "share" ->
    let readers =
      List.dedup_and_sort (strings "readers") ~compare:String.compare
    in
    let names = User_access.namespaces t.access in
    if
      List.exists readers ~f:(fun r ->
        not (List.exists names ~f:(fun n -> String.equal r n.name)))
    then Or_error.error_string "Check each account name before sharing."
    else
      Artifacts.share
        t.store
        ~user
        ~id:(str "id")
        ~readers
        ~everyone:
          (Option.value (Tool_args.bool_opt args "everyone") ~default:false)
  | "delete" ->
    let%map () = Artifacts.delete t.store ~user ~id:(str "id") in
    `Object []
  | "publish" ->
    let files = Option.value (Tool_args.list_opt args "files") ~default:[] in
    let files =
      List.map files ~f:(fun f ->
        Tool_args.string f "path", Base64.decode_exn (Tool_args.string f "data"))
    in
    Artifacts.publish
      t.store
      ~user
      ~id:(opt "id")
      ~title:(opt "title")
      ~entry:(opt "entry")
      ~deps:(strings "deps")
      files
  | _ -> Or_error.error_string "Choose an artifact action."
;;

let dispatch ~env config (request : R.t) =
  if not (String.equal request.path "/api/artifacts")
  then None
  else if String.equal request.meth "GET"
  then
    Some
      (fun _ ~reader:_ flow ->
        Web_server.respond
          flow
          (json
             (`Object [ "enabled", [%jsonaf_of: bool] (Option.is_some config) ])))
  else
    Option.map config ~f:(fun t ->
      fun _ ~reader flow ->
      let serve () =
        if
          not
            (String.equal request.meth "POST"
             && Cli_signin_grant.same_origin request
             && Option.equal
                  String.equal
                  (R.header request "Origin")
                  (Some t.app)
             && Option.equal
                  String.equal
                  (R.header request "Content-Type")
                  (Some "application/json"))
        then missing ()
        else (
          let token =
            Option.bind
              (R.header request "Authorization")
              ~f:(String.chop_prefix ~prefix:"Bearer ")
          in
          match User_access.authenticate t.access token with
          | Ok (login, _) when not login.via_host_token ->
            let n =
              Option.bind
                (R.header request "Content-Length")
                ~f:Int.of_string_opt
              |> Option.value ~default:0
            in
            if n <= 0 || n > 24 * 1024 * 1024
            then error "Choose up to 16 MiB of files."
            else (
              let body =
                Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 60. (fun () ->
                  Eio.Buf_read.take n reader)
              in
              if not (User_access.Signed_in.valid login)
              then missing ()
              else (
                match
                  dispatch_action t login (Json.parse body |> Or_error.ok_exn)
                with
                | Ok value -> json value
                | Error e -> error (Error.to_string_hum e)))
          | _ -> error "Sign in again to use artifacts.")
      in
      Web_server.respond
        flow
        (match serve () with
         | response -> response
         | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
         | exception _ ->
           error "Check the file names, size and version and try again."))
;;
