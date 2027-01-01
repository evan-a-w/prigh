open! Core
open! Import
module Request = Web_server.Request

let cookie_name = "__Host-prigh-oidc"

let cookie value seconds =
  ( "Set-Cookie"
  , sprintf
      "%s=%s; Path=/; Secure; HttpOnly; SameSite=Lax; Max-Age=%d"
      cookie_name
      value
      seconds )
;;

let read_cookie request =
  match Request.header request "Cookie" with
  | None -> ""
  | Some header ->
    (match
       String.split header ~on:';'
       |> List.filter_map ~f:(fun part ->
         String.chop_prefix (String.strip part) ~prefix:(cookie_name ^ "="))
     with
     | [ value ] -> value
     | _ -> "")
;;

let response ~status ~reason headers body : Static_site.Response.t =
  { status
  ; reason
  ; body
  ; content_length = Some (String.length body)
  ; headers =
      [ "Cache-Control", "no-store"
      ; "Referrer-Policy", "no-referrer"
      ; "X-Content-Type-Options", "nosniff"
      ; "Content-Type", "application/json"
      ]
      @ headers
  }
;;

let redirect location set_cookie =
  response
    ~status:303
    ~reason:"See Other"
    [ "Location", location; set_cookie ]
    ""
;;

let failure () = redirect "/?authentik=error" (cookie "" 0)

let json ?(headers = []) fields =
  response ~status:200 ~reason:"OK" headers (Json.to_string (`Object fields))
;;

let error status reason message =
  response
    ~status
    ~reason
    []
    (Json.to_string (`Object [ "error", `String message ]))
;;

let denied () =
  error
    401
    "Unauthorized"
    "Sign-in failed. Check your credentials or contact an administrator."
;;

let session ?headers = function
  | Error _ -> denied ()
  | Ok (user, token) ->
    json ?headers [ "user", `String user; "token", `String token ]
;;

(* Bound both total password hashing work and repeated attempts on one
   address. Never use a client-supplied forwarding header as the bucket. *)
let limiter ~now =
  let attempts = Queue.create () in
  fun email ->
    let time = now () in
    while
      Option.exists (Queue.peek attempts) ~f:(fun (at, _) -> at <= time - 60)
    do
      ignore (Queue.dequeue_exn attempts : int * string)
    done;
    let key = String.lowercase (String.strip email) in
    if
      Queue.length attempts >= 30
      || Queue.count attempts ~f:(fun (_, s) -> String.equal key s) >= 5
    then false
    else (
      Queue.enqueue attempts (time, key);
      true)
;;

let password_login ~allow ~access ~register fields =
  let field name =
    match List.Assoc.find fields name ~equal:String.equal with
    | Some (`String s) when not (String.is_empty s) -> Some s
    | _ -> None
  in
  match field "email", field "password", field "user" with
  | Some email, Some password, user ->
    if not (allow email)
    then
      error 429 "Too Many Requests" "Too many attempts. Try again in a minute."
    else if register
    then (
      match user with
      | Some user when User_access.allow_signup access ->
        session (User_access.register_password access ~user ~email ~password)
      | _ -> denied ())
    else session (User_access.login_password access ~email ~password)
  | _ -> denied ()
;;

let post request ~body f =
  let is_json =
    Option.exists (Request.header request "Content-Type") ~f:(fun ct ->
      let mime = List.hd_exn (String.split ct ~on:';') in
      String.Caseless.equal (String.strip mime) "application/json")
  in
  if not (is_json && Cli_signin_grant.same_origin request)
  then error 403 "Forbidden" "Sign in from the prigh page."
  else (
    match
      Option.bind (Request.header request "Content-Length") ~f:Int.of_string_opt
    with
    | Some n when n > 0 && n <= 8192 ->
      (match Json.parse (body n) with
       | Ok (`Object fields) -> f fields
       | _ -> error 400 "Bad Request" "Send a JSON object.")
    | _ ->
      error 413 "Content Too Large" "Send a JSON body of at most 8192 bytes.")
;;

let handler ~authentik ~access ~now =
  let allow = limiter ~now in
  let finished = String.Table.create () in
  let enabled = Option.is_some access && Option.is_some authentik in
  let dispatch (request : Request.t) ~body =
    match request.meth, request.path, access, authentik with
    | "GET", "/auth/config", _, _ ->
      let bool value = if value then `True else `False in
      json
        [ "password", bool (Option.is_some access)
        ; "authentik", bool enabled
        ; "signup", bool (Option.exists access ~f:User_access.allow_signup)
        ]
    | "POST", ("/auth/password" | "/auth/register"), Some access, _ ->
      let register = String.equal request.path "/auth/register" in
      post request ~body (password_login ~allow ~access ~register)
    | "GET", "/auth/authentik/start", Some _, Some provider ->
      let location, value = Authentik.start provider in
      redirect location (cookie value 300)
    | "GET", "/auth/authentik/callback", Some _, Some provider ->
      (match
         Authentik.callback
           provider
           ~cookie:(read_cookie request)
           ~query:request.query
       with
       | Error _ -> failure ()
       | Ok claims ->
         let time = now () in
         Hashtbl.filter_inplace finished ~f:(fun (expires, _) -> expires > time);
         if Hashtbl.length finished >= 1024
         then failure ()
         else (
           let key = Pkce.random_hex 32 in
           Hashtbl.set finished ~key ~data:(time + 60, claims);
           redirect "/?authentik=finish" (cookie key 60)))
    | "POST", "/auth/authentik/finish", Some access, Some provider ->
      post request ~body (fun _ ->
        if
          not
            (Option.equal
               String.equal
               (Request.header request "Origin")
               (Some (Authentik.origin provider)))
        then denied ()
        else (
          match Hashtbl.find_and_remove finished (read_cookie request) with
          | Some (expires, claims) when expires > now () ->
            session
              ~headers:[ cookie "" 0 ]
              (User_access.login_oidc
                 access
                 ~issuer:(Authentik.issuer provider)
                 ~sub:claims.sub
                 ~email:claims.email)
          | _ -> denied ()))
    | _ -> error 404 "Not Found" "Choose an enabled sign-in method."
  in
  fun request ~body ->
    match dispatch request ~body with
    | result -> result
    | exception (Eio.Cancel.Cancelled _ as exn) -> raise exn
    | exception _ ->
      if String.equal request.meth "GET" then failure () else denied ()
;;

let create ~env ~config ~access =
  let authentik = Option.map config ~f:(Authentik.create ~env) in
  let now () = Credential.now_ms () / 1000 in
  let respond = handler ~authentik ~access ~now in
  let serve request ~reader flow =
    let body n =
      Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 10. (fun () ->
        Eio.Buf_read.take n reader)
    in
    Web_server.respond flow (respond request ~body)
  in
  fun (request : Request.t) ->
    match request.path with
    | "/auth/config"
    | "/auth/password"
    | "/auth/register"
    | "/auth/authentik/start"
    | "/auth/authentik/callback"
    | "/auth/authentik/finish" -> Some serve
    | _ -> None
;;

module For_testing = struct
  let handler = handler
end
