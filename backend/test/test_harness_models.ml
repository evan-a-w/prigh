open! Core
open! Prigh
module Json = Jsonaf

(* What the model chip and picker say of an agent CLI that could not list
   its models, by what asking it said. *)

let show ?prigh_login ?install (kind : Error.t -> Adapter.Start_error.t) why =
  print_s
    [%sexp
      (Harness_models.failed
         ~label:"Antigravity"
         ~host_name:"desktop"
         ~prigh_login
         ~install
         (kind (Error.of_string why))
       : Harness_models.t)]
;;

let%expect_test "failure kinds, and what to do" =
  show (fun e -> Unreachable e) "tool host \"host-desktop\" is not connected";
  show
    ~install:(Not_installed { login_shell_path = None })
    (fun e -> Failed e)
    "exited before answering";
  show (fun e -> Not_installed e) "agy: command not found";
  show
    (fun e -> Not_logged_in e)
    "Antigravity is not logged in on this host: run `agy acp --login` there";
  show
    ~prigh_login:"google-antigravity"
    (fun e -> Not_logged_in e)
    "it was refused prigh's google-antigravity login \"Work\", or could not \
     use it: /login google-antigravity logs in again, or Settings → Engines \
     runs Antigravity on its own login";
  show
    ~install:(Installed { version = Some "1.5.13"; path = "/bin/agy" })
    (fun e -> Failed e)
    "initialize: timed out after 30s";
  [%expect
    {|
    (Failed (problem Unreachable) (summary "desktop not connected")
     (message
      "Antigravity on desktop could not list its models: tool host \"host-desktop\" is not connected. Start prigh's tool host there, or pick another host.")
     (fixes (Retry)))
    (Failed (problem Not_installed) (summary "not installed on desktop")
     (message
      "Antigravity on desktop could not list its models: exited before answering. Install it there (prigh never installs it), then retry; Settings \226\134\146 Engines says what is missing.")
     (fixes (Engines Retry)))
    (Failed (problem Not_installed) (summary "not installed on desktop")
     (message
      "Antigravity on desktop could not list its models: agy: command not found. Install it there (prigh never installs it), then retry; Settings \226\134\146 Engines says what is missing.")
     (fixes (Engines Retry)))
    (Failed (problem Not_logged_in) (summary "not logged in on desktop")
     (message
      "Antigravity on desktop could not list its models: Antigravity is not logged in on this host: run `agy acp --login` there. Check that it is installed and logged in there (Settings \226\134\146 Engines).")
     (fixes (Engines Retry)))
    (Failed (problem Login_refused) (summary "login refused")
     (message
      "Antigravity on desktop could not list its models: it was refused prigh's google-antigravity login \"Work\", or could not use it: /login google-antigravity logs in again, or Settings \226\134\146 Engines runs Antigravity on its own login.")
     (fixes ((Login (provider google-antigravity)) Engines Retry)))
    (Failed (problem Failed) (summary "couldn't list models")
     (message
      "Antigravity on desktop could not list its models: initialize: timed out after 30s. Check that it is installed and logged in there (Settings \226\134\146 Engines).")
     (fixes (Engines Retry)))
    |}]
;;

(* Where a process that ended says why it did not start: what the host
   found, the shell's exit code, and (a third-party CLI's free text) its
   stderr. *)
let%expect_test "start errors are typed from how the process ended" =
  let e = Error.of_string "it did not start" in
  let antigravity =
    (Option.value_exn (Acp_agent.find_known "antigravity")).quirks.logged_out
  in
  let claude =
    Login_phrases.create
      [ "not logged in"; "please run /login"; "invalid api key" ]
  in
  let exited ?(code = 1) stderr_tail =
    { Line_transport.Exit.code = Some code; stderr_tail; unavailable = None }
  in
  List.iter
    [ ( Login_phrases.none
      , { Line_transport.Exit.code = None
        ; stderr_tail = ""
        ; unavailable = Some Not_installed
        } )
    ; ( Login_phrases.none
      , { code = None; stderr_tail = "gone"; unavailable = Some Host_gone } )
    ; antigravity, exited ~code:127 "agy: not found"
    ; antigravity, exited "Error: Not logged in. Run agy acp --login"
    ; antigravity, exited "panic"
      (* A loose "log in" is not a harness's lack of one. *)
    ; antigravity, exited "error: failed to log in to the MCP server foo"
    ; claude, exited "Invalid API key · Please run /login"
    ; (* What a harness says is its own: the host's words never are. *)
      Login_phrases.none, exited "Not logged in"
    ]
    ~f:(fun (logged_out, exit) ->
      match Adapter.Start_error.of_exit ~logged_out exit e with
      | Not_installed _ -> print_endline "not installed"
      | Unreachable _ -> print_endline "unreachable"
      | Not_logged_in _ -> print_endline "not logged in"
      | Failed _ -> print_endline "failed");
  [%expect
    {|
    not installed
    unreachable
    not installed
    not logged in
    failed
    failed
    not logged in
    failed
    |}]
;;

(* Codex lists no models without a login, and says it has none
   ([account/read]): its catalog fails as not logged in. *)
let%expect_test "Codex without a login: its catalog says so" =
  Eio_main.run
  @@ fun _ ->
  Eio.Switch.run
  @@ fun sw ->
  let (module A : Adapter.S) = Codex_adapter.create () in
  let reply p ~id result =
    Line_transport.Peer.write_line
      p
      (sprintf {|{"id":%s,"result":%s}|} (Json.to_string id) result)
  in
  let transport =
    Line_transport.Peer.spawn ~sw (fun p ->
      let rec loop () =
        match Line_transport.Peer.read_line p with
        | None -> ()
        | Some line ->
          let json = Json.parse line |> Or_error.ok_exn in
          let id = Option.value (Json.member "id" json) ~default:`Null in
          (match Option.bind (Json.member "method" json) ~f:Json.string with
           | Some "initialize" -> reply p ~id {|{"userAgent":"codex/0.1"}|}
           | Some "model/list" -> reply p ~id {|{"data":[],"nextCursor":null}|}
           | Some "account/read" ->
             reply p ~id {|{"account":null,"requiresOpenaiAuth":true}|}
           | _ -> ());
          loop ()
      in
      loop ())
  in
  (match A.catalog ~sw transport (Adapter.Start.default ~cwd:"/") with
   | Ok _ -> print_endline "listed"
   | Error e -> print_s [%sexp (e : Adapter.Start_error.t)]);
  Line_transport.stop transport;
  [%expect
    {| (Not_logged_in "Codex is not logged in there: run `codex login` on its host") |}]
;;
