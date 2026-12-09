open! Core
open! Prigh
open Tool_test_helpers

let prigh_exe () = Filename.concat (Sys_unix.getcwd ()) "../bin/main.exe"

let exec (t : Tool_test_helpers.t) : Host_stream.Exec.t =
  fun ~stdin ~cancel ~on_output ~name:_ arguments ->
  Host_process.execute
    ~env:t.env
    ~self:(prigh_exe ())
    ~stdin:(Some stdin)
    ~cancel
    ~on_output
    ~cwd:t.dir
    ~arguments
    ()
;;

let launch ?(mcp = false) ?secret argv : Adapter.Launch.t =
  { argv
  ; env_set = [ "GREETING", "hello" ]
  ; env_unset = [ "HOME" ]
  ; cwd = "."
  ; mcp
  ; secret
  }
;;

let%expect_test "a harness that is not installed on the host" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  (match
     Host_transport.spawn
       ~sw
       ~exec:(exec t)
       ~host:"laptop"
       (launch [ "codex-not-installed-anywhere"; "app-server" ])
   with
   | Ok _ -> print_endline "started?"
   | Error e -> print_s [%sexp (e : Adapter.Start_error.t)]);
  [%expect
    {|
    (Not_installed
     "codex-not-installed-anywhere is not installed on laptop, please install it")
    |}]
;;

let%expect_test "lines both ways, the environment, and the exit" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let transport =
    Host_transport.spawn
      ~sw
      ~exec:(exec t)
      ~host:"laptop"
      (launch
         [ "sh"
         ; "-c"
         ; {|echo "$GREETING ${HOME-unset}"; read line; echo "got $line"; echo oops >&2; exit 3|}
         ])
    |> Adapter.Start_error.to_or_error
    |> Or_error.ok_exn
  in
  print_s [%sexp (Option.is_some (Line_transport.mcp transport) : bool)];
  print_s [%sexp (Line_transport.read_line transport : string option)];
  Line_transport.write_line transport "ping";
  print_s [%sexp (Line_transport.read_line transport : string option)];
  print_s [%sexp (Line_transport.read_line transport : string option)];
  print_s [%sexp (Line_transport.ended transport : Line_transport.Exit.t)];
  [%expect
    {|
    false
    ("hello unset")
    ("got ping")
    ()
    ((code (3)) (stderr_tail oops) (unavailable ()))
    |}]
;;

let%expect_test
    "prigh's tools through the MCP side channel and prigh mcp-bridge"
  =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let transport =
    Host_transport.spawn
      ~sw
      ~exec:(exec t)
      ~host:"laptop"
      (launch
         ~mcp:true
         [ "sh"
         ; "-c"
         ; {|read socket; read token; { printf '%s\n' '{"jsonrpc":"2.0","id":1,"method":"tools/list"}'; read more; } | PRIGH_MCP_SOCKET="$socket" PRIGH_MCP_TOKEN="$token" "$1" mcp-bridge | head -n 1 | cut -c1-120; echo done|}
         ; "sh"
         ; Host_process.Placeholder.prigh
         ])
    |> Adapter.Start_error.to_or_error
    |> Or_error.ok_exn
  in
  let mcp = Option.value_exn (Line_transport.mcp transport) in
  let name, config = Injected_tools.Bridge.codex_config mcp.bridge in
  print_s
    [%sexp
      (name : string)
    , (String.equal mcp.bridge.command (prigh_exe ()) : bool)
    , (mcp.bridge.args : string list)];
  ignore (config : Jsonaf.t);
  mcp.serve
    (Injected_tools.create
       ~tools:[ Tool_render_ui.tool ]
       ~execute:(fun _ _ ~cancel:_ -> Tool_result.ok "unused")
       ());
  (* The harness learns the socket from the bridge's MCP config, as Codex
     and ACP agents do, not from its own environment. *)
  Line_transport.write_line
    transport
    (List.Assoc.find_exn
       mcp.bridge.env
       ~equal:String.equal
       Mcp_bridge.socket_env);
  Line_transport.write_line
    transport
    (List.Assoc.find_exn
       mcp.bridge.env
       ~equal:String.equal
       Mcp_bridge.token_env);
  let rec lines () =
    match Line_transport.read_line transport with
    | Some line ->
      print_endline line;
      (* The bridge answered: let its input end. *)
      if String.is_prefix line ~prefix:"{"
      then Line_transport.write_line transport "more";
      lines ()
    | None -> ()
  in
  lines ();
  print_s [%sexp (Line_transport.ended transport : Line_transport.Exit.t)];
  [%expect
    {|
    (mcp_servers.prigh true (mcp-bridge))
    {"jsonrpc":"2.0","id":1,"result":{"tools":[{"name":"render_ui","description":"Shows rich components inline in the user's
    done
    ((code (0)) (stderr_tail "") (unavailable ()))
    |}]
;;

let%expect_test "a secret: on a descriptor, or in an old host's environment" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let script =
    {|echo "fd ${SECRET_FD-unset}, env ${SECRET-unset}"
if read -r s <&3 2>/dev/null; then echo "read $s"; else echo "no fd 3"; fi
env | grep -c hunter2|}
  in
  let secret =
    Adapter.Launch.Secret.create ~fd_env:"SECRET_FD" ~env:"SECRET" "hunter2"
  in
  (* A host predating [secret] ignores it. *)
  let old_host ~stdin ~cancel ~on_output ~name = function
    | `Object fields ->
      exec
        t
        ~stdin
        ~cancel
        ~on_output
        ~name
        (`Object (List.Assoc.remove fields ~equal:String.equal "secret"))
    | arguments -> exec t ~stdin ~cancel ~on_output ~name arguments
  in
  List.iter
    [ "new", exec t; "old", old_host ]
    ~f:(fun (which, exec) ->
      let transport =
        Host_transport.spawn
          ~sw
          ~exec
          ~host:"laptop"
          (launch ~secret [ "sh"; "-c"; script ])
        |> Adapter.Start_error.to_or_error
        |> Or_error.ok_exn
      in
      printf "%s host\n" which;
      Option.iter (Line_transport.notice transport) ~f:(printf "notice: %s\n");
      let rec lines () =
        Option.iter (Line_transport.read_line transport) ~f:(fun line ->
          print_endline line;
          lines ())
      in
      lines ());
  [%expect
    {|
    new host
    fd 3, env unset
    read hunter2
    0
    old host
    notice: laptop's prigh cannot hand sh prigh's login privately, so it has it in SECRET, which every command it runs inherits: update prigh on laptop to keep it out.
    fd unset, env hunter2
    no fd 3
    1
    |}]
;;
