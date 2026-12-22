open! Core
open! Prigh

type t =
  { env : Eio_unix.Stdenv.base
  ; dir : string
  }

let blocking_bash () =
  let started, notify = Eio.Promise.create () in
  let tool =
    { Tool_bash.tool with
      run =
        (fun context _ ->
          Eio.Promise.resolve notify ();
          Cancellation.await context.cancel;
          Tool_result.error "[cancelled]")
    }
  in
  tool, started
;;

let with_sandbox f =
  Eio_main.run
  @@ fun env ->
  let dir = Filename_unix.temp_dir "prigh-tool" "" in
  let dir = Filename_unix.realpath dir in
  f { env; dir }
;;

let write t path content =
  let path = Filename.concat t.dir path in
  Core_unix.mkdir_p (Filename.dirname path);
  Out_channel.write_all path ~data:content
;;

let read t path = In_channel.read_all (Filename.concat t.dir path)

(* [json] as text, once every number in it is checked against RFC 8259's
   grammar (the frontends' parser rejects any other). *)
let strict_json json =
  let rec check : Jsonaf.t -> unit = function
    | `Number n ->
      if not (Json_number.is_valid n)
      then raise_s [%message "not a JSON number" (n : string)]
    | `Array items -> List.iter items ~f:check
    | `Object fields -> List.iter fields ~f:(fun (_, v) -> check v)
    | `String _ | `True | `False | `Null -> ()
  in
  check json;
  Jsonaf.to_string json
;;

let id_re =
  Re.compile (Re.repn (Re.alt [ Re.digit; Re.rg 'a' 'f' ]) 16 (Some 16))
;;

let stamp_re =
  Re.compile
    (Re.seq
       [ Re.repn Re.digit 8 (Some 8); Re.char '-'; Re.repn Re.digit 9 (Some 9) ])
;;

let time_re =
  Re.compile (Re.Perl.re {|\d{4}-\d{2}-\d{2} \d{2}:\d{2}:\d{2}\.\d+Z|})
;;

let duration_re = Re.compile (Re.Perl.re {|"duration_seconds":-?[0-9.eE+-]+|})
let at_re = Re.compile (Re.Perl.re {|"at":[0-9.eE+-]+|})
let session_bytes_re = Re.compile (Re.Perl.re {|"bytes":[0-9]+,"live"|})

(* The backend host's home, in the state's [hosts] (JSON or sexp). *)
let mask_home s =
  match Sys.getenv "HOME" with
  | Some home when String.length home > 1 ->
    String.substr_replace_all
      s
      ~pattern:(sprintf {|"home":"%s"|} home)
      ~with_:{|"home":"$HOME"|}
    |> String.substr_replace_all
         ~pattern:(sprintf "(home %s)" home)
         ~with_:"(home $HOME)"
  | Some _ | None -> s
;;

(* Replaces the sandbox dir, the home in [hosts], session ids, file stamps,
   timestamps (also messages' and entries' ["at"]), durations and session
   sizes (["bytes"]: they depend on the sandbox path), and the ports
   [Closed_port] holds. *)
let mask t s =
  String.substr_replace_all s ~pattern:t.dir ~with_:"$DIR"
  |> Closed_port.mask
  |> mask_home
  |> Re.replace_string time_re ~by:"<time>"
  |> Re.replace_string duration_re ~by:{|"duration_seconds":<t>|}
  |> Re.replace_string at_re ~by:{|"at":<at>|}
  |> Re.replace_string session_bytes_re ~by:{|"bytes":<n>,"live"|}
  |> Re.replace_string id_re ~by:"<id>"
  |> Re.replace_string stamp_re ~by:"<stamp>"
;;

(* [mask] on the atoms, before the layout: the real path's length must not
   change where lines wrap. *)
let mask_sexp t sexp =
  let rec go : Sexp.t -> Sexp.t = function
    | List [ Atom "home"; Atom home ]
      when Option.exists (Sys.getenv "HOME") ~f:(String.equal home) ->
      List [ Atom "home"; Atom "$HOME" ]
    | Atom s -> Atom (mask t s)
    | List l -> List (List.map l ~f:go)
  in
  Sexp.to_string_hum (go sexp)
;;

let run ?cancel ?on_output t tool args =
  let context =
    Tool.Context.create ?cancel ?on_output ~env:t.env ~cwd:t.dir ()
  in
  let result = Tool.execute tool context (Jsonaf.of_string args) in
  let text = mask t result.text in
  let text = if String.is_suffix text ~suffix:"\n" then text else text ^ "\n" in
  print_string (if result.is_error then "ERROR: " ^ text else text);
  List.iter result.images ~f:(fun image ->
    printf
      "<image %s, %d bytes>\n"
      image.mime_type
      (String.length (Base64.decode_exn image.data)))
;;

(* Runs [f] with PATH holding only a directory of [t] that has an executable
   [nix] when [nix] is set, so results don't depend on whether this machine
   has Nix. *)
let with_nix_on_path t ~nix f =
  let bin = Filename.concat t.dir (if nix then "bin-nix" else "bin-empty") in
  Core_unix.mkdir_p bin;
  if nix
  then (
    let file = Filename.concat bin "nix" in
    Out_channel.write_all file ~data:"#!/bin/sh\n";
    Core_unix.chmod file ~perm:0o755);
  let old = Sys.getenv "PATH" in
  Core_unix.putenv ~key:"PATH" ~data:bin;
  Exn.protect ~f ~finally:(fun () ->
    match old with
    | Some path -> Core_unix.putenv ~key:"PATH" ~data:path
    | None -> Core_unix.unsetenv "PATH")
;;

(* A tool whose result is [size] characters long, to grow the context. *)
let filler =
  { Tool.spec =
      { Tool_spec.name = "filler"
      ; description = "returns SIZE characters"
      ; parameters = Tool_args.schema [ "size", `Integer, "how many" ]
      ; parallel_safe = false
      ; destructive = Never
      ; on_host = false
      ; freeform = None
      ; native = None
      }
  ; run =
      (fun _ args ->
        Tool.Result.ok
          (String.make
             (Option.value (Tool_args.int_opt args "size") ~default:1)
             'x'))
  }
;;
