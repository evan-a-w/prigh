open! Core
open! Prigh
open Tool_test_helpers

let%test_unit
    "private artifacts keep immutable versions, pinned dependencies and \
     revocable access"
  =
  with_sandbox
  @@ fun t ->
  Core_unix.mkdir_p (t.dir ^/ ".prigh");
  let load () =
    Artifacts.create ~home:t.dir ~origin:"https://files.example" ~quota:2048
  in
  let store = load () in
  let publish ?id ?(deps = []) path data =
    Artifacts.publish
      store
      ~user:"alice"
      ~id
      ~title:None
      ~entry:None
      ~deps
      [ path, data ]
  in
  let identifier item = Tool_args.string (Or_error.ok_exn item) "id" in
  let share id readers =
    Artifacts.share store ~user:"alice" ~id ~readers ~everyone:false
    |> Or_error.ok_exn
    |> ignore
  in
  let data = identifier (publish "data.json" "first") in
  let id =
    identifier (publish ~deps:[ data ^ "/latest" ] "index.html" "page")
  in
  ignore (publish ~id:data "data.json" "second" |> Or_error.ok_exn);
  let read ?(user = "bob") ?path id version =
    Artifacts.read (load ()) ~user ~id ~version ~path
  in
  assert (Result.is_error (read id "latest"));
  share id [ "bob" ];
  let path = "deps/" ^ data ^ "/data.json" in
  assert (Result.is_error (read id "latest" ~path));
  share data [ "bob" ];
  let check value expected =
    assert (String.equal (Or_error.ok_exn value |> snd) expected)
  in
  check (read id "latest" ~path) "first";
  check (read data "latest") "second";
  share data [];
  assert (Result.is_error (read id "latest" ~path));
  ignore (publish ~id "two.pdf" "pdf\000bytes" |> Or_error.ok_exn);
  check (read id "v1") "page";
  check (read id "v2") "pdf\000bytes";
  assert (
    Result.is_error
      (Artifacts.publish
         store
         ~user:"bob"
         ~id:(Some id)
         ~title:None
         ~entry:None
         ~deps:[]
         [ "index.html", "bad" ]));
  assert (Result.is_error (Artifacts.delete store ~user:"bob" ~id));
  assert (Result.is_error (publish "../escape" "bad"));
  assert (Result.is_error (publish "huge" (String.make 2048 'x')));
  share id [];
  assert (Result.is_error (read id "v1"));
  Artifacts.delete store ~user:"alice" ~id |> Or_error.ok_exn;
  assert (Result.is_error (read id "v2" ~user:"alice"))
;;

let%test_unit "artifact tools publish host files and inline pages" =
  with_sandbox
  @@ fun t ->
  Core_unix.mkdir_p (t.dir ^/ ".prigh");
  let store =
    Artifacts.create
      ~home:t.dir
      ~origin:"https://files.example"
      ~quota:Artifacts.limit
  in
  let tools = Tool_artifact.create store ~user:"alice" in
  let data = String.make 1100000 'x' ^ "\000pdf" in
  let ui =
    { Ui_host.none with
      read_head =
        (fun path ~length ->
          assert (String.equal path (t.dir ^/ "notes.pdf"));
          Ok (String.length data, String.prefix data length))
    }
  in
  let context = Tool.Context.create ~env:t.env ~cwd:t.dir ~ui () in
  let call name args =
    let tool =
      List.find_exn tools ~f:(fun tool -> String.equal name (Tool.name tool))
    in
    let result = Tool.execute tool context (Jsonaf.of_string args) in
    if result.is_error then failwith result.text;
    Jsonaf.of_string result.text
  in
  let a = call "create_artifact" {|{"title":"Notes","paths":["notes.pdf"]}|} in
  let id = Tool_args.string a "id" in
  let _, bytes =
    Artifacts.read store ~user:"alice" ~id ~version:"v1" ~path:None
    |> Or_error.ok_exn
  in
  assert (String.equal data bytes);
  ignore (call "update_artifact" (sprintf {|{"id":"%s","content":"hello"}|} id));
  let reply =
    call "read_artifact" (sprintf {|{"id":"%s","path":"index.html"}|} id)
  in
  assert (String.equal (Jsonaf.to_string reply) {|"hello"|});
  ignore (call "list_artifacts" "{}")
;;
