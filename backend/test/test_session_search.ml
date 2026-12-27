open! Core
open! Prigh
open Tool_test_helpers
module Json = Jsonaf

let assistant text =
  Message.Assistant
    { content =
        [ Text text
        ; Content.Tool_call
            { id = "c"; name = "bash"; arguments = "{}"; extra = None }
        ]
    ; stop_reason = End_turn
    ; usage = Usage.zero
    ; model = "m"
    ; account = None
    }
;;

let tool_result text =
  Message.Tool_result
    { tool_call_id = "c"
    ; tool_name = "bash"
    ; text
    ; is_error = false
    ; images = []
    }
;;

let sessions_dir (t : Tool_test_helpers.t) = Filename.concat t.dir "sessions"

(* A session saved with [messages], last active [at]. *)
let saved (t : Tool_test_helpers.t) ?name ~at messages =
  let session = Session.create ~dir:(sessions_dir t) ~cwd:t.dir () in
  Option.iter name ~f:(fun name ->
    ignore (Session.set_name session ~name : Session.Entry.t));
  List.iter messages ~f:(fun m ->
    ignore (Session.append_message session ~at m : Session.Entry.t));
  session
;;

let render (snippet : Session_search.Snippet.t) =
  let buf = Buffer.create 100 in
  let pos =
    List.fold snippet.ranges ~init:0 ~f:(fun pos (start, len) ->
      Buffer.add_string buf (String.sub snippet.text ~pos ~len:(start - pos));
      Buffer.add_string buf ("[" ^ String.sub snippet.text ~pos:start ~len ^ "]");
      start + len)
  in
  Buffer.add_string buf (String.drop_prefix snippet.text pos);
  Buffer.contents buf
;;

let search ?(limit = 50) index (t : Tool_test_helpers.t) ~labels query =
  let sessions = Session.list ~dir:(sessions_dir t) in
  let loaded = ref 0 in
  let hits =
    Session_search.search
      index
      ~sessions
      ~load:(fun (s : Session.Summary.t) ->
        incr loaded;
        Result.ok (Session.load s.path))
      ~query
      ~limit
  in
  printf "%S (read %d)\n" query !loaded;
  List.iter hits ~f:(fun (hit : Session_search.Hit.t) ->
    printf
      "  %-8s %3d  %s\n"
      (List.Assoc.find labels hit.id ~equal:String.equal
       |> Option.value ~default:"?")
      hit.score
      (Option.value_map hit.snippet ~default:"-" ~f:render))
;;

let%expect_test "search document round trip" =
  with_sandbox
  @@ fun t ->
  let module D = Session_search.Document in
  let session =
    saved
      t
      ~at:100.
      ~name:"Task"
      [ Message.user "Port number"
      ; assistant "Default 8080"
      ; tool_result "hidden"
      ]
  in
  let summary = List.hd_exn (Session.list ~dir:(sessions_dir t)) in
  let data = D.encode (D.of_session ~summary session) in
  assert (not (String.is_substring data ~substring:"Port number"));
  let doc = D.decode data in
  List.iter [ "por"; "porT tAsk"; "prot"; "fau"; "hidden" ] ~f:(fun query ->
    List.iter
      (D.search [ summary, doc ] ~query ~limit:1)
      ~f:(fun (hit : Session_search.Hit.t) ->
        printf
          "%d %s\n"
          hit.score
          (Option.value_map hit.snippet ~default:"-" ~f:render)));
  [%expect
    {|
    24 [Por]t number
    70 [Port] number
    12 [Port] number
    12 De[fau]lt 8080
    |}]
;;

let%test_unit "PostgreSQL search errors allow local fallback" =
  assert (
    Result.is_error
      (Pg_search.index
         ~conninfo:"\000"
         ~scope:"test"
         ~sessions:[]
         ~load:(fun _ -> assert false)))
;;

let%test_unit "PostgreSQL refresh, scoping, concurrent replacement and deletion"
  =
  Option.iter (Sys.getenv "PRIGH_TEST_PG_CONNINFO") ~f:(fun conninfo ->
    with_sandbox
    @@ fun t ->
    let scope = t.dir in
    let second = scope ^ "'second" in
    let session = saved t ~at:100. [ Message.user "Port number" ] in
    let sessions = Session.list ~dir:(sessions_dir t) in
    let load (s : Session.Summary.t) = Result.ok (Session.load s.path) in
    let cached _ = failwith "unexpected reload" in
    let index scope sessions load =
      Pg_search.index ~conninfo ~scope ~sessions ~load |> Or_error.ok_exn
    in
    let search query =
      Pg_search.search ~conninfo ~scope ~sessions ~load:cached ~query ~limit:1
      |> Or_error.ok_exn
      |> List.map ~f:(fun (hit : Session_search.Hit.t) -> hit.score)
    in
    Exn.protect
      ~finally:(fun () ->
        List.iter [ scope; second ] ~f:(fun scope ->
          assert (index scope [] cached = 0)))
      ~f:(fun () ->
        assert (index scope sessions load = 1);
        assert (index second sessions load = 1);
        assert (index second [] cached = 0);
        List.iter
          [ "p", 24; "po", 24; "ort", 18; "prot", 12; "xort", 12; "port", 30 ]
          ~f:(fun (query, score) ->
            assert (List.equal Int.equal (search query) [ score ]));
        ignore
          (Session.append_message session ~at:200. (assistant "newword")
           : Session.Entry.t);
        let racing s =
          assert (index scope sessions load = 1);
          load s
        in
        assert (
          Result.is_error
            (Pg_search.index ~conninfo ~scope ~sessions ~load:racing));
        assert (List.equal Int.equal (search "newword") [ 20 ]);
        assert (List.equal Int.equal (search "newowrd port") [ 38 ]);
        assert (List.equal Int.equal (search "nxewword number") [ 38 ]);
        assert (List.is_empty (search "newword absent"));
        assert (index scope [] cached = 0);
        let reads = ref 0 in
        assert (
          index scope sessions (fun s ->
            incr reads;
            load s)
          = 1);
        assert (!reads = 1);
        (* A deletion during a cold read must invalidate the queued result. *)
        Option.iter (Sys.getenv "PRIGH_POSTGRES_FILE") ~f:(fun _ ->
          let db =
            Pg_catalog.create ~env:t.env ~dir:(sessions_dir t) ~namespace:None
            |> Option.value_exn
          in
          let current = ref sessions in
          let load_and_remove (s : Session.Summary.t) =
            current := [];
            Pg_catalog.change db ~changed:[] ~removed:[ s.id ];
            load s
          in
          let hits =
            Pg_catalog.search
              db
              ~sessions:(fun () -> !current)
              ~load:load_and_remove
              ~query:"port"
              ~limit:1
            |> Option.value_exn
          in
          assert (List.is_empty !current && List.is_empty hits))))
;;

let%expect_test "words" =
  print_s
    [%sexp
      (Session_search.words "Fix fix/ws-reconnect: café_au_lait 8080, x"
       : string list)];
  [%expect {| (fix fix ws reconnect "caf\195\169" au lait 8080 x) |}]
;;

let%expect_test "search: ranking, snippets, typos, updates" =
  with_sandbox
  @@ fun t ->
  let port =
    saved
      t
      ~name:"Make the port configurable"
      ~at:100.
      [ Message.user
          "prigh serve should take the listen port from the config file"
      ; assistant
          "I'll add a --port flag and read `port` from config.json.\n\n\
           The default stays 8080."
      ; tool_result "error: port 8080 already in use (xylophone)"
      ; Message.user "also make the websocket path configurable"
      ; assistant "Done: `ws_path` in the config, defaulting to /ws."
      ]
  in
  let compaction =
    saved
      t
      ~at:200.
      [ Message.user "why does the compaction summary lose the plan?"
      ; assistant
          (String.concat
             [ "Looking at it, there are three places where the context gets \
                cut down before the request is sent, and the first two are \
                fine. "
             ; "The summary prompt drops the plan section when the context is \
                long; I'll keep the plan verbatim in the compaction instead of \
                summarising it, which costs a few hundred tokens at most."
             ])
      ]
  in
  let phone =
    saved
      t
      ~name:"Phone layout"
      ~at:300.
      [ Message.user "on a 320px phone the session list overflows sideways"
      ; assistant "The sidebar's min-width forces the overflow; café menus too."
      ]
  in
  let labels =
    [ Session.id port, "port"
    ; Session.id compaction, "compact"
    ; Session.id phone, "phone"
    ]
  in
  let index = Session_search.create () in
  let search ?limit = search ?limit index t ~labels in
  List.iter
    [ "port"
    ; "config port"
    ; "configurable websocket"
    ; "compaktion"
    ; "plna"
    ; "flow"
    ; "fl"
    ; "plan compaction"
    ; "sideways overflow"
    ; "cafe"
    ; "café"
    ; "xylophone"
    ; "8080"
    ; "verbatim"
    ; "hundred verbatim"
    ; "looking"
    ; "zzz port"
    ; "  "
    ]
    ~f:search;
  [%expect
    {|
    "port" (read 3)
      port      40  …take the listen [port] from the config file
    "config port" (read 0)
      port      72  …take the listen [port] from the [config] file
    "configurable websocket" (read 0)
      port      60  also make the [websocket] path [configurable]
    "compaktion" (read 0)
      compact   12  why does the [compaction] summary lose the plan?
    "plna" (read 0)
      compact   12  …summary lose the [plan]?
    "flow" (read 0)
      phone     18  …session list over[flow]s sideways
    "fl" (read 0)
      port      16  I'll add a --port [fl]ag and read `port` from config.json. The default stays 8080.
    "plan compaction" (read 0)
      compact   60  why does the [compaction] summary lose the [plan]?
    "sideways overflow" (read 0)
      phone     54  …the session list [overflow]s [sideways]
    "cafe" (read 0)
      phone      8  …the overflow; [caf�]� menus too.
    "caf\195\169" (read 0)
      phone     20  …the overflow; [café] menus too.
    "xylophone" (read 0)
    "8080" (read 0)
      port      20  …The default stays [8080].
    "verbatim" (read 0)
      compact   20  …I'll keep the plan [verbatim] in the compaction instead of summarising it, which…
    "hundred verbatim" (read 0)
      compact   40  …I'll keep the plan [verbatim] in the compaction instead of summarising it, which…
    "looking" (read 0)
      compact   20  [Looking] at it, there are three places where the context gets cut down before the…
    "zzz port" (read 0)
    "  " (read 0)
    |}];
  (* Only what changed is read again. *)
  ignore
    (Session.append_message
       compaction
       ~at:400.
       (Message.user "now deploy it to kubernetes")
     : Session.Entry.t);
  search "kubernetes";
  ignore (Session.set_name phone ~name:"Mobile sidebar" : Session.Entry.t);
  search "mobile";
  search "phone";
  Session.delete_files (Session.path port);
  search "port";
  search ~limit:1 "the";
  [%expect
    {|
    "kubernetes" (read 1)
      compact   20  now deploy it to [kubernetes]
    "mobile" (read 1)
      phone     40  -
    "phone" (read 0)
      phone     30  on a 320px [phone] the session list overflows sideways
    "port" (read 0)
    "the" (read 0)
      compact   30  why does [the] compaction summary lose [the] plan?
    |}]
;;

let server (t : Tool_test_helpers.t) ~sw =
  let login =
    Login_manager.create
      ~env:t.env
      ~sw
      ~getenv:(fun _ -> None)
      ~store:(Auth_store.create ~path:(Filename.concat t.dir "auth.json"))
      ()
  in
  let sessions_dir = sessions_dir t in
  let new_agent ?session ~cwd () =
    Agent.create
      ~env:t.env
      ~sw
      ~provider:(Faux_provider.create [])
      ~tools:Tools.all
      ~sessions_dir
      ~home:t.dir
      ?session
      ~cwd
      ()
  in
  Rpc_server.create
    ~env:t.env
    ~sw
    ~home:t.dir
    ~login
    ~sessions_dir
    ~cwd:t.dir
    ~new_agent
    ()
;;

let%expect_test "search_sessions: the RPC, live sessions" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  let saved_one =
    saved
      t
      ~at:100.
      [ Message.user "make the port configurable"
      ; assistant "Added a `port` field to the config."
      ]
  in
  let server = server t ~sw in
  let client = Rpc_server.connect server ~send:ignore in
  let call meth params =
    let response =
      Rpc_server.handle
        server
        client
        (`Object
            [ "id", `String "r"
            ; "method", `String meth
            ; "params", `Object params
            ])
    in
    match Json.member "result" response with
    | Some result -> print_endline (mask t (Json.to_string result))
    | None -> print_endline (mask t (Json.to_string response))
  in
  let quiet meth params =
    ignore
      (Rpc_server.handle
         server
         client
         (`Object
             [ "id", `String "r"
             ; "method", `String meth
             ; "params", `Object params
             ])
       : Json.t)
  in
  quiet "hello" [];
  call "search_sessions" [ "query", `String "config port" ];
  call "search_sessions" [ "query", `String "" ];
  call "search_sessions" [ "query", `Number "1" ];
  call "search_sessions" [ "query", `String "port"; "limit", `String "x" ];
  (* Renamed while open: the live session's name counts. *)
  quiet "switch_session" [ "path", `String (Session.path saved_one) ];
  quiet "set_session_name" [ "name", `String "Listen address" ];
  call "search_sessions" [ "query", `String "listen" ];
  [%expect
    {|
    {"query":"config port","hits":[{"id":"<id>","path":"$DIR/sessions/<stamp>_<id>.jsonl","score":54,"snippet":{"text":"make the port configurable","ranges":[[9,4],[14,6]]}}]}
    {"query":"","hits":[]}
    {"type":"response","id":"r","ok":false,"error":"param \"query\" must be a string"}
    {"type":"response","id":"r","ok":false,"error":"param \"limit\" must be an integer"}
    {"query":"listen","hits":[{"id":"<id>","path":"$DIR/sessions/<stamp>_<id>.jsonl","score":40,"snippet":null}]}
    |}];
  (* The [sessions] tool searches the same index. *)
  run
    t
    (Tool_sessions.create
       ~search:(Rpc_server.search_hits server)
       ~sessions_dir:(fun () -> sessions_dir t)
       ~current:(fun () -> None)
       ())
    {|{"action": "search", "query": "listen"}|};
  (* Without the day it was renamed on. *)
  [%expect.output]
  |> String.split_lines
  |> List.iter ~f:(fun line ->
    match String.split line ~on:' ' with
    | id :: "" :: _day :: rest ->
      print_endline (String.concat ~sep:" " (id :: rest))
    | _ -> print_endline line);
  [%expect
    {|
    <id>  [Listen address](?session=<id>)  $DIR  2 messages
    (for message indices to read from: search with session, or outline)
    |}]
;;

let%expect_test
    "worker reads preserve messages crossing a chunk and later offsets"
  =
  with_sandbox
  @@ fun t ->
  let text = String.make 65536 'a' in
  let session = saved t ~at:100. [ Message.user text; Message.user "after" ] in
  let path = Session.path session in
  let loaded = Session.load_eio path |> Or_error.ok_exn in
  List.iter
    (Session.identified_messages loaded)
    ~f:(fun (id, { Timed_message.message; _ }) ->
      let offset =
        Option.value_exn (Session.entry_offset loaded (Option.value_exn id))
      in
      match message, Session.read_entry_at path ~offset with
      | User u, Some { payload = Message (User found); _ } ->
        printf
          "%d bytes, offset matches %b\n"
          (String.length u.text)
          (String.equal u.text found.text)
      | _ -> print_endline "unexpected message");
  [%expect
    {|
    65536 bytes, offset matches true
    5 bytes, offset matches true
  |}]
;;

let%expect_test "concurrent searches keep their own session sets while yielding"
  =
  with_sandbox
  @@ fun t ->
  let a = saved t ~at:200. [ Message.user "alpha" ] in
  let b = saved t ~at:100. [ Message.user "beta" ] in
  let sessions = Session.list ~dir:(sessions_dir t) in
  let index = Session_search.create () in
  let search session query yield =
    let sessions =
      List.filter sessions ~f:(fun (s : Session.Summary.t) ->
        String.equal s.path (Session.path session))
    in
    let hits =
      Session_search.search
        index
        ~yield
        ~sessions
        ~load:(fun summary -> Result.ok (Session.load_eio summary.path))
        ~query
        ~limit:1
    in
    printf "%s: %d hits\n" query (List.length hits)
  in
  let paused, pause = Eio.Promise.create () in
  let resume, restart = Eio.Promise.create () in
  let yield () =
    if not (Eio.Promise.is_resolved paused)
    then (
      Eio.Promise.resolve pause ();
      Eio.Promise.await resume)
  in
  Eio.Fiber.all
    [ (fun () -> search a "alpha" yield)
    ; (fun () ->
        Eio.Promise.await paused;
        Eio.Promise.resolve restart ();
        search b "beta" ignore)
    ];
  [%expect
    {|
    alpha: 1 hits
    beta: 1 hits
  |}]
;;

let%expect_test "index: yields as it goes; a search meanwhile waits for it" =
  with_sandbox
  @@ fun t ->
  let port =
    saved t ~at:300. [ Message.user "make the listen port configurable" ]
  in
  let _compaction =
    saved t ~at:200. [ Message.user "the compaction summary loses the plan" ]
  in
  let _phone = saved t ~at:100. [ Message.user "the phone layout overflows" ] in
  let index = Session_search.create () in
  let loads = ref 0 in
  let load (s : Session.Summary.t) =
    incr loads;
    Result.ok (Session.load s.path)
  in
  let sessions () = Session.list ~dir:(sessions_dir t) in
  let paused, resume = Eio.Promise.create () in
  let yields = ref 0 in
  let yield () =
    incr yields;
    printf "index: yields after %d sessions (%d read)\n" !yields !loads;
    if !yields = 1 then Eio.Promise.await paused
  in
  let search query =
    let read = ref 0 in
    let hits =
      Session_search.search
        index
        ~sessions:(sessions ())
        ~load:(fun s ->
          incr read;
          load s)
        ~query
        ~limit:5
    in
    printf
      "search %S: %d hits, %d sessions read by the search\n"
      query
      (List.length hits)
      !read
  in
  Eio.Fiber.all
    [ (fun () ->
        Session_search.index index ~sessions ~load ~yield;
        printf "index: done, %d sessions\n" (Session_search.indexed index))
    ; (fun () ->
        print_endline "search: starts while the index is paused";
        search "plan")
    ; (fun () ->
        print_endline "index: resumed";
        Eio.Promise.resolve resume ())
    ];
  [%expect
    {|
    index: yields after 1 sessions (1 read)
    search: starts while the index is paused
    index: resumed
    index: yields after 2 sessions (2 read)
    index: yields after 3 sessions (3 read)
    index: done, 3 sessions
    search "plan": 1 hits, 0 sessions read by the search
    |}];
  (* Kept up to date: only what changed is read again. *)
  ignore
    (Session.append_message
       port
       ~at:400.
       (Message.user "and the kubernetes manifest")
     : Session.Entry.t);
  search "kubernetes";
  search "kubernetes";
  Session_search.index index ~sessions ~load ~yield:ignore;
  printf
    "index again: %d sessions, %d read in all\n"
    (Session_search.indexed index)
    !loads;
  [%expect
    {|
    search "kubernetes": 1 hits, 1 sessions read by the search
    search "kubernetes": 1 hits, 0 sessions read by the search
    index again: 3 sessions, 4 read in all
    |}]
;;

let%expect_test "start_background: the index is built without a search" =
  with_sandbox
  @@ fun t ->
  Eio.Switch.run
  @@ fun sw ->
  ignore
    (saved t ~at:200. [ Message.user "make the port configurable" ] : Session.t);
  ignore (saved t ~at:100. [ Message.user "the phone layout" ] : Session.t);
  let server = server t ~sw in
  Rpc_server.start_background server;
  printf "at start: %d\n" (Rpc_server.indexed_sessions server);
  (* Waits for the indexing under way rather than starting another. *)
  Rpc_server.index_sessions server;
  printf "indexed: %d\n" (Rpc_server.indexed_sessions server);
  [%expect
    {|
    at start: 0
    indexed: 2
    |}]
;;

let%expect_test
    "the index is kept in a file: a new process reads only what changed"
  =
  with_sandbox
  @@ fun t ->
  let port =
    saved
      t
      ~name:"Make the port configurable"
      ~at:100.
      [ Message.user "prigh serve should take the listen port from the config"
      ; assistant "I'll add a --port flag; the default stays 8080."
      ]
  in
  ignore
    (saved
       t
       ~at:200.
       [ Message.user "why does the compaction summary lose the plan?"
       ; assistant "The summary prompt drops the plan when it is long."
       ]
     : Session.t);
  let dir = sessions_dir t in
  let file = Session_search.file ~dir in
  let reads = ref 0 in
  let load (s : Session.Summary.t) =
    incr reads;
    Result.ok (Session.load s.path)
  in
  let labels = [ Session.id port, "port" ] in
  (* A process: what it reads to bring the index up to date, and a
     search's hits (their snippets read from the files). *)
  let run what =
    reads := 0;
    let index = Session_search.create ~offload:true ~file () in
    Session_search.index
      index
      ~sessions:(fun () -> Session.list ~dir)
      ~load
      ~yield:ignore;
    printf
      "%s: %d indexed, %d read\n"
      what
      (Session_search.indexed index)
      !reads;
    search index t ~labels "port 8080";
    search index t ~labels "summary plan"
  in
  run "first run";
  run "second run";
  ignore
    (Session.append_message
       port
       ~at:300.
       (Message.user "and the kubernetes port")
     : Session.Entry.t);
  run "after a message";
  search (Session_search.create ~file ()) t ~labels "kubernetes";
  (* A file that cannot be used is rebuilt from the sessions. *)
  let good = In_channel.read_all file in
  List.iter
    [ "torn", String.prefix good (String.length good - 7)
    ; "garbage", "prigh-search-index\n\255\255\255\255"
    ; "not ours", "hello"
    ; ( "another version"
      , String.substr_replace_first good ~pattern:"\001" ~with_:"\009" )
    ]
    ~f:(fun (what, data) ->
      Out_channel.write_all file ~data;
      let start () =
        reads := 0;
        let index = Session_search.create ~file () in
        Session_search.index
          index
          ~sessions:(fun () -> Session.list ~dir)
          ~load
          ~yield:ignore;
        Session_search.indexed index, !reads
      in
      let indexed, read = start () in
      let _, read_next = start () in
      printf
        "%s: %d indexed, %d read; the next run reads %d\n"
        what
        indexed
        read
        read_next);
  [%expect
    {|
    first run: 2 indexed, 2 read
    "port 8080" (read 0)
      port      60  I'll add a --[port] flag; the default stays [8080].
    "summary plan" (read 0)
      ?         60  …does the compaction [summary] lose the [plan]?
    second run: 2 indexed, 0 read
    "port 8080" (read 0)
      port      60  I'll add a --[port] flag; the default stays [8080].
    "summary plan" (read 0)
      ?         60  …does the compaction [summary] lose the [plan]?
    after a message: 2 indexed, 1 read
    "port 8080" (read 0)
      port      60  I'll add a --[port] flag; the default stays [8080].
    "summary plan" (read 0)
      ?         60  …does the compaction [summary] lose the [plan]?
    "kubernetes" (read 0)
      port      20  and the [kubernetes] port
    torn: 2 indexed, 2 read; the next run reads 0
    garbage: 2 indexed, 2 read; the next run reads 0
    not ours: 2 indexed, 2 read; the next run reads 0
    another version: 2 indexed, 2 read; the next run reads 0
    |}]
;;
