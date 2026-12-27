open! Core
open! Import
module Summary = Session.Summary

type t =
  { conninfo : string
  ; dir : string
  ; scope : string
  ; now : unit -> float
  ; lock : Eio.Mutex.t
  ; search_lock : Eio.Mutex.t
  ; mutable generation : int
  ; mutable ready : bool
  ; mutable retry : float
  ; mutable reconcile : float
  ; mutable directory_mtime : float option
  ; mutable changes : Summary.t option String.Map.t
  }

let create ~env ~dir ~namespace =
  Option.bind (Sys.getenv "PRIGH_POSTGRES_FILE") ~f:(fun file ->
    let config =
      Or_error.try_with (fun () ->
        let conninfo = String.strip (In_channel.read_all file) in
        if String.is_empty conninfo then failwith "empty configuration";
        let path = Filename.concat dir ".pg-index-id" in
        let id = Or_error.ok_exn (Persistent_uuid.load_or_create ~path ()) in
        conninfo, id)
    in
    match config with
    | Error _ ->
      eprintf
        "prigh: cannot read PostgreSQL configuration or initialise index ID, \
         using session files\n\
         %!";
      None
    | Ok (conninfo, id) ->
      let clock = Eio.Stdenv.mono_clock env in
      let now () =
        Int64.to_float (Mtime.to_uint64_ns (Eio.Time.Mono.now clock)) /. 1e9
      in
      let scope =
        Sexp.to_string
          [%sexp ((id, dir, namespace) : string * string * string option)]
      in
      Some
        { conninfo
        ; dir
        ; scope
        ; now
        ; lock = Eio.Mutex.create ()
        ; search_lock = Eio.Mutex.create ()
        ; generation = 0
        ; ready = false
        ; retry = 0.
        ; reconcile = 0.
        ; directory_mtime = None
        ; changes = String.Map.empty
        })
;;

let change t ~changed ~removed =
  t.generation <- t.generation + 1;
  List.iter changed ~f:(fun (s : Summary.t) ->
    t.changes <- Map.set t.changes ~key:s.id ~data:(Some s));
  List.iter removed ~f:(fun id ->
    t.changes <- Map.set t.changes ~key:id ~data:None)
;;

let query t sql params = Pg_client.query ~conninfo:t.conninfo ~sql ~params

let ensure t =
  if t.ready
  then Ok ()
  else (
    let%map.Or_error _ =
      query
        t
        {|CREATE TABLE IF NOT EXISTS prigh_sessions_v1 (
          scope text NOT NULL, id text NOT NULL, filename text NOT NULL,
          updated_at text NOT NULL, summary text NOT NULL,
          PRIMARY KEY(scope,id))|}
        []
    in
    t.ready <- true)
;;

(* Serialise refresh and lookup within this namespace. Notifications never
   wait for a database round trip. A failure invalidates the snapshot so
   recovery always starts with the files. *)
let use t f =
  Eio.Mutex.use_ro t.lock (fun () ->
    if Float.(t.now () < t.retry)
    then None
    else (
      match Or_error.bind (ensure t) ~f:(fun () -> f ()) with
      | Ok x -> Some x
      | Error _ ->
        eprintf "prigh: PostgreSQL index unavailable, using files for 30s\n%!";
        t.retry <- t.now () +. 30.;
        t.ready <- false;
        t.reconcile <- 0.;
        None))
;;

let row (s : Summary.t) =
  `Object
    [ "id", `String s.id
    ; "filename", `String (Filename.basename s.path)
    ; "updated_at", `String s.updated_at
    ; "summary", `String (Sexp.to_string (Summary.sexp_of_t s))
    ]
;;

(* Delete missing rows and upsert changes in a single snapshot. Only a
   reconciliation can remove rows by absence. *)
let sync t ~full rows removed =
  let%map.Or_error _ =
    query
      t
      {|WITH incoming AS (
           SELECT * FROM jsonb_to_recordset($2::jsonb)
             AS r(id text, filename text, updated_at text, summary text)
         ), deleted AS (
           DELETE FROM prigh_sessions_v1 s WHERE scope=$1 AND
             (($3::boolean AND NOT EXISTS (SELECT FROM incoming i WHERE i.id=s.id))
               OR s.id IN (SELECT jsonb_array_elements_text($4::jsonb)))
         )
         INSERT INTO prigh_sessions_v1 AS old (scope,id,filename,updated_at,summary)
         SELECT $1,id,filename,updated_at,summary FROM incoming
         ON CONFLICT (scope,id) DO UPDATE SET filename=excluded.filename,
           updated_at=excluded.updated_at,summary=excluded.summary
         WHERE old.summary IS DISTINCT FROM excluded.summary|}
      [ t.scope
      ; Json.to_string (`Array (List.map rows ~f:row))
      ; Bool.to_string full
      ; Json.to_string (`Array (List.map removed ~f:(fun id -> `String id)))
      ]
  in
  ()
;;

let drain t =
  if Map.is_empty t.changes
  then Ok ()
  else (
    let changes = t.changes in
    let rows, removed =
      List.partition_map (Map.to_alist changes) ~f:(function
        | _, Some s -> First s
        | id, None -> Second id)
    in
    let%map.Or_error () = sync t ~full:false rows removed in
    Map.iteri changes ~f:(fun ~key ~data ->
      if Option.exists (Map.find t.changes key) ~f:(phys_equal data)
      then t.changes <- Map.remove t.changes key))
;;

let flush t =
  if not (Map.is_empty t.changes)
  then ignore (use t (fun () -> drain t) : unit option)
;;

let valid t path =
  String.equal (Filename.dirname path) t.dir
  && String.is_suffix path ~suffix:".jsonl"
;;

let list t ~scan =
  use t (fun () ->
    let open Or_error.Let_syntax in
    (* A file import can race startup, so remember the stamp before scanning. *)
    let stamp =
      match Core_unix.stat t.dir with
      | stat -> Some stat.st_mtime
      | exception _ -> None
    in
    let%bind () =
      if
        Option.is_some stamp
        && Option.equal Float.equal stamp t.directory_mtime
        && Float.(t.now () < t.reconcile)
      then Ok ()
      else (
        t.changes <- String.Map.empty;
        let sessions = scan () in
        let%map () = sync t ~full:true sessions [] in
        t.directory_mtime <- stamp;
        t.reconcile <- t.now () +. 60.)
    in
    let%bind () = drain t in
    let%bind rows =
      query
        t
        {|SELECT summary FROM prigh_sessions_v1 WHERE scope=$1
        ORDER BY updated_at COLLATE "C" DESC,filename COLLATE "C"|}
        [ t.scope ]
    in
    Or_error.try_with (fun () ->
      let rows =
        List.map rows ~f:(function
          | [ Some encoded ] ->
            let s = Summary.t_of_sexp (Sexp.of_string encoded) in
            if not (valid t s.path) then failwith "invalid session directory";
            s
          | _ -> failwith "invalid session row")
      in
      (* A concurrent notification can reach the frontend during SELECT.
         Do not let this older response undo a rename or deletion. *)
      if Map.is_empty t.changes
      then rows
      else (
        let unchanged =
          List.filter rows ~f:(fun (s : Summary.t) ->
            not (Map.mem t.changes s.id))
        in
        List.sort
          (List.filter_opt (Map.data t.changes) @ unchanged)
          ~compare:(fun (a : Summary.t) b ->
            match String.compare b.updated_at a.updated_at with
            | 0 -> String.compare a.path b.path
            | order -> order))))
;;

let find t ~id =
  Option.join
    (use t (fun () ->
       let open Or_error.Let_syntax in
       let%bind () = drain t in
       let%map rows =
         query
           t
           "SELECT filename FROM prigh_sessions_v1 WHERE scope=$1 AND id=$2"
           [ t.scope; id ]
       in
       match rows with
       | [ [ Some file ] ]
         when String.equal file (Filename.basename file)
              && String.is_suffix file ~suffix:".jsonl" ->
         Some (Filename.concat t.dir file)
       | _ -> None))
;;

(* A cold search index build must not hold the metadata lock. *)
let with_search t f =
  Eio.Mutex.use_ro t.search_lock (fun () ->
    if Float.(t.now () < t.retry)
    then None
    else (
      match f () with
      | Ok x -> Some x
      | Error _ ->
        eprintf
          "prigh: search index changed or unavailable, searching files\n%!";
        None))
;;

let index t ~sessions ~load =
  with_search t (fun () ->
    let sessions = sessions () in
    Pg_search.index ~conninfo:t.conninfo ~scope:t.scope ~sessions ~load)
;;

let search t ~sessions ~load ~query ~limit =
  with_search t (fun () ->
    let run () =
      let sessions = sessions () in
      Pg_search.search
        ~conninfo:t.conninfo
        ~scope:t.scope
        ~sessions
        ~load
        ~query
        ~limit
    in
    (* The metadata queue can drain while SQL runs. Retry once to pick up
       concurrent changes without starving searches during streaming. *)
    let generation = t.generation in
    match run () with
    | Ok _ when generation <> t.generation -> run ()
    | result -> result)
;;
