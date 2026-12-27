open! Core
open! Import
module Document = Session_search.Document

(* A substring contains the first trigram. Even after one edit (including
   a swap), three of the first four bytes survive in order in the first
   five. Keep those subsequences in a separate range of GIN keys. *)
let byte w i = Char.to_int w.[i]
let pair w = 256 + (byte w 0 lsl 8) + byte w 1
let triple w i j k = (byte w i lsl 16) lor (byte w j lsl 8) lor byte w k

let prefixes w n ~f =
  for i = 0 to n - 3 do
    for j = i + 1 to n - 2 do
      for k = j + 1 to n - 1 do
        f ((1 lsl 25) + triple w i j k)
      done
    done
  done
;;

let keys doc =
  let set = Int.Hash_set.create () in
  let add = Hash_set.add set in
  Document.iter_words doc ~f:(fun w ->
    let n = String.length w in
    add (byte w 0);
    if n >= 2 then add (pair w);
    for i = 0 to n - 3 do
      add ((1 lsl 24) + triple w i (i + 1) (i + 2))
    done;
    prefixes w (Int.min 5 n) ~f:add);
  Hash_set.to_list set
;;

let candidates w =
  match String.length w with
  | 1 -> [ byte w 0 ]
  | 2 -> [ pair w ]
  | n ->
    let result = ref [ (1 lsl 24) + triple w 0 1 2 ] in
    if n >= 4 then prefixes w 4 ~f:(fun key -> result := key :: !result);
    !result
;;

let schema =
  {|CREATE TABLE IF NOT EXISTS prigh_search_v1 (
      scope text NOT NULL, path text NOT NULL,
      rev bigint GENERATED ALWAYS AS IDENTITY,
      stamp text NOT NULL, keys integer[] NOT NULL, doc bytea NOT NULL,
      PRIMARY KEY (scope, path))|}
;;

let gin =
  {|CREATE INDEX IF NOT EXISTS prigh_search_keys_v1
    ON prigh_search_v1 USING gin (keys)|}
;;

(* Each client call is a separate transaction. Only replace or delete the
   revision we saw before loading. A lost race returns fewer rows. *)
let apply =
  {|WITH changes AS (
      SELECT * FROM jsonb_to_recordset($2::jsonb)
        AS x(path text, rev bigint, stamp text, keys integer[], doc text)
    ), removed AS (
      DELETE FROM prigh_search_v1 d USING changes c
      WHERE d.scope=$1 AND d.path=c.path AND d.rev=c.rev AND c.doc IS NULL
      RETURNING d.path
    ), replaced AS (
      UPDATE prigh_search_v1 d SET rev=DEFAULT, stamp=c.stamp, keys=c.keys,
        doc=decode(c.doc,'base64')
      FROM changes c WHERE d.scope=$1 AND d.path=c.path AND d.rev=c.rev
        AND c.doc IS NOT NULL
      RETURNING d.path,d.rev
    ), added AS (
      INSERT INTO prigh_search_v1(scope,path,stamp,keys,doc)
      SELECT $1,path,stamp,keys,decode(doc,'base64') FROM changes
      WHERE rev IS NULL ON CONFLICT DO NOTHING RETURNING path,rev
    )
    SELECT path,NULL::bigint FROM removed UNION ALL
    SELECT * FROM replaced UNION ALL SELECT * FROM added|}
;;

let stamp (s : Session.Summary.t) =
  match Core_unix.stat s.path with
  | exception _ -> None
  | stat ->
    Some
      (sprintf
         "%S:%Ld:%.17g:%s"
         s.id
         stat.st_size
         stat.st_mtime
         (Sexp.to_string ([%sexp_of: string option] s.name)))
;;

let refresh ~conninfo ~scope ~sessions ~load =
  let run sql params =
    Pg_client.query ~conninfo ~sql ~params |> Or_error.ok_exn
  in
  (match run "SELECT to_regclass('prigh_search_keys_v1')" [] with
   | [ [ Some _ ] ] -> ()
   | _ ->
     List.iter [ schema; gin ] ~f:(fun sql ->
       ignore (run sql [] : string option list list)));
  let old = String.Table.create () in
  run "SELECT path,rev,stamp FROM prigh_search_v1 WHERE scope=$1" [ scope ]
  |> List.iter ~f:(function
    | [ Some path; Some rev; Some stamp ] ->
      Hashtbl.set old ~key:path ~data:(rev, stamp)
    | _ -> failwith "Invalid search metadata");
  let current = String.Table.create () in
  let revisions = String.Table.create () in
  let pending = ref [] in
  let bytes = ref 0 in
  let flush () =
    if not (List.is_empty !pending)
    then (
      let rows = run apply [ scope; Json.to_string (`Array !pending) ] in
      if List.length rows <> List.length !pending
      then failwith "Session index changed concurrently";
      List.iter rows ~f:(function
        | [ Some path; Some rev ] -> Hashtbl.set revisions ~key:path ~data:rev
        | [ Some _; None ] -> ()
        | _ -> failwith "Invalid search update");
      pending := [];
      bytes := 0)
  in
  let queue path previous fields =
    let rev =
      match previous with
      | None -> `Null
      | Some (rev, _) -> `String rev
    in
    pending
    := `Object (("path", `String path) :: ("rev", rev) :: fields) :: !pending;
    if !bytes >= 4_000_000 || List.length !pending >= 128 then flush ()
  in
  List.iter sessions ~f:(fun (s : Session.Summary.t) ->
    Hashtbl.set current ~key:s.path ~data:s);
  Hashtbl.iter current ~f:(fun s ->
    Fiber.yield ();
    let previous = Hashtbl.find old s.path in
    let remove () = if Option.is_some previous then queue s.path previous [] in
    match stamp s, previous with
    | None, _ -> remove ()
    | Some now, Some (rev, before) when String.equal now before ->
      Hashtbl.set revisions ~key:s.path ~data:rev
    | Some now, _ ->
      (match load s with
       | None -> remove ()
       | Some session ->
         if not (Option.equal String.equal (stamp s) (Some now))
         then failwith "Session changed while indexing";
         let doc = Document.of_session ~summary:s session in
         let data = Base64.encode_exn (Document.encode doc) in
         let keys = keys doc in
         bytes := !bytes + String.length data + (10 * List.length keys);
         queue
           s.path
           previous
           [ "doc", `String data
           ; "stamp", `String now
           ; ( "keys"
             , `Array (List.map keys ~f:(fun k -> `Number (Int.to_string k))) )
           ]));
  Hashtbl.iteri old ~f:(fun ~key:path ~data ->
    if not (Hashtbl.mem current path) then queue path (Some data) []);
  flush ();
  current, revisions
;;

let protect f =
  try Ok (f ()) with
  | Eio.Cancel.Cancelled _ as exn -> raise exn
  | exn -> Or_error.of_exn exn
;;

let index ~conninfo ~scope ~sessions ~load =
  protect (fun () ->
    let _, revisions = refresh ~conninfo ~scope ~sessions ~load in
    Hashtbl.length revisions)
;;

(* Bound the number of predicates even for pasted paragraphs. Every query
   word must match, so intersecting any subset gives a safe prefilter. *)
let filters query =
  Session_search.words query
  |> List.dedup_and_sort ~compare:String.compare
  |> List.sort ~compare:(fun a b ->
    Int.compare (String.length b) (String.length a))
  |> Fn.flip List.take 4
;;

let select ~scope ~revisions words =
  let array values = "{" ^ String.concat ~sep:"," values ^ "}" in
  let params = ref [ array (Hashtbl.data revisions); scope ] in
  let bind keys =
    params := array (List.map keys ~f:Int.to_string) :: !params;
    sprintf "$%d::integer[]" (List.length !params)
  in
  let predicate w =
    let prefix = "keys && " ^ bind (candidates w) in
    let n = String.length w in
    if n < 7
    then prefix
    else (
      (* Leave a byte between two spans so even a transposition can
         disturb only one of them. The other keeps all its trigrams. *)
      let width = Int.min 10 ((n - 1) / 2) in
      let span start =
        List.init (width - 2) ~f:(fun offset ->
          let i = start + offset in
          (1 lsl 24) + triple w i (i + 1) (i + 2))
        |> bind
      in
      let left = span 0 in
      let right = span (n - width) in
      sprintf "%s AND (keys @> %s OR keys @> %s)" prefix left right)
  in
  let where = String.concat ~sep:" AND " (List.map words ~f:predicate) in
  let sql =
    sprintf
      {|SELECT path,rev,octet_length(doc)
        FROM prigh_search_v1 WHERE scope=$1 AND %s
        UNION ALL
        SELECT NULL,NULL,NULL WHERE EXISTS (
          SELECT unnest($2::bigint[]) EXCEPT
          SELECT rev FROM prigh_search_v1 WHERE scope=$1
        )|}
      where
  in
  sql, List.rev !params
;;

(* Fetch only the revisions selected above. Joining by path uses the primary
   key, and a missing row means we must fall back to the files. *)
let fetch =
  {|SELECT d.path,replace(encode(d.doc,'base64'),chr(10),'')
    FROM jsonb_to_recordset($2::jsonb) AS b(path text,rev bigint)
    JOIN prigh_search_v1 d ON d.scope=$1 AND d.path=b.path AND d.rev=b.rev|}
;;

(* Each batch is already ranked by Session_search.rank. Keep that exact order
   across batches, including the tie-breakers at the limit. *)
let compare_hits
      (current : Session.Summary.t String.Table.t)
      (a : Session_search.Hit.t)
      (b : Session_search.Hit.t)
  =
  let activity path = (Hashtbl.find_exn current path).last_activity in
  match Int.compare b.score a.score with
  | 0 ->
    (match Float.compare (activity b.path) (activity a.path) with
     | 0 -> String.compare a.path b.path
     | c -> c)
  | c -> c
;;

let search ~conninfo ~scope ~sessions ~load ~query ~limit =
  protect (fun () ->
    match filters query with
    | [] -> []
    | words ->
      let current, revisions = refresh ~conninfo ~scope ~sessions ~load in
      let sql, params = select ~scope ~revisions words in
      let run sql params =
        Pg_client.query ~conninfo ~sql ~params |> Or_error.ok_exn
      in
      let best = ref [] in
      let pending = ref [] in
      let bytes = ref 0 in
      let flush () =
        if not (List.is_empty !pending)
        then (
          let rows = run fetch [ scope; Json.to_string (`Array !pending) ] in
          if List.length rows <> List.length !pending
          then failwith "Session changed during search";
          let documents =
            List.map rows ~f:(function
              | [ Some path; Some data ] ->
                ( Hashtbl.find_exn current path
                , Document.decode (Base64.decode_exn data) )
              | _ -> failwith "Invalid search document")
          in
          let hits = Document.search documents ~query ~limit in
          best
          := List.take
               (List.merge !best hits ~compare:(compare_hits current))
               limit;
          pending := [];
          bytes := 0;
          Fiber.yield ())
      in
      run sql params
      |> List.iter ~f:(function
        | [ Some path; Some rev; Some size ] ->
          Option.iter (Hashtbl.find revisions path) ~f:(fun expected ->
            if not (String.equal rev expected)
            then failwith "Session changed during search";
            let size = Int.of_string size in
            if !bytes + size > 2_000_000 || List.length !pending >= 128
            then flush ();
            bytes := !bytes + size;
            pending
            := `Object [ "path", `String path; "rev", `String rev ] :: !pending)
        | [ None; None; None ] -> failwith "Session changed during search"
        | _ -> failwith "Invalid search result");
      flush ();
      !best)
;;
