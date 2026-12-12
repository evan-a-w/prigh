open! Core
open! Import

module Key = struct
  type t =
    { host : string
    ; login : string option
    ; adapter : string
    }
  [@@deriving sexp, compare, hash]
end

module Entry = struct
  type t =
    { catalog : Adapter.Catalog.t
    ; at : float
    }
end

type t =
  { now : unit -> float
  ; entries : (Key.t, Entry.t) Hashtbl.t
  ; asking : (Key.t, unit Promise.t) Hashtbl.t
  ; failed : (Key.t, float * Adapter.Start_error.t) Hashtbl.t
  }

let create ~now () =
  { now
  ; entries = Hashtbl.create (module Key)
  ; asking = Hashtbl.create (module Key)
  ; failed = Hashtbl.create (module Key)
  }
;;

let find t ~host ~login adapter =
  Hashtbl.find t.entries { Key.host; login; adapter }
  |> Option.map ~f:(fun (e : Entry.t) -> e.catalog)
;;

let age t ~host ~login adapter =
  Hashtbl.find t.entries { Key.host; login; adapter }
  |> Option.map ~f:(fun (e : Entry.t) -> t.now () -. e.at)
;;

let retry_after = 60.

let asking t ~host ~login adapter =
  Hashtbl.mem t.asking { Key.host; login; adapter }
;;

let refresh ?(force = false) t ~sw ~host ~login adapter ~max_age ~fetch ~on_done
  =
  let key = { Key.host; login; adapter } in
  let fresh =
    Option.exists (age t ~host ~login adapter) ~f:(fun age ->
      Float.( < ) age max_age)
  in
  let failed_lately =
    Option.exists (Hashtbl.find t.failed key) ~f:(fun (at, _) ->
      Float.( < ) (t.now () -. at) retry_after)
  in
  if not (((fresh || failed_lately) && not force) || Hashtbl.mem t.asking key)
  then (
    let done_, resolve = Promise.create () in
    Hashtbl.set t.asking ~key ~data:done_;
    Fiber.fork ~sw (fun () ->
      let result =
        match fetch () with
        | result -> result
        | exception exn -> Error (Adapter.Start_error.Failed (Error.of_exn exn))
      in
      Hashtbl.remove t.asking key;
      match result with
      | Ok (catalog : Adapter.Catalog.t) ->
        Hashtbl.remove t.failed key;
        (* A harness that listed nothing keeps what it listed before. *)
        let catalog =
          match catalog.models, find t ~host ~login adapter with
          | [], Some old -> { catalog with models = old.models }
          | _ -> catalog
        in
        Hashtbl.set t.entries ~key ~data:{ catalog; at = t.now () };
        Promise.resolve resolve ();
        on_done ()
      | Error e ->
        Hashtbl.set t.failed ~key ~data:(t.now (), e);
        Promise.resolve resolve ();
        on_done ()))
;;

let record t ~host ~login adapter result =
  let key = { Key.host; login; adapter } in
  match result with
  | Ok (catalog : Adapter.Catalog.t) ->
    Hashtbl.remove t.failed key;
    let catalog =
      match catalog.models, find t ~host ~login adapter with
      | [], Some old -> { catalog with models = old.models }
      | _ -> catalog
    in
    Hashtbl.set t.entries ~key ~data:{ catalog; at = t.now () }
  | Error e -> Hashtbl.set t.failed ~key ~data:(t.now (), e)
;;

let failure t ~host ~login adapter =
  Option.map (Hashtbl.find t.failed { Key.host; login; adapter }) ~f:snd
;;

let await t ~host ~login adapter =
  Option.iter
    (Hashtbl.find t.asking { Key.host; login; adapter })
    ~f:Promise.await
;;
