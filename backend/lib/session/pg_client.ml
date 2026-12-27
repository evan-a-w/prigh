open! Core

type connection

external connect : string -> connection = "prigh_pg_connect"
external close : connection -> unit = "prigh_pg_close"

external execute
  :  connection
  -> string
  -> string array
  -> string option list list
  = "prigh_pg_execute"

let pool = Eio.Pool.create 4 (fun () -> ref None)

let query ~conninfo ~sql ~params =
  let has_nul s = String.contains s '\000' in
  if has_nul conninfo || has_nul sql || List.exists params ~f:has_nul
  then Or_error.error_string "PostgreSQL text cannot contain NUL bytes"
  else
    Eio.Pool.use pool (fun slot ->
      Eio.Cancel.protect (fun () ->
        Eio_unix.run_in_systhread (fun () ->
          try
            let conn =
              match !slot with
              | Some (key, conn) when String.equal key conninfo -> conn
              | previous ->
                Option.iter previous ~f:(fun (_, conn) -> close conn);
                slot := None;
                let conn = connect conninfo in
                slot := Some (conninfo, conn);
                conn
            in
            Ok (execute conn sql (Array.of_list params))
          with
          | Failure message ->
            Option.iter !slot ~f:(fun (_, conn) -> close conn);
            slot := None;
            Or_error.error_string message)))
;;
