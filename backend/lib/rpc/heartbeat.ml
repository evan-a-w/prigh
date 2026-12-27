open! Core
open! Import

let now clock =
  Int64.to_float (Mtime.to_uint64_ns (Eio.Time.Mono.now clock)) /. 1e9
;;

(* A late timer can run before the reader drains messages already queued in
   the kernel. Give it one turn with time for a reply, even if that next
   timer is late too. *)
let recheck ~interval ~elapsed ~checking ~log =
  let lag = elapsed -. interval in
  if checking || Float.(lag < Float.min 1. (interval /. 2.))
  then false
  else (
    log
      (sprintf "heartbeat check ran %.3fs late, rechecking in %gs" lag interval);
    true)
;;
