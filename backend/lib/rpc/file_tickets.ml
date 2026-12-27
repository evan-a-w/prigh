open! Core
open! Import

module Kind = struct
  type t =
    | Download of { path : string }
    | Inline of
        { path : string
        ; mime : string
        }
    | Archive of { path : string }
    | Upload of
        { path : string
        ; conflict : File_ops.Conflict.t
        ; size : int
        ; make_dir : bool
        }
  [@@deriving sexp_of]
end

module Ticket = struct
  type t =
    { agent : Agent.t
    ; kind : Kind.t
    ; expires : float
    }
end

let lifetime = 300.
let tickets : Ticket.t String.Table.t = String.Table.create ()
let clock () = Core_unix.gettimeofday ()

let expire now =
  Hashtbl.filter_inplace tickets ~f:(fun (t : Ticket.t) ->
    Float.(t.expires > now))
;;

let watch_expiry ~sw ~sleep ?(now = clock) () =
  Eio.Fiber.fork_daemon ~sw (fun () ->
    let rec loop () =
      sleep 30.;
      expire (now ());
      loop ()
    in
    loop ())
;;

let issue ?(now = clock ()) agent kind =
  expire now;
  let id = Pkce.random_hex 16 in
  Hashtbl.set tickets ~key:id ~data:{ agent; kind; expires = now +. lifetime };
  id
;;

let is_upload : Kind.t -> bool = function
  | Upload _ -> true
  | Download _ | Inline _ | Archive _ -> false
;;

let take ?(now = clock ()) ~upload id =
  expire now;
  match Hashtbl.find tickets id with
  | None -> Error `Expired
  | Some ticket when Bool.( <> ) (is_upload ticket.kind) upload ->
    Error `Wrong_endpoint
  | Some ticket ->
    (match ticket.kind with
     | Inline _ -> ()
     | Download _ | Archive _ | Upload _ -> Hashtbl.remove tickets id);
    Ok ticket
;;

let url (kind : Kind.t) id =
  match kind with
  | Upload _ -> "/files/upload?ticket=" ^ id
  | Download _ | Inline _ | Archive _ -> "/files/download?ticket=" ^ id
;;
