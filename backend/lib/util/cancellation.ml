open! Core
open! Import

type t =
  { promise : unit Promise.t
  ; resolver : unit Promise.u
  ; parent : t option
  }

let create () =
  let promise, resolver = Promise.create () in
  { promise; resolver; parent = None }
;;

let child parent = { (create ()) with parent = Some parent }
let never = create ()

let rec is_cancelled t =
  Promise.is_resolved t.promise || Option.exists t.parent ~f:is_cancelled
;;

let cancel t = if not (is_cancelled t) then Promise.resolve t.resolver ()

let rec await t =
  match t.parent with
  | None -> Promise.await t.promise
  | Some parent ->
    Fiber.first (fun () -> Promise.await t.promise) (fun () -> await parent)
;;

let protect t ~f =
  if is_cancelled t
  then None
  else
    Fiber.first
      (fun () -> Some (f ()))
      (fun () ->
         await t;
         None)
;;

let either a b ~f =
  let t = create () in
  if is_cancelled a || is_cancelled b then cancel t;
  Fiber.first
    (fun () -> f t)
    (fun () ->
       Fiber.first (fun () -> await a) (fun () -> await b);
       cancel t;
       Fiber.await_cancel ())
;;
