open! Core
open! Import

val now : _ Eio.Time.Mono.t -> float

(** On timeout, allow one extra interval if the scheduler was late. *)
val recheck
  :  interval:float
  -> elapsed:float
  -> checking:bool
  -> log:(string -> unit)
  -> bool
