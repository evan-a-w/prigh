open! Core
open! Import

(** A tool call sent to a tool host that went silent (hung, or lost the
    call) does not hold its caller past what the call may take: [bash] its
    timeout and a grace ({!Tool_bash.host_deadline}). Other tools have no
    deadline. *)

module Outcome : sig
  type 'a t =
    | Answer of 'a
    | Silent of float (** no answer after this many seconds *)
end

(** [await ~sleep ~name ~arguments answer] is [answer ()], or [Silent] once
    [sleep] (seconds) of the deadline returns first. *)
val await
  :  sleep:(float -> unit)
  -> name:string
  -> arguments:Json.t
  -> (unit -> 'a)
  -> 'a Outcome.t

(** The result of a call whose host stayed [Silent] this long. *)
val silent_result : host_name:string -> float -> Tool_result.t
