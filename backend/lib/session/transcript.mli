open! Core
open! Import

(** The session recording an agent's conversation, as its tools see it
    ({!Session.transcript}): [subagent]'s [fork] copies its [messages] and
    points to where they are read back. *)

type t =
  { messages : unit -> Message.t list
  ; read_back : unit -> Read_back.t option
    (** [None]: a temporary session, which cannot be read back *)
  }
