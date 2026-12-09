open! Core
open! Import

(** The session recording an agent's conversation, as its tools see it
    ({!Session.transcript}): [subagent]'s [fork] copies its [messages] and
    points to where they are read back. *)

type t =
  { messages : unit -> Message.t list
  ; fork_point : unit -> Read_back.Fork_point.t option
    (** where its messages are read back now; [None]: a temporary session,
        which cannot be read back *)
  }
