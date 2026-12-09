open! Core
open! Import

type t =
  { messages : unit -> Message.t list
  ; fork_point : unit -> Read_back.Fork_point.t option
  }
