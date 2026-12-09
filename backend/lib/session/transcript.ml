open! Core
open! Import

type t =
  { messages : unit -> Message.t list
  ; read_back : unit -> Read_back.t option
  }
