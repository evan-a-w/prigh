open! Core
open! Import

(** Where messages are read back with the [sessions] tool: [session] as it
    was at entry [at] ([read]'s [at]), so their indices stay right whatever
    it compacts, trims or rewinds later. Its first [messages] are readable. *)

type t =
  { session : string
  ; at : string
  ; messages : int
  }
[@@deriving sexp_of, equal]

val readable : t -> int -> bool

(** A session's messages as [read] indexes them at entry [at], taken when a
    fork copies the conversation. *)
module Fork_point : sig
  type t =
    { session : string
    ; at : string
    ; indexed : Message.t list
    }
end

(** Where a fork's [copied] messages are read back: as many of them as match
    the fork point's, from the first. A copy that differs (its system
    prompt's turns, a compaction summary in place of what it covers) is
    readable up to where it starts to differ, not by position. *)
val of_fork_point : Fork_point.t -> copied:Message.t list -> t
