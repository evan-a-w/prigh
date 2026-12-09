open! Core
open! Import

(** What a harness writes on its stderr when it exits for want of a login,
    in its own words: Claude Code, Codex and ACP agents have no exit code or
    frame for it before their handshake, so this is the one place prigh
    reads a third-party CLI's free text to tell what went wrong. Each
    harness lists its own phrases, as tight as it prints them. *)

type t [@@deriving sexp_of, equal]

(** Phrases matched case-insensitively, each as a whole substring. *)
val create : string list -> t

(** Says nothing about a login: what a host prints, not a harness. *)
val none : t

(** Whether [stderr] has one of the phrases. *)
val said : t -> string -> bool
