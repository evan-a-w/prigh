open! Core
open! Import

(** Why a tool call was refused before it ran ({!Tool.approver}): what the
    model is told, and what an external harness's permission request is
    answered with. *)

type t =
  | Cancelled (** the call's turn was cancelled while it waited *)
  | Denied of string option (** by the user, with their reason if any *)
  | Refused of string
  (** by prigh itself (a rule, plan or chat mode, computer use's consent):
      the text tells the model why and what to do *)
[@@deriving sexp_of, equal]

(** ["[cancelled]"], ["[denied by user]"], ["[denied by user] Their reason:
    ..."], or the refusal's own text. *)
val text : t -> string

(** The error result the model sees: {!text}. *)
val to_result : t -> Tool_result.t
