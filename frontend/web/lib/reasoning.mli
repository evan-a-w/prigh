open! Core
open! Import

(** The model menu's Reasoning column and the model chip's level: the
    thinking settings a model takes, as words. *)

module Row : sig
  type t =
    { id : string (** what [set_thinking] takes *)
    ; label : string
    ; default : bool (** the known provider default *)
    ; current : bool
    }
  [@@deriving sexp_of, equal]
end

(** ["xhigh"] is ["Extra High"], ["default"] ["Default"]. *)
val level_label : string -> string

(** Only concrete levels. The check tracks actual effort independently. *)
val known_default : Llm.t -> string option

val rows : Llm.t -> current:string -> Row.t list

(** The level the chip shows ([None]: the model does not think): the
    provider's own level for ["default"] when known. *)
val chip_label : Llm.t -> current:string -> string option
