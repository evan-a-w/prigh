open! Core
open! Import

type t =
  { approval : P.Approval_mode.t
  ; plan : bool
  }
[@@deriving sexp_of, equal]

val of_state : P.State.t -> t
val cycle : ?plan:bool -> t -> t
val label : t -> string
val choices : ?plan:bool -> current:t -> unit -> t list

(** What [/mode NAME] means, as from [current]; [None] for an unknown name. *)
val of_name : current:t -> string -> t option

val title : t -> string

(** How the user leaves plan mode (the model cannot): ["/plan off or
    Alt+M"]. *)
val leave : string

val describe : t -> string

(** [set_mode]'s parameters. *)
val params : t -> (string * P.Json.t) list

val names : string list
