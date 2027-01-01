open! Core
open! Import

(** [/compaction] shows the session threshold and summary settings.
    [/compaction model MODEL|off] selects the summariser or returns to
    the conversation's model. [/compaction mask on|off] controls observation
    masking. *)

module Action : sig
  type t =
    | Show
    | Set_model of string option (** [compaction_model] *)
    | Set_mask of bool (** [mask_observations] *)
    | Error of string (** what was wrong, with the usage *)
  [@@deriving sexp_of, equal]
end

val usage : string
val parse : string -> Action.t

(** [set_config]'s fields for [Set_model] and [Set_mask]. *)
val fields : Action.t -> (string * P.Json.t) list

(** [{config with ...}] for [Set_model] and [Set_mask]. *)
val apply : Action.t -> P.Config.t -> P.Config.t

(** Describe the session threshold, summary model and observation masking. *)
val summary : state:P.State.t option -> P.Config.t -> string

(** Compaction percentage for a known context window. *)
val threshold : P.Config.t option -> P.State.t -> float

(** What [rest] (all that follows [/compaction ], without leading blanks)
    completes, like {!Remind_command.complete}: the subcommands, [off], or
    [models] (their keys) after [model], [on] and [off] after [mask]. *)
val complete
  :  models:P.Model.t list
  -> string
  -> (int * (string * string) list) option
