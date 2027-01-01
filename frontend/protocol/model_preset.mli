open! Core

type t =
  { id : string
  ; name : string
  ; model : string
  ; thinking : string
  ; compaction : int option
  ; access : string option
  }
[@@deriving sexp_of, equal]

(** The [builtin:] namespace identifies read-only shipped presets.
    [model] is the full catalogue key including the adapter. [compaction]
    sets automatic compaction at 1–100 percent of the window (default 80%).
    [thinking = "default"] follows the model's effective default.
    Absent [access] leaves the session's approval mode alone. *)
val defaults : t list

(** Former defaults for Show more. Keep their original ids here.
    The ids in both lists must be unique. *)
val previous : t list

(** Exact catalogue key, or a unique matching display name on the
    Antigravity Bridge for a shipped Gemini preset. *)
val resolve_model : Model.t list -> string -> Model.t option

(** Supported live or documented catalogue default, falling back to medium,
    then the first supported effort, then off if it is the only choice. *)
val effective_default : Model.t -> string option

val to_json : t -> Json.t
val of_json : Json.t -> t option
