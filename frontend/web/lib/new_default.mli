open! Core
open! Import

(** A default new sessions start with, as the settings page's "Sessions"
    section changes it: each is a field of the backend's config, saved with
    [set_config]'s [defaults_only] so that no open session changes. *)

type t =
  | Preset of Model_preset.t
  | Model of string option (** a model key; [None]: the backend picks *)
  | Thinking of string option (** a level; [None]: the built-in, [on] *)
  | Mode of Default_mode.t (** an approval mode *)
  | Host of string option (** a host's id; [None]: where you are *)
  | Dir of string option (** [None]: where the host's sessions start *)
  | Fallback of string list (** model keys, in order *)
  | Budget of float option (** dollars; [None]: no budget *)
[@@deriving sexp_of, equal]

(** The built-in mode new sessions start in when none is set. *)
val builtin_mode : Default_mode.t

(** Label and detail for a new session's reasoning setting. *)
val thinking_choice : Llm.t list -> Config.t option -> string -> string * string

(** The built-in thinking level. *)
val builtin_thinking : string

(** The budget, in dollars, switching it on sets when none was set before. *)
val budget_usd : float

(** [config] with [t] applied, and the fields [set_config] sends. *)
val apply : t -> Config.t -> Config.t * string list

(** The pickers the section opens. *)
module Picker : sig
  type t =
    | Model (** the default model *)
    | Fallback (** a model to add to the fallback chain *)
    | Host (** the default tool host *)
    | Thinking (** the default thinking level (the control centre) *)
    | Mode (** the default mode (the control centre) *)
  [@@deriving sexp_of, equal]
end

val selected
  :  Model_preset.t list
  -> Llm.t list
  -> Config.t
  -> Model_preset.t option

val label : Model_preset.t list -> Llm.t list -> Config.t -> string
val lab : Llm.t list -> Model_preset.t -> string
