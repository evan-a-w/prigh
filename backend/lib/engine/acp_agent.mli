open! Core
open! Import

(** What one ACP agent does its own way, beyond the protocol. *)
module Quirks : sig
  (** How to read the [usage] a [session/prompt] answer carries (ACP leaves
      what its counts mean open). *)
  module Prompt_usage : sig
    type t =
      | Ignored (** unproven: the agent's [usage_update]s are enough *)
      | Gemini
      (** Antigravity's: [inputTokens] leaves out [cachedReadTokens], and
          [outputTokens] already counts [thoughtTokens] *)
    [@@deriving sexp_of, equal]
  end

  (** How a message reaches a turn that is running. *)
  module Steer : sig
    type t =
      | Between_turns (** it waits for the turn to end *)
      | Prompt
      (** Antigravity's: another [session/prompt] while one runs; the
          running one ends [end_turn] and the new one carries the turn on *)
      | Xai_interject
      (** Grok's [_x.ai/interject]: the model reads it at its next step,
          the running tool finishing first *)
    [@@deriving sexp_of, equal]
  end

  type t =
    { login : string option
      (** the command that logs it in, run on the tool host *)
    ; login_file : string option
      (** a file whose presence (never its contents) suggests it is logged
          in, [~] the host's home: Antigravity's token file, which it
          keeps only when the keyring is out of reach *)
    ; min_version : string option
      (** the oldest version in which [command] speaks ACP *)
    ; prompt_usage : Prompt_usage.t
    ; steer : Steer.t
    ; xai_extensions : bool
      (** Grok's [x.ai/*] requests and notifications (questions, plans,
          background tasks) *)
    ; logged_out : Login_phrases.t
      (** what it says on its stderr when it exits for want of a login *)
    ; compact_command : string option
      (** the command (without [/]) that compacts its context, when it always
          has one, also before it lists its commands, taking no instructions
          even if it says it takes input: Antigravity's [compact], which
          answers a message after it as a prompt *)
    ; in_band_errors : string list
      (** how a reply starts (after a warning sign) that reports the turn
          failed, though the agent ends it as done ([end_turn]):
          Antigravity's executor errors *)
    ; lost_login_errors : string list
      (** what a failed turn's error says (any of them) when the process
          lost the use of its login: Antigravity's on an expired token *)
    ; lost_model_errors : string list
      (** what a failed turn's error says when the process does not know
          its model: lost with its login (Antigravity's model list,
          refreshed on an expired token, empties) if the model was one it
          listed or its token is due, else the model is unknown *)
    }
  [@@deriving sexp_of, equal]

  (** An agent prigh knows nothing particular about. *)
  val none : t

  (** What a reply's text is, as far as [in_band_errors] go. *)
  module Reply_text : sig
    type t =
      | Reply
      | Maybe_error (** the start of one: more text may make it one *)
      | Error of string (** one, stripped *)
    [@@deriving sexp_of, equal]
  end

  val reply_text : t -> string -> Reply_text.t

  (** Whether a failed turn's [message] says the process lost its login
      ([lost_login_errors]). *)
  val lost_login : t -> message:string -> bool

  (** Whether a failed turn's [message] says the process does not know its
      model ([lost_model_errors]). *)
  val lost_models : t -> message:string -> bool
end

(** An ACP agent the composer can drive ([acp:<name>]): the command that
    starts it speaking ACP on its stdio. *)
type t =
  { name : string (** as in [acp:<name>] *)
  ; display_name : string
  ; command : string list (** program and arguments, never empty *)
  ; quirks : Quirks.t
  }
[@@deriving sexp_of, equal]

(** The agents prigh knows how to start: [opencode] ([opencode acp]),
    [antigravity] ([agy acp]), [grok] ([grok agent stdio]), [gemini]
    ([gemini --experimental-acp]) and [goose] ([goose acp]). *)
val known : t list

val find_known : string -> t option

(** A [command args] or [name=command args] spec (from [-adapters acp:...]):
    the command is split on whitespace. Without [name=], the agent's name is
    inferred from the basename of the command's executable. With [name=], a
    known agent's name keeps its display name and quirks. *)
val of_spec : string -> t Or_error.t

(** Whether [version] (as [--version] prints it: ["1.2.3"]) is older than
    [than]; [false] when either is not dotted numbers. *)
val older : string -> than:string -> bool

(** What to do when the agent exited before starting, saying [stderr]: to
    update it, when it did not know the command that starts ACP and has a
    minimum version. *)
val start_hint : t -> stderr:string -> string option
