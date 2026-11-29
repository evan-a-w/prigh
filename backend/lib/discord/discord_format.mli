open! Core
open! Import

(** Formatting, chunking, mention stripping, and command parsing for the
    Discord bot. *)

module Command : sig
  type t =
    | New of string option
    | Model of string option
    | Engine of string option
    | Thinking of string option
    | Host of string option
    | Abort
    | Status
    | Help
  [@@deriving sexp_of, equal]
end

(** Splits [text] into chunks of at most [max_len] bytes (default 2000,
    Discord's message limit), preferring paragraph/line/word boundaries and
    closing + reopening triple-backtick code fences across splits. *)
val chunk_message : ?max_len:int -> string -> string list

(** If [text] contains [<@bot_id>] or [<@!bot_id>], removes all occurrences
    of those mentions and strips surrounding whitespace. *)
val strip_mention : bot_id:string -> string -> string option

(** Cleans and truncates a prompt into a Discord thread title (default max
    60 chars, non-empty fallback ["prigh session"]). *)
val thread_name_of_prompt : ?max_len:int -> string -> string

(** Parses a slash-style bot command (e.g. ["/new"], ["/model opus"],
    ["/stop"]). Returns [None] for normal prompts. *)
val parse_command : string -> Command.t option

(** Parses a user's reply to an approval prompt: ["yes"]/["y"]/["allow"] ->
    [Some true], ["no"]/["n"]/["deny"] -> [Some false], else [None]. *)
val parse_approval_reply : string -> bool option

(** Formats a model's engine/origin tag (["@ native"], ["@ bridge"], or
    ["@ host"]). *)
val format_model_origin : provider:string -> string

(** Short help text for [/help]. *)
val help_text : string
