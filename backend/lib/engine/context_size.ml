open! Core
open! Import

type t =
  { tokens : int option
  ; window : int option
  }
[@@deriving sexp_of, equal]

let unknown = { tokens = None; window = None }

let usage t ~context_tokens ~context_window =
  { tokens = Option.first_some context_tokens t.tokens
  ; window = Option.first_some context_window t.window
  }
;;

let compacted t ~tokens_after = { t with tokens = tokens_after }

module Turn = struct
  type t =
    | Ran
    | Compaction of { succeeded : bool }
end

let end_turn ~before ~during ~last_input (turn : Turn.t) ~estimate =
  let tokens =
    match during.tokens, last_input, turn with
    | (Some _ as tokens), _, _ -> tokens
    | None, Some input, Ran -> Some (Int.min input (estimate ()))
    | None, None, Ran | None, _, Compaction { succeeded = true } ->
      Some (estimate ())
    | None, _, Compaction { succeeded = false } -> before.tokens
  in
  { tokens; window = Option.first_some during.window before.window }
;;

let after_compaction ~during ~last_input (turn : Turn.t) =
  match during.tokens, last_input, turn with
  | (Some _ as tokens), _, _ -> tokens
  | None, (Some _ as input), Ran -> input
  | None, _, (Ran | Compaction _) -> None
;;

let tokens t ~session = Option.first_some t.tokens (session ())
