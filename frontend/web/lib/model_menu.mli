open! Core
open! Import

(** The model chip's menu beyond its list ([Dialog.Popover] holds the list's
    filter and highlight): which provider's models it shows (or the
    favourites), whether all of them, and whether the access menu or preset editor
    is open. Also what the menu offers, and in which order. *)

module Tab : sig
  type t =
    | Favourites
    | Provider of string
  [@@deriving sexp_of, equal]
end

type t =
  { tab : Tab.t
  ; more : bool
  ; access_open : bool
  ; editor : Preset_editor.t option
  }
[@@deriving sexp_of, equal]

val init : t
val available : auth:Auth_status.t list -> Llm.t -> bool

(** The models to choose from: of providers that are signed in
    (every provider while the backend has not said which are), and
    [current] whatever it is. In the backend's order. *)
val offered
  :  Llm.t list
  -> auth:Auth_status.t list
  -> current:string option
  -> Llm.t list

(** Newest first: by the version in the name ("GPT-6.2 Sol": 6.2), those
    without one last; equal versions keep their order. A CLI's models (its
    provider has a [default]) keep the order it gave. *)
val newest_first : Llm.t list -> Llm.t list

val project
  :  Llm.t list
  -> presets:Model_preset.t list
  -> current:string option
  -> favourites:string list
  -> Llm.t list

val tabs : Llm.t list -> Tab.t list
val opening : Llm.t list -> current:string option -> t

(** The rows of the tab (favourites in the order they were starred, a
    provider's active presets, plus predecessors if [more]), and how many
    "Show more" adds; the [current] model is always among them. *)
val rows
  :  ?current:string
  -> previous:string list
  -> t
  -> Llm.t list
  -> favourites:string list
  -> Llm.t list * int

(** The next tab along the rail, wrapping. *)
val step : t -> Llm.t list -> int -> t

val set_tab : t -> Tab.t -> t

(** Short for the composer's chip: a maker's name goes ("GPT-6.2 Sol" is
    "6.2 Sol", "Claude Opus 5.5" "Opus 5.5"); others stay whole ("GPT-OSS
    120B (Medium)", "Gemini 3.8 Flash"). *)
val short_name : string -> string
