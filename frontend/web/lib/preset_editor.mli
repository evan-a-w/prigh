open! Core
open! Import
module P = Model_preset

type t =
  { draft : P.t option
  ; replacing : string option
  ; catalogue : bool
  ; query : string
  ; mode : Engine_mode.t option
  }
[@@deriving sexp_of, equal]

val builtin : P.t -> bool
val shipped : P.t list
val retired : string list
val restore : Json.t option -> P.t list * string list
val encode : P.t list -> string list -> Json.t
val find : P.t list -> string -> P.t option
val favourites : P.t list -> string list -> string list
val model : Llm.t list -> string -> Llm.t option
val effort : Llm.t option -> P.t -> string option
val maker : Llm.t -> string
val engine : Llm.t -> string
val provider : string -> string
val engine_name : string -> string

module Catalogue : sig
  type t =
    | Loading
    | Probing_host
    | Loaded
    | Failed
  [@@deriving sexp_of, equal]
end

val loading : string
val failed : string
val login_required : Auth_status.t list -> string -> Auth_status.t option
val placeholder : Llm.t -> bool

val problem
  :  catalogue:Catalogue.t
  -> models:Llm.t list
  -> auth:Auth_status.t list
  -> deployed:Deployed_engines.t option
  -> adapters:Adapters_page.t
  -> state:State.t option
  -> string
  -> Llm.t option
  -> string option

val create : P.t option -> t
val from_model : Llm.t -> P.t
val save : P.t list -> P.t -> P.t list * P.t
val choose : t -> Llm.t -> t
val visible : t -> Llm.t list -> Llm.t list
