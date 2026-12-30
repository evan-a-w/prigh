open! Core
open Js_of_ocaml

(** The few browser facilities the platform needs; only callable in a page. *)

val get_item : string -> string option
val set_item : string -> string -> unit
val remove_item : string -> unit
val query_param : string -> string option

(** [ws(s)://<this page's host>/ws]. *)
val same_origin_ws_url : unit -> string

(** Puts [text] on the clipboard: with the Clipboard API where the page has it
    (a secure context), else (or when it refuses) by selecting it out of sight
    and [execCommand "copy"], leaving the focus and the selection as they
    were. Determined: whether it is there. *)
val copy_to_clipboard : string -> bool Async_kernel.Deferred.t

(** Whether the page is a secure context (https or loopback): the clipboard,
    service worker and notifications need one. *)
val secure_context : unit -> bool

(** Runs [f] once the DOM has been patched for the state changes made so far,
    in the same frame, before the browser paints it. *)
val after_render : (unit -> unit) -> unit

(** Runs what [after_render] holds: the page calls it after each render. *)
val rendered : unit -> unit

(** Runs [f] whenever the window or visible viewport resizes or moves. *)
val on_viewport_change : (unit -> unit) -> unit

(** The visual viewport's height (what the user sees, over the on-screen
    keyboard), if the browser has one. *)
val visual_height : unit -> float option

(** The visual viewport's [(height, offsetTop)], if the browser has one. *)
val visual_viewport : unit -> (float * float) option

(** Coerces an event target (which may be a [Text] node on Safari) to its
    element, or its [parentElement] when not an element. *)
val element_of : Dom_html.element Js.t -> Dom_html.element Js.t option

(** [el.closest(selector)], safely handling non-Element [Text] node targets. *)
val closest : Dom_html.element Js.t -> string -> Dom_html.element Js.t option

val href_with_backend
  :  pathname:string
  -> search:string
  -> backend:string
  -> string

(** [search] with [name] set to [value] (replacing any previous value). *)
val with_query_param : search:string -> string -> string -> string

(** [search] without [name] (["?a=1&b=2"], or [""] when nothing is left). *)
val without_query_param : search:string -> string -> string

(** Loads this page again without the query parameter [name]. *)
val reload_without_query_param : string -> unit

(** Updates a query parameter without reloading. Push a history entry only
    when requested and the URL changes. *)
val set_query_param : push:bool -> string -> string -> unit

(** The page's URL fragment ([location.hash], with its [#]). *)
val hash : unit -> string

(** Removes the fragment from the page's URL without a reload or a history
    entry. *)
val clear_hash : unit -> unit

(** Replaces the page with [url] (no history entry). *)
val navigate : string -> unit

(** [POST]s [body] to [url] and calls [f] with the answer's body when its
    status is 200, else with [None]. *)
val post
  :  content_type:string
  -> url:string
  -> body:string
  -> f:(string option -> unit)
  -> unit

val set_app_html : string -> unit
val input_value : string -> string

(** [POST]s [body] to [url] and calls [f] with the answer's status (0 when
    there was none) and body. *)
val post_status
  :  content_type:string
  -> url:string
  -> body:string
  -> f:(status:int -> body:string -> unit)
  -> unit

(** Navigates the page by submitting a form of [fields] to [url] with
    [POST]. *)
val submit_form : url:string -> fields:(string * string) list -> unit

(** [location.host]. *)
val host : unit -> string
