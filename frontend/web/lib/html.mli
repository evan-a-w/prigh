open! Core
open! Import

(** Small DOM helpers shared by the views. *)

val div : ?cls:string -> ?attrs:Attr.t list -> Node.t list -> Node.t
val span : ?cls:string -> ?attrs:Attr.t list -> string -> Node.t
val classes : string list -> (string * bool) list -> Attr.t

(** [title] is the tooltip: the hint (its key, its command, more words).
    The accessible name is its text, or [label] (what it does) for a button
    with only an icon. *)
(** Without [variant] and [size], the class [btn] and [cls], whose role
    words (primary, danger, ghost, icon, small) style.css draws as loon's
    Button; with either, loon's Button classes ([Loon.Button.classes]) after
    [cls], which then holds only hook names and placement utilities. *)
val button
  :  ?cls:string
  -> ?variant:Loon.Button.Variant.t
  -> ?size:Loon.Button.Size.t
  -> ?title:string
  -> ?label:string
  -> ?disabled:bool
  -> ?attrs:Attr.t list
  -> on_click:unit Effect.t
  -> Node.t list
  -> Node.t

(** The sodium lamp that glows wherever work is in progress (a running
    session, tool, agent or request); [title] says what works. *)
val lamp : ?title:string -> unit -> Node.t

(** A checkbox's box (a radio button's circle with [radio]), for rows that
    say their state with [aria-checked] or [aria-selected]. *)
val check : ?radio:bool -> bool -> Node.t

module Icon : sig
  type t =
    | Menu
    | Sidebar
    | Plus
    | Search
    | Trash
    | Pencil
    | Close
    | Send
    | Stop
    | Chevron
    | Arrow_down
    | Brain
    | Folder
    | Branch
    | Logout
    | Undo
    | External
    | Key
    | Server
    | Server_off
    | Help
    | Bot
    | Back
    | Locate
    | User
    | Users
    | User_plus
    | Copy
    | Check
    | List_checks
    | Terminal
    | Restart
    | Target
    | Clock
    | Archive
    | Unarchive
    | Pin
    | Pin_off
    | Bell
    | Bell_off
    | Shield
    | Message
    | Gear
    | Cross
    | Dash
    | Square
    | Warning
    | Next
    | Ring
    | Toc
    | Repo
    | Branch_plus
    | More
    | Fork
    | Pull_request
    | Review
    | Filter
    | Scissors
    | Palette
    | Package
    | Book
    | Image
    | Paperclip
    | Eraser
    | Zoom_in
    | Zoom_out
    | Fit
    | Download
    | Prev
    | Lines (** the transcript's verbosity *)
    | Ghost (** a dashed circle: a temporary session *)
    | Keep (** a ticked circle: keeping a temporary session *)
    | Clipboard (** Paste *)
    | Plug (** MCP servers *)
    | Gauge (** usage limits *)
    | Star (** a favourite (filled by the style sheet when it is one) *)
    | Openai
    | Anthropic
    | Deepseek
    | Monitor (** a tool host *)
    | Square_pen (** a new session *)
    | Activity (** the session card *)
    | Panel_bottom (** the terminal *)
    | Usage (** a bar chart: usage and cost *)
    | Gemini
    | Openrouter
    | Ollama
    | Xai
    | Mistral
    | Groq
    | Qwen
    | Moonshot (** the providers' logos, filled *)
    | File_text (** read *)
    | File_pen (** write, edit *)
    | Folder_search (** ls, find *)
    | Text_search (** grep *)
    | Globe (** the web *)

  (** An inline SVG; tests show [<icon name>]. *)
  val view : ?cls:string -> t -> Node.t

  (** The same SVG as markup, for the page's own DOM (the image viewer). *)
  val svg : ?cls:string -> t -> string
end

val icon : ?cls:string -> Icon.t -> Node.t

(** How something stands or ended (done, failed, stopped, ...), in front of
    its line: [icon] in a square box to centre on the line's first row,
    coloured by [cls] ([done], [failed], [stopped], [now]). [label] says it
    in words (to screen readers, and as its tooltip); without one it is
    hidden from screen readers, for lines that say it themselves. *)
val mark : ?cls:string -> ?label:string -> Icon.t -> Node.t

(** The caret of the [<textarea>] or [<input>] an input event came from. *)
val caret : Js_of_ocaml.Dom_html.event Js_of_ocaml.Js.t -> int option

(** Under a dialog the page is inert: Tab and clicks cannot reach it, so the
    dialog owns the keyboard until it closes. *)
val inert : Node.t -> Node.t
