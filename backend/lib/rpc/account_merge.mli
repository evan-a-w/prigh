open! Core

(** Storage only. Callers authorise both namespaces, confirm the direction
    with the operator, and exclude all writers during [recover] and [apply].
    Run [recover] before constructing servers and fail closed on error. *)
module Summary : sig
  type t =
    { sessions : int
    ; settings : int (** number of settings files processed *)
    ; confirmation : string (** opaque backend-only preview token *)
    }
end

val exclusions : string list

(** Read-only. A changed inventory invalidates the preview. *)
val preview
  :  home:string
  -> source:string
  -> target:string
  -> Summary.t Or_error.t

(** Returns the private backup directory. Replaying a committed confirmation
    returns its original receipt without touching either account. *)
val apply
  :  home:string
  -> source:string
  -> target:string
  -> confirmation:string
  -> string Or_error.t

val recover : home:string -> unit Or_error.t
