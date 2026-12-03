open! Core
open! Import

(** Minimal JSON-RPC client for connecting to any prigh backend over
    {!Backend_socket} (TCP JSON-lines or WebSocket). *)

module State : sig
  type t =
    { session_id : string
    ; session_path : string
    ; model_key : string
    ; model_name : string
    ; thinking : string
    ; engine : string
    ; adapter : string option
    ; active_host : string
    ; active_host_name : string option
    ; hosts : (string * string) list (** (id, name) *)
    ; running : bool
    }
  [@@deriving sexp_of]

  val engine_display : t -> string
end

module Model_info : sig
  type t =
    { key : string
    ; id : string
    ; name : string
    ; provider : string
    }
  [@@deriving sexp_of]
end

module Session_info : sig
  type t =
    { id : string
    ; path : string
    ; name : string option
    ; description : string option
    ; first_prompt : string option
    ; updated_at : string
    ; message_count : int
    ; archived : bool
    ; running : bool
    }
  [@@deriving sexp_of]

  val display_title : t -> string
end

module Event : sig
  type t =
    | Text_delta of string
    | Tool_start of { name : string }
    | Turn_end of
        { text : string
        ; stop_reason : string
        }
    | Agent_end of { texts : string list }
    | Approval_request of
        { call_id : string
        ; agent_id : string option
        ; name : string
        ; summary : string
        }
    | Question of
        { call_id : string
        ; questions : string list
        }
    | State of State.t
    | Error of string
    | Disconnected of string
  [@@deriving sexp_of]
end

type t

val connect
  :  env:Env.t
  -> sw:Switch.t
  -> address:Backend_address.t
  -> credentials:Web_connect.Credentials.t
  -> on_event:(Event.t -> unit)
  -> t Or_error.t

val close : t -> unit
val is_closed : t -> bool
val get_state : t -> State.t Or_error.t

val new_session
  :  t
  -> ?engine:string
  -> ?adapter:string
  -> unit
  -> State.t Or_error.t

val switch_session : t -> path:string -> State.t Or_error.t
val list_sessions : t -> Session_info.t list Or_error.t
val prompt : t -> text:string -> unit Or_error.t
val steer : t -> text:string -> unit Or_error.t
val abort : t -> unit Or_error.t
val set_model : t -> model:string -> unit Or_error.t
val set_adapter : t -> adapter:string -> State.t Or_error.t
val list_models : t -> Model_info.t list Or_error.t
val set_thinking : t -> thinking:string -> unit Or_error.t
val set_host : t -> host:string -> unit Or_error.t

val approve
  :  t
  -> call_id:string
  -> ?agent_id:string
  -> allow:bool
  -> unit
  -> unit Or_error.t

val answer_question
  :  t
  -> call_id:string
  -> answers:string list list
  -> unit Or_error.t
