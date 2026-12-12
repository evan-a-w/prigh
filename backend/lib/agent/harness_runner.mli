open! Core
open! Import

(** The harness engine's runner: prigh's own loop ({!Agent_loop}) on
    [provider], with the model, tools and system prompt [config] gives at
    the start of each run. Compaction and observation masking act on the
    session the run started in. *)
val create
  :  ?depth:int
  -> ?agent_id:string
  -> ?inbox:Subagent_inbox.t
  -> ?host:string
  -> ?complete_external:(unit -> Compaction.Summariser.Complete.t option)
       (** for a summariser that is an external harness's model, at the
           start of each run *)
  -> provider:Provider.t
  -> config:(cancel:Cancellation.t -> Agent_loop.Config.t)
  -> unit
  -> Runner.t

(** Masks [session]'s messages up to its [through]th, recording it. *)
val mask_session : Session.t -> through:int -> Message.t list Or_error.t
