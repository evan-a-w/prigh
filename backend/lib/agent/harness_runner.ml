open! Core
open! Import

type t =
  { provider : Provider.t
  ; depth : int
  ; host : string option
  ; agent_id : string option
  ; inbox : Subagent_inbox.t option
  ; config : cancel:Cancellation.t -> Agent_loop.Config.t
  ; complete_external : unit -> Compaction.Summariser.Complete.t option
  }

let engine = Engine_id.Harness
let capabilities (_ : t) = Capabilities.harness
let models (_ : t) = None
let context (_ : t) = Context_size.unknown

let mask_session session ~through =
  match List.nth (Session.context_ids session) through with
  | Some (Some id) ->
    ignore (Session.append_masked session ~through:id : Session.Entry.t);
    Ok (Session.messages session)
  | Some None | None ->
    Or_error.error_s [%message "no entry to mask up to" (through : int)]
;;

let run_turn
      t
      (services : Engine_intf.Services.t)
      ~cancel
      (input : Engine_intf.Turn.Input.t)
  =
  let config = t.config ~cancel in
  let session = services.session in
  Agent_loop.run
    ~depth:t.depth
    ?host:t.host
    ?agent_id:t.agent_id
    ~env:services.env
    ~provider:t.provider
    ~config
    ~cwd:services.cwd
    ~cancel
    ~approve:services.approve
    ~ask_user:services.ask_user
    ~ui:services.ui
    ~chat:input.chat
    ~execute:services.execute
    ~background:services.background
    ~transcript:(Session.transcript services.session)
    ~steer:services.steer
    ~wake:(fun () ->
      match t.inbox with
      | None -> []
      | Some inbox ->
        (* Drain late steers before Agent_end. Only a job wake can keep
           the child open beyond this loop. *)
        if Background_tasks.has_undelivered services.background
           || Background_tasks.has_running services.background
           || not (Subagent_inbox.close_if_empty inbox)
        then Subagent_inbox.take_all inbox
        else [])
    ~compact:
      (fun
        ~summariser ~keep_recent_tokens ~overflowed ~cancel _messages ->
      match
        Compaction.compact
          ~env:services.env
          ~summariser
          ~overflowed
          ~keep_recent_tokens
          ~cancel
          session
      with
      | Ok outcome -> Ok (Session.messages session, outcome)
      | Error e ->
        services.notice ("auto-compaction failed: " ^ Error.to_string_hum e);
        Error e)
    ?complete_external:(t.complete_external ())
    ~mask:(fun ~through _messages -> mask_session session ~through)
    ~halt:services.halt
    ~emit:services.emit
    ~context:input.context
    ~prompts:input.prompts
    ()
;;

let create
      ?(depth = 0)
      ?agent_id
      ?inbox
      ?host
      ?(complete_external = fun () -> None)
      ~provider
      ~config
      ()
  =
  Runner.create
    (module struct
      type nonrec t = t

      let engine = engine
      let capabilities = capabilities
      let models = models
      let context = context
      let run_turn = run_turn
    end)
    { provider; config; complete_external; depth; host; agent_id; inbox }
;;
