open! Core

(** The fixed set of built-in tools. *)

val all : Tool.t list

(** The main agent's tools for the user and the session: [update_plan]
    ({!Plan}) and [ask_user]. Not in [all]: tool hosts do not run them. *)
val interaction : Tool.t list

(** Built-in tools that stand in for one of [all] for some models
    ([apply_patch]). *)
val variants : Tool.t list

(** [all @ variants]: what a tool host can run. *)
val builtin : Tool.t list

val find : string -> Tool.t option

(** Whether [model] edits with [apply_patch] rather than [edit]: OpenAI's
    GPT-5 and later, which are trained on Codex's tools. *)
val uses_apply_patch : Model.t -> bool

(** [tools] with the file editor ([edit] or [apply_patch]) that suits
    [model], where there is one, and without [web_search] unless [model]'s
    provider runs it. *)
val for_model : Model.t -> Tool.t list -> Tool.t list

(** The file editor among [tools]. *)
val editor : Tool.t list -> Tool.t option

val specs : Tool.t list -> Tool_spec.t list

(** Why the tool named so is dropped at [depth] by {!for_context}, if it
    is. *)
val unavailable : depth:int -> string -> string option

(** The tools available to an agent at [depth]: the parent's [parent] tools,
    restricted to [only] if given. The [subagent] tool (and
    [subagent_continue]) is dropped at depth 2 and beyond so that delegation
    cannot recurse further, and the subagent controls ([subagent_status], ...), {!interaction}, [goal_complete] and [memory] at
    depth 1 and beyond, where subagents run synchronously and nobody can be
    asked. There [bash] is {!Tool_bash.subagent_tool}. [only] with [bash]
    also gets the job tools ([job_output], [job_kill], ...) [parent] has:
    a long command may become a job. *)
val for_context
  :  parent:Tool.t list
  -> depth:int
  -> ?only:string list
  -> unit
  -> Tool.t list Or_error.t
