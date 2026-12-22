open! Core
open! Import

module Source = struct
  type t =
    | Command
    | Argument of Slash.Argument.t
    | Path
    | Snippet
  [@@deriving sexp_of, equal]
end

type t =
  { source : Source.t
  ; prefix : string
  ; start : int
  ; items : Picker.Item.t list
  ; selected : int
  }
[@@deriving sexp_of, equal]

let source t = t.source
let prefix t = t.prefix
let items t = t.items
let selected t = t.selected
let selected_item t = List.nth t.items t.selected

let rank ~prefix items =
  Prigh_ui.Fuzzy.rank ~query:prefix items ~key:(fun (i : Picker.Item.t) ->
    i.search)
;;

let command_items ~chat_mode ~superuser ~prefix =
  Prigh_ui.Fuzzy.rank
    ~query:prefix
    (Slash.available ~chat_mode ~superuser)
    ~key:(fun (s : Slash.Spec.t) -> s.name)
  |> List.map ~f:(fun (s : Slash.Spec.t) ->
    Picker.Item.create
      ~id:s.name
      ~detail:s.help
      ~search:s.name
      (Slash.Spec.usage s))
;;

let logged_in (auth : Auth_status.t list) provider =
  match
    List.find auth ~f:(fun (s : Auth_status.t) ->
      String.equal s.provider provider)
  with
  | None -> true
  | Some s -> Option.is_some s.configured
;;

let skill_items skills =
  List.map skills ~f:(fun (s : Skill.t) ->
    Picker.Item.create ~id:s.name ~detail:s.description s.name)
;;

let model_items models ~auth ~current_model =
  let usable (model : Llm.t) =
    List.is_empty auth || logged_in auth model.provider
  in
  List.stable_sort models ~compare:(fun a b ->
    Bool.compare (usable b) (usable a))
  |> List.map ~f:(fun (model : Llm.t) ->
    Picker.Item.create
      ~id:model.key
      ~detail:model.provider
      ~search:(model.name ^ " " ^ model.key)
      ~marked:(Option.equal String.equal current_model (Some model.key))
      ~dimmed:(not (usable model))
      model.name)
;;

let argument_items
      (kind : Slash.Argument.t)
      ~(models : Llm.t list)
      ~(auth : Auth_status.t list)
      ~current_model
      ~(sessions : Session_summary.t list)
      ~(hosts : Host.t list)
      ~users
      ~(skills : Skill.t list)
      ~(snippets : Snippet.t list)
      ~(forges : Forge_account.t list)
      ~(engines : Deployed_engines.t)
      ~composer
      ~superuser
  =
  let simple items =
    List.map items ~f:(fun (id, detail) -> Picker.Item.create ~id ~detail id)
  in
  let engine_items choices =
    List.map choices ~f:(fun c ->
      Picker.Item.create
        ~id:(Deployed_engines.Choice.key c)
        ~detail:(Deployed_engines.Choice.describe c)
        ~search:
          (Deployed_engines.Choice.key c ^ " " ^ Deployed_engines.Choice.label c)
        (Deployed_engines.Choice.label c))
  in
  match kind with
  | Model -> model_items models ~auth ~current_model
  | Adapter -> engine_items (Deployed_engines.switch_targets engines)
  | Thinking ->
    let llm =
      Option.bind current_model ~f:(fun key ->
        List.find models ~f:(fun (l : Llm.t) -> String.equal l.key key))
    in
    List.map
      (Option.value_map llm ~default:Thinking.all ~f:Thinking.options)
      ~f:(fun level ->
        Picker.Item.create
          ~id:level
          ~search:level
          ~detail:(Thinking.description level)
          (Thinking.label level))
  | Login ->
    List.map auth ~f:(fun s ->
      Picker.Item.create
        ~id:s.provider
        ~detail:
          (match s.custom, s.configured with
           | Some c, _ -> "custom, " ^ c.base_url
           | None, Some _ -> "logged in"
           | None, None -> "")
        ~search:(s.name ^ " " ^ s.provider)
        s.name)
    @ [ Picker.Item.create
          ~id:"custom"
          ~detail:"add an OpenAI-compatible endpoint"
          "custom"
      ]
    @ List.map forges ~f:(fun a ->
      let arg = Forge_account.login_arg a in
      Picker.Item.create
        ~id:arg
        ~detail:(Forges.name a ^ ", " ^ Forges.describe a)
        ~search:(String.concat ~sep:" " [ arg; a.label; a.host ])
        arg)
    @ [ Picker.Item.create
          ~id:"forgejo"
          ~detail:"another Forgejo or Gitea host: /login forgejo HOST"
          "forgejo"
      ]
  | Logout ->
    List.filter_map auth ~f:(fun s ->
      Option.map s.configured ~f:(fun c ->
        Picker.Item.create
          ~id:s.provider
          ~detail:
            (match s.custom with
             | Some custom -> "custom, " ^ custom.base_url
             | None -> sprintf "%s via %s" c.method_ c.source)
          ~search:(s.name ^ " " ^ s.provider)
          s.name))
    @ List.filter_map forges ~f:(fun a ->
      Option.some_if
        (Forge_account.signed_in a)
        (Picker.Item.create
           ~id:a.host
           ~detail:(Forges.name a ^ ", " ^ Forges.describe a)
           ~search:(a.label ^ " " ^ a.host)
           a.host))
  | Theme ->
    simple
      (List.map Theme.Name.all ~f:(fun n ->
         Theme.Name.to_string n, Theme.Name.describe n))
  | Accent ->
    simple
      (List.map Theme.Accent.Preset.all ~f:(fun p ->
         Theme.Accent.Preset.to_string p, ""))
  | Corners ->
    simple
      (List.map Theme.Radius.all ~f:(fun r ->
         Theme.Radius.to_string r, Theme.Radius.describe r))
  | Font ->
    simple
      (List.map Theme.Sans.all ~f:(fun f ->
         Theme.Sans.to_string f, Theme.Sans.describe f))
  | Code_font ->
    simple
      (List.map Theme.Mono.all ~f:(fun f ->
         Theme.Mono.to_string f, Theme.Mono.describe f))
  | Verbosity ->
    simple
      [ "quiet", "hide tool output and thinking"
      ; "normal", "tool output folded"
      ; "verbose", "everything unfolded"
      ]
  | Filter ->
    Picker.Item.create ~id:"all" ~detail:"show everything" "all"
    :: List.map Transcript_filter.Kind.all ~f:(fun kind ->
      let name = Transcript_filter.Kind.name kind in
      Picker.Item.create
        ~id:name
        ~detail:
          ("only " ^ String.uncapitalize (Transcript_filter.Kind.label kind))
        name)
  | Confirm ->
    simple
      (List.map Web_mode.defaults ~f:(fun m ->
         Default_mode.to_string m, Default_mode.describe m))
  | Mode ->
    simple
      (List.map
         (List.map Web_mode.defaults ~f:Default_mode.to_string)
         ~f:(fun name ->
           ( name
           , Option.value_map
               (Session_mode.of_name
                  ~current:{ approval = Ask; plan = false; chat = false }
                  name)
               ~default:""
               ~f:Session_mode.describe )))
  | Plan ->
    simple
      [ "on", "read-only planning until you turn it off"
      ; "off", "leave plan mode"
      ]
  | Chat ->
    simple
      [ "on", "ask questions and discuss attachments"
      ; "off", "leave chat mode, back to the mode before it"
      ]
  | Notify ->
    simple
      [ "on", "notify when the tab is hidden"
      ; "off", "no browser notifications"
      ]
  | Memory ->
    simple
      [ "on", "the model can save and recall your notes"
      ; "off", "the model is not given the memory tool"
      ]
  | Instructions ->
    simple
      [ "on", "the model may add, edit and remove your custom instructions"
      ; "off", "the model may not change them (they stay in context)"
      ]
  | Settings ->
    List.map
      (Settings_section.available ~composer ~superuser ())
      ~f:(fun section ->
        let arg = Settings_section.arg section in
        Picker.Item.create
          ~id:arg
          ~detail:(Settings_section.about section)
          ~search:(arg ^ " " ^ Settings_section.name section)
          arg)
  | Session ->
    List.map sessions ~f:(fun s ->
      Picker.Item.create
        ~id:s.path
        ~detail:s.cwd
        ~search:(Session_list.title s ^ " " ^ s.path)
        (Session_list.title s))
  | Host ->
    List.map hosts ~f:(fun h ->
      Picker.Item.create
        ~id:h.name
        ~detail:h.cwd
        ~search:(h.name ^ " " ^ h.id)
        h.name)
  | User -> List.map users ~f:(fun u -> Picker.Item.create ~id:u u)
  | Skill -> skill_items skills
  | Snippet ->
    List.map snippets ~f:(fun (s : Snippet.t) ->
      Picker.Item.create ~id:s.name ~detail:(Snippet.first_line s) s.name)
    @ simple
        [ "add", "add NAME [TEXT]: save a snippet"
        ; "rm", "rm NAME: delete a snippet"
        ]
  | Budget -> simple [ "off", "no budget: turns start whatever it costs" ]
  | Trim ->
    simple
      [ "after", "pick a message to trim everything after"
      ; "undo", "bring back what the last trim took out of the context"
      ]
  | Delete ->
    simple [ "undo", "bring back the latest deleted message" ]
    @ List.map sessions ~f:(fun s ->
      Picker.Item.create
        ~id:s.path
        ~detail:s.cwd
        ~search:(Session_list.title s ^ " " ^ s.path)
        (Session_list.title s))
  | Goal ->
    simple [ "off", "clear the goal"; "resume", "make a stopped goal active" ]
  | Resume ->
    simple
      [ "now", "retry the run at once"
      ; "cancel", "stay stopped until you send a message"
      ; "on", "resume runs by themselves when a usage limit resets"
      ; "off", "never resume by themselves after a usage limit"
      ]
  | Pr ->
    simple
      [ "list", "the open pull requests"
      ; "list closed", "the closed and merged ones"
      ; "list all", "all of them"
      ; "view", "view N: one, with its checks and diff"
      ; "new", "new [title]: create one from this branch"
      ; "checkout", "checkout N: its branch in a worktree"
      ]
  | Models
  | Directory
  | Backend_directory
  | Path
  | File
  | Remind
  | Compaction
  | Generate_model
  | Approval_model
  | Naming
  | Worktree
  | Review -> []
;;

let word_at text ~cursor =
  let cursor = Int.max 0 (Int.min cursor (String.length text)) in
  let start =
    match
      String.rfindi (String.prefix text cursor) ~f:(fun _ c ->
        Char.is_whitespace c)
    with
    | Some i -> i + 1
    | None -> 0
  in
  let stop =
    match
      String.lfindi text ~pos:cursor ~f:(fun _ c -> Char.is_whitespace c)
    with
    | Some i -> i
    | None -> String.length text
  in
  start, String.sub text ~pos:start ~len:(stop - start)
;;

(* A worktree's description starts with the label the row already shows. *)
let without_label (id, detail) =
  let drop prefix =
    String.chop_prefix detail ~prefix:(prefix ^ id ^ " · ")
    |> Option.map ~f:(fun rest -> prefix ^ rest)
  in
  ( id
  , Option.first_some (drop "") (drop "base: ") |> Option.value ~default:detail
  )
;;

let make source ~prefix ~start items =
  { source; prefix; start; items; selected = 0 }
;;

let compute
      ?(chat_mode = false)
      ?(sessions = [])
      ?(hosts = [])
      ?(users = [])
      ?(skills = [])
      ?(snippets = [])
      ?(reminders = [])
      ?(forges = [])
      ?(engines = Deployed_engines.harness_only)
      ?(worktrees = [])
      ?(refs = Git_diff.Refs.empty)
      ?(composer = false)
      ~superuser
      ~text
      ~cursor
      ~models
      ~auth
      ~current_model
      ()
  =
  let sessions =
    if chat_mode
    then
      List.map sessions ~f:(fun (s : Session_summary.t) -> { s with cwd = "" })
    else sessions
  in
  let in_first_line = not (String.mem (String.prefix text cursor) '\n') in
  let skill_start = String.length "/skill:" in
  let slash =
    match String.chop_prefix text ~prefix:"/" with
    | Some body
      when in_first_line
           && (not (String.mem body '\n'))
           && String.is_prefix body ~prefix:"skill:"
           && cursor >= skill_start ->
      let after = String.drop_prefix text skill_start in
      let name =
        Option.value_map (String.lsplit2 after ~on:' ') ~f:fst ~default:after
      in
      if cursor > skill_start + String.length name
      then None
      else (
        match rank ~prefix:name (skill_items skills) with
        | [] -> None
        | items ->
          Some (make (Argument Skill) ~prefix:name ~start:skill_start items))
    | Some body when in_first_line && not (String.mem body '\n') ->
      (match String.lsplit2 body ~on:' ' with
       | None when cursor >= 1 ->
         (match command_items ~chat_mode ~superuser ~prefix:body with
          | [] -> None
          | items -> Some (make Command ~prefix:body ~start:1 items))
       | Some (name, rest) when cursor > String.length name ->
         (match Slash.find ~superuser name with
          | _ when chat_mode && Slash.needs_host name -> None
          | Some { argument = Some kind; _ } ->
            let prefix = String.strip rest in
            let start =
              String.length text - String.length (String.lstrip rest)
            in
            (match kind with
             | Directory | Backend_directory | Path | File ->
               Option.some_if
                 (not (Prigh_ui.Commands.argument_finished rest))
                 (make (Argument kind) ~prefix ~start [])
             | Models when fst (word_at text ~cursor) <= String.length name ->
               None
             | Models ->
               let start, word = word_at text ~cursor in
               let others =
                 String.split rest ~on:' '
                 |> List.filter ~f:(fun w ->
                   not (String.is_empty w || String.equal w word))
               in
               let off =
                 if List.is_empty others
                 then
                   [ Picker.Item.create
                       ~id:"off"
                       ~detail:"no fallback: a model whose usage runs out stops"
                       "off"
                   ]
                 else []
               in
               (match
                  rank
                    ~prefix:word
                    (List.filter
                       (model_items models ~auth ~current_model)
                       ~f:(fun (i : Picker.Item.t) ->
                         not (List.mem others i.id ~equal:String.equal))
                     @ off)
                with
                | [] -> None
                | items -> Some (make (Argument kind) ~prefix:word ~start items))
             | ( Remind
               | Compaction
               | Generate_model
               | Approval_model
               | Naming
               | Worktree
               | Review ) as kind ->
               let rest = String.lstrip rest in
               Option.bind
                 (match kind with
                  | Compaction ->
                    Prigh_ui.Compaction_command.complete ~models rest
                  | Generate_model ->
                    Prigh_ui.Generate_model_command.complete ~models rest
                  | Approval_model ->
                    Prigh_ui.Approval_model_command.complete ~models rest
                  | Naming -> Prigh_ui.Naming_command.complete ~models rest
                  | Worktree ->
                    Prigh_ui.Worktree_command.complete ~worktrees rest
                    |> Option.map ~f:(fun (offset, candidates) ->
                      offset, List.map candidates ~f:without_label)
                  | Review ->
                    Prigh_ui.Review_command.complete ~worktrees ~refs rest
                    |> Option.map ~f:(fun (offset, candidates) ->
                      offset, List.map candidates ~f:without_label)
                  | _ -> Prigh_ui.Remind_command.complete ~reminders rest)
                 ~f:(fun (offset, candidates) ->
                   let prefix = String.drop_prefix rest offset in
                   match
                     rank
                       ~prefix
                       (List.map candidates ~f:(fun (id, detail) ->
                          Picker.Item.create ~id ~search:id ~detail id))
                   with
                   | [] -> None
                   | items ->
                     Some
                       (make
                          (Argument kind)
                          ~prefix
                          ~start:(start + offset)
                          items))
             | Snippet when String.exists prefix ~f:Char.is_whitespace -> None
             | _ when Prigh_ui.Commands.argument_finished rest -> None
             | Goal | Budget ->
               (* Free text: only an exact start of a keyword offers it, so
                  Enter sends what was typed. *)
               (match
                  List.filter
                    (argument_items
                       kind
                       ~models
                       ~auth
                       ~current_model
                       ~sessions
                       ~hosts
                       ~users
                       ~skills
                       ~snippets
                       ~forges
                       ~engines
                       ~composer
                       ~superuser)
                    ~f:(fun (i : Picker.Item.t) ->
                      String.is_prefix i.id ~prefix)
                with
                | [] -> None
                | items -> Some (make (Argument kind) ~prefix ~start items))
             | _ ->
               (match
                  rank
                    ~prefix
                    (argument_items
                       kind
                       ~models
                       ~auth
                       ~current_model
                       ~sessions
                       ~hosts
                       ~users
                       ~skills
                       ~snippets
                       ~forges
                       ~engines
                       ~composer
                       ~superuser)
                with
                | [] -> None
                | items -> Some (make (Argument kind) ~prefix ~start items)))
          | _ -> None)
       | _ -> None)
    | _ -> None
  in
  match slash with
  | Some _ -> slash
  | None ->
    let start, word = word_at text ~cursor in
    (match String.chop_prefix word ~prefix:"@" with
     | Some _ when chat_mode -> None
     | Some prefix -> Some (make Path ~prefix ~start:(start + 1) [])
     | None ->
       (* [#name] where the name starts with a letter or digit, so that
          [# Title] and [##] stay text; nothing when no snippet matches (e.g.
          [#123]). *)
       (match String.chop_prefix word ~prefix:"#" with
        | Some name when String.length name > 0 && Char.is_alphanum name.[0] ->
          (match
             Prigh_ui.Fuzzy.rank
               ~query:name
               snippets
               ~key:(fun (s : Snippet.t) -> s.name)
           with
           | [] -> None
           | matches ->
             Some
               (make
                  Snippet
                  ~prefix:name
                  ~start:(start + 1)
                  (List.map matches ~f:(fun (s : Snippet.t) ->
                     Picker.Item.create
                       ~id:s.name
                       ~detail:(Snippet.first_line s)
                       ~search:s.name
                       ("#" ^ s.name)))))
        | _ -> None))
;;

let same a b =
  Source.equal a.source b.source
  && String.equal a.prefix b.prefix
  && a.start = b.start
;;

let request t =
  let prefix = "prefix", `String t.prefix in
  match t.source with
  | Path | Argument Path -> Some ("list_paths", [ prefix ])
  | Argument Directory -> Some ("list_dirs", [ prefix ])
  | Argument Backend_directory ->
    Some ("list_dirs", [ prefix; "host", `String Host.backend_id ])
  | Command | Argument _ | Snippet -> None
;;

let set_files t matches =
  { t with
    items = List.map matches ~f:(fun path -> Picker.Item.create ~id:path path)
  ; selected = 0
  }
;;

let set_results t ~prefix results =
  if not (String.equal prefix t.prefix)
  then t
  else (
    let items =
      List.map results ~f:(fun path -> Picker.Item.create ~id:path path)
      |> fun items ->
      match t.source with
      | Path -> rank ~prefix items
      | _ -> items
    in
    { t with items; selected = 0 })
;;

let move t delta =
  let n = List.length t.items in
  { t with selected = Int.max 0 (Int.min (n - 1) (t.selected + delta)) }
;;

(* [/worktree]'s subcommands but [list], and its flags, come before the
   rest of the command. *)
let takes_more t =
  match t.source, selected_item t with
  | Argument Worktree, Some { id; _ } ->
    List.mem [ "new"; "open"; "rm"; "remove" ] id ~equal:String.equal
    || String.is_prefix id ~prefix:"-"
  | Argument Review, Some { id; _ } -> String.equal id "--base"
  | _ -> false
;;

let accept t ~text =
  match selected_item t with
  | None -> text, String.length text
  | Some item ->
    let before = String.prefix text t.start in
    let after = String.drop_prefix text (t.start + String.length t.prefix) in
    let replacement =
      match t.source with
      (* [/skill:] completes the skill's name straight after the colon. *)
      | Command when String.is_suffix item.id ~suffix:":" -> item.id
      | Command -> item.id ^ " "
      | Path when not (String.is_suffix item.id ~suffix:"/") -> item.id ^ " "
      | Argument (Skill | Models) when not (String.is_prefix after ~prefix:" ")
        -> item.id ^ " "
      | Argument (Worktree | Review)
        when takes_more t && not (String.is_prefix after ~prefix:" ") ->
        item.id ^ " "
      | Path | Argument _ | Snippet -> item.id
    in
    ( before ^ replacement ^ after
    , String.length before + String.length replacement )
;;

let insert_snippet t ~text (snippet : Snippet.t) =
  let before = String.prefix text (t.start - 1) in
  let after = String.drop_prefix text (t.start + String.length t.prefix) in
  ( before ^ snippet.text ^ after
  , String.length before + String.length snippet.text )
;;
