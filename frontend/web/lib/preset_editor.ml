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

let find presets id =
  List.find presets ~f:(fun (p : P.t) -> String.equal p.id id)
;;

let shipped = P.defaults @ P.previous
let retired = List.map P.previous ~f:(fun p -> p.id)
let builtin (p : P.t) = Option.is_some (find shipped p.id)

(* Older clients saved edited built-ins in place. Keep the shipped record
   intact and recover each edit once under a stable, independent id. *)
let restore value =
  let items =
    match value with
    | Some (`Array items) -> items
    | _ -> []
  in
  let custom, previous =
    List.fold items ~init:([], retired) ~f:(fun (custom, previous) json ->
      match P.of_json json with
      | None -> custom, previous
      | Some p
        when Option.exists (find shipped p.id) ~f:(fun original ->
               P.equal p original
               || P.equal p { original with compaction = Some 60 }) ->
        custom, previous
      | Some p ->
        let p =
          if builtin p then { p with id = "custom:migrated:" ^ p.id } else p
        in
        if String.is_empty p.id || Option.is_some (find custom p.id)
        then custom, previous
        else (
          let previous =
            match Json.field json "previous" with
            | Some `True -> p.id :: previous
            | _ -> previous
          in
          p :: custom, previous))
  in
  shipped @ List.rev custom, previous
;;

let encode presets previous =
  `Array
    (List.filter_map presets ~f:(fun (p : P.t) ->
       let old = List.mem previous p.id ~equal:String.equal in
       if builtin p
       then None
       else (
         match P.to_json p with
         | `Object fields when old ->
           Some (`Object (("previous", `True) :: fields))
         | json -> Some json)))
;;

(* Stars saved before presets used catalogue keys. Keep the same model in
   Favourites when it becomes a preset, without starring every fork. *)
let favourites (presets : P.t list) keys =
  List.map keys ~f:(fun key ->
    List.find presets ~f:(fun p -> String.equal p.model key)
    |> Option.value_map ~default:key ~f:(fun p -> p.id))
  |> List.stable_dedup ~compare:String.compare
;;

let model = P.resolve_model

let effort model (p : P.t) =
  match Option.bind model ~f:(Reasoning.chip_label ~current:p.thinking) with
  | Some _ as level -> level
  | None when Option.is_some model && not (builtin p) -> None
  | None when not (String.equal p.thinking "default") ->
    Some (Reasoning.level_label p.thinking)
  | None ->
    (* Display only. Never infer a CLI's live default or supported options. *)
    (match p.model with
     | "backend:acp:antigravity/gemini-helium"
     | "backend:acp:antigravity/gemini-4-neon"
     | "deepseek/deepseek-v4-pro"
     | "deepseek/deepseek-flash" -> Some "High"
     | "backend:codex/gpt-6.2-sol" | "backend:codex/gpt-6.1-terra" -> Some "Low"
     | key
       when List.exists shipped ~f:(fun preset -> String.equal preset.model key)
       -> Some "Medium"
     | _ -> None)
;;

let maker (l : Llm.t) =
  match
    Provider_mark.icon
      (Provider_mark.of_model ~provider:l.provider ~name:l.name)
  with
  | Some Openai -> "openai"
  | Some Anthropic -> "anthropic"
  | Some Gemini -> "google"
  | Some Deepseek -> "deepseek"
  | _ -> l.provider
;;

let provider key = String.take_while key ~f:(fun c -> not (Char.equal c '/'))

let engine_name provider =
  match Engine_mode.of_provider provider with
  | Native -> Engine_mode.label Native
  | mode -> Session_engine.harness_label provider ^ " " ^ Engine_mode.label mode
;;

let engine (l : Llm.t) = engine_name l.provider

module Catalogue = struct
  type t =
    | Loading
    | Probing_host
    | Loaded
    | Failed
  [@@deriving sexp_of, equal]
end

let login_required (auth : Auth_status.t list) provider =
  List.find auth ~f:(fun s ->
    String.equal s.provider provider && Option.is_none s.configured)
;;

let placeholder (l : Llm.t) =
  String.equal l.id "default"
  && not (Engine_mode.equal (Engine_mode.of_provider l.provider) Native)
;;

let adapter_problem (s : Adapter_status.t) =
  match s.problem, s.installed, s.auth with
  | _, Yes, Logged_out when String.equal s.adapter "backend:acp:antigravity" ->
    Some
      "Sign in to Google in Settings → Labs. Choose a login for Antigravity if \
       needed."
  | Some problem, _, _ -> Some problem
  | None, No, _ -> Some (sprintf "Install %s on %s." s.label s.host_name)
  | None, _, Logged_out ->
    Some
      (Option.value
         s.hint
         ~default:(sprintf "Sign in to %s on %s." s.label s.host_name))
  | _ -> None
;;

let loading = "Loading models…"
let failed = "Couldn’t load models. Reload the page to try again."

let problem
      ~(catalogue : Catalogue.t)
      ~(models : Llm.t list)
      ~auth
      ~(deployed : Deployed_engines.t option)
      ~(adapters : Adapters_page.t)
      ~(state : State.t option)
      key
      model
  =
  let provider = provider key in
  let mode = Engine_mode.of_provider provider in
  let engine = engine_name provider in
  let external_engine = not (Engine_mode.equal mode Native) in
  let same_provider (l : Llm.t) = String.equal provider l.provider in
  let status =
    let host =
      match mode with
      | Bridge -> Some Host.backend_id
      | Host -> Option.map state ~f:(fun s -> s.active_host)
      | Native -> None
    in
    match adapters.statuses, host with
    | Some (Ok statuses), Some host ->
      List.find statuses ~f:(fun (s : Adapter_status.t) ->
        String.equal s.adapter provider && String.equal s.host host)
    | _ -> None
  in
  let session =
    Option.filter state ~f:(fun s ->
      Option.equal String.equal s.engine.adapter (Some provider))
  in
  let unavailable = Option.bind session ~f:(fun s -> s.engine.unavailable) in
  (* Adapter health checks the global login. A pinned session lists models
     using its own login, so that check cannot disqualify a listed model. *)
  let pinned =
    Engine_mode.equal mode Bridge
    && Option.exists session ~f:(fun s -> Option.is_some s.engine.login_pin)
    && Option.exists model ~f:(Fn.non placeholder)
  in
  match login_required auth provider, Option.bind status ~f:adapter_problem with
  | _ when pinned -> unavailable
  | Some login, _ ->
    Some (sprintf "Sign in to %s in Settings → Labs." login.name)
  | _, Some reason -> Some reason
  | _ when Option.is_some unavailable -> unavailable
  | _ when Option.exists model ~f:(Fn.non placeholder) -> None
  | _ when Catalogue.equal catalogue Loading -> Some loading
  | _ when Catalogue.equal catalogue Failed -> Some failed
  | _
    when external_engine
         && Option.exists deployed ~f:(fun d ->
           not (List.mem d.adapters provider ~equal:String.equal))
         && not (List.exists models ~f:same_provider) ->
    Some
      (engine
       ^ " isn’t enabled on this server. Choose another engine or ask the \
          administrator to enable it.")
  | _ when Engine_mode.equal mode Host && Catalogue.equal catalogue Probing_host
    -> Some "Checking models on the active host…"
  | _ when Option.exists status ~f:(fun s -> s.checking) ->
    Some (sprintf "Checking the %s login…" engine)
  | _ when external_engine && adapters.loading && Option.is_none status ->
    Some (sprintf "Checking %s…" engine)
  | _ when not external_engine ->
    Some
      "Model missing from the API catalogue. Check Settings → Labs or choose \
       another model."
  | _
    when Option.is_none model
         && List.exists models ~f:(fun l ->
           same_provider l && not (placeholder l)) ->
    Some
      (engine
       ^ " didn’t list this model. Check Settings → Labs or choose another \
          model.")
  | _ ->
    Some
      (sprintf
         "Couldn’t load the %s catalogue. Check installation and sign-in in \
          Settings → Labs, then refresh."
         engine)
;;

let create draft =
  { draft
  ; replacing = None
  ; catalogue = Option.is_none draft
  ; query = ""
  ; mode = None
  }
;;

let from_model (l : Llm.t) =
  { P.id = ""
  ; name = l.name
  ; model = l.key
  ; thinking = "default"
  ; access = None
  ; compaction = Some 80
  }
;;

let save presets (p : P.t) =
  let p = { p with name = String.strip p.name } in
  if String.is_empty p.id || builtin p
  then (
    let rec fresh n =
      let id = sprintf "custom:%d" n in
      if Option.is_some (find presets id) then fresh (n + 1) else id
    in
    let p = { p with id = fresh 1 } in
    presets @ [ p ], p)
  else
    ( List.map presets ~f:(fun (old : P.t) ->
        if String.equal old.id p.id then p else old)
    , p )
;;

let choose t (l : Llm.t) =
  let p = from_model l in
  let p =
    match t.draft with
    | None -> p
    | Some d ->
      let thinking =
        if List.mem (Thinking.options l) d.thinking ~equal:String.equal
        then d.thinking
        else p.thinking
      in
      { d with model = l.key; thinking }
  in
  { (create (Some p)) with replacing = t.replacing }
;;

let visible t models =
  let by_key =
    String.Map.of_alist_multi (List.map models ~f:(fun (l : Llm.t) -> l.key, l))
  in
  let items =
    List.filter_map models ~f:(fun (l : Llm.t) ->
      if
        Option.exists t.mode ~f:(fun mode ->
          not (Engine_mode.equal mode (Engine_mode.of_provider l.provider)))
      then None
      else
        Some
          (Picker.Item.create
             ~id:l.key
             ~search:
               (String.concat ~sep:" " [ l.key; l.name; maker l; engine l ])
             l.name))
  in
  Picker.create ~title:"Models" ~query:t.query items
  |> Picker.visible
  |> List.filter_map ~f:(fun (i : Picker.Item.t) ->
    match Map.find by_key i.id with
    | Some [ l ] -> Some l
    | _ -> None)
;;
