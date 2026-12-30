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
      | Some p when Option.exists (find shipped p.id) ~f:(P.equal p) ->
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
  if String.equal p.thinking "default"
  then
    Option.bind model ~f:Reasoning.known_default
    |> Option.value_map ~default:"Provider controlled" ~f:Reasoning.level_label
  else Reasoning.level_label p.thinking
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

let engine (l : Llm.t) =
  match Engine_mode.of_provider l.provider with
  | Native -> Engine_mode.label Native
  | mode ->
    Session_engine.harness_label l.provider ^ " " ^ Engine_mode.label mode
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
