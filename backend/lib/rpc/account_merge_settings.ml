open! Core
open! Import

let files =
  [ "config.json"
  ; "prefs.json"
  ; "about_you.json"
  ; "memory.json"
  ; "custom_instructions.json"
  ]
;;

let fields = function
  | `Object pairs -> String.Map.of_alist_exn pairs
  | _ -> failwith "expected object"
;;

let parse data = fields (Json.of_string data)
let json map = `Object (Map.to_alist map)
let encode map = Json.to_string_hum (json map) ^ "\n"

let overlay source target =
  Map.fold source ~init:target ~f:(fun ~key ~data acc -> Map.set acc ~key ~data)
;;

let config source target =
  let canonical map =
    Config.of_json (json map) |> Or_error.ok_exn |> Config.to_json |> fields
  in
  let defaults = fields (Config.to_json Config.default) in
  let old = canonical source in
  let _ = canonical target in
  let changes =
    Map.filteri old ~f:(fun ~key ~data ->
      not (Option.equal Poly.equal (Some data) (Map.find defaults key)))
  in
  let remaining =
    Map.filter_keys source ~f:(fun key ->
      not
        (Map.mem old key
         || List.mem
              [ "confirm_tools"
              ; "default_chat_mode"
              ; "default_preset"
              ; "default_compact_percent"
              ]
              key
              ~equal:String.equal))
  in
  let merged = overlay changes target in
  let merged =
    if Map.mem changes "approval_mode"
    then Map.remove (Map.remove merged "confirm_tools") "default_chat_mode"
    else merged
  in
  let _ = canonical merged in
  Option.some_if (not (Map.is_empty remaining)) (encode remaining), merged
;;

(* Pref_sync and Note_store generally delete keys for defaults. Some
   versions also persist explicit defaults. Unknown keys default to absent. *)
let default_pref = function
  | _, `Null
  | ("history" | "favourite-models" | "web.model-presets"), `Array []
  | "web.review", `Object []
  | "tui.transcript-filter", `String ""
  | "web.theme", `String "original"
  | "web.accent", `String "orange"
  | "web.radius", `String "default"
  | ("web.font" | "web.code-font"), `String "recursive"
  | "web.verbosity", `String "quiet"
  | "web.code-size", `String "medium"
  | "web.terminal-open", `False
  | ("web.notify" | "memory.enabled" | "custom_instructions.enabled"), `True ->
    true
  | _ -> false
;;

let prefs source target =
  let merged =
    Map.fold source ~init:target ~f:(fun ~key ~data acc ->
      if default_pref (key, data)
      then acc
      else (
        let data =
          match key, data, Map.find target key with
          | "history", `Array a, Some (`Array b) -> `Array (a @ b)
          | "favourite-models", `Array a, Some (`Array b) ->
            `Array (List.stable_dedup (a @ b) ~compare:Poly.compare)
          | _ -> data
        in
        if String.length (Json.to_string data) > 256 * 1024
        then failwith "oversize preference";
        Map.set acc ~key ~data))
  in
  if String.length (encode merged) > 4 * 1024 * 1024
  then failwith "oversize preferences";
  merged
;;

let profile map =
  if
    Option.exists (Map.find map "version") ~f:(fun v ->
      not (Option.equal Int.equal (Json.int v) (Some 1)))
  then failwith "unsupported profile";
  let values =
    User_info.Form.of_json (json map)
    |> Or_error.ok_exn
    |> User_info.Form.to_json
    |> fields
  in
  let size =
    Map.fold values ~init:0 ~f:(fun ~key ~data total ->
      let len = String.length (Option.value_exn (Json.string data)) in
      if len > User_info.max_field key then failwith "oversize field";
      total + len)
  in
  if size > User_info.max_total then failwith "oversize profile";
  values
;;

(* Note IDs are local counters. Preserve target IDs and allocate fresh ones
   for imported notes so an existing reference never changes meaning. *)
let notes ~prefix source target =
  let read map =
    let next =
      match Map.find map "next" with
      | None -> 1
      | Some n -> Option.value_exn (Json.int n)
    in
    let items =
      match Map.find_exn map "notes" with
      | `Array l -> List.map l ~f:fields
      | _ -> failwith "expected notes"
    in
    let seen = String.Hash_set.create () in
    let next =
      List.fold items ~init:next ~f:(fun next item ->
        let str key = Option.value_exn (Json.string (Map.find_exn item key)) in
        let id = str "id" in
        let _ = str "text" in
        let n = Int.of_string (String.chop_prefix_exn id ~prefix) in
        if
          n <= 0
          || n = Int.max_value
          || (not (String.equal id (prefix ^ Int.to_string n)))
          || Hash_set.mem seen id
        then failwith "bad note id";
        Hash_set.add seen id;
        Int.max next (n + 1))
    in
    next, items
  in
  let _, incoming = read source in
  let next, existing =
    match target with
    | Some map -> read map
    | None -> 1, []
  in
  if next < 1 || next >= Int.max_value - List.length incoming
  then failwith "bad counter";
  let added =
    List.mapi incoming ~f:(fun i item ->
      Map.set item ~key:"id" ~data:(`String (prefix ^ Int.to_string (next + i))))
  in
  let result = Option.value target ~default:String.Map.empty in
  Map.set
    (Map.set
       result
       ~key:"notes"
       ~data:(`Array (List.map (existing @ added) ~f:json)))
    ~key:"next"
    ~data:(`Number (Int.to_string (next + List.length added)))
;;

let merge name ~source ~target =
  let source = parse source in
  let existing = Option.map target ~f:parse in
  let target = Option.value existing ~default:String.Map.empty in
  let remaining, merged =
    match name with
    | "config.json" -> config source target
    | "prefs.json" -> None, prefs source target
    | "about_you.json" ->
      let _ = profile target in
      let merged = overlay (profile source) target in
      let _ = profile merged in
      None, Map.set merged ~key:"version" ~data:(`Number "1")
    | "memory.json" -> None, notes ~prefix:"m" source existing
    | "custom_instructions.json" -> None, notes ~prefix:"ci" source existing
    | _ -> failwith "unknown setting"
  in
  remaining, encode merged
;;
