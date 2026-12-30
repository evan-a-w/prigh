open! Core
open! Import

module Tab = struct
  type t =
    | Favourites
    | Provider of string
  [@@deriving sexp_of, equal]
end

type t =
  { tab : Tab.t
  ; more : bool
  ; access_open : bool
  ; editor : Preset_editor.t option
  }
[@@deriving sexp_of, equal]

let init =
  { tab = Favourites; more = false; access_open = false; editor = None }
;;

let available ~(auth : Auth_status.t list) (l : Llm.t) =
  (* A provider prigh has no login for is a CLI's (Codex, Claude Code), which
     lists only what its own login offers. *)
  let signed_in provider =
    match
      List.find auth ~f:(fun (s : Auth_status.t) ->
        String.equal s.provider provider)
    with
    | None -> true
    | Some s -> Option.is_some s.configured
  in
  signed_in l.provider
  && ((not (String.equal l.id "default"))
      || Engine_mode.equal (Engine_mode.of_provider l.provider) Native)
;;

let offered (models : Llm.t list) ~auth ~current =
  List.filter models ~f:(fun model ->
    Option.equal String.equal current (Some model.key) || available ~auth model)
;;

(* The first run of digits and dots: "GPT-6.2 Sol" is [6; 2]. *)
let version name =
  let start =
    String.lfindi name ~f:(fun _ c -> Char.is_digit c)
    |> Option.value ~default:(-1)
  in
  if start < 0
  then None
  else (
    let rest = String.drop_prefix name start in
    let run =
      String.take_while rest ~f:(fun c -> Char.is_digit c || Char.equal c '.')
    in
    Some
      (String.split run ~on:'.'
       |> List.filter_map ~f:(fun part ->
         if String.is_empty part then None else Int.of_string_opt part)))
;;

let newest_first models =
  (* A CLI's stay in its order: its default first. *)
  let is_cli (m : Llm.t) =
    let provider =
      Option.value
        (String.chop_prefix m.provider ~prefix:"backend:")
        ~default:m.provider
    in
    match provider with
    | "codex" | "claude" -> true
    | provider -> String.is_prefix provider ~prefix:"acp:"
  in
  (* The others are sorted among themselves, in the places they held. *)
  let sorted =
    List.filter models ~f:(Fn.non is_cli)
    |> List.stable_sort ~compare:(fun (a : Llm.t) (b : Llm.t) ->
      match version a.name, version b.name with
      | Some a, Some b -> List.compare Int.compare b a
      | Some _, None -> -1
      | None, Some _ -> 1
      | None, None -> 0)
  in
  List.folding_map models ~init:sorted ~f:(fun sorted m ->
    match sorted with
    | next :: rest when not (is_cli m) -> rest, next
    | _ -> sorted, m)
;;

let project models ~(presets : Model_preset.t list) ~current ~favourites =
  let curated =
    List.filter_map presets ~f:(fun p ->
      Option.map (Preset_editor.model models p.model) ~f:(fun l ->
        { l with name = p.name; provider = Preset_editor.maker l; key = p.id }))
  in
  let extras =
    List.filter_map models ~f:(fun (l : Llm.t) ->
      if
        (Option.equal String.equal current (Some l.key)
         || List.mem favourites l.key ~equal:String.equal)
        && (not (String.equal l.id "default"))
        && not
             (List.exists presets ~f:(fun p ->
                Option.exists
                  (Preset_editor.model models p.model)
                  ~f:(fun row -> String.equal row.key l.key)))
      then Some { l with provider = Preset_editor.maker l }
      else None)
  in
  curated @ extras
;;

let providers (models : Llm.t list) =
  List.fold models ~init:[] ~f:(fun acc (model : Llm.t) ->
    if List.mem acc model.provider ~equal:String.equal
    then acc
    else model.provider :: acc)
  |> List.rev
;;

let tabs models =
  Tab.Favourites :: List.map (providers models) ~f:(fun p -> Tab.Provider p)
;;

let opening (models : Llm.t list) ~current =
  let tab =
    match
      List.find models ~f:(fun l ->
        Option.equal String.equal current (Some l.key))
    with
    | Some l -> Tab.Provider l.provider
    | None -> List.nth (tabs models) 1 |> Option.value ~default:Tab.Favourites
  in
  { init with tab }
;;

let rows ?current ~previous t (models : Llm.t list) ~favourites =
  match t.tab with
  | Favourites ->
    ( List.filter_map favourites ~f:(fun key ->
        List.find models ~f:(fun (l : Llm.t) -> String.equal l.key key))
    , 0 )
  | Provider p ->
    let all = List.filter models ~f:(fun l -> String.equal l.provider p) in
    let first, older =
      List.partition_tf all ~f:(fun l ->
        (not (List.mem previous l.key ~equal:String.equal))
        || Option.equal String.equal current (Some l.key))
    in
    if t.more then first @ older, 0 else first, List.length older
;;

let set_tab t tab =
  if Tab.equal t.tab tab then t else { t with tab; more = false }
;;

let step t models delta =
  let tabs = Array.of_list (tabs models) in
  let n = Array.length tabs in
  let i =
    Array.findi tabs ~f:(fun _ tab -> Tab.equal tab t.tab)
    |> Option.value_map ~default:0 ~f:fst
  in
  set_tab t tabs.((i + delta) % n)
;;

let makers = [ "claude"; "gpt"; "gemini"; "deepseek"; "grok" ]

let short_name name =
  let maker word =
    List.mem makers (String.lowercase word) ~equal:String.equal
  in
  match String.split name ~on:' ' with
  | first :: (second :: _ as rest) ->
    (match String.lsplit2 first ~on:'-' with
     | Some (family, suffix)
       when maker family
            && (not (String.is_empty suffix))
            && Char.is_digit suffix.[0] ->
       String.concat ~sep:" " (suffix :: rest)
     | _ ->
       (* Only a maker's name goes, and only before a word: "Claude Opus
          4.6" is "Opus 4.6", "Gemini 3.8 Flash" stays. *)
       if
         maker first
         && List.length rest >= 2
         && (not (String.is_empty second))
         && Char.is_alpha second.[0]
       then String.concat ~sep:" " rest
       else name)
  | _ -> name
;;
