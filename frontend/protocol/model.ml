open! Core

module Cost = struct
  module Long_prompt = struct
    type t =
      { above : int
      ; input : float
      ; output : float
      ; cache_read : float
      }
    [@@deriving sexp_of, equal]
  end

  type t =
    { input : float
    ; output : float
    ; cache_read : float
    ; long_prompt : Long_prompt.t option [@sexp.option]
    }
  [@@deriving sexp_of, equal]

  let rates j =
    let open Or_error.Let_syntax in
    let%bind input = Json.float_field j "input" in
    let%bind output = Json.float_field j "output" in
    let%map cache_read = Json.float_field j "cache_read" in
    input, output, cache_read
  ;;

  let of_json j =
    let open Or_error.Let_syntax in
    let%bind input, output, cache_read = rates j in
    let%map long_prompt =
      match Json.field j "long_prompt" with
      | None -> Ok None
      | Some tier ->
        let%bind above = Json.int_field tier "above" in
        let%map input, output, cache_read = rates tier in
        Some Long_prompt.{ above; input; output; cache_read }
    in
    { input; output; cache_read; long_prompt }
  ;;
end

module Image_limit = struct
  type t =
    { max_bytes : int
    ; max_dimension : int
    }
  [@@deriving sexp_of, equal]

  let of_json j =
    let open Or_error.Let_syntax in
    let%bind max_bytes = Json.int_field j "max_bytes" in
    let%map max_dimension = Json.int_field j "max_dimension" in
    { max_bytes; max_dimension }
  ;;
end

type t =
  { id : string
  ; provider : string
  ; key : string
  ; name : string
  ; context_window : int
  ; max_output : int
  ; supports_thinking : bool
  ; thinking_options : string list
  ; thinking_default : string option
  ; cost : Cost.t
  ; image_limit : Image_limit.t option [@sexp.option]
  ; legacy : bool [@sexp.bool]
  }
[@@deriving sexp_of, equal]

let cost_usd t (usage : Usage.t) =
  let per_m tokens price = tokens *. price /. 1e6 in
  let input, output, cache_read =
    match t.cost.long_prompt with
    | Some long when Float.(usage.input > of_int long.above) ->
      long.input, long.output, long.cache_read
    | Some _ | None -> t.cost.input, t.cost.output, t.cost.cache_read
  in
  per_m (usage.input -. usage.cache_read) input
  +. per_m usage.cache_read cache_read
  +. per_m usage.output output
;;

let label_of_id key =
  let parts = String.split key ~on:'/' in
  (* Old turns may have no catalog. Split the namespace from an ID, but
     leave text that already looks like a display name alone. *)
  let is_slug part =
    (not (String.is_empty part))
    && String.for_all part ~f:(fun c ->
      Char.is_lowercase c || Char.is_digit c || String.contains "-_.:" c)
  in
  if
    (List.length parts > 1 || String.contains key '-' || String.contains key '_')
    && List.for_all parts ~f:is_slug
  then
    List.last_exn parts
    |> String.split_on_chars ~on:[ '-'; '_' ]
    |> List.filter ~f:(Fn.non String.is_empty)
    |> List.map ~f:(function
      | "gpt" -> "GPT"
      | "oss" -> "OSS"
      | "deepseek" -> "DeepSeek"
      | word -> String.capitalize word)
    |> function
    | [] -> key
    | words -> String.concat ~sep:" " words
  else key
;;

let display_name t =
  if String.equal t.name t.id || String.equal t.name t.key
  then label_of_id t.name
  else (
    (* The native and Codex catalogs punctuate GPT versions differently.
       Only normalise a name that spells out the versioned ID itself. *)
    match String.chop_prefix t.id ~prefix:"gpt-" with
    | Some version
      when (not (String.is_empty version))
           && Char.is_digit version.[0]
           && String.contains version '-'
           && String.equal
                (String.tr
                   (String.lowercase t.name)
                   ~target:' '
                   ~replacement:'-')
                t.id -> label_of_id t.id
    | _ -> t.name)
;;

let display_names models =
  let keys =
    List.map models ~f:(fun t -> t.key, display_name t)
    |> String.Map.of_alist_reduce ~f:(fun first _ -> first)
  in
  (* Native history can also carry bare IDs. Don't guess the provider if
     two catalog entries disagree on what to call the same ID. *)
  List.filter models ~f:(fun t -> not (String.contains t.id '/'))
  |> List.map ~f:(fun t -> t.id, Map.find_exn keys t.key)
  |> String.Map.of_alist_multi
  |> Map.fold ~init:keys ~f:(fun ~key ~data names ->
    match List.dedup_and_sort data ~compare:String.compare with
    | [ name ] when not (Map.mem names key) -> Map.set names ~key ~data:name
    | _ -> names)
;;

let of_json j =
  let open Or_error.Let_syntax in
  let%bind id = Json.string_field j "id" in
  let%bind provider = Json.string_field j "provider" in
  let%bind key = Json.string_field j "key" in
  let%bind name = Json.string_field j "name" in
  let%bind context_window = Json.int_field j "context_window" in
  let%bind max_output = Json.int_field j "max_output" in
  let%bind supports_thinking = Json.bool_field j "supports_thinking" in
  let%bind thinking_options =
    Json.optional_list_field j "thinking_options" ~f:(function
      | `String s -> Ok s
      | _ -> Or_error.error_string "thinking_options: expected strings")
  in
  let%bind thinking_default = Json.string_opt_field j "thinking_default" in
  let%bind cost = Json.object_field j "cost" >>= Cost.of_json in
  let%bind legacy = Json.bool_default_field j "legacy" ~default:false in
  let%map image_limit =
    match Json.field j "image_limit" with
    | None -> Ok None
    | Some limit -> Image_limit.of_json limit >>| Option.some
  in
  { id
  ; provider
  ; key
  ; name
  ; context_window
  ; max_output
  ; supports_thinking
  ; thinking_options
  ; thinking_default
  ; cost
  ; image_limit
  ; legacy
  }
;;
