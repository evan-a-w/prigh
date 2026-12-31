open! Core
open! Import

let fixed = [ "codex"; "claude" ]

let rec is_adapter adapter =
  match String.chop_prefix adapter ~prefix:"backend:" with
  | Some rest -> is_adapter rest
  | None ->
    List.mem fixed adapter ~equal:String.equal
    || String.is_prefix adapter ~prefix:"acp:"
;;

let default_id = "default"

let name ~adapter model =
  sprintf "%s/%s" adapter (Option.value model ~default:default_id)
;;

let is_external name =
  match String.lsplit2 name ~on:'/' with
  | Some (adapter, _) -> is_adapter adapter
  | None -> false
;;

let parse_spec s =
  let s = String.strip s in
  match String.lsplit2 s ~on:'/' with
  | Some (adapter, id) when is_adapter adapter ->
    let id = String.strip id in
    if String.is_empty id
    then Some (Or_error.errorf "empty model name for %s" adapter)
    else (
      match Adapter_id.of_string adapter with
      | Ok ((Codex | Claude | Acp _ | Backend _) as adapter_id) ->
        Some (Ok (adapter_id, id))
      | Ok Prigh -> None
      | Error _ as e -> Some e)
  | Some _ -> None
  | None
    when String.is_prefix s ~prefix:"acp:"
         || String.is_prefix s ~prefix:"backend:" ->
    (match Adapter_id.of_string s with
     | Ok ((Acp _ | Backend _) as adapter_id) ->
       Some (Ok (adapter_id, default_id))
     | Ok (Codex | Claude | Prigh) -> None
     | Error _ as e -> Some e)
  | None -> None
;;

(* The windows of the model families harnesses run, by a word of their id
   or name (the first that matches): Gemini 3.x has 1M tokens, Claude 4.x 200k, GPT-OSS 128k. *)
let known_windows =
  [ "1m context", 1_000_000
  ; "[1m]", 1_000_000
  ; "gemini", 1_048_576
  ; "claude", 200_000
  ; "sonnet", 200_000
  ; "opus", 200_000
  ; "haiku", 200_000
  ; "gpt-oss", 131_072
  ]
;;

let known_window ~id ~name =
  let text = String.lowercase (id ^ " " ^ Option.value name ~default:"") in
  List.find_map known_windows ~f:(fun (word, window) ->
    Option.some_if (String.is_substring text ~substring:word) window)
;;

let normalise s =
  String.lowercase s
  |> String.map ~f:(function
    | ' ' | '.' -> '-'
    | c -> c)
;;

(* Claude Code needs an explicit 1M selection for Opus and Sonnet 4.6. *)
let claude_window s =
  let id = String.chop_prefix_if_exists (normalise s) ~prefix:"claude-" in
  match id with
  | "opus-4-6" | "sonnet-4-6" -> Some 200_000
  | _ ->
    Option.map
      (Model.find ("anthropic/claude-" ^ id))
      ~f:(fun m -> m.context_window)
;;

let antigravity_512k s =
  let s = normalise s in
  List.exists
    [ "gemini-neon"; "gemini-4-neon"; "gemini-helium"; "gemini-4-helium" ]
    ~f:(fun id -> String.equal s id || String.is_prefix s ~prefix:(id ^ "-"))
;;

let window ~adapter ~id ~name ~resolved =
  let adapter = String.chop_prefix_if_exists adapter ~prefix:"backend:" in
  let family = known_window ~id ~name in
  match adapter, family with
  | _, Some 1_000_000 -> 1_000_000
  | "acp:antigravity", _
    when antigravity_512k id || Option.exists name ~f:antigravity_512k ->
    512_000
  | "claude", _ ->
    let window =
      match resolved with
      | Some canonical
        when String.is_suffix (String.lowercase canonical) ~suffix:"[1m]" ->
        Some 1_000_000
      | Some canonical -> claude_window canonical
      | None ->
        Option.first_some (claude_window id) (Option.bind name ~f:claude_window)
    in
    Option.value (Option.first_some window family) ~default:200_000
  | _, Some window -> window
  | "codex", None ->
    (* Codex reports the effective window. Only its raw catalogue needs scaling. *)
    (match Model.find ("openai-codex/" ^ id) with
     | Some m -> m.context_window * 95 / 100
     | None -> 200_000)
  | _, None -> 0
;;

let claude_versions =
  [ "opus", "claude-opus-5-6", "Opus 5.6"
  ; "opus", "claude-opus-5-5", "Opus 5.5"
  ; "sonnet", "claude-sonnet-5-6", "Sonnet 5.6"
  ; "fable", "claude-fable-5-2", "Fable 5.2"
  ; "haiku", "claude-haiku-5-5", "Haiku 5.5"
  ]
;;

(* Only versioned, documented defaults. A CLI's current option can be
   a remembered user choice. See the model presets section of README.md. *)
let documented_effort ~adapter ~resolved ~name id : Thinking.Level.t option =
  let matches ids =
    let known s = List.mem ids (normalise s) ~equal:String.equal in
    match resolved with
    | Some canonical -> known canonical
    | None -> known id || Option.exists name ~f:known
  in
  match adapter with
  | "backend:claude" | "claude" ->
    let versions =
      List.concat_map claude_versions ~f:(fun (_, id, name) ->
        [ id; normalise name ])
    in
    Option.some_if (matches versions) Thinking.Level.Medium
  | "backend:acp:antigravity" | "acp:antigravity" ->
    if matches [ "gemini-helium"; "gemini-4-helium"; "gemini-4-neon" ]
    then Some Thinking.Level.High
    else Option.some_if (matches [ "gemini-4-hydrogen" ]) Thinking.Level.Medium
  | _ -> None
;;

let initial_thinking (m : Model.t) =
  let adapter = Provider_id.to_string m.provider in
  let%map.Option level =
    documented_effort ~adapter ~resolved:None ~name:None m.id
  in
  Thinking.On (Some level)
;;

let model
      ~adapter
      ?name
      ?resolved
      ?context_window
      ?(thinking_levels = [])
      ?(can_disable_thinking = false)
      ?(images = true)
      id
  : Model.t
  =
  { id
  ; provider = Custom adapter
  ; name = Option.value name ~default:id
  ; context_window =
      Option.value_or_thunk context_window ~default:(fun () ->
        window ~adapter ~id ~name ~resolved)
  ; max_output = 0
  ; thinking_levels
  ; can_disable_thinking
  ; thinking_default =
      Option.bind
        (documented_effort ~adapter ~resolved ~name id)
        ~f:(fun level ->
          Option.some_if
            (List.mem thinking_levels level ~equal:Thinking.Level.equal)
            (Thinking.On (Some level)))
  ; thinking_style = Effort { off_is_none = false }
  ; cost = { input = 0.; output = 0.; cache_read = 0.; long_prompt = None }
  ; supports_images = images
  ; native_computer = None
  ; legacy = false
  }
;;

(* Before the harness lists its models: the levels every model of it takes
   (Claude Code's are budgets prigh sets). *)
let placeholder ~adapter ~name =
  match adapter with
  | "claude" ->
    model
      ~adapter
      ~name
      ~thinking_levels:[ Low; Medium; High; Max ]
      ~can_disable_thinking:true
      default_id
  | "codex" ->
    model ~adapter ~name ~thinking_levels:[ Low; Medium; High ] default_id
  | _ -> model ~adapter ~name default_id
;;

let pending ~adapter = placeholder ~adapter ~name:"loading models…"
let unlisted ~adapter = placeholder ~adapter ~name:"its own model"
let is_placeholder (m : Model.t) = String.equal m.id default_id

let of_adapter ~adapter (m : Model.t) =
  match m.provider with
  | Custom a -> String.equal a adapter
  | Anthropic | Openai | Openai_codex | Deepseek | Google_antigravity -> false
;;

let adapter (m : Model.t) =
  match m.provider with
  | Custom name when is_adapter name ->
    (match Adapter_id.of_string name with
     | Ok ((Codex | Claude | Acp _ | Backend _) as adapter) -> Some adapter
     | Ok Prigh | Error _ -> None)
  | Custom _ | Anthropic | Openai | Openai_codex | Deepseek | Google_antigravity
    -> None
;;

let native_id (m : Model.t) =
  match m.provider with
  | Custom a when is_adapter a && not (String.equal m.id default_id) ->
    Some m.id
  | Custom _ | Anthropic | Openai | Openai_codex | Deepseek | Google_antigravity
    -> None
;;

let restore ~adapter ~models key =
  match String.chop_prefix key ~prefix:(adapter ^ "/") with
  | None -> None
  | Some id ->
    (match List.find models ~f:(fun (m : Model.t) -> String.equal m.id id) with
     | Some m -> Some m
     | None when String.equal id default_id ->
       (* Recorded before prigh named the harness's default: the model it
          stands for, once listed. *)
       List.find models ~f:(Fn.non is_placeholder)
     | None -> Some (model ~adapter id))
;;

let same_model a b =
  let slug s =
    String.lowercase s
    |> String.map ~f:(fun c ->
      if Char.is_alphanum c || Char.equal c '.' then c else '-')
    |> fun s -> Option.value (String.chop_prefix s ~prefix:"claude-") ~default:s
  in
  let longer_by a b =
    match String.chop_prefix b ~prefix:(a ^ "-") with
    | None -> false
    | Some rest ->
      String.is_prefix rest ~prefix:"-"
      || (String.length rest = 8 && String.for_all rest ~f:Char.is_digit)
  in
  let a = slug a
  and b = slug b in
  String.equal a b || longer_by a b || longer_by b a
;;

let resolve ~adapter ~models query =
  let raw = String.strip query in
  let q =
    Option.value (String.chop_prefix raw ~prefix:(adapter ^ "/")) ~default:raw
    |> String.strip
  in
  if String.is_empty q
  then Or_error.errorf "empty model name for %s" adapter
  else (
    let real =
      Option.value models ~default:[] |> List.filter ~f:(Fn.non is_placeholder)
    in
    match real with
    | [] -> Ok q
    | real ->
      let lower = String.lowercase q in
      let find_first preds =
        List.find_map preds ~f:(fun pred -> List.find real ~f:pred)
      in
      (match
         find_first
           [ (fun (m : Model.t) -> String.Caseless.equal m.id q)
           ; (fun (m : Model.t) -> String.Caseless.equal m.name q)
           ; (fun (m : Model.t) -> same_model m.id q || same_model m.name q)
           ]
       with
       | Some m -> Ok m.id
       | None ->
         let matches =
           List.filter real ~f:(fun (m : Model.t) ->
             String.is_prefix (String.lowercase m.id) ~prefix:lower
             || String.is_prefix (String.lowercase m.name) ~prefix:lower)
         in
         (match matches with
          | [ m ] -> Ok m.id
          | _ :: _ as several ->
            Or_error.errorf
              "model %S is ambiguous on %s (%s): name one of them"
              query
              adapter
              (String.concat
                 ~sep:", "
                 (List.map several ~f:(fun (m : Model.t) -> m.id)))
          | [] ->
            let closest =
              List.stable_sort real ~compare:(fun (a : Model.t) b ->
                Int.compare
                  (Int.min
                     (Edit_distance.caseless a.id q)
                     (Edit_distance.caseless a.name q))
                  (Int.min
                     (Edit_distance.caseless b.id q)
                     (Edit_distance.caseless b.name q)))
            in
            Or_error.errorf
              "unknown model %S for %s (available: %s)"
              query
              adapter
              (String.concat
                 ~sep:", "
                 (List.map closest ~f:(fun (m : Model.t) ->
                    if String.equal m.name m.id
                    then m.id
                    else sprintf "%s (%s)" m.id m.name))))))
;;
