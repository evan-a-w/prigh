open! Core
open! Import

module Command = struct
  type t =
    | New of string option
    | Model of string option
    | Engine of string option
    | Thinking of string option
    | Host of string option
    | Abort
    | Status
    | Help
  [@@deriving sexp_of, equal]
end

(* Tracks whether we are currently inside a triple-backtick code fence
   (and the language info string on its opening line, if any). *)
let update_fence_state state line =
  let trimmed = String.lstrip line in
  if String.is_prefix trimmed ~prefix:"```"
  then (
    match state with
    | None ->
      let rest = String.drop_prefix trimmed 3 |> String.strip in
      (* Inline single-line fenced block like ```code``` closes itself. *)
      if String.is_substring rest ~substring:"```" then None else Some rest
    | Some _ -> None)
  else state
;;

let fence_state_of_text ~initial text =
  String.split_lines text |> List.fold ~init:initial ~f:update_fence_state
;;

let find_split_point s ~limit =
  let len = String.length s in
  if len <= limit
  then len
  else (
    let window = String.prefix s limit in
    (* Prefer paragraph break, then newline, then space, then hard cut. *)
    match String.substr_index_all window ~may_overlap:false ~pattern:"\n\n" with
    | _ :: _ as idxs ->
      let last = List.last_exn idxs in
      if last > 0 then last + 1 else limit
    | [] ->
      (match String.rindex window '\n' with
       | Some i when i > 0 -> i + 1
       | _ ->
         (match String.rindex window ' ' with
          | Some i when i > 0 -> i + 1
          | _ -> limit)))
;;

let chunk_message ?(max_len = 2000) text =
  let text = String.strip text in
  if String.is_empty text
  then []
  else (
    let max_len = Int.max max_len 20 in
    let close_fence = "\n```" in
    let close_len = String.length close_fence in
    let rec loop acc ~fence remaining =
      let remaining =
        match fence with
        | None -> String.lstrip remaining ~drop:(Char.equal '\n')
        | Some _ -> remaining
      in
      if String.is_empty remaining
      then List.rev acc
      else (
        let prefix =
          match fence with
          | None -> ""
          | Some lang -> "```" ^ lang ^ "\n"
        in
        let prefix_len = String.length prefix in
        let available_no_close = max_len - prefix_len in
        if String.length remaining <= available_no_close
        then (
          let chunk = prefix ^ remaining in
          List.rev (chunk :: acc))
        else (
          (* Reserve room for a closing fence in case we split inside a fence. *)
          let available = Int.max 1 (max_len - prefix_len - close_len) in
          let cut = find_split_point remaining ~limit:available in
          let cut = Int.max 1 (Int.min cut (String.length remaining)) in
          let piece = String.prefix remaining cut in
          let rest = String.drop_prefix remaining cut in
          let piece_trimmed = String.rstrip piece ~drop:(Char.equal '\n') in
          let next_fence = fence_state_of_text ~initial:fence piece_trimmed in
          let chunk =
            match next_fence with
            | None -> prefix ^ piece_trimmed
            | Some _ -> prefix ^ piece_trimmed ^ close_fence
          in
          loop (chunk :: acc) ~fence:next_fence rest))
    in
    loop [] ~fence:None text)
;;

let strip_mention ~bot_id text =
  let m1 = "<@" ^ bot_id ^ ">" in
  let m2 = "<@!" ^ bot_id ^ ">" in
  if
    String.is_substring text ~substring:m1
    || String.is_substring text ~substring:m2
  then (
    let cleaned =
      text
      |> String.substr_replace_all ~pattern:m1 ~with_:""
      |> String.substr_replace_all ~pattern:m2 ~with_:""
      |> String.strip
    in
    Some cleaned)
  else None
;;

let thread_name_of_prompt ?(max_len = 60) text =
  let collapsed =
    String.split_on_chars text ~on:[ '\n'; '\r'; '\t'; ' ' ]
    |> List.filter ~f:(Fn.non String.is_empty)
    |> String.concat ~sep:" "
    |> String.strip
  in
  if String.is_empty collapsed
  then "prigh session"
  else if String.length collapsed <= max_len
  then collapsed
  else (
    let cut =
      let sub = String.prefix collapsed max_len in
      match String.rindex sub ' ' with
      | Some i when i >= max_len / 2 -> String.prefix sub i
      | _ -> sub
    in
    String.rstrip cut)
;;

let parse_command text =
  let trimmed = String.strip text in
  if not (String.is_prefix trimmed ~prefix:"/")
  then None
  else (
    let cmd, arg =
      match String.lsplit2 trimmed ~on:' ' with
      | None -> trimmed, None
      | Some (c, rest) ->
        let rest = String.strip rest in
        c, if String.is_empty rest then None else Some rest
    in
    match String.lowercase cmd with
    | "/new" -> Some (Command.New arg)
    | "/model" -> Some (Command.Model arg)
    | "/engine" -> Some (Command.Engine arg)
    | "/thinking" -> Some (Command.Thinking arg)
    | "/host" -> Some (Command.Host arg)
    | "/stop" | "/abort" -> Some Command.Abort
    | "/status" -> Some Command.Status
    | "/help" -> Some Command.Help
    | _ -> None)
;;

let parse_approval_reply text =
  match String.lowercase (String.strip text) with
  | "yes" | "y" | "allow" -> Some true
  | "no" | "n" | "deny" -> Some false
  | _ -> None
;;

let format_model_origin ~provider =
  let p = String.lowercase provider in
  if
    String.is_prefix p ~prefix:"acp:"
    || String.is_prefix p ~prefix:"bridge:"
    || String.equal p "google-antigravity"
    || String.equal p "claude"
    || String.equal p "codex"
  then "@ bridge"
  else if String.is_prefix p ~prefix:"host:"
  then "@ host"
  else "@ native"
;;

let help_text =
  String.concat
    ~sep:"\n"
    [ "**prigh Discord commands**"
    ; "`/new [engine]` — start a fresh prigh session for this thread/DM"
    ; "`/model [query]` — show current model and list models, or switch model"
    ; "`/engine [native|bridge|host|<adapter>]` — show or switch engine/adapter"
    ; "`/thinking [off|low|medium|high|xhigh]` — set thinking level"
    ; "`/host [name]` — show or switch active tool host"
    ; "`/stop` or `/abort` — abort the current turn"
    ; "`/status` — show session id, engine, model, thinking, and host"
    ; "`/help` — show this help"
    ]
;;
