open! Core
open! Import

module Command = struct
  type t =
    | New of string option
    | Sessions
    | Session of string option
    | Archive
    | Init_server of { force : bool }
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

let slugify_raw ~max_len text =
  let buf = Buffer.create (Int.min (String.length text) max_len) in
  let prev_dash = ref true in
  String.iter (String.lowercase text) ~f:(fun c ->
    if Buffer.length buf < max_len
    then
      if Char.is_alphanum c
      then (
        Buffer.add_char buf c;
        prev_dash := false)
      else if not !prev_dash
      then (
        Buffer.add_char buf '-';
        prev_dash := true));
  String.rstrip (Buffer.contents buf) ~drop:(Char.equal '-')
;;

let channel_slug_of_prompt ?(max_len = 40) ~fallback text =
  let max_len = Int.clamp_exn max_len ~min:1 ~max:90 in
  let slug = slugify_raw ~max_len text in
  if not (String.is_empty slug)
  then slug
  else (
    let fb = slugify_raw ~max_len fallback in
    if not (String.is_empty fb) then fb else "session")
;;

let category_name_of_user ~username ~user_id =
  let clean =
    String.strip username
    |> String.filter ~f:(fun c ->
      Char.is_alphanum c
      || Char.equal c '-'
      || Char.equal c '_'
      || Char.equal c ' ')
    |> String.strip
  in
  let label = if String.is_empty clean then user_id else clean in
  let full = "prigh-" ^ label in
  if String.length full <= 60 then full else String.prefix full 60
;;

let short_session_id id =
  if String.length id <= 8 then id else String.prefix id 8
;;

let format_sessions_list ?(limit = 15) ~current_session_id sessions =
  let shown = List.take sessions limit in
  if List.is_empty shown
  then "No sessions found."
  else (
    let lines =
      List.mapi shown ~f:(fun i (s : Prigh_rpc.Session_info.t) ->
        let marker =
          match current_session_id with
          | Some cur when String.equal cur s.id -> " *(current)*"
          | _ -> ""
        in
        sprintf
          "%d. `%s` — %s%s"
          (i + 1)
          (short_session_id s.id)
          (Prigh_rpc.Session_info.display_title s)
          marker)
    in
    "**Recent sessions**\n"
    ^ String.concat ~sep:"\n" lines
    ^ "\nUse `/session <index|id>` to switch or open a session.")
;;

let resolve_session_query ~sessions query =
  let q = String.strip query in
  if String.is_empty q
  then Or_error.error_string "Please provide a session index or ID."
  else (
    match Int.of_string_opt q with
    | Some idx when idx >= 1 && idx <= List.length sessions ->
      Ok (List.nth_exn sessions (idx - 1))
    | _ ->
      (match
         List.find sessions ~f:(fun (s : Prigh_rpc.Session_info.t) ->
           String.equal s.id q || String.equal s.path q)
       with
       | Some s -> Ok s
       | None ->
         let q_lower = String.lowercase q in
         (match
            List.filter sessions ~f:(fun (s : Prigh_rpc.Session_info.t) ->
              String.is_prefix (String.lowercase s.id) ~prefix:q_lower)
          with
          | [ s ] -> Ok s
          | [] -> Or_error.errorf "No session matching `%s`." q
          | matches ->
            let ids =
              List.take matches 5
              |> List.map ~f:(fun (s : Prigh_rpc.Session_info.t) ->
                "`" ^ short_session_id s.id ^ "`")
              |> String.concat ~sep:", "
            in
            Or_error.errorf "Ambiguous session prefix `%s` (matches: %s)." q ids)))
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
    | "/sessions" -> Some Command.Sessions
    | "/session" | "/open" -> Some (Command.Session arg)
    | "/archive" -> Some Command.Archive
    | "/init-server" ->
      let force =
        match arg with
        | Some a ->
          let a = String.lowercase a in
          String.equal a "--force"
          || String.equal a "-f"
          || String.equal a "force"
        | None -> false
      in
      Some (Command.Init_server { force })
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
    String.is_prefix p ~prefix:"backend:"
    || String.is_prefix p ~prefix:"acp:"
    || String.is_prefix p ~prefix:"bridge:"
    || String.equal p "google-antigravity"
    || String.equal p "claude"
    || String.equal p "codex"
  then "@ bridge"
  else if String.is_prefix p ~prefix:"host:"
  then "@ host"
  else "@ API"
;;

let help_text =
  String.concat
    ~sep:"\n"
    [ "**prigh Discord commands**"
    ; "`/new [prompt|engine]` — start a fresh prigh session (or private \
       session channel in an initialized server)"
    ; "`/sessions` — list recent prigh sessions"
    ; "`/session <index|id>` (or `/open <index|id>`) — switch to or reopen an \
       existing prigh session"
    ; "`/archive` — archive and delete this private session channel (keeps the \
       prigh session saved)"
    ; "`/init-server [--force]` — initialize this Discord server with per-user \
       private session categories & channels (owner only)"
    ; "`/model [query]` — show current model and list models, or switch model"
    ; "`/engine [api|bridge|host|<adapter>]` — show or switch engine/adapter"
    ; "`/thinking [off|low|medium|high|xhigh]` — set thinking level"
    ; "`/host [name]` — show or switch active tool host"
    ; "`/stop` or `/abort` — abort the current turn"
    ; "`/status` — show session id, engine, model, thinking, and host"
    ; "`/help` — show this help"
    ]
;;
