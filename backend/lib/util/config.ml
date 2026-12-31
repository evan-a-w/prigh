open! Core
open! Import

module Notify = struct
  type t =
    | Off
    | Bell
    | Desktop
  [@@deriving sexp_of, equal, enumerate]

  let to_string = function
    | Off -> "off"
    | Bell -> "bell"
    | Desktop -> "desktop"
  ;;

  let of_string s =
    List.find all ~f:(fun t -> String.equal (to_string t) s)
    |> Result.of_option
         ~error:
           (Error.createf
              "config.notify must be \"off\", \"bell\" or \"desktop\", not %S"
              s)
  ;;
end

type t =
  { scoped_models : string list
  ; approval_mode : Approval_mode.t
  ; permissions : Approval.Rules.t
  ; default_model : string option
  ; default_preset : string option [@sexp.option]
  ; default_compact_percent : int option [@sexp.option]
  ; default_thinking : Thinking.t option
  ; fallback_models : string list
  ; default_cwd : string option
  ; default_host : string option
  ; worktrees_dir : string
  ; max_budget_usd : float option
  ; resume_on_limit_reset : bool
  ; ask_user_timeout_seconds : float
  ; archive_after_days : float
  ; notify : Notify.t
  ; snippets : Snippet.t list
  ; auto_background_seconds : float
  ; generate_model : string option
  ; mask_observations : bool
  ; computer_screenshots : int
  ; computer_screenshots_max : int
  ; computer_native : bool
  ; computer_stop_on_input : bool
  ; computer_stop_keybind : string option
  ; computer_monitor : string option
  ; compact_at_tokens : int
  ; compaction_model : string option
  ; naming_model : string option
  ; approval_model : string option
  ; memory_note_max_bytes : int option
  ; memory_max_notes : int option
  ; trace : Trace.Level.t
  }
[@@deriving sexp_of]

let default_worktrees_dir = "~/.prigh/worktrees"
let default_computer_stop_keybind = "Ctrl+Shift+Escape"

let parse_stop_key token =
  let lower = String.lowercase token in
  if String.length lower = 1
  then (
    let c = lower.[0] in
    if Char.is_lowercase c
    then Some (String.of_char (Char.uppercase c))
    else if Char.is_digit c
    then Some (String.of_char c)
    else None)
  else (
    match String.chop_prefix lower ~prefix:"f" with
    | Some rest
      when (not (String.is_empty rest)) && String.for_all rest ~f:Char.is_digit
      ->
      (match Int.of_string_opt rest with
       | Some n when n >= 1 && n <= 12 -> Some (sprintf "F%d" n)
       | _ -> None)
    | _ ->
      (match lower with
       | "escape" | "esc" -> Some "Escape"
       | "space" | "spacebar" -> Some "Space"
       | "tab" -> Some "Tab"
       | "enter" | "return" -> Some "Enter"
       | "backspace" | "bksp" -> Some "Backspace"
       | "pause" -> Some "Pause"
       | "break" -> Some "Break"
       | "end" -> Some "End"
       | "home" -> Some "Home"
       | "delete" | "del" -> Some "Delete"
       | "insert" | "ins" -> Some "Insert"
       | "scrolllock" | "scroll_lock" -> Some "ScrollLock"
       | _ -> None))
;;

let validate_computer_stop_keybind s =
  let trimmed = String.strip s in
  if String.is_empty trimmed
  then
    Or_error.error_string
      "empty keybind: expected something like \"Ctrl+Shift+Escape\" or \
       \"Alt+F12\""
  else (
    let ctrl = ref false in
    let shift = ref false in
    let alt = ref false in
    let super = ref false in
    let key = ref None in
    let rec parse_tokens = function
      | [] ->
        (match !key with
         | None ->
           Or_error.errorf
             "invalid keybind %S: missing non-modifier key (e.g. \
              \"Ctrl+Shift+Escape\")"
             s
         | Some key ->
           let parts =
             List.filter_opt
               [ Option.some_if !ctrl "Ctrl"
               ; Option.some_if !shift "Shift"
               ; Option.some_if !alt "Alt"
               ; Option.some_if !super "Super"
               ; Some key
               ]
           in
           Ok (String.concat ~sep:"+" parts))
      | raw :: rest ->
        let tok = String.strip raw in
        if String.is_empty tok
        then Or_error.errorf "invalid keybind %S: empty key name around '+'" s
        else (
          match String.lowercase tok with
          | "ctrl" | "control" ->
            if !ctrl
            then Or_error.errorf "invalid keybind %S: duplicate Ctrl modifier" s
            else (
              ctrl := true;
              parse_tokens rest)
          | "shift" ->
            if !shift
            then
              Or_error.errorf "invalid keybind %S: duplicate Shift modifier" s
            else (
              shift := true;
              parse_tokens rest)
          | "alt" | "option" | "opt" ->
            if !alt
            then Or_error.errorf "invalid keybind %S: duplicate Alt modifier" s
            else (
              alt := true;
              parse_tokens rest)
          | "super" | "meta" | "cmd" | "command" | "win" | "windows" ->
            if !super
            then
              Or_error.errorf "invalid keybind %S: duplicate Super modifier" s
            else (
              super := true;
              parse_tokens rest)
          | _ ->
            (match parse_stop_key tok with
             | None ->
               Or_error.errorf
                 "unknown key %S in keybind %S: use modifiers (Ctrl, Shift, \
                  Alt, Super) and a key (A-Z, 0-9, Escape, F1-F12, Space, Tab, \
                  Enter, Backspace, Pause, Break, End, Home, Delete, Insert, \
                  ScrollLock)"
                 tok
                 s
             | Some parsed ->
               if Option.is_some !key
               then
                 Or_error.errorf
                   "invalid keybind %S: expected only one non-modifier key"
                   s
               else (
                 key := Some parsed;
                 parse_tokens rest)))
    in
    parse_tokens (String.split trimmed ~on:'+'))
;;

let default =
  { scoped_models = []
  ; approval_mode = Auto
  ; permissions = Approval.Rules.empty
  ; default_model = None
  ; default_preset = None
  ; default_compact_percent = None
  ; default_thinking = None
  ; fallback_models = []
  ; default_cwd = None
  ; default_host = None
  ; worktrees_dir = default_worktrees_dir
  ; max_budget_usd = None
  ; resume_on_limit_reset = true
  ; ask_user_timeout_seconds = 300.
  ; archive_after_days = 7.
  ; notify = Bell
  ; snippets = []
  ; auto_background_seconds = 30.
  ; generate_model = None
  ; mask_observations = true
  ; computer_screenshots = 3
  ; computer_screenshots_max = 8
  ; computer_native = true
  ; computer_stop_on_input = true
  ; computer_stop_keybind = Some default_computer_stop_keybind
  ; computer_monitor = None
  ; compact_at_tokens = 0
  ; compaction_model = None
  ; naming_model = None
  ; approval_model = None
  ; memory_note_max_bytes = None
  ; memory_max_notes = None
  ; trace = Default
  }
;;

let auto_background t =
  Option.some_if
    Float.(t.auto_background_seconds > 0.)
    t.auto_background_seconds
;;

let ask_user_timeout t =
  Option.some_if
    Float.(t.ask_user_timeout_seconds > 0.)
    t.ask_user_timeout_seconds
;;

let compact_at t = Option.some_if (t.compact_at_tokens > 0) t.compact_at_tokens

let start_model t =
  match t.default_model with
  | Some _ as model -> model
  | None -> List.hd t.fallback_models
;;

let path ~home = Filename.concat home ".prigh/config.json"

let to_json t =
  let option f = Option.value_map ~default:`Null ~f in
  `Object
    ([ ( "scoped_models"
       , `Array (List.map t.scoped_models ~f:(fun s -> `String s)) )
     ; "approval_mode", `String (Approval_mode.to_string t.approval_mode)
     ; "permissions", Approval.Rules.to_json t.permissions
     ; "default_model", option (fun s -> `String s) t.default_model
     ; ( "default_thinking"
       , option (fun th -> `String (Thinking.to_string th)) t.default_thinking )
     ; ( "fallback_models"
       , `Array (List.map t.fallback_models ~f:(fun s -> `String s)) )
     ; "default_cwd", option (fun s -> `String s) t.default_cwd
     ; "default_host", option (fun s -> `String s) t.default_host
     ; "worktrees_dir", `String t.worktrees_dir
     ; "max_budget_usd", option Json_number.of_float t.max_budget_usd
     ; ( "resume_on_limit_reset"
       , if t.resume_on_limit_reset then `True else `False )
     ; ( "ask_user_timeout_seconds"
       , Json_number.of_float t.ask_user_timeout_seconds )
     ; "archive_after_days", Json_number.of_float t.archive_after_days
     ; "notify", `String (Notify.to_string t.notify)
     ; "snippets", `Array (List.map t.snippets ~f:Snippet.to_json)
     ; "auto_background_seconds", Json_number.of_float t.auto_background_seconds
     ; "generate_model", option (fun s -> `String s) t.generate_model
     ; ("mask_observations", if t.mask_observations then `True else `False)
     ; "computer_screenshots", `Number (Int.to_string t.computer_screenshots)
     ; ( "computer_screenshots_max"
       , `Number (Int.to_string t.computer_screenshots_max) )
     ; ("computer_native", if t.computer_native then `True else `False)
     ; ( "computer_stop_on_input"
       , if t.computer_stop_on_input then `True else `False )
     ; ( "computer_stop_keybind"
       , option (fun s -> `String s) t.computer_stop_keybind )
     ; "computer_monitor", option (fun s -> `String s) t.computer_monitor
     ; "compact_at_tokens", `Number (Int.to_string t.compact_at_tokens)
     ; "compaction_model", option (fun s -> `String s) t.compaction_model
     ; "naming_model", option (fun s -> `String s) t.naming_model
     ; "approval_model", option (fun s -> `String s) t.approval_model
     ; ( "memory_note_max_bytes"
       , option (fun n -> `Number (Int.to_string n)) t.memory_note_max_bytes )
     ; ( "memory_max_notes"
       , option (fun n -> `Number (Int.to_string n)) t.memory_max_notes )
     ; "trace", `String (Trace.Level.to_string t.trace)
     ]
     @ Option.to_list
         (Option.map t.default_preset ~f:(fun id ->
            "default_preset", `String id))
     @ Option.to_list
         (Option.map t.default_compact_percent ~f:(fun n ->
            "default_compact_percent", `Number (Int.to_string n))))
;;

let of_json json =
  match json with
  | `Object fields ->
    let open Or_error.Let_syntax in
    let find name = List.Assoc.find fields ~equal:String.equal name in
    let strings name =
      let error () =
        Or_error.errorf "config.%s must be an array of strings" name
      in
      match find name with
      | None -> Ok []
      | Some (`Array items) ->
        Or_error.all
          (List.map items ~f:(function
             | `String s -> Ok s
             | _ -> error ()))
      | Some _ -> error ()
    in
    let%bind scoped_models = strings "scoped_models" in
    let%bind fallback_models = strings "fallback_models" in
    let%bind default_cwd =
      match find "default_cwd" with
      | None | Some `Null -> Ok None
      | Some (`String "") -> Ok None
      | Some (`String s) -> Ok (Some s)
      | Some _ -> Or_error.error_string "config.default_cwd must be a string"
    in
    let%bind default_host =
      match find "default_host" with
      | None | Some `Null | Some (`String "") -> Ok None
      | Some (`String s) -> Ok (Some s)
      | Some _ ->
        Or_error.error_string
          "config.default_host must be a tool host's id (or null: where you \
           are)"
    in
    let%bind worktrees_dir =
      match find "worktrees_dir" with
      | None | Some `Null | Some (`String "") -> Ok default_worktrees_dir
      | Some (`String s) -> Ok s
      | Some _ -> Or_error.error_string "config.worktrees_dir must be a string"
    in
    (* [confirm_tools] is what [approval_mode] replaced: on is [ask], off
       is [auto]. *)
    let%bind approval_mode =
      match find "approval_mode", find "confirm_tools" with
      | Some (`String s), _ ->
        Approval_mode.of_string s |> Or_error.tag ~tag:"config.approval_mode"
      | Some _, _ ->
        Or_error.error_string "config.approval_mode must be a string"
      | None, (None | Some `False) -> Ok Approval_mode.Auto
      | None, Some `True -> Ok Approval_mode.Ask
      | None, Some _ ->
        Or_error.error_string "config.confirm_tools must be a boolean"
    in
    (* A legacy chat could have Full access underneath it. *)
    let approval_mode =
      match find "default_chat_mode" with
      | Some `True -> Approval_mode.Ask
      | _ -> approval_mode
    in
    let%bind permissions =
      Or_error.map
        (Approval.Rules.of_json
           (Option.value (find "permissions") ~default:`Null))
        ~f:fst
    in
    let%bind archive_after_days =
      let error () =
        Or_error.error_string
          "config.archive_after_days must be a number of days (0: never)"
      in
      match find "archive_after_days" with
      | None | Some `Null -> Ok default.archive_after_days
      | Some (`Number n) ->
        (match Float.of_string_opt n with
         | Some days when Float.(days >= 0.) && Float.is_finite days -> Ok days
         | Some _ | None -> error ())
      | Some _ -> error ()
    in
    let%bind auto_background_seconds =
      let error () =
        Or_error.error_string
          "config.auto_background_seconds must be a number of seconds (0: only \
           after 4m50s)"
      in
      match find "auto_background_seconds" with
      | None | Some `Null -> Ok default.auto_background_seconds
      | Some (`Number n) ->
        (match Float.of_string_opt n with
         | Some s when Float.(s >= 0.) && Float.is_finite s -> Ok s
         | Some _ | None -> error ())
      | Some _ -> error ()
    in
    let%bind ask_user_timeout_seconds =
      let error () =
        Or_error.error_string
          "config.ask_user_timeout_seconds must be a number of seconds (0: \
           never time out)"
      in
      match find "ask_user_timeout_seconds" with
      | None | Some `Null -> Ok default.ask_user_timeout_seconds
      | Some (`Number n) ->
        (match Float.of_string_opt n with
         | Some s when Float.(s >= 0.) && Float.is_finite s -> Ok s
         | Some _ | None -> error ())
      | Some _ -> error ()
    in
    let%bind default_model =
      match find "default_model" with
      | None | Some `Null -> Ok None
      | Some (`String s) -> Ok (Some s)
      | Some _ -> Or_error.error_string "config.default_model must be a string"
    in
    let%bind default_preset =
      match find "default_preset" with
      | None | Some `Null -> Ok None
      | Some (`String id) -> Ok (Some id)
      | _ -> Or_error.error_string "config.default_preset must be a string"
    in
    let%bind default_compact_percent =
      let invalid () =
        Or_error.error_string "default_compact_percent must be between 1 and 80"
      in
      match find "default_compact_percent" with
      | None | Some `Null -> Ok None
      | Some (`Number n) ->
        (match Int.of_string_opt n with
         | Some n when n >= 1 && n <= 80 -> Ok (Some n)
         | _ -> invalid ())
      | _ -> invalid ()
    in
    let%bind generate_model =
      match find "generate_model" with
      | None | Some `Null | Some (`String "") -> Ok None
      | Some (`String s) -> Ok (Some s)
      | Some _ ->
        Or_error.error_string
          "config.generate_model must be a model's name (or null: the \
           session's model)"
    in
    let%bind compaction_model =
      match find "compaction_model" with
      | None | Some `Null | Some (`String "") -> Ok None
      | Some (`String s) -> Ok (Some s)
      | Some _ ->
        Or_error.error_string
          "config.compaction_model must be a model's name (or null: the \
           session's model)"
    in
    let%bind naming_model =
      match find "naming_model" with
      | None | Some `Null | Some (`String "") -> Ok None
      | Some (`String s) -> Ok (Some s)
      | Some _ ->
        Or_error.error_string
          "config.naming_model must be a model's name (or null: \
           generate_model, else the session's model)"
    in
    let%bind approval_model =
      match find "approval_model" with
      | None | Some `Null | Some (`String "") -> Ok None
      | Some (`String s) -> Ok (Some s)
      | Some _ ->
        Or_error.error_string
          "config.approval_model must be a model's name (or null: the \
           session's model)"
    in
    let positive_int_opt name unit =
      let error () =
        Or_error.errorf
          "config.%s must be a positive whole number of %s (or null: default)"
          name
          unit
      in
      match find name with
      | None | Some `Null -> Ok None
      | Some (`Number n) ->
        (match Int.of_string_opt n with
         | Some n when n >= 1 -> Ok (Some n)
         | Some _ | None -> error ())
      | Some _ -> error ()
    in
    let%bind memory_note_max_bytes =
      positive_int_opt "memory_note_max_bytes" "bytes"
    in
    let%bind memory_max_notes = positive_int_opt "memory_max_notes" "notes" in
    let%bind compact_at_tokens =
      let error () =
        Or_error.error_string
          "config.compact_at_tokens must be a whole number of tokens (0: use \
           the session percentage or 60% of the model's window)"
      in
      match find "compact_at_tokens" with
      | None | Some `Null -> Ok default.compact_at_tokens
      | Some (`Number n) ->
        (match Int.of_string_opt n with
         | Some n when n >= 0 -> Ok n
         | Some _ | None -> error ())
      | Some _ -> error ()
    in
    let%bind max_budget_usd =
      match find "max_budget_usd" with
      | None | Some `Null -> Ok None
      | Some (`Number n) ->
        (match Float.of_string_opt n with
         | Some usd when Float.(usd > 0.) && Float.is_finite usd ->
           Ok (Some usd)
         | Some _ | None ->
           Or_error.error_string
             "config.max_budget_usd must be a positive number of dollars (or \
              null for none)")
      | Some _ ->
        Or_error.error_string
          "config.max_budget_usd must be a number of dollars (or null for none)"
    in
    let%bind resume_on_limit_reset =
      match find "resume_on_limit_reset" with
      | None | Some `Null -> Ok true
      | Some `True -> Ok true
      | Some `False -> Ok false
      | Some _ ->
        Or_error.error_string "config.resume_on_limit_reset must be a boolean"
    in
    let%bind mask_observations =
      match find "mask_observations" with
      | None | Some `Null -> Ok default.mask_observations
      | Some `True -> Ok true
      | Some `False -> Ok false
      | Some _ ->
        Or_error.error_string "config.mask_observations must be a boolean"
    in
    let%bind computer_screenshots =
      let error () =
        Or_error.error_string
          "config.computer_screenshots must be a whole number, 0 or more (the \
           latest screenshots of the computer tool sent to the model)"
      in
      match find "computer_screenshots" with
      | None | Some `Null -> Ok default.computer_screenshots
      | Some (`Number n) ->
        (match Int.of_string_opt n with
         | Some n when n >= 0 -> Ok n
         | Some _ | None -> error ())
      | Some _ -> error ()
    in
    let%bind computer_screenshots_max =
      let error () =
        Or_error.errorf
          "config.computer_screenshots_max must be a whole number, at least \
           computer_screenshots (%d): screenshots pile up to it, then all but \
           the latest computer_screenshots are omitted at once"
          computer_screenshots
      in
      match find "computer_screenshots_max" with
      | None | Some `Null ->
        Ok (Int.max computer_screenshots default.computer_screenshots_max)
      | Some (`Number n) ->
        (match Int.of_string_opt n with
         | Some n when n >= computer_screenshots -> Ok n
         | Some _ | None -> error ())
      | Some _ -> error ()
    in
    let%bind computer_native =
      match find "computer_native" with
      | None | Some `Null -> Ok default.computer_native
      | Some `True -> Ok true
      | Some `False -> Ok false
      | Some _ ->
        Or_error.error_string
          "config.computer_native must be a boolean (false: always use prigh's \
           own computer tool, not the model's built-in one)"
    in
    let%bind computer_stop_on_input =
      match find "computer_stop_on_input" with
      | None | Some `Null -> Ok default.computer_stop_on_input
      | Some `True -> Ok true
      | Some `False -> Ok false
      | Some _ ->
        Or_error.error_string
          "config.computer_stop_on_input must be a boolean (true: stop \
           computer use on mouse or keyboard input)"
    in
    let%bind computer_stop_keybind =
      match find "computer_stop_keybind" with
      | None -> Ok default.computer_stop_keybind
      | Some `Null -> Ok None
      | Some (`String s) when String.is_empty (String.strip s) -> Ok None
      | Some (`String s) ->
        validate_computer_stop_keybind s
        |> Or_error.map ~f:Option.some
        |> Or_error.tag ~tag:"config.computer_stop_keybind"
      | Some _ ->
        Or_error.error_string
          "config.computer_stop_keybind must be a keybind string (e.g. \
           \"Ctrl+Shift+Escape\") or null to disable"
    in
    let%bind computer_monitor =
      match find "computer_monitor" with
      | None | Some `Null -> Ok None
      | Some (`String s) ->
        let trimmed = String.strip s in
        Ok (Option.some_if (not (String.is_empty trimmed)) trimmed)
      | Some _ ->
        Or_error.error_string
          "config.computer_monitor must be a monitor name, 1-based index, \
           \"ask\", or null for auto"
    in
    let%bind snippets =
      Snippet.list_of_json (Option.value (find "snippets") ~default:`Null)
    in
    let%bind notify =
      match find "notify" with
      | None | Some `Null -> Ok default.notify
      | Some (`String s) -> Notify.of_string s
      | Some _ ->
        Or_error.error_string
          "config.notify must be \"off\", \"bell\" or \"desktop\""
    in
    let%bind trace =
      match find "trace" with
      | None | Some `Null -> Ok default.trace
      | Some (`String s) ->
        Trace.Level.of_string s |> Or_error.tag ~tag:"config.trace"
      | Some _ ->
        Or_error.error_string
          "config.trace must be \"off\", \"default\" or \"detailed\""
    in
    let%map default_thinking =
      match find "default_thinking" with
      | None | Some `Null -> Ok None
      | Some (`String s) ->
        Or_error.map (Thinking.of_string s) ~f:Option.some
        |> Or_error.tag ~tag:"config.default_thinking"
      | Some _ ->
        Or_error.error_string "config.default_thinking must be a string"
    in
    { scoped_models
    ; approval_mode
    ; permissions
    ; default_model
    ; default_preset
    ; default_compact_percent
    ; default_thinking
    ; fallback_models
    ; default_cwd
    ; default_host
    ; worktrees_dir
    ; max_budget_usd
    ; resume_on_limit_reset
    ; ask_user_timeout_seconds
    ; archive_after_days
    ; notify
    ; snippets
    ; auto_background_seconds
    ; generate_model
    ; mask_observations
    ; computer_screenshots
    ; computer_screenshots_max
    ; computer_native
    ; computer_stop_on_input
    ; computer_stop_keybind
    ; computer_monitor
    ; compact_at_tokens
    ; compaction_model
    ; naming_model
    ; approval_model
    ; memory_note_max_bytes
    ; memory_max_notes
    ; trace
    }
  | _ -> Or_error.error_string "config must be a JSON object"
;;

let read_fields ~home =
  let path = path ~home in
  if not (Sys_unix.file_exists_exn path)
  then Ok []
  else
    Or_error.bind
      (Or_error.try_with (fun () -> In_channel.read_all path))
      ~f:(fun data ->
        if String.is_empty (String.strip data)
        then Ok []
        else (
          match Json.parse data with
          | Ok (`Object fields) -> Ok fields
          | Ok _ -> Or_error.errorf "%s must be a JSON object" path
          | Error e ->
            Or_error.errorf
              "%s is not valid JSON (%s)"
              path
              (Error.to_string_hum e)))
;;

let write_fields ~home fields =
  let path = path ~home in
  Or_error.try_with (fun () ->
    Core_unix.mkdir_p (Filename.dirname path);
    let tmp = path ^ ".tmp" in
    Out_channel.write_all tmp ~data:(Json.to_string_hum (`Object fields));
    Core_unix.rename ~src:tmp ~dst:path)
;;

(* Old saves materialised the 200k default alongside the other settings.
   A sparse file can be a hand-written cap. Mark new saves so even an
   explicit 200k or built-in preset at 80% round-trips unchanged. *)
let compaction_version = "compaction_version"

let load ~home =
  let open Or_error.Let_syntax in
  let%bind fields = read_fields ~home in
  let%map config = of_json (`Object fields) in
  let has = List.Assoc.mem fields ~equal:String.equal in
  if has compaction_version
  then config
  else (
    let generated =
      List.for_all
        [ "scoped_models"
        ; "approval_mode"
        ; "default_thinking"
        ; "mask_observations"
        ; "compaction_model"
        ; "trace"
        ]
        ~f:has
    in
    let compact_at_tokens =
      if generated && config.compact_at_tokens = 200_000
      then default.compact_at_tokens
      else config.compact_at_tokens
    in
    let default_compact_percent =
      match config.default_preset, config.default_compact_percent with
      | Some id, Some 80 when String.is_prefix id ~prefix:"builtin:" -> None
      | _, percent -> percent
    in
    { config with compact_at_tokens; default_compact_percent })
;;

(* These fields are omitted from the JSON when no preset is selected. *)
let optional_preset_fields = [ "default_preset"; "default_compact_percent" ]

let known_fields =
  "providers"
  :: "forges"
  :: "adapters"
  :: "confirm_tools"
  ::
  (match to_json default with
   | `Object fields -> List.map fields ~f:fst @ optional_preset_fields
   | _ -> optional_preset_fields)
;;

(* Settings of features since removed: ignored without a word, and dropped
   when the file is next saved. *)
let retired_fields =
  [ "dictation_model"
  ; "default_chat_mode"
  ; "chat_model"
  ; "chat_thinking"
  ; "goal_max_continuations"
  ]
;;

let problems ~home =
  match read_fields ~home with
  | Error _ -> []
  | Ok fields ->
    let invalid =
      match of_json (`Object fields) with
      | Ok _ -> []
      | Error e ->
        [ sprintf
            "%s (in %s); prigh ignores the file's settings until it is fixed"
            (Error.to_string_hum e)
            (path ~home)
        ]
    in
    let unknown =
      List.filter_map fields ~f:(fun (name, _) ->
        if
          String.equal name compaction_version
          || List.mem known_fields name ~equal:String.equal
          || List.mem retired_fields name ~equal:String.equal
        then None
        else if String.equal name "reminders"
        then
          Some
            (sprintf
               "%S in %s is ignored: reminders are per session now; /remind \
                adds one"
               name
               (path ~home))
        else
          Some
            (sprintf
               "unknown setting %S in %s is ignored%s"
               name
               (path ~home)
               (match Edit_distance.closest ~n:1 known_fields name with
                | [ close ] when Edit_distance.caseless close name <= 3 ->
                  sprintf "; did you mean %S?" close
                | _ ->
                  sprintf " (known: %s)" (String.concat ~sep:", " known_fields))))
    in
    let rules =
      match List.Assoc.find fields ~equal:String.equal "permissions" with
      | None -> []
      | Some json ->
        (match Approval.Rules.of_json json with
         | Ok (_, problems) ->
           List.map problems ~f:(fun p -> sprintf "%s in %s" p (path ~home))
         | Error _ -> [])
    in
    invalid @ rules @ unknown
;;

(* Fields this module does not own ([providers], anything hand-added) are
   kept, in place. *)
let save ~home t =
  Or_error.bind (read_fields ~home) ~f:(fun existing ->
    (* A session may be running with defaults because this file failed to
       load. Don't write those defaults over unrelated user settings. *)
    let open Or_error.Let_syntax in
    let%bind _ =
      of_json (`Object existing)
      |> Result.map_error ~f:(fun e ->
        Error.createf
          "Fix %s before saving settings: %s"
          (path ~home)
          (Error.to_string_hum e))
    in
    (* [permissions] is the user's to edit by hand: it is written as they
       wrote it, invalid rules included. *)
    let ours =
      match to_json t with
      | `Object fields ->
        List.filter fields ~f:(fun (name, _) ->
          not (String.equal name "permissions"))
        @ [ compaction_version, `Number "1" ]
      | _ -> assert false
    in
    (* [approval_mode] replaces [confirm_tools]. *)
    let existing =
      List.filter existing ~f:(fun (name, _) ->
        not
          (String.equal name "confirm_tools"
           || List.mem retired_fields name ~equal:String.equal
           || (List.mem optional_preset_fields name ~equal:String.equal
               && not (List.Assoc.mem ours ~equal:String.equal name))))
    in
    let replaced =
      List.map existing ~f:(fun (name, value) ->
        ( name
        , Option.value
            (List.Assoc.find ours ~equal:String.equal name)
            ~default:value ))
    in
    let added =
      List.filter ours ~f:(fun (name, _) ->
        not (List.Assoc.mem existing ~equal:String.equal name))
    in
    write_fields ~home (replaced @ added))
;;
