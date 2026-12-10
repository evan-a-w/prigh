open! Core
open! Import

module Quirks = struct
  module Prompt_usage = struct
    type t =
      | Ignored
      | Gemini
    [@@deriving sexp_of, equal]
  end

  module Steer = struct
    type t =
      | Between_turns
      | Prompt
      | Xai_interject
    [@@deriving sexp_of, equal]
  end

  type t =
    { login : string option
    ; login_file : string option
    ; min_version : string option
    ; prompt_usage : Prompt_usage.t
    ; steer : Steer.t
    ; xai_extensions : bool
    ; logged_out : Login_phrases.t
    ; compact_command : string option
    ; in_band_errors : string list
    ; lost_login_errors : string list
    ; lost_model_errors : string list
    }
  [@@deriving sexp_of, equal]

  let none =
    { login = None
    ; logged_out =
        Login_phrases.create [ "not logged in"; "authentication required" ]
    ; login_file = None
    ; min_version = None
    ; prompt_usage = Ignored
    ; steer = Between_turns
    ; xai_extensions = false
    ; compact_command = None
    ; in_band_errors = []
    ; lost_login_errors = []
    ; lost_model_errors = []
    }
  ;;

  module Reply_text = struct
    type t =
      | Reply
      | Maybe_error
      | Error of string
    [@@deriving sexp_of, equal]
  end

  (* A warning sign, with or without its emoji presentation selector. *)
  let warning = "\u{26A0}"
  let emoji = "\u{FE0F}"

  let reply_text t text : Reply_text.t =
    let text = String.lstrip text in
    let strict_prefix s ~of_ =
      String.length s < String.length of_ && String.is_prefix of_ ~prefix:s
    in
    if strict_prefix text ~of_:warning
    then Maybe_error
    else (
      let text =
        String.chop_prefix_if_exists text ~prefix:warning
        |> String.chop_prefix_if_exists ~prefix:emoji
      in
      if strict_prefix text ~of_:emoji
      then Maybe_error
      else (
        let text = String.strip text in
        if
          List.exists t.in_band_errors ~f:(fun prefix ->
            String.is_prefix text ~prefix)
        then Error text
        else if
          List.exists t.in_band_errors ~f:(fun prefix ->
            String.is_prefix prefix ~prefix:text)
        then Maybe_error
        else Reply))
  ;;

  let matches errors ~message =
    List.exists errors ~f:(fun substring ->
      String.is_substring message ~substring)
  ;;

  let lost_login t ~message = matches t.lost_login_errors ~message
  let lost_models t ~message = matches t.lost_model_errors ~message
end

type t =
  { name : string
  ; display_name : string
  ; command : string list
  ; quirks : Quirks.t
  }
[@@deriving sexp_of, equal]

let known =
  [ { name = "opencode"
    ; display_name = "OpenCode"
    ; command = [ "opencode"; "acp" ]
    ; quirks = { Quirks.none with login = Some "opencode auth login" }
    }
  ; { name = "gemini"
    ; display_name = "Gemini CLI"
    ; command = [ "gemini"; "--experimental-acp" ]
    ; quirks = { Quirks.none with login = Some "gemini" }
    }
  ; { name = "antigravity"
    ; display_name = "Antigravity"
    ; command = [ "agy"; "acp" ]
    ; quirks =
        { Quirks.none with
          login = Some "agy acp --login"
        ; login_file = Some "~/.gemini/antigravity-cli/antigravity-oauth-token"
        ; min_version = Some "1.5.0"
        ; prompt_usage = Gemini
        ; steer = Prompt
        ; compact_command = Some "compact"
        ; in_band_errors =
            [ "agent executor error:"; "failed to construct executor:" ]
        ; lost_login_errors = [ "token expired"; "refresh token is not set" ]
        ; lost_model_errors =
            [ "unknown model key"; "failed to construct executor" ]
        }
    }
  ; { name = "grok"
    ; display_name = "Grok Build"
    ; command = [ "grok"; "agent"; "stdio" ]
    ; quirks =
        { Quirks.none with
          login = Some "grok login"
        ; steer = Xai_interject
        ; xai_extensions = true
        }
    }
  ; { name = "goose"
    ; display_name = "Goose"
    ; command = [ "goose"; "acp" ]
    ; quirks = { Quirks.none with login = Some "goose configure" }
    }
  ]
;;

let find_known name = List.find known ~f:(fun a -> String.equal a.name name)

let split_command s =
  String.split_on_chars s ~on:[ ' '; '\t' ]
  |> List.filter ~f:(Fn.non String.is_empty)
;;

let inferred_name program =
  let base = Filename.basename program |> String.strip in
  match base with
  | "" | "." | ".." | "/" -> None
  | name -> Some name
;;

let of_spec spec =
  let explicit_name =
    match String.lsplit2 spec ~on:'=' with
    | Some (lhs, rhs)
      when not
             (String.exists (String.strip lhs) ~f:(function
                | ' ' | '\t' -> true
                | _ -> false)) -> Some (String.strip lhs, rhs)
    | _ -> None
  in
  match explicit_name with
  | Some (name, command) ->
    let command = split_command command in
    if String.is_empty name
    then
      Or_error.errorf "%S names no agent: e.g. acp:myagent=myagent --acp" spec
    else if List.is_empty command
    then
      Or_error.errorf
        "acp:%s has an empty command: e.g. acp:%s=%s --acp"
        name
        name
        name
    else (
      match find_known name with
      | Some known -> Ok { known with command }
      | None -> Ok { name; display_name = name; command; quirks = Quirks.none })
  | None ->
    let command = split_command spec in
    (match command with
     | [] ->
       Or_error.errorf
         "empty ACP command: e.g. acp:myagent --acp or acp:myagent=myagent \
          --acp"
     | program :: _ ->
       (match inferred_name program with
        | None ->
          Or_error.errorf
            "cannot infer ACP agent name from %S: give a name with \
             acp:<name>=%s"
            spec
            spec
        | Some name ->
          Ok { name; display_name = name; command; quirks = Quirks.none }))
;;

let numbers version =
  String.split (String.chop_prefix_if_exists version ~prefix:"v") ~on:'.'
  |> List.map ~f:(fun part -> Int.of_string_opt (String.strip part))
  |> Option.all
;;

let older version ~than =
  match numbers version, numbers than with
  | Some v, Some m -> List.compare Int.compare v m < 0
  | _ -> false
;;

let start_hint t ~stderr =
  let lower = String.lowercase stderr in
  let unknown_command =
    List.exists
      [ "unexpected argument"
      ; "unknown command"
      ; "unknown argument"
      ; "unrecognized"
      ; "invalid choice"
      ]
      ~f:(fun substring -> String.is_substring lower ~substring)
  in
  match t.quirks.min_version with
  | Some minimum when unknown_command ->
    Some
      (sprintf
         "Update %s to %s or later: older versions do not have `%s`."
         t.display_name
         minimum
         (String.concat ~sep:" " t.command))
  | _ -> None
;;
