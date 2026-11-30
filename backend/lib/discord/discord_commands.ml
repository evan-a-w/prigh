open! Core
open! Import

type argument =
  | No_argument
  | Text of string * string
  | Force

let commands =
  [ ( "init-server"
    , "Set up private prigh session channels in this server"
    , Force
    , true )
  ; ( "new"
    , "Start a new prigh session"
    , Text ("input", "Prompt in general, or engine in a session")
    , false )
  ; "sessions", "List recent prigh sessions", No_argument, false
  ; ( "session"
    , "Open an existing prigh session"
    , Text ("session", "Session index, ID or prefix")
    , false )
  ; ( "archive"
    , "Remove this Discord session channel without deleting the prigh session"
    , No_argument
    , true )
  ; "model", "List or switch models", Text ("query", "Model name or ID"), false
  ; ( "engine"
    , "Show or switch the engine"
    , Text ("name", "Engine or adapter name")
    , false )
  ; ( "thinking"
    , "Show or set the thinking level"
    , Text ("level", "Thinking level")
    , false )
  ; "host", "Show or switch tool hosts", Text ("name", "Tool host name"), false
  ; "stop", "Stop the current turn", No_argument, false
  ; "status", "Show the current session status", No_argument, false
  ; "help", "Show prigh bot help", No_argument, false
  ]
;;

let option_def name description typ =
  `Object
    [ "name", `String name
    ; "description", `String description
    ; "type", `Number typ
    ]
;;

let definitions =
  List.map commands ~f:(fun (name, description, arg, guild_only) ->
    let options =
      match arg with
      | No_argument -> []
      | Text (name, description) -> [ option_def name description "3" ]
      | Force -> [ option_def "force" "Allow setup in a non-empty server" "5" ]
    in
    `Object
      [ "type", `Number "1"
      ; "name", `String name
      ; "description", `String description
      ; "integration_types", `Array [ `Number "0" ]
      ; ( "contexts"
        , `Array
            (if guild_only
             then [ `Number "0" ]
             else [ `Number "0"; `Number "1" ]) )
      ; "options", `Array options
      ]
    |> function
    | `Object fields when String.equal name "init-server" ->
      `Object (("default_member_permissions", `String "0") :: fields)
    | json -> json)
;;

let field json key =
  match json with
  | `Object fields -> List.Assoc.find fields ~equal:String.equal key
  | _ -> None
;;

let parse data =
  match field data "type", field data "name" with
  | Some (`Number "1"), Some (`String name) ->
    let open Option.Let_syntax in
    let%bind _, _, arg, _ =
      List.find commands ~f:(fun (registered, _, _, _) ->
        String.equal registered name)
    in
    let command = "/" ^ name in
    (match field data "options" with
     | None | Some (`Array []) -> Some command
     | Some (`Array [ option ]) ->
       (match
          arg, field option "name", field option "type", field option "value"
        with
        | ( Text (key, _)
          , Some (`String name)
          , Some (`Number "3")
          , Some (`String value) )
          when String.equal key name -> Some (command ^ " " ^ value)
        | Force, Some (`String "force"), Some (`Number "5"), Some `True ->
          Some (command ^ " --force")
        | Force, Some (`String "force"), Some (`Number "5"), Some `False ->
          Some command
        | _ -> None)
     | _ -> None)
  | _ -> None
;;

type interaction =
  { id : string
  ; token : string
  ; application_id : string
  ; channel_id : string
  ; guild_id : string option
  ; user_id : string
  ; username : string
  ; command : string option
  }

let interaction data =
  let string data key =
    match field data key with
    | Some (`String value) when not (String.is_empty value) -> Some value
    | _ -> None
  in
  let snowflake data key =
    Option.filter (string data key) ~f:(String.for_all ~f:Char.is_digit)
  in
  match field data "type" with
  | Some (`Number "2") ->
    let open Option.Let_syntax in
    let guild_id = snowflake data "guild_id" in
    let%bind id = snowflake data "id" in
    let%bind token = string data "token" in
    let%bind application_id = snowflake data "application_id" in
    let%bind channel_id =
      Option.first_some
        (Option.bind (field data "channel") ~f:(fun c -> snowflake c "id"))
        (snowflake data "channel_id")
    in
    let%bind user =
      match guild_id with
      | Some _ -> Option.bind (field data "member") ~f:(fun m -> field m "user")
      | None -> field data "user"
    in
    let%bind user_id = snowflake user "id" in
    let username = Option.value (string user "username") ~default:"user" in
    let command = Option.bind (field data "data") ~f:parse in
    Some
      { id
      ; token
      ; application_id
      ; channel_id
      ; guild_id
      ; user_id
      ; username
      ; command
      }
  | _ -> None
;;
