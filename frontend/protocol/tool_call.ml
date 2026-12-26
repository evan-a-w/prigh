open! Core

type t =
  { id : string
  ; name : string
  ; arguments : string
  }
[@@deriving sexp_of, equal]

(* Older Codex sessions stored the native event name. Decode those calls
   as subagents too, so the activity summary, filters and card agree. *)
let legacy_codex_subagent ~id arguments =
  let fields =
    match Json.parse arguments with
    | Ok (`Object fields) -> fields
    | _ -> []
  in
  let name =
    match List.Assoc.find fields ~equal:String.equal "agentPath" with
    | Some (`String path) ->
      (match String.rsplit2 path ~on:'/' with
       | Some (_, leaf) ->
         String.split_on_chars leaf ~on:[ '_'; '-'; ' ' ]
         |> List.filter ~f:(Fn.non String.is_empty)
         |> String.concat ~sep:" "
         |> String.capitalize
       | None -> "")
    | _ -> ""
  in
  let name = if String.is_empty name then "Subagent" else name in
  let fields =
    List.Assoc.add fields ~equal:String.equal "name" (Json.str name)
  in
  let fields =
    if List.Assoc.mem fields ~equal:String.equal "task"
    then fields
    else ("task", Json.str name) :: fields
  in
  { id; name = "subagent"; arguments = Json.to_string (Json.obj fields) }
;;

let of_json j =
  let open Or_error.Let_syntax in
  let%bind id = Json.string_field j "id" in
  let%bind name = Json.string_field j "name" in
  let%map arguments = Json.string_field j "arguments" in
  if String.equal name "subAgentActivity"
  then legacy_codex_subagent ~id arguments
  else { id; name; arguments }
;;
