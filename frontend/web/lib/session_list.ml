open! Core
open! Import
module Session_search = Prigh_ui.Session_search

let title = Session_search.title
let dom_id id = "session-" ^ id

module Tab = struct
  type t =
    | Recent
    | Pinned
    | Projects
  [@@deriving sexp_of, equal]
end

module Sections = struct
  type t =
    { pinned : Session_search.Result.t list
    ; active : Session_search.Result.t list
    ; archived : Session_search.Result.t list
    }
end

let is_pinned (s : Session_summary.t) =
  (not s.archived) && Option.value s.pinned ~default:false
;;

let sections sessions =
  let pinned, rest =
    List.partition_tf
      (Session_search.sessions ~query:"" sessions)
      ~f:(fun (r : Session_search.Result.t) -> is_pinned r.session)
  in
  let active, archived =
    List.partition_tf rest ~f:(fun (r : Session_search.Result.t) ->
      not r.session.archived)
  in
  { Sections.pinned; active; archived }
;;

(* The view, keyboard navigation and range selection share this order. *)
let groups ~tab ({ pinned; active; _ } : Sections.t) =
  match (tab : Tab.t) with
  | Recent ->
    (match pinned, active with
     | [], _ -> [ None, active ]
     | _, [] -> [ Some "Pinned", pinned ]
     | _ -> [ Some "Pinned", pinned; Some "Recent", active ])
  | Pinned -> [ None, pinned ]
  | Projects ->
    List.map (pinned @ active) ~f:(fun (r : Session_search.Result.t) ->
      let s = r.session in
      let root =
        Option.value_map s.repo ~default:s.cwd ~f:(fun repo -> repo.root)
      in
      root, r)
    |> String.Map.of_alist_multi
    |> Map.to_alist
    |> List.map ~f:(fun (root, rows) ->
      let name = Filename.basename root in
      Some name, rows)
;;

let shown ?(tab = Tab.Recent) sessions ~archived_open =
  let sections = sections sessions in
  let visible = List.concat_map (groups ~tab sections) ~f:snd in
  List.map
    (visible @ if archived_open then sections.archived else [])
    ~f:(fun (r : Session_search.Result.t) -> r.session)
;;
