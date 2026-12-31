open! Core

module Item = struct
  type t =
    { id : string
    ; label : string
    ; detail : string
    ; search : string
    ; marked : bool
    ; dimmed : bool
    }
  [@@deriving sexp_of, equal]

  let create
        ?(detail = "")
        ?search
        ?(marked = false)
        ?(dimmed = false)
        ~id
        label
    =
    { id
    ; label
    ; detail
    ; search = Option.value search ~default:(label ^ " " ^ detail)
    ; marked
    ; dimmed
    }
  ;;
end

type t =
  { title : string
  ; note : string option
  ; query : string
  ; items : Item.t list
  ; visible : Item.t list
  ; selected : int
  }
[@@deriving sexp_of, equal]

let title t = t.title
let note t = t.note
let query t = t.query
let visible t = t.visible
let selected t = t.selected
let selected_item t = List.nth t.visible t.selected

let filter items ~query =
  Prigh_ui.Fuzzy.rank ~query items ~key:(fun (i : Item.t) -> i.search)
;;

(* Unfiltered, the highlight is on [highlight], else the marked item. *)
let first_selected ?highlight visible ~query =
  if String.is_empty query
  then
    Option.value_map
      (List.findi visible ~f:(fun _ (i : Item.t) ->
         match highlight with
         | Some id -> String.equal i.id id
         | None -> i.marked))
      ~default:0
      ~f:fst
  else 0
;;

let set_query t query =
  let visible = filter t.items ~query in
  { t with query; visible; selected = first_selected visible ~query }
;;

let create ?(query = "") ?highlight ?note ~title items =
  let visible = filter items ~query in
  { title
  ; note
  ; query
  ; items
  ; visible
  ; selected = first_selected ?highlight visible ~query
  }
;;

let group_by_detail t =
  let groups =
    List.map t.visible ~f:(fun item -> item.detail)
    |> List.stable_dedup ~compare:String.compare
  in
  let visible =
    List.concat_map groups ~f:(fun group ->
      List.filter t.visible ~f:(fun item -> String.equal item.detail group))
  in
  { t with visible }
;;

let move t delta =
  let n = List.length t.visible in
  { t with selected = Int.max 0 (Int.min (n - 1) (t.selected + delta)) }
;;
