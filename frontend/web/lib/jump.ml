open! Core
open! Import
module Weak_map = Jsoo_weak_collections.Weak_map

module Target = struct
  type t =
    | Entry of int
    | Message of int
    | Trimmed
  [@@deriving sexp_of, equal]

  let to_string = function
    | Entry n -> sprintf "e%d" n
    | Message i -> sprintf "m%d" i
    | Trimmed -> "trimmed"
  ;;

  let of_string s =
    match s with
    | "trimmed" -> Some Trimmed
    | s ->
      (match
         ( String.length s > 1
         , Option.try_with (fun () -> Int.of_string (String.drop_prefix s 1)) )
       with
       | true, Some n when Char.equal s.[0] 'e' -> Some (Entry n)
       | true, Some i when Char.equal s.[0] 'm' && i >= 0 -> Some (Message i)
       | _ -> None)
  ;;
end

module Kind = struct
  type t =
    | User
    | Compaction
    | Error
    | Trimmed
  [@@deriving sexp_of, equal]

  let of_outline : Outline.Kind.t -> t = function
    | User -> User
    | Compaction -> Compaction
    | Error -> Error
  ;;
end

module Point = struct
  type t =
    { target : Target.t
    ; kind : Kind.t
    ; text : string
    ; chars : int
      (** Unicode characters, capped once the mark reaches full width. *)
    ; at : Time_ns.Alternate_sexp.t option [@sexp.option]
    }
  [@@deriving sexp_of, equal]
end

type t =
  { outline : (string * Outline.t) option
  ; fetching : string option
  ; pending : Target.t option
  }
[@@deriving sexp_of]

let empty = { outline = None; fetching = None; pending = None }
let first_line = Chat_html.first_line

(* A skill's invocation as typed, also from the start of one cut short. *)
let display_text text =
  match Skill_message.parse text with
  | Some skill -> Skill_message.invocation skill
  | None ->
    (match String.chop_prefix (String.lstrip text) ~prefix:"<skill name=\"" with
     | Some rest ->
       "/skill:"
       ^ Option.value_map (String.lsplit2 rest ~on:'"') ~default:rest ~f:fst
     | None -> text)
;;

let headline text = first_line (display_text text)

let chars text =
  let rec count i n =
    if n >= 170 || i >= String.length text
    then n
    else (
      let c = Stdlib.String.get_utf_8_uchar text i in
      count (i + Stdlib.Uchar.utf_decode_length c) (n + 1))
  in
  count 0 0
;;

let user_point target (u : Message.User.t) : Point.t option =
  let point kind body =
    Some
      { Point.target
      ; kind
      ; text = first_line body
      ; chars = chars body
      ; at = u.at
      }
  in
  match Message.User.source u with
  | Some { kind = Summary; _ } -> point Compaction ""
  | Some { kind = Goal | Review | Init; title } -> point User title
  | Some _ -> None
  | None ->
    let body = Message.User.body u in
    if String.is_empty (String.strip body) && List.is_empty u.images
    then None
    else point User (display_text body)
;;

let entry_point n (entry : Chat.Entry.t) : Point.t option =
  match entry with
  | User u -> user_point (Entry n) u
  | Compaction _ ->
    Some
      { target = Entry n; kind = Compaction; text = ""; chars = 0; at = None }
  | Assistant { message = { stop_reason = Error e; at; _ }; streaming = false }
    ->
    Some
      { target = Entry n
      ; kind = Error
      ; text = first_line e
      ; chars = chars e
      ; at
      }
  | Assistant _ | Shell _ -> None
;;

let landmark entry = Option.is_some (entry_point 0 entry)

(* The points are worked out again at each render of the rail: of the
   outline and of each entry once. *)
let last_outline : (Outline.t * int * Point.t list) option ref = ref None

let outline_points outline ~older =
  match !last_outline with
  | Some (outline', older', points)
    when phys_equal outline outline' && older = older' -> points
  | _ ->
    let points =
      List.filter_map outline ~f:(fun (p : Outline.Point.t) ->
        let body =
          match p.kind with
          | User -> display_text p.text
          | Error -> p.text
          | Compaction -> ""
        in
        Option.some_if
          (p.index < older)
          { Point.target = Message p.index
          ; kind = Kind.of_outline p.kind
          ; text = first_line body
          ; chars = chars body
          ; at = p.at
          })
    in
    last_outline := Some (outline, older, points);
    points
;;

let entry_points : (Chat.Entry.t, int * Point.t option) Weak_map.t =
  Weak_map.create ()
;;

let cached_entry_point n entry =
  match Weak_map.get entry_points entry with
  | Some (n', point) when n = n' -> point
  | _ ->
    let point = entry_point n entry in
    Weak_map.set entry_points entry (n, point);
    point
;;

let points
      ?(deleting = Int.Set.empty)
      t
      ~path
      ~(paging : Paging.t)
      ~(trim : Trim.t option)
      chat
  =
  let trimmed =
    Option.value_map trim ~default:[] ~f:(fun (trim : Trim.t) ->
      [ { Point.target = Trimmed
        ; kind = Trimmed
        ; text = Trim.label ~messages:trim.messages ~tokens:trim.tokens
        ; chars = 0
        ; at = trim.at
        }
      ])
  in
  let unloaded =
    match t.outline, path with
    | Some (of_, outline), Some path
      when String.equal of_ path && paging.older > 0 ->
      outline_points outline ~older:paging.older
    | _ -> []
  in
  trimmed
  @ unloaded
  @ List.filter_mapi (Chat.entries chat) ~f:(fun i entry ->
    let n = Chat.first chat + i in
    if Set.mem deleting n then None else cached_entry_point n entry)
;;

(* Messages and entries go one for one, but tool results, which join their
   calls' entries. *)
let entry_of_index ~(page : Message_page.t) ~first index =
  let offset = index - page.older in
  if offset < 0 || offset >= List.length page.messages
  then None
  else
    Some
      (first
       + List.count (List.take page.messages offset) ~f:(function
         | Message.Tool_result _ -> false
         | User _ | Assistant _ -> true))
;;

let trimmable ~(paging : Paging.t) chat (p : Point.t) =
  match p.kind, p.target with
  | User, Message index -> index > 0
  | User, Entry n -> paging.older > 0 || n > Chat.first chat
  | (User | Compaction | Error | Trimmed), _ -> false
;;

let from_end points target =
  List.rev points
  |> List.filter ~f:(fun (p : Point.t) -> Kind.equal p.kind User)
  |> List.findi ~f:(fun _ (p : Point.t) -> Target.equal p.target target)
  |> Option.map ~f:(fun (i, p) -> i, p)
;;

let picker points ~times =
  let users =
    List.filter points ~f:(fun (p : Point.t) ->
      match p.kind with
      | User -> true
      | Compaction | Error | Trimmed -> false)
  in
  let count = List.length users in
  let items =
    List.rev
      (List.mapi users ~f:(fun i (p : Point.t) ->
         Picker.Item.create
           ~id:(Target.to_string p.target)
           ~detail:
             (String.concat
                ~sep:"  "
                (sprintf "%d of %d" (i + 1) count
                 :: Option.to_list
                      (Option.map p.at ~f:(Message_time.short times))))
           ~search:p.text
           (if String.is_empty p.text then "(an image)" else p.text)))
  in
  let trimmed =
    List.filter_map points ~f:(fun (p : Point.t) ->
      match p.kind with
      | Trimmed ->
        Some
          (Picker.Item.create
             ~id:(Target.to_string p.target)
             ~detail:"out of the model's context"
             ~dimmed:true
             ("Trimmed: "
              ^ String.substr_replace_first p.text ~pattern:" trimmed" ~with_:""
             ))
      | User | Compaction | Error -> None)
  in
  Picker.create ~title:"Jump to a message" (items @ trimmed)
;;
