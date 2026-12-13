open! Core
open! Import

(* Staging only. A queued message holds its own references; a delivered
   message contains the text, just like a Code attachment. *)
type t = { mutable recent : (string * string) list }

let create () = { recent = [] }
let max_size = 1024 * 1024
let prefix = "chat-upload:"
let is_handle path = String.is_prefix path ~prefix
let handle name = prefix ^ Pkce.random_hex 16 ^ "/" ^ name

let add t ~path data =
  if
    (not (is_handle path))
    || String.length data > max_size
    || String.is_prefix data ~prefix:"%PDF-"
    || String.mem data '\000'
    || not (Utf8.is_valid data)
  then
    Or_error.error_string
      "Chat accepts UTF-8 text files up to 1 MiB. Export as text or attach an \
       image instead."
  else (
    let rec keep remaining bytes = function
      | [] -> []
      | ((_, body) as item) :: rest ->
        let bytes = bytes - String.length body in
        if remaining = 0 || bytes < 0
        then []
        else item :: keep (remaining - 1) bytes rest
    in
    t.recent <- keep 64 (8 * max_size) ((path, data) :: t.recent);
    Ok ())
;;

let resolve t ~chat paths =
  let rec loop files bytes = function
    | [] -> Ok files
    | path :: rest when (not chat) && not (is_handle path) ->
      loop files bytes rest
    | path :: rest ->
      (match List.Assoc.find t.recent ~equal:String.equal path with
       | None ->
         Or_error.error_string
           "File not uploaded to this chat or expired. Attach it again."
       | Some data ->
         let bytes = bytes - String.length data in
         if bytes < 0 || List.length files >= 64
         then
           Or_error.error_string
             "Send fewer Chat files (64 files, 1 MiB total per message)."
         else loop ((path, data) :: files) bytes rest)
  in
  loop [] max_size paths
;;
