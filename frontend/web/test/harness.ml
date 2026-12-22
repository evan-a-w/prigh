open! Core
open Prigh_web
module Node_helpers = Virtual_dom_test_helpers.Node_helpers

type t =
  { mutable model : App.Model.t
  ; mutable pending : (string * App.Reply_tag.t) list
  ; mutable quiet : bool
  ; mutable clipboard : bool
  ; actions : App.Action.t Queue.t
  ; inject : App.Action.t -> unit Virtual_dom.Vdom.Effect.t
  ; mutable rendered : (App.Model.t * Page_soup.t) option
    (* Queries and interactions share the page until the model changes. *)
  }

let model t = t.model

let rec act t action =
  let model, commands = App.update t.model action in
  t.model <- model;
  List.iter commands ~f:(fun (command : App.Command.t) ->
    (match command with
     | Rpc { method_; tag; _ } -> t.pending <- t.pending @ [ method_, tag ]
     | Reconnect _
     | Place_popover
     | Pick_images
     | Downsize_image _
     | Annotate_setup
     | Annotate_undo
     | Annotate_clear
     | Annotate_export
     | Place_menu _
     | Place_field_menu _
     | Edit_field _
     | Open_window _
     | Set_url_session _
     | Clear_text_selection
     | Expire_toast _
     | Search_sessions_later _
     | Focus _
     | Set_caret _
     | Cache_prefs _
     | Apply_theme _
     | Sign_out
     | Quit_desktop
     | Copy _
     | Select_message _
     | Switch_account _
     | Add_account
     | Scroll_chat _
     | Jump_to_user_message _
     | Scroll_to_bottom
     | Focus_terminal
     | Notify _
     | Request_notification_permission
     | Set_title _
     | Files _
     | Keep_scroll_position
     | Scroll_to_entry _
     | Scroll_to_trimmed
     | Scroll_to_hidden _
     | Scroll_to_message _
     | Probe_connection
     | Drop_connection
     | Reload_page _
     | Auth_failed _
     | Remember_temporary _
     | Scroll_change _
     | Code_editor _
     | Apply_update -> ());
    if not t.quiet then print_s [%sexp (command : App.Command.t)]);
  List.iter commands ~f:(function
    | Copy { copied; _ } ->
      act
        t
        (if t.clipboard then Copied copied else Copy_failed { secure = false })
    | _ -> ())
;;

let block_clipboard t = t.clipboard <- false

let quiet t f =
  let was = t.quiet in
  t.quiet <- true;
  Exn.protect ~f ~finally:(fun () -> t.quiet <- was)
;;

let reply_json t method_ json =
  match List.findi t.pending ~f:(fun _ (m, _) -> String.equal m method_) with
  | None -> raise_s [%message "no pending request" method_]
  | Some (i, (_, tag)) ->
    t.pending <- List.filteri t.pending ~f:(fun j _ -> j <> i);
    act t (Reply (tag, Ok json))
;;

let reply t method_ json = reply_json t method_ (Jsonaf.of_string json)

let fail t method_ error =
  match List.findi t.pending ~f:(fun _ (m, _) -> String.equal m method_) with
  | None -> raise_s [%message "no pending request" method_]
  | Some (i, (_, tag)) ->
    t.pending <- List.filteri t.pending ~f:(fun j _ -> j <> i);
    act t (Reply (tag, Error error))
;;

let event t json =
  match Prigh_protocol.Event.of_json (Jsonaf.of_string json) with
  | Ok e -> act t (Event e)
  | Error e -> raise_s [%message "bad event" (e : Error.t)]
;;

let state_json ?(fields = []) () =
  (* A session's path goes with its id, unless given. *)
  let id =
    match List.Assoc.find fields ~equal:String.equal "session_id" with
    | Some (`String id) -> id
    | _ -> "s1"
  in
  let defaults =
    [ "session_id", `String "s1"
    ; "session_path", `String (sprintf "/sessions/%s.jsonl" id)
    ; "session_name", `Null
    ; "session_description", `Null
    ; "cwd", `String "/work"
    ; "git_branch", `String "main"
    ; ( "model"
      , Jsonaf.of_string
          {|{"id":"claude-opus-5-5","provider":"anthropic","key":"anthropic/claude-opus-5-5","name":"Claude Opus 5.5","context_window":200000,"max_output":64000,"supports_thinking":true,"thinking_options":["default","low","medium","high","xhigh","max"],"thinking_default":"medium","cost":{"input":5,"output":25,"cache_read":0.5}}|}
      )
    ; "thinking", `String "default"
    ; "running", `False
    ; "message_count", `Number "0"
    ; "usage", Jsonaf.of_string {|{"input":0,"output":0,"cache_read":0}|}
    ; "cost_usd", `Number "0"
    ; "context_tokens", `Number "0"
    ; "active_host", `String "backend"
    ; "hosts", `Array []
    ; "subagents", `Array []
    ; "jobs", `Array []
    ]
  in
  let fields =
    List.map defaults ~f:(fun (k, v) ->
      k, Option.value (List.Assoc.find fields ~equal:String.equal k) ~default:v)
    @ List.filter fields ~f:(fun (k, _) ->
      not (List.Assoc.mem defaults ~equal:String.equal k))
  in
  Jsonaf.to_string (`Object fields)
;;

let model_json ?(thinking = true) ~provider ~id ~name () =
  sprintf
    {|{"id":"%s","provider":"%s","key":"%s/%s","name":"%s","context_window":200000,"max_output":64000,"supports_thinking":%b,"cost":{"input":3,"output":15,"cache_read":0.3}}|}
    id
    provider
    provider
    id
    name
    thinking
;;

let models_json =
  sprintf
    "[%s]"
    (String.concat
       ~sep:","
       [ model_json ~provider:"openai" ~id:"gpt-6" ~name:"GPT-6" ()
       ; model_json
           ~provider:"anthropic"
           ~id:"claude-opus-5-5"
           ~name:"Claude Opus 5.5"
           ()
       ; model_json
           ~provider:"anthropic"
           ~id:"claude-sonnet-5"
           ~name:"Claude Sonnet 5"
           ()
       ; model_json
           ~thinking:false
           ~provider:"deepseek"
           ~id:"deepseek-chat"
           ~name:"DeepSeek Chat"
           ()
       ])
;;

let forge_json ?user ?(oauth = true) ?note ~kind ~label host =
  let opt = Option.value_map ~default:"null" ~f:(sprintf "%S") in
  sprintf
    {|{"host":"%s","kind":"%s","label":"%s","user":%s,"method":%s,"expires_ms":null,"oauth":%b,"oauth_note":%s}|}
    host
    kind
    label
    (opt user)
    (opt (Option.map user ~f:(fun _ -> "oauth")))
    oauth
    (opt note)
;;

let forges_json =
  sprintf
    {|{"accounts":[%s,%s]}|}
    (forge_json ~kind:"github" ~label:"GitHub" "github.com")
    (forge_json ~kind:"forgejo" ~label:"Forgejo" "codeberg.org")
;;

let auth_json =
  {|[{"provider":"anthropic","name":"Anthropic","methods":[{"method":"oauth","label":"Claude subscription"},{"method":"api_key","label":"API key"}],"configured":{"method":"oauth","source":"auth.json"}},
     {"provider":"openai","name":"OpenAI API","methods":[{"method":"api_key","label":"OpenAI API key"}],"configured":null},
     {"provider":"deepseek","name":"DeepSeek","methods":[{"method":"api_key","label":"API key"}],"configured":null}]|}
;;

let home_json (cwd, branch) =
  sprintf
    {|{"cwd":%S,"host":{"id":"backend","name":"srv"},"repo":{"root":%S,"worktree":%S,"branch":%s,"main":true}}|}
    cwd
    cwd
    cwd
    (Option.value_map branch ~default:"null" ~f:(sprintf "%S"))
;;

let session_json
      ?name
      ?description
      ?first_prompt
      ?(cwd = "/work")
      ?(updated_at = "2026-10-05 09:58:00Z")
      ?(messages = 4)
      ?(live = false)
      ?(running = false)
      ?(background = 0)
      ?(clients = 0)
      ?(waiting = 0)
      ?(failed = false)
      ?(archived = false)
      ?(pinned = false)
      ?(bytes = 0)
      ?repo
      ?(worktrees = [])
      ?host
      ?home
      id
  =
  let opt = Option.value_map ~default:"null" ~f:(sprintf "%S") in
  let host = Option.value_map host ~default:"" ~f:(sprintf {|"host":%S,|}) in
  let repo =
    match repo with
    | None -> ""
    | Some (root, worktree, branch) ->
      sprintf
        {|"repo":{"root":%S,"worktree":%S,"branch":%s,"main":%b},|}
        root
        worktree
        (opt branch)
        (String.equal root worktree)
  in
  let repo =
    match home with
    | None -> repo
    | Some home -> sprintf {|"home":%s,%s|} (home_json home) repo
  in
  let worktrees =
    String.concat
      ~sep:","
      (List.map worktrees ~f:(fun (path, branch, root, source) ->
         let source =
           match String.split source ~on:':' with
           | [ "pr"; n ] -> sprintf {|"source":"pull_request","pr":%s|} n
           | [ "agent"; agent; task ] ->
             sprintf {|"source":"agent","agent":%S,"task":%S|} agent task
           | _ -> sprintf {|"source":%S|} source
         in
         sprintf
           {|{"path":%S,"branch":%s,"root":%S,%s}|}
           path
           (opt branch)
           root
           source))
  in
  sprintf
    {|{"id":"%s","path":"/sessions/%s.jsonl","name":%s,"description":%s,"cwd":"%s","created_at":"2026-10-01 08:00:00Z","updated_at":"%s","first_prompt":%s,"message_count":%d,"parent":null,%s%s"worktrees":[%s],"live":%b,"running":%b,"background":%d,"clients":%d,"waiting":%d,"failed":%b,"archived":%b,"pinned":%b,"bytes":%d}|}
    id
    id
    (opt name)
    (opt description)
    cwd
    updated_at
    (opt first_prompt)
    messages
    repo
    host
    worktrees
    live
    running
    background
    clients
    waiting
    failed
    archived
    pinned
    bytes
;;

let config_json =
  {|{"scoped_models":[],"confirm_tools":false,"default_model":null,"default_thinking":null}|}
;;

let now = Time_ns.of_string_with_utc_offset "2026-10-05 10:00:00Z"

let key
      ?(shift = false)
      ?(alt = false)
      ?(ctrl = false)
      ?(meta = false)
      ?(selection = false)
      ?code
      ?target
      t
      key
  =
  let target : Keys.Target.t =
    match target with
    | Some target -> target
    | None -> Editor { cursor = String.length t.model.draft }
  in
  let code =
    match code with
    | Some code -> code
    | None when String.length key = 1 && Char.is_alpha key.[0] ->
      "Key" ^ String.uppercase key
    | None -> key
  in
  match
    Keys.handle t.model { key; code; shift; alt; ctrl; meta; selection; target }
  with
  | None -> print_endline "(browser default)"
  | Some action ->
    print_s [%sexp (action : App.Action.t)];
    act t action
;;

let type_ t text = act t (Edit { text; cursor = String.length text })

let initial ~quiet =
  let actions = Queue.create () in
  let inject action =
    Virtual_dom.Vdom.Effect.of_sync_fun (Queue.enqueue actions) action
  in
  { model = App.init
  ; pending = []
  ; quiet
  ; clipboard = true
  ; actions
  ; inject
  ; rendered = None
  }
;;

let connecting () =
  let t = initial ~quiet:true in
  act t Start;
  t.quiet <- false;
  t
;;

(* A [get_messages_page] answer: [messages] (a JSON array), then how many
   come before them. *)
let page ?(older = 0) ?before messages =
  sprintf
    {|{"messages":%s,"older":%d,"before":%s}|}
    messages
    older
    (match before with
     | Some b -> sprintf "%S" b
     | None -> "null")
;;

(* The reply tag of the newest page of session [s] ([/sessions/s.jsonl]). *)
let newest s : App.Reply_tag.t =
  Page { path = sprintf "/sessions/%s.jsonl" s; before = None }
;;

(* Each harness starts with the same immutable replies. *)
let startup =
  [ "list_models", models_json
  ; "auth_status", auth_json
  ; "get_config", config_json
  ; "forge_status", forges_json
  ; "get_messages_page", page "[]"
  ; ( "get_pending"
    , {|{"steer_texts":[],"follow_up_texts":[],"confirms":[],"questions":[]}|} )
  ]
  |> List.map ~f:(fun (name, json) -> name, Jsonaf.of_string json)
;;

let default_state = state_json ()

let create ?(verbose = false) ?(sessions = "[]") ?(state = default_state) () =
  let t = initial ~quiet:(not verbose) in
  act t Start;
  reply t "get_state" state;
  List.iter startup ~f:(fun (name, json) -> reply_json t name json);
  reply t "list_sessions" sessions;
  (* prigh-web's default is quiet; the tests read the transcript unfolded,
     as a user who chose normal would (test_prefs checks the default). *)
  reply
    t
    "get_prefs"
    {|{"prefs":{"web.migrated":true,"web.verbosity":"normal"}}|};
  act t (Tick now);
  t.quiet <- false;
  t
;;

let restore_history t entries =
  act
    t
    (Restore_prefs
       { prefs =
           [ { key = Pref_sync.Key.history
             ; value = Some (`Array (List.map entries ~f:(fun s -> `String s)))
             }
           ]
       ; legacy = false
       })
;;

let render_page t ~inject =
  Node_helpers.unsafe_convert_exn
    (View.view
       t.model
       ~inject
       ~terminal:(fun target ->
         Virtual_dom.Vdom.Node.div
           ~attrs:[ Virtual_dom.Vdom.Attr.class_ "xterm-widget" ]
           [ Virtual_dom.Vdom.Node.text
               (Sexp.to_string (Terminal.Target.sexp_of_t target))
           ])
       ~code_editor:(fun input ->
         Virtual_dom.Vdom.Node.div
           ~attrs:[ Virtual_dom.Vdom.Attr.class_ "code-widget" ]
           [ Virtual_dom.Vdom.Node.text
               (Sexp.to_string_hum (Code_editor_view.Input.sexp_of_t input))
           ]))
;;

let node ?inject t ?selector () =
  let page =
    match inject, t.rendered with
    | Some inject, _ -> Page_soup.of_node (render_page t ~inject)
    | None, Some (model, page) when phys_equal model t.model -> page
    | None, _ ->
      let page = Page_soup.of_node (render_page t ~inject:t.inject) in
      t.rendered <- Some (t.model, page);
      page
  in
  match selector with
  | None -> [ Page_soup.root page ]
  | Some selector -> Page_soup.select page ~selector
;;

let show ?selector t =
  List.iter (node t ?selector ()) ~f:(fun node ->
    print_endline (Node_helpers.to_string_html node))
;;

let block_tags =
  [ "div"
  ; "p"
  ; "li"
  ; "tr"
  ; "h1"
  ; "h2"
  ; "h3"
  ; "header"
  ; "footer"
  ; "aside"
  ; "main"
  ; "pre"
  ; "ul"
  ; "table"
  ; "label"
  ; "section"
  ; "details"
  ; "summary"
  ]
;;

(* Checkboxes and radio buttons, drawn by CSS. *)
let check_glyph (node : Node_helpers.t) =
  match node with
  | Element e ->
    let classes =
      List.Assoc.find e.attributes ~equal:String.equal "class"
      |> Option.value_map ~default:[] ~f:(String.split ~on:' ')
    in
    let has c = List.mem classes c ~equal:String.equal in
    Option.some_if
      (has "check")
      (match has "radio", has "on" with
       | true, true -> "◉"
       | true, false -> "○"
       | false, true -> "☑"
       | false, false -> "☐")
  | Text _ | Widget -> None
;;

let render node =
  let lines = Queue.create () in
  let line = Buffer.create 80 in
  let flush () =
    let l = String.strip (Buffer.contents line) in
    if not (String.is_empty l) then Queue.enqueue lines l;
    Buffer.clear line
  in
  let add s =
    let s = String.strip s in
    if not (String.is_empty s)
    then (
      if Buffer.length line > 0 then Buffer.add_char line ' ';
      Buffer.add_string line s)
  in
  let rec inline (node : Node_helpers.t) =
    match node with
    | Text s -> [ String.strip s ]
    | Widget -> []
    | Element { tag_name = "icon"; _ } -> []
    | Element e ->
      (match Render.mark_glyph node, check_glyph node with
       | Some glyph, _ | None, Some glyph -> [ glyph ]
       | None, None -> List.concat_map e.children ~f:inline)
  in
  let rec walk (node : Node_helpers.t) =
    match node with
    | Text s -> add s
    | Widget -> ()
    | Element { tag_name = "icon"; _ } -> ()
    | Element _ when Node_helpers.has_class ~cls:"mark" node ->
      Option.iter (Render.mark_glyph node) ~f:add
    | Element _ when Option.is_some (check_glyph node) ->
      Option.iter (check_glyph node) ~f:add
    (* Hidden file pickers: the page opens them from buttons. *)
    | Element ({ tag_name = "input"; _ } as e)
      when List.exists e.attributes ~f:(fun (k, v) ->
             String.equal k "type" && String.equal v "file") -> ()
    | Element ({ tag_name = "input" | "textarea"; _ } as e) ->
      let value =
        List.Assoc.find e.string_properties ~equal:String.equal "value"
        |> Option.value ~default:""
      in
      add ("[" ^ value ^ "]")
    | Element ({ tag_name = "button" | "a"; _ } as e) ->
      let label =
        match
          List.filter
            (List.concat_map e.children ~f:inline)
            ~f:(Fn.non String.is_empty)
        with
        | [] ->
          List.Assoc.find e.attributes ~equal:String.equal "title"
          |> Option.value ~default:""
        | words -> String.concat ~sep:" " words
      in
      add ("(" ^ label ^ ")")
    | Element e when List.mem block_tags e.tag_name ~equal:String.equal ->
      flush ();
      List.iter e.children ~f:walk;
      flush ()
    | Element e -> List.iter e.children ~f:walk
  in
  walk node;
  flush ();
  Queue.iter lines ~f:print_endline
;;

let text ?selector t = List.iter (node t ?selector ()) ~f:render

let names ~selector t =
  let rec inline (node : Node_helpers.t) =
    match node with
    | Text s -> [ String.strip s ]
    | Widget | Element { tag_name = "icon"; _ } -> []
    | Element e -> List.concat_map e.children ~f:inline
  in
  List.iter (node t ~selector ()) ~f:(function
    | Element e
      when List.exists e.attributes ~f:(fun (k, v) ->
             String.equal k "aria-hidden" && String.equal v "true") -> ()
    | Element e ->
      let attr name = List.Assoc.find e.attributes ~equal:String.equal name in
      let text =
        List.filter
          (List.concat_map e.children ~f:inline)
          ~f:(Fn.non String.is_empty)
        |> String.concat ~sep:" "
      in
      let name =
        match attr "aria-label", text with
        | Some label, _ -> label
        | None, "" ->
          Option.value_map
            (attr "title")
            ~default:"(no name)"
            ~f:(sprintf "(title) %s")
        | None, text -> text
      in
      let title =
        match attr "title" with
        | Some title when not (String.equal title name) ->
          sprintf " -- %s" title
        | _ -> ""
      in
      let role =
        Option.value_map (attr "role") ~default:"" ~f:(sprintf "[%s] ")
      in
      printf "%s%s%s%s\n" role e.tag_name (sprintf " %S" name) title
    | Text _ | Widget -> ())
;;

let elements ~selector t =
  List.iter (node t ~selector ()) ~f:(function
    | Element e ->
      let class_ =
        List.Assoc.find e.attributes ~equal:String.equal "class"
        |> Option.value ~default:""
      in
      printf "<%s class=%S>\n" e.tag_name class_
    | Text _ | Widget -> ())
;;

(* The view's handlers, with [inject] collecting the actions they produce. *)
let interact ?(nth = 0) t ~selector ~f =
  match List.nth (node t ~selector ()) nth with
  | None -> raise_s [%message "nothing matches" selector (nth : int)]
  | Some node ->
    Queue.clear t.actions;
    f node;
    Queue.iter t.actions ~f:(fun action ->
      print_s [%sexp (action : App.Action.t)];
      act t action)
;;

let click ?nth t ~selector =
  interact ?nth t ~selector ~f:Node_helpers.User_actions.click_on
;;

let right_click ?nth ?(at = 0, 0) t ~selector =
  let x, y = at in
  let number n =
    Js_of_ocaml.Js.Unsafe.inject
      (Js_of_ocaml.Js.number_of_float (Float.of_int n))
  in
  interact ?nth t ~selector ~f:(fun node ->
    Node_helpers.trigger
      node
      ~event_name:"oncontextmenu"
      ~extra_fields:
        [ "clientX", number x
        ; "clientY", number y
        ; ( "preventDefault"
          , Js_of_ocaml.Js.Unsafe.inject
              (Js_of_ocaml.Js.wrap_callback (fun () -> ())) )
        ; ( "stopPropagation"
          , Js_of_ocaml.Js.Unsafe.inject
              (Js_of_ocaml.Js.wrap_callback (fun () -> ())) )
        ])
;;

let mouse_event ?nth t ~selector ~event_name fields =
  let noop =
    Js_of_ocaml.Js.Unsafe.inject (Js_of_ocaml.Js.wrap_callback (fun () -> ()))
  in
  interact ?nth t ~selector ~f:(fun node ->
    Node_helpers.trigger
      node
      ~event_name
      ~extra_fields:
        (fields @ [ "preventDefault", noop; "stopPropagation", noop ]))
;;

let keydown ?nth t ~selector key =
  mouse_event
    ?nth
    t
    ~selector
    ~event_name:"onkeydown"
    [ "key", Js_of_ocaml.Js.Unsafe.inject (Js_of_ocaml.Js.string key) ]
;;

let modified_click
      ?nth
      ?(ctrl = false)
      ?(meta = false)
      ?(shift = false)
      t
      ~selector
  =
  let bool b = Js_of_ocaml.Js.Unsafe.inject (Js_of_ocaml.Js.bool b) in
  mouse_event
    ?nth
    t
    ~selector
    ~event_name:"onclick"
    [ "ctrlKey", bool ctrl; "metaKey", bool meta; "shiftKey", bool shift ]
;;

let middle_click ?nth t ~selector =
  mouse_event
    ?nth
    t
    ~selector
    ~event_name:"onmousedown"
    [ "button", Js_of_ocaml.Js.Unsafe.inject (Js_of_ocaml.Js.number_of_float 1.)
    ]
;;

let input ?nth t ~selector text =
  interact ?nth t ~selector ~f:(fun node ->
    Node_helpers.User_actions.input_text node ~text)
;;

let change ?nth t ~selector value =
  interact ?nth t ~selector ~f:(fun node ->
    Node_helpers.User_actions.change node ~value)
;;

let texts ~selector t =
  let rec inline (node : Node_helpers.t) =
    match node with
    | Text s -> [ String.strip s ]
    | Widget -> []
    | Element e -> List.concat_map e.children ~f:inline
  in
  List.map (node t ~selector ()) ~f:(fun node ->
    List.filter (inline node) ~f:(Fn.non String.is_empty)
    |> String.concat ~sep:" ")
;;
