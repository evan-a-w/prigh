open! Core
open! Import
open Html
module Action = App.Action

let option_id i = sprintf "popover-option-%d" i

let provider_name (m : App.Model.t) id =
  match id with
  | "openai" -> "OpenAI"
  | "anthropic" -> "Anthropic"
  | "google" -> "Google"
  | "deepseek" -> "DeepSeek"
  | _ ->
    List.find m.auth ~f:(fun (s : Auth_status.t) -> String.equal s.provider id)
    |> Option.value_map ~default:(Session_engine.harness_label id) ~f:(fun s ->
      s.name)
;;

let access_label (mode : Session_mode.t) =
  match mode with
  | Ask -> "Ask first"
  | Auto_edit -> "Auto-edit"
  | Smart -> "Smart"
  | Auto -> "Full access"
;;

let rail (m : App.Model.t) ~offered ~inject =
  let tab (tab : Model_menu.Tab.t) =
    let on = Model_menu.Tab.equal tab m.model_menu.tab in
    let glyph, name =
      match tab with
      | Favourites -> Html.icon Star, "Favourites"
      | Provider p -> Provider_mark.view p, provider_name m p
    in
    Node.button
      ~attrs:
        [ classes
            [ "model-rail-tab" ]
            [ "on", on
            ; ( "favourites"
              , match tab with
                | Favourites -> true
                | Provider _ -> false )
            ]
        ; Attr.type_ "button"
        ; Attr.role "tab"
        ; Attr.title name
        ; Attr.create "aria-label" name
        ; Attr.create "aria-selected" (Bool.to_string on)
        ; Attr.tabindex (-1)
        ; Attr.on_click (fun _ -> inject (Action.Model_menu_tab tab))
        ]
      [ glyph ]
  in
  match Model_menu.tabs offered with
  | favourites :: providers ->
    Node.div
      ~attrs:
        [ Attr.class_ "model-rail"
        ; Attr.role "tablist"
        ; Attr.create "aria-label" "Providers"
        ; Attr.create "aria-orientation" "vertical"
        ]
      (tab favourites
       :: div ~cls:"model-rail-rule" []
       :: List.map providers ~f:tab)
  | [] -> Node.none
;;

let provider_heading m provider =
  div
    ~cls:"model-list-head"
    [ Provider_mark.view provider; Node.text (provider_name m provider) ]
;;

let row
      (m : App.Model.t)
      ~show_provider
      ~selected
      ~inject
      i
      (item : Picker.Item.t)
  =
  if String.equal item.id App.more_id
  then
    Node.div
      ~attrs:
        [ classes [ "model-row"; "model-more" ] [ "selected", i = selected ]
        ; Attr.role "option"
        ; Attr.id (option_id i)
        ; Attr.create "aria-selected" (Bool.to_string (i = selected))
        ; Attr.on_click (fun _ -> inject Action.Model_menu_more)
        ]
      [ icon ~cls:"model-more-icon" Chevron; span ~cls:"model-name" item.label ]
  else (
    let preset = Preset_editor.find m.presets item.id in
    let model =
      Preset_editor.model
        m.models
        (Option.value_map preset ~default:item.id ~f:(fun p -> p.model))
    in
    let starred =
      List.mem
        (Preset_editor.favourites m.presets m.favourite_models)
        item.id
        ~equal:String.equal
    in
    Node.div
      ~attrs:
        [ classes
            [ "model-row" ]
            [ "selected", i = selected
            ; "marked", item.marked
            ; "starred", starred
            ]
        ; Attr.role "option"
        ; Attr.id (option_id i)
        ; Attr.create "aria-selected" (Bool.to_string (i = selected))
        ; Attr.create "aria-checked" (Bool.to_string item.marked)
        ; Attr.on_click (fun _ -> inject (Action.Picker_choose item.id))
        ]
      [ (if show_provider then Provider_mark.view item.detail else Node.none)
      ; Node.span
          ~attrs:[ Attr.class_ "model-name" ]
          [ Node.text item.label
          ; (if Option.exists preset ~f:(Fn.non Preset_editor.builtin)
             then Preset_editor_view.custom_icon ()
             else Node.none)
          ]
      ; (match preset with
         | Some p ->
           Option.value_map
             (Preset_editor.effort model p)
             ~default:Node.none
             ~f:(fun label -> span ~cls:"model-effort" label)
         | None when item.marked -> span ~cls:"model-effort" "Current"
         | _ -> Node.none)
      ; (if i < 9
         then
           Node.kbd
             ~attrs:
               [ Attr.class_ "model-key"
               ; Attr.title (sprintf "Alt+%d switches to it" (i + 1))
               ]
             [ Node.textf "Alt+%d" (i + 1) ]
         else Node.none)
      ; Node.button
          ~attrs:
            [ classes [ "model-star" ] [ "on", starred ]
            ; Attr.type_ "button"
            ; Attr.tabindex (-1)
            ; Attr.title
                (if starred
                 then "Unstar: out of the favourites (Alt+F)"
                 else "Star: into the favourites (Alt+F)")
            ; Attr.create
                "aria-label"
                ((if starred then "Unstar " else "Star ") ^ item.label)
            ; Attr.create "aria-pressed" (Bool.to_string starred)
            ; Attr.on_click (fun _ ->
                Effect.Many
                  [ Effect.Stop_propagation
                  ; inject (Action.Toggle_favourite (Some item.id))
                  ])
            ]
          [ icon Star ]
      ; (if item.marked
         then Html.mark ~cls:"model-check" Check
         else Node.span ~attrs:[ Attr.class_ "model-check" ] [])
      ])
;;

let reasoning (m : App.Model.t) ~inject =
  let current_key =
    match m.pending.model with
    | Some key -> Some key
    | None -> Option.map m.state ~f:(fun s -> s.model.key)
  in
  (* The session's own model when it is the one: its levels are the ones
     [set_thinking] accepts. *)
  let model =
    Option.bind current_key ~f:(fun key ->
      match m.state with
      | Some state when String.equal state.model.key key -> Some state.model
      | _ -> List.find m.models ~f:(fun l -> String.equal l.key key))
  in
  match model, m.state with
  | Some model, Some _
    when model.supports_thinking
         && Option.is_none (Reasoning.known_default model) -> Node.none
  | Some model, Some state when model.supports_thinking ->
    let current = Option.value m.pending.thinking ~default:state.thinking in
    let saved =
      Option.value_map (App.current_preset m) ~default:"default" ~f:(fun p ->
        p.thinking)
    in
    let default = Reasoning.resolve model saved in
    Node.div
      ~attrs:
        [ Attr.class_ "model-reasoning"
        ; Attr.role "group"
        ; Attr.create "aria-label" ("Reasoning for " ^ model.name)
        ]
      (div
         ~cls:"model-reasoning-head"
         [ span ~cls:"model-reasoning-title" "Reasoning" ]
       :: List.map
            (Reasoning.rows model ~current)
            ~f:(fun (r : Reasoning.Row.t) ->
              let marked = Option.equal String.equal default (Some r.id) in
              Node.button
                ~attrs:
                  [ classes [ "reasoning-row" ] [ "on", r.current ]
                  ; Attr.type_ "button"
                  ; Attr.tabindex (-1)
                  ; Attr.title
                      (sprintf
                         "Reasoning: %s (Alt+T cycles, /thinking %s)"
                         r.label
                         r.id)
                  ; Attr.create "aria-pressed" (Bool.to_string r.current)
                  ; Attr.on_click (fun _ -> inject (Action.Set_thinking r.id))
                  ]
                [ Node.span
                    ~attrs:[ Attr.class_ "reasoning-label" ]
                    [ Node.text r.label
                    ; (if marked
                       then span ~cls:"reasoning-default" " · default"
                       else Node.none)
                    ]
                ; (if r.current
                   then Html.mark ~cls:"reasoning-check" Check
                   else Node.span ~attrs:[ Attr.class_ "reasoning-check" ] [])
                ]))
  | Some model, Some _ ->
    div
      ~cls:"model-reasoning none"
      [ div
          ~cls:"model-reasoning-head"
          [ span ~cls:"model-reasoning-title" "Reasoning" ]
      ; div
          ~cls:"model-reasoning-note"
          [ Node.text
              (if
                 String.is_prefix model.provider ~prefix:"acp:"
                 || String.is_prefix model.provider ~prefix:"backend:acp:"
               then
                 sprintf
                   "%s chooses how much it reasons."
                   (Session_engine.harness_label model.provider)
               else "This model does not reason.")
          ]
      ]
  | _ -> Node.none
;;

(* The session's login of its provider, when it has several: a tap pins the
   session to one ([/account]). *)
let logins (m : App.Model.t) ~inject =
  let module Logins = Prigh_ui.Provider_logins in
  match m.state with
  | Some state when Option.is_some (Logins.of_session m.auth state) ->
    let provider = Logins.provider_name m.auth state.model.provider in
    Node.div
      ~attrs:
        [ Attr.class_ "model-reasoning model-logins"
        ; Attr.role "group"
        ; Attr.create "aria-label" (provider ^ " login")
        ]
      (div
         ~cls:"model-reasoning-head"
         [ span ~cls:"model-reasoning-title" "Login"
         ; span ~cls:"model-reasoning-model" provider
         ]
       :: List.map
            (Logins.session_rows m.auth state)
            ~f:(fun (r : Logins.Row.t) ->
              let on = r.marked in
              Node.button
                ~attrs:
                  [ classes [ "reasoning-row" ] [ "on", on ]
                  ; Attr.type_ "button"
                  ; Attr.tabindex (-1)
                  ; Attr.title (sprintf "%s (%s)" r.detail r.id)
                  ; Attr.create "aria-pressed" (Bool.to_string on)
                  ; Attr.on_click (fun _ -> inject (Action.Run r.id))
                  ]
                [ span ~cls:"reasoning-label" r.label
                ; (if on
                   then Html.mark ~cls:"reasoning-check" Check
                   else Node.span ~attrs:[ Attr.class_ "reasoning-check" ] [])
                ]))
  | _ -> Node.none
;;

(* The same searchable picker as /account: even on a phone the model list
   keeps its space however many logins are shared with the user. *)
let session_login (m : App.Model.t) ~inject =
  let module Logins = Prigh_ui.Provider_logins in
  match m.state with
  | Some state when Option.is_some (Logins.session_adapter state) ->
    let label = Option.value state.engine.login ~default:"CLI login" in
    Node.button
      ~attrs:
        [ Attr.class_ "model-session-login model-access-button"
        ; Attr.type_ "button"
        ; Attr.title "Choose a login for this session (/account)"
        ; Attr.on_click (fun _ -> inject (Action.Run "/account"))
        ]
      [ span ~cls:"model-reasoning-title" "Session login"
      ; span ~cls:"model-reasoning-model" label
      ; icon Chevron
      ]
  | _ -> Node.none
;;

let access (m : App.Model.t) ~inject =
  match m.state with
  | None -> Node.none
  | Some state ->
    let current =
      Option.value m.pending.mode ~default:(Session_mode.of_state state)
    in
    let open_ = m.model_menu.access_open in
    Node.div
      ~attrs:[ classes [ "model-access" ] [ "open", open_ ] ]
      [ (if open_
         then
           Node.div
             ~attrs:
               [ Attr.class_ "model-access-menu menu-surface"
               ; Attr.role "menu"
               ; Attr.create "aria-label" "When tools ask first"
               ]
             (List.map Web_mode.choices ~f:(fun mode ->
                let on = Session_mode.equal mode current in
                Node.button
                  ~attrs:
                    [ classes [ "model-access-item" ] [ "on", on ]
                    ; Attr.type_ "button"
                    ; Attr.role "menuitemradio"
                    ; Attr.create "aria-checked" (Bool.to_string on)
                    ; Attr.title (Session_mode.describe mode)
                    ; Attr.on_click (fun _ ->
                        Effect.Many
                          [ inject Action.Model_menu_access
                          ; inject (Action.Set_mode mode)
                          ])
                    ]
                  [ icon Shield
                  ; Node.span
                      ~attrs:[ Attr.class_ "menu-text" ]
                      [ span ~cls:"menu-label" (access_label mode)
                      ; span ~cls:"menu-detail" (Session_mode.title mode)
                      ]
                  ; (if on
                     then Html.mark ~cls:"model-check" Check
                     else Node.span ~attrs:[ Attr.class_ "model-check" ] [])
                  ]))
         else Node.none)
      ; Node.button
          ~attrs:
            [ classes
                [ "model-access-button" ]
                [ "never-asks", Approval_mode.equal current Auto ]
            ; Attr.type_ "button"
            ; Attr.title
                (sprintf
                   "%s (Alt+M cycles, /mode picks)"
                   (String.capitalize (Session_mode.describe current)))
            ; Attr.create "aria-haspopup" "menu"
            ; Attr.create "aria-expanded" (Bool.to_string open_)
            ; Attr.on_click (fun _ -> inject Action.Model_menu_access)
            ]
          [ icon Shield
          ; span ~cls:"chip-label" (access_label current)
          ; icon ~cls:"chevron" Chevron
          ]
      ]
;;

let advanced ~inject =
  Node.button
    ~attrs:
      [ Attr.class_ "model-access-button preset-open"
      ; Attr.type_ "button"
      ; Attr.title "Manage model presets"
      ; Attr.create "aria-label" "Manage model presets"
      ; Attr.on_click (fun _ -> inject Action.Open_presets)
      ]
    [ Node.text "…" ]
;;

(* Why an external agent CLI could not list its models (for the session's
   adapter with fix buttons, or for any browsed Bridge/Host tab whose CLI
   reported a problem). *)
let harness_trouble (m : App.Model.t) ~inject =
  let browsed_adapter =
    match m.model_menu.tab with
    | Provider p when not (Engine_mode.equal (Engine_mode.of_provider p) Native)
      -> Some p
    | _ -> None
  in
  let session_trouble =
    match m.state with
    | Some
        { engine =
            { adapter = Some cur
            ; models = Some (Failed { message; fixes; _ })
            ; _
            }
        ; _
        }
      when Option.equal String.equal browsed_adapter (Some cur)
           || Model_menu.Tab.equal m.model_menu.tab Favourites
           || Option.exists m.state ~f:(fun state ->
             Model_menu.Tab.equal
               m.model_menu.tab
               (Provider (Preset_editor.maker state.model))) ->
      Some
        (Node.div
           ~attrs:[ Attr.class_ "model-trouble"; Attr.role "alert" ]
           [ div ~cls:"model-trouble-text" [ Node.text message ]
           ; div
               ~cls:"model-trouble-fixes"
               (List.map fixes ~f:(fun fix ->
                  Node.button
                    ~attrs:
                      [ Attr.class_ "model-trouble-fix"
                      ; Attr.type_ "button"
                      ; Attr.title (Harness_models.Fix.command fix)
                      ; Attr.on_click (fun _ ->
                          inject (Action.Run (Harness_models.Fix.command fix)))
                      ]
                    [ Node.text (Harness_models.Fix.label fix) ]))
           ])
    | _ -> None
  in
  match session_trouble with
  | Some node -> node
  | None ->
    (match browsed_adapter, m.adapters.statuses with
     | Some adapter, Some (Ok statuses) ->
       let want_host =
         if String.is_prefix adapter ~prefix:"backend:"
         then Some Host.backend_id
         else Option.map m.state ~f:(fun s -> s.active_host)
       in
       (match
          List.find statuses ~f:(fun (s : Adapter_status.t) ->
            String.equal s.adapter adapter
            && Option.equal String.equal (Some s.host) want_host)
        with
        | Some { problem = Some problem; _ } ->
          Node.div
            ~attrs:[ Attr.class_ "model-trouble"; Attr.role "alert" ]
            [ div ~cls:"model-trouble-text" [ Node.text problem ] ]
        | _ -> Node.none)
     | _ -> Node.none)
;;

let view (m : App.Model.t) (p : Picker.t) ~inject =
  match m.model_menu.editor with
  | Some editor -> Preset_editor_view.view m editor ~inject ~access_label
  | None ->
    let offered = App.offered_models m in
    let visible = Picker.visible p in
    let selected = Picker.selected p in
    let query = Picker.query p in
    let active =
      if List.is_empty visible
      then Attr.empty
      else Attr.create "aria-activedescendant" (option_id selected)
    in
    let empty =
      match visible, m.model_menu.tab with
      | [], _ when not (String.is_empty query) ->
        Some
          (sprintf "Nothing matches “%s”: Backspace widens the search." query)
      | [], Favourites ->
        Some
          "No favourites yet: star a model (its ☆, or Alt+F) to keep it here."
      | [], Provider _ -> Some "No models here."
      | _ :: _, _ -> None
    in
    let heading =
      if not (String.is_empty query)
      then "All providers"
      else (
        match m.model_menu.tab with
        | Favourites -> "Favourites"
        | Provider p -> provider_name m p)
    in
    Node.div
      ~attrs:
        [ Attr.class_
            "loon chip-popover menu-surface model-menu bg-popover \
             text-popover-foreground rounded-lg shadow-md ring-1 \
             ring-foreground/10"
        ; Attr.create "data-slot" "popover-content"
        ; Attr.id "chip-popover"
        ; Attr.create "data-chip" "model"
        ; Attr.role "dialog"
        ; Attr.create "aria-label" "Model"
        ]
      [ div
          ~cls:"model-menu-body"
          [ rail m ~offered ~inject
          ; div
              ~cls:"model-menu-main"
              [ Node.div
                  ~attrs:
                    [ Attr.class_ "popover-search"
                    ; Attr.create "data-slot" "command-input-wrapper"
                    ]
                  [ icon Search
                  ; Node.input
                      ~attrs:
                        [ Attr.id "popover-filter"
                        ; Attr.type_ "text"
                        ; Attr.create "aria-label" "Search models"
                        ; Attr.role "combobox"
                        ; Attr.create "aria-controls" "popover-list"
                        ; Attr.create "aria-expanded" "true"
                        ; Attr.create "aria-autocomplete" "list"
                        ; active
                        ; Attr.placeholder "Search models..."
                        ; Attr.value query
                        ; Attr.create "autocomplete" "off"
                        ; Attr.create "spellcheck" "false"
                        ; Attr.on_input (fun _ text ->
                            inject (Action.Picker_query text))
                        ]
                      ()
                  ]
              ; harness_trouble m ~inject
              ; (match String.is_empty query, m.model_menu.tab with
                 | true, Provider provider -> provider_heading m provider
                 | false, _ when not (List.is_empty visible) -> Node.none
                 | _ -> div ~cls:"model-list-head" [ Node.text heading ])
              ; (match empty with
                 | Some _ when List.is_empty offered && String.is_empty query ->
                   div
                     ~cls:"popover-empty"
                     [ Node.text "No presets available. "
                     ; Node.button
                         ~attrs:
                           [ Attr.class_ "pe-button"
                           ; Attr.type_ "button"
                           ; Attr.on_click (fun _ ->
                               inject
                                 (Action.Edit_preset (Preset_editor.create None)))
                           ]
                         [ Node.text "Add from catalogue" ]
                     ]
                 | Some text -> div ~cls:"popover-empty" [ Node.text text ]
                 | None ->
                   Node.div
                     ~key:
                       (sprintf
                          "%s|%s|%b"
                          query
                          (Sexp.to_string
                             (Model_menu.Tab.sexp_of_t m.model_menu.tab))
                          m.model_menu.more)
                     ~attrs:
                       [ Attr.class_ "popover-items model-list"
                       ; Attr.create "data-slot" "command-list"
                       ; Attr.id "popover-list"
                       ; Attr.role "listbox"
                       ; Attr.create "aria-label" heading
                       ]
                     (let show_provider =
                        String.is_empty query
                        && Model_menu.Tab.equal m.model_menu.tab Favourites
                      in
                      let render = row m ~show_provider ~selected ~inject in
                      if String.is_empty query
                      then List.mapi visible ~f:render
                      else
                        List.mapi visible ~f:(fun i item ->
                          item.detail, render i item)
                        |> List.group ~break:(fun (a, _) (b, _) ->
                          not (String.equal a b))
                        |> List.map ~f:(fun group ->
                          let provider = fst (List.hd_exn group) in
                          Node.div
                            ~attrs:
                              [ Attr.role "group"
                              ; Attr.create
                                  "aria-label"
                                  (provider_name m provider)
                              ]
                            (provider_heading m provider
                             :: List.map group ~f:snd))))
              ]
          ; reasoning m ~inject
          ; logins m ~inject
          ]
      ; session_login m ~inject
      ; div
          ~cls:"model-menu-foot"
          [ span
              ~cls:"menu-keys"
              "↑ ↓ models · ← → providers · Enter switches · Esc closes"
          ; div
              ~cls:"model-foot-controls"
              [ access m ~inject; advanced ~inject ]
          ]
      ]
;;
