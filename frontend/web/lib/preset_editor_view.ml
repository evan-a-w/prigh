open! Core
open! Import
open Html
module E = Preset_editor
module P = Model_preset
module A = App.Action

let custom_icon () =
  Node.span
    ~attrs:
      [ Attr.class_ "preset-kind"
      ; Attr.role "img"
      ; Attr.title "Custom preset"
      ; Attr.create "aria-label" "Custom preset"
      ]
    [ icon User ]
;;

let view ?(embedded = false) (m : App.Model.t) (t : E.t) ~inject ~access_label =
  let resolve = E.model m.models in
  let problem = App.preset_problem m in
  let blocked key = Option.is_some (problem key (resolve key)) in
  let mark (p : P.t) model =
    Provider_mark.view
      (match model with
       | Some l -> E.maker l
       | None -> Provider_mark.of_key p.model)
  in
  let engine (p : P.t) = E.engine_name (E.provider p.model) in
  let reason = function
    | None -> Node.none
    | Some text -> span ~cls:"pe-reason" text
  in
  let edit t = A.Edit_preset t in
  let change p = edit { t with draft = Some p } in
  let button ?(cls = "") ?(attrs = []) ?(disabled = false) ?on action nodes =
    Node.button
      ~attrs:
        ([ Attr.type_ "button"
         ; classes [ "pe-button"; cls ] [ "on", Option.value on ~default:false ]
         ; Attr.on_click (fun _ -> inject action)
         ]
         @ (if disabled then [ Attr.disabled ] else [])
         @ Option.value_map on ~default:[] ~f:(fun b ->
           [ Attr.create "aria-pressed" (Bool.to_string b) ])
         @ attrs)
      nodes
  in
  let input id title value f =
    Node.input
      ~attrs:
        [ Attr.type_ "text"
        ; Attr.id id
        ; Attr.value value
        ; Attr.placeholder title
        ; Attr.create "aria-label" title
        ; Attr.on_input (fun _ s -> inject (f s))
        ]
      ()
  in
  let field title nodes =
    div
      ~cls:"pe-field"
      [ span ~cls:"pe-label" title; div ~cls:"pe-options" nodes ]
  in
  let note text = span ~cls:"pe-note" text in
  let catalogue draft = edit { (E.create draft) with catalogue = true } in
  let row (p : P.t) =
    let model = resolve p.model in
    let on = Option.exists t.draft ~f:(fun d -> String.equal d.id p.id) in
    button
      ~cls:"pe-row"
      ~attrs:(if on then [ Attr.id "preset-selected" ] else [])
      ~on
      (edit (E.create (Some p)))
      [ mark p model
      ; div
          [ div
              ~cls:"pe-name"
              [ Node.text p.name
              ; (if E.builtin p then Node.none else custom_icon ())
              ]
          ; note (engine p)
          ]
      ; (if List.mem m.previous_presets p.id ~equal:String.equal
         then note "Previous"
         else Option.value_map (E.effort model p) ~default:Node.none ~f:note)
      ]
  in
  let rail =
    div
      ~cls:"pe-rail"
      [ button
          ~cls:"pe-add"
          (catalogue None)
          [ Node.text "+ Add from catalogue" ]
      ; div ~cls:"pe-list" (List.map m.presets ~f:row)
      ]
  in
  let models =
    let choices = E.visible t m.models in
    let mode o =
      button
        ~on:(Option.equal Engine_mode.equal t.mode o)
        (edit { t with mode = o })
        [ Node.text
            (Option.value_map o ~default:"All engines" ~f:Engine_mode.label)
        ]
    in
    div
      ~cls:"pe-catalogue"
      [ input "preset-search" "Search models and engines" t.query (fun query ->
          edit { t with query })
      ; div
          ~cls:"pe-options"
          (mode None :: List.map Engine_mode.all ~f:(fun x -> mode (Some x)))
      ; div
          ~cls:"pe-list"
          (if List.is_empty choices
           then
             [ note
                 (if E.Catalogue.equal m.catalogue Loading
                  then E.loading
                  else if E.Catalogue.equal m.catalogue Failed
                  then E.failed
                  else if not (String.is_empty (String.strip t.query))
                  then "No matches. Try a shorter search or choose All engines."
                  else (
                    match t.mode with
                    | None ->
                      "No models available. Check your provider logins and \
                       engines in Settings."
                    | Some mode ->
                      sprintf
                        "No %s models available. Choose All engines or check \
                         Settings."
                        (Engine_mode.label mode)))
             ]
           else
             List.map choices ~f:(fun (l : Llm.t) ->
               let issue = problem l.key (Some l) in
               button
                 ~cls:"pe-row"
                 ~disabled:(Option.is_some issue)
                 (edit (E.choose t l))
                 [ Provider_mark.view (E.maker l)
                 ; div [ span ~cls:"pe-name" l.name; note l.key; reason issue ]
                 ; note (E.engine l)
                 ]))
      ]
  in
  let fork (p : P.t) =
    button
      ~cls:"pe-fork"
      (change { p with id = ""; name = p.name ^ " copy" })
      [ Node.text "Fork preset" ]
  in
  let summary (p : P.t) =
    let model = resolve p.model in
    let info label value =
      div ~cls:"pe-detail" [ span ~cls:"pe-note" label; Node.text value ]
    in
    div
      ~cls:"pe-settings pe-summary"
      [ div
          ~cls:"pe-heading"
          [ mark p model; span ~cls:"pe-title" p.name; note "Built-in" ]
      ; reason (problem p.model model)
      ; info "Engine" (engine p)
      ; Option.value_map (E.effort model p) ~default:Node.none ~f:(fun level ->
          info "Reasoning" (level ^ " · default"))
      ; info
          "Auto-compaction"
          (Option.value_map p.compaction ~default:"Inherit" ~f:(sprintf "%d%%"))
      ; note "The configured token limit can trigger compaction earlier."
      ; info
          "Access"
          (Option.value_map
             (Option.bind p.access ~f:Approval_mode.of_string)
             ~default:"Keep current"
             ~f:access_label)
      ; fork p
      ]
  in
  let settings (p : P.t) =
    let model = resolve p.model in
    let level (r : Reasoning.Row.t) =
      button
        ~on:r.current
        (change { p with thinking = (if r.default then "default" else r.id) })
        [ Node.text (if r.default then r.label ^ " · default" else r.label) ]
    in
    let levels =
      match model with
      | Some l when l.supports_thinking ->
        Reasoning.rows l ~current:p.thinking |> List.map ~f:level
      | _ -> []
    in
    let access approval =
      let access = Option.map approval ~f:Approval_mode.to_string in
      button
        ~on:(Option.equal String.equal p.access access)
        (change { p with access })
        [ Node.text
            (Option.value_map approval ~default:"Keep current" ~f:access_label)
        ]
    in
    let percent = Option.value p.compaction ~default:80 in
    let compact = Option.is_some p.compaction in
    let unsupported =
      Option.exists m.state ~f:(fun state ->
        String.equal state.model.key p.model
        && Session_engine.Compact.equal
             state.engine.capabilities.compact
             Unsupported)
    in
    div
      ~cls:"pe-settings"
      [ field
          "Preset name"
          [ input "preset-name" "Preset name" p.name (fun name ->
              change { p with name })
          ]
      ; field
          "Model and engine"
          [ button
              ~cls:"pe-row"
              (catalogue (Some p))
              [ div
                  [ span
                      ~cls:"pe-name"
                      (Option.value_map model ~default:p.model ~f:(fun l ->
                         l.name))
                  ; note (engine p)
                  ]
              ; span ~cls:"pe-link" "Change"
              ]
          ]
      ; reason (problem p.model model)
      ; (if List.is_empty levels then Node.none else field "Reasoning" levels)
      ; field
          "Auto-compaction"
          (if unsupported
           then [ note "Unavailable on this engine" ]
           else
             [ button
                 ~on:(not compact)
                 (change { p with compaction = None })
                 [ Node.text "Inherit" ]
             ; button
                 ~on:compact
                 (change { p with compaction = Some percent })
                 [ Node.textf "%d%%" percent ]
             ; Node.input
                 ~attrs:
                   [ Attr.type_ "range"
                   ; Attr.create "min" "1"
                   ; Attr.create "max" "80"
                   ; Attr.create "aria-label" "Context percentage"
                   ; Attr.value (Int.to_string percent)
                   ; Attr.on_input (fun _ s ->
                       inject
                         (change { p with compaction = Int.of_string_opt s }))
                   ]
                 ()
             ; note "The configured token limit can trigger compaction earlier."
             ])
      ; field
          "Access"
          (access None
           :: List.map Approval_mode.all ~f:(fun x -> access (Some x)))
      ; div
          ~cls:"pe-options"
          (if String.is_empty p.id
           then []
           else
             [ fork p
             ; (if List.mem m.previous_presets p.id ~equal:String.equal
                then Node.none
                else
                  button
                    ~cls:"pe-replace"
                    (edit { (E.create None) with replacing = Some p.id })
                    [ Node.text "Replace" ])
             ; button
                 ~cls:"pe-remove"
                 (A.Remove_preset p.id)
                 [ Node.text "Remove" ]
             ])
      ]
  in
  div
    ~cls:"preset-editor"
    ~attrs:
      (if embedded
       then []
       else
         [ Attr.id "chip-popover"
         ; Attr.role "dialog"
         ; Attr.create "aria-modal" "true"
         ; Attr.create "aria-label" "Model presets"
         ])
    [ (if embedded
       then Node.none
       else
         div
           ~cls:"pe-head"
           [ span ~cls:"pe-title" "Model presets"
           ; button
               ~attrs:[ Attr.id "preset-close" ]
               A.Close_dialog
               [ Node.text "Back" ]
           ])
    ; div
        ~cls:"pe-body"
        [ rail
        ; (match t.draft with
           | Some p when (not t.catalogue) && E.builtin p -> summary p
           | Some p when not t.catalogue -> settings p
           | _ -> models)
        ]
    ; div
        ~cls:"pe-foot"
        (match t.draft with
         | Some p when (not t.catalogue) && E.builtin p ->
           [ note "Fork to customise"
           ; button
               ~cls:"pe-save"
               ~disabled:(blocked p.model)
               (A.Use_preset p.id)
               [ Node.text "Use preset" ]
           ]
         | Some p when not t.catalogue ->
           [ note
               (if Option.is_some t.replacing
                then "Previous preset moves to Show more"
                else if String.is_empty p.id
                then "New preset"
                else p.name)
           ; button
               ~cls:"pe-save"
               ~disabled:
                 (String.is_empty (String.strip p.name) || blocked p.model)
               (A.Save_preset p)
               [ Node.text "Save and use" ]
           ]
         | _ ->
           [ note
               (if Option.is_some t.replacing
                then "Choose the replacement model and engine"
                else "Choose a model and engine")
           ])
    ]
;;
