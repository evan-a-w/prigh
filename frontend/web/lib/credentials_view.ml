open! Core
open! Import
open Html
open Credential_reply
open Credentials.Action

let methods (a : Account.t) =
  List.filter_map
    [ a.password, "Password"
    ; a.oidc, "Authentik"
    ; a.token, "Token"
    ; a.host_token, "Host token"
    ]
    ~f:(fun (yes, label) -> Option.some_if yes label)
  |> function
  | [] -> "No sign-in method"
  | labels -> String.concat labels ~sep:", "
;;

let who (a : Account.t) =
  a.user ^ Option.value_map a.email ~default:"" ~f:(fun e -> " (" ^ e ^ ")")
;;

(* Leave passwords in the form until submission, outside the model and VDOM. *)
let field id =
  let open Js_of_ocaml in
  Option.value_map
    (Dom_html.getElementById_coerce id Dom_html.CoerceTo.input)
    ~default:""
    ~f:(fun el -> Js.to_string el##.value)
;;

let view (m : App.Model.t) ~inject =
  let t = m.credentials in
  let act a = inject (App.Action.Credential_action a) in
  let busy = Option.is_some t.pending in
  let btn ?(cls = "") ?(disabled = false) label action =
    button
      ~cls:("narrow:min-h-11 " ^ cls)
      ~disabled:(busy || disabled)
      ~on_click:(act action)
      [ Node.text label ]
  in
  let actions = div ~cls:"flex flex-wrap gap-2" in
  let note s = span ~cls:"text-sm text-muted-foreground" s in
  let title s = span ~cls:"text-base font-semibold" s in
  let cancel = btn ~cls:"ghost" "Cancel" Back in
  let input ?(kind = "text") ?(auto = "off") ?(attrs = []) id label =
    Node.label
      ~attrs:[ Attr.class_ "flex min-w-0 flex-col gap-1 text-sm font-medium" ]
      [ Node.text label
      ; Node.input
          ~attrs:
            ([ Attr.id id
             ; Attr.type_ kind
             ; Attr.class_ (Settings_row.input_cls "w-full min-w-0")
             ; Attr.create "autocomplete" auto
             ; Attr.create "autocapitalize" "off"
             ; Attr.create "spellcheck" "false"
             ; (if busy then Attr.disabled else Attr.empty)
             ]
             @ attrs)
          ()
      ]
  in
  let form ~key ~label ~submit fields =
    Node.form
      ~key
      ~attrs:
        [ Attr.class_ "flex min-w-0 flex-col gap-3"
        ; Attr.on_submit (fun ev ->
            Js_of_ocaml.Dom.preventDefault ev;
            if busy then Effect.Ignore else act (submit ()))
        ]
      (fields
       @ [ actions
             [ Node.button
                 ~attrs:
                   [ Attr.type_ "submit"
                   ; Attr.class_ "btn primary narrow:min-h-11"
                   ; (if busy then Attr.disabled else Attr.empty)
                   ]
                 [ Node.text label ]
             ; cancel
             ]
         ])
  in
  let picker (i : Inventory.t) source =
    let accounts =
      List.filter i.accounts ~f:(fun a ->
        not (Option.exists source ~f:(String.equal a.user)))
    in
    let rows =
      Prigh_ui.Fuzzy.rank ~query:t.query accounts ~key:(fun a ->
        who a ^ " " ^ methods a)
    in
    let row (a : Account.t) =
      let other_admin =
        a.superuser
        && not
             (Option.exists m.hello ~f:(fun h ->
                Option.equal String.equal h.user (Some a.user)))
      in
      let read_only = Option.is_none source && other_admin in
      Node.button
        ~key:a.user
        ~attrs:
          [ Attr.type_ "button"
          ; Attr.class_
              "flex w-full min-w-0 flex-col gap-1 rounded-md border-b px-2 \
               py-3 text-left hover:bg-accent focus-visible:ring-2 \
               focus-visible:ring-ring"
          ; (if busy || read_only || Option.is_some i.pending
             then Attr.disabled
             else Attr.empty)
          ; Attr.on_click (fun _ ->
              act
                (if Option.is_some source then Preview a.user else Manage a.user))
          ]
        [ div
            ~cls:"flex w-full flex-wrap items-baseline gap-x-2"
            [ span ~cls:"font-semibold" a.user
            ; (if a.superuser
               then span ~cls:"text-xs text-primary" "Admin"
               else Node.none)
            ; note (Option.value a.email ~default:"")
            ]
        ; note (methods a)
        ; (if read_only
           then note "Only this administrator can manage their credentials."
           else Node.none)
        ]
    in
    [ input
        ~kind:"search"
        "credential-filter"
        "Find an account"
        ~attrs:[ Attr.value t.query; Attr.on_input (fun _ q -> act (Filter q)) ]
    ; (if List.is_empty rows
       then note "No accounts match. Try a different name or email."
       else div (List.map rows ~f:row))
    ]
  in
  let content (i : Inventory.t) =
    match t.page with
    | Accounts ->
      [ actions
          [ btn
              ~disabled:(Option.is_some i.pending)
              ~cls:"primary"
              "New account"
              Create
          ; (if i.pull_enabled
             then
               btn
                 ~disabled:(Option.is_some i.pending)
                 "Pull from Authentik"
                 Pull_accounts
             else Node.none)
          ; btn ~cls:"ghost" "Refresh" Refresh
          ]
      ]
      @ Option.to_list
          (Option.map i.pending ~f:(fun s ->
             note
               (s
                ^ " is queued. Restart the backend before making more changes."
               )))
      @ picker i None
    | Pull ->
      [ title "Pull from Authentik?"
      ; note
          "Create accounts for eligible Authentik users, even when sign-up is \
           off. Matching emails won’t link accounts."
      ; actions [ btn ~cls:"primary" "Confirm import" Confirm; cancel ]
      ]
    | Disable a ->
      [ title ("Disable password for " ^ who a ^ "?")
      ; note "Check that this account has another way to sign in."
      ; actions [ btn ~cls:"danger" "Confirm disable" Confirm; cancel ]
      ]
    | Edit account ->
      let required = Attr.create "required" "" in
      let name = Option.value_map account ~default:"" ~f:(fun a -> a.user) in
      let email =
        Option.bind account ~f:(fun a -> a.email) |> Option.value ~default:""
      in
      let existing = Option.exists account ~f:(fun a -> a.password) in
      let submit () =
        Save
          { user = field "credential-user"
          ; email = field "credential-email"
          ; password = field "credential-password"
          }
      in
      [ form
          ~key:("edit-" ^ name)
          ~submit
          ~label:
            (if Option.is_none account
             then "Create account"
             else if existing
             then "Reset password"
             else "Set password")
          [ (match account with
             | None -> input "credential-user" "Username" ~attrs:[ required ]
             | Some a ->
               div ~cls:"flex flex-col" [ title a.user; note (methods a) ])
          ; input
              ~kind:"email"
              "credential-email"
              "Email"
              ~attrs:[ required; Attr.create "value" email ]
          ; input
              ~kind:"password"
              ~auto:"new-password"
              "credential-password"
              "New password"
              ~attrs:[ required ]
          ]
      ]
      @
        (match account with
        | None -> []
        | Some _ ->
          [ div
              ~cls:"border-t pt-3"
              [ actions
                  [ (if existing
                     then btn "Disable password" Disable_password
                     else Node.none)
                  ; btn
                      ~disabled:(Option.is_some i.pending)
                      "Merge into another account"
                      Merge
                  ]
              ]
          ])
    | Choose a ->
      [ title ("Merge " ^ who a ^ " into…")
      ; note
          "Choose the account to keep. You’ll review the merge before \
           confirming."
      ; actions [ cancel ]
      ]
      @ picker i (Some a.user)
    | Review (a, b, p) ->
      [ title "Review merge"
      ; div
          ~cls:"flex flex-col gap-2 border-l-2 border-primary pl-3"
          [ note "Retire source"
          ; title (who a)
          ; note "Move into target"
          ; title (who b)
          ]
      ; note
          (sprintf
             "%d session%s and %d settings file%s. Non-default settings from \
              %s win conflicts. Defaults won’t overwrite %s’s choices."
             p.sessions
             (if p.sessions = 1 then "" else "s")
             p.settings
             (if p.settings = 1 then "" else "s")
             a.user
             b.user)
      ; note
          ("At the next backend restart, "
           ^ a.user
           ^ " and its credentials will be retired. Reconnect tool hosts under \
              the new account. This cannot be undone.")
      ; (if List.is_empty p.exclusions
         then Node.none
         else
           div
             ~cls:"flex flex-col gap-1"
             (title "Excluded"
              :: List.map p.exclusions ~f:(fun s -> note ("• " ^ s))))
      ; (if not p.transfer_admin
         then Node.none
         else
           Node.label
             ~attrs:
               [ Attr.class_ "flex min-h-11 items-center gap-2 font-medium" ]
             [ Node.input
                 ~attrs:
                   [ Attr.type_ "checkbox"
                   ; (if busy then Attr.disabled else Attr.empty)
                   ; Attr.checked_prop t.transfer
                   ; Attr.on_change (fun _ _ -> act (Transfer (not t.transfer)))
                   ]
                 ()
             ; Node.text ("Transfer admin rights to " ^ b.user)
             ])
      ; input
          "credential-confirm"
          ("Type " ^ p.confirmation)
          ~attrs:[ Attr.value t.typed; Attr.on_input (fun _ s -> act (Type s)) ]
      ; actions
          [ btn
              ~cls:"danger"
              ~disabled:(not (Credentials.can_merge t))
              "Queue merge"
              Queue
          ; cancel
          ]
      ]
  in
  div
    ~cls:
      "credentials mt-4 flex min-w-0 flex-col gap-3 text-sm \
       [overflow-wrap:anywhere]"
    ([ Option.value_map t.notice ~default:Node.none ~f:(fun s ->
         span ~attrs:[ Attr.role "status" ] s)
     ; Option.value_map t.error ~default:Node.none ~f:(fun s ->
         span ~cls:"text-destructive" ~attrs:[ Attr.role "alert" ] s)
     ; (if busy
        then span ~attrs:[ Attr.role "status" ] "Working…"
        else Node.none)
     ]
     @
     match t.inventory with
     | None -> if busy then [] else [ btn "Refresh accounts" Refresh ]
     | Some i -> content i)
;;
