open! Core
open! Import
open Html
module Logins = Prigh_ui.Provider_logins
module Text = Prigh_ui.Login_usage_text

let limits (m : App.Model.t) (l : Logins.Login.t) =
  match m.usage.usage with
  | Some (Ok u) ->
    Option.map (Text.limits_of (Some u) ~ref_:l.account.ref_) ~f:(fun s ->
      s, Usage_meter.now m u)
  | Some (Error _) | None -> None
;;

let window m ~now (w : Subscription_usage.Window.t) =
  div
    ~cls:"login-usage-window flex flex-col gap-1"
    [ div
        ~cls:
          "flex flex-wrap items-baseline justify-between gap-x-3 text-xs \
           text-muted-foreground"
        [ span ~cls:"font-medium text-foreground" w.label
        ; span ~cls:"login-usage-resets" (Usage_meter.resets m ~now w)
        ]
    ; Usage_meter.meter w
    ]
;;

let periods (l : Logins.Login.t) =
  match l.account.usage with
  | Some u when not (Login_usage.Totals.is_empty u.last_30_days) ->
    let cost = Text.billed l.account in
    let cell name (t : Login_usage.Totals.t) =
      div
        ~cls:"login-usage-period flex min-w-0 flex-col"
        [ span ~cls:"text-[11px] uppercase tracking-wide" name
        ; span ~cls:"tabular-nums text-foreground" (Text.compact ~cost t)
        ]
    in
    Some
      (div
         ~cls:
           "login-usage-periods grid grid-cols-3 gap-x-3 text-xs \
            text-muted-foreground"
         [ cell "Today" u.today
         ; cell "7 days" u.last_7_days
         ; cell "30 days" u.last_30_days
         ])
  | _ -> None
;;

let users (m : App.Model.t) (l : Logins.Login.t) =
  match Map.find m.login_users l.account.ref_ with
  | None | Some [] -> None
  | Some users ->
    let cost = Text.billed l.account in
    Option.some
    @@ Node.ul
         ~attrs:
           [ Attr.class_
               "login-usage-users flex flex-col gap-0.5 text-xs \
                text-muted-foreground"
           ; Attr.create "aria-label" "Usage by user"
           ]
         (List.map users ~f:(fun (u : Login_usage.User.t) ->
            Node.li
              ~attrs:[ Attr.class_ "login-usage-user flex flex-wrap gap-x-2" ]
              [ span
                  ~cls:"min-w-[6ch] font-medium text-foreground"
                  (if u.you then "You" else u.user)
              ; span
                  ~cls:"tabular-nums"
                  (if Login_usage.Totals.is_empty u.usage.last_30_days
                   then "nothing in 30 days"
                   else
                     sprintf
                       "today %s · 30 days %s"
                       (Text.compact ~cost u.usage.today)
                       (Text.compact ~cost u.usage.last_30_days))
              ]))
;;

let parts m (l : Logins.Login.t) =
  let windows =
    match limits m l with
    | Some (Limits { windows; _ }, now) -> List.map windows ~f:(window m ~now)
    | Some (Failed e, _) ->
      [ span
          ~cls:"login-usage-failed text-xs text-primary"
          ("Limits unknown: " ^ e)
      ]
    | Some ((Not_signed_in | Api_key), _) | None -> []
  in
  windows @ List.filter_opt [ periods l; users m l ]
;;

let shown m l =
  match limits m l with
  | Some ((Limits _ | Failed _), _) -> true
  | _ -> not (List.is_empty (parts m l))
;;

let details m l =
  match parts m l with
  | [] -> Node.none
  | parts ->
    div ~cls:"login-usage col-span-full flex min-w-0 flex-col gap-2" parts
;;

let named_by_lab ~lab (l : Logins.Login.t) =
  (not (Text.billed l.account))
  && List.mem
       [ "Plus/Pro"; "Claude Pro/Max"; "Pro/Max"; lab ]
       (Logins.name l)
       ~equal:String.equal
;;

let row m ~inject ~lab (l : Logins.Login.t) =
  let label = Logins.name l in
  let account_name =
    if Text.billed l.account
    then label
    else (
      let subscription =
        match limits m l with
        | Some (status, _) -> Lab.subscription lab status
        | None -> lab
      in
      if named_by_lab ~lab l then subscription else label ^ " · " ^ subscription)
  in
  let open Settings_row in
  let run command = inject (App.Action.Run command) in
  let ref_ = l.account.ref_ in
  let menu = "/accounts menu " ^ ref_ in
  let title = Logins.title l in
  let action ~verb ~command ~text =
    button
      ~cls:"small"
      ~title:command
      ~label:(verb ^ " " ^ title)
      ~on_click:(run command)
      [ Node.text text ]
  in
  row
    ~cls:"provider-login"
    ~name:account_name
    ~about:(String.capitalize (Logins.detail l) ^ ".")
    ~below:(details m l)
    ((match l.account.shared_by with
      | Some _ when l.account.hidden ->
        [ action ~verb:"Show" ~command:("/accounts show " ^ ref_) ~text:"Show" ]
      | Some _ ->
        [ action ~verb:"Hide" ~command:("/accounts hide " ^ ref_) ~text:"Hide" ]
      | None when l.account.shareable ->
        [ action
            ~verb:"Share"
            ~command:("/accounts share " ^ ref_)
            ~text:"Share…"
        ]
      | None -> [])
     @ [ action ~verb:"Manage" ~command:menu ~text:"Manage" ])
;;

let session_login (m : App.Model.t) (state : State.t) =
  match Logins.of_session m.auth state with
  | Some l -> Some l
  | None ->
    List.find (Logins.all m.auth) ~f:(fun l ->
      String.equal l.provider.provider state.model.provider)
;;

let card_lines m state ~(line : ?cls:string -> string -> string -> Node.t) =
  match session_login m state with
  | None -> []
  | Some l ->
    let windows =
      match limits m l with
      | Some (Limits { windows; _ }, now) ->
        List.map windows ~f:(fun (w : Subscription_usage.Window.t) ->
          let resets =
            match w.resets_at with
            | Some at when Time_ns.( > ) at now ->
              " · " ^ Text.until (Time_ns.diff at now)
            | _ -> ""
          in
          line ~cls:"login-limit" w.label (Text.percent w.used_percent ^ resets))
      | _ -> []
    in
    let today =
      match l.account.usage with
      | Some u when not (Login_usage.Totals.is_empty u.today) ->
        [ line
            ~cls:"login-today"
            "Login today"
            (Text.compact ~cost:(Text.billed l.account) u.today)
        ]
      | _ -> []
    in
    line ~cls:"login-line" "Login" (Logins.label l.account) :: (windows @ today)
;;
