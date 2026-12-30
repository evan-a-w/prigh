open! Core
open! Import
open Html
open Settings_row
module Action = App.Action
module U = Subscription_usage
module Logins = Prigh_ui.Provider_logins
module Text = Prigh_ui.Login_usage_text

let window m ~now (w : U.Window.t) =
  row
    ~cls:"usage-window gap-2"
    ~wide:true
    ~name:w.label
    ~about:(Usage_meter.resets m ~now w)
    [ Usage_meter.meter w ]
;;

let provider m ~inject ~now ~lab (p : U.Provider_usage.t) =
  let host = Option.first_some p.host_name p.host_id in
  let cli =
    Option.is_some host
    || List.mem [ "codex"; "claude" ] p.provider ~equal:String.equal
  in
  let scope =
    Option.value_map host ~default:p.name ~f:(sprintf "%s on %s" p.name)
  in
  match p.status with
  | Not_signed_in | Api_key ->
    let command = if cli then "/adapters" else "/login " ^ p.provider in
    [ row
        ~cls:"usage-signin"
        ~name:scope
        ~about:
          (if cli
           then "Check the login on this tool host."
           else if U.Status.equal p.status Api_key
           then
             "API keys are billed separately. Sign in with a subscription to \
              see limits."
           else sprintf "Sign in to see your %s subscription limits." p.name)
        [ button
            ~cls:"small"
            ~title:command
            ~on_click:(inject (Action.Run command))
            [ Node.text (if cli then "Check login" else "Sign in") ]
        ]
    ]
  | Failed e ->
    [ row
        ~cls:"usage-failed"
        ~note:("warm", e)
        ~name:scope
        ~about:"Could not read the limits"
        []
    ]
  | Limits { windows; _ } ->
    let title = Lab.subscription lab p.status in
    row
      ~cls:"usage-subscription"
      ~name:title
      ~about:
        (scope ^ if List.is_empty windows then " reported no limits." else "")
      []
    :: List.map windows ~f:(window m ~now)
;;

let connections (m : App.Model.t) ~inject (lab : Lab.t) =
  let hosts =
    List.map lab.hosts ~f:(fun s ->
      let _, state = Adapters_view.state ~now:m.now s in
      row
        ~cls:"lab-host"
        ~name:(s.label ^ " on " ^ s.host_name)
        ~about:
          (Option.value (Option.first_some s.problem s.hint) ~default:state)
        (match s.auth with
         | Logged_out | Unknown ->
           [ button
               ~cls:"small"
               ~title:"/adapters"
               ~on_click:(inject (Action.Run "/adapters"))
               [ Node.text "Check login" ]
           ]
         | _ -> []))
  in
  let choices =
    List.filter_map lab.choices ~f:(fun l ->
      if List.is_empty l.choices && Option.is_none l.login
      then None
      else
        Some
          (row
             ~cls:"lab-choice"
             ~name:(Session_engine.adapter_label l.adapter ^ " login")
             ~about:"Use a saved login or the tool host’s own."
             ?note:
               (Option.map (Adapter_login.warning l) ~f:(fun w -> "warm", w))
             [ Adapters_view.login_choice ~inject l ]))
  in
  hosts @ choices
;;

let refresh_row (m : App.Model.t) ~inject =
  let page = m.usage in
  let about =
    match page.usage, page.loading with
    | None, _ -> "Reading your usage from the providers…"
    | Some (Ok u), _ ->
      let now = Usage_meter.now m u in
      sprintf
        "Read %s (%s ago). Updated when you open this page or press Refresh."
        (Message_time.short (App.Model.message_time m) u.fetched_at)
        (Text.until (Time_ns.diff now u.fetched_at))
      |> String.substr_replace_all
           ~pattern:"(under a minute ago)"
           ~with_:"(just now)"
    | Some (Error _), _ -> "Could not read your usage."
  in
  let note =
    match page.usage with
    | Some (Error e) -> Some ("warm", String.capitalize e ^ ": try Refresh.")
    | Some (Ok _) | None -> None
  in
  row
    ~cls:"usage-refresh"
    ?note
    ~name:"Subscription limits"
    ~about
    [ (if page.loading
       then
         button
           ~cls:"small"
           ~disabled:true
           ~attrs:[ Attr.create "aria-busy" "true" ]
           ~on_click:Effect.Ignore
           [ Html.lamp (); Node.text "Reading…" ]
       else
         button
           ~cls:"small"
           ~title:"Ask the providers again (/usage)"
           ~on_click:(inject Action.Usage_refresh)
           [ Node.text "Refresh" ])
    ]
;;

let groups (m : App.Model.t) ~inject =
  let limits =
    match m.usage.usage with
    | Some (Ok u) -> u.providers
    | _ -> []
  in
  group [ refresh_row m ~inject ]
  :: List.filter_map (Lab.groups ~limits m.adapters m.auth) ~f:(fun lab ->
    let logins =
      Logins.all
        (List.filter lab.providers ~f:(fun p -> Option.is_none p.custom))
      |> List.filter ~f:(Login_usage_view.shown m)
    in
    let extra =
      match m.usage.usage with
      | Some (Ok u) ->
        List.concat_map lab.limits ~f:(fun p ->
          if
            (not (List.is_empty p.accounts))
            && List.exists logins ~f:(fun l ->
              String.equal l.provider.provider p.provider)
          then []
          else provider m ~inject ~now:(Usage_meter.now m u) ~lab:lab.name p)
      | _ -> []
    in
    let rows =
      List.map logins ~f:(Login_usage_view.row m ~inject ~lab:lab.name)
      @ extra
      @ connections m ~inject lab
    in
    match rows with
    | [] -> None
    | _ ->
      let redundant =
        match logins, extra, lab.limits with
        | [ login ], [], _ -> Login_usage_view.named_by_lab ~lab:lab.name login
        | [], _, [ { status = Limits _; _ } ] -> true
        | _ -> false
      in
      Some (group ?title:(Option.some_if (not redundant) lab.name) rows))
;;
