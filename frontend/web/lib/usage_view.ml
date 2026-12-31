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

let connections ~inject (lab : Lab.t) =
  List.filter_map lab.hosts ~f:(fun s ->
    match s.auth, s.problem with
    | (Logged_in | Not_needed | Unknown), None -> None
    | _ ->
      let adapter =
        Option.value
          (String.chop_prefix s.adapter ~prefix:"backend:")
          ~default:s.adapter
      in
      let choice =
        List.find lab.choices ~f:(fun l ->
          String.equal l.adapter adapter && not (List.is_empty l.choices))
      in
      let message =
        Option.value
          (Option.first_some s.problem s.hint)
          ~default:
            (sprintf "Sign in to %s on %s, then refresh." s.label s.host_name)
      in
      Some
        (row
           ~cls:"lab-problem"
           ~name:(s.label ^ " on " ^ s.host_name)
           ~about:message
           (match choice with
            | Some _ ->
              [ button
                  ~cls:"small"
                  ~on_click:(inject (Action.Run ("/adapters login " ^ adapter)))
                  [ Node.text "Choose login" ]
              ]
            | None ->
              [ button
                  ~cls:"small"
                  ~on_click:(inject Action.Adapters_refresh)
                  [ Node.text "Check again" ]
              ])))
;;

let login_controls ~connect_codex ~inject (p : Auth_status.t) =
  let action ?(cls = "small") label command =
    button ~cls ~on_click:(inject command) [ Node.text label ]
  in
  match p.custom with
  | Some c ->
    row
      ~cls:"lab-custom"
      ~name:c.api_label
      ~about:c.base_url
      [ action "Edit" (Action.Start_login p.provider)
      ; action "Remove" (Action.Logout p.provider)
      ]
  | None ->
    let label =
      match p.provider with
      | "openai-codex" -> "ChatGPT"
      | "openai" -> "API key"
      | _ -> Lab.connection p
    in
    let about =
      match p.configured with
      | None when connect_codex && String.equal p.provider "openai-codex" ->
        "Subscription · also used by Codex on your tool hosts"
      | None when String.equal p.provider "openai" -> "Billed separately"
      | None ->
        String.concat ~sep:" or " (List.map p.methods ~f:(fun m -> m.label))
      | Some c when List.is_empty p.accounts -> c.source
      | Some _ -> ""
    in
    let controls =
      if List.is_empty p.accounts
      then
        [ (match p.configured with
           | Some _ -> action "Log out" (Action.Logout p.provider)
           | None ->
             action
               ~cls:
                 (if String.equal p.provider "openai-codex"
                  then "small primary"
                  else "small")
               (if String.equal p.provider "openai"
                then "Add key"
                else "Sign in")
               (Action.Start_login p.provider))
        ]
      else
        [ action "Add login" (Action.Run (sprintf "/login %s as" p.provider)) ]
    in
    row ~cls:"provider-login-add" ~name:label ~about controls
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
    ~name:"Usage"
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
  let labs = Lab.groups ~limits m.adapters m.auth in
  let rank (l : Lab.t) =
    match l.name with
    | "OpenAI" -> 0
    | "Anthropic" -> 1
    | "Google" -> 2
    | "DeepSeek" -> 3
    | _ -> 4
  in
  let labs =
    List.stable_sort labs ~compare:(fun a b -> Int.compare (rank a) (rank b))
  in
  let section (lab : Lab.t) =
    let providers =
      List.stable_sort lab.providers ~compare:(fun a b ->
        Bool.compare
          (String.equal b.provider "openai-codex")
          (String.equal a.provider "openai-codex"))
    in
    let connect_codex =
      List.exists lab.choices ~f:(fun l ->
        String.equal l.adapter "codex"
        && Option.is_none l.login
        && List.is_empty l.choices)
    in
    let login_rows =
      List.concat_map providers ~f:(fun p ->
        let accounts =
          if Option.is_some p.custom then [] else Logins.all [ p ]
        in
        List.map accounts ~f:(Login_usage_view.row m ~inject ~lab:lab.name)
        @ [ login_controls ~connect_codex ~inject p ])
    in
    let extra =
      match m.usage.usage with
      | Some (Ok u) ->
        List.concat_map lab.limits ~f:(fun p ->
          let known =
            List.exists providers ~f:(fun a ->
              String.equal a.provider p.provider)
          in
          match p.status with
          | (Not_signed_in | Api_key)
            when known || not (List.is_empty lab.hosts) -> []
          | _
            when known
                 && (not (List.is_empty p.accounts))
                 && List.exists providers ~f:(fun a ->
                   String.equal a.provider p.provider
                   && not (List.is_empty a.accounts)) -> []
          | _ -> provider m ~inject ~now:(Usage_meter.now m u) ~lab:lab.name p)
      | _ -> []
    in
    let rows = login_rows @ extra @ connections ~inject lab in
    let connected = Lab.connected lab in
    let note = if connected then "Signed in" else "Not signed in" in
    if List.is_empty rows then None else Some (group ~title:lab.name ~note rows)
  in
  [ group [ refresh_row m ~inject ] ]
  @ List.filter_map labs ~f:section
  @ [ group
        [ row
            ~cls:"lab-add"
            ~name:"Custom lab"
            ~about:"Connect a compatible endpoint."
            [ button
                ~cls:"small"
                ~on_click:(inject (Action.Start_login "custom"))
                [ Node.text "Add custom lab" ]
            ]
        ]
    ]
;;
