open! Core
module H = Harness

(* Settings → Labs: the subscriptions' limits, read as the page opens and on
   Refresh. *)

let section h = H.text h ~selector:".settings-panel-labs"

let usage_json =
  (* [H.now] is 1791194400000. *)
  {|{"fetched_at_ms":1791194400000,"providers":[
      {"provider":"anthropic","name":"Claude","status":"limits","plan":null,
       "windows":[
         {"id":"five_hour","label":"5-hour session","used_percent":33,
          "resets_at_ms":1791202440000},
         {"id":"seven_day","label":"Weekly · all models","used_percent":91.5,
          "resets_at_ms":1791468000000},
         {"id":"seven_day_opus","label":"Weekly · Opus","used_percent":1.5,
          "resets_at_ms":null}]},
      {"provider":"openai-codex","name":"ChatGPT","status":"limits",
       "plan":"pro",
       "windows":[
         {"id":"primary","label":"5-hour session","used_percent":72,
          "resets_at_ms":1791196920000},
         {"id":"secondary","label":"Weekly","used_percent":0,
          "resets_at_ms":1791712800000}]}]}|}
;;

let failed_json =
  {|{"fetched_at_ms":1791194400000,"providers":[
      {"provider":"anthropic","name":"Claude","status":"error",
       "error":"Claude refused the login (HTTP 401): sign in again with /login anthropic"},
      {"provider":"openai-codex","name":"ChatGPT","status":"limits",
       "plan":"plus","windows":[]}]}|}
;;

let opened () =
  let h = H.create () in
  H.act h (Clock H.now);
  H.act h (Settings_section Labs);
  h
;;

let%expect_test "Opening Usage asks once; loading, then each provider's windows"
  =
  let h = opened () in
  section h;
  H.reply h "usage_limits" usage_json;
  section h;
  H.elements h ~selector:".usage-track";
  [%expect
    {|
    (Focus dialog)
    (Rpc (method_ auth_status) (params ()) (tag (Auth_status Refresh)))
    (Rpc (method_ usage_limits) (params ()) (tag Usage_loaded))
    Labs
    Manage logins, sharing and usage by lab.
    Usage
    Reading your usage from the providers…
    (Reading…)
    OpenAI Not signed in
    API key
    Billed separately
    (Add key)
    Anthropic Signed in
    Claude
    auth.json
    (Log out)
    DeepSeek Not signed in
    DeepSeek
    API key
    (Sign in)
    Custom lab
    Connect a compatible endpoint.
    (Add custom lab)
    Labs
    Manage logins, sharing and usage by lab.
    Usage
    Read 10:00 (just now). Updated when you open this page or press Refresh.
    (Refresh)
    OpenAI Signed in
    API key
    Billed separately
    (Add key)
    OpenAI · Pro
    ChatGPT
    5-hour session
    Resets in 42m · 10:42
    72% used
    Weekly
    Resets in 6d · 11 Oct 10:00
    0% used
    Anthropic Signed in
    Claude
    auth.json
    (Log out)
    Anthropic
    Claude
    5-hour session
    Resets in 2h 14m · 12:14
    33% used
    Weekly · all models
    Resets in 3d 4h · 8 Oct 14:00
    92% used
    Weekly · Opus
    Reset time not reported
    1.5% used
    DeepSeek Not signed in
    DeepSeek
    API key
    (Sign in)
    Custom lab
    Connect a compatible endpoint.
    (Add custom lab)
    <div class="[&>[data-slot=progress-indicator]]:bg-primary [&>[data-slot=progress-indicator]]:motion-reduce:transition-none bg-muted flex flex-1 h-1.5 items-center overflow-x-hidden relative rounded-full usage-track w-full">
    <div class="[&>[data-slot=progress-indicator]]:bg-muted-foreground [&>[data-slot=progress-indicator]]:motion-reduce:transition-none bg-muted flex flex-1 h-1.5 items-center overflow-x-hidden relative rounded-full usage-track w-full">
    <div class="[&>[data-slot=progress-indicator]]:bg-muted-foreground [&>[data-slot=progress-indicator]]:motion-reduce:transition-none bg-muted flex flex-1 h-1.5 items-center overflow-x-hidden relative rounded-full usage-track w-full">
    <div class="[&>[data-slot=progress-indicator]]:bg-destructive [&>[data-slot=progress-indicator]]:motion-reduce:transition-none bg-muted flex flex-1 h-1.5 items-center overflow-x-hidden relative rounded-full usage-track w-full">
    <div class="[&>[data-slot=progress-indicator]]:bg-muted-foreground [&>[data-slot=progress-indicator]]:motion-reduce:transition-none bg-muted flex flex-1 h-1.5 items-center overflow-x-hidden relative rounded-full usage-track w-full">
    |}]
;;

let%expect_test "Refresh asks again and keeps the last answer meanwhile" =
  let h = opened () in
  H.quiet h (fun () -> H.reply h "usage_limits" usage_json);
  H.act h (Clock (Time_ns.add H.now (Time_ns.Span.of_min 5.)));
  H.text h ~selector:".usage-refresh";
  H.click h ~selector:".usage-refresh button";
  H.text h ~selector:".usage-refresh";
  H.text h ~selector:".usage-window";
  [%expect
    {|
    (Focus dialog)
    (Rpc (method_ auth_status) (params ()) (tag (Auth_status Refresh)))
    (Rpc (method_ usage_limits) (params ()) (tag Usage_loaded))
    Usage
    Read 10:00 (5m ago). Updated when you open this page or press Refresh.
    (Refresh)
    Usage_refresh
    (Rpc (method_ auth_status) (params ()) (tag (Auth_status Refresh)))
    (Rpc (method_ usage_limits) (params ()) (tag Usage_loaded))
    Usage
    Read 10:00 (5m ago). Updated when you open this page or press Refresh.
    (Reading…)
    5-hour session
    Resets in 37m · 10:42
    72% used
    Weekly
    Resets in 5d 23h · 11 Oct 10:00
    0% used
    5-hour session
    Resets in 2h 9m · 12:14
    33% used
    Weekly · all models
    Resets in 3d 3h · 8 Oct 14:00
    92% used
    Weekly · Opus
    Reset time not reported
    1.5% used
    |}]
;;

let%expect_test "A provider's error, a plan without windows, a failed call" =
  let h = opened () in
  H.quiet h (fun () -> H.reply h "usage_limits" failed_json);
  section h;
  let h = opened () in
  H.quiet h (fun () -> H.fail h "usage_limits" "unknown method usage_limits");
  section h;
  [%expect
    {|
    (Focus dialog)
    (Rpc (method_ auth_status) (params ()) (tag (Auth_status Refresh)))
    (Rpc (method_ usage_limits) (params ()) (tag Usage_loaded))
    Labs
    Manage logins, sharing and usage by lab.
    Usage
    Read 10:00 (just now). Updated when you open this page or press Refresh.
    (Refresh)
    OpenAI Signed in
    API key
    Billed separately
    (Add key)
    OpenAI · Plus
    ChatGPT reported no limits.
    Anthropic Signed in
    Claude
    auth.json
    (Log out)
    Claude
    Could not read the limits Claude refused the login (HTTP 401): sign in again with /login anthropic
    DeepSeek Not signed in
    DeepSeek
    API key
    (Sign in)
    Custom lab
    Connect a compatible endpoint.
    (Add custom lab)
    (Focus dialog)
    (Rpc (method_ auth_status) (params ()) (tag (Auth_status Refresh)))
    (Rpc (method_ usage_limits) (params ()) (tag Usage_loaded))
    Labs
    Manage logins, sharing and usage by lab.
    Usage
    Could not read your usage. Unknown method usage_limits: try Refresh.
    (Refresh)
    OpenAI Not signed in
    API key
    Billed separately
    (Add key)
    Anthropic Signed in
    Claude
    auth.json
    (Log out)
    DeepSeek Not signed in
    DeepSeek
    API key
    (Sign in)
    Custom lab
    Connect a compatible endpoint.
    (Add custom lab)
    |}]
;;

let%expect_test "/usage opens the section; switching users forgets it" =
  let h = H.create () in
  H.quiet h (fun () ->
    H.act
      h
      (Hello
         { client_id = "c1"
         ; namespace = Some "alice"
         ; user = Some "alice"
         ; superuser = true
         ; features = []
         ; deployed = Prigh_protocol.Deployed_engines.harness_only
         }));
  H.act h (Run "/usage");
  H.reply h "usage_limits" usage_json;
  H.text h ~selector:".settings-panel-head h3";
  H.act h (Run "/usage now");
  H.text h ~selector:".toast";
  let known () =
    print_s [%sexp (Option.is_some (H.model h).usage.usage : bool)]
  in
  known ();
  H.quiet h (fun () ->
    H.act h (Run "/setusr bob");
    H.reply h "set_user" {|{"client_id":"c1","namespace":"bob","user":"alice"}|});
  known ();
  [%expect
    {|
    (Focus dialog)
    (Rpc (method_ auth_status) (params ()) (tag (Auth_status Refresh)))
    (Rpc (method_ usage_limits) (params ()) (tag Usage_loaded))
    (Rpc (method_ nix_store_status) (params ())
     (tag (Nix_status (open_settings false))))
    Labs
    /usage takes no argument: it opens Settings, Labs, with Refresh. (Dismiss)
    true
    false
    |}]
;;

let%expect_test "independent CLI scopes keep their own windows and tiers" =
  let h = opened () in
  H.reply
    h
    "usage_limits"
    {|{"fetched_at_ms":1791194400000,"providers":[
      {"provider":"codex","name":"Codex","host_id":"a","host_name":"laptop","status":"limits","plan":"pro 20x","windows":[{"id":"weekly","label":"Weekly","used_percent":42}]},
      {"provider":"codex","name":"Codex","host_id":"b","host_name":"office","status":"limits","plan":"unknown","windows":[{"id":"weekly","label":"Weekly","used_percent":42}]},
      {"provider":"openai-codex","name":"ChatGPT","status":"limits","plan":"Plus/Pro","windows":[]},
      {"provider":"claude","name":"Claude Code","host_id":"a","host_name":"laptop","status":"limits","plan":"max 5x","windows":[]}]}|};
  H.text h ~selector:".settings-group-head";
  H.text h ~selector:".usage-subscription";
  H.text h ~selector:".usage-window";
  [%expect
    {|
    (Focus dialog)
    (Rpc (method_ auth_status) (params ()) (tag (Auth_status Refresh)))
    (Rpc (method_ usage_limits) (params ()) (tag Usage_loaded))
    OpenAI Signed in
    Anthropic Signed in
    DeepSeek Not signed in
    OpenAI · Pro 20x
    Codex on laptop
    OpenAI
    Codex on office
    OpenAI
    ChatGPT reported no limits.
    Anthropic · Max 5x
    Claude Code on laptop reported no limits.
    Weekly
    Reset time not reported
    42% used
    Weekly
    Reset time not reported
    42% used
    |}]
;;

let%expect_test "hosts and a linked account share one lab and one set of meters"
  =
  let h = H.create () in
  H.quiet h (fun () ->
    H.act
      h
      (Hello
         { client_id = "c1"
         ; namespace = None
         ; user = None
         ; superuser = false
         ; features = [ "engines" ]
         ; deployed = Prigh_protocol.Deployed_engines.harness_only
         }));
  H.act h (Settings_section Labs);
  H.reply
    h
    "list_adapters"
    {|{"adapters":[
      {"adapter":"codex","label":"Codex","host":"a","host_name":"laptop","installed":true,"auth":"logged_in","checked_at":1791194400},
      {"adapter":"codex","label":"Codex","host":"b","host_name":"office","installed":true,"auth":"logged_out","problem":"Run `codex login` on office","checked_at":1791194400}],
      "adapter_logins":[{"adapter":"codex","provider":"openai-codex","login":"work","label":"Work","choices":[{"ref":"work","label":"Work"}]}]}|};
  H.reply
    h
    "auth_status"
    {|[{"provider":"openai-codex","name":"ChatGPT","methods":[{"method":"oauth","label":"Plus/Pro"}],"configured":{"method":"oauth","source":"oauth"},"accounts":[{"ref":"openai-codex/work","id":"work","label":"Work","method":"oauth","source":"oauth","default":true,"fallback":false}]}]|};
  H.reply
    h
    "usage_limits"
    {|{"fetched_at_ms":1791194400000,"providers":[{"provider":"openai-codex","name":"ChatGPT","status":"limits","plan":"pro","accounts":[{"ref":"openai-codex/work","id":"work","label":"Work","status":"limits","plan":"pro","windows":[{"id":"weekly","label":"Weekly","used_percent":70}]}]}]}|};
  H.text h ~selector:".settings-group-head";
  H.text h ~selector:".provider-login";
  H.text h ~selector:".lab-problem";
  H.click h ~selector:".lab-problem button";
  [%expect
    {|
    (Focus dialog)
    (Rpc (method_ auth_status) (params ()) (tag (Auth_status Refresh)))
    (Rpc (method_ usage_limits) (params ()) (tag Usage_loaded))
    (Rpc (method_ list_adapters) (params ()) (tag Adapters_loaded))
    OpenAI Signed in
    Work · OpenAI · Pro
    Subscription, default.
    (Manage)
    Weekly Reset time not reported
    70% used
    Codex on office
    Run `codex login` on office
    (Choose login)
    (Run "/adapters login codex")
    (Focus picker-input)
    |}]
;;

let%expect_test "until" =
  List.iter
    [ 0.; 0.5; 1.; 59.; 60.; 134.; 1440.; 1440. +. 240.; 2880. ]
    ~f:(fun min ->
      print_endline (Prigh_ui.Login_usage_text.until (Time_ns.Span.of_min min)));
  [%expect
    {|
    under a minute
    1m
    1m
    59m
    1h
    2h 14m
    1d
    1d 4h
    2d
    |}]
;;

let%expect_test
    "a Codex or Claude Code session's CLI reports its own login's limits"
  =
  let h = opened () in
  H.quiet h (fun () ->
    H.reply
      h
      "usage_limits"
      {|{"fetched_at_ms":1791194400000,"providers":[
          {"provider":"codex","name":"Codex","status":"limits","plan":"pro",
           "windows":[
             {"id":"primary","label":"5-hour session","used_percent":42,
              "resets_at_ms":1791196920000}]},
          {"provider":"claude","name":"Claude Code","status":"error",
           "error":"Claude Code on backend did not say: check that it is installed and logged in there (/adapters)"}]}|});
  section h;
  [%expect
    {|
    (Focus dialog)
    (Rpc (method_ auth_status) (params ()) (tag (Auth_status Refresh)))
    (Rpc (method_ usage_limits) (params ()) (tag Usage_loaded))
    Labs
    Manage logins, sharing and usage by lab.
    Usage
    Read 10:00 (just now). Updated when you open this page or press Refresh.
    (Refresh)
    OpenAI Signed in
    API key
    Billed separately
    (Add key)
    OpenAI · Pro
    Codex
    5-hour session
    Resets in 42m · 10:42
    42% used
    Anthropic Signed in
    Claude
    auth.json
    (Log out)
    Claude Code
    Could not read the limits Claude Code on backend did not say: check that it is installed and logged in there (/adapters)
    DeepSeek Not signed in
    DeepSeek
    API key
    (Sign in)
    Custom lab
    Connect a compatible endpoint.
    (Add custom lab)
    |}]
;;

(* A card per login with usage to show, by provider, as Settings → Models
   lists them: a subscription's limits, an API key's requests and who used
   it, a login shared with the user; a provider with none says how to sign
   in. *)
let logins_json =
  let totals r =
    sprintf
      {|{"requests":%d,"input":%d,"output":%d,"cache_read":0,"cost_usd":%d}|}
      r
      (r * 4000)
      (r * 300)
      r
  in
  let usage a b =
    sprintf
      {|"usage":{"today":%s,"last_7_days":%s,"last_30_days":%s}|}
      (totals a)
      (totals b)
      (totals b)
  in
  sprintf
    {|[{"provider":"anthropic","name":"Claude","methods":[{"method":"oauth","label":"Claude Pro/Max"}],"configured":{"method":"oauth","source":"oauth"},"accounts":[
         {"ref":"anthropic/main","id":"main","label":"Personal","method":"oauth","source":"oauth","default":true,"fallback":true,"shareable":true},
         {"ref":"anthropic/work","id":"work","label":"Work","method":"oauth","source":"oauth","default":false,"fallback":false,"shareable":true}]},
       {"provider":"openai-codex","name":"ChatGPT","methods":[{"method":"oauth","label":"ChatGPT Plus/Pro"}],"configured":null},
       {"provider":"deepseek","name":"DeepSeek","methods":[{"method":"api_key","label":"API key"}],"configured":{"method":"api_key","source":"auth.json"},"accounts":[
         {"ref":"deepseek/default","id":"default","label":"DeepSeek API key","method":"api_key","source":"auth.json","default":true,"fallback":true,"shareable":true,"shared_with":[{"user":"bob","since_ms":1700000000000}],%s},
         {"ref":"~carol/deepseek/team","id":"~carol/team","label":"Team","method":"api_key","source":"shared by carol","default":false,"fallback":false,"shared_by":"carol",%s},
         {"ref":"~dave/deepseek/old","id":"~dave/old","label":"Old","method":"api_key","source":"shared by dave","default":false,"fallback":false,"shared_by":"dave","hidden":true,%s}]}]|}
    (usage 2 5)
    (usage 0 1)
    (usage 1 1)
;;

let limits_json =
  {|{"fetched_at_ms":1791194400000,"providers":[
      {"provider":"anthropic","name":"Claude","status":"limits","plan":"max","windows":[],"accounts":[
        {"ref":"anthropic/main","id":"main","label":"Personal","default":true,"status":"limits","plan":"max","windows":[{"id":"five_hour","label":"5-hour session","used_percent":42,"resets_at_ms":1791199800000}]},
        {"ref":"anthropic/work","id":"work","label":"Work","default":false,"status":"limits","plan":"pro","windows":[]}]},
      {"provider":"openai-codex","name":"ChatGPT","status":"not_signed_in","accounts":[]}]}|}
;;

let%expect_test "a card per login, by provider; shared ones from their owner" =
  let h = H.create () in
  H.quiet h (fun () ->
    H.act h (Clock H.now);
    H.act h (Reply (Auth_status Refresh, Ok (Jsonaf.of_string logins_json))));
  H.act h (Settings_section Labs);
  H.reply h "auth_status" logins_json;
  H.reply h "usage_limits" limits_json;
  H.reply
    h
    "account_usage"
    {|[{"user":"alice","you":true,"today":{"requests":1,"input":4000,"output":300,"cache_read":0,"cost_usd":1},"last_7_days":{"requests":3,"input":12000,"output":900,"cache_read":0,"cost_usd":3},"last_30_days":{"requests":3,"input":12000,"output":900,"cache_read":0,"cost_usd":3}},
       {"user":"bob","today":{"requests":1,"input":4000,"output":300,"cache_read":0,"cost_usd":1},"last_7_days":{"requests":2,"input":8000,"output":600,"cache_read":0,"cost_usd":2},"last_30_days":{"requests":2,"input":8000,"output":600,"cache_read":0,"cost_usd":2}}]|};
  H.text h ~selector:".settings-panel-labs .settings-group:not(:first-child)";
  [%expect
    {|
    (Focus dialog)
    (Rpc (method_ auth_status) (params ()) (tag (Auth_status Refresh)))
    (Rpc (method_ usage_limits) (params ()) (tag Usage_loaded))
    (Rpc (method_ account_usage) (params ((ref deepseek/default)))
     (tag (Login_users deepseek/default)))
    (Rpc (method_ account_share_targets) (params ()) (tag Share_targets))
    Usage
    Read 10:00 (just now). Updated when you open this page or press Refresh.
    (Refresh)
    OpenAI Not signed in
    ChatGPT
    ChatGPT Plus/Pro
    (Sign in)
    Anthropic Signed in
    Personal · Anthropic · Max
    Subscription, default, takes over at usage limits.
    (Share…) (Manage)
    5-hour session Resets in 1h 30m · 11:30
    42% used
    Work · Anthropic · Pro
    Subscription.
    (Share…) (Manage)
    Claude
    (Add login)
    DeepSeek Signed in
    API key
    API key, default, takes over at usage limits, shared with bob.
    (Share…) (Manage)
    Today 2 req 8.6k tok $2.00
    7 days 5 req 22k tok $5.00
    30 days 5 req 22k tok $5.00
    You today 1 req 4.3k tok $1.00 · 30 days 3 req 13k tok $3.00
    bob today 1 req 4.3k tok $1.00 · 30 days 2 req 8.6k tok $2.00
    Team (from carol)
    API key, shared by carol.
    (Hide) (Manage)
    Today 0 req 0 tok $0.00
    7 days 1 req 4.3k tok $1.00
    30 days 1 req 4.3k tok $1.00
    DeepSeek
    (Add login)
    Custom lab
    Connect a compatible endpoint.
    (Add custom lab)
    |}]
;;

let%expect_test
    "Labs connects the first ChatGPT subscription, preserving an existing \
     Codex selection"
  =
  let sign_in choices =
    let h = H.create () in
    H.quiet h (fun () ->
      H.act
        h
        (Hello
           { client_id = "c1"
           ; namespace = None
           ; user = None
           ; superuser = false
           ; features = [ "engines" ]
           ; deployed = Prigh_protocol.Deployed_engines.harness_only
           });
      H.act h (Settings_section Labs);
      H.reply
        h
        "list_adapters"
        (sprintf
           {|{"adapters":[],"adapter_logins":[{"adapter":"codex","provider":"openai-codex","choices":%s}]}|}
           choices);
      H.reply
        h
        "auth_status"
        {|[{"provider":"openai-codex","name":"ChatGPT","methods":[{"method":"oauth","label":"ChatGPT"}]}]|};
      H.click h ~selector:".provider-login-add .primary");
    H.event
      h
      {|{"event":"auth","kind":"done","provider":"openai-codex","method":"oauth","account":"main"}|};
    H.text h ~selector:".settings-panel-head h3"
  in
  sign_in "[]";
  sign_in {|[{"ref":"work","label":"Work"}]|};
  [%expect {|
    (Start_login openai-codex)
    (Expire_toast (id 0) (after_ms 2820))
    (Rpc (method_ set_adapter_login) (params ((adapter codex) (login main)))
     (tag (Adapter_login_saved codex)))
    (Rpc (method_ auth_status) (params ()) (tag (Auth_status Refresh)))
    (Rpc (method_ usage_limits) (params ()) (tag Usage_loaded))
    (Rpc (method_ list_adapters) (params ()) (tag Adapters_loaded))
    (Rpc (method_ list_models) (params ()) (tag Models))
    Labs
    (Start_login openai-codex)
    (Expire_toast (id 0) (after_ms 2820))
    (Rpc (method_ auth_status) (params ()) (tag (Auth_status Refresh)))
    (Rpc (method_ usage_limits) (params ()) (tag Usage_loaded))
    (Rpc (method_ list_adapters) (params ()) (tag Adapters_loaded))
    (Rpc (method_ list_models) (params ()) (tag Models))
    Labs
    |}]
;;
