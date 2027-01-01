# prigh

A coding agent. The backend is OCaml (OxCaml, Eio) and talks to Anthropic,
the OpenAI API, ChatGPT (a Plus/Pro subscription), DeepSeek and any OpenAI- or
Anthropic-compatible endpoint. You drive it from a terminal UI, from
prigh-web in a browser (installable as an app, phone included), from a
desktop app, or from an editor over ACP. There are no plugins: tools,
subagents and background jobs are built in.

What you get:

- **One backend, many frontends.** Sessions live in the backend and keep
  running when frontends disconnect; several frontends can share one.
- **Tools run where you are.** A session's tools run on a *tool host*: the
  backend's machine, a connected laptop or a `prigh tool-host` anywhere.
- **Subagents and background jobs.** Each subagent is a session with its
  own model, reasoning level and optional git worktree. Use Activity or
  `/agents` to open it, change settings or return to its parent. Child
  sessions stay out of the sidebar. Working and partially blocked sessions
  resume on restart. Blocked and done sessions wait for a message.
- **Git workflow.** Worktrees, `/diff`, a review page with line comments,
  `/commit`, `/push`, and pull requests, issues and CI on GitHub and
  Forgejo/Gitea through your sign-in (no `gh` needed).
- **Approval modes.** `ask`, `auto-edit`, `smart` (a model judges risky
  calls) and `auto`, refined by Claude
  Code-style allow/ask/deny rules.
- **Long runs.** Automatic masking and compaction, budgets,
  reminders, fallback models, resume after usage limits.
- **Configuration, not plugins.** Skills, MCP servers, memory, snippets,
  `AGENTS.md`/`CLAUDE.md`.
- **Multi-user** servers and opt-in **computer use**.

## Quick start

```
./prigh                 # build the backend and frontends if needed, then start the TUI here
./prigh ~/proj          # ... in another directory (or -cwd ~/proj)
./prigh -faux           # scripted provider: no API calls, no login
./prigh -web            # prigh-web: serves http://127.0.0.1:7790/ and opens it
```

The first time, log in to a provider (`prigh login anthropic`, or `/login`
inside any frontend). See [Providers and sign-in](#providers-and-sign-in).

## Install

### With Nix

```
nix profile install github:evan-a-w/prigh       # `prigh` on the PATH
prigh ~/proj                                    # the TUI
prigh -web -cwd ~/proj                          # prigh-web
prigh login anthropic                           # backend subcommands work too

nix run github:evan-a-w/prigh -- ~/proj         # without installing
```

The default package is a wrapper: `prigh [DIR]` runs the TUI, `prigh -web`
prigh-web, and the backend's subcommands (`acp`, `run`, `serve`,
`tool-host`, `web`, `desktop`, `sessions`, `login`, `logout`, `auth`,
`models`, `trace`) the backend (a directory so named: `prigh ./NAME`). It
appends its own `git` to `PATH`. Other outputs: `.#backend`, `.#frontend`,
`.#prigh-desktop` (see [Desktop app](#desktop-app)), `.#prigh-computer`
and `homeManagerModules.default`.

**Binary cache.** A first build from scratch takes about an hour, so the
flake names the cache `https://attic.caduc.co/prigh`, filled from every
push to `main`. Answer `y` when Nix asks about the flake's settings (or
pass `--accept-flake-config`). On a multi-user install, be in
`trusted-users` or add it to `nix.conf` as `extra-substituters` with
`extra-trusted-public-keys = prigh:n6wPXDyh+4CS5uoNgXQ3QvKjOSLE7ED87qIiTSvih1A=`.

### From source

```
nix develop                     # the OxCaml 5.2 toolchain for backend/ and frontend/
./prigh                         # builds both with dune, then runs the TUI
nix build                       # result/bin/prigh
```

Without Nix, `./prigh` uses an OxCaml opam switch named `prigh-ox` with the
packages of `backend/prigh.opam` and `frontend/prigh_frontend.opam` (plus
the patches in `nix/`; see `nix/README.md`).

### Docker

The image `ghcr.io/evan-a-w/prigh` runs the backend with prigh-web, with a
Linux user per prigh user:

```
export PRIGH_TOKEN=$(openssl rand -hex 32)
docker compose up -d
```

See [DOCKER.md](DOCKER.md) for modes, users, isolation, installing tools,
reverse proxies and updates.

## Terminal UI

```
prigh-tui [DIR]                                 # (./prigh, or the Nix wrapper's `prigh`)
prigh -detached ~/proj                          # in a new detached tmux session prigh-<dir>
prigh ~/proj -- -faux-script FILE               # extra backend arguments after --
```

| Flag | Meaning |
|---|---|
| `-cwd DIR`, `-session PATH`, `-model ID`, `-thinking LEVEL`, `-faux` | where, which session, model and thinking; scripted provider |
| `-connect HOST:PORT\|URL`, `-token`, `-user`, `-header` | a remote backend ([below](#remote-backends-and-tool-hosts)) |
| `-local`, `-forget` | spawn a local backend this once / forget the saved connection |
| `-tools local\|remote`, `-name NAME` | where tools run; this machine's name in `/host` |
| `-backend PATH`, `-auth-file PATH` | the backend binary (`$PRIGH_BACKEND`); credential store |

The screen is the transcript, the editor and a status line (model,
thinking, context, cost, mode, user, tool host, queued messages, agents).
Alt+L shows an agents sidebar on wide terminals.

## In a browser

prigh-web (`frontend/web/`) is the browser frontend. It is a real DOM app
(Bonsai_web, js_of_ocaml) that the backend serves, and it uses the same RPC
over a WebSocket at `/ws`, so it has every backend feature:

```
./prigh -web                          # local: serves http://127.0.0.1:7790/ and opens it
./prigh -web -faux -cwd ~/proj        # any `prigh serve` options after -web
nix run . -- -web -cwd ~/proj         # the packaged site and backend

# remote: on the server
prigh serve -web 0.0.0.0:7790 -token sekrit
# then open http://server:7790/ and give the token as the password.
prigh-tui -connect server:7790 -token sekrit -cwd ~/proj   # terminals use the same port
```

`$PRIGH_WEB_LISTEN` changes the local address. `-web-root DIR`
(`$PRIGH_WEB_ROOT`) points at the built site; the Nix wrapper sets it.

Beyond the TUI it has:

- **New session** starts a session with your defaults, as does `/new`.
  Search and Select sit beside it on desktop and mobile. Archive stays above Settings.
- Pinned sessions stay at the top. Hover over a session or focus it to
  pin, archive or open its menu.
- **Quick look** in the desktop toolbar shows running agents first,
  then jobs, newest first in each group.
  Open an agent or inspect a job without losing your place. Press Esc or
  click outside to dismiss. History mixes agents and jobs by finish
  time, newest first within Failed and Finished.
- a sessions sidebar (on phones, swipe left a little to pin or unpin,
  further to see Archive and Delete, or right-click or long-press
  for menus) and the control centre
  (Ctrl+K), one fuzzy filter over sessions, settings and commands;
- panels: a terminal on the tool host (Ctrl+\`), a file browser with
  transfers (Ctrl+Shift+F), a code editor (Alt+E), the review page with
  line comments, commit, push and pull requests (Alt+R), and subagents
  and jobs. Alt+1…9 opens a child session with its own host, model,
  folder, branch, context and composer. Select a job
  in Quick look or a tool call to inspect its command,
  elapsed time, exit status and live tail of combined stdout and stderr;
- a message menu (right-click) to copy, delete or trim the context, with
  undo; temporary sessions (Ctrl+Shift+O); a settings page whose
  preferences are kept per user on the backend;
- reconnection in place (draft, panels and dialogs kept), resilient message
  delivery across short drops, and fast loading of long sessions. Prompts,
  steers, follow-ups and subagent steers (with attachments, images and
  pasted snippets) show a pending state until confirmed; after a disconnect
  prigh-web reconciles them by `client_message_id` so messages the backend
  already received confirm without duplicating, while unconfirmed or failed
  sends offer **Retry** (same id, deduplicated by the backend), **Edit**
  (restores to the composer) or **Dismiss**. Against older backends without
  `client_message_id`, unconfirmed sends stay labelled as uncertain before
  retrying. Pending delivery cards live in the open tab (cleared on page
  reload, tab close, user switch or sign-out, while already-received
  messages stay in the session log; persisted `client_message_id`s survive
  backend restarts, though in-memory queued steers/follow-ups not yet
  written to the session log do not).

**Automations.** In a saved session, open **Automations** from
Quick look or **⋯ → Activity** on a phone. Review a message to send
every N minutes or hours, for a number of hours, until a local date and
time, or until stopped. **Each run can cost money** and uses the session's
then-current model, tools, approvals and budget, even with the browser
closed. The backend saves schedules per user and session. The first send
is one interval after confirmation or resume. Busy and missed runs are
skipped, not queued for catch-up. Pause keeps the end time; deleting a
schedule or pausing it doesn't cancel an already submitted turn.

**Installing it as an app** ("Install app" in Chrome and Edge, "Add to
Home Screen" on a phone, "Add to Dock" in Safari): a service worker keeps
the app shell, so it opens with the backend down. Browsers allow this only
on `https://` or `http://localhost`: `./prigh -web` (with or without
`-connect`) qualifies; for a backend reached directly use HTTPS
(`tailscale serve --bg 7790`, a reverse proxy, see DOCKER.md) or
`ssh -L 7790:localhost:7790 server`. On plain `http://` elsewhere the page
works without installing, notifications or the Clipboard API.

### Artifacts

On the backend's own web page, sign in and open the package icon beside
**prigh**. Choose **New artifact** to upload files or a folder, or use
**Create artifact** on a transcript file attachment while its host is online.
Pick the entry file (usually `index.html`). Each upload is a complete snapshot
of up to 128 files and 16 MiB. Hidden paths and the `deps/` prefix are
reserved. Files are copied to the server and outlive their tool host.

Artifacts start private. **Share** grants named Prigh users or everyone
signed into the deployment read access to all versions, including future
ones. Clear recipients and the everyone checkbox to revoke access. Already
downloaded copies remain with their recipients. **Copy link** uses the
selected version, either `/<id>/latest` (also `/<id>`) or a permanent
snapshot such as `/<id>/v1`. Deleting an artifact removes all versions.

The agent can use `create_artifact`, `update_artifact`, `list_artifacts`
and `read_artifact`. Only the owner controls sharing in the web UI.
For dependencies, enter comma-separated `ID/v1` or `ID/latest` references.
Prigh pins the resolved versions at publication. A root-level page can load
`./deps/ID/chart.js`. Readers need access to each dependency separately.

#### Configure hosting

Artifacts are off by default. Use `-web` with `-accounts` or `-tokens`.
Choose two distinct HTTPS hostnames and configure both public origins
without paths or trailing slashes. For example:

```sh
export PRIGH_APP_ORIGIN=https://chat.example.org
export PRIGH_ARTIFACT_ORIGIN=https://files.example.org
export PRIGH_ARTIFACT_QUOTA_MIB=1024
```

Forward both hosts to the same Prigh web listener, **preserving Host**.
Use host-only authentication cookies. Keep the artifact origin free of
other apps, proxy credentials, cookies and service workers. Do not log
preview paths, which contain five-minute tickets. Allow 24 MiB requests
on the app proxy for encoded uploads. For local testing only, HTTP on
`localhost` and `127.0.0.1` with the listener port works.

Artifact links open the signed-in Prigh viewer. Only the artifact origin
serves the files. Interactive HTML runs in a sandboxed frame with scripts,
relative assets and no external network dependencies. Treat shared content
as untrusted. Use Download for formats your browser cannot preview. The
default quota is 1 GiB per owner across all snapshots. Plan for additional
backup space.

### prigh-web for a backend elsewhere

You can serve the page from your own machine for a backend on another one.
Nothing of a backend runs locally, the session's tools run on this machine,
and you are signed in without typing the token:

```
./prigh -web -connect server:7790 -token sekrit -cwd ~/proj
./prigh -web -remote                                 # later: the saved connection
./prigh -web -connect wss://prigh.example.com/ws     # a backend behind a TLS proxy
./prigh -web -remote -tools remote                   # tools on the backend instead
```

This runs `prigh web` (`prigh web -help`): it checks the backend, serves
the site on localhost relaying the RPC, terminal and file transfers, opens
a one-time `#signin=CODE` link (the token is never printed), runs a tool
host in-process and shares the TUI's saved connection. With a `HOST:PORT`,
the terminal and file transfers need the backend's `-web` port.

## Desktop app

prigh-desktop is prigh-web in a window of its own: a small
[Tauri](https://tauri.app) app (`desktop/`). It runs `prigh desktop` while
the window is open and stops it when the window closes. `prigh desktop`
connects to the saved backend, or shows a connect form, and is this
machine's tool host, so sessions run their tools here, as with a TUI.

```nix
# Home Manager (flake input `prigh`):
imports = [ prigh.homeManagerModules.default ];
programs.prigh.enable = true;          # prigh, codex, claude, agy (>= 1.5.0), opencode, bwrap on
                                       # PATH (allow unfree; agents.*: goose, extraPackages)
programs.prigh.desktop.enable = true;  # "prigh" in the application menu
# also desktop.ui, .window, .browser (table below), .extraArgs,
# .useSystemNixpkgs, .disableDmabuf (troubleshooting), .computerUse
```

You can also install it without Home Manager:
`nix profile install github:evan-a-w/prigh#prigh-desktop` (it brings its
own prigh). The `desktop` CI workflow builds installers (`.deb`,
`.AppImage`, `.dmg`, `.msi`, `.exe`). These contain only the app, which
runs the `prigh` on the login shell's PATH, so install prigh as well.

| Setting | Values |
|---|---|
| `-ui` / `desktop.ui` | `remote` (default): the backend's own prigh-web, where you sign in once. `local`: prigh-web served by this prigh and signed in for you |
| `PRIGH_DESKTOP_WINDOW` / `desktop.window` | `auto` (default): on Linux, an installed Chromium-family browser's app window if there is one, else the webview. `browser`: always that. `webview`: the system webview (WebKitGTK, WKWebView, WebView2) |
| `PRIGH_DESKTOP_BROWSER` | which browser (Chrome, Chromium, Brave, Edge or Vivaldi) |
| `PRIGH_DESKTOP_BACKEND` | the prigh to run |
| `PRIGH_DESKTOP_ARGS` | arguments for `prigh desktop`, e.g. `-cwd '/my proj' -name laptop` |
| `PRIGH_DESKTOP_WSL_DISTRO` | Windows: the WSL distribution |

- **Windows:** the app runs `prigh desktop` inside
  [WSL](https://learn.microsoft.com/windows/wsl/install) (`wsl --install`,
  then install prigh in the distribution, e.g. with Nix).
- **Tokens:** never in Home Manager options or `PRIGH_DESKTOP_ARGS` (the
  Nix store is world-readable); sign in from the app, which saves the
  connection. Sign-in proxies (authentik, Cloudflare Access) get "Sign in
  with your browser". Unencrypted addresses to another machine need
  confirming: prefer `wss://` or an SSH tunnel.
- **Troubleshooting:** slow window on NixOS: a browser window or
  `useSystemNixpkgs` (`PRIGH_DESKTOP_GPU_INFO=1` shows WebKit's GPU page);
  blank or flickering: `WEBKIT_DISABLE_DMABUF_RENDERER=1`. The app logs to
  stderr, prefixed `prigh-desktop:`.

Build it from `desktop/`: run `nix develop .#desktop`, then `cargo tauri
dev` or `cargo tauri build` in `desktop/app`.

## Remote backends and tool hosts

The backend can run on a server and serve many sessions and frontends at
once:

```
# on the server (sessions live in ~/.prigh/sessions there)
prigh serve -web 0.0.0.0:7790 -token sekrit     # browsers and terminals on one port
prigh serve -listen 0.0.0.0:7777 -token sekrit  # or a TCP-only (JSON lines) port

# on a laptop
prigh-tui -connect server:7790 -token sekrit ~/proj
prigh-tui ~/other                         # same backend: the connection was saved
prigh-tui -connect https://prigh.example.com/ ~/proj   # behind a TLS proxy (= wss://…/ws)
```

`-connect`, `-token` and `-user` are saved in `~/.prigh/tui-connection.sexp`
(`$PRIGH_CONNECT`, `$PRIGH_TOKEN`, `$PRIGH_USER` override them, unsaved).
In the TUI, `/connect` switches backend, `/signin` and `/signout` manage
the token.

`prigh serve` speaks plain TCP and HTTP with a shared token: on untrusted
networks bind to localhost and use an SSH tunnel or an HTTPS reverse proxy
(see DOCKER.md). If a proxy wants a browser sign-in, the TUI offers to do
it through prigh-web (`prigh browser-signin -connect URL` by hand).

### Tool hosts

Each session has one active tool host. By default, a frontend connected to
a remote backend runs the session's tools on its own machine by spawning
`prigh tool-host`, so prigh must be installed there too. `-tools remote`
runs them on the backend instead.

- `/host` moves the session to another connected machine (and directory);
  the status line shows `tools:NAME`, red when it is offline. A session
  whose host goes away waits for it (calls wait up to a minute) and never
  moves on its own.
- A machine's identity is `~/.prigh/host-id`; its name is `-name`, else
  `$PRIGH_HOST_NAME`, else the hostname.
- A standalone tool host (it also serves the web UI's terminal):
  `prigh tool-host -connect server:7790 -token sekrit -cwd ~/proj`, or
  `prigh tool-host -remote` for the saved connection.
- The model can run single calls on another machine (`on_host`) or start a
  subagent there, but every such call waits for your approval, in every
  mode, until you have named that machine.

#### Pair a tool host through the browser

For a server using accounts, give the tool host the web URL. No email,
password or token is needed on the command line.

```sh
prigh tool-host -connect https://chat.example.org/ -code
```

Open the printed link on a trusted device. If prompted, sign in with
Authentik or your email and password. Check the account and host, choose
**Allow**, then paste the code into the terminal that printed the link.
Only approve a connection you started. The code is sealed to that process
and expires after 30 minutes. On the same computer you can omit `-code`
and the browser will send the approval to the local listener. A saved
login is used automatically unless you pass `-code`. Explicit tokens
and `PRIGH_TOKEN` still take precedence.

A paired host gets a separate non-admin host token. It reconnects after
a network drop. After a backend restart or token expiry (24 hours), pair
again with the same account. For unattended hosts, keep using configured
host tokens. The raw `HOST:PORT` protocol still needs explicit or saved
credentials.

### Several users (namespaces)

```
prigh serve -web 0.0.0.0:7790 -tokens 'me=sekrit,alice=0ther'   # or $PRIGH_TOKENS
```

Each `name=token` is a user (log in with the name and token), with their
own logins, sessions, config, `AGENTS.md` and tool hosts under
`~/.prigh/namespaces/<name>/`; provider keys are then never read from the
environment. `-no-backend-host` runs nothing on the server (tools only on
hosts each user connects), `-superusers NAME,...` may act as others
(`/setusr`) and clean the Nix store (`/nix-gc`), and `-host-tokens
NAME=TOKEN,...` sign in as NAME but never as a superuser, for tool hosts.

#### Sign-in and registration

For a new deployment without token accounts, run
`prigh serve -web 127.0.0.1:8080 -accounts` or set `PRIGH_ACCOUNTS=1`.
Keep the server private until you complete setup. **The first person to
create an account or sign in through Authentik becomes the superuser.**
Setup works with registration disabled and closes as soon as the first
account is saved. Keep account mode enabled on subsequent starts.

Existing username and token logins still work. Accounts supplied by
`-tokens` count as existing accounts and keep their configured permissions.
On a server using `-accounts` or `-tokens`, open
**Settings → Admin → Credentials** as a superuser to create a local
account, set an email and password for an existing account, or disable a
password. Use the server's own web page over HTTPS. The local password
is separate from CLI and tool-host tokens. Web sign-ins with passwords
or Authentik expire after 24 hours or a server restart.

Further registration is off by default. To enable it, pass `-allow-signup` or set `PRIGH_ALLOW_SIGNUP=1`.
This allows both email registration and first-login account creation
through Authentik when configured. Local email addresses are login names,
not verified proof of ownership. Only enable registration for a trusted
audience. Use `-no-backend-host` and separate tool hosts for isolation.
Users who can run tools on the server have the server process's OS access.

#### Optional Authentik sign-in

Create a confidential OAuth2/OpenID Connect provider and application
in Authentik. Choose a signing certificate for RS256, per-provider issuer,
subject mode **Based on user UUID**, and the `openid` and `email` scopes.
Register the exact HTTPS callback URL below. Apply an access policy to
the application in Authentik. Keep the issuer and subject mapping stable.

```sh
export PRIGH_AUTHENTIK_ISSUER=https://auth.example.org/application/o/prigh/
export PRIGH_AUTHENTIK_CLIENT_ID=your-client-id
export PRIGH_AUTHENTIK_CLIENT_SECRET_FILE=/run/secrets/prigh-oidc
export PRIGH_AUTHENTIK_REDIRECT_URI=https://chat.example.org/auth/authentik/callback
```

Restart with `-web` and either `-accounts` or your existing `-tokens` and `-superusers` arguments.
Forward the public Host header and the `/auth/` routes to prigh.
The sign-in page now offers Authentik alongside email or username.
Prigh identifies a login by issuer and subject. A matching email never
links it to another account.

To provision users with registration **off**, configure a read-only
Authentik API token and the UUID of the group allowed to use prigh.

```sh
export PRIGH_AUTHENTIK_API_TOKEN_FILE=/run/secrets/prigh-directory
export PRIGH_AUTHENTIK_IMPORT_GROUP=00000000-0000-0000-0000-000000000000
```

After restarting, choose **Pull from Authentik** in Credentials. The pull
adds active human users with direct group membership. It does not grant
admin access, remove previous imports or revoke existing sessions. Use
Authentik's application policy to control continued access. The two
secret files must be private and readable by the server. The corresponding
environment variables without `_FILE` are alternatives. Use only one
source for each secret.

#### Merging accounts

Take a [backup](BACKUPS.md) first. Sign in as the administrator who owns
the source if it is an admin account. Choose the old account as the
source and the account you will keep as the destination. Stop work and
clear scheduled runs first. Review the preview and exclusions, type the
exact confirmation phrase and explicitly approve any transfer of admin
rights. Keep both accounts idle until you restart the server with the
same configuration. A changed preview cancels the queued merge.

The destination keeps its own logins and existing sessions. Source sessions
and their data move across. Non-default source settings win conflicts.
The old login and host tokens stop working. Reconnect tool hosts under
the destination and reconfigure provider connections. The merge skips
secrets, host identities, project files, automations and artifact ownership.
Before merging, download any artifacts you want to keep and revoke sharing
on the source account. Existing shared links remain active after a merge.
The merge does not erase
backups or historical search indexes. Keep the private recovery files in
`~/.prigh/account-merges/` protected.

Every `prigh serve` installation takes [daily backups](BACKUPS.md) at 03:00 UTC
by default. Superusers can change the time, pause or check results under
Settings → Admin → Backups. The seven local copies include credentials.

### Engines

Sessions run in one of three execution modes:

- **API** uses prigh's built-in **harness** to call the model directly
  (the default).
- **Bridge**: an external agent running on the prigh server (`bridge:<adapter>`,
  e.g. `bridge:codex`, `bridge:claude`, `bridge:antigravity`; `backend:` also
  works), bridging all prigh tools to the session's active tool host over MCP.
- **Host**: the **composer**, which hands the work to a coding agent
  installed and signed in directly on the session's tool host: the Codex CLI
  (`codex app-server`), Claude Code (`claude`, stream-json), a known ACP agent
  (`opencode`, `antigravity` (`agy acp`), `grok` (Grok Build), `gemini`,
  `goose`; `acp:<known>` also works), an unofficial ACP server
  (`acp:<command>` or `acp:<name>=<command>`, e.g. `acp:my-agent --acp` or
  `acp:mine=my-agent --acp`), or `prigh`, prigh's own harness as an adapter.

prigh keeps the session: its log (messages, tool calls, models, usage and
the cost the agent reports), naming, search, worktrees, approvals and the
UI, so a Codex or Claude Code session looks and works like any other. Their
tools run on the tool host you choose, and prigh's own tools they lack
(`render_ui`, `memory`, `sessions`, pull requests and issues, worktrees,
...) are served to them as an MCP server named `prigh`; your custom
instructions and what prigh knows about you go to them too.

Prigh asks Codex and Claude Code to compact between turns. The CLI can
still compact during a turn. Use `/compact` to compact now or
`/compaction` to see the current threshold.

To change the threshold, open the model preset editor and select a
custom preset or fork a built-in one. Check **Context window**, set
**Auto-compaction** to a whole percentage from 1 to 100 and save the
preset. Prigh waits for a known context window before applying the threshold.

```
prigh serve -engines harness,composer -adapters codex,claude,antigravity,bridge:codex,bridge:claude,bridge:antigravity,opencode
```

(or `$PRIGH_ENGINES`, `$PRIGH_ADAPTERS`; the first engine is the default for
new sessions). Users, settings and sign-ins are the same on either engine,
so one backend can run both or you can run one of each. Picking a model
switches modes automatically. The TUI's `/model` tags models with
`@ API`, `@ bridge` or `@ host`. New sessions use the configured
default model. `/new codex` (or `/new api`, `/new bridge`, `/new host`,
or another deployed adapter) starts a session on an engine, and `/engine`
switches a session to another agent (or back to `api`), which gets the
conversation so far quoted in a handoff ahead of your next message, as does
an agent taking over on another tool host. The model chip and status line
say which agent runs it (`Codex · gpt-5.2-codex`; a cost Codex does not
report shows as `subscription`). Codex and Claude Code sessions rewind files
too (in a git repository) and fork their thread. What an agent cannot do is
refused with what to do instead, its controls hidden. A session made on an
engine the backend does not run can still be read there. `/engine api` and
`/new api` also accept the old `native` spelling.

`/fork` (also `/clone`) opens a new session with the conversation through the
latest message. The original stays intact and nothing is sent.

The agent CLIs ask prigh before they act, so your approval mode, rules and
Smart mode apply to their commands and edits (Codex runs commands it knows
to be read-only without asking). A repository's `.claude` settings and
hooks are not loaded. `/adapters` in prigh-web and the TUI shows whether each CLI is installed and logged in on each tool host,
and what to run there when not ("Claude Code on laptop is not logged in:
run `claude auth login` there"); prigh never installs one or logs in for
you. The Home Manager module installs Codex, Claude Code, Antigravity
(`agy` >= 1.5.0, the flake's if your nixpkgs' is older; it and Claude Code
are unfree) and OpenCode by default (the Docker image has them too), and
Goose with `agents.goose`; Grok Build is not in nixpkgs.

### Model presets in prigh-web

The 16 built-in presets are read-only and shared by all users. The menu
shows those available on your account. Selecting one switches the session
to **Full access** (`auto`), which allows tools to run without asking.
Permission rules still apply. By default, prigh requests compaction at 80%
of the active model's context window. A 500,000-token window gives a
400,000-token threshold. The engine can report a smaller usable window
than the API advertises and can compact earlier on its own.

| Engine | Built-in models | Reasoning default |
|---|---|---|
| Codex Bridge | GPT-6.3 Astra, GPT-6.2 Sol, GPT-6.1 Terra, GPT-6 Luna | Codex's live `defaultReasoningEffort` |
| Claude Bridge | Opus 5.6, Opus 5.5, Sonnet 5.6, Fable 5.2, Haiku 5.5 | [Medium](https://code.claude.com/docs/en/model-config#adjust-effort-level) |
| Antigravity Bridge | Gemini Helium, Gemini 4 Neon | [High](https://antigravity.google/docs/models/) |
| Antigravity Bridge | Gemini 4 Hydrogen | [Medium](https://antigravity.google/blog/gemini-4-hydrogen-in-google-antigravity/) |
| Antigravity Bridge | Gemini 4 Carbon, Gemini 4 Argon | Medium when supported |
| API | DeepSeek V4 Pro, Flash | [High](https://api-docs.deepseek.com/guides/thinking_mode) |

The context meter uses the window the engine reports. Before the first
report, Bridge estimates the usable window. For example, [Codex](https://learn.chatgpt.com/docs/models)
normally gives GPT-6.3 Astra 95% of 272,000 tokens (258,400 usable),
so prigh starts compaction at 206,720. The [direct API](https://developers.openai.com/api/docs/models/gpt-6.3-astra)
has a 1,050,000-token window, giving a threshold of 840,000.
Changing the compaction threshold does not change the engine's window.

New sessions using a built-in preset now default to 80%. Custom presets
keep their saved percentages. Existing sessions retain a saved percentage
until you reselect the preset.

The former global `compact_at_tokens` setting no longer applies.

For built-ins and new sessions, prigh uses the model’s reported default,
then its documented default, then Medium, then the first supported effort.
It skips unsupported levels and uses Off as a fallback only when it’s
the sole choice. Prigh sets the level explicitly so a remembered CLI choice
cannot override it. Your saved reasoning settings take precedence.
Models without adjustable reasoning have no level picker. If the catalogue
is missing or omits reasoning details, Advanced still shows the built-in
preset’s fallback level. This does not enable an unavailable model.

The reasoning checkmark shows the session's current choice. Changing it
affects only this session. Selecting the preset again applies its saved
default. To save your own settings, open **Advanced** and choose **Fork
preset** or **Add from catalogue**. The catalogue includes older models.

Your custom presets follow your account. You can edit their reasoning,
keep the session's access level or set one, and choose a compaction limit
(1–100%). The limit survives reloads and reasoning changes until you switch
models. Only custom presets offer **Replace**. Choose a successor and
**Save and use** to move the old preset to **Show more**. Adding or
forking keeps both visible.

For maintainers, update [Model_preset](frontend/protocol/model_preset.ml)
after checking the exact engine key and supported reasoning levels. Move
a superseded entry from `defaults` to `previous` with its original ID.
Give its successor a fresh ID unique across both lists. Retired built-ins
remain read-only under **Show more**. Keep user-owned copies under their
own IDs so updates preserve customisations. Test both fresh and customised
lists and update the table above.

### Computer use

The `computer` tool drives a screen, mouse and keyboard through
`prigh-computer` (wlroots Wayland compositors, X11, Windows). It is off
unless the tool host owning the screen opts in (`prigh tool-host
-computer`, `prigh web -computer`, `prigh desktop -computer`), and the
first action of each run asks you, in every mode; moving the mouse or
pressing a key yourself ends control.

## Editors (ACP)

`prigh acp` speaks the [Agent Client Protocol](https://agentclientprotocol.com)
on stdio, so any ACP editor can use prigh as its agent. By default it runs
its own backend in-process. With `-connect HOST:PORT -token T [-user U]` it
joins a running `prigh serve` instead, so the editor's sessions are
ordinary prigh sessions. It takes `-model`, `-thinking`, `-cwd`,
`-no-tools`, `-max-budget-usd`, `-faux` and `-name`. Log in first with
`prigh login`.

Editors get sessions, prompts with files and images, tool calls with diffs,
permission requests, the modes, model and thinking options and the main
slash commands. MCP servers the editor sends are ignored: prigh uses its
own ([MCP servers](#mcp-servers)).

## Providers and sign-in

```
prigh login anthropic                  # Claude Pro/Max (browser OAuth)
prigh login anthropic -method api_key
prigh login openai-codex               # ChatGPT Plus/Pro (browser OAuth)
prigh login openai                     # API key
prigh login deepseek                   # API key
prigh login custom                     # an OpenAI-compatible endpoint (below)
prigh auth                             # status;  prigh logout PROVIDER
prigh models                           # the models you can use
```

Windows depend on the provider. For example, GPT-6.3 Astra has a
[1,050,000-token API window](https://developers.openai.com/api/docs/models/gpt-6.3-astra)
and a [272,000-token Codex default](https://github.com/openai/codex/blob/main/codex-rs/models-manager/models.json).
Listed prices are base API estimates. For models with [OpenAI long-context
pricing](https://developers.openai.com/api/docs/pricing), requests above
272,000 input tokens cost twice as much per input token and 1.5 times as
much per output token. [DeepSeek](https://api-docs.deepseek.com/quick_start/pricing)
estimates use peak rates. Off-peak rates are half that.

Inside any frontend, the same commands are `/login [provider]`,
`/logout`, and `/auth`. Credentials go to `~/.config/prigh/auth.json`. A
stored credential wins; otherwise prigh reads `ANTHROPIC_OAUTH_TOKEN` or
`ANTHROPIC_API_KEY`, `OPENAI_API_KEY` and `DEEPSEEK_API_KEY`. OAuth tokens
refresh automatically. Model ids can be qualified as `provider/id`.

The file has the same shape as pi's `auth.json`. To share pi's logins,
symlink it (`ln -s ~/.pi/agent/auth.json ~/.config/prigh/auth.json`)
rather than copying it, because Anthropic rotates refresh tokens.

A provider can have several logins (accounts): `/login PROVIDER as LABEL`
adds one (prigh-web: Settings → Labs, Add login). `/accounts` lists them
to use, rename, make the default, reorder or log out of (prigh-web: each
login's Manage), and `/account` picks the session's. The first stays under pi's key;
the others are `account:PROVIDER:ID`, with labels, order and the default
in `"prigh:accounts"`. `/model openai-codex/gpt-6-sol@work` pins a login
for the session. When a usage limit stops a run, prigh carries on with the
provider's next login that allows fallback (OAuth ones by default, API
keys only if you turn it on) before handing over to `fallback_models`.
A composer session on Codex, Claude Code or an ACP agent runs on that
CLI's own login, except that Codex can run on one of your ChatGPT logins in
prigh (yours or one shared with you): Settings → Labs, or `/adapters
login codex [LOGIN|own]`. prigh hands Codex short-lived access
tokens over its stdin (never a file on the host), refreshes them, and
counts the usage on that login; the status line reads `Codex · MODEL@LOGIN`.
A Codex too old for that runs on its own login, with a notice to update it.
Claude Code can run on one of your Anthropic logins likewise: it gets the
access token on a private descriptor (`CLAUDE_CODE_OAUTH_TOKEN_FILE_DESCRIPTOR`),
not in its environment, so the commands it runs never see it; a tool host
whose prigh predates that gets it in `CLAUDE_CODE_OAUTH_TOKEN`, with a notice
to update prigh there. An API key goes in `ANTHROPIC_API_KEY`.
Antigravity (`acp:antigravity`) can run on an Antigravity (Google) login
(`google-antigravity`): `/adapters import antigravity` moves agy's Google login
from a tool host (its `~/.gemini/antigravity-cli/antigravity-oauth-token`, or
the Linux keyring, which it then clears: Google does not retire copies), and
`/login google-antigravity` signs in with Google's Antigravity client, which
prigh finds in an installed `agy` (or `PRIGH_ANTIGRAVITY_CLIENT_ID`/`_SECRET`).
Use `/login google-antigravity as LABEL` to add another account. Importing
a different login from the same host keeps both.

Built-in Gemini presets use Antigravity Bridge. With `/adapters login acp:antigravity`,
choose a personal or shared Google login for Antigravity. This choice
applies to both Bridge and Host. With the CLI’s own login selected, Bridge
uses the backend’s sign-in and Host uses the tool host’s sign-in.
To override the choice for one Antigravity chat, select a login in its
model menu. Antigravity subagents inherit that chat’s selection.
Each agy process gets an access token alone, in a private `--gemini-dir` that
links the rest of `~/.gemini` and is deleted at exit, with the keyring cut
off; prigh restarts it on the session before the token expires. Settings →
Usage shows its plan and 5-hour/weekly limits per model group, from Google's
Code Assist quota summary.

When Codex or Claude Code uses a linked prigh login, Usage shows its
quota once under that account. Independent CLI logins stay separate by
host. API-key billing stays separate from subscription limits.

With `prigh serve -tokens`, a user can share one of their built-in
providers' logins with other users: `/accounts share LOGIN [with USER]`
(prigh-web: the login's Share…, a picker of the other users) and
`/accounts unshare LOGIN from USER`. The others see it as "LABEL (from
OWNER)" to pick or pin (`/account`, the model chip), or hide; they never
get its key, and what they spend on it is theirs, though its owner sees it
per user. Revoking moves harness sessions back to their default login.
An unavailable Antigravity login needs a new choice rather than silently
switching accounts.
Host-token connections cannot manage logins, and `-no-sharing` (or
`PRIGH_SHARING=off`) turns sharing off.

### Custom OpenAI-compatible providers

Any server that speaks OpenAI chat completions, the Responses API or
Anthropic messages can be added: LiteLLM, OpenRouter, aiproxy, vLLM,
Ollama and so on. `/login custom` asks for a name, a base URL (usually
ending in `/v1`), the API style and a key (which may be empty). It then
lists the server's models. The models appear as `<name>/<model id>`
(`/model ollama/llama3.2`). Without a stored key, prigh reads
`<NAME>_API_KEY`. You can also write the definition by hand in
`~/.prigh/config.json`:

```json
{ "providers": {
    "aiproxy": { "base_url": "https://aiproxy.example.com/v1", "api": "chat",
                 "models": [ { "id": "gpt-4o", "context_window": 128000,
                               "cost": { "input": 2.5, "output": 10 } } ] },
    "ollama": { "base_url": "http://localhost:11434/v1" } } }
```

`api` is `chat` (the default), `responses` or `anthropic`. `cost` is in
dollars per million tokens. Gemini works through its chat endpoint
(`https://generativelanguage.googleapis.com/v1beta/openai`): prigh sends
each tool call's thought signature back, and the documented placeholder
for tool calls Gemini did not write (another model's history).

## Configuration

| Where | What |
|---|---|
| `~/.prigh/config.json` | settings (below); most are also set by a command or prigh-web's settings page |
| `~/.config/prigh/auth.json` | provider and git-host credentials |
| `~/.prigh/sessions/` | sessions (JSONL trees), each with a `.trace.jsonl` (`/trace`, `prigh trace`) |
| `~/.prigh/AGENTS.md`, `AGENTS.md`/`CLAUDE.md` from `/` down to the working directory | project instructions (`/init` writes one) |
| `~/.prigh/mcp.json`, a project's `.mcp.json` | MCP servers |
| `.prigh/skills/`, `.claude/skills/`, `.agents/skills/` | skills |
| `~/.prigh/history` | prompt history |

If `config.json` fails validation, new sessions use built-in settings.
Fix the reported field in the file before saving settings again.

In **Settings → Sessions**, choose a built-in or custom preset for new
sessions. This saves its model and engine, reasoning, compaction and any
explicit access mode. Select it again to pick up later edits. The same page
sets the tool host, directory, archiving, fallback models, budget and
automatic resumption. **Tools** controls computer use. **Notifications**
controls browser alerts. Under **Models**, use **Labs** for sign-in,
sharing and usage, **Models** for background tasks and compaction, and
**Model creator** for the same editor as the model picker’s … menu.
Previous Chat sessions and Chat defaults migrate to Ask.
If no tool host is available, the composer keeps your draft until you
connect one and send again.

| Key | Meaning | Command |
|---|---|---|
| `default_model`, `default_thinking` | new Code sessions | `/change_default` in Code |
| `default_cwd` | new Code directory unless `-cwd` is given; resumed sessions keep their directory | `/default-dir` |
| `scoped_models` | the models Ctrl+P cycles | `/scoped-models` |
| `fallback_models` | models that take over when usage runs out | `/fallback` |
| `approval_mode` | the mode new sessions start in | `/confirm` |
| `permissions` | allow/ask/deny rules | edit by hand; `/permissions` shows them |
| `approval_model`, `generate_model`, `naming_model`, `compaction_model` | models for `smart` approvals, drafting text, naming sessions, summaries | `/approval-model`, `/generate-model`, `/naming`, `/compaction` |
| `mask_observations` | whether to mask old tool output | `/compaction` |
| `max_budget_usd` | finite positive dollar limit, or `null` for none. A saved `/budget` (including `off`) overrides `-max-budget-usd`, which overrides this default | `/default-budget` |
| `worktrees_dir` | where `/worktree new` puts worktrees (default `~/.prigh/worktrees`) | |
| `notify`, `snippets`, `ask_user_timeout_seconds`, `auto_background_seconds` | notifications, snippets, question timeout, when commands go to the background (0: only after 4m50s) | `/notify`, `/snippet` |
| `providers`, `forges` | custom providers; git host OAuth apps | `/login custom`; see [Git hosting](#git-hosting) |

Thinking is `off`, `default` (the provider decides) or an effort level
(`minimal` … `max`). Each model offers only some of these; `/thinking`
lists them.

## Using prigh

### Prompts

| Prefix | Effect |
|---|---|
| `/command` | slash command, with completion of commands and arguments |
| `@path` | attach a file (completed on the tool host) |
| `#name` | insert a snippet |
| `!cmd` | run a shell command and add it and its output to the context |
| `!!cmd` | run it without adding it to the context |
| `!&cmd` | start it as a background job |

Enter sends a prompt, or steers the run if one is going (after its current
tool calls). Alt+Enter queues a follow-up for when the turn ends. Esc
aborts the turn. Subagents and jobs keep running. In the web app, Interrupt
on the oldest queued steer stops the turn and sends all pending steers and
follow-ups together, in the order you sent them.

### Delegating to sessions

The sidebar shows Working, Partially blocked or Blocked for unfinished
sessions. Work in any descendant counts as Working. If any part of the
tree is blocked while another part is working, the row shows Partially
blocked. A blocked child alone never marks its parent Blocked. Open
Activity to see each child’s own status and reason. Open a child to
change its model or thinking level, steer its current turn or queue a
follow-up. Its parent is listed in the same panel. In the web header,
select any ancestor before the current session’s name to open it, even
if it’s hidden from the sidebar. Links such as `?session=ID` also open
hidden sessions you have access to. Use Back and Forward in the browser
to retrace session switches. In the terminal, `/agents` opens the related
session picker. In a child session, use `/unhide`
to include it in the session list and search results. `/hide` hides it again.
Both commands preserve its parent link and conversation. Reopen a finished
child from Activity → History → Finished, even when it is hidden.

The model can call `subagent_models` before delegating to get the available
engine, model and thinking combinations. Choosing another model or engine
follows the usual tool permissions. Remote hosts still require permission.
The system prompt asks every session with `session_status` to update its
status when work changes and again as the last tool call of every turn,
including after a job or child report. Unfinished work needs a current
reason. A completed assignment should explicitly report `done`.
`session_status` also lists the parent and children. Child replies
wake the parent, and `subagent_message` works in either direction. A parent
can use `subagent_finish` with a blocked direct child’s ID to move it to
History without waking it. Running or queued work must finish first.
Use `subagent_continue` to resume it later. The session log preserves
delivered messages. Messages still waiting in the mailbox when the backend
stops are held only in memory.

In prigh-web, expand Subagents and Jobs separately in Activity. Choose
**Move to history** beside a blocked child to keep its transcript in
History. Pin Activity to keep it open while you type and send messages.
Closing the panel or switching sessions clears the pin.

### Keys

These are the essentials. `/help` (or `/hotkeys`) lists every binding in
each frontend.

| Key | TUI | prigh-web |
|---|---|---|
| Enter / Alt+Enter | send or steer / queue a follow-up | same |
| Esc | close dialog, back to the main agent, abort | close dialog, abort |
| Ctrl+L | pick a model | model menu |
| Ctrl+P / Alt+P | next / previous scoped model | same |
| Ctrl+T (web: Alt+T) | cycle thinking level | same |
| Alt+M | cycle mode: ask → auto-edit → smart → auto | cycle Smart → Full access |
| Ctrl+O | cycle transcript verbosity | same |
| Ctrl+F | search the transcript | the browser's find (the page holds the whole transcript) |
| Ctrl+↑ / Ctrl+↓ | previous / next of your messages | same |
| Ctrl+G | edit the prompt in `$EDITOR` | |
| Alt+1…9 | use `/agents` to choose a related session | open a child session |
| Ctrl+X | copy the last reply | same |
| Ctrl+C / Ctrl+D | clear or abort; twice to quit / quit | |
| Ctrl+K | kill to end of line | control centre |
| Ctrl+J | newline | jump to a message |
| Ctrl+\`, Ctrl+Shift+F | | terminal, file browser |
| Alt+R, Alt+E, Ctrl+Shift+O | | review page, editor, temporary session |

The TUI's editor has Emacs-style editing. In lists, typing filters
fuzzily, Enter accepts and Esc closes without changes.

### Slash commands

These are the main ones. `/help` lists them all, with their arguments.

| Area | Commands |
|---|---|
| Model | `/model`, `/thinking`, `/scoped-models`, `/change_default`, `/fallback` |
| Credentials | `/login`, `/logout`, `/auth`, `/accounts`, `/account` |
| Sessions | `/new`, `/sessions`, `/switch`, `/name`, `/fork`, `/rewind`, `/tree`, `/clone`, `/pin`, `/archive`, `/delete`, `/export`, `/import`, `/temporary` (web) |
| Context | `/compact`, `/trim`, `/delete`, `/compaction`, `/session`, `/trace` |
| Long runs | `/budget`, `/remind`, `/resume`, `/usage` |
| Modes | `/mode`, `/confirm`, `/permissions` |
| Agents | `/agents`, `/jobs`, `/queue`, `/btw`, `/abort` |
| Where | `/host`, `/cd`, `/mkdir`, `/terminal` and `/files` (web), `/default-dir`, `/default-host` |
| Git | `/diff`, `/review`, `/commit`, `/push`, `/worktree`, `/pr` |
| Project | `/init`, `/skills`, `/skill:NAME`, `/mcp`, `/memory`, `/user-info`, `/snippet` |
| Display | `/verbosity`, `/filter`, `/theme`, `/notify` |
| Connection (TUI) | `/connect`, `/signin`, `/signout` |

### Approvals and modes

| Mode | What waits for you |
|---|---|
| `ask` | destructive tools: bash, file edits, worktree changes, changes on the git host, memory writes, MCP tools that are not read-only |
| `auto-edit` | as `ask`, except that file edits run |
| `smart` | the approval model judges what `ask` would hold; edits in the session's directory run |
| `auto` | nothing (the default) |

A confirmation offers `y` (allow once), `a` (always allow, for the rest of
the session), `n` (deny) and `r` (deny with a reason). Rules in
`config.json` refine every mode. Deny rules win, then ask rules, then
allow rules:

```json
{
  "approval_mode": "auto-edit",
  "permissions": {
    "allow": ["bash(git status:*)", "bash(dune build:*)", "read"],
    "ask": ["bash(git push:*)", "edit(*.lock)"],
    "deny": ["bash(rm -rf:*)", "write(/etc/**)", "mcp__github__delete_*"]
  }
}
```

`edit` covers every file change and `read` every file read; an allow rule
must cover every part of a compound command.

### Git hosting

prigh signs in to GitHub (and Enterprise) and Forgejo/Gitea and calls their
APIs from the backend: the agent's `pull_request`, `issue` and `repo` tools
and your `/pr` use these sign-ins, so no `gh` or API credentials are needed
where tools run. Sign in with `/login github [HOST] [token]` or
`/login forgejo HOST [token]` (stored in `auth.json` as `forge:HOST`).

- **GitHub** uses the OAuth device flow, which needs your own OAuth app's
  client id (<https://github.com/settings/applications/new>, tick **Enable
  Device Flow**): `{ "forges": { "github.com": { "client_id": "Ov23li…" } } }`
  in `~/.prigh/config.json`, or `$PRIGH_GITHUB_CLIENT_ID`. Without one it
  asks for a personal access token.
- **Forgejo / Gitea** use OAuth with PKCE, with no setup on stock instances.

### Skills

A skill is a directory with a `SKILL.md` whose YAML frontmatter has a
`name` and a `description` ([Agent Skills](https://agentskills.io), as in
Claude Code and pi). Skills are found on the tool host in `.prigh/skills/`,
`.claude/skills/` and `.agents/skills/` of the working directory, its
ancestors and the home directory. The model reads a skill when a task
matches it. `/skill:NAME ARGS` runs one yourself and `/skills` lists them.

### MCP servers

MCP servers use Claude Code's `mcpServers` format. They can be defined in
prigh-web's **Settings → MCP servers** (or with `/mcp add`), in the tool
host's `~/.prigh/mcp.json`, or in a project's `.mcp.json`:

```json
{
  "mcpServers": {
    "fs": { "command": "npx", "args": ["-y", "@modelcontextprotocol/server-filesystem", "."] },
    "docs": { "type": "http", "url": "https://example.com/mcp",
              "headers": { "Authorization": "Bearer ${DOCS_TOKEN}" } }
  }
}
```

Stdio servers run on the session's tool host; HTTP ones that need OAuth
sign in from `/mcp`. Tools appear as `mcp__<server>__<tool>`. A project's
servers start only once you approve them in `/mcp`, which also shows their
state (`/mcp reconnect` restarts failed ones). For the same server name,
the nearest project definition wins, then the host's `~/.prigh/mcp.json`,
then enabled entries from Settings → MCP servers.

## Headless use

```
prigh run "explain this repo"          # one prompt, no UI
prigh run -session ID "go on"          # continue a saved session
prigh sessions list                    # also: delete ID..., prune -dry-run
prigh trace SESSION                    # where the time went (-perfetto out.json)
prigh serve                            # JSON-lines RPC on stdio
prigh SUBCOMMAND -help                 # each one's flags
```

## Discord bot

`prigh discord` connects a Discord bot to any running prigh backend (works with
any model and any engine).

1. Create a bot in the Discord Developer Portal, enable the **Message Content
   Intent** under **Bot → Privileged Gateway Intents**, and invite it to your
   server with the `bot` and `applications.commands` scopes. Grant **View
   Channels**, **Send Messages**, and **Read Message History**; grant **Create
   Public Threads** and **Send Messages in Threads** for threads, or **Manage
   Channels** for private session channels via `/init-server`. Leave the
   **Interactions Endpoint URL** unset: the bot receives commands through the
   Gateway. You can DM the bot after joining a server it is in.
2. Start the bot:

```
export PRIGH_DISCORD_TOKEN=...
export PRIGH_DISCORD_ALLOW_USERS=123456789012345678   # optional comma-separated allowlist
prigh discord -connect 127.0.0.1:7790                 # or wss://host/ws, or omit to use $PRIGH_CONNECT / saved connection
```

From a source checkout, `./prigh` launches the TUI. Run the backend command instead:

```bash
nix develop -c bash -c 'cd backend && dune exec bin/main.exe -- discord -connect 127.0.0.1:7790'
```

The bot registers Discord slash commands on startup. They appear in the
command picker in servers and, where applicable, in bot DMs. Command replies
are private to the caller; session turns still appear in their session channel.
The existing plain-text commands also work. For `/init-server`, send the two
requested confirmations as ordinary messages.

Flags: `-token` (`$PRIGH_DISCORD_TOKEN`), `-connect` (`$PRIGH_CONNECT`),
`-auth` (`$PRIGH_TOKEN`), `-allow-users` (`$PRIGH_DISCORD_ALLOW_USERS`),
`-home` (`$PRIGH_HOME`).

- **In server channels**: `@mention` the bot — it creates a thread, binds a new
  prigh session to that thread (persisted in `~/.prigh/discord-sessions.json`),
  and replies there. Follow-up messages in a bound thread need no mention.
- **Prigh-style server layout** (requires **Manage Channels** permission): the
  server owner can run `/init-server` (with two-step confirmation) to enable
  per-user private session categories and LRU-ordered private text channels via
  `/new [prompt]`, `/sessions`, `/session <index|id>`, and `/archive`.
- **In DMs**: every message from an allowed user works without a mention and
  lazily binds a session to that DM.
- **Commands**: `/new [prompt|engine]`, `/sessions`, `/session <index|id>`
  (`/open`), `/archive`, `/init-server [--force]`, `/model [query]`,
  `/engine [name]`, `/thinking [level]`, `/host [name]`, `/stop` (`/abort`),
  `/status`, `/help`.

## Development

The code is in `backend/` (the agent and servers, `prigh`), `frontend/`
(shared `protocol/`, `client/`, `ui/`; `tui/` and `web/`), `desktop/`
(Tauri app and `prigh-computer`), `docker/` and `nix/`. `nix develop`
gives the OxCaml toolchain; `backend/` and `frontend/` are separate dune
projects (run one dune at a time).

**Testing.** `./test` is the test suite, and the only one to run: before
pushing and before merging. It builds and tests everything, then runs a
browser smoke test and the desktop's `cargo test`, skipping whatever has
not changed (seconds to under a minute). `./test --full` adds the slow tier
and every browser e2e script in Chromium, Firefox and WebKit: run it **only
when the user explicitly asks for it**, never by default or "to be safe"
before merging.

Conventions (OCaml style, tests, pull requests, the shared machine) are in
[AGENTS.md](AGENTS.md), how the pieces fit together in
[ARCHITECTURE.md](ARCHITECTURE.md), the container in [DOCKER.md](DOCKER.md).
