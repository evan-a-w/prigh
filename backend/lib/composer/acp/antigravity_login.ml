open! Core
open! Import

type t =
  { credential : Cli_credential.t
  ; token : Login_token.t (** the one its process was handed *)
  }

let sexp_of_t t = [%sexp { credential : Cli_credential.t = t.credential }]
let minute_ms = 60 * 1000

(* agy cannot renew the token it is handed (it has no refresh token), so a
   process runs on one token for its life and is replaced (its session
   loaded again, which costs the prompt cache) once fewer than [margin]
   remain. A process started now gets a token that leaves it [min_life]
   before that: Google's last an hour, so the store refreshes its token only
   once it is 20 minutes old, and a newer one never replaces a process
   whose own is still good (see [Harness_pool]). *)
let margin_ms = 10 * minute_ms
let min_life_ms = 30 * minute_ms
let valid_for_ms = margin_ms + min_life_ms

(* Variables that would make agy sign in another way. *)
let competing =
  [ "GEMINI_API_KEY"
  ; "GOOGLE_API_KEY"
  ; "GOOGLE_APPLICATION_CREDENTIALS"
  ; "GOOGLE_GENAI_USE_VERTEXAI"
  ; "GOOGLE_CLOUD_PROJECT"
  ; "ANTIGRAVITY_PROJECT_ID"
  ]
;;

let fd_env = "PRIGH_AGY_TOKEN_FD"
let token_env = "PRIGH_AGY_TOKEN"

let wrapper =
  {|set -u
m=$(umask)
umask 077
base=${XDG_RUNTIME_DIR:-${TMPDIR:-/tmp}}
{ [ -d "$base" ] && [ -w "$base" ]; } || base=/tmp
for old in "$base"/prigh-agy.*; do
  [ -d "$old" ] && [ -O "$old" ] || continue
  pid=${old#"$base"/prigh-agy.}
  pid=${pid%%.*}
  kill -0 "$pid" 2>/dev/null || rm -rf "$old"
done
d=$(mktemp -d "$base/prigh-agy.$$.XXXXXX") || exit 1
trap 'rm -rf "$d"' EXIT
g=$HOME/.gemini
mkdir -p "$g/antigravity-cli/conversations" "$g/antigravity-cli/brain" "$g/antigravity-cli/implicit" "$g/antigravity-cli/log" "$d/antigravity-cli"
for f in "$g"/* "$g"/.[!.]*; do
  { [ -e "$f" ] || [ -L "$f" ]; } || continue
  [ "${f##*/}" = antigravity-cli ] || ln -s "$f" "$d/"
done
for f in "$g/antigravity-cli"/* "$g/antigravity-cli"/.[!.]*; do
  { [ -e "$f" ] || [ -L "$f" ]; } || continue
  case ${f##*/} in
    antigravity-oauth-token*) ;;
    *) ln -s "$f" "$d/antigravity-cli/" ;;
  esac
done
t=$d/antigravity-cli/antigravity-oauth-token
if [ -n "${PRIGH_AGY_TOKEN_FD:-}" ]; then
  cat <&"$PRIGH_AGY_TOKEN_FD" >"$t"
  eval "exec $PRIGH_AGY_TOKEN_FD<&-"
  unset PRIGH_AGY_TOKEN_FD
else
  printf '%s\n' "${PRIGH_AGY_TOKEN:-}" >"$t"
fi
unset PRIGH_AGY_TOKEN
umask "$m"
DBUS_SESSION_BUS_ADDRESS=unix:path=/nonexistent/prigh-agy "$@" --gemini-dir "$d" <&0 &
c=$!
trap 'kill -TERM "$c" 2>/dev/null' TERM HUP INT
wait "$c"
s=$?
while kill -0 "$c" 2>/dev/null; do wait "$c"; s=$?; done
exit "$s"|}
;;

let backend_agent_name = "prigh-backend"

(* agy offloads MCP tool images larger than a few KB to disk under
   [<gemini-dir>/antigravity-cli/brain/<conversationId>/.system_generated/...]
   and omits them inline from the MCP response. Exposing only agy's native
   [read_file] — gated by a [PreToolUse] hook that restricts it to the
   session's own brain directory — lets the model view offloaded screenshots
   and images without ever reading files on the backend host. *)
let backend_agent_md =
  {|---
name: prigh-backend
description: Prigh backend-hosted agent
mainAgent: true
excludeDefaultComponents: true
inheritCustomizations: false
tools: [read_file]
hooks:
  - ../hooks.json
---
Use only the tools of the `prigh` MCP server to inspect files, edit code, run commands, and interact with the user's workspace on their active tool host.
When an MCP tool result includes `[Resource offloaded to file://...]`, call `read_file` on that local path (without the `file://` prefix) to view the offloaded media; never use `read_file` for workspace files (use `prigh`'s `read` MCP tool instead).
|}
;;

let backend_hooks_json =
  {|{
  "prigh-read-guard": {
    "PreToolUse": [
      {
        "matcher": "read_file|view_file",
        "hooks": [
          {
            "type": "command",
            "command": "./guard-read.sh",
            "timeout": 5
          }
        ]
      }
    ]
  }
}
|}
;;

let backend_guard_read_sh =
  {|#!/usr/bin/env bash
set -u
deny() {
  printf '{"decision":"deny","reason":"read_file is only allowed for offloaded media in this session; use the prigh MCP read tool for workspace files."}\n'
  exit 0
}
input=$(cat)
conv=""
if [[ "$input" =~ \"(conversationId|conversation_id)\"[[:space:]]*:[[:space:]]*\"([^\"]+)\" ]]; then
  conv="${BASH_REMATCH[2]}"
fi
[[ "$conv" =~ ^[A-Za-z0-9._-]+$ ]] || deny
[[ "$conv" != "." && "$conv" != ".." ]] || deny
args_part="$input"
if [[ "$input" == *'"args"'* ]]; then
  args_part="${input#*\"args\"}"
fi
path=""
if [[ "$args_part" =~ \"(file_path|filePath|path|AbsolutePath|TargetFile|uri)\"[[:space:]]*:[[:space:]]*\"(([^\"\\]|\\.)*)\" ]]; then
  path="${BASH_REMATCH[2]}"
fi
[ -n "$path" ] || deny
path="${path//\\\///}"
[[ "$path" != *\\* ]] || deny
path="${path#file://}"
[ -n "$path" ] || deny
script_dir=$(cd -P "$(dirname -- "$0")" 2>/dev/null && pwd -P) || deny
brain_real=$(cd -P "$script_dir/../antigravity-cli/brain" 2>/dev/null && pwd -P) || deny
dir_part=$(dirname -- "$path")
base_part=$(basename -- "$path")
[[ -n "$base_part" && "$base_part" != "." && "$base_part" != ".." ]] || deny
dir_real=$(cd -P "$dir_part" 2>/dev/null && pwd -P) || deny
target="$dir_real/$base_part"
[ ! -L "$target" ] || deny
[ -f "$target" ] || deny
case "$dir_real/" in
  "$brain_real/$conv/"*) printf '{"decision":"allow"}\n' ;;
  *) deny ;;
esac
|}
;;

(* A lean agent for one-shot completions (titles, names, drafts): no tools,
   none of agy's default components or customizations, so its system prompt
   is the same short text on every call, which the prompt cache keeps. *)
let complete_agent_name = "prigh-complete"

let complete_agent_md =
  {|---
name: prigh-complete
description: Prigh one-shot text completions
mainAgent: true
excludeDefaultComponents: true
inheritCustomizations: false
tools: []
---
You write short texts for prigh (session titles, subagent names, message drafts). Follow the instructions in each request and reply with the text alone, as plain text. You have no tools.
|}
;;

(* The agy agent a wrapper runs: its definition, the files beside it in the
   [config] directory, and its flags. *)
module Profile = struct
  module File = struct
    type t =
      { path : string (** under its config directory *)
      ; content : string
      ; executable : bool
      }
  end

  type t =
    { name : string
    ; md : string
    ; files : File.t list
    ; flags : string list
    }

  let common_flags name =
    [ "--agent"
    ; name
    ; "--include-default-customizations=false"
    ; "--disable-telemetry"
    ]
  ;;

  let backend =
    { name = backend_agent_name
    ; md = backend_agent_md
    ; files =
        [ { path = "hooks.json"
          ; content = backend_hooks_json
          ; executable = false
          }
        ; { path = "guard-read.sh"
          ; content = backend_guard_read_sh
          ; executable = true
          }
        ]
    ; flags =
        common_flags backend_agent_name @ [ "--dangerously-skip-permissions" ]
    }
  ;;

  let complete =
    { name = complete_agent_name
    ; md = complete_agent_md
    ; files = []
    ; flags = common_flags complete_agent_name
    }
  ;;
end

(* Runs agy as [profile]'s agent in a private [--gemini-dir] (as [wrapper]
   does) and an empty working directory, on prigh's token when one is
   handed, else on agy's own login. *)
let agent_wrapper (profile : Profile.t) =
  let heredoc ~path content =
    sprintf
      "cat >\"$d/config/%s\" <<'PRIGH_AGY_FILE_EOF'\n%sPRIGH_AGY_FILE_EOF\n"
      path
      content
  in
  let files =
    String.concat
      ((heredoc ~path:("agents/" ^ profile.name ^ ".md") profile.md
        :: List.map profile.files ~f:(fun { path; content; executable = _ } ->
          heredoc ~path content))
       @ List.filter_map profile.files ~f:(fun { path; executable; _ } ->
         Option.some_if executable (sprintf "chmod 700 \"$d/config/%s\"\n" path))
      )
  in
  let flags = String.concat ~sep:" " profile.flags in
  sprintf
    {|set -u
m=$(umask)
umask 077
base=${XDG_RUNTIME_DIR:-${TMPDIR:-/tmp}}
{ [ -d "$base" ] && [ -w "$base" ]; } || base=/tmp
for old in "$base"/prigh-agy.*; do
  [ -d "$old" ] && [ -O "$old" ] || continue
  pid=${old#"$base"/prigh-agy.}
  pid=${pid%%.*}
  kill -0 "$pid" 2>/dev/null || rm -rf "$old"
done
d=$(mktemp -d "$base/prigh-agy.$$.XXXXXX") || exit 1
trap 'rm -rf "$d"' EXIT
g=$HOME/.gemini
mkdir -p "$g/antigravity-cli/conversations" "$g/antigravity-cli/brain" "$g/antigravity-cli/implicit" "$g/antigravity-cli/log" "$d/antigravity-cli" "$d/config/agents" "$d/cwd"
%suse_token=0
if [ -n "${PRIGH_AGY_TOKEN_FD:-}" ] || [ -n "${PRIGH_AGY_TOKEN:-}" ]; then
  use_token=1
fi
for f in "$g/antigravity-cli"/* "$g/antigravity-cli"/.[!.]*; do
  { [ -e "$f" ] || [ -L "$f" ]; } || continue
  if [ "$use_token" = 1 ]; then
    case ${f##*/} in
      antigravity-oauth-token*) continue ;;
    esac
  fi
  ln -s "$f" "$d/antigravity-cli/"
done
if [ "$use_token" = 1 ]; then
  t=$d/antigravity-cli/antigravity-oauth-token
  if [ -n "${PRIGH_AGY_TOKEN_FD:-}" ]; then
    cat <&"$PRIGH_AGY_TOKEN_FD" >"$t"
    eval "exec $PRIGH_AGY_TOKEN_FD<&-"
    unset PRIGH_AGY_TOKEN_FD
  else
    printf '%%s\n' "${PRIGH_AGY_TOKEN:-}" >"$t"
  fi
  unset PRIGH_AGY_TOKEN
fi
umask "$m"
cd "$d/cwd" || exit 1
if [ "$use_token" = 1 ]; then
  DBUS_SESSION_BUS_ADDRESS=unix:path=/nonexistent/prigh-agy "$@" %s --gemini-dir "$d" <&0 &
else
  "$@" %s --gemini-dir "$d" <&0 &
fi
c=$!
trap 'kill -TERM "$c" 2>/dev/null' TERM HUP INT
wait "$c"
s=$?
while kill -0 "$c" 2>/dev/null; do wait "$c"; s=$?; done
exit "$s"|}
    files
    flags
    flags
;;

let backend_wrapper = agent_wrapper Profile.backend
let complete_wrapper = agent_wrapper Profile.complete

module Launch = struct
  type t =
    { argv : string list
    ; env_set : (string * string) list
    ; env_unset : string list
    ; secret : Adapter.Launch.Secret.t option
    }
end

let usable ~refused (resolved : Provider_auth.Resolved.t) =
  match refused, resolved.expires_ms with
  | Some refused, _ when String.equal refused resolved.token ->
    Error "prigh has no newer token than the one refused"
  | _, None -> Error "the login has no expiry, so it is not a Google login"
  | (Some _ | None), Some expires_ms -> Ok (resolved, expires_ms)
;;

let fetch credential ~refused =
  Result.bind
    (Cli_credential.fetch credential ?refused ~valid_for_ms ()
     |> Result.map_error ~f:Error.to_string_hum)
    ~f:(usable ~refused)
;;

(* [argv] on [resolved]'s token, handed in a secret. *)
let on_token ~argv (resolved, expires_ms) : Launch.t =
  { argv
  ; env_set = []
  ; env_unset = competing
  ; secret =
      Some
        (Adapter.Launch.Secret.of_login
           ~fd_env
           ~env:token_env
           ~encode:(fun login ->
             Oauth_antigravity.agy_token_document
               ~access:(Login_token.token login)
               ~expires_ms)
           (Login_token.create resolved ~renew_within_ms:margin_ms))
  }
;;

let own_login ~argv : Launch.t =
  { argv; env_set = []; env_unset = []; secret = None }
;;

let in_wrapper wrapper ~command = [ "bash"; "-c"; wrapper; "agy" ] @ command

let launch credential ~refused ~command =
  match fetch credential ~refused with
  | Error _ -> own_login ~argv:command
  | Ok token -> on_token ~argv:(in_wrapper wrapper ~command) token
;;

let launch_backend ~credential ~refused ~command =
  let argv = in_wrapper backend_wrapper ~command in
  match Option.bind credential ~f:(fun c -> Result.ok (fetch c ~refused)) with
  | None -> own_login ~argv
  | Some token -> on_token ~argv token
;;

let launch_complete ~on_backend ~credential ~refused ~command =
  let argv = in_wrapper complete_wrapper ~command in
  match Option.bind credential ~f:(fun c -> Result.ok (fetch c ~refused)) with
  | Some token -> Some (on_token ~argv token)
  | None when on_backend -> Some (own_login ~argv)
  | None -> None
;;

let own = "this session runs on agy's own login on its tool host"

let of_process credential ~refused ~token =
  match token with
  | Some token -> Ok { credential; token }
  | None ->
    let label = Cli_credential.label credential in
    let why =
      match Cli_credential.last credential with
      | None -> None
      | Some (Error e) -> Some (Error.to_string_hum e)
      | Some (Ok resolved) ->
        (match usable ~refused resolved with
         | Error why -> Some why
         | Ok _ -> Some "its process was not handed it")
    in
    (match why with
     | None ->
       Error
         (sprintf "prigh's Antigravity login %S was not asked: %s" label own)
     | Some why ->
       Error
         (sprintf
            "prigh's Antigravity login %S has no token for agy (%s): %s (agy \
             acp --login there)."
            label
            why
            own))
;;

let credential t = t.credential
let token t = Login_token.token t.token
let expiring t ~now_ms = Login_token.expires_soon t.token ~now_ms
let expired t ~now_ms = Login_token.expired t.token ~now_ms
let refuse t = Login_token.refuse t.token
let lose t = Login_token.lose t.token
let loss t = Login_token.loss t.token

let refused_hint t =
  sprintf
    "Google refused prigh's Antigravity login %S: prigh refreshes it and \
     restarts agy on your next message (/login google-antigravity if it is \
     refused again)"
    (Cli_credential.label t.credential)
;;

let lost_hint t =
  sprintf
    "agy lost the use of prigh's Antigravity login %S (its token expired, or \
     its models with it): prigh restarts agy on a fresh token on your next \
     message"
    (Cli_credential.label t.credential)
;;

module For_testing = struct
  let wrapper = wrapper
  let backend_wrapper = backend_wrapper
  let complete_wrapper = complete_wrapper
  let backend_agent_name = backend_agent_name
  let complete_agent_md = complete_agent_md
  let backend_guard_read_sh = backend_guard_read_sh
end
