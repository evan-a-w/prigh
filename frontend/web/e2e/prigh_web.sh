#!/usr/bin/env bash
# Runs the browser e2e (prigh_web.mjs, which starts and restarts the backend,
# then temporary.mjs, temporary sessions and the new-session screen,
# then accounts.mjs, the account switcher on a backend with users, then
# reconnect.mjs, losing the connection on a phone, then reconnect_delivery.mjs,
# message delivery resilience across drops on desktop and phones, then paging.mjs, a long
# session loaded a page at a time, then resilience.mjs, a long session on a
# connection that cannot keep up, then stability.mjs, nothing redrawn or
# shifted that did not change, then themes.mjs, the themes and the user's
# preferences on the backend, then worktrees.mjs, the session card's worktrees and
# /worktree in a git repository, then worktrees_switch.mjs, a session's
# worktrees in its card again, with no frame without them, when the user
# comes back from another, then
# session_card.mjs, the session card beside the chat and a subagent's
# transcript in its place, then review.mjs, the review page and the
# file browser's diffs and comments, then remote.mjs, the page `prigh web
# -connect` serves for a backend elsewhere, then cli_signin.mjs, a program
# signing in through the browser past a sign-in proxy, then desktop.mjs, `prigh
# desktop` (the desktop app's process), then desktop_signin.mjs, `prigh desktop`
# signing in to a sign-in proxy in front of the backend's site, then steer.mjs, steering a
# background subagent from the composer, then subagent_paged.mjs, a
# subagent whose call is in a page not loaded, then trim.mjs, trimming the
# context before a message and undoing it, then filter.mjs, the transcript
# filter's button, menu and note, on a desktop and a phone, then
# search.mjs, the control centre (Ctrl+K) over sessions and settings, on a desktop
# and two phones, then session_links.mjs, links to sessions in a reply
# followed in place, in a new window, or to a toast, on a desktop and two
# phones, then
# viewer.mjs, the image viewer's fit, zoom and pan, then math.mjs,
# TeX math drawn by KaTeX in the themes and on a phone, then clipboard.mjs,
# copying without the Clipboard API (a plain http address), then
# field_menu.mjs, text fields' menu in the desktop app's browser window, then
# desktop_links.mjs, links to other sites handed to the desktop app there,
# then card.mjs, the
# session's card in the sidebar in each state, then status.mjs, the six
# status styles and the floating chrome, then mobile.mjs, phones by touch
# and as an installed PWA, then review_phone.mjs, reviewing a realistic
# change on phones (hanging indent, changed words, the dock, the comment
# sheet), then terminal_keys.mjs, the terminal's extra keys on
# phones, then pwa.mjs, then
# compaction.mjs, the settings page's Compaction section, then
# sessions_settings.mjs, the Sessions section's Archive after, then
# sidebar_select.mjs, selecting sessions with Ctrl/Shift clicks and the
# Archive row's menu, then new_sessions.mjs, the
# New sessions section's defaults and a new session that starts with them,
# then memory.mjs,
# its Memory section, on a desktop and phones, then usage.mjs, its Usage
# section with a fake of the providers' usage endpoints, likewise, then
# user_info.mjs, its About
# you section, likewise, then custom_instructions.mjs, its Custom
# instructions section, likewise, then mcp_settings.mjs, its MCP servers
# section with a small MCP server (fake_mcp.mjs), likewise, then
# mcp_oauth.mjs, signing in to a remote MCP server with OAuth from there
# (a fake server and authorization server in the script), then images.mjs,
# images too large for the model and image files, on a desktop and two
# phones, then pasted.mjs, long pastes as chips (sent whole, folded in
# the transcript) on a desktop and two phones, then computer.mjs, the computer tool's cards and the strip while
# the agent drives the screen, its consent dialog (allow, Stop, ask again,
# deny), on a desktop and two phones, then smart.mjs, smart approval mode:
# the mode, a call the approval model allows and one it leaves to the user,
# /permissions forgetting the calls it remembered, Settings → Models → Approvals, on a desktop and two phones, then ui.mjs,
# then chat.mjs, drafts and access controls on a backend with no tool host, on a desktop and
# phones, then quiet.mjs, the quiet transcript's runs of steps, on a desktop
# and two phones, then overscroll.mjs, the transcript's end while a reply
# streams and the user scrolls on past it, on a desktop and two phones, then
# editor.mjs, the editor mode, on a desktop and two
# phones, then engines.mjs, the composer engine with stand-ins for the
# Codex and Claude Code CLIs (prigh fake-cli), on a desktop and two phones,
# then smoke.mjs, ./test's suite: the main flows once each) in each browser and diffs the output with ENGINE.expected (chromium.expected,
# firefox.expected, webkit.expected). The scripts all run at once (JOBS at a
# time, default: the number of CPUs, fewer if the memory available would not
# hold them; and on Linux none starts while less than MEM_PER_JOB is
# available, unless none is running), each with its own backend, browser and
# directory;
# their outputs are joined in the order above. Needs node,
# PLAYWRIGHT_MODULE (the playwright package's index.mjs) and
# PLAYWRIGHT_BROWSERS_PATH (and, for WebKit on Linux without a system GL
# driver, __EGL_VENDOR_LIBRARY_DIRS pointing at Mesa's egl_vendor.d), tmux (on the PATH or $PRIGH_TMUX) for the
# terminal panel, plus:
#   PRIGH_BACKEND        the backend binary (default: the dune build)
#   PRIGH_WEB_ROOT       the built site (default: the dune build)
#   PRIGH_E2E_SHELL      the terminal panel's shell, an interactive bash
#                        (default: bash on the PATH)
#   ENGINES              browsers to run (default: chromium firefox webkit)
#   SCRIPTS              which scripts to run (default: all); their output is
#                        printed, not diffed against ENGINE.expected
#   SUITE                full (default: every script, each at every size)
#                        or core (./test's: smoke.mjs alone, diffed with
#                        ENGINE.core.expected)
#   SHOTS                a directory to save screenshots of each step in
#   JOBS                 how many scripts run at once (at most)
#   MEM_PER_JOB          MiB a script (backend, browser, node) may need (default 1536)
#   SCRIPT_TIMEOUT       seconds a script may take (default 300)
#   TIMES=1              print how long each script took
#   UPDATE=1             rewrite ENGINE.expected instead of diffing
set -euo pipefail
here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
export PRIGH_BACKEND="${PRIGH_BACKEND:-$here/../../../backend/_build/default/bin/main.exe}"
export SITE="${PRIGH_WEB_ROOT:-$here/../../_build/default/web/bin/site}"
export TOKEN='sekrit&x=y'
# The scripts' Playwright: the real one with service workers blocked by
# default (playwright.mjs).
if [ -z "${PRIGH_E2E_PLAYWRIGHT:-}" ]; then
	export PRIGH_E2E_PLAYWRIGHT="$PLAYWRIGHT_MODULE"
	export PLAYWRIGHT_MODULE="$here/playwright.mjs"
fi
# The backends' own host by a fixed name, the one ENGINE.expected was
# recorded with (the build host's): the pages show it, and its length moves
# the host chip.
export PRIGH_HOST_NAME=server-laptop
# The terminal panel's shell needs readline (↑ recalls, Tab completes):
# /bin/sh may have none (dash, or a non-interactive bash in the Nix sandbox).
PRIGH_E2E_SHELL="${PRIGH_E2E_SHELL:-$(command -v bash || true)}"
export PRIGH_E2E_SHELL
tmp="$(mktemp -d)"
# The terminal panels' tmux servers outlive the backends that started them,
# and one can start while a script ends: every one left goes with the run.
kill_tmux_servers() {
	find "$1" -type s -path '*/tmux-*/*' 2>/dev/null | while read -r socket; do
		"${PRIGH_TMUX:-tmux}" -S "$socket" kill-server 2>/dev/null || true
	done
}
cleanup() {
	status=$?
	kill_tmux_servers "$tmp"
	rm -rf "$tmp"
	exit "$status"
}
trap cleanup EXIT
test -x "$PRIGH_BACKEND" || { echo "no backend at $PRIGH_BACKEND: build it (cd backend && dune build)" >&2; exit 1; }
test -f "$SITE/main.bc.js" || { echo "no site at $SITE: build it (cd frontend && dune build ./web/bin/site)" >&2; exit 1; }
if [ -n "${SHOTS:-}" ]; then mkdir -p "$SHOTS"; fi

scripts="prigh_web temporary accounts sharing reconnect reconnect_delivery paging resilience:slow resilience:drops stability themes worktrees worktrees_switch session_card review review_git remote cli_signin desktop desktop_signin steer subagent_paged trim filter search session_links viewer math clipboard field_menu desktop_links card status mobile review_phone terminal_keys long_press pwa compaction sessions_settings sidebar_select new_sessions memory usage user_info custom_instructions mcp_settings mcp_oauth images:desktop images:phone images:small pasted:desktop pasted:phone pasted:small computer:desktop computer:phone computer:small smart:desktop smart:phone smart:small ui chat quiet:desktop quiet:phone quiet:small overscroll:desktop overscroll:phone overscroll:small editor:desktop editor:phone editor:small engines:desktop engines:phone engines:small engines:opus-phone smoke"
# The core suite, ./test's: smoke.mjs alone, what only a real browser
# catches on the main flows, in one script with three page loads. ./test
# --full runs every script.
core="smoke"
suite="${SUITE:-full}"
case "$suite" in
core)
	scripts="$core"
	expected_suffix=.core.expected
	;;
full) expected_suffix=.expected ;;
*)
	echo "SUITE is core or full, not $suite" >&2
	exit 2
	;;
esac
export SUITE="$suite"
scripts="${SCRIPTS:-$scripts}"
engines="${ENGINES:-chromium firefox webkit}"
jobs="${JOBS:-$(nproc)}"
# Measured peaks (PSS of the script, its backend and browser): 1.2 to 1.7 GiB,
# about the same in each browser; they do not all peak at once.
mem_per_job="${MEM_PER_JOB:-1536}"
# MiB the kernel says can be had without swapping; empty where there is no
# /proc/meminfo (macOS: JOBS alone limits it there).
mem_available() {
	awk '/^MemAvailable:/ { print int($2 / 1024) }' /proc/meminfo 2>/dev/null || true
}
# A browser grows for seconds after it starts, so what is available now does
# not count the scripts just started: cap the count up front, then check
# before each start for what else on the machine took memory meanwhile.
available="$(mem_available)"
if [ -n "$available" ]; then
	fits=$((available / mem_per_job))
	[ "$fits" -ge 1 ] || fits=1
	if [ "$fits" -lt "$jobs" ]; then
		echo "e2e: $fits scripts at a time, not $jobs: ${available} MiB available, ${mem_per_job} MiB each (JOBS, MEM_PER_JOB)" >&2
		jobs=$fits
	fi
fi
room_for_one() {
	local available
	available="$(mem_available)"
	[ -z "$available" ] || [ "$available" -ge "$mem_per_job" ]
}
run_one() {
	# script:part runs script.mjs ENGINE part
	local engine=$1 script=$2 start=$EPOCHREALTIME status=0
	local file=${script%%:*} part=${script#*:}
	[ "$part" != "$script" ] || part=""
	mkdir -p "$tmp/$engine/$script"
	# A script that hangs fails, with what it printed, instead of hanging the run.
	TEST_DIR="$tmp/$engine/$script" timeout -k 10 "${SCRIPT_TIMEOUT:-300}" \
		node "$here/$file.mjs" "$engine" $part \
		>"$tmp/$engine-$script.out" 2>"$tmp/$engine-$script.err" || status=$?
	kill_tmux_servers "$tmp/$engine/$script"
	if [ -n "${TIMES:-}" ]; then
		printf '%-9s %-11s %6.1fs\n' "$engine" "$script" "$(awk "BEGIN { print $EPOCHREALTIME - $start }")" >&2
	fi
	echo "$status" >"$tmp/$engine-$script.status"
}
for engine in $engines; do
	for script in $scripts; do
		while running="$(jobs -rp | wc -l)" && [ "$running" -gt 0 ] &&
			{ [ "$running" -ge "$jobs" ] || ! room_for_one; }; do
			wait -n || true
		done
		run_one "$engine" "$script" &
	done
done
wait
failed=""
for engine in $engines; do
	: >"$tmp/$engine.actual"
	ok=1
	for script in $scripts; do
		cat "$tmp/$engine-$script.out" >>"$tmp/$engine.actual"
		if [ "$(cat "$tmp/$engine-$script.status")" != 0 ]; then
			failed="$failed $engine/$script"
			ok=""
			echo "--- $engine $script failed (status $(cat "$tmp/$engine-$script.status")); its output and stderr:" >&2
			tail -20 "$tmp/$engine-$script.out" >&2
			cat "$tmp/$engine-$script.err" >&2
		else
			sed -n "s|^e2e: |$engine $script: |p" "$tmp/$engine-$script.err" >&2
		fi
	done
	if [ -n "${SCRIPTS:-}" ]; then
		cat "$tmp/$engine.actual"
	elif [ "${UPDATE:-}" = 1 ] && [ -n "$ok" ]; then
		cp "$tmp/$engine.actual" "$here/$engine$expected_suffix"
		echo "updated $here/$engine$expected_suffix"
	else
		diff -u "$here/$engine$expected_suffix" "$tmp/$engine.actual" || failed="$failed $engine/diff"
	fi
done
if [ -n "$failed" ]; then
	echo "failed:$failed" >&2
	exit 1
fi
