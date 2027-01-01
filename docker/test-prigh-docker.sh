#!/usr/bin/env bash
# Runs docker/prigh-docker against fake roots, with its privileged steps
# printed instead of run (PRIGH_DOCKER_DRY_RUN), and compares the output with
# test-prigh-docker.expected. `-promote` accepts the new output.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
entry="$here/prigh-docker"
expected="$here/test-prigh-docker.expected"
work=$(mktemp -d "$here/../.prigh-docker-test.XXXXXX")
trap 'rm -rf "$work"' EXIT
r="$work/root"

# A fresh fake root: the image's accounts and skeleton, empty volumes.
fake_root() {
	rm -rf "$r"
	mkdir -p "$r/etc/skel" "$r/home" "$r/run"
	cat >"$r/etc/passwd" <<'EOF'
root:x:0:0:root:/root:/bin/bash
daemon:x:1:1:daemon:/usr/sbin:/usr/sbin/nologin
bin:x:2:2:bin:/bin:/usr/sbin/nologin
www-data:x:33:33:www-data:/var/www:/usr/sbin/nologin
_apt:x:42:65534::/nonexistent:/usr/sbin/nologin
nobody:x:65534:65534:nobody:/nonexistent:/usr/sbin/nologin
prigh:x:1000:1000::/home/prigh:/bin/bash
EOF
	cat >"$r/etc/group" <<'EOF'
root:x:0:
daemon:x:1:
staff:x:50:
users:x:100:
nogroup:x:65534:
prigh:x:1000:
EOF
	echo '# skeleton' >"$r/etc/skel/.bashrc"
	: >"$r/owners"
	nix_seed 1 aaaa-glibc-2.40 bbbb-nix-2.35 cccc-curl-8.9
}

# nix_seed ID PATH...: the image's Nix seed: store paths with some
# content, the first two of them GC roots.
nix_seed() {
	local s="$r/opt/nix-seed" id="$1" p
	shift
	rm -rf "$s"
	mkdir -p "$s/store"
	for p in "$@"; do
		mkdir -p "$s/store/$p/bin"
		echo "$p" >"$s/store/$p/bin/tool"
	done
	printf '/nix/store/%s\n' "$1" "$2" >"$s/roots"
	echo "seed-$id" >"$s/id"
	printf '%s\n' "$@" >"$s/registration"
}

# The /nix volume: store entries, valid paths (fake database), GC roots, stamp.
nix_volume() {
	local p
	echo "--- /nix/store"
	(cd "$r/nix/store" && find . -mindepth 1 -maxdepth 1 | sed 's|^\./||' | LC_ALL=C sort)
	files /nix/var/nix/db/valid
	echo "--- $(basename "$r/nix/var/nix/gcroots/prigh")/ GC roots"
	for p in "$r"/nix/var/nix/gcroots/prigh/*; do
		echo "${p##*/} -> $(readlink "$p")"
	done
	files /nix/var/prigh/seed
}

# owned PATH UID: PATH (created as a directory if missing) is owned by UID.
owned() {
	mkdir -p "$r$1"
	echo "$1 $2" >>"$r/owners"
}

section() {
	printf '\n=== %s\n' "$*"
}

# pd [VAR=VALUE]... [ARGS]: the entrypoint in a clean environment.
pd() {
	local vars=() out status
	while [[ ${1:-} =~ ^[A-Z_]+= ]]; do
		vars+=("$1")
		shift
	done
	echo "\$ ${vars[*]}${vars[*]:+ }prigh-docker $*"
	out=$(env -i PATH="$PATH" LANG=C.UTF-8 PRIGH_DOCKER_ROOT="$r" PRIGH_DOCKER_DRY_RUN=1 \
		"${vars[@]}" bash "$entry" "$@" 2>&1) && status=0 || status=$?
	printf '%s\n' "$out" | sed -e "s|$work|WORK|g" -e "s|${PATH//|/\\|}|\$PATH|g"
	[ "$status" = 0 ] || echo "[exit $status]"
}

files() {
	local f
	for f in "$@"; do
		echo "--- $f"
		sed -e "s|${PATH//|/\\|}|\$PATH|g" "$r$f"
	done
}

# Directories under /home with their mode and (fake) owner.
dirs() {
	local p owner
	echo "--- dirs (mode owner path)"
	while read -r p; do
		p="${p#"$r"}"
		owner=$(awk -v p="$p" '$1 == p { u = $2 } END { print (u == "" ? 0 : u) }' "$r/owners")
		printf '%s %s %s\n' "$(stat -c %a "$r$p")" "$owner" "$p"
	done < <(find "$r/home" -maxdepth 1 \( -type d -o -type l \) | sort)
}

run_tests() {
	section "fresh volumes: two users, alice a superuser, per-user and shared GitHub tokens"
	fake_root
	owned /home/prigh 1000
	pd PRIGH_TOKENS=" alice=tok-a , bob=tok-b" PRIGH_SUPERUSERS=alice PRIGH_GH_TOKENS=bob=gh-b \
		GH_TOKEN=gh-shared PRIGH_GIT_NAME="Ada L" PRIGH_GIT_EMAIL=ada@example.com PRIGH_ARGS="-model m"
	files /run/prigh/extrausers/passwd /run/prigh/extrausers/group /run/prigh/extrausers/shadow
	dirs
	nix_volume

	section "commands in the running container (docker compose exec)"
	pd users
	pd as alice env
	pd TERM=xterm as alice env
	pd GH_TOKEN=gh-shared PRIGH_GH_TOKENS=bob=gh-b as bob git push
	pd as prigh bash
	pd as root bash
	pd as mallory bash
	pd as alice
	pd PRIGH_DOCKER_UID=10001 as bob id
	pd PRIGH_DOCKER_UID=10001 as alice id
	pd ssh-key
	pd ssh-key bob
	pd login alice anthropic -method api_key
	pd login default openai
	pd login alice
	pd PRIGH_TOKENS=alice=tok-a tui
	pd PRIGH_MODE=web,server tui -session s1
	pd PRIGH_MODE=web tui
	pd tui -tools remote
	pd tui -tools local
	pd PRIGH_TOKEN=tok tui
	pd prigh sessions list
	pd PRIGH_DOCKER_UID=1000 prigh sessions list

	section "restart: tokens reordered, a new user, a removed user's home still there"
	owned /home/zed 10002
	pd PRIGH_TOKENS=carol=tok-c,bob=tok-b,alice=tok-a PRIGH_SUPERUSERS="alice, bob" PRIGH_MODE=server,web
	files /run/prigh/extrausers/group
	pd users

	section "Nix: restart with the same image, then an upgrade"
	pd PRIGH_TOKEN=tok
	nix_seed 2 dddd-glibc-2.41 bbbb-nix-2.35 eeee-openssl-3
	# An unreadable database must not commit the upgrade or drop old roots.
	mv "$r/nix/var/nix/db/valid" "$r/valid"
	mkdir "$r/nix/var/nix/db/valid"
	pd prigh sessions list | grep -Fxq '[exit 2]'
	grep -Fxq seed-1 "$r/nix/var/prigh/seed"
	test -L "$r/nix/var/nix/gcroots/prigh/aaaa-glibc-2.40"
	rmdir "$r/nix/var/nix/db/valid"
	mv "$r/valid" "$r/nix/var/nix/db/valid"
	rm -rf "$r/nix/store/dddd-glibc-2.41" "$r/nix/store/eeee-openssl-3"
	pd PRIGH_TOKEN=tok
	nix_volume

	section "Nix: a store path left unregistered (interrupted copy) is replaced"
	rm "$r/nix/var/prigh/seed"
	sed -i '/eeee-openssl-3/d' "$r/nix/var/nix/db/valid"
	echo partial >"$r/nix/store/eeee-openssl-3/bin/tool"
	mkdir "$r/nix/store/.prigh-seed-dddd-glibc-2.41"
	pd PRIGH_TOKEN=tok
	cat "$r/nix/store/eeee-openssl-3/bin/tool"
	nix_volume

	# A failure after validation, partway through creating the new links.
	nix_seed 3 bbbb-nix-2.35 eeee-openssl-3
	echo /nix/store/not-in-seed >>"$r/opt/nix-seed/roots"
	pd prigh sessions list | grep -Fxq '[exit 2]'
	grep -Fxq seed-2 "$r/nix/var/prigh/seed"
	test -L "$r/nix/var/nix/gcroots/prigh/dddd-glibc-2.41"
	test ! -e "$r/nix/var/nix/gcroots/prigh.new"
	test ! -e "$r/nix/var/prigh/seed.new"

	section "Nix: other commands seed a fresh volume first (docker compose run)"
	fake_root
	owned /home/prigh 1000
	pd prigh sessions list
	nix_volume
	pd prigh sessions list
	pd PRIGH_DOCKER_UID=1000 prigh sessions list

	section "volumes not writable: wait (without sleeping in a dry run), then say what to check"
	fake_root
	owned /home/prigh 1000
	mkdir -p "$r/nix"
	chmod a-w "$r/nix"
	pd PRIGH_TOKEN=tok PRIGH_VOLUME_WAIT=0
	pd PRIGH_TOKEN=tok PRIGH_VOLUME_WAIT=4s
	pd PRIGH_MODE=tui PRIGH_VOLUME_WAIT=0
	pd PRIGH_VOLUME_WAIT=0 prigh sessions list
	pd PRIGH_TOKEN=tok PRIGH_VOLUME_WAIT=soon
	chmod u+w "$r/nix"
	pd PRIGH_TOKEN=tok PRIGH_VOLUME_WAIT=0 | grep -E 'writable|mode='

	section "Nix garbage collection: limits sized from the volume, the schedule"
	fake_root
	owned /home/prigh 1000
	for kib in 8388608 209715200 2147483648; do
		echo "$kib" >"$r/fs-kib"
		pd PRIGH_TOKEN=tok PRIGH_MODE=web | grep garbage
		files /run/prigh/nix.conf
	done
	files /run/prigh/nix-gc/schedule /nix/var/prigh/last-scheduled-gc
	find "$r/run/prigh/nix-gc" -mindepth 1 -printf "%M %f\n" | LC_ALL=C sort -k2
	# A day later: the collection that is due runs 5 minutes after start.
	pd PRIGH_TOKEN=tok PRIGH_DOCKER_NOW=1700090000 PRIGH_NIX_GC_INTERVAL=12h PRIGH_NIX_GC_KEEP_DAYS=0 | grep -i 'garbage\|nix-gc'
	files /run/prigh/nix-gc/schedule
	pd PRIGH_TOKEN=tok PRIGH_NIX_GC_INTERVAL=0 PRIGH_NIX_GC_KEEP_DAYS=off | grep -i 'garbage\|nix-gc'
	files /run/prigh/nix-gc/schedule
	pd PRIGH_MODE=tui PRIGH_NIX_GC_INTERVAL=90m | grep -i 'garbage\|nix-gc'
	pd PRIGH_TOKEN=tok PRIGH_NIX_GC_INTERVAL=daily
	pd PRIGH_TOKEN=tok PRIGH_NIX_GC_INTERVAL=5
	pd PRIGH_TOKEN=tok PRIGH_NIX_GC_KEEP_DAYS=2w

	section "Nix garbage collection: PRIGH_NIX_MIN_FREE and PRIGH_NIX_MAX_FREE"
	fake_root
	owned /home/prigh 1000
	echo 109051904 >"$r/fs-kib" # 104 GiB
	pd PRIGH_TOKEN=tok | grep garbage
	files /run/prigh/nix.conf
	pd PRIGH_TOKEN=tok PRIGH_NIX_MIN_FREE=20% PRIGH_NIX_MAX_FREE=50% | grep garbage
	files /run/prigh/nix.conf
	pd PRIGH_TOKEN=tok PRIGH_NIX_MIN_FREE=10G PRIGH_NIX_MAX_FREE=40g | grep garbage
	pd PRIGH_TOKEN=tok PRIGH_NIX_MIN_FREE=1073741824 PRIGH_NIX_MAX_FREE=1t | grep garbage
	files /run/prigh/nix.conf
	pd PRIGH_TOKEN=tok PRIGH_NIX_MIN_FREE=512M PRIGH_NIX_MAX_FREE=2048000K | grep garbage
	# Only min-free set: max-free's default, or 2 GiB more if that is not more.
	pd PRIGH_TOKEN=tok PRIGH_NIX_MIN_FREE=5G | grep garbage
	pd PRIGH_TOKEN=tok PRIGH_NIX_MIN_FREE=40% | grep garbage
	pd PRIGH_TOKEN=tok PRIGH_NIX_MIN_FREE=0 | grep garbage
	files /run/prigh/nix.conf
	pd PRIGH_TOKEN=tok PRIGH_NIX_MIN_FREE=0 PRIGH_NIX_MAX_FREE=0 | grep garbage
	pd PRIGH_MODE=tui PRIGH_NIX_MIN_FREE=25% | grep garbage
	pd PRIGH_TOKEN=tok PRIGH_NIX_MIN_FREE=20GB
	pd PRIGH_TOKEN=tok PRIGH_NIX_MIN_FREE=1.5G
	pd PRIGH_TOKEN=tok PRIGH_NIX_MIN_FREE=-1
	pd PRIGH_TOKEN=tok PRIGH_NIX_MIN_FREE=101%
	pd PRIGH_TOKEN=tok PRIGH_NIX_MAX_FREE=lots
	pd PRIGH_TOKEN=tok PRIGH_NIX_MAX_FREE=99999999999T
	pd PRIGH_TOKEN=tok PRIGH_NIX_MIN_FREE=20G PRIGH_NIX_MAX_FREE=20G
	pd PRIGH_TOKEN=tok PRIGH_NIX_MAX_FREE=10%
	pd PRIGH_TOKEN=tok PRIGH_NIX_MIN_FREE=1G PRIGH_NIX_MAX_FREE=0
	pd PRIGH_NIX_MAX_FREE=1% nix-gc

	section "Nix garbage collection: the backend's requests, prigh-docker nix-gc"
	fake_root
	owned /home/prigh 1000
	pd PRIGH_TOKENS=alice=a,bob=b PRIGH_SUPERUSERS=alice >/dev/null
	# alice has a profile with three generations and a second one; bob an
	# old-style per-user profile; prigh none.
	mkdir -p "$r/home/alice/.local/state/nix/profiles" "$r/nix/var/nix/profiles/per-user/bob"
	for p in profile-1-link profile-2-link profile-3-link tools-1-link; do
		ln -s "/nix/store/x-$p" "$r/home/alice/.local/state/nix/profiles/$p"
	done
	ln -s profile-3-link "$r/home/alice/.local/state/nix/profiles/profile"
	ln -s tools-1-link "$r/home/alice/.local/state/nix/profiles/tools"
	ln -s profile-7-link "$r/nix/var/nix/profiles/per-user/bob/profile"
	cat >"$r/gc-output" <<'EOF'
removing profile version 1
removing profile version 2
finding garbage collector roots...
deleting '/nix/store/x-profile-1-link'
deleting '/nix/store/x-profile-2-link'
deleting unused links...
2 store paths deleted, 1.50 GiB freed
EOF
	pd nix-gc-request "gc 1a2b 14d alice"
	files /run/prigh/nix-gc/1a2b.log /run/prigh/nix-gc/1a2b.result /nix/var/prigh/last-gc /run/prigh/nix-gc/last-gc
	ls "$r/run/prigh/nix-gc"
	sed -i '/^removing profile version/d' "$r/gc-output"
	pd nix-gc-request "gc 3c4d keep alice"
	files /run/prigh/nix-gc/3c4d.log
	ls "$r/run/prigh/nix-gc"
	touch "$r/gc-fails"
	echo "error: cannot delete path: disk on fire" >"$r/gc-output"
	pd nix-gc-request "gc 5e6f all alice"
	files /run/prigh/nix-gc/5e6f.result /nix/var/prigh/last-gc
	rm "$r/gc-fails"
	echo "0 store paths deleted, 0.00 MiB freed" >"$r/gc-output"
	pd nix-gc-request "gc ../x keep alice"
	pd nix-gc-request "gc a1 keep alice; rm -rf /"
	pd nix-gc-request "gc a1 7 alice"
	pd nix-gc-request "rm -rf /"
	pd nix-gc-request ""
	pd PRIGH_NIX_GC_KEEP_DAYS=30 nix-gc
	pd nix-gc all
	pd nix-gc keep
	pd nix-gc forever
	pd PRIGH_DOCKER_UID=1000 nix-gc
	pd PRIGH_DOCKER_UID=1000 nix-gc-request "gc a1 keep alice"

	section "uids from existing directories"
	fake_root
	sed -i '$a svc:x:10000:10000::/:/bin/false' "$r/etc/passwd"
	owned /home/prigh 1000
	owned /home/alice 1000
	owned /home/carol 65534
	owned /home/dave 10003
	owned /home/erin 10003
	pd PRIGH_TOKENS=alice=a,bob=b,carol=c,dave=d,erin=e PRIGH_NO_BACKEND_HOST=1
	files /run/prigh/users
	dirs

	section "old layout: the volume was prigh's home; single PRIGH_TOKEN; web only"
	fake_root
	owned /home 1000
	mkdir -p "$r/home/.prigh/sessions" "$r/home/.config/prigh" "$r/home/.ssh"
	touch "$r/home/.bashrc" "$r/home/.config/prigh/auth.json" "$r/home/.ssh/id_ed25519"
	pd PRIGH_TOKEN=tok PRIGH_MODE=web
	(cd "$r/home" && find . | LC_ALL=C sort)
	dirs

	section "an old /workspace still bound: its directories are not used (nor their owners as uids), and the log says how to move them"
	fake_root
	owned /home/prigh 1000
	owned /workspace/bob 10007
	owned /workspace/proj 1000
	pd PRIGH_TOKENS=alice=a,bob=b
	owned /workspace/prigh 1000
	pd PRIGH_MODE=tui

	section "old layout and /home/prigh both present"
	fake_root
	owned /home/prigh 1000
	mkdir -p "$r/home/.config"
	pd PRIGH_TOKEN=tok

	section "web alone (tool hosts connect to it); the old mode names"
	fake_root
	owned /home/prigh 1000
	pd PRIGH_TOKEN=tok PRIGH_MODE=web
	pd PRIGH_TOKEN=tok PRIGH_MODE=prigh-web
	pd PRIGH_TOKEN=tok PRIGH_MODE=pi-web,web
	pd PRIGH_TOKEN=tok PRIGH_MODE=web healthcheck

	section "managed accounts without legacy tokens"
	fake_root
	owned /home/prigh 1000
	pd PRIGH_ACCOUNTS=1 PRIGH_MODE=web start
	files /run/prigh/extrausers/passwd

	section "no token: no auth, one tool host as default without a token"
	fake_root
	owned /home/prigh 1000
	pd PRIGH_ALLOW_NO_TOKEN=1 PRIGH_MODE=server PRIGH_SUPERUSERS=
	files /run/prigh/extrausers/passwd

	section "PRIGH_MODE=tui: single user, as prigh"
	fake_root
	owned /home/prigh 1000
	pd PRIGH_MODE=tui PRIGH_TUI_ARGS="-model m" PRIGH_GIT_EMAIL=me@example.com GH_TOKEN=gh
	pd PRIGH_MODE=tui PRIGH_CWD=/home/prigh/proj
	pd PRIGH_MODE=tui tui
	pd PRIGH_MODE=tui ssh-key
	pd PRIGH_MODE=tui login default anthropic
	pd PRIGH_MODE=tui login alice anthropic
	dirs

	# An image rebuilt with a different PRIGH_GID but the same PRIGH_UID.
	sed -i 's/^prigh:x:1000:1000:/prigh:x:1000:2000:/' "$r/etc/passwd"
	sed -i 's/^prigh:x:1000:/prigh:x:2000:/' "$r/etc/group"
	local launch
	launch=$(pd PRIGH_MODE=tui PRIGH_CWD=/home/prigh/new)
	grep -Fxq '+ chown 1000:2000 /home/prigh' <<<"$launch"
	if grep -Fq 'chown -R' <<<"$launch"; then return 1; fi
	grep -Fxq '+ chown 1000:2000 /home/prigh/new' <<<"$launch"
	grep -Fq 'exec setpriv --reuid=1000 --regid=2000 ' <<<"$launch"

	section "errors"
	fake_root
	pd users
	pd as alice id
	pd ssh-key
	pd PRIGH_DOCKER_UID=1000 PRIGH_TOKEN=tok
	pd
	pd PRIGH_TOKENS=root=a
	pd PRIGH_TOKENS=prigh=a
	pd PRIGH_TOKENS=nogroup=a
	pd PRIGH_TOKENS=1abc=a
	pd PRIGH_TOKENS=-x=a
	pd PRIGH_TOKENS=a.b=a
	pd PRIGH_TOKENS=abcdefghijabcdefghijabcdefghijabc=a
	pd PRIGH_TOKENS=alice=a,alice=b
	pd PRIGH_TOKENS=alice=a,secret-without-name
	pd PRIGH_TOKENS=alice=
	pd PRIGH_TOKENS=,
	pd PRIGH_TOKENS=alice=a PRIGH_SUPERUSERS=bob
	pd PRIGH_ALLOW_NO_TOKEN=1 PRIGH_SUPERUSERS=default
	pd PRIGH_TOKENS=alice=a PRIGH_GH_TOKENS=bob=gh
	pd PRIGH_TOKEN=tok PRIGH_MODE=tui,web
	pd PRIGH_TOKEN=tok PRIGH_MODE=bogus
	pd PRIGH_TOKEN=tok PRIGH_MODE=,
	ln -s /home/prigh "$r/home/default"
	pd PRIGH_TOKEN=tok

	fetch_tests
	agent_cli_tests
}

# A fake nix and nix-store for fetch-prigh.sh: they print what they are asked
# to do. The binary caches have the paths in $FAKE_CACHED; $FAKE_CORRUPT
# names a path whose download does not match its hash.
fake_nix() {
	mkdir -p "$work/bin"
	cat >"$work/bin/nix" <<'EOF'
#!/usr/bin/env bash
echo "+ nix $*" >&2
last=${*: -1}
case "$1 $2" in
eval\ --raw)
	name=${last##*#}
	printf '/nix/store/%s-%s' "${name%.outPath}" "${name%.outPath}" ;;
store\ verify) [[ " $FAKE_CACHED " == *" $last "* ]] ;;
path-info\ --store) printf '{"%s":{"narHash":"sha256-%s","narSize":3145728}}' "$last" "${last##*/}" ;;
store\ dump-path)
	if [ "$last" = "$FAKE_CORRUPT" ]; then echo garbage; else echo "${last##*/}"; fi ;;
hash\ file) echo "sha256-$(cat "$last")" ;;
build\ --dry-run)
	echo "these $(($# - 2)) derivations will be built:"
	for t in "${@:3}"; do echo "  /nix/store/drv-${t##*#}.drv"; done
	echo "these 500 paths will be fetched (3.0 GiB download, 10.1 GiB unpacked):" ;;
build\ --out-link) mkdir -p "$3" ;;
esac
EOF
	cat >"$work/bin/nix-store" <<'EOF'
#!/usr/bin/env bash
echo "+ nix-store $* <$(cat)" >&2
mkdir -p "$2"
EOF
	chmod +x "$work/bin/nix" "$work/bin/nix-store"
}

# fetch [VAR=VALUE]...: fetch-prigh.sh with the fake nix, then what it left in
# its output directory.
fetch() {
	local out status
	rm -rf "$work/out"
	echo "\$ $* fetch-prigh.sh"
	out=$(env -i PATH="$work/bin:$PATH" PRIGH_SRC=/src PRIGH_OUT="$work/out" \
		NIX_SUBSTITUTER="https://cache.example https://attic.example" "$@" \
		bash "$here/fetch-prigh.sh" 2>&1) && status=0 || status=$?
	printf '%s\n' "$out" | sed -e "s|$work|WORK|g"
	[ "$status" = 0 ] || echo "[exit $status]"
	echo "--- out: $(cd "$work/out" && echo *)"
}

fetch_tests() {
	fake_nix
	section "image build: the binary cache has backend and frontend"
	fetch FAKE_CACHED="/nix/store/backend-backend /nix/store/frontend-frontend"
	section "image build: the cache lacks the frontend"
	fetch FAKE_CACHED=/nix/store/backend-backend
	section "image build: REQUIRE_CACHED=1 and the cache lacks both"
	fetch REQUIRE_CACHED=1
	section "image build: no binary cache"
	fetch NIX_SUBSTITUTER=
	section "image build: a download that does not match its hash"
	fetch FAKE_CACHED=/nix/store/backend-backend FAKE_CORRUPT=/nix/store/backend-backend
}

# A fake nix and nix-store for fetch-agent-clis.sh: the flake's agentClis are
# codex and claude, each a store path in $work/store with its program.
fake_agent_nix() {
	mkdir -p "$work/abin" "$work/store"
	cat >"$work/abin/nix" <<'EOF'
#!/usr/bin/env bash
last=${*: -1}
case "$last" in
builtins.currentSystem) printf x86_64-linux ;;
*attrNames*) printf claude,codex ;;
*.meta.mainProgram) name=${last%.meta.mainProgram} && printf %s "${name##*.}" ;;
*)
	echo "+ nix $*" >&2
	name=${last##*.}
	p=$FAKE_STORE/$name-1.0
	mkdir -p "$p/bin"
	printf '#!/bin/sh\necho "%s 1.0"\n' "$name" >"$p/bin/$name"
	chmod +x "$p/bin/$name"
	echo "$p" ;;
esac
EOF
	cat >"$work/abin/nix-store" <<'EOF'
#!/usr/bin/env bash
echo "+ nix-store $*" >&2
for p in "${@:2}"; do echo "$p"; done
echo "$FAKE_STORE/glibc"
EOF
	chmod +x "$work/abin/nix" "$work/abin/nix-store"
	mkdir -p "$work/store/glibc"
}

# agents AGENT_CLIS: fetch-agent-clis.sh with the fake nix, then what it left.
agents() {
	local out status
	rm -rf "$work/agents"
	echo "\$ AGENT_CLIS=$1 fetch-agent-clis.sh"
	out=$(env -i PATH="$work/abin:$PATH" FAKE_STORE="$work/store" PRIGH_SRC=/deps \
		PRIGH_OUT="$work/agents" AGENT_CLIS="$1" bash "$here/fetch-agent-clis.sh" 2>&1) &&
		status=0 || status=$?
	printf '%s\n' "$out" | sed -e "s|$work|WORK|g"
	[ "$status" = 0 ] || echo "[exit $status]"
	echo "--- store: $(cd "$work/agents/store" && echo *)"
	echo "--- clis: $(sed -e "s|$work|WORK|g" "$work/agents/clis" | paste -sd ' ')"
	echo "--- roots: $(sed -e "s|$work|WORK|g" "$work/agents/roots" | paste -sd ' ')"
}

agent_cli_tests() {
	fake_agent_nix
	section "image build: agent CLIs"
	agents codex,claude
	agents ' claude '
	agents none
	agents codex,gemini
}

actual="$work/actual"
run_tests >"$actual"
if [ "${1:-}" = -promote ]; then
	cp "$actual" "$expected"
	echo "promoted $expected"
elif diff -u "$expected" "$actual"; then
	echo "ok"
else
	echo "FAILED: output differs from $expected (rerun with -promote to accept)" >&2
	exit 1
fi
