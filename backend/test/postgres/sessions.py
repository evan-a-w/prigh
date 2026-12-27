"""Opt-in PostgreSQL session integration test. See README.md."""

import json
import os
from contextlib import contextmanager
from pathlib import Path
import signal
import subprocess
import tempfile
import time

BACKEND = Path(__file__).resolve().parents[2]
BUILD = BACKEND / "_build/default"


def equal(actual, expected, label):
    if actual != expected:
        raise AssertionError(f"{label}: expected {expected!r}, got {actual!r}")


@contextmanager
def postgres(root, env):
    data = root / "data"
    socket = root / "socket"
    socket.mkdir(mode=0o700)
    config = root / "conninfo"
    conninfo = f"host={socket} port=5432 dbname=postgres user=postgres connect_timeout=2"
    config.write_text(conninfo + "\n")
    subprocess.run(
        ["initdb", "-D", data, "-U", "postgres", "--no-locale", "-E", "UTF8",
         "--auth-local=trust", "--auth-host=reject", "--no-sync"],
        env=env, check=True, stdout=subprocess.DEVNULL,
    )
    ctl = ["pg_ctl", "-D", data, "-w", "-t", "30"]
    options = f"-h '' -k {socket} -p 5432 -B 8MB -N 12 -F"
    log = root / "postgres.log"

    def query(sql):
        rows = subprocess.check_output(
            ["psql", "-XAtw", "-d", conninfo, "-c", sql],
            env=env, text=True,
        )
        return sorted(rows.splitlines())

    try:
        subprocess.run(ctl + ["-l", log, "-o", options, "start"], env=env, check=True)
        yield config, query
    except Exception:
        if log.exists():
            print(log.read_text())
        raise
    finally:
        if (data / "postmaster.pid").exists():
            subprocess.run(ctl + ["-m", "fast", "stop"], env=env, check=True)


@contextmanager
def server(home, env, config=None):
    if config:
        env = dict(env, PRIGH_POSTGRES_FILE=str(config))
    proc = subprocess.Popen(
        [BUILD / "bin/main.exe", "serve", "-faux", "-stdio", "-cwd", home],
        cwd=home, env=env, stdin=subprocess.PIPE, stdout=subprocess.PIPE, text=True,
    )
    seq = 0

    def call(method, **params):
        nonlocal seq
        seq += 1
        request = {"id": str(seq), "method": method, "params": params}
        signal.alarm(30)
        try:
            print(json.dumps(request), file=proc.stdin, flush=True)
            for line in proc.stdout:
                msg = json.loads(line)
                if msg["type"] != "response":
                    continue
                equal(msg["id"], request["id"], method)
                if not msg["ok"]:
                    raise RuntimeError(f"{method}: {msg['error']}")
                return msg["result"]
            raise RuntimeError(f"backend closed stdout during {method}")
        finally:
            signal.alarm(0)

    try:
        call("hello")
        yield call
    finally:
        proc.stdin.close()
        try:
            proc.wait(timeout=10)
        except subprocess.TimeoutExpired:
            proc.kill()
            proc.wait()
            raise
        finally:
            proc.stdout.close()
    equal(proc.returncode, 0, "backend exit")


def save(call, prompt):
    state = call("new_session")["state"]
    call("prompt", text=prompt)
    deadline = time.monotonic() + 15
    while time.monotonic() < deadline:
        current = call("get_state")
        if not current["running"] and current["message_count"] == 2:
            equal(Path(state["session_path"]).is_file(), True, "saved JSONL")
            return state["session_id"]
        time.sleep(0.02)
    raise TimeoutError(f"faux reply missing for {prompt!r}")


def listed(call, *expected):
    rows = call("list_sessions")
    equal(sorted(row["id"] for row in rows), sorted(expected), "list_sessions")
    return {row["id"]: row for row in rows}


def switch(call, session):
    state = call("switch_session", path=session)["state"]
    equal(state["session_id"], session, "switch by ID")
    equal(state["message_count"], 2, "restored transcript")


def check_metadata(row):
    equal(row["name"], "Plan review", "renamed session")
    equal(row["pinned"], True, "pinned session")


def check_ids(query, *expected):
    ids = query("SELECT id FROM prigh_sessions_v1")
    equal(ids, sorted(expected), "PostgreSQL session IDs")


def check_search(call, first):
    hits = call("search_sessions", query="compaktion")["hits"]
    equal([hit["id"] for hit in hits], [first], "fuzzy transcript search")


def inline_test(env, config):
    selector = os.environ.get("PRIGH_TEST_PG_INLINE")
    if not selector or selector == "0":
        return
    if selector == "1":
        source = BACKEND / "test/test_session_search.ml"
        line = next(i for i, s in enumerate(source.read_bytes().splitlines(), 1)
                    if s.startswith(b'let%test_unit "PostgreSQL refresh'))
        selectors = [f"{source.name}:{line}"]
    else:
        selectors = [selector]
    runner = BUILD / "test/.prigh_test.inline-tests/inline-test-runner.exe"
    args = [runner, "inline-test-runner", "prigh_test", "-source-tree-root", "."]
    for name in selectors:
        args.extend(["-only-test", name])
    subprocess.run(
        args, cwd=BACKEND / "test", check=True, timeout=60,
        env=dict(env, PRIGH_TEST_PG_CONNINFO=config.read_text().strip(),
                 PRIGH_POSTGRES_FILE=str(config)),
    )


def exercise(root):
    home = root / "home"
    home.mkdir()
    env = {"HOME": str(home), "PATH": os.environ["PATH"], "TMPDIR": str(root)}
    with server(home, env) as call:
        first = save(call, "why does compaction lose the plan?")
        second = save(call, "kubernetes deployment")

    with postgres(root, env) as (config, query):
        with server(home, env, config) as call:
            rows = listed(call, first, second)
            check_ids(query, first, second)
            # Simulate an import outside the backend.
            path = Path(rows[second]["path"])
            imported = path.with_name("imported.jsonl")
            other = "deadbeefdeadbeef"
            imported.write_text(path.read_text().replace(second, other))
            listed(call, first, second, other)
            check_ids(query, first, second, other)
            imported.unlink()
            listed(call, first, second)
            check_ids(query, first, second)
            switch(call, first)
            call("set_session_name", name="Plan review")
            call("set_pinned", path=first, pinned=True)
            check_metadata(listed(call, first, second)[first])
            # A live session can hide a stale database summary in list_sessions.
            renamed = query("SELECT id FROM prigh_sessions_v1 "
                            "WHERE summary LIKE '%Plan review%' "
                            "AND summary LIKE '%(pinned true)%'")
            equal(renamed, [first], "renamed and pinned PostgreSQL summary")
            check_search(call, first)
            hits = call("search_sessions", query="kubernetes")["hits"]
            equal([hit["id"] for hit in hits], [second], "hit before deletion")

            third = save(call, "new session with PostgreSQL enabled")
            listed(call, first, second, third)
            check_ids(query, first, second, third)
            call("delete_session", path=second)
            remaining = listed(call, first, third)
            check_ids(query, first, third)
            check_search(call, first)
            hits = call("search_sessions", query="kubernetes")["hits"]
            equal(hits, [], "hit after deletion")
            paths = query("SELECT path FROM prigh_search_v1")
            equal(paths, sorted(row["path"] for row in remaining.values()),
                  "PostgreSQL search documents after deletion")
        inline_test(env, config)

    # Keep the same conninfo, now pointing at a stopped server.
    with server(home, env, config) as call:
        check_metadata(listed(call, first, third)[first])
        switch(call, first)
        check_search(call, first)
    print("PostgreSQL session integration passed")


def timeout(signum, frame):
    raise TimeoutError("backend RPC timed out")


if __name__ == "__main__":
    signal.signal(signal.SIGALRM, timeout)
    with tempfile.TemporaryDirectory(prefix="prigh-pg-", dir="/tmp") as tmp:
        exercise(Path(tmp))
