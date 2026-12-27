# PostgreSQL session integration

From the repository root, as a non-root user with the current backend
already built at `backend/_build/default/bin/main.exe`, run

```bash
nix shell --accept-flake-config --inputs-from . nixpkgs#postgresql nixpkgs#python3 -c python3 backend/test/postgres/sessions.py
```

This opt-in test uses a temporary home and `serve -faux` over stdio to
save two JSONL sessions. It starts a private PostgreSQL cluster with
`initdb` and `pg_ctl` under `/tmp`, listening only on a Unix socket.
The backend gets a temporary libpq conninfo file via `PRIGH_POSTGRES_FILE`.

The test checks imported IDs in `prigh_sessions_v1` after the first
`list_sessions`, switches by ID, renames and pins a session, searches
with a typo, and checks the stored summary and IDs. After deletion it
checks both search results and the documents in `prigh_search_v1`.
It then stops PostgreSQL and restarts the backend with the same conninfo
to check listing, switching and fuzzy search from files. The temporary
directory is removed on exit.

## Optional inline tests

With the `prigh_test` inline runner already built, run

```bash
PRIGH_TEST_PG_INLINE=1 nix shell --accept-flake-config --inputs-from . nixpkgs#postgresql nixpkgs#python3 -c python3 backend/test/postgres/sessions.py
```

This also tests cached search, concurrent updates and isolation across
namespaces in the temporary database. To select a specific test, replace
`1` with the runner's `file.ml:LINE` selector.
