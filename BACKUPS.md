# Daily and manual backups

`prigh serve` schedules the first backup for the next 03:00 UTC. In
prigh-web, superusers can open **Settings → Admin** to change the daily UTC
time, pause or resume, and refresh the last result and next run. This is
one schedule for the entire backend, even while acting as another user.
Single-user servers without superusers use the default. Standalone clients
and tool hosts do not run the scheduler.

**Back up now** takes a snapshot even while daily backups are paused.
It updates the last result without changing the schedule or any pending
retry. If a scheduled run falls due during the copy, it remains due.
If you disconnect, refresh the result before trying again. A copy already
under way can finish after the browser closes.

Manual and scheduled backups share the same seven snapshot slots.
Repeated manual backups can replace all seven earlier copies in one day.
Only one copy can run at a time. If a snapshot with the same Unix second
already exists, Prigh leaves it intact. Try again a second later.

The backend checks every 30 seconds while running. It saves the schedule
and result in `~/.prigh-backups/schedule`. On restart it catches up once
if overdue. A failed scheduled copy is retried after 15 minutes. A directory
lock serialises runs and schedule changes across processes sharing the home.
If settings are unreadable or the directory is unsafe, fix ownership,
permissions or the schedule before retrying. Snapshots also contain the
pre-run schedule.

## Where the data goes

Each `~/.prigh-backups/daily-<Unix seconds>` contains a private copy of
the following regular files under `home/`, at their original relative paths.
This includes the legacy/default home and each named home under
`.prigh/namespaces/<name>`, even if that user can no longer sign in.

- The server's `.prigh/artifacts/` includes all versions and sharing grants.
  Restore together with the matching account records. Backup space for
  these copies is additional to each user's live artifact quota.
- The server's `.prigh/accounts.json` contains password hashes, identity
  links and retired account records. Restore it together with its matching
  namespaces. Recheck administrator access and revocations before reopening
  sign-in. Pending account merges are excluded.
- `.prigh/sessions/` JSONL logs (including archived sessions and traces),
  matching session data directories (subagents and child sessions),
  `exports/` and `.automations-v1`.
- In `.prigh/`, the JSON files for config, prefs and shared prompt history,
  memory, custom_instructions, about_you, account-usage, discord-sessions,
  mcp, mcp-approvals and mcp-servers. Also user_info.md, AGENTS.md,
  CLAUDE.md, skills/, host-id, tui-connection.sexp and history.
- In `.config/prigh/`, the files `auth.json`, `openai-agent-host-id` and
  `antigravity-client.json`. A different legacy auth path (XDG or a
  single server’s `-auth-file`) and its sibling client files go under
  `external/` in the snapshot.

No project or worktree scan. File uploads go to the tool host's chosen
directory or the project's `.prigh/uploads/`. Unsent chat files are in RAM.
Content recorded in messages is included. Back up tool hosts, user project
homes, CLI state, arbitrary session paths outside the store, deployment
secrets (including user and host tokens), and external services separately.
Temporary ledgers, caches, lock files, PostgreSQL index identity and the
rebuildable PostgreSQL database are excluded. Reserve the listed Prigh
directories for Prigh data. Links, multiply linked files and special files
in selected data can prevent a backup. Use regular files there.

**These copies contain usable credentials and private conversations in
plaintext.** Keep the backend account isolated. Directories are private
(0700), files owner-only (0600, or 0700 for executables). Docker stores
`/home/prigh/.prigh-backups` on `prigh-home` mounted at `/home`. This survives
container replacement. Volume loss or access as the backend user affects
all copies. Replicate completed directories to encrypted off-host storage.

Allow room for seven full copies plus a new one and at least 512 MiB
free. Prigh checks free space before and during copying. Other writers
can still exhaust a shared disk. It compares file inventories before and
after copying, retrying changes, and syncs the staging tree before renaming
it. This checks file stability, without transactional guarantees across
independent writers. A busy store can defer a backup. Only after publication
does it prune older snapshots. Ignore `.pending` after interruption. The
next run clears it.

## Restore offline

1. Stop all writers, including other backends and clients using these files.
   Preserve the old home and schedule separately. Select a completed
   snapshot from before the incident. Inspect its date, users and logs.
2. As the backend account, prepare an **empty** replacement home on a
   private filesystem. For example, with `snapshot` set to the selected
   directory and `new_home` to an unused path, run

   ```sh
   umask 077
   mkdir -m 700 "$new_home" &&
     cp -a "$snapshot/home/." "$new_home/"
   ```

   Restore any `external/auth.json` to the original configured file and
   the other files in `external/` beside it. Preserve owner-only modes.
   Restoring `schedule` under a private `.prigh-backups/` also restores
   its overdue run.
3. Verify the session logs, namespace layout, settings, permissions and
   credentials in isolation. Review automations and potentially revoked
   credentials before reconnecting. Restore the deployment token mapping
   and project mounts separately. Keep just one active instance per home.
4. Put the restored home at the original path (Docker uses the backend's
   `/home/prigh`, leaving other users' homes intact). Start with an empty
   dedicated PostgreSQL database, or disable indexing until ready for
   reimport. Check session history for each user and the Admin schedule.
