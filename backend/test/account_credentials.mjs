// Standalone integration test. From the repo root after building the backend,
// run node backend/test/account_credentials.mjs (Node 22.4+).
import assert from "node:assert/strict";
import { spawn } from "node:child_process";
import { once } from "node:events";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { fileURLToPath } from "node:url";

const backend = fileURLToPath(new URL("../_build/default/bin/main.exe", import.meta.url));
const legacy = { user: "old", token: "legacy-login" };
const host = { user: "old", token: "legacy-host" };
const other = { user: "other", token: "unrelated-login" };
const account = { email: "new@example.test", password: "Synthetic-passphrase-27!" };
const oldAccount = { email: "old@example.test", password: "Original-passphrase-36!" };
const pair = { source: legacy.user, target: "new" };
const managedHome = await mkdtemp(join(tmpdir(), "prigh-managed-"));
const legacyHome = await mkdtemp(join(tmpdir(), "prigh-credentials-"));

async function serve(check, flags = [], managed = false) {
  const home = managed ? managedHome : legacyHome;
  // Keep the CLI configuration identical even after retiring the source.
  const server = spawn(backend, [
    "serve", "-web", "127.0.0.1:0", "-faux", "-cwd", home, "-no-backend-host",
    ...(managed ? ["-accounts"] : [
      "-tokens", `old=${legacy.token},other=${other.token}`,
      "-superusers", "old", "-host-tokens", `old=${host.token}`,
    ]), ...flags,
  ], {
    cwd: home,
    env: { PATH: process.env.PATH, HOME: home, PRIGH_HOME: home, TMPDIR: home },
    stdio: ["ignore", "ignore", "pipe"],
  });
  const closed = once(server, "close");
  const sockets = [];
  let log = "";
  try {
    const origin = await new Promise((resolve, reject) => {
      const timer = setTimeout(() => reject(new Error("Server startup timed out")), 15000);
      closed.then(() => reject(new Error(`Server stopped: ${log}`)), reject);
      server.stderr.on("data", chunk => {
        log += chunk;
        const match = log.match(/^prigh: prigh-web on (http:\/\/127\.0\.0\.1:\d+)\/?$/m);
        if (match) {
          clearTimeout(timer);
          resolve(match[1]);
        }
      });
      timer.unref();
    });

    async function auth(path, body) {
      const response = await fetch(`${origin}/auth/${path}`, {
        method: body ? "POST" : "GET",
        headers: { origin, "content-type": "application/json" },
        body: JSON.stringify(body),
        redirect: "error",
        signal: AbortSignal.timeout(10000),
      });
      return response.json();
    }

    async function login(credentials, admin) {
      const ws = new WebSocket(origin.replace("http:", "ws:") + "/ws");
      sockets.push(ws);
      await once(ws, "open", { signal: AbortSignal.timeout(5000) });
      let id = 0;
      function rpc(method, params = {}) {
        const request = ++id;
        return new Promise((resolve, reject) => {
          const timer = setTimeout(() => {
            ws.removeEventListener("message", receive);
            reject(new Error(`${method} timed out`));
          }, 10000);
          function receive(event) {
            const reply = JSON.parse(event.data);
            if (reply.id !== request) return;
            clearTimeout(timer);
            ws.removeEventListener("message", receive);
            if (reply.error) reject(new Error(`${method} rejected: ${JSON.stringify(reply.error)}`));
            else resolve(reply.result);
          }
          ws.addEventListener("message", receive);
          ws.send(JSON.stringify({ id: request, method, params }));
        });
      }
      const hello = await rpc("hello", credentials);
      assert.equal(hello.namespace, credentials.user);
      assert.equal(hello.superuser, admin);
      return rpc;
    }

    async function passwordLogin(admin) {
      const credentials = await auth("password", account);
      assert.equal(credentials.user, pair.target);
      assert.ok(credentials.token);
      return login(credentials, admin);
    }

    await check({ login, auth, passwordLogin });
  } finally {
    for (const ws of sockets) ws.close();
    server.kill();
    await closed;
    for (const { password } of [account, oldAccount]) {
      assert.ok(!log.includes(password), "Password appeared in server logs");
    }
  }
}

async function createSession(rpc, name) {
  const { state } = await rpc("new_session");
  await rpc("set_session_name", { name });
  return { id: state.session_id, name };
}

async function checkSessions(rpc, expected) {
  const sessions = await rpc("list_sessions");
  for (const { id, name } of expected) {
    assert.deepEqual(sessions.filter(s => s.id === id).map(s => s.name), [name]);
    const { state } = await rpc("switch_session", { path: id });
    assert.equal(state.session_id, id);
    assert.equal(state.session_name, name);
  }
}

let sourceSession, targetSession, otherSession;

async function queue({ login, auth, passwordLogin }) {
  assert.deepEqual(await auth("config"), { password: true, authentik: false, signup: false });
  assert.ok((await auth("register", { user: pair.target, ...account })).error);
  const admin = await login(legacy, true);
  const unrelated = await login(other, false);
  const restricted = await login(host, false);
  await assert.rejects(restricted("credentials_list"), /credentials_list rejected/);
  const create = { user: pair.target, ...account, create: true };
  await assert.rejects(unrelated("credentials_set", create), /credentials_set rejected/);
  assert.deepEqual(await admin("credentials_set", create), {});
  assert.ok((await auth("password", { ...account, password: "wrong" })).error);
  const target = await passwordLogin(false);
  await admin("credentials_set", { user: legacy.user, ...oldAccount, create: false });
  await login(await auth("password", oldAccount), true);

  sourceSession = await createSession(admin, "Original");
  targetSession = await createSession(target, "Destination");
  otherSession = await createSession(unrelated, "Unrelated");
  await admin("set_config", { config: { notify: "desktop" } });
  await target("set_config", { config: { notify: "off", archive_after_days: 19 } });
  const inventory = await admin("credentials_list");
  assert.equal(inventory.pull_enabled, false);
  assert.equal(inventory.pending, null);
  assert.deepEqual(inventory.accounts.find(a => a.user === pair.target), {
    user: pair.target, email: account.email, password: true, oidc: false,
    token: false, host_token: false, superuser: false,
  });

  const preview = await admin("credentials_preview", pair);
  assert.equal(preview.sessions, 1);
  assert.ok(preview.settings > 0);
  assert.equal(preview.transfer_admin, true);
  assert.equal(preview.confirmation, "MERGE old INTO new");
  assert.ok(preview.token);
  const merge = { ...pair, token: preview.token, confirmation: preview.confirmation, transfer_admin: true };
  for (const change of [{ token: "invalid" }, { confirmation: "MERGE" }, { transfer_admin: false }]) {
    await assert.rejects(admin("credentials_merge", { ...merge, ...change }), /credentials_merge rejected/);
    assert.equal((await admin("credentials_list")).pending, null);
  }
  await checkSessions(admin, [sourceSession]);
  await checkSessions(target, [targetSession]);
  assert.deepEqual(await admin("credentials_merge", merge), {});
  const stillActive = await login(legacy, true);
  assert.equal((await stillActive("credentials_list")).pending, merge.confirmation);
  assert.equal((await target("get_config")).notify, "off");
  assert.ok(!(await target("list_sessions")).some(s => s.id === sourceSession.id));
}

async function merged({ login, auth, passwordLogin }) {
  assert.ok((await auth("password", oldAccount)).error);
  await assert.rejects(login(legacy, true), /hello rejected/);
  await assert.rejects(login(host, false), /hello rejected/);
  const target = await passwordLogin(true);
  const { accounts, pending } = await target("credentials_list");
  assert.equal(pending, null);
  assert.deepEqual(accounts.map(a => a.user).sort(), ["new", "other"]);
  await checkSessions(target, [sourceSession, targetSession]);
  const config = await target("get_config");
  assert.equal(config.notify, "desktop");
  assert.equal(config.archive_after_days, 19);
  const unrelated = await login(other, false);
  await checkSessions(unrelated, [otherSession]);
  assert.ok(!(await unrelated("list_sessions")).some(s => s.id === sourceSession.id));
}

try {
  const first = { user: "first", ...account };
  const second = { user: "second", ...oldAccount };
  await serve(async ({ auth, login }) => {
    assert.equal((await auth("config")).signup, true);
    assert.ok((await auth("register", { ...first, password: "short" })).error);
    const results = await Promise.all([first, second].map(user => auth("register", user)));
    assert.equal(results.filter(r => r.token).length, 1);
    const winner = results.find(r => r.token);
    const admin = await login(winner, true);
    assert.equal((await admin("credentials_list")).accounts.length, 1);
    assert.equal((await auth("config")).signup, false);
    await admin("backup_status");
  }, [], true);
  await serve(async ({ auth, login }) => {
    assert.equal((await auth("config")).signup, false);
    const results = await Promise.all([account, oldAccount].map(user => auth("password", user)));
    await login(results.find(r => r.token), true);
  }, [], true);
  console.log("First registration grants one durable admin and closes signup");

  await serve(queue);
  await serve(merged);
  await serve(merged);
  console.log("Account provisioning and offline merge survived two restarts");

  const signup = { user: "guest", email: "guest@example.test", password: "Synthetic registration 47" };
  await serve(async ({ auth, login }) => {
    assert.equal((await auth("config")).signup, true);
    const registered = await auth("register", signup);
    assert.equal(registered.user, signup.user);
    await login(registered, false);
  }, ["-allow-signup"]);
  await serve(async ({ auth, login }) => {
    assert.equal((await auth("config")).signup, false);
    const { email, password } = signup;
    await login(await auth("password", { email, password }), false);
  });
  console.log("Opt-in registration works and disabling it preserves existing logins");
} finally {
  for (const home of [legacyHome, managedHome]) await rm(home, { recursive: true, force: true });
}
