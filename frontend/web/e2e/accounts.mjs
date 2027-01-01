// The account switcher against `prigh serve -tokens alice=a,bob=b
// -superusers alice`: signing in, adding a second account, switching between
// them (each sees its own sessions), acting as bob from alice and back,
// the Nix store in alice's Settings (with a stand-in nix and df: no real
// store is touched) and nowhere for bob, and signing one out. Run by
// prigh_web.sh after prigh_web.mjs; prints normalised snapshots (the
// expected output is in ENGINE.expected).
//
// Environment: PLAYWRIGHT_MODULE, PRIGH_BACKEND, SITE, TEST_DIR, and
// optionally SHOTS.
import { spawn } from "node:child_process";
import { chmodSync, mkdirSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { end } from "./end.mjs";
import { normalVerbosity } from "./verbose_prefs.mjs";

const { chromium, firefox, webkit } = await import(process.env.PLAYWRIGHT_MODULE);

const [engineName] = process.argv.slice(2);
const engine = { chromium, firefox, webkit }[engineName];
if (!engine) throw new Error("usage: accounts.mjs chromium|firefox|webkit");
const { PRIGH_BACKEND: backend, SITE: site } = process.env;
const dir = join(process.env.TEST_DIR, "accounts");
const home = join(dir, "home");
normalVerbosity(home);
const cwd = join(dir, "cwd");
mkdirSync(home, { recursive: true });
mkdirSync(cwd, { recursive: true });
writeFileSync(
  join(dir, "script.json"),
  // Every user's agent starts the script afresh.
  JSON.stringify([{ text: "noted" }]),
);

// What the backend runs for the Nix store, instead of the real ones.
const bin = join(dir, "bin");
mkdirSync(bin, { recursive: true });
const script = (name, body) => {
  writeFileSync(join(bin, name), `#!/bin/sh\n${body}`);
  chmodSync(join(bin, name), 0o755);
};
script("nix", `case "$1" in
path-info) printf '/nix/store/aaa-x\\t3221225472\\n/nix/store/bbb-y\\t1073741824\\n' ;;
store)
  echo "finding garbage collector roots..." >&2
  echo "deleting '/nix/store/aaa-x'" >&2
  sleep 1
  echo "deleting unused links..." >&2
  echo "1 store paths deleted, 3.00 GiB freed" >&2 ;;
esac
`);
script("df", `echo "Filesystem 1024-blocks Used Available Capacity Mounted on"
echo "/dev/x 104857600 73400320 31457280 70% /nix"
`);

const server = spawn(
  backend,
  ["serve", "-web", "127.0.0.1:0", "-web-root", site, "-faux-script", join(dir, "script.json"),
    "-tokens", "alice=a,bob=b", "-superusers", "alice", "-cwd", cwd],
  {
    env: {
      ...process.env, HOME: home, PRIGH_HOME: home, XDG_CONFIG_HOME: join(home, ".config"),
      PATH: `${bin}:${process.env.PATH}`,
    },
    stdio: ["ignore", "ignore", "pipe"],
  },
);
const url = await new Promise((resolve, reject) => {
  let err = "";
  server.stderr.on("data", data => {
    err += data;
    const m = err.match(/^prigh: prigh-web on (\S+)$/m);
    if (m) resolve(m[1]);
  });
  server.on("exit", code => reject(new Error(`backend exited (${code}):\n${err}`)));
});

const browser = await engine.launch({
  headless: true,
  args: engineName === "chromium" ? ["--no-sandbox", "--disable-dev-shm-usage", "--disable-gpu"] : [],
});
const page = await (await browser.newContext({ viewport: { width: 1280, height: 800 } })).newPage();
const errors = [];
page.on("console", message => {
  if (message.type() === "error" && !/favicon\.ico|interactive-widget|WebSocket/.test(message.text())) errors.push(`console: ${message.text()}`);
});
page.on("pageerror", error => errors.push(`page: ${error.message}`));

const clean = text => text
  .replace(/127\.0\.0\.1:\d+/g, "127.0.0.1:<PORT>")
  // Messages' times, and the day separator a run past midnight would add.
  .replace(/(Yesterday )?\b\d\d:\d\d\b/g, "<TIME>")
  .split("\n")
  .map(line => line.trim())
  .filter(line => line !== "" && line !== "Today")
  .join("\n");
const section = label => console.log(`=== ${engineName}: accounts: ${label} ===`);
let shot = 0;
const screenshot = async label => {
  if (!process.env.SHOTS) return;
  shot++;
  await page.screenshot({
    path: join(process.env.SHOTS, `${engineName}-accounts-${String(shot).padStart(2, "0")}-${label.replace(/\W+/g, "-")}.png`),
  });
};
const show = async (label, selector) => {
  section(label);
  console.log(clean(await page.locator(selector).first().innerText()));
  await page.waitForTimeout(200); // its fade in
  await screenshot(label);
};
const bodyHas = text => page.waitForFunction(t => document.body.innerText.includes(t), text);
const idle = () => page.waitForFunction(() => !document.querySelector(".streaming, .btn.stop"));
const send = async text => {
  await page.locator(".composer textarea").fill(text);
  await page.locator(".btn.send").click();
  await idle();
};
const signIn = async (user, password) => {
  await page.locator("#signin-form").waitFor();
  await page.fill("#user", user);
  await page.fill("#password", password);
  await page.click("#signin-form button[type=submit]");
  await page.locator(".account-button").waitFor();
};
const sessions = async () => {
  section("sessions");
  await page.locator(".sidebar .session").first().waitFor();
  console.log((await page.locator(".sidebar .session-title").allInnerTexts()).join("\n"));
};
const menu = async () => {
  await page.locator(".account-button").click();
  await page.locator(".account-menu").waitFor();
};
const choose = async text => {
  await page.locator(".account-menu .menu-item", { hasText: text }).click();
};

// Pair a real tool host directly with the account server, without a proxy.
async function pairHost(p, password) {
  const paste = !password;
  const hostHome = join(dir, paste ? "remote-host" : "local-host");
  mkdirSync(join(hostHome, ".prigh"), { recursive: true });
  if (paste) {
    // An explicit pairing must not silently use a saved login for someone else.
    const address = new URL("/ws", url).href.replace(/^http:/, "ws:");
    writeFileSync(join(hostHome, ".prigh", "tui-connection.sexp"),
      `((connect ${address})(user bob)(token b))\n`, { mode: 0o600 });
  }
  const proc = spawn(backend, [
    "tool-host", "-connect", url, "-name", "paired", "-cwd", cwd, ...(paste ? ["-code"] : []),
  ], {
    env: { HOME: hostHome, PRIGH_HOME: hostHome, PATH: process.env.PATH },
    stdio: ["pipe", "ignore", "pipe"],
  });
  let output = "";
  proc.stderr.on("data", chunk => { output += chunk; });
  const until = pattern => new Promise((resolve, reject) => {
    const timer = setTimeout(() => finish(null), 15000);
    const finish = match => {
      clearTimeout(timer);
      proc.stderr.off("data", check);
      proc.off("exit", stopped);
      if (match) resolve(match[0]);
      else reject(new Error("Host did not reach " + pattern));
    };
    const stopped = () => finish(null);
    const check = () => {
      const match = output.match(pattern);
      if (match) finish(match);
    };
    proc.on("exit", stopped);
    proc.stderr.on("data", check);
    check();
  });
  try {
    const link = await until(/http:\/\/\S+#cli-signin=\S+/);
    await p.goto(link);
    await p.locator("#cli-signin-allow").click();
    if (paste) {
      await p.locator("#authentik").tap();
    } else {
      await p.fill("#user", "carol@example.org");
      await p.fill("#password", password);
      await p.locator("#signin-form button[type=submit]").click();
    }
    const allow = p.locator("#cli-signin-allow");
    await allow.waitFor();
    const result = p.waitForResponse(r => r.url().endsWith("/cli-signin/grant"));
    await allow.click();
    const response = await result;
    if (!response.ok()) throw new Error("Host grant refused");
    if (paste) {
      // Loopback approval navigates away immediately, discarding the response body.
      const grant = await response.json();
      if (grant.cookie !== "" || !grant.host_token || grant.host_token === "a" ||
          grant.user !== "alice") throw new Error("Unexpected host grant");
      const code = p.locator("#cli-signin-code");
      await code.waitFor();
      if (process.env.SHOTS) await p.screenshot({ path: join(process.env.SHOTS, "host-pairing.png") });
      proc.stdin.write((await code.textContent()) + "\n");
    }
    await until(/connected to [^\n]+ as /);
  } finally {
    proc.kill();
  }
}

// Exercise the real inventory and preview without queueing a merge.
async function credentials(p, label) {
  await p.locator("[data-settings-tab=credentials]").click();
  const panel = p.locator(".credentials");
  const button = name => panel.getByRole("button", { name });
  const check = async step => {
    if (await panel.evaluate(el => el.scrollWidth > el.clientWidth + 1))
      throw new Error(`Credentials overflow at ${label} ${step}`);
    if (process.env.SHOTS) await p.screenshot({ path: join(process.env.SHOTS, `credentials-${label}-${step}.png`) });
  };
  await button(/alice/).waitFor();
  await check("accounts");
  await button(/alice/).click();
  await check("edit");
  await button("Merge into another account").click();
  await button(/bob/).click();
  const confirmation = panel.locator("#credential-confirm");
  await confirmation.fill("MERGE alice INTO bob");
  const queue = button("Queue merge");
  if (await queue.isEnabled()) throw new Error("Missing admin consent");
  await panel.getByRole("checkbox").check();
  await queue.click({ trial: true });
  await check("review");
  await confirmation.fill("MERGE bob INTO alice");
  await panel.locator("button:disabled", { hasText: "Queue merge" }).waitFor();
  await button("Cancel").click();
}

try {
  // Alice signs in and talks.
  await page.goto(url);
  await signIn("alice", "a");
  await send("I am alice");
  await bodyHas("noted");
  await sessions();
  await menu();
  await show("alice's menu", ".account-menu");

  // Adding bob keeps alice.
  await choose("Add account");
  await show("add an account", ".signin");
  await signIn("bob", "b");
  await send("I am bob");
  await bodyHas("noted");
  await sessions();
  // Bob is no superuser: no Nix store in Settings, and no /nix-gc.
  await page.locator(".settings-toggle").first().click();
  await page.locator(".settings-dialog").waitFor();
  if (await page.locator("[data-settings-tab=nix], [data-settings-tab=backups], [data-settings-tab=credentials]").count()) throw new Error("Admin exposed to Bob");
  section("bob's settings");
  console.log((await page.locator(".settings-tab").allInnerTexts()).join("\n"));
  await page.keyboard.press("Escape");
  await page.waitForSelector(".settings-dialog", { state: "detached" });
  // What the composer offers for [typed]: waits until its list offers [name]
  // or, when [gone] may be the answer, is gone (the earlier list may still be
  // on show).
  const offered = async (typed, name, { gone }) => {
    await page.locator(".composer textarea").fill(typed);
    await page.waitForFunction(([name, gone]) => {
      const list = document.getElementById("completion-list");
      return list === null ? gone : list.innerText.includes(name);
    }, [name, gone]);
    const labels = await page.locator("#completion-list .popup-label").allInnerTexts();
    console.log(`${typed} offers: ${labels.join(", ") || "nothing"}`);
  };
  section("bob's commands");
  await offered("/setus", "/setusr", { gone: false });
  await offered("/nix-g", "/nix-gc", { gone: true });
  await page.locator(".composer textarea").fill("/nix-gc");
  await page.locator(".composer textarea").press("Control+Enter");
  await bodyHas("Unknown command /nix-gc");
  await show("bob's /nix-gc", ".toast.error");
  await page.locator(".toast.error button").first().click();

  // One click back to alice, in her last session.
  await menu();
  await show("bob's menu", ".account-menu");
  await choose("alice");
  await page.locator(".account-button").waitFor();
  await bodyHas("I am alice");
  await sessions();

  // Alice's Settings show the Nix store; Collect shows how it went.
  const nixStore = async label => {
    section(label);
    console.log(clean(await page.locator(".settings-panel-nix").innerText())
      .replace(/\b\d{4}-\d\d-\d\d\b/g, "<DATE>")
      .replace(/ in \d+ s\b/g, " in <N> s"));
    await screenshot(label);
  };
  await page.locator(".settings-toggle").first().click();
  await page.locator(".settings-tab-backups").click();
  await page.locator('[role=presentation]').filter({ hasText: "Admin" }).locator(".settings-tab-nix").waitFor();
  const daily = page.getByLabel("Daily time (UTC)", { exact: true });
  if (await daily.inputValue() !== "03:00") throw new Error("Unexpected backup default");
  await daily.fill("04:15");
  await daily.blur();
  await page.locator(".backup-time", { hasText: "04:15 UTC" }).waitFor();
  const nextRun = await page.locator(".backup-time .setting-about").innerText();
  await page.getByRole("button", { name: "Back up now", exact: true }).click();
  await page.locator(".backup-status", { hasText: "Completed" }).waitFor();
  if (await daily.inputValue() !== "04:15" ||
      await page.locator(".backup-time .setting-about").innerText() !== nextRun)
    throw new Error("Manual backup changed the daily schedule");
  await screenshot("admin");
  await credentials(page, "desktop");
  if (engineName === "chromium") {
    for (const [width, height, standalone] of [[390, 844, false], [320, 640, false], [390, 844, true]]) {
      const context = await browser.newContext({ viewport: { width, height }, hasTouch: true, isMobile: true });
      try {
        const phone = await context.newPage();
        if (standalone) {
          await phone.addInitScript(() => {
            const match = window.matchMedia.bind(window);
            window.matchMedia = q => q === "(display-mode: standalone)" ? match("all") : match(q);
          });
          const cdp = await context.newCDPSession(phone);
          await cdp.send("Emulation.setSafeAreaInsetsOverride", { insets: { top: 47, bottom: 34, left: 0, right: 0 } });
        }
        // Simulate the optional OIDC provider and its returned fixture grant.
        await phone.route("**/auth/config", r => r.fulfill({ json: { password: true, authentik: true, signup: false } }));
        await phone.route("**/auth/authentik/start", r => r.fulfill({ status: 302, headers: { location: "/?authentik=finish" } }));
        await phone.route("**/auth/authentik/finish", r => r.fulfill({ json: { user: "alice", token: "a" } }));
        if (standalone) {
          await pairHost(phone);
          await phone.evaluate(() => localStorage.clear());
          await phone.goto("about:blank");
        }
        await phone.goto(url);
        await phone.locator("#authentik").waitFor();
        if (await phone.locator("#signup").isVisible()) throw new Error("Unexpected registration");
        if (process.env.SHOTS) await phone.screenshot({ path: join(process.env.SHOTS, `login-${width}-${standalone}.png`) });
        await phone.locator("#authentik").tap();
        await phone.getByRole("button", { name: "Panels and settings" }).tap();
        await phone.locator(".chrome-menu .settings-row").tap();
        const nix = phone.locator(".settings-home-row[data-settings-tab=nix]");
        await nix.scrollIntoViewIfNeeded();
        if (!await nix.evaluate(row => row.parentElement.previousElementSibling.textContent === "Admin"))
          throw new Error("Nix store missing from Admin");
        if (process.env.SHOTS) await phone.screenshot({ path: join(process.env.SHOTS, `admin-nav-${width}-${standalone}.png`) });
        await credentials(phone, `${width}-${standalone}`);
        await phone.locator(".modal-back").tap();
        await phone.locator(".settings-home-row[data-settings-tab=backups]").tap();
        await phone.locator(".backup-time", { hasText: "04:15 UTC" }).waitFor();
        if (process.env.SHOTS) await phone.screenshot({ path: join(process.env.SHOTS, `admin-${width}-${standalone}.png`) });
        for (const selector of [".backup-enabled button", ".backup-time input", ".backup-status .ghost", ".backup-now"]) {
          const control = phone.locator(selector);
          await control.tap({ trial: true });
          const box = await control.boundingBox();
          if (box.height < 44 || box.x < 0 || box.x + box.width > width || box.y + box.height > height)
            throw new Error(`Backup control ${selector} at ${width}: ${JSON.stringify(box)}`);
        }
        await phone.locator(".backup-enabled button").tap();
        await phone.locator(".backup-time", { hasText: "Paused" }).waitFor();
        await phone.locator(".backup-now").tap({ trial: true });
        await phone.locator(".backup-enabled button").tap();
        await phone.locator(".backup-time", { hasText: "04:15 UTC" }).waitFor();
      } finally {
        await context.close();
      }
    }
  }
  await page.locator(".settings-tab-nix").click();
  await page.locator(".setting.nix-store .setting-about", { hasText: "GiB" }).waitFor();
  await nixStore("alice's nix store");
  await page.locator(".setting.nix-gc .btn.primary").click();
  await page.locator(".setting.nix-gc", { hasText: "Freed 3.0 GiB" }).waitFor();
  await page.locator(".setting.nix-store", { hasText: "by alice" }).waitFor();
  await nixStore("collected");
  await page.keyboard.press("Escape");
  await page.waitForSelector(".settings-dialog", { state: "detached" });

  // Acting as bob, and back.
  await menu();
  await choose("Act as");
  await page.locator(".picker-dialog").waitFor();
  await show("act as", ".picker-items");
  await page.locator(".picker-item", { hasText: "bob" }).click();
  await bodyHas("acting as bob");
  await sessions();
  await show("acting as bob", ".sidebar-footer");
  await menu();
  await choose("Back to alice");
  await bodyHas("Back to alice");
  await page.waitForFunction(() => !document.body.innerText.includes("acting as"));
  await sessions();

  // Signing bob out leaves alice one click away.
  await menu();
  await choose("bob");
  await page.locator(".account-button").waitFor();
  await bodyHas("I am bob");
  await menu();
  await choose("Sign out");
  await show("signed out", ".signin");
  await page.click("#account-0");
  await page.locator(".account-button").waitFor();
  await page.locator(".sidebar .session", { hasText: "I am alice" }).waitFor();
  await show("alice again", ".sidebar-footer");
  section("saved accounts");
  console.log(await page.evaluate(() =>
    JSON.parse(localStorage.getItem("prigh-web.accounts")).map(a => a.user).join(", ")));

  // Provision a synthetic account, then use its email in a fresh browser.
  await page.locator(".settings-toggle").first().click();
  await page.locator("[data-settings-tab=credentials]").click();
  const panel = page.locator(".credentials");
  await panel.getByText("New account", { exact: true }).click();
  await panel.locator("#credential-user").fill("carol");
  await panel.locator("#credential-email").fill("carol@example.org");
  const password = "synthetic fixture password 1234";
  await panel.locator("#credential-password").fill(password);
  await panel.getByText("Create account", { exact: true }).click();
  await panel.getByText("carol@example.org", { exact: true }).waitFor();
  const pairing = await browser.newPage();
  try { await pairHost(pairing, password); } finally { await pairing.close(); }
  const other = await browser.newPage();
  try {
    await other.goto(url);
    await other.fill("#user", "carol@example.org");
    await other.fill("#password", password);
    await other.locator("#signin-form button[type=submit]").click();
    await other.locator(".account-button").waitFor();
    if (await other.evaluate(p => JSON.stringify(localStorage).includes(p), password))
      throw new Error("Password persisted");
  } finally {
    await other.close();
  }
  await panel.getByRole("button", { name: /carol/ }).click();
  await panel.locator("#credential-password").fill("second synthetic password 1234");
  await panel.getByText("Reset password", { exact: true }).click();
  await panel.getByRole("button", { name: /carol/ }).click();
  await panel.getByText("Disable password", { exact: true }).click();
  await panel.getByText("Confirm disable", { exact: true }).click();
  await panel.getByRole("button", { name: /carol.*No sign-in method/ }).waitFor();

  // Registration is opt-in. Only this synthetic page advertises it.
  const registration = await browser.newPage();
  try {
    await registration.route("**/auth/config", r => r.fulfill({ json: { signup: true, password: true, authentik: false } }));
    await registration.route("**/auth/register", r => {
      const body = r.request().postDataJSON();
      if (body.user !== "new" || body.email !== "new@example.org" || body.password !== password)
        throw new Error("Invalid registration request");
      return r.fulfill({ json: { user: "bob", token: "b" } });
    });
    await registration.goto(url);
    await registration.locator("#signup").click();
    await registration.locator("[name=register]").fill("new");
    await registration.fill("#user", "new@example.org");
    await registration.fill("#password", password);
    await registration.locator("#signin-form button[type=submit]").click();
    await registration.locator(".account-button").waitFor();
  } finally {
    await registration.close();
  }
  section("errors");
  console.log(errors.length ? errors.join("\n") : "none");
} catch (error) {
  process.exitCode = 1;
  await screenshot("failure");
  console.error(errors.join("\n"));
  throw error;
} finally {
  await end(() => server.kill(), () => browser.close());
}
