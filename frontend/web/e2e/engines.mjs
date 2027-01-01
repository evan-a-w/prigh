// The composer engine: a backend deployed with -engines harness,composer
// -adapters codex,claude and stand-ins for the CLIs on the tool host's PATH
// (`prigh fake-cli`, replaying a script: Codex installed and logged in,
// Claude Code not installed). The opus case runs a fake Claude Bridge
// instead, with separate versioned presets. The new-session tray naming no engine for
// prigh's own harness, a new session on Codex (the CLI started on the
// backend's own tool host) and its model menu's engine picker, a turn streaming
// text, the model chip naming the model, a command Codex asks to run
// answered in the approval dialog, a
// control Codex sessions do not have (/btw) refused with the reason, and
// Engine diagnostics: each CLI's state on the host, with what to do. On a
// desktop and two phones (390x844, 320x640, touch, the larger as an
// installed PWA with the safe area's insets), the phones checked as
// mobile.mjs does. Run by prigh_web.sh; prints normalised snapshots (the
// expected output is in ENGINE.expected) and, with SHOTS, screenshots.
//
// Environment: PLAYWRIGHT_MODULE, PRIGH_BACKEND, SITE, TEST_DIR, TOKEN and
// optionally SHOTS.
import { spawn } from "node:child_process";
import { chmodSync, existsSync, mkdirSync, mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { delimiter, join } from "node:path";
import { end } from "./end.mjs";
import { audit } from "./phone_audit.mjs";
import { normalVerbosity } from "./verbose_prefs.mjs";

const { chromium, firefox, webkit } = await import(process.env.PLAYWRIGHT_MODULE);

const [engineName, part = "desktop"] = process.argv.slice(2);
const opus = part.startsWith("opus-");
const size = part.replace(/^opus-/, "");
const engine = { chromium, firefox, webkit }[engineName];
const viewports = {
  desktop: { width: 1280, height: 800 },
  phone: { width: 390, height: 844 },
  small: { width: 320, height: 640 },
};
const viewport = viewports[size];
if (!engine || !viewport) throw new Error("usage: engines.mjs chromium|firefox|webkit desktop|phone|small");
const touch = size !== "desktop";
const { PRIGH_BACKEND: backend, SITE: site, TOKEN: token } = process.env;
const dir = join(process.env.TEST_DIR, `engines-${part}`);
const home = join(dir, "home");
normalVerbosity(home);
const cwd = join(dir, "cwd");
// The CLIs' directory goes on the PATH, which a ":" in TEST_DIR (prigh_web.sh's
// engines:desktop) would split.
const bin = mkdtempSync(join(tmpdir(), "prigh-engines-bin-"));
for (const d of [home, cwd]) mkdirSync(d, { recursive: true });
setTimeout(() => { console.error("engines.mjs: timed out"); process.exit(2); }, 240000).unref();

// What `codex` says and does: two turns of `codex app-server`, the second
// asking to run a command.
const thread = "thr_e2e";
const codexScript = () => {
  const ev = (turn, method, params) => ({ type: "emit_inbound", frame: { method, params: { threadId: thread, turnId: turn, ...params } } });
  const message = (turn, id, parts) => [
    ev(turn, "item/started", { item: { type: "agentMessage", id, text: "", phase: "final_answer" } }),
    ...parts.map(delta => ev(turn, "item/agentMessage/delta", { itemId: id, delta })),
    ev(turn, "item/completed", { item: { type: "agentMessage", id, text: parts.join(""), phase: "final_answer" } }),
  ];
  const usage = turn => ev(turn, "thread/tokenUsage/updated", {
    tokenUsage: {
      total: { totalTokens: 2400, inputTokens: 2300, cachedInputTokens: 0, outputTokens: 100, reasoningOutputTokens: 0 },
      last: { totalTokens: 2400, inputTokens: 2300, cachedInputTokens: 0, outputTokens: 100, reasoningOutputTokens: 0 },
      modelContextWindow: 258400,
    },
  });
  const turnFrame = (turn, status) => ({ id: turn, items: [], status, error: null });
  const startTurn = (id, turn) => [
    { type: "expect_outbound", frame: { id, method: "turn/start" } },
    { type: "emit_inbound", frame: { id, result: { turn: turnFrame(turn, "inProgress") } } },
    { type: "emit_inbound", frame: { method: "turn/started", params: { threadId: thread, turn: turnFrame(turn, "inProgress") } } },
  ];
  const endTurn = turn => [
    usage(turn),
    { type: "emit_inbound", frame: { method: "turn/completed", params: { threadId: thread, turn: turnFrame(turn, "completed") } } },
  ];
  const command = { type: "commandExecution", id: "c1", command: "/bin/bash -lc 'ls'", cwd, status: "inProgress", commandActions: [{ type: "listFiles", command: "ls", path: null }], aggregatedOutput: null, exitCode: null };
  return [
    { type: "command", args: ["--version"], stdout: "codex-cli 0.166.0\n" },
    { type: "command", args: ["login", "status"], stdout: "Logged in using ChatGPT\n" },
    { type: "expect_outbound", frame: { id: 1, method: "initialize" } },
    { type: "emit_inbound", frame: { id: 1, result: { userAgent: "codex_cli_rs/0.166.0 (linux; x86_64)", codexHome: join(home, ".codex"), platformFamily: "unix", platformOs: "linux" } } },
    { type: "expect_outbound", frame: { method: "initialized" } },
    { type: "expect_outbound", frame: { id: 2, method: "thread/start" } },
    { type: "emit_inbound", frame: { id: 2, result: { thread: { id: thread }, model: "gpt-5.2-codex", modelProvider: "openai", cwd, approvalPolicy: "untrusted", sandbox: { type: "readOnly" }, reasoningEffort: null } } },
    ...startTurn(3, "turn_1"),
    ...message("turn_1", "m1", ["Hello from ", "Codex: ", "ask me to look at the project."]),
    ...endTurn("turn_1"),
    ...startTurn(4, "turn_2"),
    ...message("turn_2", "m2", ["I'll list ", "the project's files."]),
    ev("turn_2", "item/started", { item: command }),
    { type: "emit_inbound", frame: { method: "item/commandExecution/requestApproval", id: 0, params: { threadId: thread, turnId: "turn_2", itemId: "c1", reason: "List the project's files?", command: "/bin/bash -lc 'ls'", cwd } } },
    { type: "expect_outbound", frame: { id: 0 } },
    { type: "emit_inbound", frame: { method: "serverRequest/resolved", params: { threadId: thread, requestId: 0 } } },
    ev("turn_2", "item/commandExecution/outputDelta", { itemId: "c1", delta: "README.md\nsrc\n" }),
    ev("turn_2", "item/completed", { item: { ...command, status: "completed", aggregatedOutput: "README.md\nsrc\n", exitCode: 0 } }),
    ...message("turn_2", "m3", ["Two entries: ", "README.md and src."]),
    ...endTurn("turn_2"),
  ];
};
writeFileSync(join(dir, "codex.jsonl"), codexScript().map(l => JSON.stringify(l)).join("\n") + "\n");
writeFileSync(join(bin, "codex"), `#!/bin/sh\nexec "${backend}" fake-cli codex --script "${join(dir, "codex.jsonl")}" -- "$@"\n`);
chmodSync(join(bin, "codex"), 0o755);
if (opus) {
  const models = ["opus", "sonnet", "haiku", "fable"].map(value => ({
    value, displayName: value, supportedEffortLevels: ["low", "medium", "high"],
  }));
  const script = [
    { type: "command", args: ["--version"], stdout: "2.1.330 (Claude Code)\n" },
    { type: "command", args: ["auth", "status"], stdout: '{"loggedIn":true}\n' },
    { type: "expect_outbound", frame: { type: "control_request", request: { subtype: "initialize" } } },
    { type: "emit_inbound", frame: { type: "control_response", response: {
      subtype: "success", request_id: "req_1_prigh", response: { models, commands: [] },
    } } },
  ];
  const file = join(dir, "claude.jsonl");
  writeFileSync(file, script.map(step => JSON.stringify(step)).join("\n") + "\n");
  writeFileSync(join(bin, "claude"), `#!/bin/sh\nexec "${backend}" fake-cli claude --script "${file}" -- "$@"\n`, { mode: 0o755 });
}
// Keep the machine's Claude Code installation out of both fixtures.
const path = [bin, ...process.env.PATH.split(delimiter).filter(d => d && !existsSync(join(d, "claude")))].join(delimiter);

const server = spawn(
  backend,
  ["serve", "-web", "127.0.0.1:0", "-web-root", site, "-faux", "-token", token, "-cwd", cwd,
    "-engines", "harness,composer", "-adapters", opus ? "bridge:claude" : "codex,claude"],
  { env: { ...process.env, HOME: home, PATH: path, TMUX_TMPDIR: dir, SHELL: "/bin/sh", ANTHROPIC_API_KEY: "test" }, stdio: ["ignore", "ignore", "pipe"] },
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
const errors = [];
const context = await browser.newContext({
  viewport,
  reducedMotion: "reduce",
  hasTouch: touch,
  ...(touch && engineName !== "firefox" ? { isMobile: true } : {}),
});
context.setDefaultTimeout(20000);
const page = await context.newPage();
page.on("console", message => {
  if (message.type() === "error" && !/favicon\.ico|interactive-widget|WebSocket/.test(message.text())) errors.push(`console: ${message.text()}`);
});
page.on("pageerror", error => errors.push(`page: ${error.message}`));

const section = label => console.log(`=== ${engineName}: engines (${part}): ${label} ===`);
let shot = 0;
const screenshot = async label => {
  if (!process.env.SHOTS) return;
  shot++;
  await page.screenshot({
    path: join(process.env.SHOTS, `${engineName}-engines-${part}-${String(shot).padStart(2, "0")}-${label.replace(/\W+/g, "-")}.png`),
  });
};
// On a phone, what mobile.mjs checks.
const phoneAudit = async () => {
  if (touch) console.log(`phone: ${await audit(page)}`);
};
const tap = locator => (touch ? locator.tap() : locator.click());
const composer = page.locator(".composer textarea");
const flat = s => s.replace(/\s+/g, " ").trim();
const clean = s => flat(s)
  .replace(/\b\d\d:\d\d\b/g, "<TIME>")
  .replaceAll(bin, "<BIN>")
  .replaceAll(dir, "<DIR>");
const send = async text => {
  await composer.fill(text);
  await tap(page.locator(".btn.send"));
};
const toast = text => page.locator(".toast", { hasText: text }).last();
const settled = locator => locator.evaluate(el => Promise.all(el.getAnimations({ subtree: true }).map(a => a.finished)));
const exactly = s => new RegExp(`^${s.replace(/[.*+?^${}()|[\]\\]/g, "\\$&")}$`);
const pickerItem = label =>
  page.locator(".picker-dialog .picker-item", { has: page.locator(".picker-label", { hasText: exactly(label) }) });

try {
  if (size === "phone") {
    await page.addInitScript(() => {
      const match = window.matchMedia.bind(window);
      window.matchMedia = q => q === "(display-mode: standalone)" ? match("all") : match(q);
    });
  }
  if (opus && engineName === "chromium") {
    await page.addInitScript(() => {
      window.WebSocket = class extends WebSocket {
        send(data) {
          const { method, id } = JSON.parse(data);
          if (method === "list_models") {
            const emit = msg => this.dispatchEvent(new MessageEvent("message", { data: JSON.stringify(msg) }));
            window.refreshModels = () => emit({ type: "event", event: "models_changed" });
            if (window.holdCatalogue) {
              window.holdCatalogue = false;
              window.releaseCatalogue = () => emit({ type: "response", id, ok: true, result: [] });
              return;
            }
          }
          super.send(data);
        }
      };
    });
  }
  await page.goto(url);
  await page.locator("form input[type=password]").fill(token);
  await page.locator("form button[type=submit]").click();
  await composer.waitFor();
  if (size === "phone" && engineName === "chromium") {
    const cdp = await context.newCDPSession(page);
    await cdp.send("Emulation.setSafeAreaInsetsOverride", { insets: { top: 47, bottom: 34, left: 0, right: 0 } });
  }

  if (opus) await checkOpus();
  else await checkCodex();
} catch (e) {
  console.log(`failed: ${e.message.split("\n")[0]}`);
  await screenshot("failed");
  process.exitCode = 1;
}

async function checkModelRows() {
  await page.locator(".model-row .model-name").first().waitFor();
  if (await page.locator(".model-row .model-effort, .model-row .model-key").count()) {
    throw new Error("Unexpected reasoning or shortcut badge in model list");
  }
}

async function checkOpus() {
  const chip = page.locator(".composer .model-chip");
  for (const version of ["5.5", "5.6"]) {
    await tap(chip);
    await tap(page.getByRole("tab", { name: "Anthropic" }));
    const row = name => page.locator(".model-row", { hasText: name });
    for (const name of ["Opus 5.6", "Opus 5.5", "Sonnet 5.6", "Fable 5.2", "Haiku 5.5"]) {
      await row(name).waitFor();
    }
    await checkModelRows();
    const heading = page.locator(".model-list-head", { hasText: "Anthropic" });
    await heading.locator(".provider-mark").waitFor();
    await page.locator(".model-rail-tab.on .provider-mark").waitFor();
    if (await page.locator(".model-row .provider-mark").count()) throw new Error("Repeated provider logos");
    await settled(page.locator("#chip-popover"));
    await screenshot("Opus " + version);
    if (version === "5.5") {
      // Alt+digit still selects the Nth model without a visible shortcut badge.
      const names = await page.locator(".model-row .model-name").allTextContents();
      const n = names.indexOf("Opus 5.5") + 1;
      if (n < 1 || n > 9) throw new Error("Opus 5.5 outside shortcut range");
      await page.keyboard.press(`Alt+${n}`);
    } else {
      await tap(row("Opus " + version));
    }
    await page.locator(`.composer .model-chip[aria-label*="Opus ${version}"][aria-label*="Medium"]`).waitFor();
  }
  await tap(chip);
  await page.locator(".reasoning-row.on", { hasText: "Medium · default" }).waitFor();
  await page.locator("#popover-filter").fill("opus");
  await page.locator(".model-list .model-list-head .provider-mark").waitFor();
  if (await page.locator(".model-row", { hasText: "Opus" }).count() !== 2) throw new Error("Expected two Opus versions");
  if (await page.locator(".model-row .provider-mark").count()) throw new Error("Repeated search logos");
  await checkModelRows();
  await screenshot("Opus search");

  // The previous login's empty catalogue arrives after the new login's models.
  if (engineName === "chromium") {
    const rows = page.locator(".model-row", { hasText: "Opus" });
    await page.evaluate(() => { window.holdCatalogue = true; window.refreshModels(); });
    await page.waitForFunction(() => !!window.releaseCatalogue);
    await rows.first().waitFor({ state: "detached" });
    await page.evaluate(() => window.refreshModels());
    await rows.nth(1).waitFor();
    await page.evaluate(() => window.releaseCatalogue());
    await page.locator("#popover-filter").fill("haiku");
    await page.locator(".model-row", { hasText: "Haiku 5.5" }).waitFor();
  }

  await page.locator("#popover-filter").fill("");
  await tap(page.locator(".preset-open"));
  const editor = page.locator(".preset-editor");
  const preset = editor.locator(".pe-rail .pe-row", { hasText: exactly("Opus 5.6") });
  await tap(preset);
  await editor.locator('#preset-selected.on[aria-pressed="true"]').waitFor();
  const details = editor.locator(".pe-detail");
  const context = details.filter({ hasText: /Context window[\s\d,]+tokens/ });
  await context.waitFor();
  const windowText = await context.textContent();
  await details.filter({ hasText: /Auto-compaction\s*80%/ }).waitFor();
  if (await editor.locator(".pe-summary input, .pe-rail .pe-row .pe-note").count())
    throw new Error("Editable built-in or extra preset labels");
  await settled(editor);
  await screenshot("preset details");
  await tap(editor.locator(".pe-fork"));
  const slider = editor.locator('input[type="range"][min="1"][max="100"]');
  await slider.waitFor();
  if (await context.textContent() !== windowText || await slider.inputValue() !== "80")
    throw new Error("Fork changed the window or compaction");
  if (touch && await slider.evaluate(el => el.getBoundingClientRect().height < 44))
    throw new Error("Small compaction slider");
  for (const [key, label] of [["Home", "1%"], ["End", "100%"]]) {
    await slider.press(key);
    await editor.locator(".pe-percent", { hasText: exactly(label) }).waitFor();
  }
  await slider.evaluate(el => {
    const panel = el.closest(".pe-settings");
    panel.scrollTop = 0;
    if (el.getBoundingClientRect().bottom > panel.getBoundingClientRect().bottom)
      panel.querySelector(".pe-detail").scrollIntoView({ block: "start" });
  });
  await screenshot("preset fork");
}

async function checkCodex() {
  // The model menu owns engine selection even on a fresh session.
  section("the new-session tray");
  console.log(`engine chip: ${await page.locator(".tray-engine").count()}`);
  await send("/new codex");
  await tap(page.locator('.composer .model-chip[aria-label*="Codex"]'));
  await page.locator("#chip-popover.model-menu").waitFor();
  await page.keyboard.press("Alt+e");
  const picker = page.locator(".picker-dialog");
  await pickerItem("Claude Code").waitFor();
  await settled(picker);
  section("the engine picker");
  console.log((await picker.locator(".picker-item").evaluateAll(items => items.map(i => i.innerText))).map(flat).join("\n"));
  await phoneAudit();
  await screenshot("engine picker");
  await page.keyboard.press("Escape");
  await picker.waitFor({ state: "detached" });
  section("chosen");
  console.log(`engine chip: ${await page.locator(".tray-engine").count()}`);

  // 2. A turn on Codex: the CLI starts on the tool host and streams.
  await send("Hello");
  const reply = page.locator("#chat .msg.assistant", { hasText: "ask me to look at the project." });
  await reply.waitFor();
  await page.waitForFunction(() => !document.querySelector(".app.running, .composer .btn.stop"));
  section("the first turn");
  console.log(clean(await reply.innerText()));
  const model = page.locator(".composer .model-chip");
  await model.filter({ hasText: "GPT 5.2 Codex" }).waitFor();
  console.log(`model chip: ${flat(await model.innerText())}`);
  // Listed with the others, like a harness session.
  const listed = page.locator(".sidebar [data-session]", { hasText: "Hello" });
  await listed.waitFor({ state: "attached" });
  console.log(`sidebar: ${await page.locator(".sidebar [data-session]").count()} session, "Hello"`);
  await phoneAudit();
  await screenshot("first turn");

  await tap(model);
  const advanced = page.locator(".preset-open");
  await tap(advanced);
  const editor = page.locator(".preset-editor");
  await editor.waitFor();
  section("model presets");
  console.log(await editor.getAttribute("aria-label"));
  if (touch) {
    const small = await editor.locator("button, input")
      .evaluateAll(els => els.filter(e => e.getBoundingClientRect().height < 44).length);
    console.log(`phone: ${small} targets under 44px`);
  }
  await screenshot("model presets");

  // Antigravity isn't deployed here. The preset still identifies its maker and engine.
  const summary = editor.locator(".pe-summary");
  for (const [name, level] of [["Gemini Helium", "High"], ["Gemini 4 Argon", "Medium"]]) {
    await tap(editor.locator(".pe-rail .pe-row", { hasText: name }));
    const heading = summary.locator(".pe-heading", { hasText: name });
    // The Gemini star, not the fallback letter or a different provider's SVG.
    await heading.locator('svg.provider-mark path[d^="M20.616 10.835"]').waitFor();
    await summary.locator(".pe-detail", { hasText: "Antigravity Bridge" }).waitFor();
    await summary.locator(".pe-detail", { hasText: `${level} · default` })
      .getByText("Reasoning", { exact: true }).waitFor();
    await summary.locator(".pe-reason", {
      hasText: "Antigravity Bridge isn’t enabled on this server. Choose another engine or ask the administrator to enable it.",
    }).waitFor();
    await editor.locator(".pe-save:disabled", { hasText: "Use preset" }).waitFor();
    await screenshot(`${name} unavailable`);
  }
  await page.keyboard.press("Escape");
  await editor.waitFor({ state: "detached" });
  await page.keyboard.press("Escape");
  await page.locator("#chip-popover").waitFor({ state: "detached" });

  // 3. Ask mode: the command Codex asks to run goes to the approval dialog.
  await send("/mode ask");
  await toast("Ask").waitFor();
  await send("What's in the project?");
  const confirm = page.locator("#confirm");
  await confirm.waitFor();
  await settled(confirm);
  await toast("Ask").waitFor({ state: "detached" });
  section("Codex asks to run a command");
  console.log(clean(await confirm.innerText()));
  await phoneAudit();
  await screenshot("approval");
  await tap(page.locator("#confirm .confirm-answer.allow"));
  await confirm.waitFor({ state: "detached" });
  const answer = page.locator("#chat .msg.assistant", { hasText: "README.md and src." });
  await answer.waitFor();
  section("the command ran");
  const card = page.locator("#chat .tool").last();
  console.log(`card: ${clean(await card.locator(".tool-head").innerText())}`);
  console.log(clean(await answer.innerText()));
  await screenshot("after the command");

  // 4. What Codex sessions cannot do is refused, saying why.
  await send("/btw what changed?");
  const refused = toast("side questions");
  await refused.waitFor();
  section("a control Codex sessions do not have");
  console.log(flat(await refused.innerText()));

  // 5. Engine diagnostics: each CLI on the host, and what to do.
  await send("/adapters");
  const settings = page.locator(".settings-dialog");
  await settings.waitFor();
  const codexRow = settings.locator(".adapter-status.adapter-codex");
  const claudeRow = settings.locator(".adapter-status.adapter-claude");
  await codexRow.waitFor();
  await claudeRow.waitFor();
  // Done checking: the button says Refresh again.
  await page.waitForFunction(() => !document.querySelector(".settings-dialog .adapters-refresh")?.innerText.includes("Checking"));
  await settled(settings);
  section("Engine diagnostics");
  console.log(clean(await settings.locator(".adapters-refresh").innerText()));
  for (const row of [codexRow, claudeRow]) console.log(clean(await row.innerText()));
  console.log(`copy: ${await claudeRow.locator("button").getAttribute("title")}`);
  await phoneAudit();
  await screenshot("settings engines");

  // The catalogue lets the user inspect another engine without switching.
  await page.keyboard.press("Escape");
  await settings.waitFor({ state: "detached" });
  await tap(model);
  await tap(advanced);
  await tap(editor.locator(".pe-add"));
  const catalogue = editor.locator(".pe-catalogue");
  section("model catalogue");
  for (const mode of ["All engines", "API", "Bridge", "Host"]) {
    const option = catalogue.getByRole("button", { name: mode, exact: true });
    await tap(option);
    await catalogue.locator(".pe-options .on", { hasText: mode }).waitFor();
    console.log(`${mode}: ${await option.getAttribute("aria-pressed")}`);
    await screenshot("model catalogue " + mode);
  }
}
section("errors");
console.log(errors.join("\n") || "none");
await end(() => browser.close(), () => server.kill(), () => rmSync(bin, { recursive: true, force: true }));
