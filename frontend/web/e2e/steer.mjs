// Exercise normal queue editing, follow-up, parent reporting and further
// prompts in a child opened from its tool call or with Alt+1.
//
// The subagent's bash call, and the main agent's, wait for a file the
// script creates, so that what runs when is fixed (the two share the faux
// script's replies, in order).
//
// Environment: PLAYWRIGHT_MODULE, PRIGH_BACKEND, SITE, TEST_DIR, TOKEN and
// optionally SHOTS.
import { spawn } from "node:child_process";
import { mkdirSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { png } from "./png.mjs";
import { end } from "./end.mjs";
import { holdGates, waitFor } from "./gates.mjs";
import { normalVerbosity } from "./verbose_prefs.mjs";

const { chromium, firefox, webkit } = await import(process.env.PLAYWRIGHT_MODULE);

const [engineName] = process.argv.slice(2);
const engine = { chromium, firefox, webkit }[engineName];
if (!engine) throw new Error("usage: steer.mjs chromium|firefox|webkit");
const { PRIGH_BACKEND: backend, SITE: site, TOKEN: token } = process.env;
const dir = join(process.env.TEST_DIR, "steer");
const home = join(dir, "home");
normalVerbosity(home);
holdGates(home);
const cwd = join(dir, "cwd");
mkdirSync(home, { recursive: true });
mkdirSync(cwd, { recursive: true });
const sizes = [[1280, 800], [390, 844], [320, 640]];
if (engineName === "chromium") sizes.push([390, 844, true], [700, 800]);
const gates = ["sub-go", "main-go", ...sizes.map((_, i) => `hold-${i}`)];

writeFileSync(
  join(dir, "script.json"),
  JSON.stringify([
    // The main agent: a background subagent, then it waits.
    {
      text: "Delegating the survey.",
      tool_calls: [
        { id: "s1", name: "subagent", arguments: { task: "Survey the project" } },
        { id: "w1", name: "bash", arguments: { command: waitFor("main-go") } },
      ],
    },
    // The subagent: a step that waits; the steer reaches it after it, the
    // follow-up when it ends its turn.
    { text: "Looking around.", tool_calls: [{ id: "b1", name: "bash", arguments: { command: waitFor("sub-go") } }] },
    { text: "Using the tests, as asked." },
    { text: "Summary: **3** files, all tested." },
    { text: "Carrying on: the docs are fine too." },
    { text: "The survey is in." },
    ...sizes.flatMap((_, i) => [
      { text: `Waiting ${i}.`, tool_calls: [
        { id: `wait${i}`, name: "bash", arguments: { command: waitFor(`hold-${i}`) } },
      ] },
      { text: `Resumed ${i}.` },
    ]),
  ]),
);

const server = spawn(
  backend,
  ["serve", "-web", "127.0.0.1:0", "-web-root", site, "-faux-script", join(dir, "script.json"),
    "-token", token, "-cwd", cwd],
  { env: { ...process.env, HOME: home, TMUX_TMPDIR: dir, SHELL: "/bin/sh" }, stdio: ["ignore", "ignore", "pipe"] },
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
const page = await (await browser.newContext({ viewport: { width: 1280, height: 800 } })).newPage();
page.on("console", message => {
  if (message.type() === "error" && !/favicon\.ico|interactive-widget|WebSocket/.test(message.text())) errors.push(`console: ${message.text()}`);
});
page.on("pageerror", error => errors.push(`page: ${error.message}`));

const section = label => console.log(`=== ${engineName}: steer: ${label} ===`);
let shot = 0;
const screenshot = async label => {
  if (!process.env.SHOTS) return;
  // Once what just appeared has faded in.
  await page.waitForTimeout(300);
  shot++;
  await page.screenshot({
    path: join(process.env.SHOTS, `${engineName}-steer-${String(shot).padStart(2, "0")}-${label.replace(/\W+/g, "-")}.png`),
  });
};
const clean = text => text
  .replace(/\b\d+(m \d\d)?s\b/g, "<T>")
  .replace(/\b\d\d:\d\d\b/g, "<TIME>")
  .replace(/\$\d+\.\d+/g, "$<COST>")
  .split("\n").map(l => l.trimEnd()).filter(l => l !== "").join("\n");
const show = async (label, selector) => {
  section(label);
  const texts = await page.locator(selector).allInnerTexts();
  console.log(clean(texts.join("\n")) || "(nothing)");
};
const composer = page.locator(".composer textarea");
const parent = async () => {
  await page.locator(".quick-trigger").click();
  await page.locator(".related-session").filter({hasText:"Parent"}).click();
  await page.locator("#chat .tool-subagent").waitFor();
};
const chatHas = text => page.waitForFunction(t =>
  document.querySelector("#chat")?.innerText.includes(t), text);

// Watch the rendered controls even during the brief Sending state.
async function exerciseComposer(chat, i, touch, standalone) {
  const editor = chat.locator("#editor");
  const tap = selector => chat.locator(selector)[touch ? "tap" : "click"]();
  const shot = async state => {
    if (process.env.SHOTS) await chat.screenshot({
      path: join(process.env.SHOTS, `${engineName}-composer-${i}-${state}.png`), animations: "disabled",
    });
  };
  const check = async action => {
    await chat.locator(`.composer-buttons .${action}:not(.busy)`).waitFor();
    const failure = await chat.evaluate(() => window.checkRow());
    if (failure) throw new Error(`Composer ${i} ${action}: ${failure}`);
  };
  await chat.locator(".composer .model-chip").waitFor();
  await chat.evaluate(standalone => {
    let baseline, failure;
    window.checkRow = () => {
      const row = document.querySelector(".composer-row");
      const buttons = [...row.querySelectorAll("button")].filter(b => b.offsetWidth);
      const [plus, model, primary] = buttons;
      if (buttons.length !== 3 || !plus.matches(".plus") || !model.matches(".model-chip") ||
          !primary.matches(".send, .stop") || document.querySelector(".composer-footer .composer-controls > span"))
        return failure = "Unexpected controls: " + buttons.map(b => b.className);
      if (window.expectDrop && row.closest(".composer.offline")) {
        window.sawOffline = true;
        if (!primary.matches(".stop")) failure = "Stop disappeared while offline";
      }
      const a = model.getBoundingClientRect(), b = primary.getBoundingClientRect();
      const pos = [a.left, a.width, b.left, b.width, b.height];
      baseline ??= pos;
      if (pos.some((n, k) => Math.abs(n - baseline[k]) > 1) ||
          b.left < a.right || b.left - a.right > 9 || b.right > innerWidth ||
          (!row.closest(".narrow") && b.left - a.right < 7) ||
          b.bottom > innerHeight - (standalone ? 34 : 0) || Math.abs(a.top + a.height/2 - b.top - b.height/2) > 1)
        failure = "Controls shifted or have a gap: " + JSON.stringify({ baseline, pos });
      return failure;
    };
    new MutationObserver(window.checkRow).observe(document.querySelector(".composer"), {
      childList: true, subtree: true, attributes: true, attributeFilter: ["class"],
    });
  }, standalone);
  await check("send");
  await editor.fill(`Check ${i}`);
  await check("send");
  await editor.press("Enter");
  await check("stop");
  await chat.locator("#chat").getByText(`Waiting ${i}.`, { exact: true }).first().waitFor();
  await editor.fill(" ");
  await check("send");
  await editor.fill("");
  await check("stop");
  await chat.locator("#chat-attach-input").setInputFiles({
    name: "sample.png", mimeType: "image/png", buffer: png(32, 32, () => [30, 160, 90]),
  });
  await check("send");
  await tap(".remove-image");
  await check("stop");
  const texts = [`First ${i}`, `Second ${i}`];
  await editor.fill(texts[0]);
  await check("send");
  await tap(".composer .send");
  await check("stop");
  await editor.fill(texts[1]);
  await check("send");
  await shot("draft");
  await editor.press("Enter");
  await check("stop");
  await chat.locator(".queued.steer").nth(1).waitFor();
  const queued = async () => {
    const order = await chat.locator(".queued .queued-text").allTextContents();
    if (order.join() !== texts.join()) throw new Error("Queue out of order: " + order);
    const interrupt = chat.locator('button[aria-label="Interrupt"]');
    const box = await interrupt.boundingBox();
    if (!box || (touch && (box.height < 44 || box.width < 44)) ||
        !await interrupt.evaluate(b => b.title === "Interrupt" && !!b.closest(".queued.steer:first-child")))
      throw new Error("Expected one interrupt on the oldest steer");
  };
  await queued();
  await shot("queue");
  await chat.evaluate(() => {
    window.expectDrop = true;
    window.dropSocket();
  });
  // A fast reconnect can clear the offline class between Playwright polls.
  await chat.waitForFunction(() => window.sawOffline);
  await chat.locator(".composer:not(.offline) .queued-interrupt").waitFor();
  await chat.evaluate(() => { window.expectDrop = false; });
  await check("stop");
  await queued();
  await tap(".queued-interrupt");
  await chat.locator("#chat").getByText(`Resumed ${i}.`, { exact: true }).first().waitFor();
  await check("send");
  const messages = await chat.locator("#chat .msg.user").allTextContents();
  const delivered = messages.flatMap(m => texts.filter(t => m.includes(t)));
  if (delivered.join() !== texts.join() || await chat.locator(".queued").count())
    throw new Error("Steers lost, reordered or duplicated: " + delivered);
  if (process.env.SHOTS) {
    await chat.evaluate(() => document.querySelectorAll(".toast").forEach(t => t.click()));
    await shot("finished");
  }
}

try {
  await page.goto(url);
  await page.locator("form input[type=password]").fill(token);
  await page.locator("form button[type=submit]").click();
  await composer.waitFor();

  await composer.fill("survey the project");
  await composer.press("Enter");
  await page.locator("#chat .tool-subagent .tool-head[data-agent]").click();
  await chatHas("Looking around.");
  const child = page.url();
  section("open child");
  console.log("running:", await page.locator(".composer .stop").count());
  await screenshot("child");
  await parent();
  await page.keyboard.press("Alt+1");
  await chatHas("Looking around.");
  console.log("same session:", page.url() === child);

  // A steer and a follow-up, queued while it waits.
  await composer.fill("use the tests");
  await composer.press("Enter");
  await composer.fill("then summarise");
  await composer.press("Alt+Enter");
  await page.waitForFunction(() => document.querySelectorAll(".queued").length === 2);
  await show("queued for it", ".queue");
  await screenshot("queued for a1");

  // Edit takes the follow-up back; sent again.
  await page.locator(".queued .queued-edit").nth(1).click();
  await page.waitForFunction(() => document.querySelector(".composer textarea").value === "then summarise");
  await page.waitForFunction(() => document.querySelectorAll(".queued").length === 1);
  section("edited");
  console.log(`in the editor: ${await composer.inputValue()}`);
  await composer.press("Alt+Enter");
  await page.waitForFunction(() => document.querySelectorAll(".queued").length === 2);

  // It carries on: the steer, then the follow-up, reach it.
  writeFileSync(join(cwd, "sub-go"), "");
  await page.waitForFunction(() => !document.querySelector(".queued"));
  await page.waitForFunction(() => !document.querySelector(".composer .stop"));
  await chatHas("all tested");
  section("delivered");
  const chat = await page.locator("#chat").innerText();
  for (const text of ["use the tests", "Using the tests, as asked.", "then summarise", "Summary: 3 files, all tested."])
    console.log(text, chat.includes(text));
  await screenshot("child finished");

  // Even while the caller is busy, the child can take another prompt.
  await composer.fill("check the docs too");
  await composer.press("Enter");
  await chatHas("Carrying on");
  await parent();
  writeFileSync(join(cwd, "main-go"), "");
  await chatHas("The survey is in.");
  await page.waitForFunction(() => !document.querySelector(".composer .stop"));
  section("reports");
  const reports = await page.locator("#chat .note-text").allTextContents();
  for (const text of ["all tested", "the docs are fine too"])
    console.log(text, reports.some(line => line.includes(text)));
  await screenshot("reports");

  for (const [i, [width, height, standalone]] of sizes.entries()) {
    const touch = width < 600;
    const context = await browser.newContext({
      viewport: { width, height }, hasTouch: touch, isMobile: touch && engineName !== "firefox",
    });
    try {
      const chat = await context.newPage();
      chat.on("pageerror", e => errors.push(e.message));
      if (standalone) {
        const cdp = await context.newCDPSession(chat);
        await cdp.send("Emulation.setEmulatedMedia", { features: [{ name: "display-mode", value: "standalone" }] });
        await cdp.send("Emulation.setSafeAreaInsetsOverride", { insets: { top: 47, bottom: 34, left: 0, right: 0 } });
      }
      await chat.addInitScript(() => {
        window.WebSocket = class extends WebSocket {
          constructor(...args) { super(...args); window.dropSocket = () => this.close(); }
        };
      });
      await chat.goto(page.url());
      await chat.locator("form input[type=password]").fill(token);
      await chat.locator("form button[type=submit]").click();
      await chat.locator("#chat").getByText("The survey is in.", { exact: true }).first().waitFor();
      await exerciseComposer(chat, i, touch, standalone);
    } finally {
      await context.close();
    }
  }

  section("errors");
  console.log(errors.length ? errors.join("\n") : "none");
} catch (error) {
  process.exitCode = 1;
  await screenshot("failure");
  console.error(errors.join("\n"));
  throw error;
} finally {
  for (const gate of gates) writeFileSync(join(cwd, gate), "");
  await end(() => server.kill(), () => browser.close());
}
