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
const gates = ["sub-go", "main-go"];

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
