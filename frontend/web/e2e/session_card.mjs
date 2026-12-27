// Desktop Quick look opens real jobs, worktrees and subagent conversations.
// Phones keep the activity sheet. Run by prigh_web.sh.
//
// Environment: PLAYWRIGHT_MODULE, PRIGH_BACKEND, SITE, TEST_DIR, TOKEN, and
// optionally SHOTS.
import { execFileSync, spawn } from "node:child_process";
import { mkdirSync, realpathSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { animationsOver } from "./animations.mjs";
import { end } from "./end.mjs";
import { normalVerbosity } from "./verbose_prefs.mjs";

const { chromium, firefox, webkit } = await import(process.env.PLAYWRIGHT_MODULE);

const [engineName] = process.argv.slice(2);
const engine = { chromium, firefox, webkit }[engineName];
if (!engine) throw new Error("usage: session_card.mjs chromium|firefox|webkit");
const { PRIGH_BACKEND: backend, SITE: site, TOKEN: token } = process.env;
mkdirSync(join(process.env.TEST_DIR, "session_card"), { recursive: true });
const dir = realpathSync(join(process.env.TEST_DIR, "session_card"));
const home = join(dir, "home");
normalVerbosity(home);
const repo = join(dir, "prigh");
const feat = join(dir, "prigh-feat");
for (const d of [home, repo]) mkdirSync(d, { recursive: true });
writeFileSync(join(dir, "script.json"), JSON.stringify([
  {
    text: "handing it over",
    tool_calls: [{ id: "s1", name: "subagent", arguments: { task: "Count the modules" } }],
  },
  ...Array(10).fill({ text: "There are 42 modules." }),
]));

const git = (cwd, ...args) =>
  execFileSync("git", ["-c", "user.name=e2e", "-c", "user.email=e2e@example.com", ...args], { cwd, stdio: "ignore" });
writeFileSync(join(repo, "README.md"), "# Repo\n");
git(repo, "init", "-q", "-b", "main");
git(repo, "add", "README.md");
git(repo, "commit", "-q", "-m", "start");
git(repo, "worktree", "add", "-q", "-b", "feat/ui", feat);
writeFileSync(join(feat, "README.md"), "# Repo\n\nChanged.\n");

const server = spawn(
  backend,
  ["serve", "-web", "127.0.0.1:0", "-web-root", site, "-faux-script", join(dir, "script.json"),
    "-token", token, "-cwd", repo],
  { env: { ...process.env, HOME: home, TMUX_TMPDIR: dir, SHELL: "/bin/sh" },
    stdio: ["ignore", "ignore", "pipe"] },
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
const watch = p => {
  p.on("console", message => {
    if (message.type() === "error" && !/favicon\.ico|interactive-widget/.test(message.text())) errors.push(`console: ${message.text()}`);
  });
  p.on("pageerror", error => errors.push(`page: ${error.message}`));
};
const context = await browser.newContext({ viewport: { width: 1440, height: 900 } });
const page = await context.newPage();
watch(page);

// A running job's state is "running" for screen readers (sr-only, so a
// block of its own in Chromium's and Firefox's innerText) then its age:
// WebKit's innerText runs the two together.
const srRunning = text => text.replace(/^running ?(?=\d|now\b)/gm, "running\n");
const clean = text => srRunning(text)
  .split(dir).join("<DIR>")
  .replace(/\b(now|(\d+m )?\d+[smhd])$/gm, "<age>")
  .replace(/^\d\d?:\d\d$/gm, "<time>")
  .split("\n")
  .map(line => line.trim())
  .filter(line => line !== "")
  .join("\n");
const section = label => console.log(`=== ${engineName}: session card: ${label} ===`);
let shot = 0;
const screenshot = async (label, target = page) => {
  if (!process.env.SHOTS) return;
  shot++;
  await target.screenshot({
    path: join(process.env.SHOTS, `${engineName}-session-card-${String(shot).padStart(2, "0")}-${label.replace(/\W+/g, "-")}.png`),
  });
};
const editor = () => page.locator(".composer textarea");
const idle = () => page.waitForFunction(() => !document.querySelector(".streaming, .btn.stop"));

const trigger = page.locator("#quick-look-trigger");
const popup = page.locator("#quick-look-content");
const open = async () => {
  await trigger.click();
  await popup.waitFor();
  await animationsOver(page);
};
const dismiss = async () => {
  await page.keyboard.press("Escape");
  await popup.waitFor({ state: "hidden" });
};
const command = async text => {
  await editor().fill(text);
  await editor().press(text.startsWith("/") ? "Control+Enter" : "Enter");
};

try {
  await page.goto(url);
  await page.locator("form input[type=password]").fill(token);
  await page.locator("form button[type=submit]").click();
  await editor().waitFor();

  await editor().fill("Count the modules with a subagent");
  await editor().press("Enter");
  await page.locator(".chat", { hasText: "There are 42 modules." }).first().waitFor();
  await idle();
  // Completed work alone keeps the icon available, without a badge.
  await open();
  await popup.locator(".quick-history").waitFor();
  if ((await trigger.innerText()).trim() || await popup.locator(".session-card-agent").count())
    throw new Error("Quick look shows ended agents by default");
  await screenshot("idle");
  await dismiss();

  await command("!&echo started; sleep 600");
  await trigger.filter({ hasText: "1 job" }).waitFor();
  await open();
  const live = popup.locator(".session-card-job.running[data-job=j1]");
  await live.waitFor();
  if (await popup.locator(".session-card-kill").count())
    throw new Error("Job rows should only open the inspector");
  await screenshot("running");
  await live.click();
  await popup.waitFor({ state: "hidden" });
  await page.locator(".job-inspector #job-tail", { hasText: "started" }).waitFor();
  await screenshot("job output");
  await page.keyboard.press("Escape");
  await page.locator(".job-inspector").waitFor({ state: "hidden" });

  await live.waitFor();
  await dismiss();
  await command("!&echo oops; exit 3");
  await page.locator("#chat", { hasText: "exited 3" }).waitFor();
  await open();
  if (await popup.locator("[data-job=j2]").count() || /failed/i.test(await trigger.innerText()))
    throw new Error("A failed job appeared outside History");
  await popup.locator(".quick-history").click();
  await popup.locator(".quick-failed").waitFor();
  await idle();
  if (await popup.locator(".session-card-job, .session-card-agent").count())
    throw new Error("History initially shows completed rows");
  await screenshot("history");
  await popup.locator(".quick-failed").click();
  await popup.locator("[data-job=j2]").waitFor();
  await popup.locator(".quick-back").click();
  await live.waitFor();
  if (await popup.locator("[data-job=j2]").count()) throw new Error("Back did not hide failed jobs");
  await dismiss();

  await command("!&echo again; sleep 600");
  await trigger.filter({ hasText: "2 jobs" }).waitFor();
  await command("/worktree open feat/ui");
  await open();
  if (await popup.locator(".session-card-job.running").first().getAttribute("data-job") !== "j3")
    throw new Error("Newest running job should be first");
  await popup.locator(".quick-worktrees").click();
  await popup.locator(".session-card-worktree").first().waitFor();
  section("the worktrees unfolded");
  console.log(await popup.locator(".session-card-worktree").evaluateAll(rows =>
    rows.map(r => `${r.innerText.replace(/\n/g, " ")}${r.getAttribute("aria-current") ? " (here)" : ""}`).join("\n")));
  const trees = popup.locator(".quick-tree-list");
  if (!await trees.evaluate(el => getComputedStyle(el).backgroundColor !== "rgba(0, 0, 0, 0)" &&
      el.getBoundingClientRect().top >= document.querySelector(".quick-footer").getBoundingClientRect().bottom &&
      [...el.querySelectorAll(".session-card-worktree")].every(row => row.querySelector("svg"))))
    throw new Error("Worktrees should be grouped below the activity controls");
  await screenshot("worktrees open");
  await live.click();
  await page.locator(".job-inspector .job-stop").click();
  await trigger.filter({ hasText: "1 job" }).waitFor();
  if (await page.locator(".job-inspector").isVisible()) await page.keyboard.press("Escape");
  await page.locator(".job-inspector").waitFor({ state: "hidden" });
  await page.locator("#chat", { hasText: "killed" }).waitFor();
  await idle();

  await popup.locator(".session-card-worktree").first().waitFor();
  await dismiss();

  // A subagent's chat in the session's place: the composer writes to it;
  // the breadcrumb says where it is.
  const composerBox = () => page.evaluate(() => JSON.stringify(document.querySelector(".composer-box").getBoundingClientRect()));
  const sessionComposer = await composerBox();
  await open();
  await popup.locator(".quick-history").click();
  await popup.locator(".quick-finished").click();
  await popup.locator(".session-card-agent").first().click();
  await page.locator(".subagent-chat").waitFor();
  await popup.waitFor();
  await dismiss();
  await page.locator(".subagent-chat", { hasText: "There are 42 modules." }).first().waitFor();
  section("a subagent's chat");
  console.log(clean(await page.locator("#chat").innerText()));
  console.log(`breadcrumb: ${clean(await page.locator(".session-crumbs").innerText()).replace(/\n/g, " ")}`);
  console.log(`composer: ${await page.locator(".composer textarea").count()}, ` +
    `focus in the editor: ${await page.evaluate(() => document.activeElement?.matches(".composer textarea"))}`);
  console.log(await page.evaluate(() => {
    const prompt = document.querySelector(".subagent-chat .msg.user");
    const bubble = prompt && [prompt, ...prompt.querySelectorAll("*")].find(e =>
      getComputedStyle(e).backgroundColor !== "rgba(0, 0, 0, 0)");
    return `its task as a filled prompt: ${!!bubble}`;
  }));
  console.log(`the composer where it is in the session's chat: ${await composerBox() === sessionComposer}`);
  await screenshot("a subagent's chat");
  await page.keyboard.press("Escape");
  await page.waitForSelector(".subagent-chat", { state: "detached" });
  await editor().waitFor();
  section("Esc: back to the session");
  console.log(`the session's transcript: ${await page.locator(".chat", { hasText: "Count the modules with a subagent" }).count() > 0}, ` +
    `focus in the editor: ${await page.evaluate(() => document.activeElement?.matches(".composer textarea"))}`);

  // The old Panel / Quick look preference is gone.
  await page.keyboard.press("Control+,");
  await page.locator(".settings-tab-appearance").click();
  if (await page.locator(".setting.activity-layout").count())
    throw new Error("Legacy activity preference still shown");
  await page.keyboard.press("Escape");
  await page.setViewportSize({ width: 900, height: 640 });
  await trigger.click();
  await popup.waitFor();
  if (await popup.evaluate(el => {
    const box = el.getBoundingClientRect();
    return box.left < 0 || box.right > innerWidth || box.bottom > innerHeight ||
      el.scrollWidth > el.clientWidth;
  })) throw new Error("Quick look overflows the smaller desktop");
  await screenshot("compact quick look");
  await editor().click();
  await popup.waitFor({ state: "hidden" });

  // Phones: no card beside the chat; the ⋯ sheet opens it as a sheet.
  for (const [w, h] of [[390, 844], [320, 640]]) {
    const phone = await browser.newContext({
      viewport: { width: w, height: h },
      hasTouch: true,
      ...(engineName === "firefox" ? {} : { isMobile: true }),
    });
    const p = await phone.newPage();
    watch(p);
    await p.goto(page.url());
    await p.locator("form input[type=password]").fill(token).catch(() => {});
    if (await p.locator("form button[type=submit]").count()) await p.locator("form button[type=submit]").click();
    await p.locator(".composer textarea").waitFor();
    await p.locator(".chat", { hasText: "There are 42 modules." }).first().waitFor();
    section(`a phone, ${w}x${h}`);
    console.log(`card beside the chat: ${await p.locator(".session-card-anchor").count()}`);
    await p.locator(".more-toggle").tap();
    await p.getByRole("button", { name: "Activity", exact: true }).tap();
    const sheet = p.locator(".session-card.sheet");
    await sheet.waitFor();
    // It slides in: measured once its animations (and its parent's) are done.
    await animationsOver(p);
    console.log(clean(await sheet.innerText()));
    console.log(await p.evaluate(() => {
      const s = document.querySelector(".session-card.sheet").getBoundingClientRect();
      const rows = [...document.querySelectorAll(".session-card.sheet button")]
        .filter(b => b.offsetParent)
        .map(b => b.getBoundingClientRect().height);
      return `inside the screen: ${s.left >= 0 && s.right <= innerWidth + 1 && s.bottom <= innerHeight + 1}; ` +
        `rows 44px or more: ${rows.every(h => h >= 44)} (${rows.length})`;
    }));
    await screenshot(`phone ${w}x${h} sheet`, p);
    await p.keyboard.press("Escape");
    await p.waitForSelector(".session-card.sheet", { state: "detached" });
    console.log("Esc closes it");
    await phone.close();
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
