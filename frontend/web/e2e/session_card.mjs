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
    tool_calls: [{ id: "s1", name: "subagent", arguments: { task: "Count to 50" } }],
  },
  ...Array(10).fill({ text: "1, 2, 3, …, 50." }),
]));

const git = (cwd, ...args) =>
  execFileSync("git", ["-c", "user.name=e2e", "-c", "user.email=e2e@example.com", ...args], { cwd, stdio: "ignore" });
writeFileSync(join(repo, "README.md"), "# Repo\n");
git(repo, "init", "-q", "-b", "main");
git(repo, "add", "README.md");
git(repo, "commit", "-q", "-m", "start");
git(repo, "worktree", "add", "-q", "-b", "feat/ui", feat);
writeFileSync(join(feat, "README.md"), "# Repo\n\nChanged.\n");

// A restored chain long enough to scroll on either phone. Its intermediate
// sessions are hidden, so their links must work without sidebar entries.
const sessions = join(home, ".prigh", "sessions");
mkdirSync(sessions, { recursive: true });
const chain = ["Review the module dependency graph and document all circular imports across libraries", "Imports", "Cycles", "Check libraries", "Report"];
const sessionId = i => `abcde0000000000${i}`;
chain.forEach((name, i) => {
  const id = sessionId(i);
  const lines = [["Header", { id, cwd: repo, created_at: "2026-10-01 10:00:00.000000Z",
    parent: i ? sessionId(i - 1) : undefined }]];
  let parent = null;
  for (const payload of [
    ["Name", { name }],
    ["Message", ["User", { text: name }]],
    ["Session_work", { status: [i === 1 ? "Blocked" : "Done"], reason: i === 1 ? "Waiting for your review" : "", delegated: i > 0 }],
  ]) {
    const entry = `${id.slice(1)}${lines.length}`;
    lines.push(["Entry", { id: entry, parent, at: 1790848800 + lines.length, payload }]);
    parent = entry;
  }
  writeFileSync(join(sessions, `20261001-100000000_${id}.jsonl`),
    lines.map(line => JSON.stringify(line)).join("\n") + "\n");
});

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

  await editor().fill("Count to 50 with a subagent");
  await editor().press("Enter");
  await page.locator(".chat", { hasText: "1, 2, 3, …, 50." }).first().waitFor();
  await idle();
  await open();
  await popup.locator(".quick-empty").waitFor();
  if (await popup.getByText("This session", {exact:true}).count() ||
      await popup.locator(".related-session, .session-tree").count() ||
      await popup.getByText("Subagents", {exact:true}).count() ||
      /\d+ agent/.test(await trigger.innerText()))
    throw new Error("Finished child shown as active");
  await screenshot("idle");
  await popup.locator(".quick-history").click();
  await popup.locator(".quick-finished").click();
  const child = popup.getByRole("button", { name: /^Count to 50, Done/ });
  if (await child.innerText() !== "Count to 50")
    throw new Error("Finished child should show only its name");
  await screenshot("single finished child");
  await child.click();
  await page.locator("#chat .note-text", { hasText: "Count to 50" }).waitFor();
  const childRow = page.locator(".sidebar .session.selected .session-title", { hasText: "Count to 50" });
  await command("/unhide");
  await childRow.waitFor();
  await command("/hide");
  await childRow.waitFor({ state: "detached" });
  await open();
  await popup.locator(".related-session", { hasText: "Parent" }).click();
  await page.locator("#chat", { hasText: "Count to 50 with a subagent" }).waitFor();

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
  if (await popup.locator(".session-card-job, .session-card-agent, .related-session").count())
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

  // A hidden child is still reachable from History after reloading the parent.
  await page.reload();
  await page.locator("#chat", { hasText: "Count to 50 with a subagent" }).waitFor();
  await open();
  await popup.locator(".quick-history").click();
  await popup.locator(".quick-finished").click();
  const finishedChild = popup.locator(".related-session", {hasText:"Count to 50"});
  await finishedChild.waitFor();
  await screenshot("finished child history");
  await finishedChild.click();
  await page.locator("#chat .note-text", {hasText:"Count to 50"}).waitFor();
  await page.locator("#chat", {hasText:"1, 2, 3, …, 50."}).waitFor();
  section("child session");
  console.log("composer:", await editor().count());
  console.log("visible task:", await page.locator("#chat .note-text").first().isVisible());
  await screenshot("child session");
  const childUrl = page.url();
  await page.reload();
  const owner = page.locator(".session-crumbs a[data-session-link]");
  await owner.waitFor();
  await owner.click();
  await page.locator("#chat", {hasText:"Count to 50 with a subagent"}).waitFor();
  console.log("returned to parent");
  if (await page.locator(".session-crumbs a, .session-crumbs [data-slot=breadcrumb-separator]").count())
    throw new Error("Root header should contain only the current title");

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

  const checkPath = async (p, label, touch) => {
    const deep = new URL(childUrl);
    const owners = p.locator(".session-owners a");
    const check = async (depth, atEnd = false) => {
      if (await p.evaluate(({ depth, atEnd, touch }) => {
        const list = document.querySelector(".session-owners > ol");
        const box = list.getBoundingClientRect();
        const title = document.querySelector(".chrome-title-text").getBoundingClientRect();
        const right = document.querySelector(".chrome-right, .chrome-tools").getBoundingClientRect();
        const links = [...list.querySelectorAll("a")];
        const slashes = [...document.querySelectorAll(".session-crumbs [data-slot=breadcrumb-separator]")];
        const slash = slashes.at(-1).getBoundingClientRect();
        const items = [...list.querySelectorAll("a, [data-slot=breadcrumb-separator]")];
        return document.documentElement.scrollWidth > innerWidth || title.width < 1 ||
          title.right > right.left || list.offsetHeight !== list.clientHeight ||
          (CSS.supports("scrollbar-width: none") && getComputedStyle(list).scrollbarWidth !== "none") ||
          slashes.length !== depth || slashes.some(s => s.textContent !== "/") ||
          slash.width < 1 || slash.left < box.right || slash.right > title.left ||
          (depth === 1 && links[0].scrollWidth <= links[0].clientWidth) ||
          (atEnd && links.at(-1).getBoundingClientRect().right > box.right + 1) ||
          items.some((item, i) => i > 0 &&
            item.getBoundingClientRect().left < items[i - 1].getBoundingClientRect().right - 0.5) ||
          links.some(a => {
            const r = a.getBoundingClientRect();
            return r.width < 44 || (touch && r.height < 44);
          });
      }, { depth, atEnd, touch })) throw new Error(`Breadcrumb layout failed on ${label} at depth ${depth}`);
    };
    deep.searchParams.set("session", sessionId(1));
    await p.goto(deep.href);
    await owners.first().waitFor();
    await check(1, true);
    await screenshot(`${label} long parent`, p);
    deep.searchParams.set("session", sessionId(chain.length - 1));
    await p.goto(deep.href);
    await owners.nth(chain.length - 2).waitFor();
    if ((await owners.allTextContents()).join("/") !== chain.slice(0, -1).join("/"))
      throw new Error("Ancestor order changed on reload");
    await check(chain.length - 1);
    if (touch) await owners.last().scrollIntoViewIfNeeded();
    else {
      await owners.first().focus();
      for (let i = 1; i < chain.length - 1; i++) await p.keyboard.press("Tab");
      // Tab can finish before the browser has scrolled the focused link into view.
      await p.waitForFunction(() => {
        const list = document.querySelector(".session-owners > ol");
        const last = list.querySelector("li:last-child a");
        return document.activeElement === last &&
          last.getBoundingClientRect().right <= list.getBoundingClientRect().right + 1;
      });
    }
    if (touch && engineName === "chromium") {
      await p.waitForFunction(() => {
        const list = document.querySelector(".session-owners > ol");
        const style = getComputedStyle(list);
        return list.scrollLeft >= 24 && style.maskImage !== "none" &&
          parseFloat(style.maskPosition) === 0;
      });
    }
    await check(chain.length - 1, true);
    await screenshot(`${label} nested`, p);
    if (touch) await owners.last().tap();
    else await p.keyboard.press("Enter");
    await p.locator(".chrome-title-text", { hasText: chain.at(-2) }).waitFor();
  };

  const parentUrl = page.url();
  const activityUrl = new URL(childUrl);
  activityUrl.searchParams.set("session", sessionId(0));
  await page.goto(activityUrl.href);
  await page.locator("#chat", { hasText: chain[0] }).waitFor();
  await command("!&echo indexing; sleep 600");
  await trigger.filter({ hasText: "1 job" }).waitFor();

  const checkActivity = async (p, label, touch) => {
    await p.goto(activityUrl.href);
    await p.locator("#chat", { hasText: chain[0] }).waitFor();
    const press = locator => touch ? locator.tap() : locator.click();
    if (touch) {
      await p.locator(".more-toggle").tap();
      await p.getByRole("button", { name: "Activity", exact: true }).tap();
    } else await open();
    const card = p.locator(".session-card:visible");
    const move = card.getByRole("button", { name: "Move to history" });
    const job = card.locator(".session-card-job.running");
    const group = name => card.locator(`[aria-controls=session-card-${name}-content]`);
    await move.waitFor();
    await job.waitFor();
    await animationsOver(p);
    if (await move.evaluate(b => {
      const r = b.getBoundingClientRect();
      return r.width < 44 || r.height < 44 || r.right > innerWidth ||
        b.title !== "Move to history" || b.closest(".related-session") ||
        b.closest(".session-card").scrollWidth > b.closest(".session-card").clientWidth;
    })) throw new Error("Move to history must be a separate, reachable control");
    await screenshot(`${label} activity`, p);
    await press(group("jobs"));
    await job.waitFor({ state: "hidden" });
    await move.waitFor();
    await press(group("jobs"));
    await press(group("subagents"));
    await move.waitFor({ state: "hidden" });
    await job.waitFor();
    await press(group("subagents"));
    await press(card.locator(".activity-pin"));
    await card.locator('.activity-pin[aria-pressed="true"]').waitFor();
    await animationsOver(p);
    const draft = p.locator(".composer textarea");
    await press(draft);
    await p.keyboard.type("Still here");
    if (await draft.inputValue() !== "Still here") throw new Error("Activity captured the draft");
    await move.waitFor();
    await screenshot(`${label} pinned`, p);
    if (touch) {
      await p.setViewportSize({ width: p.viewportSize().width, height: 380 });
      await p.waitForFunction(() => {
        const chat = document.querySelector(".chat-frame").getBoundingClientRect();
        const input = document.querySelector(".composer textarea").getBoundingClientRect();
        const panel = document.querySelector(".activity-pinned");
        return chat.height >= 48 && input.bottom <= innerHeight && input.top >= chat.bottom &&
          [...panel.querySelectorAll(".activity-pin, [aria-label='Close session activity']")].every(b => {
            const r = b.getBoundingClientRect();
            return r.width >= 44 && r.height >= 44 && r.bottom <= chat.top;
          });
      });
      await screenshot(`${label} keyboard`, p);
      await group("jobs").scrollIntoViewIfNeeded();
      if (!await card.evaluate(el => el.scrollTop > 0)) throw new Error("Pinned activity cannot scroll");
    }
    await draft.fill("");
    if (touch) {
      await press(card.getByRole("button", { name: "Close session activity" }));
      await card.waitFor({ state: "hidden" });
    } else {
      await move.click();
      await move.waitFor({ state: "hidden" });
      await job.waitFor();
      await card.locator(".quick-history").click();
      await card.locator(".quick-finished").click();
      await card.locator(".related-session", { hasText: chain[1] }).click();
      await p.locator("#chat", { hasText: chain[1] }).waitFor();
    }
  };

  // Phones: no card beside the chat; the ⋯ sheet opens it as a sheet.
  for (const [w, h] of [[390, 844], [320, 640]]) {
    const phone = await browser.newContext({
      viewport: { width: w, height: h },
      hasTouch: true,
      ...(engineName === "firefox" ? {} : { isMobile: true }),
    });
    const p = await phone.newPage();
    watch(p);
    await p.goto(parentUrl);
    await p.locator("form input[type=password]").fill(token).catch(() => {});
    if (await p.locator("form button[type=submit]").count()) await p.locator("form button[type=submit]").click();
    await p.locator(".composer textarea").waitFor();
    await p.locator(".chat", { hasText: "1, 2, 3, …, 50." }).first().waitFor();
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
    await sheet.getByRole("button", { name: /^History 3$/ }).tap();
    await sheet.getByRole("button", { name: /^Count to 50, Done/ }).waitFor();
    await screenshot(`phone ${w}x${h} history`, p);
    await p.keyboard.press("Escape");
    await p.waitForSelector(".session-card.sheet", { state: "detached" });
    console.log("Esc closes it");
    await p.goto(childUrl);
    const parentLink = p.locator(".session-crumbs a[data-session-link]");
    await parentLink.waitFor();
    if (await parentLink.evaluate(a => {
      const link = a.getBoundingClientRect();
      const title = document.querySelector(".chrome-title-text").getBoundingClientRect();
      return link.width < 44 || link.height < 44 || title.width < 1 ||
        title.right > document.querySelector(".chrome-right").getBoundingClientRect().left;
    })) throw new Error("Child breadcrumb does not fit the phone strip");
    await screenshot(`phone ${w}x${h} child`, p);
    await parentLink.tap();
    await p.locator("#chat", { hasText: "Count to 50 with a subagent" }).waitFor();
    await checkPath(p, `phone ${w}x${h}`, true);
    await checkActivity(p, `phone ${w}x${h}`, true);
    await p.setViewportSize({ width: w, height: h });
    if (engineName === "chromium" && w === 390) {
      await p.addInitScript(() => {
        const match = window.matchMedia.bind(window);
        window.matchMedia = q => q === "(display-mode: standalone)" ? match("all") : match(q);
      });
      const cdp = await phone.newCDPSession(p);
      await cdp.send("Emulation.setSafeAreaInsetsOverride", {
        insets: { top: 47, bottom: 34, left: 0, right: 0 },
      });
      await checkPath(p, "standalone", true);
      await checkActivity(p, "standalone", true);
    }
    await phone.close();
  }

  await checkPath(page, "desktop", false);
  await checkActivity(page, "desktop", false);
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
