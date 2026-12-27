// prigh-web on phones, by touch: at 390x844 and 320x640 (Chromium as a
// mobile browser, Firefox, which has no isMobile, with the viewport and
// touch), and as an installed PWA on a notched phone (Chromium: the safe
// area's insets emulated). On each screen (the chat, the ⋯ sheet, the
// drawer, the composer's menus, the settings' list and sections of it
// (scrolled to their switches), the files, a picker, the review page and
// its files) it prints whether the page overflows sideways, any control
// that is off screen, covered by another or smaller than a thumb (44px on
// its shorter side, 40px in the rows in [dense]), and inputs that iOS would
// zoom into (under 16px). Then:
// the one strip of chrome is under the notch and the composer over the home
// indicator, the settings go a level down and back by tap, and the keyboard
// (a shorter visual viewport) keeps the composer in view. The empty
// composer's "Working in ~/projects/demo on main." fits its one line there,
// and on a desktop (whole, and in a narrower window). Run by
// prigh_web.sh; prints normalised results (the expected output is in
// ENGINE.expected) and, with SHOTS, screenshots.
//
// Environment: PLAYWRIGHT_MODULE, PRIGH_BACKEND, SITE, TEST_DIR, TOKEN, and
// optionally SHOTS.
import { execFileSync, spawn } from "node:child_process";
import { mkdirSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { end } from "./end.mjs";
import { normalVerbosity } from "./verbose_prefs.mjs";
import { audit } from "./phone_audit.mjs";

const { chromium, firefox, webkit } = await import(process.env.PLAYWRIGHT_MODULE);

const [engineName, part] = process.argv.slice(2);
const engine = { chromium, firefox, webkit }[engineName];
if (!engine) throw new Error("usage: mobile.mjs chromium|firefox|webkit");
const { PRIGH_BACKEND: backend, SITE: site, TOKEN: token } = process.env;
const dir = join(process.env.TEST_DIR, "mobile");
const home = join(dir, "home");
normalVerbosity(home);
// Under the home directory, for the composer's "Working in ~/projects/demo".
const cwd = join(home, "projects", "demo");
mkdirSync(home, { recursive: true });
mkdirSync(join(cwd, "src"), { recursive: true });
writeFileSync(join(cwd, "server.ml"), "let port = 8080\n");
writeFileSync(join(cwd, "README.md"), "# demo\n");
// A repository with a change, for the review page.
const git = (...args) => execFileSync("git", args, {
  cwd,
  env: {
    ...process.env, GIT_CONFIG_GLOBAL: "/dev/null", GIT_CONFIG_NOSYSTEM: "1",
    GIT_AUTHOR_NAME: "t", GIT_AUTHOR_EMAIL: "t@t", GIT_COMMITTER_NAME: "t", GIT_COMMITTER_EMAIL: "t@t",
  },
});
git("init", "-q", "-b", "main");
git("add", "-A");
git("commit", "-qm", "start");
writeFileSync(join(cwd, "README.md"), "# demo\n\nA change to review.\n");
setTimeout(() => { console.error("mobile.mjs: timed out"); process.exit(2); }, 280000).unref();

const long = "/home/someone/projects/a-very-long-directory-name/with/many/levels/of/nesting/and-a-file-name-without-breaks.ml";
writeFileSync(
  join(dir, "script.json"),
  JSON.stringify([
    { thinking: "The port is probably a literal.", text: "Looking at the server first.",
      tool_calls: [{ id: "r1", name: "read", arguments: { path: "server.ml" } }] },
    { text: `It is a literal in \`${long}\`. Here is a long URL: https://example.com/${"x".repeat(90)}`,
      tool_calls: [{ id: "b1", name: "bash", arguments: { command: `cat server.ml && echo ${"y".repeat(120)}` } }] },
    { text: "Done.\n\n```\n" + "let configured_port = Sys.getenv_opt \"PORT\" |> Option.value ~default:\"8080\" |> int_of_string\n" + "```" },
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
const section = label => console.log(`=== ${engineName}: mobile: ${label} ===`);

// What is wrong on the screen now, as stable lines (empty: nothing).
// Every choice control fits its card, each choice whole (none clipped or
// on top of another), and no row has a gap between its words and control.
const choicesFit = page => page.evaluate(() => {
  const bad = [];
  for (const seg of document.querySelectorAll(".settings-panel .segmented")) {
    const card = seg.closest(".settings-card").getBoundingClientRect();
    const s = seg.getBoundingClientRect();
    if (s.left < card.left - 0.5 || s.right > card.right + 0.5) bad.push(`${seg.getAttribute("aria-label")} past its card`);
    for (const b of seg.querySelectorAll(".segment")) {
      const r = b.getBoundingClientRect();
      if (r.left < s.left - 0.5 || r.right > s.right + 0.5 || r.bottom > s.bottom + 0.5) bad.push(`${b.innerText.split("\n")[0]} clipped`);
      if (b.scrollWidth > b.clientWidth + 1) bad.push(`${b.innerText.split("\n")[0]} overflows`);
      if (r.height < 43.5) bad.push(`${b.innerText.split("\n")[0]} under 44px`);
    }
    const row = seg.closest(".setting");
    const text = row.querySelector(".setting-text").getBoundingClientRect();
    if (s.top - text.bottom > 24) bad.push(`${seg.getAttribute("aria-label")}: a ${Math.round(s.top - text.bottom)}px gap`);
  }
  const list = document.querySelector(".settings-panel .choice-list");
  const one = list && new Set([...list.querySelectorAll(".segment")].map(b => Math.round(b.getBoundingClientRect().left))).size === 1;
  return `choice controls fit: ${bad.length ? bad.join("; ") : "true"}` + (list ? `; the status styles a list: ${one}` : "");
});
// The chrome's pieces don't overlap each other or the transcript.
const chrome = page => page.evaluate(() => {
  const r = s => document.querySelector(s)?.getBoundingClientRect();
  const strip = r(".chat-chrome");
  const chat = r("#chat");
  const composer = r(".composer");
  const parts = [...document.querySelectorAll(".chat-chrome .chrome-left > *, .chat-chrome .chrome-center > *, .chat-chrome .chrome-right > *")]
    .map(e => e.getBoundingClientRect()).filter(b => b.width > 0);
  let overlap = false;
  for (let i = 0; i < parts.length; i++) for (let j = i + 1; j < parts.length; j++) {
    const a = parts[i], b = parts[j];
    if (a.left < b.right - 0.5 && b.left < a.right - 0.5) overlap = true;
  }
  return [
    `strip: ${strip ? `${Math.round(strip.top)} to ${Math.round(strip.bottom)}` : "none"}; its pieces overlap: ${overlap}`,
    `the transcript starts under it: ${chat && strip ? chat.top >= strip.bottom - 0.5 : "?"}`,
    `the composer ends at ${composer ? Math.round(innerHeight - composer.bottom) : "?"}px from the bottom`,
  ].join("\n");
});

// The active session's folder, branch, host, model and context share a row.
// Check their actual hit areas, including when only the branch icon fits.
const where = page => page.evaluate(() => {
  const editor = document.querySelector("#editor");
  const line = document.querySelector(".composer-where");
  if (!line) return `no line; placeholder: ${editor.placeholder}`;
  const path = line.querySelector(".where-path"), branch = line.querySelector(".where-branch");
  const cut = e => { const t = e.querySelector(".truncate"); return t.scrollWidth > t.clientWidth + 1 ? " (cut)" : ""; };
  const l = line.getBoundingClientRect(), box = document.querySelector(".composer-box").getBoundingClientRect();
  const footer = line.closest(".composer-footer");
  const controls = [path, branch, ...footer.querySelectorAll(".host-chip, .model-chip, .context-ring-anchor > .context-ring")];
  const parts = controls.filter(Boolean).map(e => e.getBoundingClientRect()).filter(r => r.width);
  const oneLine = parts.every(r => Math.abs(r.top + r.height / 2 - parts[0].top - parts[0].height / 2) < 3);
  if (!oneLine || parts.some((r, i) => r.left < box.left - 1 || r.right > box.right + 1 ||
      (i > 0 && r.left < parts[i - 1].right - 1))) throw new Error("Composer controls wrap, overlap or overflow");
  const branchName = branch && (branch.innerText.trim() || `icon (${branch.textContent.trim()})`);
  const mono = getComputedStyle(line).fontFamily.includes("Mono");
  return [
    `folder: ${path.innerText.trim()}${cut(path)}`,
    `branch: ${branch ? `${branchName}${cut(branch)}` : "none"}`,
    `one line: ${oneLine}; inside the composer: ${l.left >= box.left - 1 && l.right <= box.right + 1}; mono: ${mono}`,
    `placeholder: ${editor.placeholder}`,
  ].join("\n");
});

const shoot = async (page, tag) => {
  if (!process.env.SHOTS) return;
  if (part !== "fold") await page.waitForTimeout(250);
  await page.screenshot({ path: join(process.env.SHOTS, `mobile-${engineName}-${tag}.png`) });
};

// SCRIPTS=mobile:fold only. Keep the same page and unsent draft throughout.
const fold = async (page, editor) => {
  const draft = "Keep the default port at 8080.";
  await editor.tap();
  await editor.fill(draft);
  await page.locator(".composer .send:enabled").waitFor();
  const check = async (label, width, height) => {
    section(`fold: ${label} ${width}x${height}`);
    await page.setViewportSize({ width, height });
    await page.waitForFunction(({ width, height }) => {
      const chat = document.querySelector("#chat");
      const app = document.querySelector(".app");
      return innerWidth === width && app && Math.abs(app.clientHeight - height) <= 1
        && chat && chat.scrollHeight - chat.scrollTop - chat.clientHeight <= 2;
    }, { width, height });
    await shoot(page, `fold-${label}`);
    if (!await page.locator(".app.narrow").count()) throw new Error("Lost touch drawer layout");
    if (label === "keyboard" && !await editor.evaluate(e => e === document.activeElement))
      throw new Error("Lost editor focus with keyboard open");
    if (await editor.inputValue() !== draft) throw new Error("Lost draft");
    const issues = await audit(page);
    if (issues !== "ok") throw new Error(issues);
    // The audit skips vertically clipped controls inside scrollers. Check
    // before any tap, which could scroll an unreachable control into view.
    for (const selector of ["#editor", ".composer .model-chip", ".composer .send"]) {
      const reachable = await page.locator(selector).evaluate(e => {
        const r = e.getBoundingClientRect();
        return r.left >= 0 && r.right <= innerWidth + 1 && r.top >= 0
          && r.bottom <= (window.visualViewport?.height ?? innerHeight) + 1
          && e.contains(document.elementFromPoint(r.left + r.width / 2, r.top + r.height / 2));
      });
      if (!reachable) throw new Error(`Cannot tap ${selector}`);
    }
    console.log("ok");
  };
  await check("phone", 390, 844);
  await check("unfolded", 840, 800);
  await page.getByRole("button", { name: "Panels and settings" }).tap();
  await page.locator(".chrome-menu .settings-row").waitFor();
  await shoot(page, "fold-panels");
  const issues = await audit(page);
  if (issues !== "ok") throw new Error(issues);
  await page.keyboard.press("Escape");
  await page.locator(".chrome-menu").waitFor({ state: "hidden" });
  await check("rotated", 800, 840);
  await editor.tap();
  await check("keyboard", 800, 462);
  await check("refolded", 390, 844);
};

let first = true;
let sessionUrl = null;
const visit = async (w, h, { safe = false } = {}) => {
  const tag = `${w}x${h}${safe ? "-pwa" : ""}`;
  const options = { viewport: { width: w, height: h }, hasTouch: true };
  if (engineName !== "firefox") options.isMobile = true;
  const context = await browser.newContext(options);
  context.setDefaultTimeout(20000);
  const page = await context.newPage();
  page.on("console", m => { if (m.type() === "error" && !/favicon\.ico|interactive-widget|WebSocket/.test(m.text())) errors.push(`console: ${m.text()}`); });
  page.on("pageerror", e => errors.push(`page: ${e.message}`));
  if (safe) {
    const cdp = await context.newCDPSession(page);
    await cdp.send("Emulation.setSafeAreaInsetsOverride", { insets: { top: 47, bottom: 34, left: 0, right: 0 } });
  }
  await page.goto(sessionUrl ?? url, { timeout: 60000 });
  await page.locator("form input[type=password]").fill(token);
  await page.locator("form button[type=submit]").tap();
  const editor = page.locator(".composer textarea");
  await editor.waitFor();
  await page.addStyleTag({ content: ".toasts, .toast { display: none !important; } *, *::before, *::after { animation: none !important; transition: none !important; }" });
  if (first) {
    first = false;
    if (await editor.evaluate(e => e === document.activeElement))
      throw new Error("Mobile session opened with the composer focused");
    await editor.tap();
    if (!await editor.evaluate(e => e === document.activeElement))
      throw new Error("Tapping the composer did not focus it");
    await editor.fill("make the port configurable");
    await editor.press("Enter");
    await page.waitForFunction(() => document.querySelector("#chat")?.innerText.includes("Done."), null, { timeout: 60000 });
    sessionUrl = page.url();
  } else {
    await page.waitForFunction(() => document.querySelector("#chat")?.innerText.includes("Done."));
    if (await editor.evaluate(e => e === document.activeElement))
      throw new Error("Reopening the session focused the mobile composer");
  }
  if (part === "fold") {
    await fold(page, editor);
    return context.close();
  }
  const step = async (label, f) => {
    if (f) await f();
    await page.waitForTimeout(150);
    section(`${tag}: ${label}`);
    console.log(await audit(page));
    await shoot(page, `${tag}-${label.replace(/[^a-z0-9]+/gi, "-")}`);
  };
  const close = async () => {
    await page.keyboard.press("Escape");
    await page.waitForTimeout(150);
  };

  await step("the chat");
  section(`${tag}: where the session works`);
  console.log(await where(page));
  section(`${tag}: the chrome`);
  console.log(await chrome(page));

  await step("the ⋯ sheet", () => page.getByRole("button", { name: "Panels and settings" }).tap());
  section(`${tag}: the sheet's rows`);
  console.log(await page.locator(".chrome-menu .sheet-row-name").evaluateAll(es => es.map(e => e.innerText).join(", ")));
  // Settings from the sheet, by tap: the list, a section, back.
  await page.locator(".chrome-menu .settings-row").tap();
  await step("the settings' list");
  section(`${tag}: the settings`);
  console.log(await page.locator(".settings-home-name").evaluateAll(es => es.map(e => e.innerText).join(", ")));
  await page.locator(".settings-home-row[data-settings-tab=appearance]").tap();
  await step("settings: appearance");
  console.log(`title: ${await page.locator(".modal-head h2").innerText()}; back: ${await page.locator(".modal-back").getAttribute("title")}`);
  console.log(await choicesFit(page));
  if (safe) await page.locator(".modal-head").evaluate(head => {
    // Simulate side cutouts without rotating away from this settings section.
    head.style.setProperty("--safe-l", "48px");
    head.style.setProperty("--safe-r", "36px");
    for (const button of head.querySelectorAll("button")) {
      const { left, right } = button.getBoundingClientRect();
      if (left < 48 || right > innerWidth - 36)
        throw new Error(`Settings header button under a cutout: ${left}..${right}`);
    }
    head.style.removeProperty("--safe-l");
    head.style.removeProperty("--safe-r");
  });
  await page.locator(".modal-back").tap();
  await page.locator(".settings-home").waitFor();
  console.log(`back to the list: ${await page.locator(".settings-home-row").count() > 0}`);
  await page.locator(".settings-home-row[data-settings-tab=models]").tap();
  await step("settings: models");
  console.log(await choicesFit(page));
  // Its switches, further down: the audit measures what is on screen.
  await step("settings: models, at its switches", () => page.locator(".setting.mask .switch").scrollIntoViewIfNeeded());
  await page.locator(".modal-back").tap();
  await page.locator(".settings-home").waitFor();
  await step("settings: usage", async () => {
    await page.locator(".settings-home-row[data-settings-tab=usage]").tap();
    await page.locator(".setting.auto-resume .switch").waitFor();
  });
  await page.getByRole("button", { name: "Close" }).first().tap();
  await page.waitForSelector(".modal", { state: "detached" });

  await step("the drawer", () => page.getByRole("button", { name: "Sessions" }).first().tap());
  await page.locator(".sidebar-actions").evaluate(row => {
    const drawer = row.closest(".sidebar");
    const inset = parseFloat(getComputedStyle(drawer).getPropertyValue("--safe-l")) || 0;
    if (row.getBoundingClientRect().left - drawer.getBoundingClientRect().left > inset + 1)
      throw new Error("Unexpected extra drawer gutter");
    const [start, search, select] = [...row.querySelectorAll("button")].map(b => b.getBoundingClientRect());
    if (search.left - start.right > 5 || start.right > search.left ||
        search.width < 44 || select.width < 44 || start.width < row.clientWidth - 118)
      throw new Error("New session should fill the row beside Search and Select");
  });
  const actions = page.locator(".sidebar-actions");
  const select = actions.getByRole("button", { name: "Select", exact: true });
  const cancel = actions.getByRole("button", { name: "Cancel", exact: true });
  // Compare layout positions without the one-pixel press animation.
  const position = button => button.evaluate(el => ({
    x: el.offsetLeft, y: el.offsetTop, width: el.offsetWidth, height: el.offsetHeight,
  }));
  const startBox = await position(select);
  await select.tap();
  await cancel.waitFor();
  const cancelBox = await position(cancel);
  if (cancelBox.height < 44 || cancelBox.width < 44 ||
      startBox.x !== cancelBox.x || startBox.y !== cancelBox.y)
    throw new Error("Cancel should stay in the Select button's place");
  await shoot(page, tag + "-selecting");
  await cancel.tap();
  await select.waitFor();
  await step("the control centre", async () => {
    await page.locator("#control-open").tap();
    await page.locator("#control-centre").waitFor();
    await page.locator("#control-input").evaluate(input => {
      if (input.placeholder !== "Search prigh…" ||
          input.getAttribute("aria-label") !== "Search sessions, settings and commands")
        throw new Error("Expected a short phone hint and the full accessible name");
    });
  });
  await step("the control centre: a setting's values", async () => {
    await page.locator("#control-input").fill("set verbosity");
    await page.locator(".control-row.selected", { hasText: "Set verbosity" }).waitFor();
    await page.locator(".control-row.selected").tap();
    await page.locator(".control-crumb").waitFor();
    if (await page.locator("#control-input").getAttribute("placeholder") !== "Filter…")
      throw new Error("Expected a short filter hint alongside the crumb");
  });
  await close();
  await page.waitForSelector("#control-centre", { state: "detached" });
  await page.locator(".scrim").tap({ position: { x: w - 10, y: h / 2 } });
  await page.waitForTimeout(250);

  await step("the model menu", () => page.locator(".composer .model-chip").tap());
  section(`${tag}: the model menu is a sheet`);
  console.log(await page.evaluate(() => {
    const r = document.querySelector("#chip-popover")?.getBoundingClientRect();
    return r ? `full width: ${Math.round(r.width) === innerWidth}; at the bottom: ${Math.abs(r.bottom - innerHeight) < 1}` : "no menu";
  }));
  if (w === 320) await page.locator(".model-menu").evaluate(sheet => {
    sheet.style.setProperty("--vvh", "210px");
    sheet.style.setProperty("--safe-r", "40px");
    const body = sheet.querySelector(".model-menu-body");
    const list = sheet.querySelector(".model-list");
    if ((list && list.clientHeight < 44) || getComputedStyle(body).overflowY !== "auto")
      throw new Error("Model results clipped with the keyboard open");
    if (sheet.querySelector(".popover-search").getBoundingClientRect().right > innerWidth - 40)
      throw new Error("Model search under the right cutout");
    sheet.style.removeProperty("--vvh");
    sheet.style.removeProperty("--safe-r");
  });
  await close();

  await step("/ completion", () => editor.fill("/"));
  await editor.fill("");

  await step("the files", async () => {
    await page.getByRole("button", { name: "Panels and settings" }).tap();
    await page.locator(".chrome-menu .files-sheet-row").tap();
    await page.locator(".files-panel").waitFor();
  });
  await step("the review page", async () => {
    await page.locator(".files-panel .files-head .review-open").tap();
    await page.locator(".review-page").waitFor();
  });
  await step("the review's files", async () => {
    await page.locator("#review-files-toggle").tap();
    await page.locator(".review-files").waitFor();
  });
  await page.keyboard.press("Alt+r");
  await page.locator(".review-page").waitFor({ state: "detached" });
  if (await page.locator(".files-panel").count())
    await page.getByRole("button", { name: "Close files" }).tap();

  // The keyboard: the visual viewport shrinks (as a phone's keyboard does);
  // the composer stays in it.
  if (engineName !== "firefox") {
    section(`${tag}: the keyboard`);
    await editor.focus();
    const following = height => page.waitForFunction(height => {
      const chat = document.querySelector("#chat");
      return Math.abs(document.querySelector(".app").clientHeight - height) <= 1 &&
        chat.scrollHeight - chat.scrollTop - chat.clientHeight <= 2;
    }, height);
    await following(h);
    if (engineName === "chromium") {
      const cdp = await context.newCDPSession(page);
      await cdp.send("Emulation.setVisibleSize", { width: w, height: Math.round(h * 0.55) }).catch(() => {});
    }
    await page.setViewportSize({ width: w, height: Math.round(h * 0.55) });
    await following(Math.round(h * 0.55));
    console.log(await page.evaluate(() => {
      const c = document.querySelector(".composer").getBoundingClientRect();
      const vh = window.visualViewport?.height ?? innerHeight;
      return `the composer in view: ${c.bottom <= vh + 1 && c.top >= 0}`;
    }));
    console.log(await where(page));
    await shoot(page, `${tag}-keyboard`);
  }
  await context.close();
};

// A desktop: the line whole, then in a narrower window cut.
const desktop = async () => {
  const context = await browser.newContext({ viewport: { width: 1280, height: 800 } });
  const page = await context.newPage();
  page.on("pageerror", e => errors.push(`page: ${e.message}`));
  await page.goto(sessionUrl, { timeout: 60000 });
  await page.locator("form input[type=password]").fill(token);
  await page.locator("form button[type=submit]").click();
  await page.waitForFunction(() => document.querySelector("#chat")?.innerText.includes("Done."));
  for (const width of [1280, 760]) {
    await page.setViewportSize({ width, height: 800 });
    await page.waitForTimeout(150);
    section(`desktop ${width}: where the session works`);
    console.log(await where(page));
    if (process.env.SHOTS)
      await page.locator(".composer").screenshot({ path: join(process.env.SHOTS, `mobile-${engineName}-desktop-${width}-composer.png`) });
  }
  await page.locator("#editor").fill("typing");
  section("desktop: typing");
  console.log(await where(page));
  await context.close();
};

try {
  await visit(390, 844);
  if (part !== "fold") {
    await visit(320, 640);
    if (engineName === "chromium") await visit(390, 844, { safe: true });
    await desktop();
  }
  if (errors.length) {
    if (part === "fold") process.exitCode = 1;
    section("errors");
    console.log(errors.join("\n"));
  }
} catch (e) {
  console.log(`FAILED: ${e.stack}\n${errors.join("\n")}`);
  process.exitCode = 1;
} finally {
  await end(() => browser.close(), () => server.kill());
}
