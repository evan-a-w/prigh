// Resilient message delivery across short WebSocket disconnects:
// 1. Drop before backend receipt -> shows "Reconnecting...", then honest
//    "Not confirmed" with Retry / Edit / Dismiss; Retry re-sends with the same
//    client_message_id and confirms once.
// 2. Drop after backend receipt, before ack reaches the browser -> shows
//    "Reconnecting...", reconciles silently on reconnect with no duplicate
//    and no false "Not confirmed".
// 3. Repeat disconnect during resync -> survives without losing the pending
//    delivery; Edit restores the draft cleanly.
// 4. Session switching -> pending/unconfirmed delivery in session A never
//    leaks into session B, and reconciles/retries when returning to session A.
// 5. Phone viewports (390x844 and 320x640 with isMobile + hasTouch) -> all
//    recovery controls >= 44px tall and zero horizontal overflow.
import { spawn } from "node:child_process";
import { mkdirSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { end } from "./end.mjs";
import { normalVerbosity } from "./verbose_prefs.mjs";

const { chromium, firefox, webkit } = await import(process.env.PLAYWRIGHT_MODULE);

const [engineName] = process.argv.slice(2);
const engine = { chromium, firefox, webkit }[engineName];
if (!engine) throw new Error("usage: reconnect_delivery.mjs chromium|firefox|webkit");
const { PRIGH_BACKEND: backend, SITE: site, TOKEN: token } = process.env;
const dir = join(process.env.TEST_DIR, "reconnect_delivery");
const home = join(dir, "home");
normalVerbosity(home);
const cwd = join(dir, "cwd");
mkdirSync(home, { recursive: true });
mkdirSync(cwd, { recursive: true });

writeFileSync(
  join(dir, "script.json"),
  JSON.stringify([
    { text: "Reply 1: initial greeting." },
    { text: "Reply 2: delivered after safe retry." },
    { text: "Reply 3: delivered despite dropped ack." },
    { text: "Reply 4: delivered after edit and resend." },
    { text: "Reply 5: session A retry confirmed." },
    { text: "Reply 6: mobile check." },
  ]),
);

const startServer = () =>
  new Promise((resolve, reject) => {
    const server = spawn(
      backend,
      [
        "serve",
        "-web",
        "127.0.0.1:0",
        "-web-root",
        site,
        "-faux-script",
        join(dir, "script.json"),
        "-token",
        token,
        "-cwd",
        cwd,
      ],
      { env: { ...process.env, HOME: home }, stdio: ["ignore", "ignore", "pipe"] },
    );
    let err = "";
    const timer = setTimeout(() => reject(new Error(`backend did not start:\n${err}`)), 30000);
    server.stderr.on("data", data => {
      err += data;
      const m = err.match(/^prigh: prigh-web on (\S+)$/m);
      if (m) {
        clearTimeout(timer);
        resolve({ server, url: m[1] });
      }
    });
    server.on("exit", code => {
      clearTimeout(timer);
      reject(new Error(`backend exited (${code}):\n${err}`));
    });
  });

const { server, url } = await startServer();
const stopServer = () =>
  new Promise(resolve => {
    server.removeAllListeners("exit");
    if (server.exitCode !== null || server.signalCode !== null) return resolve();
    const timer = setTimeout(() => { server.kill("SIGKILL"); }, 5000);
    server.on("exit", () => { clearTimeout(timer); resolve(); });
    server.kill();
  });

const browser = await engine.launch({
  headless: true,
  args: engineName === "chromium" ? ["--no-sandbox", "--disable-dev-shm-usage", "--disable-gpu"] : [],
});

const section = label => console.log(`=== ${engineName}: reconnect_delivery: ${label} ===`);
let shot = 0;
const screenshot = async (page, label) => {
  if (!process.env.SHOTS) return;
  shot++;
  await page.screenshot({
    animations: "disabled",
    path: join(
      process.env.SHOTS,
      `${engineName}-reconnect-delivery-${String(shot).padStart(2, "0")}-${label.replace(/\W+/g, "-")}.png`,
    ),
  });
};

const wsInterceptorScript = () => {
  const Real = window.WebSocket;
  window.__e2eDrop = null; // "before_send" | "after_receipt" | null
  window.__e2eDropResync = 0;
  window.__e2ePromptIds = [];
  window.WebSocket = class extends Real {
    constructor(wsUrl, protocols) {
      super(wsUrl, protocols);
      this.__e2eSwallow = false;
      this.addEventListener(
        "message",
        ev => {
          if (this.__e2eSwallow) {
            ev.stopImmediatePropagation();
          }
        },
        true,
      );
    }
    send(data) {
      let msg = null;
      try {
        msg = JSON.parse(data);
      } catch {}
      if (msg && msg.method === "prompt") {
        if (msg.params && msg.params.client_message_id) {
          window.__e2ePromptIds.push(msg.params.client_message_id);
        }
        if (window.__e2eDrop === "before_send") {
          window.__e2eDrop = null;
          // Drop before sending to backend so backend never sees the message.
          this.__e2eSwallow = true;
          this.close(4000, "e2e drop before send");
          return;
        }
        if (window.__e2eDrop === "after_receipt") {
          window.__e2eDrop = null;
          // Forward to backend, then swallow the backend's ack/events and drop
          // once the backend replies (proving receipt happened first).
          super.send(data);
          this.addEventListener(
            "message",
            ev => {
              this.__e2eSwallow = true;
              ev.stopImmediatePropagation();
              this.close(4001, "e2e drop after receipt");
            },
            { capture: true, once: true },
          );
          return;
        }
      }
      if (msg && msg.method === "get_pending" && window.__e2eDropResync > 0) {
        window.__e2eDropResync--;
        this.__e2eSwallow = true;
        this.close(4002, "e2e drop during resync");
        return;
      }
      return super.send(data);
    }
  };
};

const errors = [];
const watchErrors = page => {
  page.on("console", m => {
    if (
      m.type() === "error" &&
      !/favicon\.ico|interactive-widget|WebSocket|ERR_CONNECTION_REFUSED/.test(m.text())
    ) {
      errors.push(`console: ${m.text()}`);
    }
  });
  page.on("pageerror", e => errors.push(`page: ${e.message}`));
};

const signIn = async (page, target = url) => {
  await page.goto(target);
  await page.waitForSelector("form input[type=password]");
  await page.locator("form input[type=password]").fill(token);
  await page.locator("form button[type=submit]").click();
  await page.locator(".composer textarea").waitFor();
};

try {
  // ---- Desktop flow
  const context = await browser.newContext({ viewport: { width: 1280, height: 800 } });
  context.setDefaultTimeout(20000);
  const page = await context.newPage();
  watchErrors(page);
  await page.addInitScript(wsInterceptorScript);

  await signIn(page);
  const composer = page.locator(".composer textarea");
  const idle = () => page.waitForFunction(() => !document.querySelector(".streaming, .btn.stop"));

  // Warm up session A with a normal turn.
  await composer.fill("Hello session A");
  await composer.press("Enter");
  await page.waitForFunction(() => document.body.innerText.includes("Reply 1: initial greeting."));
  await idle();
  const sessionAUrl = page.url();

  // A toast may cover a button even when the whole row is on screen.
  const checkRecovery = async page => {
    const blocked = await page.locator(".entries.echoes .delivery-action").evaluateAll(buttons =>
      buttons.filter(button => {
        const box = button.getBoundingClientRect();
        return !button.contains(document.elementFromPoint(box.x + box.width / 2, box.y + box.height / 2));
      }).map(button => button.innerText),
    );
    if (blocked.length) throw new Error("Covered recovery actions: " + blocked.join(", "));
  };

  // 1. Drop BEFORE receipt -> Not confirmed -> Retry with SAME client_message_id.
  section("drop before receipt then safe retry");
  await page.evaluate(() => {
    window.__e2ePromptIds = [];
    window.__e2eDrop = "before_send";
  });
  await composer.fill("Message dropped before receipt");
  await composer.press("Enter");
  await page.locator(".entries.echoes .delivery-unconfirmed").waitFor();
  const status1 = await page.locator(".entries.echoes .delivery-status").innerText();
  const buttons1 = await page.locator(".entries.echoes .delivery-action").allInnerTexts();
  const styles1 = await page.evaluate(() => {
    const status = document.querySelector(".entries.echoes .delivery-status");
    const primary = document.querySelector(".entries.echoes .delivery-action.primary");
    const ss = status ? getComputedStyle(status) : null;
    const ps = primary ? getComputedStyle(primary) : null;
    return {
      statusVisible: !!ss && parseFloat(ss.opacity) >= 0.99,
      primaryContrast: !!ps && ps.color !== ps.backgroundColor,
    };
  });
  console.log(`status: ${status1}`);
  console.log(`buttons: ${buttons1.join(", ")}`);
  console.log(`status visible: ${styles1.statusVisible}, primary contrast: ${styles1.primaryContrast}`);
  await screenshot(page, "desktop-unconfirmed");
  await checkRecovery(page);

  await page.locator(".entries.echoes .delivery-action", { hasText: "Retry" }).click();
  await page.waitForFunction(() =>
    document.body.innerText.includes("Reply 2: delivered after safe retry."),
  );
  await idle();
  const echoesAfterRetry = await page.locator(".entries.echoes .msg.user.sending").count();
  const sameId = await page.evaluate(
    () =>
      window.__e2ePromptIds.length === 2 &&
      window.__e2ePromptIds[0] === window.__e2ePromptIds[1],
  );
  const countDroppedText = await page.evaluate(
    () =>
      Array.from(document.querySelectorAll(".entries:not(.echoes) .msg.user .bubble")).filter(
        el => el.innerText.trim() === "Message dropped before receipt",
      ).length,
  );
  console.log(`echoes remaining: ${echoesAfterRetry}`);
  console.log(`same client_message_id on retry: ${sameId}`);
  console.log(`confirmed user bubbles: ${countDroppedText}`);

  // 2. Drop AFTER receipt, BEFORE ack -> reconciles cleanly with no duplicate.
  section("drop after receipt before ack");
  await page.evaluate(() => {
    window.__e2eDrop = "after_receipt";
  });
  await composer.fill("Message received before drop");
  await composer.press("Enter");
  await page.waitForFunction(() =>
    document.body.innerText.includes("Reply 3: delivered despite dropped ack."),
  );
  await idle();
  const echoesAfterAckDrop = await page.locator(".entries.echoes .msg.user.sending").count();
  const countAckDropText = await page.evaluate(
    () =>
      Array.from(document.querySelectorAll(".entries:not(.echoes) .msg.user .bubble")).filter(
        el => el.innerText.trim() === "Message received before drop",
      ).length,
  );
  console.log(`echoes remaining: ${echoesAfterAckDrop}`);
  console.log(`confirmed user bubbles: ${countAckDropText}`);

  // 3. Repeat disconnect during resync -> survives, then Edit restores draft.
  section("repeat reconnect then edit");
  await page.evaluate(() => {
    window.__e2eDrop = "before_send";
    window.__e2eDropResync = 1;
  });
  await composer.fill("Draft through repeat drops");
  await composer.press("Enter");
  await page.locator(".entries.echoes .delivery-unconfirmed").waitFor();
  await page.locator(".entries.echoes .delivery-action", { hasText: "Edit" }).click();
  await page.waitForFunction(
    () =>
      document.querySelector(".composer textarea")?.value === "Draft through repeat drops" &&
      document.querySelectorAll(".entries.echoes .msg.user.sending").length === 0,
  );
  const restoredDraft = await composer.inputValue();
  const echoesAfterEdit = await page.locator(".entries.echoes .msg.user.sending").count();
  console.log(`restored draft: ${restoredDraft}`);
  console.log(`echoes after edit: ${echoesAfterEdit}`);
  await composer.press("Enter");
  await page.waitForFunction(() =>
    document.body.innerText.includes("Reply 4: delivered after edit and resend."),
  );
  await idle();

  // 4. Session switching isolation: unconfirmed in session A never leaks to B.
  section("session switch isolation");
  await page.evaluate(() => {
    window.__e2eDrop = "before_send";
  });
  await composer.fill("Only for session A");
  await composer.press("Enter");
  await page.locator(".entries.echoes .delivery-unconfirmed").waitFor();

  // Open a brand new session B (new-session screen).
  await page.locator(".new-session").click();
  await page.waitForFunction(
    () =>
      !document.querySelector(".new-session.opening, .session-item.selected") &&
      !!document.querySelector(".hero"),
  );
  const echoesInB = await page.locator(".entries.echoes .msg.user.sending").count();
  console.log(`echoes leaked into session B: ${echoesInB}`);

  // Return to session A via sidebar and retry there.
  await page.locator(".sidebar .session-item").filter({ hasText: "Hello session A" }).first().click();
  await page.locator(".entries.echoes .delivery-unconfirmed").waitFor();
  const textBackInA = await page.locator(".entries.echoes .bubble").innerText();
  console.log(`back in session A: ${textBackInA}`);
  await page.locator(".entries.echoes .delivery-action", { hasText: "Retry" }).click();
  await page.waitForFunction(() =>
    document.body.innerText.includes("Reply 5: session A retry confirmed."),
  );
  await idle();
  const echoesAfterARetry = await page.locator(".entries.echoes .msg.user.sending").count();
  console.log(`session A echoes after retry: ${echoesAfterARetry}`);

  await context.close();

  // 5. Phone viewports: 390x844 and 320x640 with isMobile + hasTouch + safe-area insets.
  for (const [w, h] of [
    [390, 844],
    [320, 640],
  ]) {
    section(`phone ${w}x${h}`);
    const pCtx = await browser.newContext({
      viewport: { width: w, height: h },
      isMobile: engineName !== "firefox",
      hasTouch: true,
    });
    pCtx.setDefaultTimeout(20000);
    const pPage = await pCtx.newPage();
    if (engineName === "chromium") {
      const cdp = await pCtx.newCDPSession(pPage);
      await cdp
        .send("Emulation.setSafeAreaInsetsOverride", {
          insets: { top: 47, bottom: 34, left: 0, right: 0 },
        })
        .catch(() => {});
    }
    watchErrors(pPage);
    await pPage.addInitScript(wsInterceptorScript);
    await signIn(pPage, sessionAUrl);
    await pPage.waitForFunction(() => document.body.innerText.includes("Reply 1: initial greeting."));
    const pComposer = pPage.locator(".composer textarea");
    await pPage.evaluate(() => {
      window.__e2eDrop = "before_send";
    });
    await pComposer.fill(`Phone ${w}x${h} message`);
    await pPage.locator(".btn.send").click();
    await pPage.locator(".entries.echoes .delivery-unconfirmed").waitFor();
    const layout = await pPage.evaluate(() => {
      const buttons = Array.from(document.querySelectorAll(".entries.echoes .delivery-action"));
      const minH = Math.min(...buttons.map(b => b.getBoundingClientRect().height));
      const allOnScreen = buttons.every(b => {
        const r = b.getBoundingClientRect();
        return r.left >= 0 && r.right <= window.innerWidth + 1 && r.bottom <= window.innerHeight + 1;
      });
      const overflow = document.documentElement.scrollWidth - window.innerWidth;
      return { count: buttons.length, minH: Math.round(minH), allOnScreen, overflow };
    });
    console.log(
      `buttons=${layout.count} minH>=44:${layout.minH >= 44} onScreen:${layout.allOnScreen} overflow<=0:${layout.overflow <= 0}`,
    );
    await screenshot(pPage, `phone-${w}x${h}-unconfirmed`);
    await checkRecovery(pPage);
    if (w === 390) {
      await pPage.locator(".entries.echoes .delivery-action", { hasText: "Edit" }).tap();
      await pPage.waitForFunction(
        expected => document.querySelector(".composer textarea")?.value === expected,
        `Phone ${w}x${h} message`,
      );
      const draft = await pComposer.inputValue();
      console.log(`phone edit restored: ${draft}`);
    } else {
      await pPage.locator(".entries.echoes .delivery-action", { hasText: "Dismiss" }).tap();
      await pPage.waitForFunction(
        () => document.querySelectorAll(".entries.echoes .msg.user.sending").length === 0,
      );
      const left = await pPage.locator(".entries.echoes .msg.user.sending").count();
      console.log(`phone dismiss left: ${left}`);
    }
    await pCtx.close();
  }

  if (errors.length) {
    throw new Error(`browser errors:\n${errors.join("\n")}`);
  }
} finally {
  await end(
    () => stopServer(),
    () => browser.close(),
  );
}
