// Takes the screenshots of the application's walkthrough (vignettes/articles/app-tour.Rmd).
// tools/screenshots.R builds the demonstration project, starts the application on it and runs
// this; use `just screenshots`, not this file, unless an application is already running:
//
//   APP_URL=http://127.0.0.1:PORT RESULT_URL=http://127.0.0.1:PORT OUT=dir ROOT=dir node screenshots.js [shot ...]
//
// Each shot is prepared once and captured in the dark and the light scheme. Its callouts are
// drawn into the page beside the element they name, so a control that moves takes its number
// with it, and one that is gone fails the run.
"use strict";
const fs = require("fs");
const path = require("path");
const { chromium } = require("playwright");
const shots = require("./shots");

const only = process.argv.slice(2);
const { APP_URL, RESULT_URL, OUT, ROOT, SCRATCH } = process.env;
for (const name of ["APP_URL", "RESULT_URL", "OUT", "ROOT"]) {
  if (!process.env[name]) { console.error(`screenshots: ${name} is not set`); process.exit(2); }
}

// The directory the project was built in belongs to one machine and one run. A reader sees the
// place the walkthrough tells them to use.
async function neutral(page) {
  await page.evaluate(({ root, scratch }) => {
    const roots = [[root, "~/studies"], [scratch, "~/studies"]].filter(([from]) => from).flatMap(([from, to]) => [[from, to], [from.replace(/^\/private/, ""), to]]);
    // A report R wrote to its own temporary directory is named by that too.
    const temporary = new RegExp("(/private)?" + scratch.replace(/^\/private/, "").replace(/\/[^/]+$/, "").replace(/[.*+?^${}()|[\]\\]/g, "\\$&") + "/+Rtmp[^/\\s]*/", "g");
    const clean = (text) => roots.reduce((said, [from, to]) => said.split(from).join(to), text).replace(temporary, "~/studies/");
    const walker = document.createTreeWalker(document.body, NodeFilter.SHOW_TEXT);
    while (walker.nextNode()) {
      const node = walker.currentNode, said = clean(node.data);
      if (said !== node.data) node.data = said;
    }
  }, { root: ROOT, scratch: SCRATCH || ROOT });
}

// `at` is a selector, or a function of the page giving a locator.
async function locate(page, at) {
  const locator = (typeof at === "function" ? at(page) : page.locator(at)).first();
  await locator.waitFor({ state: "visible", timeout: 5000 });
  return locator;
}

async function callouts(page, list) {
  const boxes = [];
  for (const [index, callout] of (list || []).entries()) {
    const locator = await locate(page, callout.at).catch(() => { throw new Error(`callout ${index + 1} (${callout.at}) is not on the page`); });
    const box = await locator.boundingBox();
    const { width, height } = page.viewportSize();
    if (!box || box.y + 8 > height || box.x + 8 > width || box.y + box.height < 8) throw new Error(`callout ${index + 1} (${callout.at}) is outside the picture`);
    // What scrolls under the footer is outlined as far as the footer.
    const floor = await locator.evaluate((node) => { const foot = document.querySelector("footer.intended-use"); return foot && !node.closest("dialog") ? foot.getBoundingClientRect().top - 6 : Infinity; });
    box.height = Math.min(box.height, floor - box.y);
    boxes.push(Object.assign({ n: index + 1, side: callout.side || "left" }, box));
  }
  await page.evaluate((boxes) => {
    document.querySelectorAll(".shot-callouts").forEach((node) => node.remove());
    const light = document.documentElement.dataset.theme === "light";
    const mark = light ? "#17635b" : "#96d4c8", ink = light ? "#ffffff" : "#0c222e", halo = light ? "#f3f1ea" : "#0c222e";
    const layer = document.createElement("div");
    layer.className = "shot-callouts";
    layer.style.cssText = "position:fixed;inset:0;pointer-events:none;z-index:2147483647";
    const size = 24;
    for (const box of boxes) {
      const ring = document.createElement("div");
      const pad = 5, x = Math.max(2, box.x - pad), y = Math.max(2, box.y - pad);
      const right = Math.min(innerWidth - 2, box.x + box.width + pad), bottom = Math.min(innerHeight - 2, box.y + box.height + pad);
      ring.style.cssText = `position:fixed;left:${x}px;top:${y}px;width:${right - x}px;height:${bottom - y}px;border:2px solid ${mark};border-radius:9px`;
      const badge = document.createElement("div");
      const at = { left: [x - size + 3, y - 4], right: [right - size / 2, y - size / 2], below: [x - size / 2, bottom - size / 2], end: [right - size / 2, bottom - size / 2] }[box.side];
      const bx = Math.min(innerWidth - size - 3, Math.max(3, at[0])), by = Math.min(innerHeight - size - 3, Math.max(3, at[1]));
      badge.textContent = box.n;
      badge.style.cssText = `position:fixed;left:${bx}px;top:${by}px;width:${size}px;height:${size}px;border-radius:50%;background:${mark};color:${ink};` +
        `font:700 13px/${size}px Inter,sans-serif;text-align:center;box-shadow:0 0 0 3px ${halo}`;
      layer.append(ring, badge);
    }
    (document.querySelector("dialog[open]") || document.body).append(layer);
  }, boxes);
}

async function scheme(page, name) {
  await page.emulateMedia({ colorScheme: name, reducedMotion: "reduce" });
  await page.evaluate((name) => { document.documentElement.dataset.theme = name; }, name);
  const button = page.locator("#theme");
  if (await button.count()) await button.evaluate((node, name) => { node.textContent = name === "dark" ? "Light" : "Dark"; }, name);
}

(async () => {
  fs.mkdirSync(OUT, { recursive: true });
  const browser = await chromium.launch();
  const failures = [];
  // A shot that changes the project is `changes: true` and comes after every one that does not,
  // so the pictures do not depend on which were asked for. The others are taken four at a time.
  const asked = shots.filter((shot) => !only.length || only.includes(shot.name));
  const take = async (shot) => {
    const context = await browser.newContext({ viewport: { width: shot.width || 1280, height: shot.height || 800 }, deviceScaleFactor: 1.5, colorScheme: "dark", reducedMotion: "reduce" });
    const page = await context.newPage();
    page.setDefaultTimeout(15000);
    page.on("console", (message) => { if (message.type() === "error") failures.push(`${shot.name}: console: ${message.text()}`); });
    page.on("pageerror", (error) => failures.push(`${shot.name}: ${error.message}`));
    try {
      await page.goto(shot.page === "result" ? RESULT_URL : APP_URL);
      await page.waitForLoadState("networkidle");
      await shot.prepare(page);
      await page.waitForLoadState("networkidle");
      await page.waitForFunction(() => !document.querySelector(".skel, .print.wait"), null, { timeout: 15000 });
      for (const name of ["dark", "light"]) {
        await scheme(page, name);
        await neutral(page);
        await callouts(page, shot.callouts);
        await page.waitForTimeout(150);
        await page.screenshot({ path: path.join(OUT, `${shot.name}-${name}.png`) });
      }
      console.log(shot.name);
    } catch (error) {
      failures.push(`${shot.name}: ${error.message.split("\n")[0]}`);
      await page.screenshot({ path: path.join(OUT, `FAILED-${shot.name}.png`) }).catch(() => {});
    }
    await context.close();
  };
  const quiet = asked.filter((shot) => !shot.changes);
  await Promise.all(Array.from({ length: 4 }, async () => { while (quiet.length) await take(quiet.shift()); }));
  for (const shot of asked.filter((shot) => shot.changes)) await take(shot);
  await browser.close();
  // What the article checks its own text against: each picture's size, alternative and numbers.
  fs.writeFileSync(path.join(OUT, "shots.json"), JSON.stringify(shots.map((shot) => ({ name: shot.name, alt: shot.alt, width: shot.width || 1280, height: shot.height || 800, callouts: (shot.callouts || []).length })), null, 2));
  if (failures.length) { console.error(failures.join("\n")); process.exit(1); }
})();
