// The page for one result in a browser: its plots follow the computer's light or dark setting when
// that changes while the page is open. tools/browser-test.R starts the page.
//
//   RESULT_URL=http://127.0.0.1:PORT node result.js
"use strict";
const assert = require("assert");
const { chromium } = require("playwright");
const { RESULT_URL } = process.env;

// What each plot is drawn in, and what the page's own colours are now.
const drawn = (view) => {
  const probe = document.createElement("i");
  document.body.append(probe);
  const colour = (name) => { probe.style.color = `var(${name})`; return getComputedStyle(probe).color; };
  const page = { ink: colour("--ink"), line: colour("--line"), accent: colour("--accent"), muted: colour("--muted") };
  probe.remove();
  const style = (node, name) => node && getComputedStyle(node)[name];
  return Array.from(document.querySelectorAll(`#view-${view} .plot`), (plot) => ({
    title: style(plot.querySelector(".gtitle"), "fill") === page.ink,
    ticks: style(plot.querySelector(".xtick text"), "fill") === page.ink,
    grid: style(plot.querySelector(".xgrid"), "stroke") === page.line,
    points: style(plot.querySelector(".points path"), "fill") === page.accent,
    reference: !plot.querySelector(".shapelayer path") || style(plot.querySelector(".shapelayer path"), "stroke") === page.muted,
  }));
};
const right = { title: true, ticks: true, grid: true, points: true, reference: true };

(async () => {
  const browser = await chromium.launch();
  const page = await browser.newPage({ colorScheme: "dark", viewport: { width: 1280, height: 1000 } });
  page.setDefaultTimeout(6000);
  const problems = [];
  page.on("pageerror", (error) => problems.push(String(error)));
  const follows = async (view, count, when) => {
    // A plot is drawn again in its own time, so the state is waited for and then read.
    const wanted = JSON.stringify(Array(count).fill(right));
    let found;
    for (let tries = 0; tries < 30; tries += 1) {
      found = await page.evaluate(drawn, view);
      if (JSON.stringify(found) === wanted) return;
      await page.waitForTimeout(100);
    }
    assert.deepStrictEqual(found, JSON.parse(wanted), `${view}, ${when}`);
  };
  const open = async (view) => { await page.locator(`#tab-${view}`).click(); await page.locator(`#view-${view} .main-svg`).first().waitFor(); };
  const range = () => page.evaluate(() => document.querySelector("#view-diagnostics .plot")._fullLayout.xaxis.range.slice());

  await page.goto(RESULT_URL);
  await open("trace");
  const traces = await page.locator("#view-trace .plot").count();
  await follows("trace", traces, "drawn in the dark");
  await open("diagnostics");
  const plots = await page.locator("#view-diagnostics .plot").count();
  assert.ok(traces > 0 && plots > 0);
  await follows("diagnostics", plots, "drawn in the dark");

  // What a person zoomed to is kept, and so is the size of a plot that was out of sight.
  await page.evaluate(() => { const plot = document.querySelector("#view-diagnostics .plot"); const [low, high] = plot._fullLayout.xaxis.range; return Plotly.relayout(plot, { "xaxis.range": [low, (low + high) / 2] }); });
  const zoomed = await range();
  await page.emulateMedia({ colorScheme: "light" });
  await follows("diagnostics", plots, "changed to light");
  assert.deepStrictEqual(await range(), zoomed, "the zoom is kept");
  await open("trace");
  await follows("trace", traces, "changed to light in another view");
  await page.waitForFunction(() => Array.from(document.querySelectorAll("#view-trace .plot")).every((plot) => Math.abs(plot.querySelector(".main-svg").getBoundingClientRect().width - plot.offsetWidth) < 1));

  await page.emulateMedia({ colorScheme: "dark" });
  await follows("trace", traces, "changed back");
  assert.deepStrictEqual(problems, []);
  await browser.close();
  console.log("browser test: the plots of a result follow light and dark");
})().catch((error) => { console.error(error); process.exit(1); });
