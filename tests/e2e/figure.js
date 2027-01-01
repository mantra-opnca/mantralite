// The figure editor in a browser: the cohort figure made from a table, a visit labelled from a second
// table, a mapping that is missing and its repair, and markers on a prediction line of a project's
// figure. tools/browser-test.R starts the application on a workspace with a project that has figures
// and, after this, replays what was copied in an R session of its own.
//
//   APP_URL=http://127.0.0.1:PORT OUT=dir node figure.js
"use strict";
const fs = require("fs");
const path = require("path");
const assert = require("assert");
const { chromium } = require("playwright");
const { APP_URL, OUT, SHOTS } = process.env;

(async () => {
  const browser = await chromium.launch();
  const context = await browser.newContext({ viewport: { width: 1440, height: 1000 }, acceptDownloads: true });
  await context.grantPermissions(["clipboard-read", "clipboard-write"]);
  const page = await context.newPage();
  page.setDefaultTimeout(8000);
  const problems = [];
  page.on("pageerror", (error) => problems.push(String(error)));
  page.on("console", (message) => { if (message.type() === "error" && /Content Security/.test(message.text())) problems.push(message.text()); });
  const dialog = page.locator("dialog[open]");
  const look = async (name) => { if (SHOTS) await page.screenshot({ path: path.join(SHOTS, name + ".png") }); };
  const button = (text, scope) => (scope || dialog).locator("button", { hasText: new RegExp("^" + text + "$") });
  const panel = (key) => dialog.locator(`details[data-panel="${key}"]`);
  const open = async (key) => { if ((await panel(key).getAttribute("open")) === null) await panel(key).locator("summary").first().click(); return panel(key); };
  const set = async (scope, field, value) => {
    const control = scope.locator(`[data-field="${field}"]`).first();
    if (await control.evaluate((node) => node.tagName) === "SELECT") await control.selectOption(value); else { await control.fill(value); await control.press("Tab"); }
  };
  // Nothing waits for an answer and the picture is that of the edits.
  const settled = () => dialog.locator('.fe-sheet[aria-busy="false"]').waitFor();
  const layers = () => dialog.locator("[data-layer-row]").evaluateAll((rows) => rows.map((row) => row.dataset.layerRow));
  const drawn = () => dialog.locator(".fe-sheet [data-layer]").evaluateAll((groups) => [...new Set(groups.map((group) => group.dataset.layer))]);
  const field = (scope, label) => scope.locator("label.field", { has: page.locator("span", { hasText: new RegExp("^" + label + "$") }) }).locator("input, select, textarea").first();
  const download = async (name, text) => { const [file] = await Promise.all([page.waitForEvent("download"), button(text).click()]); await file.saveAs(path.join(OUT, name)); return file.suggestedFilename(); };
  const copied = async (name) => { await button("Copy R").click(); await button("Copied").waitFor(); fs.writeFileSync(path.join(OUT, name), await page.evaluate(() => navigator.clipboard.readText())); };
  const add = async (geom, columns, more, interval) => {
    const form = await open("add");
    await set(form, "geom", geom);
    for (const [name, value] of Object.entries(columns)) await set(form, name, value);
    for (const [name, value] of Object.entries(more)) await set(form, name, value);
    if (interval) for (const [label, value] of Object.entries(interval)) await field(form.locator('[data-part="interval"]'), label).fill(value);
    await button("Add the layer", form).click();
    await settled();
  };
  const figures = async () => { await page.goto(APP_URL); await page.locator(".tab", { hasText: /^Figures$/ }).click(); await page.locator(".fe-saved button", { hasText: /^New figure$/ }).waitFor(); };

  // ---- from a table ----
  await figures();
  await page.locator(".fe-saved button", { hasText: /^New figure$/ }).click();
  await field(dialog, "CSV file").selectOption("file:profile.csv");
  await dialog.locator(".df-preview td").first().waitFor();
  await field(dialog, "Title").fill("P01 and the cohort");
  await field(dialog, "Name of the table").fill("visits");
  await look("start");
  await button("Start the figure").click();
  await panel("layers").waitFor();
  await add("point", { x: "hour", y: "P01" }, { id: "individual", name: "P01", role: "observed" });
  assert.deepStrictEqual(await layers(), ["individual"]);
  const axes = await open("axes");
  await set(axes, "x-label", "Time after dose"); await settled();
  await set(axes, "x-unit", "h"); await settled();
  await set(axes, "y-label", "Concentration"); await settled();
  await set(axes, "y-unit", "mg/L"); await settled();
  await add("line", { x: "hour", y: "median" }, { id: "center", name: "Visit median", role: "observed_statistic", before: "individual" });
  assert.deepStrictEqual(await layers(), ["center", "individual"]);

  // A ribbon without its upper bound: the field is named and focused, and nothing is added.
  const interval = { "In words": "Central 80% of concentrations measured at each visit", Level: "0.8", Source: "Empirical percentiles", Scale: "natural" };
  await add("ribbon", { x: "hour", ymin: "p10" }, { id: "range", name: "10th to 90th percentile", role: "distribution", before: "center" }, interval);
  assert.match(await panel("add").locator('.df-finding[role="alert"]').textContent(), /ymax/);
  assert.strictEqual(await page.evaluate(() => document.activeElement.dataset.field), "ymax", "the field that is missing has the focus");
  assert.deepStrictEqual(await layers(), ["center", "individual"]);
  assert.match(await dialog.locator(".fe-tag").textContent(), /Out of date/);
  await look("refused");
  await set(panel("add"), "ymax", "p90");
  await button("Add the layer", panel("add")).click(); await settled();
  assert.deepStrictEqual(await layers(), ["range", "center", "individual"]);
  await set(dialog.locator('[data-panel="layer"]'), "opacity", "0.23"); await settled();
  assert.deepStrictEqual(await drawn(), ["range", "center", "individual"]);
  await look("cohort");

  // A mark says which row it is.
  await dialog.locator('.fe-sheet [data-layer="individual"] [data-row="4"]').first().click();
  await dialog.locator(".fe-mark dl").waitFor();
  assert.match(await dialog.locator(".fe-mark").textContent(), /1\.071835/);

  // Changing a geometry to one that needs more: the picture stays, out of date, and undo takes it back.
  await dialog.locator('[data-layer-row="center"] .fe-name').click();
  await dialog.locator('[data-panel="layer"] [data-field="geom"]').selectOption("ribbon"); await settled();
  assert.match(await dialog.locator('[data-panel="layer"] [role="alert"]').textContent(), /figure is as it was/);
  assert.ok(await dialog.locator(".fe-sheet.stale svg").count(), "the last good picture is marked");
  await look("draft");
  await button("Undo").click(); await settled();
  assert.strictEqual(await dialog.locator('[data-panel="layer"] [data-field="geom"]').inputValue(), "line");
  assert.strictEqual(await dialog.locator(".fe-sheet.stale").count(), 0);

  // The order by keyboard, and back.
  await dialog.locator('[data-layer-row="individual"] .fe-name').focus();
  await page.keyboard.press("Alt+ArrowUp"); await settled();
  assert.deepStrictEqual(await layers(), ["range", "individual", "center"]);
  assert.strictEqual(await page.evaluate(() => document.activeElement.closest("[data-layer-row]").dataset.layerRow), "individual", "the layer that moved keeps the focus");
  await button("Undo").click(); await settled();
  assert.deepStrictEqual(await layers(), ["range", "center", "individual"]);
  await button("Redo").click(); await settled();
  await button("Undo").click(); await settled();

  // A visit labelled from a second table, and a line behind the points.
  const tables = await open("tables");
  await tables.locator('[data-field="table-source"] option[value="file:eight.csv"]').waitFor({ state: "attached" });
  await set(tables, "table-source", "file:eight.csv"); await set(tables, "table-id", "at-eight");
  await button("Add the table", tables).click(); await settled();
  const references = await open("reference");
  await set(references, "at", "8"); await field(references, "Drawn").selectOption("individual");
  await button("Add the reference", references).click(); await settled();
  await open("add"); await set(panel("add"), "table", "at-eight");
  await add("text", { x: "hour", y: "P01", label: "caption" }, { id: "value", role: "observed" });
  assert.strictEqual((await layers()).length, 5);
  await dialog.locator('[data-layer-row="value"] .fe-name').click();
  await dialog.locator('[data-panel="layer"] [data-field="in_legend"]').uncheck(); await settled();
  await look("labelled");
  await copied("cohort.R");
  await download("cohort.json", "Download specification");
  assert.match(await download("cohort.svg", "Download SVG"), /\.svg$/);
  assert.match(await download("cohort.png", "Download PNG"), /\.png$/);

  // Closing asks about what is not saved; a name that is taken asks before it is replaced.
  await button("Close").click();
  await dialog.locator('.notice[role="alert"]', { hasText: "not saved" }).waitFor();
  await button("Keep editing").click();
  await set(dialog, "save-name", "P01 and the cohort");
  await button("Save the figure").click();
  await dialog.locator('[role="status"]', { hasText: /^Saved in / }).waitFor();
  await button("Close").click();
  await page.locator('[data-saved="p01-and-the-cohort"]').waitFor();
  await page.locator('[data-saved="p01-and-the-cohort"] img').waitFor();

  // ---- a copy of a project's figure ----
  const card = page.locator(".figure:not([data-saved])", { hasText: /^observations/ }).first();
  await card.locator("button.print:not(.wait)").click();
  await look("recorded");
  await button("Edit a copy").click();
  await panel("layers").waitFor(); await settled();
  await look("copy");
  const original = await layers();
  const row = dialog.locator("[data-layer-row]", { hasText: /line · predicted/ }).first();
  const line = await row.getAttribute("data-layer-row");
  await button("Copy", row).click(); await settled();
  const copy = line + "-copy";
  assert.ok((await layers()).includes(copy));
  assert.match(await dialog.locator(".fe-status").textContent(), /marks? .*row/i, "the copy says how many rows it marks");
  const form = dialog.locator('[data-panel="layer"]');
  await set(form, "id", "fitted-points"); await settled();
  await dialog.locator('[data-panel="layer"] [data-field="geom"]').selectOption("point"); await settled();
  await set(dialog.locator('[data-panel="layer"]'), "name", "Individual prediction at visits"); await settled();
  await dialog.locator('[data-panel="layer"] [data-field="in_legend"]').uncheck(); await settled();
  while ((await layers())[0] !== "fitted-points") { await button("↑", dialog.locator('[data-layer-row="fitted-points"]')).click(); await settled(); }
  assert.ok((await drawn()).includes("fitted-points"));
  await look("marked");
  await copied("marked.R");
  const start = await download("original.json", "Download the original");
  fs.writeFileSync(path.join(OUT, "original.name"), start);
  await download("theme.json", "Download its theme");
  await download("marked.json", "Download specification");
  await set(dialog, "save-name", "Marked visits");
  await button("Save the figure").click();
  await dialog.locator('[role="status"]', { hasText: /^Saved in / }).waitFor();
  // Without the copy, the layers are the original's.
  await button("Remove", dialog.locator('[data-layer-row="fitted-points"]')).click(); await settled();
  assert.deepStrictEqual(await layers(), original);
  await button("Close").click(); await button("Close without saving").click();

  // The saved figure names its original, and opens with its edits.
  await page.locator('[data-saved="marked-visits"]').waitFor();
  assert.match(await page.locator('[data-saved="marked-visits"]').textContent(), /Edited from .*, of project/);
  await page.locator('[data-saved="marked-visits"] button.print').click();
  await panel("layers").waitFor(); await settled();
  assert.ok((await layers()).includes("fitted-points"));
  assert.strictEqual(await dialog.locator('[data-field="theme"]').inputValue(), "original");
  await button("Close").click();
  await look("saved");

  // ---- a phone ----
  await page.setViewportSize({ width: 390, height: 844 });
  await page.locator('[data-saved="marked-visits"] button.print').click();
  await panel("layers").waitFor(); await settled();
  assert.ok(await page.evaluate(() => { const box = document.querySelector("dialog[open]"); return box.scrollWidth <= box.clientWidth + 1; }), "nothing runs over the side of a narrow screen");
  await look("phone");
  await button("Close").click();

  // ---- dark ----
  await page.setViewportSize({ width: 1440, height: 1000 });
  await page.locator("#theme").click();
  await page.locator('[data-saved="p01-and-the-cohort"] button.print').click();
  await panel("layers").waitFor(); await settled();
  await open("tables");
  await panel("tables").locator("button", { hasText: "Show its layers" }).first().click();
  await panel("tables").scrollIntoViewIfNeeded();
  await look("dark");

  assert.deepStrictEqual(problems, []);
  await browser.close();
  console.log("browser test: figures made from a table and from a project's figure");
})().catch((error) => { console.error("browser test: " + (error.stack || error)); process.exit(1); });
