// Add data in a browser: a profile filled in from nothing, one revised for another file, a request
// made before, a refusal, and a registration. tools/browser-test.R starts the application on a
// workspace and, after this, replays what was copied in an R session of its own.
//
//   APP_URL=http://127.0.0.1:PORT OUT=dir FILES=dir node data.js
"use strict";
const fs = require("fs");
const path = require("path");
const assert = require("assert");
const { chromium } = require("playwright");
const { APP_URL, OUT, FILES } = process.env;

(async () => {
  const browser = await chromium.launch();
  const context = await browser.newContext({ viewport: { width: 1280, height: 1000 }, acceptDownloads: true });
  await context.grantPermissions(["clipboard-read", "clipboard-write"]);
  const page = await context.newPage();
  page.setDefaultTimeout(6000);
  const problems = [];
  page.on("pageerror", (error) => problems.push(String(error)));
  const dialog = page.locator("dialog[open]");
  const part = (key) => dialog.locator(`details[data-part="${key}"]`);
  const settled = async () => { await page.waitForTimeout(150); await page.waitForLoadState("networkidle"); };
  const open = async (key) => { if ((await part(key).getAttribute("open")) === null) await part(key).locator("summary").first().click(); await part(key).locator(".part-body > *").first().waitFor(); return part(key); };
  const apply = async (key) => { await part(key).locator("button", { hasText: /^Apply$/ }).last().click(); await settled(); const said = await part(key).locator(".bad-text").allTextContents(); assert.deepStrictEqual(said.filter(Boolean), [], `${key}: ${said}`); };
  const field = (scope, label) => scope.locator("label.field", { has: page.locator("span", { hasText: new RegExp("^" + label + "( \\(optional\\))?$") }) }).locator("input, select").first();
  const begin = async (file) => {
    await page.goto(APP_URL); await page.locator(".detail button.btn", { hasText: /^Add data$/ }).first().click();
    await dialog.waitFor(); await settled();
    await field(dialog, "CSV file").selectOption("file:" + file); await settled();
  };
  const download = async (name, button) => { const [file] = await Promise.all([page.waitForEvent("download"), button.click()]); await file.saveAs(path.join(OUT, name)); };
  const copied = async (name) => { await dialog.locator("button", { hasText: /^Copy R$/ }).click(); await page.waitForTimeout(100); fs.writeFileSync(path.join(OUT, name), await page.evaluate(() => navigator.clipboard.readText())); };
  const preview = async () => { await dialog.locator("button", { hasText: /^Preview records$/ }).click(); await dialog.locator(".records, .notice.bad").last().waitFor(); await settled(); };
  const add = async () => { await dialog.locator('button[type="submit"]').click(); await dialog.locator('div[role="status"]', { hasText: /^Added / }).waitFor(); await settled(); };

  // Two doses by two routes and two assays of one sample, from nothing.
  await begin("mixed.csv");
  const named = field(dialog, "Name of the data");
  await field(dialog, "CSV file").selectOption("file:renamed.csv"); await settled();
  assert.strictEqual(await named.inputValue(), "renamed", "the name follows the file");
  await field(dialog, "CSV file").selectOption("file:mixed.csv"); await settled();
  assert.strictEqual(await named.inputValue(), "mixed");
  const columns = await open("columns");
  assert.strictEqual(await field(columns, "Participant").inputValue(), "ID", "a column named as its role is filled in");
  await field(columns, "Order at one time").fill("SEQ");
  // One part waits for another that is not applied, and so do the form and the JSON.
  const events = await open("events");
  await field(events, "Route of every dose").focus();
  assert.match(await events.locator(".bad-text").textContent(), /Apply or undo/);
  assert.ok(await dialog.locator("button", { hasText: /^Preview records$/ }).isDisabled());
  await apply("columns");
  await open("events");
  await part("events").locator('[aria-label="Codes: 0"]').selectOption("observation");
  await part("events").locator('[aria-label="Codes: 1"]').selectOption("dose");
  await apply("events");
  await open("flags");
  assert.match(await part("flags").textContent(), /2 rows/, "codes are counted");
  await part("flags").locator('[aria-label="Missing flag: 0"]').selectOption("not raised");
  await part("flags").locator('[aria-label="Missing flag: 1"]').selectOption("raised");
  await part("flags").locator("button", { hasText: "Copy the missing flag" }).click();
  assert.strictEqual(await part("flags").locator('[aria-label="Censoring flag: 1"]').inputValue(), "raised");
  await apply("flags");
  await open("units");
  for (const [name, unit] of [["Time", "h"], ["Amount", "mg"], ["Concentration", "mg/L"], ["Rate", "mg/h"]]) await part("units").locator(`[aria-label="${name}: unit in the file"]`).fill(unit);
  await apply("units");
  for (const [key, column, codes] of [["route", "ROUTE", { PO: "extravascular", IVI: "infusion" }], ["endpoint", "DVID", { 1: "PARENT", 2: "METABOLITE" }]]) {
    await open(key);
    const input = part(key).locator('input[data-arg="column"]');
    await input.fill(column); await input.press("Tab");
    for (const [code, meaning] of Object.entries(codes)) {
      const control = part(key).locator(`[aria-label="Codes: ${code}"]`);
      if (await control.evaluate((node) => node.tagName) === "SELECT") await control.selectOption(meaning); else await control.fill(meaning);
    }
    await apply(key);
  }
  // Until a tag names every formulation, the code is listed as one without a meaning.
  await open("dose_tag");
  await part("dose_tag").locator("button", { hasText: /^Add one$/ }).click();
  await part("dose_tag").locator('input[data-arg="column"]').fill("FORM"); await part("dose_tag").locator('input[data-arg="column"]').press("Tab");
  await part("dose_tag").locator('[aria-label="Levels: TAB"]').fill("tablet");
  await part("dose_tag").locator('select[aria-label="Missing values"]').selectOption("forbidden");
  await apply("dose_tag");
  assert.match(await dialog.textContent(), /Codes without a meaning: .*SOL in FORM \(1 row\)/);
  await open("dose_tag");
  await part("dose_tag").locator('[aria-label="Levels: SOL"]').fill("solution");
  await apply("dose_tag");
  await open("observation_units");
  await part("observation_units").locator('input[data-arg="column"]').fill("DVU"); await part("observation_units").locator('input[data-arg="column"]').press("Tab");
  for (const code of ["ng/mL", "ug/mL"]) {
    await part("observation_units").locator(`[aria-label="${code}: unit in the file"]`).fill(code);
    await part("observation_units").locator(`[aria-label="${code}: unit in the events"]`).fill("mg/L");
  }
  await apply("observation_units");
  assert.doesNotMatch(await dialog.textContent(), /Still to declare|Codes without a meaning/);
  await preview();
  const shown = await dialog.locator(".records tbody tr").allTextContents();
  assert.strictEqual(shown.length, 4, shown.join("\n"));
  assert.match(shown[1], /PARENT.*1\.25/); assert.match(shown[2], /censored observation.*METABOLITE.*0\.002/); assert.match(shown[3], /solution/);
  await page.screenshot({ path: path.join(OUT, "mixed.png") });

  // The JSON below is the same document, and a change there shows above.
  await dialog.locator("summary", { hasText: "The whole document" }).click(); await settled();
  await dialog.locator(".docform .seg button", { hasText: /^JSON$/ }).click();
  const raw = dialog.locator("textarea.df-raw"), text = await raw.inputValue();
  assert.strictEqual(JSON.parse(text).route_mappings.IVI, "infusion");
  const waits = (inert) => page.waitForFunction((want) => document.querySelector("dialog .guide").inert === want, inert, { timeout: 20000 });
  await raw.fill("{"); await waits(true);
  await raw.fill(JSON.stringify(Object.assign(JSON.parse(text), { id: "mixed-records", state_start: { rule: "earliest_record" } }))); await waits(false); await settled();
  await open("order"); await field(part("order"), "observation").fill("1"); await apply("order");
  const kept = JSON.parse(await raw.inputValue());
  assert.strictEqual(kept.id, "mixed-records"); assert.strictEqual(kept.event_priorities.observation, 1);
  assert.deepStrictEqual(kept.state_start, { rule: "earliest_record" }, "a field without a part of its own is kept");
  await open("order"); await part("order").locator("button", { hasText: /^Remove$/ }).click(); await settled();
  await download("mixed.json", dialog.locator("button", { hasText: /^Download$/ }));
  await copied("mixed.R");
  await field(dialog, "Name of the data").fill("mixed");
  await add();

  // The same profile on a file with another header: what is lost is named, and repaired.
  await begin("renamed.csv");
  await field(dialog, "Start from a profile").setInputFiles(path.join(OUT, "mixed.json")); await settled();
  assert.match(await dialog.textContent(), /no column named ROUTE/);
  await open("route");
  await part("route").locator('input[data-arg="column"]').fill("HOW"); await part("route").locator('input[data-arg="column"]').press("Tab");
  await part("route").locator('[aria-label="Codes: PO"]').selectOption("extravascular"); await part("route").locator('[aria-label="Codes: IVI"]').selectOption("infusion");
  await apply("route");
  assert.doesNotMatch(await dialog.textContent(), /no column named/);
  await preview();
  assert.strictEqual(await dialog.locator(".records tbody tr").count(), 4);

  // An ADPPK table with the request made for it: previewed, refused once, and added.
  await begin("pooled.adppk.csv");
  await dialog.locator("button", { hasText: /^ADPPK import$/ }).click(); await settled();
  assert.match(await dialog.textContent(), /Still to declare/);
  await field(dialog, "Start from a profile").setInputFiles(path.join(FILES, "pooled.request.json")); await settled();
  await open("analytes");
  await part("analytes").locator('[aria-label="Codes: METABOLITE"]').fill(""); await field(part("analytes"), "Order at one time").fill("PARENT");
  await apply("analytes");
  await field(dialog, "Name of the data").fill("pool");
  await dialog.locator('button[type="submit"]').click();
  await dialog.locator(".bad-text", { hasText: /METABOLITE/ }).waitFor();
  await open("analytes");
  await part("analytes").locator('[aria-label="Codes: METABOLITE"]').fill("METABOLITE"); await field(part("analytes"), "Order at one time").fill("PARENT, METABOLITE");
  await apply("analytes");
  await preview();
  assert.match(await dialog.textContent(), /25 rows give 41 records/);
  assert.match(await dialog.textContent(), /Conformance to ADaM: not evaluated/);
  await download("normalized.csv", dialog.locator("button", { hasText: /^normalized\.csv$/ }));
  await download("pool.json", dialog.locator("button", { hasText: /^Download$/ }));
  await copied("pool.R");
  await page.screenshot({ path: path.join(OUT, "pool.png") });
  await add();
  assert.match(await dialog.textContent(), /Binding: passed/);
  assert.deepStrictEqual(problems, []);
  await browser.close();
  console.log("browser test: Add data works");
})().catch((error) => { console.error(error); process.exit(1); });
