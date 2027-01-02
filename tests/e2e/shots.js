// What each screenshot of the walkthrough shows: how to reach it, and what its numbers name.
// `callouts` are numbered in order; the article explains the same numbers. `alt` is the
// picture's text alternative, which the article reads from the manifest.
"use strict";

const tab = (page, name) => page.locator(".tab", { hasText: new RegExp(`^${name}$`) }).click();
const layout = (page, name) => page.locator("#layouts button", { hasText: name }).click();
const model = (page, name) => page.locator('[role="tree"] .row', { has: page.locator(".name", { hasText: new RegExp(`^${name}$`) }) }).first().click();
const action = (page, name) => page.locator(".detail button.btn", { hasText: new RegExp(`^${name}$`) }).first().click();
const field = (label) => (page) => page.locator("dialog label", { has: page.locator("span", { hasText: new RegExp(`^${label}$`) }) });
const field2 = (label) => (page) => page.locator("#panel label", { has: page.locator("span", { hasText: new RegExp(`^${label}$`) }) });
const button = (text) => (page) => page.locator("button", { hasText: new RegExp(`^${text}$`) });
const inDialog = (text) => (page) => page.locator("dialog button", { hasText: new RegExp(`^${text}$`) });
const settle = (page, ms = 500) => page.waitForTimeout(ms);
// The folder also holds the table of the "figure-new" picture.
const chooseStudy = async (page) => { await field("CSV file")(page).locator("select").selectOption("file:study.csv"); await settle(page, 900); };

module.exports = [
  {
    name: "projects", height: 560,
    alt: "The workspace page: a heading, the workspace directory and one card for the project Oral study with its counts of models, runs, figures and plotsets.",
    prepare: async (page) => { await page.locator("#projects button", { hasText: "All projects" }).click(); await page.waitForSelector(".home .card"); },
    callouts: [{ at: ".home .card" }, { at: "#cli" }, { at: "#theme", side: "end" }],
  },
  {
    name: "overview",
    alt: "The project in the tree layout. On the left, four models with their runs beneath them. On the right, the selected model weight-on-clearance with its tabs, its action buttons, the recorded decision and a table of its runs.",
    prepare: async (page) => { await model(page, "weight-on-clearance"); await settle(page); },
    callouts: [{ at: '[role="tree"]' }, { at: "#model-filter" }, { at: ".tabs", side: "right" }, { at: ".explain" , side: "right" }, { at: "#layouts", side: "below" }],
  },
  {
    // The home page's picture: nothing there explains a callout.
    name: "home",
    alt: "The application showing one project: four models with their runs in a tree on the left, and the selected model's actions, recorded decision and runs on the right.",
    prepare: async (page) => { await model(page, "weight-on-clearance"); await settle(page); },
    callouts: [],
  },
  {
    name: "map",
    alt: "The map layout: the models drawn as boxes joined by lines in the order they were made, with the selected model in amber, above a key to the line styles. The same model's details are on the right.",
    prepare: async (page) => { await layout(page, "Map"); await settle(page, 700); },
    callouts: [{ at: ".node" }, { at: ".node.fit", side: "right" }, { at: ".legend" }],
  },
  {
    name: "columns",
    alt: "The columns layout: models in the first column, the selected model's runs in the second, its details in the third and a shelf of plotsets below.",
    prepare: async (page) => { await layout(page, "Columns"); await settle(page, 700); },
    callouts: [{ at: '[aria-label="Models"] .list' }, { at: '[aria-label^="Runs and derived"] .list' }, { at: ".shelf-strip" }],
  },
  {
    name: "model",
    alt: "The Model tab of weight-on-clearance: its name, schema and structure, then a table of its parameters with their initial values, units, domains and roles.",
    prepare: async (page) => { await model(page, "weight-on-clearance"); await tab(page, "Model"); await settle(page); },
    callouts: [{ at: ".panel .facts, #panel .facts", side: "right" }, { at: "#panel table" , side: "right" }],
  },
  {
    name: "not-converged",
    alt: "The Parameters tab of the first fit of one-compartment, which stopped before it converged.",
    prepare: async (page) => { await model(page, "one-compartment"); await page.locator('[role="tree"] .row.run').first().click(); await settle(page); },
    callouts: [{ at: ".row.run[aria-selected=\"true\"]" }, { at: (page) => page.locator(".bar2 span.muted", { hasText: "not converged" }), side: "right" }],
  },
  {
    name: "parameters",
    alt: "The Parameters tab of the selected fit: estimates, units, relative standard errors and shrinkage, grouped into fixed effects, residual error and random effects.",
    prepare: async (page) => { await model(page, "weight-on-clearance"); await tab(page, "Parameters"); await settle(page); },
    callouts: [{ at: (page) => page.locator(".bar2 span.muted", { hasText: "converged" }).last(), side: "right" }, { at: "#panel label.switch", side: "right" }, { at: "#digits", side: "right" }, { at: "th:nth-child(2)" , side: "right" }, { at: "th:nth-child(4)", side: "right" }, { at: "th:nth-child(5)", side: "right" }],
  },
  {
    name: "parameters-names",
    alt: "The same Parameters tab with the Symbols switch off: the residual errors are SIGMA_ADD and SIGMA_PROP, and each variance has the name used in the report.",
    prepare: async (page) => { await model(page, "weight-on-clearance"); await tab(page, "Parameters"); await settle(page); await page.locator("#symbols").uncheck(); await settle(page); },
    callouts: [{ at: "#panel label.switch", side: "right" }],
  },
  {
    name: "uncertainty", height: 1000,
    alt: "The Uncertainty tab: the word qualified, bars for the spectrum of the Hessian, facts about convergence and rank, and a grid of correlations between the estimates.",
    prepare: async (page) => { await model(page, "weight-on-clearance"); await tab(page, "Uncertainty"); await settle(page); },
    callouts: [{ at: "#panel .bar2 .chip", side: "right" }, { at: "#panel .split .main" }, { at: "#panel .split .side", side: "right" }, { at: ".corr", side: "right" }],
  },
  {
    name: "figures",
    alt: "The Figures tab: diagnostic figures drawn by MANTRA from the plotset, each with its name and its status.",
    prepare: async (page) => { await model(page, "weight-on-clearance"); await tab(page, "Figures"); await settle(page, 1200); },
    callouts: [{ at: '[aria-label="Whose figures"]' }, { at: ".figure" }, { at: ".figure .chip", side: "end" }, { at: button("Collect to workspace shelf"), side: "right" }],
  },
  {
    name: "figure",
    alt: "The visual predictive check opened large, with buttons to change it, move it on from draft and download it.",
    prepare: async (page) => {
      await model(page, "weight-on-clearance"); await tab(page, "Figures");
      await page.locator('button[aria-label="Open figure vpc"] img').waitFor();
      await page.locator('button[aria-label="Open figure vpc"]').click(); await settle(page, 700);
    },
    callouts: [{ at: inDialog("Download SVG") }, { at: inDialog("Edit"), side: "below" }, { at: inDialog("Edit a copy"), side: "below" }, { at: inDialog("Mark reviewed"), side: "right" }, { at: "dialog pre.code" }],
  },
  {
    name: "figure-editor", height: 1000,
    alt: "The figure editor with a copy of the visual predictive check: the list of its layers and the settings of one of them on the left, and MANTRA's drawing with the page size, downloads and a name to save it under on the right.",
    prepare: async (page) => {
      await model(page, "weight-on-clearance"); await tab(page, "Figures");
      await page.locator('button[aria-label="Open figure vpc"] img').waitFor();
      await page.locator('button[aria-label="Open figure vpc"]').click(); await inDialog("Edit a copy")(page).click();
      await page.locator('dialog .fe-sheet[aria-busy="false"] svg').waitFor(); await settle(page);
    },
    callouts: [{ at: "dialog .fe-layers" }, { at: "dialog .fe-layer > h3", side: "right" }, { at: "dialog .fe-sheet", side: "right" }, { at: inDialog("Copy R"), side: "below" }, { at: inDialog("Save the figure"), side: "right" }],
  },
  {
    name: "figure-new", height: 800,
    alt: "The form for a new figure: a CSV file, its first rows, a title, a name for the table and the columns that identify the participant and the endpoint.",
    prepare: async (page) => {
      await model(page, "weight-on-clearance"); await tab(page, "Figures"); await page.locator(".fe-saved button", { hasText: /^New figure$/ }).click();
      await page.locator('dialog option[value="file:profile.csv"]').waitFor({ state: "attached" });
      await field("CSV file")(page).locator("select").selectOption("file:profile.csv"); await page.waitForSelector("dialog .df-preview td"); await settle(page);
    },
    callouts: [{ at: field("CSV file") }, { at: field("Or from this computer"), side: "right" }, { at: field("Name of the table"), side: "right" }, { at: field("Participant column") }],
  },
  {
    name: "compare", height: 1000,
    alt: "The Compare tab: the comparison of three fits, the checks that hold between them, and a table of objectives and estimates side by side.",
    prepare: async (page) => { await model(page, "weight-on-clearance"); await tab(page, "Compare"); await settle(page); },
    callouts: [{ at: button("New comparison") }, { at: ".block.fit", side: "right" }, { at: ".checks", side: "right" }, { at: "#panel table", side: "right" }],
  },
  {
    name: "run-form",
    alt: "The form to run a model: the command, the data view, a name for the step and further arguments.",
    prepare: async (page) => { await model(page, "two-compartment"); await action(page, "Run"); await settle(page); },
    callouts: [{ at: field("Command") }, { at: field("Data view") }, { at: field("Step name") }, { at: field("Further arguments") }, { at: inDialog("Submit") }],
  },
  {
    name: "change-form", height: 900,
    alt: "The form to change a model: a name, a note and the list of changes to apply.",
    prepare: async (page) => { await model(page, "one-compartment"); await action(page, "Change this model"); await settle(page); },
    callouts: [{ at: field("Name") }, { at: (page) => page.locator("dialog button", { hasText: "WT on CL_i" }), side: "right" }, { at: (page) => page.locator("dialog select").first(), side: "right" }, { at: (page) => page.locator("dialog button", { hasText: /^Add/ }).first() }, { at: inDialog("Make the model") }],
  },
  {
    name: "data-form", height: 900,
    alt: "The form to add data: the choice between a CSV binding and an ADPPK import, the CSV file, a name, its first rows, and the parts of the binding profile, of which Columns is open.",
    prepare: async (page) => { await action(page, "Add data"); await settle(page); await chooseStudy(page); },
    callouts: [{ at: (page) => page.locator("dialog .seg").first(), side: "right" }, { at: field("CSV file") }, { at: field("Start from a profile"), side: "right" }, { at: (page) => page.locator("dialog .df-preview").first(), side: "right" }, { at: 'dialog details[data-part="columns"] > summary', side: "right" }],
  },
  {
    name: "data-records", height: 900,
    alt: "The end of the form to add data with the study's profile: a line that says no part is left to declare, the buttons Preview records, Download and Copy R, and a table of the records with their times, values and limits.",
    prepare: async (page) => {
      await action(page, "Add data"); await settle(page); await chooseStudy(page);
      await page.locator('dialog input[accept^=".json"]').setInputFiles(require("path").join(__dirname, "../../inst/extdata/study/binding.json")); await settle(page, 1200);
      await page.locator('dialog details[data-part="columns"] > summary').click();
      await page.locator("dialog button", { hasText: /^Preview records$/ }).click(); await page.waitForSelector("dialog .records"); await settle(page);
      await page.locator("dialog .records").evaluate((node) => node.scrollIntoView({ block: "end" })); await settle(page);
    },
    callouts: [{ at: 'dialog details[data-part="order"]', side: "right" }, { at: inDialog("Preview records") }, { at: inDialog("Download"), side: "below" }, { at: inDialog("Copy R"), side: "right" }, { at: "dialog .records", side: "right" }],
  },
  {
    name: "decision-form",
    alt: "The form to record a decision: the selected run, the rationale and the criteria.",
    prepare: async (page) => { await model(page, "weight-on-clearance"); await tab(page, "Compare"); await page.locator(".detail button", { hasText: "Record a decision" }).first().click(); await settle(page); },
    callouts: [{ at: field("Selected run") }, { at: field("Rationale") }, { at: field("Criteria") }, { at: field("Supersedes") }],
  },
  {
    name: "simulate-form",
    alt: "The form to simulate a model at a fit's estimates on a data view.",
    prepare: async (page) => { await model(page, "weight-on-clearance"); await action(page, "Simulate"); await settle(page); },
    callouts: [{ at: field("Command") }, { at: field("Parameter values") }, { at: field("Data view") }, { at: field("Further arguments") }],
  },
  {
    name: "population-form", height: 900,
    alt: "The form to draw a virtual population: its arms, doses, samples and covariates.",
    prepare: async (page) => { await model(page, "final"); await action(page, "Virtual population"); await settle(page, 1200); },
    callouts: [{ at: field("Name of the population") }, { at: field("Resample covariates from"), side: "right" }, { at: (page) => page.locator("dialog .seg"), side: "right" }],
  },
  {
    name: "design", height: 900,
    alt: "The Design tab: the form for a dose decision.",
    prepare: async (page) => { await model(page, "final"); await tab(page, "Design"); await settle(page, 1200); },
    callouts: [{ at: field2("Scenario population") }, { at: field2("Name"), side: "right" }, { at: (page) => page.locator("#panel .seg").first(), side: "right" }],
  },
  {
    name: "phone", width: 390, height: 844,
    alt: "The application on a narrow screen: the tree above the selected model.",
    prepare: async (page) => { await settle(page); },
    callouts: [],
  },
  {
    name: "result-overview", page: "result",
    alt: "The page for a single result: tabs for its views and an overview of the fit.",
    prepare: async (page) => { await page.locator("#tab-overview").click(); await settle(page, 700); },
    callouts: [{ at: "#tabs", side: "right" }, { at: "#cli", side: "below" }],
  },
  {
    name: "result-diagnostics", page: "result",
    alt: "The Diagnostics view of a single result: observations against the population and individual predictions, and conditional weighted residuals below.",
    prepare: async (page) => { await page.locator("#tab-diagnostics").click(); await page.waitForSelector("#view-diagnostics .main-svg"); await settle(page, 700); },
    callouts: [],
  },
  {
    name: "result-code", page: "result", height: 640,
    alt: "The R code view of a single result: the calls that read the same report in R.",
    prepare: async (page) => { await page.locator("#tab-code").click(); await settle(page, 700); },
    callouts: [],
  },
  {
    name: "run-submitted", changes: true,
    alt: "The run form after it was submitted: a message with the attempt's name and the R calls that do the same.",
    prepare: async (page) => {
      await model(page, "two-compartment"); await action(page, "Run"); await settle(page);
      await field("Step name")(page).locator("input").fill("two-again");
      await field("Further arguments")(page).locator("input").fill("--max-iterations 200");
      await inDialog("Submit")(page).click();
      await page.waitForSelector("dialog pre.code:not([hidden])");
    },
    callouts: [{ at: "dialog [role=status]" }, { at: "dialog pre.code" }],
  },
  {
    name: "population-drawn", changes: true, height: 900,
    alt: "The population form after the draw: a table of the realised body weights and a button to simulate on the population.",
    prepare: async (page) => {
      await model(page, "final"); await action(page, "Virtual population"); await settle(page, 1200);
      await field("Name of the population")(page).locator("input").fill("resampled");
      await inDialog("Draw the population")(page).click();
      const table = page.locator("dialog table", { hasText: "Covariate" });
      await table.waitFor(); await page.locator("dialog").evaluate((node) => { node.scrollTop = node.scrollHeight; }); await settle(page);
    },
    callouts: [{ at: (page) => page.locator("dialog table", { hasText: "Covariate" }), side: "right" }, { at: inDialog("Simulate on it") }],
  },
];
