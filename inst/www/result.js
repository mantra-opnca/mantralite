// mantra_app(): reads the session's API and shows what the reports hold. Nothing is computed
// here beyond rounding for display; every number comes from a MANTRA report.
"use strict";

const VIEWS = [
  { id: "overview", label: "Overview", has: () => true },
  { id: "parameters", label: "Parameters", has: (s) => s.has.parameters },
  { id: "trace", label: "Fit trace", has: (s) => s.has.trace },
  { id: "diagnostics", label: "Diagnostics", has: (s) => s.has.diagnostics },
  { id: "bundle", label: "Run bundle", has: (s) => s.has.bundle },
  { id: "code", label: "R code", has: () => true },
];

const state = { status: null, loaded: {}, digits: 3, residual: "cwres" };

async function api(path, options) {
  const response = await fetch("api/v1/" + path, options);
  let body = null;
  try { body = await response.json(); } catch (error) { body = null; }
  if (!response.ok) {
    throw new Error((body && body.error) || "The request failed (" + response.status + ").");
  }
  return body;
}

function el(tag, attributes, ...children) {
  const node = document.createElement(tag);
  for (const [key, value] of Object.entries(attributes || {})) {
    if (value === null || value === undefined || value === false) continue;
    if (key === "class") node.className = value;
    else if (key === "text") node.textContent = value;
    else if (key.startsWith("on")) node.addEventListener(key.slice(2), value);
    else node.setAttribute(key, value === true ? "" : value);
  }
  for (const child of children.flat()) {
    if (child === null || child === undefined || child === false) continue;
    node.append(child instanceof Node ? child : document.createTextNode(String(child)));
  }
  return node;
}

// Significant digits, as mantra_table() rounds for display.
function significant(value, digits) {
  if (value === null || value === undefined || Number.isNaN(value)) return "";
  if (typeof value !== "number") return String(value);
  if (value === 0) return "0";
  const rounded = Number(value.toPrecision(digits));
  const magnitude = Math.abs(rounded);
  if (magnitude >= 1e6 || magnitude < 1e-4) return rounded.toExponential(digits - 1);
  const decimals = Math.max(0, digits - 1 - Math.floor(Math.log10(magnitude)));
  return rounded.toFixed(decimals);
}

const KIND_LABELS = {
  structural: "Fixed effects", fixed_positive: "Fixed effects", fixed_real: "Fixed effects",
  fixed_bounded: "Fixed effects", fixed_unit_interval: "Fixed effects",
  residual_scale: "Residual error", residual: "Residual error",
  omega_variance: "Random-effect variances", omega_covariance: "Random-effect covariances",
  pi_variance: "Between-occasion variances", pi_covariance: "Between-occasion covariances",
  rho_variance: "Between-period variances", rho_covariance: "Between-period covariances",
  fixed_greater_than: "Fixed effects", fixed_less_than: "Fixed effects", fixed_nonnegative: "Fixed effects",
};

// Whether parameters are shown by their symbols, kept with the browser as the project pages do.
function symbolsOn() {
  try { return (localStorage.getItem("mantralite.symbols") || "on") === "on"; } catch (error) { return state.symbols !== false; }
}
function keepSymbols(on) {
  state.symbols = on;
  try { localStorage.setItem("mantralite.symbols", on ? "on" : "off"); } catch (error) { /* a private window */ }
}

// A parameter by its symbol, with a subscript, where the server gives it one; or by its name. A
// covariance cell is named by its effects, under its group.
function parameterCell({ parameter: name, display }, symbols) {
  const symbol = symbolsOn() && symbols && Object.hasOwn(symbols, name) && symbols[name];
  if (symbol) return el("td", { title: name }, symbol.base, el("sub", { text: symbol.sub }));
  return el("td", { title: name, text: display ?? name });
}

function cssVariable(name) {
  return getComputedStyle(document.documentElement).getPropertyValue(name).trim();
}

function plotLayout(title, xTitle, yTitle, extra) {
  const ink = cssVariable("--ink");
  const line = cssVariable("--line");
  const axis = (text) => ({
    title: { text, font: { size: 12 } }, gridcolor: line, zerolinecolor: line, linecolor: line,
    automargin: true,
  });
  return Object.assign({
    title: { text: title, font: { size: 14 }, x: 0.02, xanchor: "left" },
    font: { family: cssVariable("--sans"), color: ink, size: 12 },
    paper_bgcolor: "rgba(0,0,0,0)", plot_bgcolor: "rgba(0,0,0,0)",
    margin: { l: 60, r: 22, t: 48, b: 56 },
    xaxis: axis(xTitle), yaxis: axis(yTitle), showlegend: false, hovermode: "closest",
    // The same value each time: a plot drawn again keeps what a person zoomed to.
    uirevision: "kept",
  }, extra || {});
}

const PLOT_CONFIG = { displaylogo: false, responsive: true, modeBarButtonsToRemove: ["lasso2d", "select2d"] };

// Plotly is given colours, not the page's variables, so `figure` gives the traces and the layout
// anew each time it is called, in the colours the page has then.
const drawnPlots = new Map();

function plotInto(container, figure) {
  const node = el("div", { class: "plot" });
  container.append(node);
  const draw = () => {
    const { traces, layout } = figure();
    return Plotly.react(node, traces, Object.assign({ autosize: true }, layout), PLOT_CONFIG);
  };
  // Drawn at the size the grid gives the card, and again when that size changes.
  draw();
  new ResizeObserver(() => Plotly.Plots.resize(node)).observe(node);
  drawnPlots.set(node, draw);
}

// The computer's light or dark setting can change while the page is open.
matchMedia("(prefers-color-scheme: dark)").addEventListener("change", () => {
  for (const [node, draw] of drawnPlots) {
    if (node.isConnected) draw(); else drawnPlots.delete(node);
  }
});

function showError(view, error) {
  view.replaceChildren(el("div", { class: "notice bad", text: error.message }));
}

// ---- Overview --------------------------------------------------------------------------

async function renderOverview(view) {
  const status = state.status;
  const children = [el("h2", { text: status.demo ? "The fit shipped with mantralite" : "What this session holds" })];
  const sources = status.sources;
  const facts = el("dl", { class: "facts" });
  for (const [label, value] of [["Result", sources.result], ["Model", sources.model], ["Events", sources.events], ["Run bundle", sources.bundle]]) {
    if (value) facts.append(el("dt", { text: label }), el("dd", { class: "mono", text: value }));
  }
  children.push(el("p", { class: "lede", text: status.demo
    ? "No result was given to mantra_app(), so this is the small one-compartment fit in the package's extdata."
    : "Read from the files below. Every number shown is one a MANTRA report holds." }));
  children.push(el("div", { class: "card" }, facts));
  view.replaceChildren(...children);

  if (status.has.parameters) {
    try {
      const parameters = await loadOnce("parameters");
      const stats = el("div", { class: "grid" });
      const stat = (label, value, small) => el("div", { class: "card stat" },
        el("div", { class: "label", text: label }), el("div", { class: "value" + (small ? " small" : ""), text: value }));
      if (parameters.objective !== null && parameters.objective !== undefined) {
        stats.append(stat("Objective", significant(parameters.objective, 7)));
      }
      if (parameters.converged !== null && parameters.converged !== undefined) {
        stats.append(stat("Converged", parameters.converged ? "Yes" : "No"));
      }
      stats.append(stat("Parameters", String(parameters.rows.length)));
      if (parameters.optimizer) stats.append(stat("Optimizer", parameters.optimizer, true));
      view.append(el("h3", { text: "Fit" }), stats);
    } catch (error) { /* the Parameters view reports it */ }
  }

  if (status.has.model) {
    try {
      const model = await loadOnce("model");
      view.append(el("h3", { text: "Model" }), renderModel(model));
    } catch (error) {
      view.append(el("div", { class: "notice bad", text: error.message }));
    }
  }
}

function renderModel(model) {
  const wrap = el("div");
  const facts = el("dl", { class: "facts" });
  const add = (label, value, mono) => {
    if (value !== null && value !== undefined && value !== "") {
      facts.append(el("dt", { text: label }), el("dd", { class: mono ? "hash" : null, text: value }));
    }
  };
  add("Model", model.id);
  add("Schema", model.schema_version);
  const inspection = model.inspection;
  if (inspection) {
    add("Semantic hash", inspection.semantic_hash, true);
    if (inspection.compiles !== null && inspection.compiles !== undefined) {
      facts.append(el("dt", { text: "Compiles" }), el("dd", {},
        el("span", { class: "badge " + (inspection.compiles ? "good" : "bad"), text: inspection.compiles ? "Yes" : "No" }),
        inspection.compile_error ? " " + inspection.compile_error : ""));
    } else if (inspection.compile_error) {
      add("Inspection", inspection.compile_error);
    }
  }
  add("Structure", (model.components || []).map((c) => c.kind + (c.administration ? " (" + c.administration + ")" : "")).join("; "));
  add("Endpoints", (model.endpoints || []).map((e) => e.id + (e.likelihood ? ": " + e.likelihood : "")).join("; "));
  add("Random effects", (model.random_effects || []).map((b) => b.id + " [" + (b.effects || []).join(", ") + "]").join("; "));
  add("Individual parameters", (model.individual_parameters || []).map((p) => p.id).join(", "));
  wrap.append(el("div", { class: "card" }, facts));
  if (!inspection) {
    wrap.append(el("p", { class: "note", text: "Read from the model file. The semantic hash and the compile check need the MANTRA command line." }));
  }
  return wrap;
}

// ---- Parameters ------------------------------------------------------------------------

async function renderParameters(view) {
  const data = await loadOnce("parameters");
  const digits = state.digits;
  const has = (column) => data.rows.some((row) => row[column] !== null && row[column] !== undefined);
  const columns = [
    { key: "unit", label: "Unit", show: has("unit") },
    { key: "estimate", label: "Estimate", num: true, show: true },
    { key: "se", label: "SE", num: true, show: has("se") },
    { key: "rse_percent", label: "RSE (%)", num: true, show: has("rse_percent") },
    { key: "interval", label: data.interval ? (100 * (data.interval[1] - data.interval[0])).toFixed(0) + "% interval" : "Interval", num: true, show: has("lower") },
    { key: "shrinkage_percent", label: "Shrinkage (%)", num: true, show: has("shrinkage_percent") },
  ].filter((column) => column.show);

  const groups = [];
  for (const row of data.rows) {
    const label = KIND_LABELS[row.kind] || row.kind || "";
    let group = groups.find((g) => g.label === label);
    if (!group) { group = { label, rows: [] }; groups.push(group); }
    group.rows.push(row);
  }
  const body = el("tbody");
  for (const group of groups) {
    body.append(el("tr", { class: "group" }, el("td", { colspan: columns.length + 1, text: group.label })));
    for (const row of group.rows) {
      const cells = columns.map((column) => {
        let text;
        if (column.key === "interval") {
          text = row.lower === null || row.lower === undefined ? "" : significant(row.lower, digits) + ", " + significant(row.upper, digits);
        } else if (column.num) text = significant(row[column.key], digits);
        else text = row[column.key] || "";
        return el("td", { class: column.num ? "num" : null, text });
      });
      body.append(el("tr", {}, parameterCell(row, data.symbols), cells));
    }
  }
  const table = el("table", {},
    el("thead", {}, el("tr", {}, el("th", { text: "Parameter" }), columns.map((c) => el("th", { class: c.num ? "num" : null, text: c.label })))),
    body);

  const digitsInput = el("input", { type: "number", min: 1, max: 8, value: digits, id: "digits", onchange: (event) => {
    const value = Number(event.target.value);
    if (value >= 1 && value <= 8) { state.digits = Math.round(value); renderParameters(view).catch((error) => showError(view, error)); }
  } });
  const symbolsInput = el("input", { type: "checkbox", id: "symbols", checked: symbolsOn(), onchange: () => {
    keepSymbols(symbolsInput.checked);
    // The R code follows the switch, so it is written again when it is next opened.
    delete document.getElementById("view-code").dataset.rendered;
    renderParameters(view).catch((error) => showError(view, error));
  } });
  const toolbar = el("div", { class: "toolbar" },
    el("label", { class: "inline", for: "digits" }, "Significant digits", digitsInput),
    el("label", { class: "inline", title: "Show variances and residual errors by their symbols, or by their names in the report" }, symbolsInput, "Symbols"),
    el("span", { class: "spacer" }),
    el("button", { class: "action", type: "button", text: "Download CSV", onclick: () => download("csv") }),
    el("button", { class: "action primary", type: "button", text: "Download Word table", onclick: () => download("docx") }));

  const notes = ["Estimates are on each parameter's natural scale."];
  if (has("se")) notes.push("SE: standard error. RSE: relative standard error, given where MANTRA reports it (not for a covariance).");
  if (has("lower") && data.interval) notes.push("Interval: the " + data.interval[0] + " and " + data.interval[1] + " quantiles of the report's draws.");
  if (has("shrinkage_percent")) notes.push("Shrinkage: standard-deviation shrinkage of the random effect.");
  const children = [el("h2", { text: "Parameter estimates" }),
    el("p", { class: "lede", text: "The table mantra_parameters() reads from this result. The CSV is not rounded for display; the Word table is mantra_table() with the digits and symbols chosen here." })];
  if (data.uncertainty_unavailable) {
    children.push(el("div", { class: "notice", text: "This fit has no uncertainty: " + JSON.stringify(data.uncertainty_unavailable) }));
  }
  children.push(toolbar, el("div", { class: "table-wrap" }, table), el("p", { class: "note", text: notes.join(" ") }), el("div", { id: "export-message" }));
  view.replaceChildren(...children);
  document.getElementById("digits").value = state.digits;
}

async function download(format) {
  const message = document.getElementById("export-message");
  message.replaceChildren();
  try {
    const file = await api("export/parameters?format=" + format + "&digits=" + state.digits + "&symbols=" + symbolsOn());
    const bytes = Uint8Array.from(atob(file.base64), (character) => character.charCodeAt(0));
    const link = el("a", { href: URL.createObjectURL(new Blob([bytes], { type: file.type })), download: file.filename });
    document.body.append(link);
    link.click();
    link.remove();
    setTimeout(() => URL.revokeObjectURL(link.href), 1000);
  } catch (error) {
    message.replaceChildren(el("div", { class: "notice bad", text: error.message }));
  }
}

// ---- Fit trace -------------------------------------------------------------------------

async function renderTrace(view) {
  const trace = await loadOnce("trace");
  const plots = el("div", { class: "plots" });
  view.replaceChildren(
    el("h2", { text: "Fit trace" }),
    el("p", { class: "lede", text: "The outer iterations the fit recorded" + (trace.optimizer ? " (" + trace.optimizer + ")" : "") + ". " +
      (trace.converged === true ? "The fit converged." : trace.converged === false ? "The fit did not converge." : "") }),
    plots);
  const line = (y, hovertemplate) => {
    const accent = cssVariable("--accent");
    return { x: trace.iteration, y, hovertemplate, mode: "lines+markers", line: { color: accent, width: 2 }, marker: { color: accent, size: 6 } };
  };
  plotInto(plots, () => ({
    traces: [line(trace.objective, "iteration %{x}<br>objective %{y:.6g}<extra></extra>")],
    layout: plotLayout("Objective", "Iteration", "Objective"),
  }));
  if (trace.gradient_norm.some((value) => value !== null)) {
    plotInto(plots, () => ({
      traces: [line(trace.gradient_norm, "iteration %{x}<br>gradient norm %{y:.3g}<extra></extra>")],
      layout: plotLayout("Gradient norm", "Iteration", "Gradient norm", { yaxis: Object.assign(plotLayout("", "", "Gradient norm").yaxis, { type: "log" }) }),
    }));
  }
}

// ---- Diagnostics -----------------------------------------------------------------------

const RESIDUAL_LABELS = { cwres: "CWRES", iwres: "IWRES", wres: "WRES", npde: "NPDE" };

async function renderDiagnostics(view) {
  const data = await loadOnce("diagnostics");
  const residuals = data.residuals;
  const kinds = Object.keys(RESIDUAL_LABELS).filter((kind) => residuals[kind]);
  if (!kinds.includes(state.residual)) state.residual = kinds[0];
  const select = el("select", { id: "residual", onchange: (event) => { state.residual = event.target.value; renderDiagnostics(view).catch((error) => showError(view, error)); } },
    kinds.map((kind) => el("option", { value: kind, selected: kind === state.residual, text: RESIDUAL_LABELS[kind] })));
  const plots = el("div", { class: "plots" });
  const children = [
    el("h2", { text: "Residual diagnostics" }),
    el("p", { class: "lede", text: data.count + " observation records from the diagnostics report. Hover a point for its subject and time." }),
    kinds.length ? el("div", { class: "toolbar" }, el("label", { class: "inline", for: "residual" }, "Residual", select)) : null,
    plots,
  ];
  view.replaceChildren(...children.filter(Boolean));

  const text = (residuals.subject || []).map((subject, index) => subject + (residuals.time ? ", t = " + residuals.time[index] : ""));
  const scatter = (x, y) => ({ x, y, text, mode: "markers", type: "scatter", marker: { color: cssVariable("--accent"), size: 7, opacity: 0.75, line: { width: 0 } }, hovertemplate: "%{text}<br>x %{x:.4g}<br>y %{y:.4g}<extra></extra>" });
  const reference = (x0, y0, x1, y1) => ({ type: "line", x0, y0, x1, y1, line: { color: cssVariable("--muted"), width: 1, dash: "dot" } });
  const span = (values) => {
    const numbers = values.flat().filter((value) => typeof value === "number");
    return [Math.min(...numbers), Math.max(...numbers)];
  };
  for (const [key, label] of [["pred", "Population prediction"], ["ipred", "Individual prediction"]]) {
    if (!residuals[key] || !residuals.observation) continue;
    const [low, high] = span([residuals[key], residuals.observation]);
    plotInto(plots, () => ({
      traces: [scatter(residuals[key], residuals.observation)],
      layout: plotLayout("Observation against " + label.toLowerCase(), label, "Observation", { shapes: [reference(low, low, high, high)] }),
    }));
  }
  if (kinds.length) {
    const kind = state.residual;
    const name = RESIDUAL_LABELS[kind];
    if (residuals.time) {
      const [low, high] = span([residuals.time]);
      plotInto(plots, () => ({
        traces: [scatter(residuals.time, residuals[kind])],
        layout: plotLayout(name + " against time", "Time", name, { shapes: [reference(low, 0, high, 0)] }),
      }));
    }
    if (residuals.pred) {
      const [low, high] = span([residuals.pred]);
      plotInto(plots, () => ({
        traces: [scatter(residuals.pred, residuals[kind])],
        layout: plotLayout(name + " against population prediction", "Population prediction", name, { shapes: [reference(low, 0, high, 0)] }),
      }));
    }
  }
  if (data.eta_shrinkage && data.eta_shrinkage.length) {
    const rows = data.eta_shrinkage.map((entry) => el("tr", {},
      el("td", { text: entry.name }),
      el("td", { class: "num", text: significant(entry.population_sd, 3) }),
      el("td", { class: "num", text: significant(entry.empirical_sd, 3) }),
      el("td", { class: "num", text: significant(entry.sd_shrinkage_percent, 3) }),
      el("td", { class: "num", text: significant(entry.var_shrinkage_percent, 3) })));
    view.append(el("h3", { text: "Random-effect shrinkage" }),
      el("div", { class: "table-wrap" }, el("table", {},
        el("thead", {}, el("tr", {}, el("th", { text: "Random effect" }), el("th", { class: "num", text: "Population SD" }),
          el("th", { class: "num", text: "Empirical SD" }), el("th", { class: "num", text: "SD shrinkage (%)" }), el("th", { class: "num", text: "Variance shrinkage (%)" }))),
        el("tbody", {}, rows))));
    const definition = data.provenance && data.provenance.shrinkage_definition;
    const epsilon = data.epsilon_shrinkage_percent;
    view.append(el("p", { class: "note", text: [definition, epsilon !== null && epsilon !== undefined ? "Residual (epsilon) shrinkage: " + significant(epsilon, 3) + "%." : null].filter(Boolean).join(" ") }));
  }
}

// ---- Run bundle ------------------------------------------------------------------------

async function renderBundle(view) {
  const bundle = await loadOnce("bundle");
  const facts = el("dl", { class: "facts" });
  const add = (label, value, mono) => { if (value) facts.append(el("dt", { text: label }), el("dd", { class: mono ? "mono" : null, text: value })); };
  add("Directory", bundle.directory, true);
  add("Bundle", bundle.bundle_id, true);
  add("Command", bundle.command, true);
  facts.append(el("dt", { text: "Status" }), el("dd", {}, el("span", { class: "badge " + (bundle.status === "success" ? "good" : "warn"), text: bundle.status })));
  add("Written", bundle.created_at);
  add("MANTRA", bundle.engine_version);
  const environment = bundle.environment || {};
  add("Platform", [environment.os, environment.arch, environment.rustc_version].filter(Boolean).join(", "));
  if (environment.frontend) add("Frontend", environment.frontend.name + " " + environment.frontend.version + ": " + environment.frontend.call);
  if (environment.cli_args) add("Arguments", environment.cli_args.join(" "), true);

  const result = el("div", { id: "verify-result" });
  const available = state.status.cli.available;
  const button = el("button", { class: "action primary", type: "button", text: "Verify the bundle", disabled: !available, onclick: async () => {
    button.disabled = true;
    result.replaceChildren(el("p", { class: "note", text: "Running mantra verify-bundle." }));
    try {
      const verified = await api("bundle/verify", { method: "POST" });
      result.replaceChildren(el("div", { class: "notice " + (verified.valid ? "good" : "bad") },
        verified.valid ? "Verified: every stored file matches the hash the manifest records." : "The bundle does not verify.",
        verified.warnings.length ? el("div", { class: "note", text: verified.warnings.join(" ") }) : null,
        verified.valid ? null : el("pre", { class: "code", text: JSON.stringify(verified.report, null, 2) })));
    } catch (error) {
      result.replaceChildren(el("div", { class: "notice bad", text: error.message }));
    }
    button.disabled = false;
  } });

  const files = [...(bundle.inputs || []), ...(bundle.artifacts || [])];
  const rows = files.map((file) => el("tr", {},
    el("td", { class: "mono", text: file.path }), el("td", { text: file.kind || "" }),
    el("td", { class: "num", text: file.size_bytes === null || file.size_bytes === undefined ? "" : file.size_bytes.toLocaleString() }),
    el("td", { class: "hash", text: file.sha256 || "" })));
  view.replaceChildren(
    el("h2", { text: "Run bundle" }),
    el("p", { class: "lede", text: "The manifest MANTRA wrote with the run. Verifying runs mantra_verify_bundle(), which checks each stored file against its recorded hash." }),
    el("div", { class: "toolbar" }, button, available ? null : el("span", { class: "note", text: "Verifying needs the MANTRA command line." })),
    result,
    el("div", { class: "card" }, facts),
    el("h3", { text: "Stored files" }),
    el("div", { class: "table-wrap" }, el("table", {},
      el("thead", {}, el("tr", {}, el("th", { text: "File" }), el("th", { text: "Kind" }), el("th", { class: "num", text: "Bytes" }), el("th", { text: "SHA-256" }))),
      el("tbody", {}, rows))));
}

// ---- R code ----------------------------------------------------------------------------

async function renderCode(view) {
  const data = await loadOnce("code");
  const code = symbolsOn() ? data.code.replace(/mantra_table\((result|estimates)\)/, "mantra_table($1, symbols = TRUE)") : data.code;
  const copied = el("span", { class: "note", "aria-live": "polite" });
  view.replaceChildren(
    el("h2", { text: "R code" }),
    el("p", { class: "lede", text: "The mantralite calls that read what this session shows." }),
    el("div", { class: "toolbar" }, el("button", { class: "action", type: "button", text: "Copy", onclick: async () => {
      try { await navigator.clipboard.writeText(code); copied.textContent = "Copied."; }
      catch (error) { copied.textContent = "Select the text to copy it."; }
    } }), copied),
    el("pre", { class: "code", text: code }));
}

// ---- Shell -----------------------------------------------------------------------------

const RENDERERS = { overview: renderOverview, parameters: renderParameters, trace: renderTrace, diagnostics: renderDiagnostics, bundle: renderBundle, code: renderCode };

function loadOnce(name) {
  if (!state.loaded[name]) state.loaded[name] = api(name);
  return state.loaded[name];
}

function show(id) {
  for (const view of VIEWS) {
    const panel = document.getElementById("view-" + view.id);
    const tab = document.getElementById("tab-" + view.id);
    const active = view.id === id;
    panel.hidden = !active;
    tab.setAttribute("aria-selected", active ? "true" : "false");
    tab.tabIndex = active ? 0 : -1;
  }
  const panel = document.getElementById("view-" + id);
  if (!panel.dataset.rendered) {
    panel.dataset.rendered = "1";
    panel.replaceChildren(el("p", { class: "empty", text: "Loading." }));
    RENDERERS[id](panel).catch((error) => showError(panel, error));
  }
  if (location.hash !== "#" + id) history.replaceState(null, "", "#" + id);
}

function renderCli(cli) {
  const button = document.getElementById("cli");
  const detail = document.getElementById("cli-detail");
  button.classList.add(cli.available ? "ok" : "off");
  document.getElementById("cli-text").textContent = cli.available ? "MANTRA " + cli.version : "MANTRA command line not available";
  const facts = el("dl", { class: "facts" });
  if (cli.path) facts.append(el("dt", { text: "Executable" }), el("dd", { class: "mono", text: cli.path }), el("dt", { text: "Found by" }), el("dd", { text: cli.source }));
  if (cli.build) facts.append(el("dt", { text: "Build" }), el("dd", { class: "mono", text: cli.build }));
  if (cli.reason) facts.append(el("dt", { text: "Reason" }), el("dd", { text: cli.reason }));
  if (cli.differences) facts.append(el("dt", { text: "Commands" }), el("dd", { text: cli.differences + " differ from the ones this mantralite was generated from; see mantra_cli_info()." }));
  detail.replaceChildren(facts, el("p", { class: "note", text: cli.available
    ? "Reports are read without it. Inspecting the model and verifying a bundle run it."
    : "Reports are still read. Inspecting the model and verifying a bundle need it: see mantra_cli_info() in R." }));
  button.addEventListener("click", () => {
    detail.hidden = !detail.hidden;
    button.setAttribute("aria-expanded", detail.hidden ? "false" : "true");
  });
}

async function start() {
  const tabs = document.getElementById("tabs");
  try {
    state.status = await api("status");
  } catch (error) {
    document.getElementById("main").replaceChildren(el("div", { class: "notice bad", text: error.message }));
    return;
  }
  const status = state.status;
  renderCli(status.cli);
  document.getElementById("subject").textContent = status.command ? "mantra " + status.command : (status.has.model ? "model" : "");
  for (const view of VIEWS) {
    const enabled = view.has(status);
    tabs.append(el("button", { class: "tab", id: "tab-" + view.id, role: "tab", type: "button", "aria-controls": "view-" + view.id,
      disabled: !enabled, title: enabled ? null : "This session has nothing for this view", text: view.label, onclick: () => show(view.id) }));
    document.getElementById("view-" + view.id).setAttribute("aria-labelledby", "tab-" + view.id);
  }
  tabs.addEventListener("keydown", (event) => {
    if (event.key !== "ArrowRight" && event.key !== "ArrowLeft") return;
    const enabled = VIEWS.filter((view) => view.has(status)).map((view) => view.id);
    const current = enabled.indexOf(document.activeElement.id.replace("tab-", ""));
    if (current < 0) return;
    const next = enabled[(current + (event.key === "ArrowRight" ? 1 : enabled.length - 1)) % enabled.length];
    show(next);
    document.getElementById("tab-" + next).focus();
  });
  const fromHash = () => {
    const wanted = location.hash.replace("#", "");
    const view = VIEWS.find((candidate) => candidate.id === wanted && candidate.has(status));
    show(view ? view.id : "overview");
  };
  window.addEventListener("hashchange", fromHash);
  fromHash();
}

start();
