// mantra_app(): what every view shares. The API's envelope, element building, number display,
// and the page's state with its address. Nothing is computed here beyond rounding for display.
"use strict";
window.mantra = (function () {
  // Requests resolve against the page's own address, so a reverse proxy's prefix is kept.
  async function api(path, body) {
    const options = body === undefined ? {} : {
      method: "POST", headers: { "Content-Type": "application/json" }, body: JSON.stringify(body),
    };
    let response, payload = null;
    try {
      response = await fetch(new URL("api/v1/" + path, document.baseURI), options);
      payload = await response.json();
    } catch (error) {
      if (!response) throw Object.assign(new Error("The application's server did not answer. Is the R session that started it still running?"), { code: "NO_SERVER" });
    }
    if (payload && payload.ok === true) return payload.data;
    const failure = payload && payload.error;
    const message = (failure && (failure.message || failure)) || "The request failed (" + response.status + ").";
    throw Object.assign(new Error(message), { code: (failure && failure.code) || "ERROR" });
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
    for (const child of children.flat(Infinity)) {
      if (child === null || child === undefined || child === false) continue;
      node.append(child instanceof Node ? child : document.createTextNode(String(child)));
    }
    return node;
  }

  // Replaces a node's children, taking what el() takes: nodes, text, lists of them, and nothing.
  function set(node, ...children) {
    node.replaceChildren(...children.flat(Infinity)
      .filter((child) => child !== null && child !== undefined && child !== false)
      .map((child) => (child instanceof Node ? child : document.createTextNode(String(child)))));
    return node;
  }

  // Waits on a task the server started, saying how long it has run. Its value, or its error.
  async function wait(task, tick) {
    let state = task;
    while (state.state === "running") {
      if (tick) tick(state);
      await new Promise((resolve) => setTimeout(resolve, 700));
      state = await api("jobs/" + state.id);
    }
    if (state.state === "done") return state.result;
    if (state.state === "cancelled") throw Object.assign(new Error("Cancelled."), { code: "CANCELLED" });
    throw Object.assign(new Error((state.error && state.error.message) || "The task failed."), { code: state.error && state.error.code });
  }

  // A form in the page's dialog: fields, the action, and the R call MANTRA's answer came with.
  function form(title, lead, fields, submitLabel, run) {
    const dialog = document.getElementById("lightbox");
    const status = el("div", { class: "muted", role: "status" });
    const code = el("pre", { class: "code", hidden: true });
    const submit = el("button", { type: "submit", class: "btn primary", text: submitLabel });
    const node = el("form", { class: "form", method: "dialog" },
      el("div", { class: "bar2" }, el("h2", { class: "serif", style: "font-size: var(--text-xl)", text: title }), el("span", { class: "spacer" }),
        el("button", { type: "button", class: "btn small quiet", text: "Close", onclick: () => dialog.close() })),
      lead ? el("p", { class: "muted", text: lead }) : null, fields,
      el("div", { class: "actions" }, submit), status, code);
    node.onsubmit = async (event) => {
      event.preventDefault();
      submit.disabled = true; status.className = "muted"; status.textContent = "Asking MANTRA…";
      try {
        const done = await run();
        status.textContent = done.message || "Recorded.";
        if (done.code) { code.hidden = false; code.textContent = done.code; }
        if (done.node) code.before(done.node);
        submit.remove();
      } catch (error) { status.className = "bad-text"; status.textContent = error.message; submit.disabled = false; }
    };
    set(dialog, node);
    dialog.setAttribute("aria-label", title);
    dialog.showModal();
  }
  function field(label, control, hint) {
    return el("label", { class: "field" }, el("span", { text: label }), control, hint ? el("span", { class: "hint", text: hint }) : null);
  }

  // A file's size in the unit it reads best in.
  function bytes(size) {
    if (!(size >= 0)) return "";
    if (size < 1024) return size + " B";
    if (size < 1024 * 1024) return (size / 1024).toFixed(size < 10240 ? 1 : 0) + " kB";
    return (size / 1024 / 1024).toFixed(1) + " MB";
  }

  // Significant digits, as mantra_table() rounds for display.
  function significant(value, digits) {
    digits = digits || 3;
    if (value === null || value === undefined || Number.isNaN(value)) return "";
    if (typeof value !== "number") return String(value);
    if (value === 0) return "0";
    const rounded = Number(value.toPrecision(digits));
    const magnitude = Math.abs(rounded);
    if (magnitude >= 1e6 || magnitude < 1e-4) return rounded.toExponential(digits - 1);
    return rounded.toFixed(Math.max(0, digits - 1 - Math.floor(Math.log10(magnitude))));
  }
  // An objective is read to two decimals, as a run table prints it.
  function objective(value) {
    return typeof value === "number" ? value.toFixed(2) : "";
  }
  function stored(key, fallback) {
    try { return localStorage.getItem("mantralite." + key) || fallback; } catch (error) { return fallback; }
  }
  function store(key, value) {
    try { localStorage.setItem("mantralite." + key, value); } catch (error) { /* a private window */ }
  }

  // Whether parameters are shown by their symbols: kept with the browser, on until turned off.
  function symbolsOn() { return stored("symbols", "on") === "on"; }
  function symbolSwitch(redraw) {
    const box = el("input", { type: "checkbox", id: "symbols", checked: symbolsOn(), onchange: () => { store("symbols", box.checked ? "on" : "off"); redraw(); } });
    return el("label", { class: "muted switch", title: "Show variances and residual errors by their symbols, or by their names in the report" }, box, "Symbols");
  }
  // A parameter as it is shown: its symbol with a subscript where it has one, or its name. The
  // server says which symbol, from the model; the name in the report is always the tooltip.
  function parameter(name, symbols) {
    const symbol = symbolsOn() && symbols && Object.hasOwn(symbols, name) && symbols[name];
    return symbol ? el("span", { class: "symbol", title: name }, symbol.base, el("sub", { text: symbol.sub })) : el("span", { title: name, text: name });
  }

  // The address: #/<project>/<model>/<tab>. A model is named by its short id.
  function readRoute() {
    const parts = location.hash.replace(/^#\/?/, "").split("/").map((part) => {
      const value = decodeURIComponent(part);
      return value && value !== "-" ? value : null;
    });
    return { project: parts[0] || null, model: parts[1] || null, tab: parts[2] || null };
  }
  function go(route) {
    const now = Object.assign(readRoute(), route);
    const parts = [now.project, now.model, now.tab];
    while (parts.length && !parts[parts.length - 1]) parts.pop();
    const hash = "#/" + parts.map((part) => encodeURIComponent(part || "-")).join("/");
    if (hash !== location.hash) location.hash = hash;
  }

  // One run in a line, without its command where the name beside it says it.
  function runLine(run, name) {
    const parts = name && name.startsWith(run.command) ? [] : [run.command];
    if (typeof run.objective === "number") parts.push(objective(run.objective));
    if (run.execution_state && run.execution_state !== "completed") parts.push(run.execution_state);
    else if (run.converged === false) parts.push("not converged");
    return parts.join(" · ") || run.execution_state || "";
  }
  // How many runs of each command a model has.
  function runsSaid(model) {
    const counts = new Map();
    for (const run of model.runs) counts.set(run.command, (counts.get(run.command) || 0) + 1);
    return counts.size ? " · " + [...counts].map(([command, count]) => (count > 1 ? count + " " : "") + command).join(", ") : "";
  }
  function runDot(run) {
    if (run.selected_by.length) return "fit";
    return run.execution_state === "completed" ? "ok" : run.execution_state === "failed" ? "bad" : "off";
  }
  function modelDot(model) {
    if (model.selected) return "fit";
    if (!model.runs.length) return "off";
    return model.runs.some((run) => run.execution_state !== "completed") ? "off" : "ok";
  }

  return { api, el, set, wait, form, field, bytes, significant, objective, parameter, symbolSwitch, symbolsOn, stored, store, readRoute, go, runLine, runsSaid, runDot, modelDot, state: {} };
})();
