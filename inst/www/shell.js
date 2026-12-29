// mantra_app(): the shell. One workspace, its projects always in the bar, and three layouts of
// the same selection: a tree, a map and columns.
"use strict";
(function (m) {
  const { el, api } = m;
  const stage = document.getElementById("stage");
  const LAYOUTS = [["tree", "Tree"], ["map", "Map"], ["columns", "Columns"]];
  const state = m.state = {
    workspace: null, project: null, shelf: null, layout: m.stored("layout", "tree"),
    filter: "", scope: "all", collapsed: new Set(), expanded: new Set(), digits: 3,
    run: null, plotset: null, figureScope: "model", focusTab: false, jobs: [], commands: null, watching: null,
  };

  function findModel(project, token) {
    const revision = project.revisions.find((entry) => entry.short_id === token || entry.id === token);
    return (revision && m.modelOf(project, revision.id)) || project.models.find((model) => model.label === token) || null;
  }
  async function load(pid) { return m.relate(await api("p/" + encodeURIComponent(pid))); }
  function defaultModel(project) {
    return project.models.find((model) => model.selected) || project.models.find((model) => model.runs.length) || project.models[0] || null;
  }

  function view(project, model) {
    const redraw = () => draw();
    return {
      selected: model && model.id, filter: state.filter, scope: state.scope, collapsed: state.collapsed, expanded: state.expanded,
      jobs: state.jobs, commands: state.commands, writable: Boolean(state.workspace && state.workspace.cli && state.workspace.cli.available),
      onChanged: async (select, message) => {
        state.project = await load(project.id);
        state.flash = message || null;
        const made = select && m.modelOf(state.project, select);
        if (made) state.run = null;
        watch();
        if (made) m.go({ project: project.id, model: made.short_id }); else redraw();
      },
      onCancel: async (job) => { try { await api(`p/${project.id}/jobs/${encodeURIComponent(job)}/cancel`, {}); } catch (error) { /* its state says so */ } watch(); },
      tab: m.readRoute().tab, digits: state.digits, run: state.run, plotset: state.plotset, figureScope: state.figureScope, shelf: state.shelf,
      // A run selects its model, opened on that run: on its estimates where it is a fit.
      onSelect: (other, run) => {
        const before = location.hash, chosen = run && project.runs.find((entry) => entry.attempt_id === run);
        state.run = run || null;
        m.go(Object.assign({ project: project.id, model: other.short_id }, chosen ? { tab: typeof chosen.objective === "number" ? "parameters" : "overview" } : {}));
        if (location.hash === before) redraw();
      },
      onToggle: (id) => { state.collapsed.has(id) ? state.collapsed.delete(id) : state.collapsed.add(id); redraw(); },
      onExpand: (id) => { state.expanded.add(id); redraw(); },
      onFilter: (text) => { state.filter = text; redraw(); const input = document.getElementById("model-filter"); if (input) { input.focus(); input.setSelectionRange(text.length, text.length); } },
      onScope: (scope) => { state.scope = scope; redraw(); },
      onTab: (tab, focus) => { state.focusTab = Boolean(focus); m.go({ tab }); },
      onSymbols: redraw,
      onDigits: (digits) => { state.digits = digits; redraw(); },
      onRun: (run) => { state.run = run; redraw(); },
      onPlotset: (chosen) => { state.plotset = chosen; redraw(); },
      onFigureScope: (scope) => { state.figureScope = scope; redraw(); },
      flash: state.flash, earlier: state.earlier, designRequest: state.designRequest, designView: state.designView,
      onDesign: (message) => { state.flash = message; state.designRequest = null; redraw(); },
      onDesignDraft: (designView, request) => { state.designView = designView; state.designRequest = request; },
      onEarlier: (show) => { state.earlier = show; redraw(); },
      onShelf: async (message) => { state.shelf = await api("shelf"); state.flash = message || null; redraw(); },
      onDrawn: async (drawn, message) => { state.project = await load(project.id); state.plotset = drawn; state.flash = message || null; redraw(); },
    };
  }

  function renderBar() {
    const projects = (state.workspace && state.workspace.projects) || [];
    const current = m.readRoute().project;
    const nav = document.getElementById("projects");
    // Two projects of one name are told apart by where they are.
    const twice = new Set(projects.map((project) => project.name).filter((name, index, all) => all.indexOf(name) !== index));
    const shown = (project) => (twice.has(project.name) ? project.name + " · " + project.relative : project.name);
    const home = el("button", { type: "button", class: "btn quiet small", "aria-current": String(!current), text: "All projects · " + projects.length, onclick: () => { location.hash = "#/"; } });
    if (projects.length <= 3) {
      m.set(nav, projects.map((project) => el("button", { type: "button", class: "btn quiet", "aria-current": String(project.id === current),
        title: project.relative, text: shown(project), onclick: () => m.go({ project: project.id, model: null, tab: null }) })), home);
    } else {
      m.set(nav, el("select", { "aria-label": "Project", onchange: (event) => m.go({ project: event.target.value || null, model: null, tab: null }) },
        el("option", { value: "", text: "Choose a project" }), projects.map((project) => el("option", { value: project.id, selected: project.id === current, text: project.name + " · " + project.relative }))), home);
    }
    m.set(document.getElementById("layouts"), LAYOUTS.map(([id, label]) => el("button", { type: "button", "aria-pressed": String(state.layout === id), text: label,
      onclick: () => { state.layout = id; m.store("layout", id); renderBar(); draw(); } })));
    const cli = state.workspace && state.workspace.cli;
    if (cli) {
      document.querySelector("#cli .dot").className = "dot " + (cli.available ? "ok" : "off");
      document.getElementById("cli-text").textContent = cli.available ? "mantra " + (cli.version || "") : "no MANTRA command line";
      document.getElementById("cli").title = cli.available ? cli.path : cli.reason || "";
    }
  }

  function home() {
    const workspace = state.workspace;
    const count = (project, kind, word) => (project.counts[kind] || 0) + " " + word;
    m.set(stage, el("div", { class: "home fade-in" },
      el("div", {}, el("div", { class: "eyebrow", text: workspace.root ? "Workspace" : "No workspace" }),
        el("h1", {}, workspace.name || "mantralite", " ", el("em", { text: workspace.projects.length === 1 ? "one project." : workspace.projects.length + " projects." })),
        workspace.root ? el("div", { class: "mono muted", style: "margin-top: 8px", text: workspace.root }) : null),
      workspace.projects.length ? el("div", { class: "cards" }, workspace.projects.map((project) => el("button", { type: "button", class: "card", disabled: !project.opens, onclick: () => m.go({ project: project.id }) },
        el("span", { class: "serif", style: "font-size: 1.2rem", text: project.name }),
        el("span", { class: "mono muted", text: project.relative }),
        !project.opens ? el("span", { class: "bad-text", text: "MANTRA does not open it: " + (project.reason || "it gave no reason") })
        : el("span", { class: "muted", text: [count(project, "revisions", "models"), count(project, "runs", "runs"), count(project, "figures", "figures"), count(project, "plotsets", "plotsets")].join(" · ") }))))
        : !workspace.cli.available ? null : el("p", { class: "empty", text: "No MANTRA project (a directory with a project.json) was found under this directory. Start one with mantra_project_init()." }),
      workspace.loose ? el("div", {}, el("a", { class: "btn", href: "result.html", text: "Open the result this session was started with" })) : null,
      !workspace.cli.available ? el("div", { class: "notice", text: "Finding and reading projects needs the MANTRA command line: " + (workspace.cli.reason || "it was not found") + "." }) : null));
  }

  // A redraw replaces the panes. What had the keyboard's focus is found again by what it was:
  // the selected model's row, or the control of the same name.
  function focusKey() {
    const node = document.activeElement;
    if (!node || !stage.contains(node)) return null;
    if (node.id) return { id: node.id };
    if (node.closest('[role="tree"], .list, .map-canvas, .band')) return { selected: true };
    return { tag: node.tagName, text: (node.getAttribute("aria-label") || node.textContent || "").trim().replace(/[·:].*$/, "").slice(0, 40), region: (node.closest(".pane") || stage).className };
  }
  function refocus(key) {
    if (!key || stage.contains(document.activeElement) && document.activeElement !== document.body) return;
    let node = null;
    if (key.id) node = document.getElementById(key.id);
    else if (key.selected) node = stage.querySelector('[role="tree"] [aria-selected="true"], [role="tree"] [aria-current="true"], .list [aria-current="true"], .map-canvas [aria-current="true"], .band [aria-current="true"]');
    else node = [...stage.querySelectorAll(key.tag)].find((other) => (other.closest(".pane") || stage).className === key.region && (other.getAttribute("aria-label") || other.textContent || "").trim().replace(/[·:].*$/, "").slice(0, 40) === key.text);
    if (node) node.focus({ preventScroll: true });
  }
  function draw() { const key = focusKey(); drawNow(); refocus(key); }

  function drawNow() {
    const project = state.project;
    if (!project) return;
    const route = m.readRoute();
    const model = (route.model && findModel(project, route.model)) || defaultModel(project);
    if (!model) { m.set(stage, el("div", { class: "home" }, el("p", { class: "empty", text: "This project has no model yet." }))); return; }
    const v = view(project, model);
    const detail = el("section", { class: "pane detail", "aria-label": "Selected model" });
    if (state.layout === "map") {
      const map = el("section", { class: "pane map", "aria-label": "Project map" });
      detail.className = "pane sheet";
      m.set(stage, map, detail);
      m.map.render(map, project, v);
      m.detail.render(detail, project, model, v);
    } else if (state.layout === "columns") {
      const g = m.graph(project);
      const { shown } = m.tree.visible(project, g, v);
      const models = el("nav", { class: "pane col", "aria-label": "Models", style: "flex-basis: 17rem" }, m.tree.controls(v),
        el("div", { class: "eyebrow", style: "padding: 12px 10px 6px", text: "Models · " + shown.size + " of " + project.models.length }),
        el("ul", { class: "list" }, project.models.filter((other) => shown.has(other.id)).map((other) => el("li", {}, el("button", { type: "button", class: "row", "aria-current": String(other.id === model.id), onclick: () => v.onSelect(other) },
          el("span", { class: "dot " + m.modelDot(other), "aria-hidden": "true" }), el("span", { class: "text" }, el("span", { class: "name", text: other.label }), el("span", { class: "sub", text: m.difference(project, other) + m.runsSaid(other) })))))));
      const derived = [...(g.down.get(model.id) || [])].map((id) => g.byId.get(id));
      const second = el("nav", { class: "pane col", "aria-label": "Runs and derived models of " + model.label },
        el("div", { class: "eyebrow", style: "padding: 0 10px 6px", text: "Runs · " + model.runs.length }),
        el("ul", { class: "list" }, model.runs.map((run) => el("li", {}, el("button", { type: "button", class: "row", "aria-current": String(run.attempt_id === state.run), onclick: () => v.onSelect(model, run.attempt_id) },
          el("span", { class: "dot " + m.runDot(run), "aria-hidden": "true" }),
          el("span", { class: "text" }, el("span", { class: "name", text: m.runName(project, run) }), el("span", { class: "sub", text: m.runLine(run, m.runName(project, run)) + (run.reads ? " · from " + m.runPhrase(project, run.reads.attempt, model) : "") })))))),
        el("div", { class: "eyebrow quiet", style: "padding: 14px 10px 6px", text: "Made from it · " + derived.length }),
        el("ul", { class: "list" }, derived.map((other) => el("li", {}, el("button", { type: "button", class: "row", onclick: () => v.onSelect(other) },
          el("span", { class: "dot " + m.modelDot(other), "aria-hidden": "true" }), el("span", { class: "text" }, el("span", { class: "name", text: other.label }), el("span", { class: "sub", text: m.difference(project, other) })))))));
      const strip = el("section", { class: "shelf-strip", "aria-label": "Plotset shelf" },
        el("div", { class: "lead" }, el("h2", { class: "serif", style: "font-size: 1.1rem" }, "Plotset ", el("em", { text: "shelf" })), el("div", { class: "muted", style: "font-size: var(--text-xs); margin-top: 4px", text: "Draw any plotset on the open model, or collect one from a project." })),
        m.detail.shelf(project, model, v));
      // The shelf stays below where figures are drawn and chosen, and out of the way elsewhere.
      const shelved = ["overview", "figures", ""].includes(v.tab || "");
      const right = el("div", { style: "flex: 1 1 0; min-width: 0; display: flex; flex-direction: column" }, detail, shelved ? strip : null);
      detail.style.flex = "1 1 0";
      m.set(stage, models, second, right);
      m.detail.render(detail, project, model, v, { shelf: false });
    } else {
      const tree = el("div");
      const rail = el("nav", { class: "pane rail", "aria-label": "Models of " + project.name }, m.tree.controls(v), tree);
      m.set(stage, rail, detail);
      m.tree.render(tree, project, v);
      m.detail.render(detail, project, model, v);
    }
    if (state.focusTab) { state.focusTab = false; const tab = document.querySelector('.tab[aria-selected="true"]'); if (tab) tab.focus(); }
    document.title = model.label + " · " + project.name + " · mantralite";
  }

  // The project's runs in progress are MANTRA's jobs: asked for while any is running, and once
  // more when the last ends, so the run it recorded appears.
  function brief(job) {
    return { id: job.id, state: job.state, message: job.message, elapsed: job.elapsed_ms ? Math.round(job.elapsed_ms / 1000) + " s" : "",
      last: (job.last || "") + (job.iteration !== undefined && job.iteration !== null ? " " + job.iteration : "") };
  }
  async function watch() {
    clearTimeout(state.watching);
    const project = state.project;
    if (!project) return;
    let jobs = [];
    try { jobs = (await api(`p/${project.id}/jobs`)).jobs.map(brief); } catch (error) { return; }
    if (state.project !== project) return;
    const running = jobs.some((job) => ["running", "queued", "cancelling"].includes(job.state));
    const signature = (list) => list.map((job) => job.id + job.state + job.last).join();
    const changed = signature(state.jobs) !== signature(jobs), settled = (list) => list.map((job) => job.id + job.state).join();
    // A job that ended since the last look recorded a run: the project is read again.
    const ended = state.jobsKnown && settled(state.jobs) !== settled(jobs);
    state.jobs = jobs; state.jobsKnown = true;
    if (ended) { try { state.project = await load(project.id); } catch (error) { /* shown on the next read */ } }
    if (changed) draw();
    const now = running;
    if (now) state.watching = setTimeout(watch, 2000);
  }

  async function route() {
    if (state.routed !== location.hash) state.flash = null;
    state.routed = location.hash;
    renderBar();
    const { project: pid } = m.readRoute();
    if (!pid) { state.project = null; document.title = "mantralite"; home(); return; }
    if (!state.project || state.project.id !== pid) {
      state.project = null; state.collapsed = new Set(); state.expanded = new Set(); state.filter = ""; state.run = null; state.plotset = null;
      m.set(stage, el("div", { class: "home" }, el("div", { class: "skel", style: "height: 3rem; max-width: 24rem" }), el("div", { class: "skel", style: "height: 16rem" })));
      try {
        state.project = await load(pid);
        state.scope = state.project.models.length > 40 && state.project.edges.length ? "lineage" : "all";
        state.jobs = []; state.jobsKnown = false;
        watch();
        if (!state.commands) api(`p/${encodeURIComponent(pid)}/transform`).then((help) => { state.commands = help.commands; draw(); }).catch(() => {});
      } catch (error) {
        m.set(stage, el("div", { class: "home" }, el("div", { class: "notice bad", role: "alert", text: error.message })));
        return;
      }
    }
    draw();
  }

  function theme(next) {
    const root = document.documentElement;
    if (next) { root.dataset.theme = next; m.store("theme", next); }
    const dark = root.dataset.theme ? root.dataset.theme === "dark" : !matchMedia("(prefers-color-scheme: light)").matches;
    const button = document.getElementById("theme");
    button.textContent = dark ? "Light" : "Dark";
    button.onclick = () => theme(dark ? "light" : "dark");
  }

  async function start() {
    const saved = m.stored("theme", "");
    if (saved) document.documentElement.dataset.theme = saved;
    theme();
    try {
      state.workspace = await api("workspace");
      // A session opened on one report, with no project to show, is the result page.
      if (!state.workspace.projects.length && state.workspace.loose) { location.replace("result.html"); return; }
      api("shelf").then((shelf) => { state.shelf = shelf; if (state.project) draw(); }).catch(() => {});
      if (state.workspace.projects.length === 1 && !m.readRoute().project) { m.go({ project: state.workspace.projects[0].id }); }
    } catch (error) {
      m.set(stage, el("div", { class: "home" }, el("div", { class: "notice bad", role: "alert", text: error.message })));
      return;
    }
    window.addEventListener("hashchange", route);
    route();
  }
  start();
})(window.mantra);
