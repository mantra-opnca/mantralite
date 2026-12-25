// The models of a project and what hangs from each, as one tree: a model, the runs made with
// it, what was run from a run's result, the estimates kept from a fit, and the models changed
// from it. The server says how each is related (R/app-lineage.R); this file only draws it.
// Lineage is a graph: a composed model has several parents, so the tree lists a model under
// one of them and the map draws every link.
"use strict";
(function (m) {
  const { el } = m;
  const FEW = 12, MANY = 24;

  // The payload lists models with the ids of their runs. Here each holds its runs, and each run
  // its model, so every view reads one object. `project.revisions` keeps what MANTRA recorded.
  function relate(project) {
    const runs = new Map(project.runs.map((run) => [run.attempt_id, run]));
    project.revisions = project.models;
    project.models = project.tree.models.map((model) => Object.assign({}, model, { runs: model.runs.map((id) => runs.get(id)).filter(Boolean) }));
    project.edges = project.tree.links;
    for (const model of project.models) for (const run of model.runs) run.model = model;
    return project;
  }
  function runOf(project, attempt) { return project.runs.find((run) => run.attempt_id === attempt) || null; }
  function modelOf(project, revision) { return project.models.find((model) => model.revisions.includes(revision)) || null; }

  function graph(project) {
    const byId = new Map(project.models.map((model) => [model.id, model]));
    const children = new Map(), linked = new Map(), kept = new Map(), readers = new Map();
    const push = (map, key, value) => { if (!map.has(key)) map.set(key, []); map.get(key).push(value); };
    const link = (a, b) => { if (!linked.has(a)) linked.set(a, new Set()); linked.get(a).add(b); };
    for (const model of project.models) {
      if (!model.parent) continue;
      // Estimates kept in the model they were fitted with stand under that fit.
      const fit = model.link.kind === "estimates" && runOf(project, model.link.attempt);
      if (fit && fit.model && fit.model.id === model.parent) push(kept, fit.attempt_id, model);
      else push(children, model.parent, model);
    }
    for (const run of project.runs) if (run.reads && run.model) push(readers, run.reads.attempt, run);
    const up = new Map(), down = new Map();
    for (const edge of project.edges) {
      if (!byId.has(edge.from) || !byId.has(edge.to)) continue;
      if (!up.has(edge.to)) up.set(edge.to, new Set()); up.get(edge.to).add(edge.from);
      if (!down.has(edge.from)) down.set(edge.from, new Set()); down.get(edge.from).add(edge.to);
      link(edge.from, edge.to); link(edge.to, edge.from);
    }
    const reach = (start, step) => {
      const seen = new Set(), queue = [start];
      while (queue.length) for (const next of step.get(queue.pop()) || []) if (!seen.has(next)) { seen.add(next); queue.push(next); }
      return seen;
    };
    const lineage = (id) => new Set([id, ...reach(id, up), ...reach(id, down)]);
    const roots = project.models.filter((model) => !model.parent);
    return { byId, children, kept, readers, linked, up, down, lineage, roots };
  }

  // ---- In words ----
  // A run without a name of its own is told from the model's others by the end of its id.
  function runName(project, run) { return run.names[0] || run.command + " " + run.attempt_id.replace(/^.*-/, "…"); }
  function runPhrase(project, attempt, besides) {
    const run = runOf(project, attempt);
    if (!run) return attempt;
    return runName(project, run) + (run.model && run.model !== besides ? " of " + run.model.label : "");
  }
  function changes(link) {
    const said = link.changes || [];
    return said.slice(0, 3).join(", ") + (said.length > 3 ? ` and ${said.length - 3} more` : "");
  }
  // How a model differs from the one it is listed under, in a line.
  function difference(project, model) {
    const link = model.link;
    if (!link) return model.imported ? "imported" : (model.origin || "").replace(/_/g, " ");
    if (link.kind === "estimates") {
      const fit = runOf(project, link.attempt);
      return fit && fit.model && fit.model.id === model.parent ? "the fit's estimates, kept" : "starts from " + runPhrase(project, link.attempt);
    }
    if (link.kind === "start") return "other starting values: " + changes(link);
    if (link.relation === "composed_from") return "composed of " + model.parents.length + " models";
    return changes(link) || link.note || (link.capture === "asserted" ? "parent stated by a person" : "edited outside MANTRA");
  }
  // The same as a sentence, with the models and runs it names as links.
  function sentence(project, model, open) {
    const link = model.link;
    const other = (id) => { const found = modelOf(project, id); return found ? open(found) : id; };
    if (!link) return model.imported ? ["Imported with its runs. The project records no model it came from."] : ["A first model: it was not made from another one."];
    const stated = link.capture === "recorded" ? [] : link.capture === "asserted" ? [" A person stated this link; MANTRA did not see the change happen."] : [" The change was made outside MANTRA."];
    const more = model.parents.filter((id) => id !== model.parent);
    const also = more.length && link.relation !== "composed_from" ? [" Also linked to ", ...more.flatMap((id, index) => (index ? [", ", other(id)] : [other(id)])), "."] : [];
    if (link.kind === "estimates") {
      const fit = runOf(project, link.attempt);
      const run = fit ? open(fit.model, fit) : link.attempt;
      return fit && fit.model && fit.model.id === model.parent ? ["The same model as ", other(model.parent), ", with the estimates of ", run, " as its values.", ...also]
        : ["The structure of ", other(model.parent), ", starting from the estimates of ", run, fit && fit.model ? [" (", open(fit.model), ")"] : "", ".", ...also];
    }
    if (link.kind === "start") return ["The same model as ", other(model.parent), " with other starting values: ", (link.changes || []).join(", "), ".", ...stated, ...also];
    if (link.relation === "composed_from") return ["Composed of ", ...model.parents.flatMap((id, index) => (index ? [", ", other(id)] : [other(id)])), "."];
    return ["Changed from ", other(model.parent), (link.changes || []).length ? ": " + link.changes.join(", ") : "", ".", ...stated, ...also];
  }

  function matches(project, model, words) {
    const text = [model.label, model.model_id, model.short_id, model.note, difference(project, model), ...model.names,
      ...model.runs.flatMap((run) => [run.command, run.execution_state, run.attempt_id, ...run.names])].join(" ").toLowerCase();
    return words.every((word) => text.includes(word));
  }

  // The models a scope and a filter leave, with the ancestors that lead to them.
  function visible(project, g, view) {
    let keep = new Set(project.models.map((model) => model.id));
    if (view.scope === "lineage" && view.selected && g.byId.has(view.selected)) keep = g.lineage(view.selected);
    if (view.scope === "named") keep = new Set(project.models.filter((model) => model.names.length || model.runs.some((run) => run.names.length) || model.selected).map((model) => model.id));
    const words = (view.filter || "").toLowerCase().split(/\s+/).filter(Boolean);
    if (words.length) keep = new Set([...keep].filter((id) => matches(project, g.byId.get(id), words)));
    const shown = new Set(keep);
    for (const id of keep) for (let at = g.byId.get(id).parent; at && !shown.has(at); at = g.byId.get(at).parent) shown.add(at);
    return { keep, shown, filtered: words.length > 0 };
  }

  // One line of the tree: a model or a run.
  function row(view, line) {
    const button = el("button", {
      type: "button", class: "row" + (line.run ? " run" : ""), role: "treeitem", "aria-level": line.depth + 1,
      "aria-selected": line.selected ? "true" : "false", "aria-expanded": line.kids ? String(line.open) : null,
      tabindex: line.selected ? "0" : "-1", "data-id": line.id, title: line.title || null,
      style: "padding-left: " + (10 + line.depth * 16) + "px", onclick: line.act,
    },
    line.kids ? el("span", { class: "twist", "aria-hidden": "true", text: line.open ? "▾" : "▸", onclick: (event) => { event.stopPropagation(); view.onToggle(line.id); } })
      : el("span", { class: "twist", "aria-hidden": "true" }),
    el("span", { class: "dot " + line.dot, "aria-hidden": "true" }),
    el("span", { class: "text" }, el("span", { class: "name", text: line.name }), el("span", { class: "sub", text: line.sub })));
    if (line.dim) button.style.opacity = "0.6";
    return el("li", { role: "none" }, button);
  }

  function render(container, project, view) {
    const g = graph(project);
    const { keep, shown, filtered } = visible(project, g, view);
    const big = project.models.length > 80, busy = project.models.length > MANY;
    let rows = [];
    const drawnRuns = new Set(), drawnModels = new Set();
    // A run counts as part of the tree under the run it read, wherever that is.
    const isOpen = (id, count, folded) => count > 0 && (filtered || view.collapsed.has(id) === Boolean(folded));
    const walkRun = (run, depth, dim) => {
      if (drawnRuns.has(run.attempt_id)) return;
      drawnRuns.add(run.attempt_id);
      const readers = (g.readers.get(run.attempt_id) || []).filter((other) => shown.has(other.model.id));
      const kept = (g.kept.get(run.attempt_id) || []).filter((model) => shown.has(model.id));
      const count = readers.length + kept.length, open = isOpen(run.attempt_id, count);
      rows.push(row(view, { id: run.attempt_id, run: true, depth, kids: count, open, dim, dot: m.runDot(run),
        selected: view.selected === run.model.id && view.run === run.attempt_id, title: run.attempt_id,
        name: runName(project, run), sub: m.runLine(run, runName(project, run)) + readSaid(run), act: () => view.onSelect(run.model, run.attempt_id) }));
      if (!open) return;
      for (const other of readers) walkRun(other, depth + 1, dim);
      for (const model of kept) walk(model, depth + 1);
    };
    const readSaid = (run) => {
      if (!run.reads) return "";
      const from = runOf(project, run.reads.attempt);
      const what = run.reads.what === "parameter_uncertainty_report" ? "over its parameter uncertainty" : "at its estimates";
      return from && from.model !== run.model ? ` · reads ${runPhrase(project, run.reads.attempt)}` : run.command === "simulate" ? " · " + what : "";
    };
    // Whether a run is listed under the run it read, and not directly under its model.
    const under = (run, model) => {
      const from = run.reads && runOf(project, run.reads.attempt);
      return Boolean(from && from.model && (from.model === model || (shown.has(from.model.id) && !busy)));
    };
    const walk = (model, depth) => {
      if (!shown.has(model.id) || drawnModels.has(model.id)) return;
      drawnModels.add(model.id);
      const kids = (g.children.get(model.id) || []).filter((child) => shown.has(child.id));
      const estimates = model.runs.flatMap((run) => g.kept.get(run.attempt_id) || []).filter((child) => shown.has(child.id));
      // In a large project a model's runs are listed when it is the selected one.
      const withRuns = !busy || model.id === view.selected || filtered;
      const here = new Set(model.runs.map((run) => run.attempt_id));
      const runs = withRuns ? model.runs.filter((run) => !under(run, model)) : [];
      const count = kids.length + runs.length + (withRuns ? 0 : estimates.length);
      const open = isOpen(model.id, count, big && depth >= 3);
      rows.push(row(view, { id: model.id, depth, kids: count, open, dim: !keep.has(model.id), dot: m.modelDot(model),
        selected: model.id === view.selected && !(view.run && here.has(view.run) && open && drawnUnder(model, view.run)), name: model.label,
        sub: difference(project, model) + (model.parents.length > 1 && model.link.relation !== "composed_from" ? " · " + model.parents.length + " parents" : "") + (withRuns ? "" : m.runsSaid(model)),
        title: model.note || null, act: () => view.onSelect(model) }));
      if (!open) return;
      for (const run of runs) walkRun(run, depth + 1, !keep.has(model.id));
      if (!withRuns) for (const child of estimates) walk(child, depth + 1);
      const all = view.expanded.has(model.id) || filtered || kids.length <= FEW;
      for (const child of all ? kids : kids.slice(0, FEW)) walk(child, depth + 1);
      if (!all) rows.push(el("li", { role: "none" }, el("button", {
        type: "button", class: "row more", style: "padding-left: " + (54 + depth * 16) + "px",
        text: (kids.length - FEW) + " more from " + model.label + " · show", onclick: () => view.onExpand(model.id),
      })));
    };
    // Whether a run's own line is drawn under its model, so only one line is the selected one.
    const drawnUnder = (model, attempt) => {
      if (busy && model.id !== view.selected && !filtered) return false;
      const seen = new Set();
      for (let run = runOf(project, attempt); run && run.reads && !seen.has(run.attempt_id); run = runOf(project, run.reads.attempt)) {
        seen.add(run.attempt_id);
        const above = runOf(project, run.reads.attempt);
        if (above && (above.model !== model || !isOpen(above.attempt_id, 1))) return false;
      }
      return true;
    };
    const parts = [];
    const section = (roots, heading, label, quiet) => {
      rows = [];
      for (const root of roots) walk(root, 0);
      if (!rows.length) return;
      parts.push(el("div", parts.length ? { style: "border-top: 1px solid var(--border); padding-top: 8px" } : {},
        el("div", { class: "eyebrow" + (quiet ? " quiet" : ""), style: "padding: 4px 10px 6px", text: heading }),
        el("ul", { class: "tree", role: "tree", "aria-label": label }, rows)));
    };
    const some = shown.size < project.models.length ? shown.size + " of " + project.models.length : String(project.models.length);
    section(g.roots.filter((model) => !model.imported), "Models · " + some, "Models of " + project.name);
    section(g.roots.filter((model) => model.imported), "Imported, no recorded parent", "Imported models", true);
    if (!parts.length) parts.push(el("p", { class: "empty", text: "No model matches." }));
    m.set(container, ...parts);
    // Arrow keys move among the rows shown; right and left open and close a branch.
    container.onkeydown = (event) => {
      const items = [...container.querySelectorAll('[role="treeitem"]')];
      const at = items.indexOf(document.activeElement);
      if (at < 0) return;
      const move = (to) => { if (items[to]) { event.preventDefault(); items[to].focus(); } };
      if (event.key === "ArrowDown") move(at + 1);
      else if (event.key === "ArrowUp") move(at - 1);
      else if (event.key === "Home") move(0);
      else if (event.key === "End") move(items.length - 1);
      else if (event.key === "ArrowRight" && items[at].getAttribute("aria-expanded") === "false") view.onToggle(items[at].dataset.id);
      else if (event.key === "ArrowLeft" && items[at].getAttribute("aria-expanded") === "true") view.onToggle(items[at].dataset.id);
    };
    // With no row selected (its branch is closed) the first can still be reached by Tab.
    if (!container.querySelector('[role="treeitem"][tabindex="0"]')) { const first = container.querySelector('[role="treeitem"]'); if (first) first.tabIndex = 0; }
  }

  // The filter and the scopes above a tree or a list.
  function controls(view) {
    const scope = (id, label) => el("button", { type: "button", class: "btn small" + (view.scope === id ? "" : " quiet"),
      "aria-pressed": String(view.scope === id), text: label, onclick: () => view.onScope(id) });
    const input = el("input", { class: "filter", type: "search", id: "model-filter", placeholder: "name, ref, command, state",
      value: view.filter || "", "aria-label": "Filter models", oninput: (event) => view.onFilter(event.target.value) });
    return el("div", { style: "display: flex; flex-direction: column; gap: 8px; padding: 0 4px" },
      input, el("div", { class: "scopes", role: "group", "aria-label": "Which models" },
        scope("all", "Whole project"), scope("lineage", "Related to selected"), scope("named", "Named only")));
  }

  Object.assign(m, { graph, relate, runOf, modelOf, runName, runPhrase, difference, sentence });
  m.tree = { render, controls, visible };
})(window.mantra);
