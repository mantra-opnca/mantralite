// The models of a project as a graph, and that graph projected as a tree. Lineage is a graph:
// a model can have several parents (composed, or initialized from a base and an attempt), so
// the tree lists a model under its first parent and the map draws every edge. For a large or
// highly branched project the tree narrows: to one model's ancestors and descendants, to the
// named models, or to a filter's matches with the path to each.
"use strict";
(function (m) {
  const { el } = m;
  const FEW = 12;

  function graph(project) {
    const byId = new Map(project.models.map((model) => [model.id, model]));
    const children = new Map(), linked = new Map();
    const link = (a, b) => { if (!linked.has(a)) linked.set(a, new Set()); linked.get(a).add(b); };
    for (const model of project.models) {
      const parent = model.parents.find((id) => byId.has(id));
      model.parent = parent || null;
      if (parent) { if (!children.has(parent)) children.set(parent, []); children.get(parent).push(model); }
    }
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
    return { byId, children, linked, up, down, lineage, roots };
  }

  function matches(model, words) {
    const text = [model.label, model.model_id, model.short_id, model.note, model.relation, ...model.names,
      ...model.runs.flatMap((run) => [run.command, run.execution_state, ...run.names])].join(" ").toLowerCase();
    return words.every((word) => text.includes(word));
  }

  // The models a scope and a filter leave, with the ancestors that lead to them.
  function visible(project, g, view) {
    let keep = new Set(project.models.map((model) => model.id));
    if (view.scope === "lineage" && view.selected && g.byId.has(view.selected)) keep = g.lineage(view.selected);
    if (view.scope === "named") keep = new Set(project.models.filter((model) => model.names.length || model.runs.some((run) => run.names.length) || model.selected).map((model) => model.id));
    const words = (view.filter || "").toLowerCase().split(/\s+/).filter(Boolean);
    if (words.length) keep = new Set([...keep].filter((id) => matches(g.byId.get(id), words)));
    const shown = new Set(keep);
    for (const id of keep) for (let at = g.byId.get(id).parent; at && !shown.has(at); at = g.byId.get(at).parent) shown.add(at);
    return { keep, shown, filtered: words.length > 0 };
  }

  function row(model, depth, view, options) {
    const kids = options.kids || 0;
    const open = options.open;
    const button = el("button", {
      type: "button", class: "row", role: "treeitem", "aria-level": depth + 1,
      "aria-selected": model.id === view.selected ? "true" : "false",
      "aria-expanded": kids ? String(open) : null, tabindex: model.id === view.selected ? "0" : "-1",
      "data-id": model.id, style: "padding-left: " + (10 + depth * 16) + "px",
      onclick: () => view.onSelect(model),
    },
    kids ? el("span", { class: "twist", "aria-hidden": "true", text: open ? "▾" : "▸", onclick: (event) => { event.stopPropagation(); view.onToggle(model.id); } })
      : el("span", { class: "twist", "aria-hidden": "true" }),
    el("span", { class: "dot " + m.modelDot(model), "aria-hidden": "true" }),
    el("span", { class: "text" },
      el("span", { class: "name", text: model.label }),
      el("span", { class: "sub", text: m.modelLine(model) + (model.parents.length > 1 ? " · " + model.parents.length + " parents" : "") })));
    if (options.dim) button.style.opacity = "0.6";
    return el("li", { role: "none" }, button);
  }

  function render(container, project, view) {
    const g = graph(project);
    const { keep, shown, filtered } = visible(project, g, view);
    const big = project.models.length > 80;
    const rows = [];
    const walk = (model, depth) => {
      if (!shown.has(model.id)) return;
      const kids = (g.children.get(model.id) || []).filter((child) => shown.has(child.id));
      const collapsed = view.collapsed.has(model.id) !== (big && depth >= 3 && !filtered);
      const open = kids.length > 0 && (filtered || !collapsed);
      rows.push(row(model, depth, view, { kids: kids.length, open, dim: !keep.has(model.id) }));
      if (!open) return;
      const all = view.expanded.has(model.id) || filtered || kids.length <= FEW;
      for (const child of all ? kids : kids.slice(0, FEW)) walk(child, depth + 1);
      if (!all) rows.push(el("li", { role: "none" }, el("button", {
        type: "button", class: "row more", style: "padding-left: " + (54 + depth * 16) + "px",
        text: (kids.length - FEW) + " more from " + model.label + " · show", onclick: () => view.onExpand(model.id),
      })));
    };
    // A root with descendants or a declared origin starts a lineage; a revision imported with
    // its run and never derived from stands apart.
    const lone = (model) => !g.children.has(model.id) && model.relation === "imported_from";
    const lineageRoots = g.roots.filter((model) => !lone(model));
    const loneRoots = g.roots.filter((model) => lone(model) && shown.has(model.id));
    for (const root of lineageRoots) walk(root, 0);
    const parts = [];
    if (rows.length) {
      parts.push(el("div", { class: "eyebrow", style: "padding: 4px 10px 6px", text: "Lineage · " + [...shown].filter((id) => !lone(g.byId.get(id)) || g.byId.get(id).parent).length + " of " + project.models.length }));
      parts.push(el("ul", { class: "tree", role: "tree", "aria-label": "Models of " + project.name }, rows));
    }
    if (loneRoots.length) {
      const open = filtered || (view.collapsed.has("lone") ? false : loneRoots.length <= FEW || view.expanded.has("lone"));
      parts.push(el("div", { style: rows.length ? "border-top: 1px solid var(--border); padding-top: 8px" : null },
        el("button", { type: "button", class: "group-head", "aria-expanded": String(open),
          onclick: () => (open ? view.onToggle("lone") : (view.collapsed.delete("lone"), view.onExpand("lone"))) },
        el("span", { class: "eyebrow quiet", text: "Imported · lineage not recorded" }), el("span", { class: "muted", text: String(loneRoots.length) })),
        open && el("ul", { class: "tree", role: "tree", "aria-label": "Imported models" }, loneRoots.map((model) => row(model, 0, view, { dim: !keep.has(model.id) })))));
    }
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
  }

  // The filter and the scopes above a tree or a list.
  function controls(view) {
    const scope = (id, label) => el("button", { type: "button", class: "btn small" + (view.scope === id ? "" : " quiet"),
      "aria-pressed": String(view.scope === id), text: label, onclick: () => view.onScope(id) });
    const input = el("input", { class: "filter", type: "search", id: "model-filter", placeholder: "name, ref, command, state",
      value: view.filter || "", "aria-label": "Filter models", oninput: (event) => view.onFilter(event.target.value) });
    return el("div", { style: "display: flex; flex-direction: column; gap: 8px; padding: 0 4px" },
      input, el("div", { class: "scopes", role: "group", "aria-label": "Which models" },
        scope("all", "Whole project"), scope("lineage", "Lineage of selected"), scope("named", "Named only")));
  }

  m.graph = graph;
  m.tree = { render, controls, visible };
})(window.mantra);
