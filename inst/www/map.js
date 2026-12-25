// The project's lineage as a map: every model a node, every link between two an edge, laid out
// in layers from the roots. A model that only keeps a fit's estimates is a small node on a
// dotted line. Models with no link to another stand in a band below.
"use strict";
(function (m) {
  const { el } = m;
  const W = 176, H = 74, GAP_X = 64, GAP_Y = 14, REM = 16;
  const NS = "http://www.w3.org/2000/svg";

  function layout(project, g, shown) {
    const linked = project.models.filter((model) => shown.has(model.id) && g.linked.has(model.id));
    const depth = new Map();
    const rank = (id, trail) => {
      if (depth.has(id)) return depth.get(id);
      if (trail.has(id)) return 0;
      trail.add(id);
      let best = 0;
      for (const parent of g.up.get(id) || []) if (shown.has(parent)) best = Math.max(best, rank(parent, trail) + 1);
      depth.set(id, best);
      return best;
    };
    for (const model of linked) rank(model.id, new Set());
    const layers = [];
    for (const model of linked) (layers[depth.get(model.id)] = layers[depth.get(model.id)] || []).push(model);
    const at = new Map();
    layers.forEach((layer, column) => {
      // A node sits near the mean row of its parents, so a branch reads across.
      const wish = (model) => {
        const rows = [...(g.up.get(model.id) || [])].filter((id) => at.has(id)).map((id) => at.get(id).row);
        return rows.length ? rows.reduce((a, b) => a + b, 0) / rows.length : Infinity;
      };
      if (column) layer.sort((a, b) => wish(a) - wish(b));
      layer.forEach((model, row) => at.set(model.id, { column, row, x: column * (W + GAP_X), y: row * (H + GAP_Y) }));
    });
    const tall = Math.max(1, ...layers.map((layer) => (layer || []).length));
    return { at, width: Math.max(1, layers.length) * (W + GAP_X) - GAP_X, height: tall * (H + GAP_Y) - GAP_Y, linked };
  }

  function node(project, model, view, style) {
    const estimates = model.link && model.link.kind === "estimates";
    return el("button", { type: "button", class: "node" + (model.selected ? " fit" : "") + (estimates ? " kept" : ""), style, title: m.difference(project, model),
      "aria-current": model.id === view.selected ? "true" : "false", onclick: () => view.onSelect(model) },
    el("span", { class: "name", text: model.label }),
    el("span", { class: "sub", text: m.difference(project, model) }),
    estimates ? null : el("span", { class: "sub", text: m.runsSaid(model).replace(/^ · /, "") || "no run yet" }),
    model.selected && el("span", { class: "light", "aria-hidden": "true" }));
  }

  // The water under the map, with the light and its glow as the trailer draws them.
  function sea() {
    const wave = (dy) => `M0 ${210 + dy} C 150 ${150 + dy}, 300 ${235 + dy}, 470 ${170 + dy} S 700 ${128 + dy}, 800 ${160 + dy}`;
    let lines = "", warm = "";
    for (let dy = -84; dy <= 84; dy += 12) if (dy) lines += `<path d="${wave(dy)}" fill="none" stroke="var(--wave)" stroke-width="1.1" opacity="${(0.55 - Math.abs(dy) * 0.004).toFixed(2)}"/>`;
    for (let dy = -48; dy <= 48; dy += 12) if (dy) warm += `<path d="${wave(dy)}" fill="none" stroke="url(#sea-reflection)" stroke-width="1.5" opacity="0.6"/>`;
    const box = el("div", { class: "water", "aria-hidden": "true" });
    box.innerHTML = `<svg viewBox="0 0 800 320" preserveAspectRatio="xMidYMid slice"><defs>
<radialGradient id="sea-spill"><stop stop-color="#fff3cd" stop-opacity=".52"/><stop offset=".17" stop-color="#ffc977" stop-opacity=".30"/><stop offset=".52" stop-color="#ffbb68" stop-opacity=".115"/><stop offset="1" stop-color="#ffa656" stop-opacity="0"/></radialGradient>
<radialGradient id="sea-pearl"><stop stop-color="#ffddaa" stop-opacity=".5"/><stop offset=".24" stop-color="#ffcf86" stop-opacity=".19"/><stop offset="1" stop-color="#f0d4a7" stop-opacity="0"/></radialGradient>
<radialGradient id="sea-reflection" gradientUnits="userSpaceOnUse" cx="470" cy="170" r="150"><stop stop-color="#fff3d9"/><stop offset=".45" stop-color="#ffcd81" stop-opacity=".48"/><stop offset="1" stop-color="#f9c181" stop-opacity="0"/></radialGradient></defs>
${lines}<g style="opacity: var(--glow)"><ellipse cx="470" cy="170" rx="188" ry="156" fill="url(#sea-spill)"/><ellipse cx="451" cy="188" rx="221" ry="79" fill="url(#sea-spill)" opacity=".36"/>${warm}<circle cx="470" cy="170" r="66" fill="url(#sea-pearl)"/></g>
<path d="${wave(0)}" fill="none" stroke="var(--accent)" stroke-width="1.4" opacity=".8"/><circle cx="470" cy="170" r="5.2" fill="#ffda97"/><circle cx="470" cy="170" r="3.8" fill="#fffbe8"/></svg>`;
    return box;
  }

  function render(container, project, view) {
    const g = m.graph(project);
    const { shown, keep } = m.tree.visible(project, g, view);
    const { at, width, height, linked } = layout(project, g, shown);
    const canvas = el("div", { class: "map-canvas", style: `width: ${width}px; height: ${height}px` });
    const svg = document.createElementNS(NS, "svg");
    svg.setAttribute("width", width); svg.setAttribute("height", height);
    for (const edge of project.edges) {
      const from = at.get(edge.from), to = at.get(edge.to);
      if (!from || !to) continue;
      const x1 = from.x + W, y1 = from.y + H / 2, x2 = to.x, y2 = to.y + H / 2, bend = (x2 - x1) / 2;
      const path = document.createElementNS(NS, "path");
      path.setAttribute("d", `M${x1} ${y1} C ${x1 + bend} ${y1}, ${x2 - bend} ${y2}, ${x2} ${y2}`);
      path.setAttribute("class", "edge" + (edge.kind === "estimates" ? " estimates" : edge.capture === "recorded" ? "" : " loose"));
      const title = document.createElementNS(NS, "title");
      title.textContent = edge.kind === "estimates" ? "estimates of " + m.runPhrase(project, edge.attempt)
        : ((edge.changes || []).join(", ") || (edge.relation || "").replace(/_/g, " ")) + " · " + (edge.capture || "unknown");
      path.append(title);
      svg.append(path);
    }
    canvas.append(svg);
    for (const model of linked) {
      const place = at.get(model.id);
      const button = node(project, model, view, `left: ${place.x}px; top: ${place.y}px; width: ${W}px`);
      if (!keep.has(model.id)) button.style.opacity = "0.6";
      canvas.append(button);
    }
    const lone = project.models.filter((model) => shown.has(model.id) && !g.linked.has(model.id));
    const counts = `${project.models.length} models · ${project.runs.length} runs · ${project.figures.length} figures`;
    m.set(container, 
      el("div", { class: "bar2" }, el("span", { class: "muted", text: project.name + " · " + counts }), el("span", { class: "spacer" })),
      m.tree.controls(view),
      linked.length ? el("div", {}, el("div", { class: "eyebrow", style: "margin-bottom: 10px", text: "Lineage" }),
        el("div", { class: "map-scroll", style: `max-height: ${Math.min(height + 24, 30 * REM)}px` }, canvas)) : null,
      lone.length ? el("div", {}, el("div", { class: "eyebrow quiet", style: "margin-bottom: 10px", text: lone.every((model) => model.imported) ? "Imported, no recorded parent" : "Not linked to another model" }),
        el("div", { class: "band" }, lone.map((model) => node(project, model, view)))) : null,
      !linked.length && !lone.length ? el("p", { class: "empty", text: "No model matches." }) : null,
      el("div", { class: "legend" },
        el("span", {}, el("i"), "change recorded by MANTRA"), el("span", {}, el("i", { class: "loose" }), "stated by a person, or unknown"),
        el("span", {}, el("i", { class: "estimates" }), "a fit's estimates"),
        el("span", {}, el("span", { class: "dot fit", "aria-hidden": "true", style: "display: inline-block; margin-right: 6px" }), "selected by a decision")),
      el("span", { class: "spacer" }), sea());
  }

  m.map = { render };
})(window.mantra);
