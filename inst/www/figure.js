// The figure editor: a figure made from a table, or a copy of one that exists, changed layer by
// layer. What is held here is where the figure starts and the list of its edits. The server runs
// them with the package's own functions and answers with the layers, the tables and the R code; an
// edit it refuses is not kept. Nothing of a project changes: a figure is saved beside the projects.
"use strict";
(function (m) {
  const { el, api } = m;
  const REGIONS = ["ribbon", "area", "bar", "rect", "polygon", "field", "surface"];
  const LABELS = { xmin: "x from (xmin)", xmax: "x to (xmax)", ymin: "y from (ymin)", ymax: "y to (ymax)", xend: "x end (xend)", yend: "y end (yend)", x_offset: "x offset", y_offset: "y offset", group: "Group", label: "Text", fill: "Fill colour" };
  const QUALIFIED = [["not_stated", "not stated"], ["qualified", "qualified"], ["unqualified", "not qualified"]];
  const spoken = (word) => String(word).replace(/_/g, " ");

  const input = (value, attributes) => el("input", Object.assign({ type: "text", autocomplete: "off", spellcheck: "false", value: value === undefined || value === null ? "" : String(value) }, attributes));
  function choose(options, value, none) {
    const pairs = options.map((option) => (Array.isArray(option) ? option : [option, option]));
    const select = el("select", {}, none === undefined ? null : el("option", { value: "", text: none }), pairs.map(([id, text]) => el("option", { value: id, text })));
    if (value !== undefined && value !== null && !pairs.some(([id]) => id === value)) select.append(el("option", { value, text: value }));
    select.value = value === undefined || value === null ? (none === undefined && pairs.length ? pairs[0][0] : "") : value;
    return select;
  }
  const named = (control, name) => { control.dataset.field = name; return control; };
  const words = (text) => text.split(",").map((one) => one.trim()).filter(Boolean);
  // "n = 30, method = type 7" as names and values, a number as a number.
  function settings(text) {
    const out = {};
    for (const one of words(text)) {
      const at = one.indexOf("=");
      if (at < 1) throw new Error("Write each setting as name = value, separated by commas.");
      const value = one.slice(at + 1).trim();
      out[one.slice(0, at).trim()] = value !== "" && Number.isFinite(Number(value)) ? Number(value) : value;
    }
    return out;
  }
  const settingsSaid = (held) => Object.entries(held || {}).map(([name, value]) => `${name} = ${value}`).join(", ");

  // A refusal in the words of this page.
  const reason = (message) => message.replace(/\nNothing was changed\.$/, "").replace(/give `interval`, made by `fig_interval\(\)`/g, "fill in “What the interval is”");

  // MANTRA's SVG as nodes of this page, without anything that could run or load.
  function drawing(text) {
    const parsed = new DOMParser().parseFromString(text, "image/svg+xml");
    const svg = parsed.documentElement;
    if (svg.nodeName !== "svg") throw new Error("MANTRA's drawing could not be read.");
    for (const node of [...svg.querySelectorAll("script, foreignObject, iframe, image, animate, set")]) node.remove();
    for (const node of [svg, ...svg.querySelectorAll("*")]) {
      for (const attribute of [...node.attributes]) {
        if (/^on/i.test(attribute.name) || (/href$/i.test(attribute.name) && !attribute.value.startsWith("#"))) node.removeAttribute(attribute.name);
      }
    }
    return document.importNode(svg, true);
  }

  // ---- where a figure starts ----

  function begin(options) {
    const dialog = document.getElementById("lightbox");
    dialog.classList.remove("figure-editor");
    const source = choose([], null, "Choose a file");
    const file = el("input", { type: "file", accept: ".csv,.json,text/csv,application/json" });
    const title = input("", { placeholder: "the table's name" }), table = input("data");
    const subject = choose([], null, "none"), endpoint = choose([], null, "none");
    const rows = el("div", { class: "df-preview" });
    const status = el("div", { class: "muted", role: "status" });
    const start = el("button", { type: "submit", class: "btn primary", text: "Start the figure", disabled: true });
    const mapped = el("div", { class: "df-grid" }, m.field("Title", title), m.field("Name of the table", table, "Layers name the table they draw."),
      m.field("Participant column", subject, "With it, a line that joins several participants gives a warning."), m.field("Endpoint column", endpoint));
    let spec = null;
    const say = (error) => { status.className = error ? "bad-text" : "muted"; status.textContent = error ? error.message : ""; };
    async function show() {
      spec = null; say(); start.disabled = true; m.set(rows); mapped.hidden = false;
      if (!source.value) return;
      try {
        const head = await api("data/start", { source: source.value });
        const columns = head.preview.columns;
        for (const select of [subject, endpoint]) m.set(select, el("option", { value: "", text: "none" }), columns.map((name) => el("option", { value: name, text: name })));
        m.set(rows, el("table", {}, el("thead", {}, el("tr", {}, columns.map((name) => el("th", { text: name })))), el("tbody", {}, head.preview.rows.map((row) => el("tr", {}, row.map((cell) => el("td", { text: cell })))))));
        table.value = (head.name || "data").replace(/[^A-Za-z0-9._-]+/g, "-");
        start.disabled = false;
      } catch (error) { say(error); }
    }
    source.onchange = () => { file.value = ""; show(); };
    file.onchange = async () => {
      if (!file.files.length) return;
      const chosen = file.files[0];
      try {
        const text = await chosen.text();
        if (/\.json$/i.test(chosen.name)) {
          spec = await api("figures/send", { name: chosen.name, text });
          source.value = ""; mapped.hidden = true; say(); m.set(rows, el("p", { class: "muted", text: `A figure specification: ${spec.title}` })); start.disabled = false;
          return;
        }
        const sent = await api("data", { name: chosen.name, text });
        source.append(el("option", { value: sent.id, text: sent.name + " (sent)" })); source.value = sent.id; show();
      } catch (error) { start.disabled = true; say(error); }
    };
    const form = el("form", { class: "form", method: "dialog" },
      el("div", { class: "bar2" }, el("h2", { class: "serif", style: "font-size: var(--text-xl)", text: "New figure" }), el("span", { class: "spacer" }), el("button", { type: "button", class: "btn small quiet", text: "Close", onclick: () => dialog.close() })),
      el("p", { class: "muted", text: "Draw your own table, or open a figure specification to change a copy of it. No model and no run is needed." }),
      el("div", { class: "df-grid" }, m.field("CSV file", source, "The CSV files under the workspace."), m.field("Or from this computer", file, "A CSV file, or a figure's .json specification.")),
      rows, mapped, el("div", { class: "actions" }, start), status);
    form.onsubmit = async (event) => {
      event.preventDefault(); start.disabled = true;
      const roles = {};
      if (subject.value) roles.subject = subject.value;
      if (endpoint.value) roles.endpoint = endpoint.value;
      const chosen = spec ? { kind: "spec", id: spec.id } : { kind: "data", id: source.value, table: table.value.trim() || "data" };
      if (!spec) { if (title.value.trim()) chosen.title = title.value.trim(); if (Object.keys(roles).length) chosen.roles = roles; }
      try { await open(chosen, options); } catch (error) { say(error); start.disabled = false; }
    };
    m.set(dialog, form);
    dialog.setAttribute("aria-label", "New figure");
    if (!dialog.open) dialog.showModal();
    api("data").then((found) => source.append(...found.sources.map((one) => el("option", { value: one.id, text: one.name })))).catch(say);
  }

  // ---- the editor ----

  async function open(source, options) {
    options = options || {};
    const dialog = document.getElementById("lightbox");
    const opened = await api("figures/open", { source: JSON.stringify(source) });
    // `past` and `future` are earlier and later lists of edits; `draft` is a change to a layer that
    // cannot be made yet, such as a geometry whose columns are still to be chosen.
    const S = { source, edits: opened.edits, past: [], future: [], state: opened, origin: opened.origin, forms: opened.forms, layer: null, draft: null, kept: JSON.stringify(opened.edits),
      saved: source.kind === "saved" ? source.id : null, turn: 0, open: new Set(["layers"]), lit: null, drawn: false };
    if (opened.layers.length) S.layer = opened.layers[opened.layers.length - 1].id;

    const name = named(input(opened.name), "save-name");
    const width = named(input(opened.page.width || 720, { inputmode: "numeric" }), "width"), height = named(input(opened.page.height || 480, { inputmode: "numeric" }), "height");
    const dpi = named(input(192, { inputmode: "numeric" }), "dpi");
    const theme = named(choose(opened.themes.map((one) => [one.id, one.name]), opened.theme || opened.themes[0].id), "theme");
    const sheet = el("div", { class: "fe-sheet" }), tag = el("span", { class: "chip", hidden: true });
    const status = el("div", { class: "muted fe-status", role: "status" }), found = el("div", { class: "fe-found" }), mark = el("div", { class: "fe-mark", "aria-live": "polite" });
    const panels = el("div", { class: "guide fe-panels" });
    const code = el("pre", { class: "code", text: "" });
    const undo = el("button", { type: "button", class: "btn small", text: "Undo", onclick: () => back(S.past, S.future) });
    const redo = el("button", { type: "button", class: "btn small", text: "Redo", onclick: () => back(S.future, S.past) });
    const reset = el("button", { type: "button", class: "btn small quiet", text: "Reset", title: "Take every edit back. Undo brings them again.", onclick: () => adopt([]) });

    const page = () => ({ width: width.value, height: height.value, dpi: dpi.value });
    const request = (extra) => JSON.stringify(Object.assign({ source: S.source, edits: S.edits, page: page(), theme: theme.value }, extra));
    const layerOf = (id) => S.state.layers.find((layer) => layer.id === id);
    const tableOf = (id) => S.state.tables.find((table) => table.id === id);
    const columnsOf = (id) => (tableOf(id) ? tableOf(id).columns : []);
    const unsaved = () => JSON.stringify(S.edits) !== S.kept || Boolean(S.draft);
    function say(text, bad) { status.className = "fe-status " + (bad ? "bad-text" : "muted"); status.textContent = text || ""; }

    // ---- edits ----

    // A change that follows one of the same kind joins it, so that the R stays as short as the
    // change; Undo still goes one step at a time.
    function joined(edit) {
      const last = S.edits[S.edits.length - 1];
      const joins = last && last.do === edit.do && ["x", "y", "fill", "labels", "update"].includes(edit.do) && last.values.layer === edit.values.layer && !("id" in last.values) && !("id" in edit.values);
      if (!joins) return [...S.edits, edit];
      const values = Object.assign({}, last.values, edit.values);
      if (last.values.mapping && edit.values.mapping) values.mapping = Object.assign({}, last.values.mapping, edit.values.mapping);
      return [...S.edits.slice(0, -1), { do: edit.do, values }];
    }
    async function ask(edits) {
      const turn = ++S.turn;
      busy(1);
      try {
        const state = await api("figures/edit", { figure: JSON.stringify({ source: S.source, edits }) });
        return turn === S.turn ? state : { late: true };
      } finally { busy(-1); }
    }
    function take(edits, state) {
      S.past.push(S.edits); S.future = []; S.edits = edits; S.state = state; S.draft = null;
      after();
    }
    function after() {
      S.refused = false;
      if (!layerOf(S.layer)) S.layer = S.state.layers.length ? S.state.layers[S.state.layers.length - 1].id : null;
      say((S.state.said || []).join(" "));
      draw(); schedule();
    }
    // Makes an edit. What refuses it is returned, and nothing is changed.
    async function make(edit, select) {
      let state;
      const edits = joined(edit);
      try { state = await ask(edits); } catch (error) { say(error.message, true); return { message: error.message }; }
      if (state.late) return { late: true };
      if (state.refused) { S.refused = true; stale(NOT_MADE); return state.refused; }
      if (select) S.layer = select;
      take(edits, state);
      return null;
    }
    async function adopt(edits) {
      if (!edits.length && !S.edits.length) return;
      try { const state = await ask(edits); if (state.late) return; if (state.refused) { say(state.refused.message, true); return; } take(edits, state); } catch (error) { say(error.message, true); }
    }
    async function back(from, to) {
      if (S.draft) { S.draft = null; S.refused = false; say(""); draw(); schedule(); return; }
      if (!from.length) return;
      const edits = from[from.length - 1];
      try {
        const state = await ask(edits);
        if (state.late) return;
        if (state.refused) { say(state.refused.message, true); return; }
        from.pop(); to.push(S.edits); S.edits = edits; S.state = state; after();
      } catch (error) { say(error.message, true); }
    }
    // A change to a layer. One that is refused waits as a draft, and the next change is tried with it.
    async function update(values, control) {
      const layer = S.layer;
      const held = S.draft && S.draft.layer === layer ? S.draft.values : {};
      const all = Object.assign({}, held, values);
      if (held.mapping && values.mapping) all.mapping = Object.assign({}, held.mapping, values.mapping);
      const refused = await make({ do: "update", values: Object.assign({ layer }, all) }, values.id);
      if (!refused || refused.late) return;
      S.draft = { layer, values: all, message: refused.message, field: refused.field };
      draw();
      focus(refused.field || (control && control.dataset.field));
    }
    function focus(field) {
      const control = field && panels.querySelector(`[data-panel="layer"] [data-field="${CSS.escape(field)}"]`);
      if (control) flag(control);
    }
    // The field that a refusal is about: marked, with the reason beneath it, and ready to be changed.
    function flag(control, message) {
      control.setAttribute("aria-invalid", "true");
      if (message) control.after(el("span", { class: "df-finding", role: "alert", text: message }));
      control.focus();
    }

    // ---- the drawing ----

    const NOT_MADE = "Out of date: the last change is not made";
    let timer = null, drawn = 0, working = 0;
    // Whether an answer or a drawing is on its way.
    function busy(step) { working += step; sheet.setAttribute("aria-busy", String(working > 0 || timer !== null)); }
    function stale(text) { if (S.drawn) { tag.hidden = false; tag.textContent = text; tag.className = "chip bad"; sheet.classList.add("stale"); } }
    function schedule() {
      clearTimeout(timer);
      stale("Drawing again");
      tag.className = "chip";
      timer = setTimeout(() => { timer = null; render(); }, 350);
      busy(0);
    }
    async function render() { busy(1); try { await redraw(); } finally { busy(-1); } }
    async function redraw() {
      const turn = ++drawn;
      m.set(mark);
      if (!S.state.layers.length) { S.drawn = false; tag.hidden = true; sheet.classList.remove("stale"); m.set(sheet, el("p", { class: "empty", text: "Add a layer to see the figure." })); problems([]); return; }
      if (!opened.cli) { m.set(sheet, el("p", { class: "empty", text: "MANTRA is not installed, so nothing is drawn. The layers are checked here, and the R code and the specification can be copied." })); problems([]); return; }
      let answer;
      try { answer = await api("figures/draw", { figure: request() }); } catch (error) { answer = { problems: [{ message: error.message }] }; }
      if (turn !== drawn || !dialog.open) return;
      problems(answer.problems || []);
      if (!answer.svg) { stale("Out of date: the figure cannot be drawn as it is"); return; }
      const picture = drawing(answer.svg);
      picture.removeAttribute("width"); picture.removeAttribute("height");
      m.set(sheet, picture);
      S.drawn = true; tag.hidden = true; sheet.classList.remove("stale");
      if (S.refused) stale(NOT_MADE);
      sheet.dataset.digest = answer.digest || "";
    }
    function problems(theirs) {
      const all = (theirs.length ? theirs : S.state.problems).map((one) => [one, true]).concat(S.state.warnings.map((one) => [one, false]));
      m.set(found, all.map(([one, bad]) => el("p", { class: bad ? "bad-text" : "fe-warning" }, one.layer ? [el("button", { type: "button", class: "btn small quiet", text: one.layer, onclick: () => pick(one.layer) }), " "] : null, one.message)));
    }
    // A mark of the drawing: its layer is chosen and the row it stands for is shown.
    sheet.onclick = async (event) => {
      const row = event.target.closest("[data-row]"), group = event.target.closest("[data-layer]");
      if (group && layerOf(group.dataset.layer)) pick(group.dataset.layer);
      if (!row || !group) return;
      try {
        const one = await api("figures/row", { figure: request({ table: group.dataset.table, row: Number(row.dataset.row) }) });
        m.set(mark, el("b", { text: `Row ${one.row} of ${one.table}` }), el("dl", {}, one.columns.map((column, at) => [el("dt", { text: column }), el("dd", { text: one.values[at] === null ? "missing" : one.values[at] })])));
      } catch (error) { m.set(mark, el("span", { class: "bad-text", text: error.message })); }
    };
    function pick(id) { if (S.draft && S.draft.layer !== id) { S.draft = null; S.refused = false; schedule(); } S.layer = id; S.open.add("layers"); draw(); }

    // ---- the panels ----

    function panel(key, title, said, body, isOpen) {
      const node = el("details", { class: "part", "data-panel": key, open: isOpen === undefined ? S.open.has(key) : isOpen },
        el("summary", {}, el("b", { text: title }), el("span", { class: "said", text: said || "" })), el("div", { class: "part-body" }, body));
      node.addEventListener("toggle", () => { if (node.open) S.open.add(key); else S.open.delete(key); });
      return node;
    }
    const onchange = (control, run) => { control.addEventListener("change", run); return control; };

    function layerList() {
      const moveTo = async (id, step) => {
        const at = S.state.layers.findIndex((layer) => layer.id === id), other = S.state.layers[at + step];
        if (!other) return;
        const refused = await make({ do: "move", values: { layer: id, [step < 0 ? "before" : "after"]: other.id } }, id);
        if (refused && refused.message) say(reason(refused.message), true);
        const row = panels.querySelector(`[data-layer-row="${CSS.escape(id)}"] .fe-name`);
        if (row) row.focus();
      };
      const act = (label, text, run, disabled) => el("button", { type: "button", class: "btn small quiet", "aria-label": label, title: label, text, disabled, onclick: run });
      return el("ol", { class: "fe-layers", "aria-label": "Layers, from the first drawn to the last" }, S.state.layers.map((layer, at) => el("li", {
        "data-layer-row": layer.id, class: [layer.id === S.layer ? "on" : "", S.lit && layer.table === S.lit ? "lit" : ""].join(" ").trim() || null },
        el("button", { type: "button", class: "fe-name", "aria-pressed": String(layer.id === S.layer), "aria-keyshortcuts": "Alt+ArrowUp Alt+ArrowDown", onclick: () => { if (S.draft && S.layer !== layer.id) { S.draft = null; S.refused = false; schedule(); } S.layer = layer.id; draw(); },
          onkeydown: (event) => {
            if (!event.altKey || !["ArrowUp", "ArrowDown"].includes(event.key)) return;
            event.preventDefault(); moveTo(layer.id, event.key === "ArrowUp" ? -1 : 1);
          } }, el("b", { text: layer.name }), el("span", { class: "muted", text: [spoken(layer.geom), spoken(layer.role), layer.table && `${layer.rows} ${layer.rows === 1 ? "row" : "rows"} of ${layer.table}`].filter(Boolean).join(" · ") })),
        act("Draw " + layer.id + " earlier", "↑", () => moveTo(layer.id, -1), at === 0), act("Draw " + layer.id + " later", "↓", () => moveTo(layer.id, 1), at === S.state.layers.length - 1),
        act("Copy " + layer.id, "Copy", async () => {
          let id = layer.id + "-copy"; for (let n = 2; layerOf(id); n++) id = `${layer.id}-copy-${n}`;
          const refused = await make({ do: "duplicate", values: { layer: layer.id, id } }, id);
          if (refused && refused.message) say(reason(refused.message), true);
        }),
        act("Remove " + layer.id, "Remove", async () => { const refused = await make({ do: "remove", values: { layer: layer.id } }); if (refused && refused.message) say(reason(refused.message), true); }))));
    }

    const geometry = (name) => S.forms.geoms.find((one) => one.name === name) || { needs: [], settings: [] };
    // The columns a geometry needs, then those it can take.
    function aesthetics(geom, mapping) {
      const needs = geometry(geom).needs;
      const extra = ["group", "fill", ...(geom === "text" ? [] : ["label"]), "x_offset", "y_offset", ...Object.keys(mapping || {})];
      return { needs, extra: [...new Set(extra)].filter((one) => !needs.includes(one)) };
    }
    const columnChoice = (table, value, none) => choose(columnsOf(table).map((column) => [column.name, `${column.name} (${column.type})`]), value, none);
    function intervalFields(value) {
      value = value || {};
      const one = { description: named(input(value.description, { placeholder: "Central 80% of the measured values" }), "interval"), level: input(value.level, { inputmode: "decimal", placeholder: "0.8" }), source: input(value.source), scale: input(value.scale, { placeholder: "natural" }),
        qualification: choose(QUALIFIED, value.qualification || "not_stated"), reason: input(value.reason) };
      const node = el("fieldset", { "data-part": "interval" }, el("legend", { text: "What the interval is" }), el("div", { class: "df-grid" },
        m.field("In words", one.description, "Describes bounds you have calculated. It changes none of them."), m.field("Level", one.level), m.field("Source", one.source), m.field("Scale", one.scale), m.field("Qualification", one.qualification), m.field("Reason, if not qualified", one.reason)));
      return { node, read: () => { const out = {}; for (const [key, control] of Object.entries(one)) if (control.value.trim()) out[key] = control.value.trim(); return out; } };
    }

    function layerForm() {
      const layer = layerOf(S.layer);
      if (!layer) return null;
      const draft = (S.draft && S.draft.layer === layer.id && S.draft.values) || {};
      const now = Object.assign({}, layer, draft, { mapping: Object.assign({}, layer.mapping, draft.mapping) });
      const send = (key, control, read) => onchange(named(control, key), () => { let value; try { value = read ? read() : control.value.trim() || null; } catch (error) { say(error.message, true); return; } update({ [key]: value }, control); });
      const shown = [m.field("Name in the legend", send("name", input(now.name))), m.field("Role", send("role", choose(S.forms.roles.map((role) => [role, spoken(role)]), now.role)), "The theme gives a role its style, in every layer that has it."), m.field("Id", send("id", input(now.id)))];
      const more = [m.field("Opacity", send("opacity", input(now.opacity, { inputmode: "decimal", placeholder: "the theme's" })))];
      if (REGIONS.includes(now.geom)) more.push(m.field("Outline opacity", send("outline_opacity", input(now.outline_opacity, { inputmode: "decimal", placeholder: "the theme's" }))));
      const legend = named(el("input", { type: "checkbox", checked: now.in_legend }), "in_legend");
      onchange(legend, () => update({ in_legend: legend.checked }, legend));
      const body = [el("div", { class: "df-grid" }, shown)];
      if (layer.fixed) {
        body.push(el("p", { class: "hint", text: layer.geom === "reference" ? "A reference is changed by removing it and adding another." : "A builder states what this layer means, so its columns and geometry are not changed here." }));
      } else {
        const { needs, extra } = aesthetics(now.geom, now.mapping);
        const column = (aesthetic, needed) => m.field((LABELS[aesthetic] || aesthetic) + (needed ? "" : " (optional)"), onchange(named(columnChoice(now.table, now.mapping[aesthetic], needed ? "choose" : "none"), aesthetic), (event) => update({ mapping: { [aesthetic]: event.target.value || null } }, event.target)));
        body.push(el("div", { class: "df-grid" }, m.field("Geometry", send("geom", choose(S.forms.geoms.map((one) => [one.name, spoken(one.name)]), now.geom))), m.field("Table", send("table", choose(S.state.tables.map((table) => table.id), now.table)))),
          el("fieldset", {}, el("legend", { text: "Columns" }), el("div", { class: "df-grid" }, needs.map((one) => column(one, true)), extra.map((one) => column(one, false)))));
        for (const setting of geometry(now.geom).settings) more.push(m.field(spoken(setting), send(setting, setting === "direction" ? choose([["hv", "across, then up"], ["vh", "up, then across"]], now.direction || layer.settings.direction) : input(now[setting] ?? layer.settings[setting], { inputmode: "decimal" }))));
        more.push(m.field("Belongs to", send("attached_to", choose(S.state.layers.filter((one) => one.id !== layer.id).map((one) => one.id), now.attached_to, "no other layer"))));
      }
      body.push(el("fieldset", {}, el("legend", { text: "Constants" }), el("div", { class: "df-grid" }, more), el("label", { class: "keep" }, legend, "Show in the legend")));
      if (!layer.fixed && (layer.interval || ["ribbon", "error_bar"].includes(now.geom) || Object.keys(now.mapping).some((one) => /^[xy](min|max)$/.test(one)))) {
        const interval = intervalFields(now.interval);
        interval.node.append(el("div", { class: "actions" }, el("button", { type: "button", class: "btn small", text: "Set the interval", onclick: () => update({ interval: interval.read() }) })));
        body.push(interval.node);
      }
      if (!layer.fixed) {
        const stat = now.stat || {};
        const transform = input(stat.transform, { placeholder: "median" }), algorithm = input(stat.algorithm), parameters = input(settingsSaid(stat.parameters), { placeholder: "n = 30" });
        body.push(el("details", { open: Boolean(layer.stat) }, el("summary", { text: "How a summary was calculated" }), el("div", { class: "df-grid" }, m.field("Statistic", transform), m.field("How", algorithm), m.field("Settings", parameters, "As name = value, separated by commas.")),
          el("div", { class: "actions" }, el("button", { type: "button", class: "btn small", text: "Set the statistic", onclick: () => {
            try { const held = { transform: transform.value.trim() }; if (algorithm.value.trim()) held.algorithm = algorithm.value.trim(); if (parameters.value.trim()) held.parameters = settings(parameters.value); update({ stat: held.transform ? held : null }); } catch (error) { say(error.message, true); }
          } }))));
      }
      if (S.draft && S.draft.layer === layer.id) body.unshift(el("div", { class: "notice bad", role: "alert" }, reason(S.draft.message), "\nThe figure is as it was. Choose what is missing, or ", el("button", { type: "button", class: "btn small", text: "undo this change", onclick: () => back(S.past, S.future) })));
      const node = el("div", { class: "fe-layer", "data-panel": "layer" }, el("h3", { class: "eyebrow", text: "Layer " + layer.id }), body);
      for (const one of S.state.problems.filter((one) => one.layer === layer.id && one.field)) { const control = node.querySelector(`[data-field="${CSS.escape(one.field)}"]`); if (control) control.setAttribute("aria-invalid", "true"); }
      return node;
    }

    function addForm() {
      if (S.state.scene) return el("p", { class: "hint", text: "This figure is a 3-D scene, whose layers are tied to its surface. Names, opacity and order can be changed, and no layer added." });
      const geom = choose(S.forms.geoms.map((one) => [one.name, spoken(one.name)]), S.adding || "point");
      const table = choose(S.state.tables.map((one) => one.id), S.addingTable && tableOf(S.addingTable) ? S.addingTable : undefined);
      const holder = el("div", { class: "part-body", style: "padding: 0" }), bad = el("div", { class: "bad-text", role: "alert" });
      let read;
      function fields() {
        S.adding = geom.value; S.addingTable = table.value;
        const { needs } = aesthetics(geom.value);
        const columns = {};
        for (const aesthetic of [...needs, "group", "fill"]) columns[aesthetic] = named(columnChoice(table.value, null, needs.includes(aesthetic) ? "choose" : "none"), aesthetic);
        const title = named(input("", { placeholder: "the column of y" }), "name"), id = named(input("", { placeholder: geom.value }), "id"), role = named(choose(S.forms.roles.map((one) => [one, spoken(one)]), "other"), "role");
        const before = named(choose(S.state.layers.map((layer) => [layer.id, "behind " + layer.id]), null, "over the others"), "before");
        const interval = ["ribbon", "error_bar"].includes(geom.value) ? intervalFields() : null;
        m.set(holder, el("fieldset", {}, el("legend", { text: "Columns" }), el("div", { class: "df-grid" }, Object.entries(columns).map(([aesthetic, control]) => m.field((LABELS[aesthetic] || aesthetic) + (needs.includes(aesthetic) ? "" : " (optional)"), control, aesthetic === "group" ? "A line joins the rows of one group." : null)))),
          el("div", { class: "df-grid" }, m.field("Name in the legend", title), m.field("Role", role), m.field("Id", id), m.field("Drawn", before)), interval && interval.node);
        read = () => {
          const mapping = {};
          for (const [aesthetic, control] of Object.entries(columns)) if (control.value) mapping[aesthetic] = control.value;
          const values = { geom: geom.value, mapping };
          if (S.state.tables.length > 1) values.table = table.value;
          for (const [key, control] of Object.entries({ id, name: title, before })) if (control.value.trim()) values[key] = control.value.trim();
          if (role.value !== "other") values.role = role.value;
          if (interval && Object.keys(interval.read()).some((key) => key !== "qualification")) values.interval = interval.read();
          return values;
        };
      }
      geom.onchange = table.onchange = fields;
      fields();
      const node = el("div", { class: "part-body", style: "padding: 0" }, el("div", { class: "df-grid" }, m.field("Geometry", named(geom, "geom")), m.field("Table", named(table, "table"))), holder, bad,
        el("div", { class: "actions" }, el("button", { type: "button", class: "btn small primary", text: "Add the layer", disabled: !S.state.tables.length, onclick: async () => {
          const ids = new Set(S.state.layers.map((layer) => layer.id));
          for (const control of node.querySelectorAll("[aria-invalid]")) control.removeAttribute("aria-invalid");
          for (const finding of node.querySelectorAll(".df-finding")) finding.remove();
          const refused = await make({ do: "add", values: read() });
          if (refused && refused.message) {
            const message = reason(refused.message);
            const control = refused.field && node.querySelector(`[data-field="${CSS.escape(refused.field)}"]`);
            bad.textContent = control ? "" : message;
            if (control) flag(control, message);
          } else if (!refused) {
            const added = S.state.layers.find((layer) => !ids.has(layer.id));
            S.open.delete("add"); if (added) pick(added.id); panels.scrollTop = 0;
          }
        } })));
      return node;
    }
    function referenceForm() {
      const kind = named(choose([["x", "vertical line at x"], ["y", "horizontal line at y"], ["band", "band along x"], ["identity", "line of equality"], ["slope", "sloping line"]], "x"), "kind");
      const at = named(input("", { inputmode: "decimal" }), "at"), to = named(input("", { inputmode: "decimal" }), "to"), title = input("");
      const before = choose(S.state.layers.map((layer) => [layer.id, "behind " + layer.id]), null, "over the others");
      const first = m.field("At", at), second = m.field("To", to), bad = el("div", { class: "bad-text", role: "alert" });
      const show = () => { first.hidden = kind.value === "identity"; second.hidden = !["band", "slope"].includes(kind.value); first.firstChild.textContent = { band: "From", slope: "Intercept" }[kind.value] || "At"; second.firstChild.textContent = kind.value === "slope" ? "Slope" : "To"; };
      kind.onchange = show; show();
      return el("div", { class: "part-body", style: "padding: 0" }, el("div", { class: "df-grid" }, m.field("Reference", kind), first, second, m.field("Name in the legend", title), m.field("Drawn", before)), bad,
        el("div", { class: "actions" }, el("button", { type: "button", class: "btn small primary", text: "Add the reference", onclick: async () => {
          const values = { x: { x: at.value }, y: { y: at.value }, band: { band: [at.value, to.value] }, identity: { identity: true }, slope: { intercept: at.value, slope: to.value } }[kind.value];
          if (title.value.trim()) values.name = title.value.trim();
          if (before.value) values.before = before.value;
          const refused = await make({ do: "reference", values });
          bad.textContent = refused && refused.message ? reason(refused.message) : "";
        } })));
    }

    function axis(key, label) {
      const shown = S.state.axes[key].shown;
      if (!shown) return null;
      const discrete = shown.kind === "discrete", list = (value) => (Array.isArray(value) ? value.join(", ") : "");
      const bad = el("div", { class: "bad-text", role: "alert" });
      const put = (field, control, read) => onchange(named(control, key + "-" + field), async () => { const refused = await make({ do: key, values: { [field]: read ? read(control.value) : control.value.trim() || null } }); bad.textContent = refused && refused.message ? reason(refused.message) : ""; });
      const many = (text) => { const values = words(text); return values.length ? values : null; };
      const limits = Array.isArray(shown.limits) ? shown.limits : ["", ""];
      const low = input(limits[0], { inputmode: "decimal", "aria-label": label + ": lower limit" }), high = input(limits[1], { inputmode: "decimal", "aria-label": label + ": upper limit" });
      for (const control of [low, high]) onchange(control, async () => {
        if (Boolean(low.value.trim()) !== Boolean(high.value.trim())) return;
        const refused = await make({ do: key, values: { limits: low.value.trim() ? [low.value, high.value] : null } }); bad.textContent = refused && refused.message ? reason(refused.message) : "";
      });
      const turned = el("input", { type: "checkbox", checked: shown.reverse === true });
      const fields = [m.field("Title", put("label", input(shown.label)))];
      if (discrete) fields.push(m.field("Order", put("levels", input(list(shown.levels)), many), "The values in order, separated by commas."));
      else fields.push(m.field("Unit", put("unit", input(shown.unit)), "A label. It converts nothing."), m.field("Scale", put("transform", choose(["linear", "log10", "sqrt"], shown.transform || "linear"))), el("div", { class: "field" }, el("span", { text: "Limits" }), el("div", { class: "unit-pair" }, low, "to", high)), m.field("Ticks at", put("breaks", input(list(shown.breaks), { placeholder: "chosen by MANTRA" }), many)));
      if (key === "fill" && !discrete) fields.push(m.field("Palette", put("palette", choose(["sequential", "diverging"], shown.palette))));
      const node = el("fieldset", {}, el("legend", { text: label }), el("div", { class: "df-grid" }, fields), !discrete && key !== "fill" ? el("label", { class: "keep" }, onchange(turned, () => make({ do: key, values: { reverse: turned.checked } })), "Draw from high to low") : null, bad);
      return node;
    }

    function panelsForm() {
      const columns = [...new Set(S.state.tables.flatMap((table) => table.columns.filter((column) => column.type !== "number").map((column) => column.name)))];
      if (S.state.scene) return el("p", { class: "hint", text: "A 3-D scene is one panel." });
      if (!columns.length) return el("p", { class: "hint", text: "Panels are made from a column of text or categories, and no table has one." });
      const held = S.state.facet || {}, variable = (one) => (one ? one.column : null);
      const wrapped = held.kind === "wrap" ? held.variables.map(variable) : [];
      const cols = named(choose(columns, variable(held.cols), "none"), "cols"), rows = named(choose(columns, variable(held.rows), "none"), "rows"), wrap = named(choose(columns, wrapped[0], "none"), "wrap");
      const count = input(held.columns || 2, { inputmode: "numeric" }), scales = choose([["fixed", "the same in every panel"], ["free_x", "x of its own"], ["free_y", "y of its own"], ["free", "both of its own"]], held.scales || "fixed"), bad = el("div", { class: "bad-text", role: "alert" });
      return el("div", { class: "part-body", style: "padding: 0" }, el("div", { class: "df-grid" }, m.field("A column of panels for each", cols), m.field("A row of panels for each", rows), m.field("Or wrapped by", wrap), m.field("Panels across, if wrapped", count), m.field("Axes", scales)), bad,
        el("div", { class: "actions" }, el("button", { type: "button", class: "btn small", text: "Set the panels", onclick: async () => {
          const values = {};
          if (cols.value) values.cols = cols.value;
          if (rows.value) values.rows = rows.value;
          if (wrap.value) { values.wrap = [wrap.value]; values.columns = count.value; }
          if (Object.keys(values).length && scales.value !== "fixed") values.scales = scales.value;
          const refused = await make({ do: "facet", values }); bad.textContent = refused && refused.message ? reason(refused.message) : "";
        } })));
    }

    function wordsForm() {
      const title = named(input(S.state.title), "title"), notes = named(el("textarea", { rows: 3, style: "min-height: 4rem" }), "notes");
      notes.value = S.state.notes.join("\n");
      const text = input(""), x = input("", { inputmode: "decimal" }), y = input("", { inputmode: "decimal" }), bad = el("div", { class: "bad-text", role: "alert" });
      const tell = (refused) => { bad.textContent = refused && refused.message ? reason(refused.message) : ""; };
      onchange(title, async () => tell(await make({ do: "labels", values: { title: title.value.trim() || "Figure" } })));
      onchange(notes, async () => { const lines = notes.value.split("\n").map((line) => line.trim()).filter(Boolean); tell(await make({ do: "labels", values: { notes: lines.length ? lines : null } })); });
      return [m.field("Title", title), m.field("Notes, one on each line", notes, S.source.kind === "data" ? null : "A note of the original can say what was left out of it, such as excluded records."),
        el("fieldset", {}, el("legend", { text: "A text inside the figure" }), el("div", { class: "df-grid" }, m.field("Text", text), m.field("At x", x), m.field("At y", y)),
          el("div", { class: "actions" }, el("button", { type: "button", class: "btn small", text: "Add the text", onclick: async () => tell(await make({ do: "annotate", values: { text: text.value, x: x.value, y: y.value } })) }),
            S.state.annotations ? el("button", { type: "button", class: "btn small quiet", text: `Remove ${S.state.annotations}`, onclick: () => make({ do: "labels", values: { annotations: null } }) }) : null)), bad];
    }

    function tablesForm() {
      const light = (id) => { S.lit = S.lit === id ? null : id; draw(); };
      const source = choose([], null, "Choose a file"), file = el("input", { type: "file", accept: ".csv,text/csv" }), id = named(input("", { placeholder: "new-table" }), "table-id"), bad = el("div", { class: "bad-text", role: "alert" });
      const over = el("input", { type: "checkbox" }), warned = el("span", { class: "hint" });
      source.dataset.field = "table-source";
      api("data").then((found) => source.append(...found.sources.map((one) => el("option", { value: one.id, text: one.name })))).catch(() => {});
      file.onchange = async () => { if (!file.files.length) return; try { const sent = await api("data", { name: file.files[0].name, text: await file.files[0].text() }); source.append(el("option", { value: sent.id, text: sent.name + " (sent)" })); source.value = sent.id; } catch (error) { bad.textContent = error.message; } };
      id.oninput = () => { const users = S.state.layers.filter((layer) => layer.table === id.value.trim()).map((layer) => layer.id); warned.textContent = tableOf(id.value.trim()) ? `There is a table of this id, drawn by ${users.join(", ") || "no layer"}. Replacing it changes what they draw.` : ""; for (const row of panels.querySelectorAll("[data-layer-row]")) row.classList.toggle("lit", users.includes(row.dataset.layerRow)); };
      const unused = S.state.unused;
      return [S.state.tables.map((table) => el("div", { class: "fe-table", "data-table-panel": table.id },
        el("div", { class: "bar2" }, el("b", { text: table.id }), el("span", { class: "muted", text: table.rows === 1 ? "1 row" : `${table.rows} rows` }), el("span", { class: "spacer" }), el("button", { type: "button", class: "btn small quiet", "aria-pressed": String(S.lit === table.id), text: "Show its layers", onclick: () => light(table.id) })),
        el("div", { class: "df-preview" }, el("table", {}, el("thead", {}, el("tr", {}, table.columns.map((column) => el("th", { title: column.used_by ? "Used by " + column.used_by : "No layer uses this column" }, column.name, el("i", { class: column.used_by ? null : "off", text: [column.type, column.unit, column.role && spoken(column.role), column.missing ? column.missing + " missing" : null, column.used_by ? null : "not used"].filter(Boolean).join(" · ") }))))),
          el("tbody", {}, table.shown.map((row) => el("tr", {}, row.map((cell) => el("td", { text: cell === null ? "" : cell }))))))))),
        el("p", { class: "hint", text: "The specification holds every value of these tables, also of a column that no layer draws. Remove what should not go with the figure before you share it." }),
        unused ? el("div", { class: "actions" }, el("button", { type: "button", class: "btn small", text: `Remove unused columns`, onclick: () => make({ do: "prune", values: {} }) }), el("button", { type: "button", class: "btn small quiet", text: "and those that identify a record", onclick: () => make({ do: "prune", values: { identity: true } }) })) : null,
        el("fieldset", {}, el("legend", { text: "Add a table" }), el("div", { class: "df-grid" }, m.field("CSV file", source), m.field("Or from this computer", file), m.field("Id", id)), warned, el("label", { class: "keep" }, over, "Replace the table that has this id"), bad,
          el("div", { class: "actions" }, el("button", { type: "button", class: "btn small", text: "Add the table", onclick: async () => {
            if (!source.value) { bad.textContent = "Choose a file."; return; }
            const values = { data: source.value, id: id.value.trim() }; if (over.checked) values.replace = true;
            const refused = await make({ do: "table", values }); bad.textContent = refused && refused.message ? reason(refused.message) : "";
          } })))];
    }

    function draw() {
      const top = panels.scrollTop, active = document.activeElement && panels.contains(document.activeElement) ? document.activeElement.dataset.field : null, state = S.state;
      m.set(panels,
        panel("layers", "Layers", state.layers.length ? `${state.layers.length}, from the first drawn to the last` : "none yet", [state.layers.length ? layerList() : el("p", { class: "muted", text: "Add the first layer below." }), layerForm()]),
        panel("add", "Add a layer", "", addForm(), S.open.has("add") || !state.layers.length),
        state.scene ? null : panel("reference", "Add a reference line", "", referenceForm()),
        panel("axes", "Axes", [state.axes.x.shown, state.axes.y.shown].filter(Boolean).map((one) => one.label + (one.unit ? ` (${one.unit})` : "")).join(" · "), [axis("x", "x axis"), axis("y", "y axis"), axis("fill", "Fill colours")]),
        panel("panels", "Panels", state.facet ? "set" : "one panel", panelsForm()),
        panel("words", "Title and notes", state.title, wordsForm()),
        panel("tables", "Tables", state.tables.map((table) => `${table.id} (${table.rows})`).join(", "), tablesForm()),
        panel("steps", "Edits", String(state.steps.length), state.steps.length ? el("ol", { class: "fe-steps" }, state.steps.map((step) => el("li", { class: "mono", text: step }))) : el("p", { class: "muted", text: "None yet." })));
      panels.scrollTop = top;
      if (active) { const control = panels.querySelector(`[data-field="${CSS.escape(active)}"]`); if (control) control.focus({ preventScroll: true }); }
      undo.disabled = !S.past.length && !S.draft; redo.disabled = !S.future.length; reset.disabled = !S.edits.length;
      code.textContent = state.code || "";
      problems([]);
    }

    // ---- what goes out ----

    async function exported(format) {
      try {
        const done = await api("figures/export", { figure: request({ format, name: name.value }) });
        if (done.text !== undefined) { m.files.save(done.name, done.text); return; }
        const link = el("a", { href: new URL(done.url, document.baseURI), download: done.name }); document.body.append(link); link.click(); link.remove();
      } catch (error) { say(error.message, true); }
    }
    const copying = el("button", { type: "button", class: "btn small", text: "Copy R", onclick: async () => {
      try { const done = await api("figures/export", { figure: request({ format: "r", name: name.value }) }); code.textContent = done.text; m.files.copy(done.text, copying); } catch (error) { say(error.message, true); }
    } });
    // The copied R names the original's theme as a file too.
    const themed = el("button", { type: "button", class: "btn small quiet", text: "Download its theme", title: "The theme file that the copied R draws it under", onclick: () => exported("theme") });
    const themeChosen = () => { themed.hidden = theme.value !== "original"; };
    const replacing = el("button", { type: "button", class: "btn small", hidden: true, text: "Replace it", onclick: () => keep(true) });
    async function keep(replace) {
      replacing.hidden = true;
      if (S.draft) { say("A change to a layer is not made yet. Finish or undo it first.", true); return; }
      try {
        const sent = S.edits;
        const done = await api("figures/save", { figure: request({ name: name.value, replace: Boolean(replace) }) });
        // The saved figure is now the start: its own folder holds the files it needs.
        const again = await api("figures/open", { source: JSON.stringify({ kind: "saved", id: done.id }) });
        if (S.edits === sent) { S.source = again.source; S.edits = again.edits; S.state = Object.assign(again, { said: [] }); S.past = []; S.future = []; S.saved = done.id; S.kept = JSON.stringify(S.edits); draw(); }
        say(`Saved in ${done.folder}.`);
        if (options.onSaved) options.onSaved(done);
      } catch (error) {
        if (error.code === "FIGURE_EXISTS") { if (S.saved && replace === undefined && slug(name.value) === S.saved) { keep(true); return; } replacing.hidden = false; }
        say(error.message, true);
      }
    }
    const slug = (text) => text.toLowerCase().replace(/[^a-z0-9]+/g, "-").replace(/^-+|-+$/g, "");
    const leaving = el("div", { class: "notice bad", role: "alert", hidden: true }, "There are edits that are not saved. ", el("button", { type: "button", class: "btn small", text: "Close without saving", onclick: () => leave() }), " ", el("button", { type: "button", class: "btn small quiet", text: "Keep editing", onclick: () => { leaving.hidden = true; } }));
    const cancelled = (event) => { event.preventDefault(); close(); };
    function leave() { clearTimeout(timer); drawn++; dialog.removeEventListener("cancel", cancelled); dialog.classList.remove("figure-editor"); dialog.close(); m.set(dialog); }
    function close() { if (unsaved()) { leaving.hidden = false; leaving.querySelector("button").focus(); } else leave(); }
    dialog.addEventListener("cancel", cancelled);

    for (const control of [width, height, theme]) onchange(control, schedule);
    theme.addEventListener("change", themeChosen); themeChosen();
    const from = S.origin.kind === "project" ? `A copy of ${S.origin.label}, a figure of ${S.origin.project_name}. The project keeps its own, unchanged.` : S.origin.kind === "spec" ? `A copy of ${S.origin.label}.` : `From ${S.origin.label}.`;
    dialog.classList.add("figure-editor");
    dialog.setAttribute("aria-label", "Figure editor");
    m.set(dialog,
      el("div", { class: "bar2" }, el("h2", { class: "serif", style: "font-size: var(--text-xl)", text: "Figure editor" }), el("span", { class: "muted", text: from }), el("span", { class: "spacer" }), undo, redo, reset, el("button", { type: "button", class: "btn small", text: "Close", onclick: close })),
      leaving, status,
      el("div", { class: "fe-work" },
        el("div", { class: "fe-side" }, panels),
        el("div", { class: "fe-seen" }, el("div", { class: "bar2 fe-tag" }, tag), sheet, mark, found,
          el("div", { class: "df-grid fe-page" }, m.field("Width, px", width), m.field("Height, px", height), m.field("Dots per inch, for PNG", dpi), m.field("Theme", theme)),
          el("div", { class: "actions" }, [["svg", "Download SVG"], ["png", "Download PNG"], ["json", "Download specification"]].map(([format, text]) => el("button", { type: "button", class: "btn small", text, disabled: !opened.cli && format !== "json", onclick: () => exported(format) })), copying,
            S.source.kind === "data" ? null : el("button", { type: "button", class: "btn small quiet", text: "Download the original", title: "The file that the copied R starts from", onclick: () => exported("original") }), themed),
          el("div", { class: "fe-save" }, m.field("Save as", name, "In this folder, under .mantralite/figures, with the R code. A plotset that is drawn again does not have these edits."), el("button", { type: "button", class: "btn primary", text: "Save the figure", onclick: () => keep() }), replacing),
          el("details", {}, el("summary", { text: "R code" }), code))));
    if (!dialog.open) dialog.showModal();
    draw(); render();
  }

  // ---- the saved figures, on the Figures tab ----

  function saved(view) {
    const holder = el("section", { class: "fe-saved" });
    const fresh = async () => {
      let found;
      try { found = (await api("figures")).figures; } catch (error) { m.set(holder, el("p", { class: "bad-text", text: error.message })); return; }
      const options = { onSaved: fresh };
      m.set(holder, el("div", { class: "bar2", style: "border-top: 1px solid var(--border); padding-top: 14px" }, el("h2", { class: "serif", style: "font-size: 1.1rem" }, "Edited ", el("em", { text: "figures" })),
        el("span", { class: "muted", text: "made in the figure editor and kept in this folder, not in a project" }), el("span", { class: "spacer" }), el("button", { type: "button", class: "btn small", text: "New figure", onclick: () => begin(options) })),
      found.length ? el("div", { class: "wall" }, found.map((figure) => {
        const frame = el("button", { type: "button", class: "print wait", "aria-label": "Open edited figure " + figure.name, onclick: () => open({ kind: "saved", id: figure.id }, options).catch((error) => { said.className = "bad-text"; said.textContent = error.message; }) });
        const made = figure.origin.kind === "data";
        const origin = figure.origin.kind === "project" ? `${figure.origin.label}, of ${figure.origin.project_name}` : figure.origin.label;
        const said = el("div", { class: "muted", text: `${made ? "Made" : "Edited"} from ${origin} · ${figure.edits} ${figure.edits === 1 ? "edit" : "edits"}` });
        if (figure.drawn) api(`figures/${figure.id}/picture`).then((file) => { frame.classList.remove("wait"); m.set(frame, el("img", { src: new URL(file.url, document.baseURI), alt: figure.name + ", drawn by MANTRA", loading: "lazy" })); }).catch(() => {});
        else m.set(frame, el("span", { class: "muted", text: "Not drawn yet" }));
        return el("div", { class: "figure", "data-saved": figure.id }, frame, el("div", { class: "cap" }, el("b", { text: figure.name }), el("span", { class: "chip", text: made ? "from a table" : "edited copy" })), said);
      })) : el("p", { class: "muted", text: "None yet. Start one from a table, or open a figure above and choose Edit a copy." }));
    };
    holder.refresh = fresh;
    fresh();
    return holder;
  }

  m.figures = { begin, open, saved };
})(window.mantra);
