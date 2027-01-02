// A request document as a form, drawn by rule from what MANTRA says of its contract.
//
// `mantra document show --schema KEY` explains a contract field by field: the type, whether it
// is required, the allowed values, the alternatives of a union by name, the description and
// the default. Nothing about any contract is written here: the rules below turn a field of a
// given type into a control, and the document the form holds is checked by MANTRA
// (`mantra document check`), whose findings are shown at the fields they name.
//
//   constant            set, not shown
//   text, number        an input; allowed values a select; unset means left out
//   true or false       a checkbox
//   list of plain values  one input, separated by commas
//   list of anything else the items one under another, each removable
//   group of fields     required ones shown, optional ones added by name
//   alternatives        a select of their names, the chosen one's fields below
//   anything else       that part as JSON
(function () {
  "use strict";
  const m = window.mantra, el = m.el, api = m.api;

  const views = new Map();
  // A contract's fields do not depend on which element of a list is meant.
  const normal = (pointer) => pointer.replace(/\/(0|[1-9][0-9]*)(?=\/|$)/g, "/0");
  const token = (name) => String(name).replace(/~/g, "~0").replace(/\//g, "~1");
  function view(key, pointer, choose) {
    const at = normal(pointer), slot = [key, at].concat(choose).join("\n");
    if (!views.has(slot)) {
      views.set(slot, api(`document/${key}/view`, { at, choose }).catch((error) => { views.delete(slot); throw error; }));
    }
    return views.get(slot);
  }
  let catalog = null;
  function documents() {
    if (!catalog) catalog = api("documents").catch((error) => { catalog = null; throw error; });
    return catalog;
  }
  // The contract a command reads as its request, or the one a document names by its version.
  async function contractFor(command, text) {
    const all = (await documents()).contracts;
    let version = null;
    try { version = JSON.parse(text).schema_version; } catch (error) { /* not JSON yet */ }
    const named = version && all.find((entry) => entry.schema_id === version);
    if (named) return named.key;
    const reads = command && all.find((entry) => entry.consumers.some((use) => use.command === command && use.argument === "request"));
    return reads ? reads.key : null;
  }

  const isObject = (value) => value !== null && typeof value === "object" && !Array.isArray(value);
  const isConst = (node) => String(node.type).startsWith("const");
  const isPlain = (node) => ["string", "number", "integer"].includes(node.type) && !node.allowed;
  const isScalar = (node) => ["string", "number", "integer", "boolean"].includes(node.type);
  // An alternative past the depth a view was read to comes without its fields: it is read when chosen.
  const unread = { type: "unread", truncated: "depth" };
  const real = (node) => node.alternatives.options.filter((option) => !option.node || option.node.type !== "null")
    .map((option) => (option.node ? option : Object.assign({}, option, { node: unread })));
  // A choice among names: constants, and values a contract lists as the only ones allowed.
  const named = (node) => isConst(node) || (isScalar(node) && Array.isArray(node.allowed));
  const isPick = (node) => node.type === "choice" && node.alternatives && real(node).length > 0 && real(node).every((option) => named(option.node));
  const names = (node) => real(node).flatMap((option) => (isConst(option.node)
    ? [{ value: option.node.constant, text: words(option.label), description: option.description }]
    : option.node.allowed.map((allowed) => ({ value: allowed, text: words(allowed), description: option.description }))));
  // "This, or nothing" around a choice is that choice: a view resolves the outer one only by
  // showing what is inside it.
  const peel = (node) => {
    let inner = node;
    while (inner.type === "choice" && inner.alternatives && real(inner).length === 1 && real(inner)[0].node.type === "choice" && real(inner)[0].node.alternatives) inner = real(inner)[0].node;
    return inner;
  };
  // A group whose fields the contract does not name: entries by key, all of one shape.
  const isMap = (node) => node.type === "object" && !(node.fields && node.fields.length) && Boolean(node.element);
  const isList = (node) => node.type === "array" && node.element && isPlain(node.element) && !node.element.truncated;
  // What sits in the grid beside other fields, and what gets a block of its own.
  const isSimple = (node) => !node.truncated && (isScalar(node) || isPick(node) || isList(node));

  // A field's name as words: `event_side` and `EndpointTarget` alike.
  const words = (name) => {
    const text = String(name).replace(/_/g, " ").replace(/([a-z0-9])([A-Z])/g, (all, before, after) => before + " " + after.toLowerCase());
    return text.charAt(0).toUpperCase() + text.slice(1);
  };
  // A description as MANTRA wrote it, without its markup and its issue numbers.
  const prose = (text) => (text ? String(text).replace(/\s+/g, " ").replace(/[`*]/g, "")
    .replace(/ ?\((?:issues?|#)[^)]*\)/g, "").replace(/ ?\(?issues? #\d+(?:, #\d+)*\)?/g, "").trim() : "");
  function limits(node) {
    return (node.constraints || []).map((rule) => {
      if (/^format double|^no other fields/.test(rule)) return null;
      if (/^uint/.test(rule)) return "a whole number, 0 or more";
      if (/^int/.test(rule)) return "a whole number";
      return rule;
    }).filter(Boolean).join("; ");
  }
  function preset(node) {
    const found = (node.annotations || []).find((note) => note.source === "schema_default");
    return found ? found.value : undefined;
  }
  const copy = (value) => (value === undefined ? undefined : JSON.parse(JSON.stringify(value)));
  const brief = (value) => { const text = JSON.stringify(value); return text.length > 40 ? text.slice(0, 37) + "…" : text; };

  function docform(options) {
    const S = { key: options.key, fields: new Map(), opened: new WeakMap(), timer: null, mode: options.mode || "form", serial: 0 };
    let value;
    try { value = JSON.parse(options.text || "{}"); } catch (error) { value = undefined; S.mode = "json"; }
    const body = el("div", { class: "df-body" });
    const raw = el("textarea", { class: "df-raw", spellcheck: "false", "aria-label": "The document as JSON", hidden: true });
    const checks = el("div", { class: "df-checks", role: "status" });
    const formTab = el("button", { type: "button", class: "btn small", text: "Form" });
    const jsonTab = el("button", { type: "button", class: "btn small", text: "JSON" });
    const text = () => (S.mode === "json" ? raw.value : JSON.stringify(value, null, 1));

    function changed() {
      if (options.onChange) options.onChange(text());
      clearTimeout(S.timer);
      S.timer = setTimeout(check, 700);
    }
    // ---- MANTRA's check, shown where it points ----
    const layerNames = { parse_schema: "Schema", typed_version: "Reader", standalone: "Rules", context: options.source ? "Against the data" : "Against the model" };
    function place(pointer) {
      let at = pointer;
      while (true) {
        if (S.fields.has(at)) return S.fields.get(at);
        if (!at) return null;
        at = at.slice(0, at.lastIndexOf("/"));
      }
    }
    async function check() {
      const serial = ++S.serial;
      let report;
      try { report = await api(`document/${S.key}/check`, { text: text(), project: options.project || "", revision: options.revision || "",
          source: typeof options.source === "function" ? options.source() : options.source || "" }); }
      catch (error) { if (serial === S.serial) m.set(checks, el("span", { class: "bad-text", text: error.message })); return; }
      if (serial !== S.serial) return;
      body.querySelectorAll(".df-finding:not(.df-local)").forEach((node) => node.remove());
      body.querySelectorAll(".df-bad").forEach((node) => node.classList.remove("df-bad"));
      const loose = [];
      const schemaFailed = report.layers.some((layer) => layer.layer === "parse_schema" && layer.state === "failed");
      for (const layer of report.layers) {
        // The reader repeats what the schema layer already said, without the place.
        if (layer.layer === "typed_version" && schemaFailed) continue;
        for (const finding of layer.findings) {
          let pointer = finding.pointer, message = finding.message;
          const missing = finding.code === "schema_required" && /^"([^"]+)"/.exec(message);
          if (missing) { pointer += "/" + token(missing[1]); message = "MANTRA needs this."; }
          else if (finding.code === "schema_one_of" || finding.code === "schema_any_of") message = "Not yet one of the alternatives.";
          const holder = S.mode === "form" ? place(pointer) : null;
          if (holder) { holder.classList.add("df-bad"); holder.append(el("span", { class: "df-finding", text: message })); }
          else loose.push((pointer ? pointer + ": " : "") + finding.message);
        }
      }
      m.set(checks,
        el("span", { class: "chip " + (report.passed ? "sea" : "bad"), text: report.passed ? "MANTRA accepts this document" : "Not yet a document MANTRA accepts" }),
        report.layers.filter((layer) => layerNames[layer.layer]).map((layer) => el("span", { class: "df-layer " + layer.state, title: layer.reason || null,
          text: layerNames[layer.layer] + (layer.state === "passed" ? " ✓" : layer.state === "failed" ? " ✗" : " –") })),
        loose.length ? el("ul", { class: report.passed ? "muted" : "bad-text" }, loose.slice(0, 8).map((line) => el("li", { text: line }))) : null);
      if (options.onChecked) options.onChecked(report.passed);
    }

    // ---- Controls ----
    function mark(pointer, node) { S.fields.set(pointer, node); return node; }
    function scalar(node, slot, required) {
      const current = slot.get();
      if (node.type === "boolean") {
        const box = el("input", { type: "checkbox" });
        box.checked = current === true;
        box.onchange = () => { slot.set(box.checked); changed(); };
        return box;
      }
      if (node.allowed) {
        const select = el("select", {}, el("option", { value: "", text: required ? "Choose…" : "not given" }),
          node.allowed.map((allowed) => el("option", { value: JSON.stringify(allowed), text: String(allowed) })));
        select.value = current === undefined ? "" : JSON.stringify(current);
        select.onchange = () => { slot.set(select.value === "" ? undefined : JSON.parse(select.value)); changed(); };
        return select;
      }
      const numeric = node.type !== "string", standing = preset(node);
      const input = el("input", { type: "text", autocomplete: "off", spellcheck: "false", inputmode: numeric ? "decimal" : null,
        class: numeric ? "df-num" : null, placeholder: standing !== undefined && standing !== null ? "default " + brief(standing) : null });
      const wrong = el("span", { class: "df-finding df-local", hidden: true, text: node.type === "integer" ? "A whole number is needed." : "A number is needed." });
      input.value = current === undefined || current === null ? "" : String(current);
      input.oninput = () => {
        const typed = input.value.trim();
        let next = typed === "" ? undefined : typed, bad = false;
        if (numeric && typed !== "") {
          next = Number(typed);
          bad = !Number.isFinite(next) || (node.type === "integer" && !Number.isInteger(next));
        }
        input.setAttribute("aria-invalid", bad ? "true" : "false");
        wrong.hidden = !bad;
        slot.set(bad ? undefined : next);
        changed();
      };
      return [input, wrong];
    }
    function pick(node, slot, required) {
      const entries = names(node), current = slot.get();
      const hint = el("span", { class: "hint" });
      const select = el("select", {}, el("option", { value: "", text: required ? "Choose…" : "not given" }),
        entries.map((entry, index) => el("option", { value: String(index), text: entry.text })));
      const found = entries.findIndex((entry) => entry.value === current);
      select.value = found < 0 ? "" : String(found);
      const tell = () => { hint.textContent = select.value === "" ? "" : prose(entries[Number(select.value)].description); hint.hidden = !hint.textContent; };
      select.onchange = () => { slot.set(select.value === "" ? undefined : entries[Number(select.value)].value); tell(); changed(); };
      tell();
      return [select, hint];
    }
    function list(node, slot) {
      const numeric = node.element.type !== "string", current = slot.get();
      const input = el("input", { type: "text", autocomplete: "off", spellcheck: "false", placeholder: numeric ? "80, 100, 120" : "one, two", class: numeric ? "df-num" : null });
      input.value = Array.isArray(current) ? current.join(", ") : "";
      input.oninput = () => {
        const parts = input.value.split(",").map((part) => part.trim()).filter((part) => part !== "");
        const next = numeric ? parts.map(Number) : parts;
        const bad = numeric && next.some((entry) => !Number.isFinite(entry) || (node.element.type === "integer" && !Number.isInteger(entry)));
        input.setAttribute("aria-invalid", bad ? "true" : "false");
        if (!bad) { slot.set(next); changed(); }
      };
      return input;
    }
    function control(node, slot, required) {
      if (isPick(node)) return pick(node, slot, required);
      if (isList(node)) return list(node, slot);
      return scalar(node, slot, required);
    }
    // The part of a document no rule here draws: itself, as JSON.
    function asJson(box, slot) {
      const area = el("textarea", { class: "df-part", spellcheck: "false", "aria-label": "This part as JSON" });
      const current = slot.get();
      area.value = current === undefined ? "" : JSON.stringify(current, null, 1);
      area.oninput = () => {
        try { slot.set(area.value.trim() === "" ? undefined : JSON.parse(area.value)); area.setAttribute("aria-invalid", "false"); changed(); }
        catch (error) { area.setAttribute("aria-invalid", "true"); }
      };
      m.set(box, area, el("span", { class: "hint", text: "This part is written as JSON." }));
    }

    function start(node) {
      const standing = preset(node);
      if (standing !== undefined && standing !== null) return copy(standing);
      if (isConst(node)) return node.constant;
      if (node.type === "object") return {};
      if (node.type === "array") return [];
      if (node.type === "boolean") return false;
      return undefined;
    }
    function removeButton(label, act) {
      return el("button", { type: "button", class: "btn small quiet df-remove", "aria-label": "Remove " + label, title: "Remove " + label, text: "Remove", onclick: act });
    }

    function drawObject(node, slot, pointer, choose, box) {
      let held = slot.get();
      if (!isObject(held)) { held = {}; slot.set(held); }
      const fields = node.fields || [];
      for (const field of fields) if (isConst(field) && field.required && held[field.name] !== field.constant) held[field.name] = field.constant;
      if (!S.opened.has(held)) S.opened.set(held, new Set());
      const opened = S.opened.get(held);
      const redraw = () => drawObject(node, slot, pointer, choose, box);
      let visible = fields.filter((field) => !isConst(field) && (field.required || field.name in held || opened.has(field.name)));
      // "One of these names, or nothing" is a select beside the other fields, which is known
      // only once the names have been read.
      if (!node.unwrapped) node.unwrapped = new Map();
      const inside = (field) => field.type === "choice" && field.alternatives && real(field).length === 1 && ["choice", "unread"].includes(real(field)[0].node.type);
      const shallow = (field) => /^(depth|size)/.test(field.truncated || "") && ["array", "choice"].includes(field.type);
      const wrapped = visible.filter((field) => !node.unwrapped.has(field.name) && (inside(field) || shallow(field) ||
        (field.type === "choice" && field.alternatives && !isPick(field) && real(field).every((option) => option.node.type === "unread" || named(option.node)))));
      if (wrapped.length) {
        m.set(box, el("div", { class: "skel", style: "min-height: 2.5rem" }));
        Promise.all(wrapped.map((field) => {
          const at = pointer + "/" + token(field.name);
          return view(S.key, at, inside(field) ? choose.concat(normal(at) + "=" + real(field)[0].label) : choose).then(
            (read) => { const inner = peel(read); node.unwrapped.set(field.name, isSimple(inner) ? Object.assign({}, inner, { name: field.name, required: field.required, description: field.description || inner.description }) : field); },
            () => node.unwrapped.set(field.name, field));
        })).then(redraw);
        return;
      }
      visible = visible.map((field) => node.unwrapped.get(field.name) || field);
      const shown = new Set(visible.map((field) => field.name));
      const absent = fields.filter((field) => !isConst(field) && !shown.has(field.name));
      const child = (field) => ({ get: () => held[field.name], set: (next) => { if (next === undefined) delete held[field.name]; else held[field.name] = next; } });
      const drop = (field) => () => { delete held[field.name]; opened.delete(field.name); redraw(); changed(); };
      const simple = visible.filter(isSimple).map((field) => {
        const at = pointer + "/" + token(field.name);
        const hint = [prose(field.description), limits(field)].filter(Boolean).join(" ");
        return mark(at, el("label", { class: "field df-field" },
          el("span", { class: "df-label" }, words(field.name), field.required ? null : el("i", { text: "optional" })),
          control(field, child(field), field.required),
          hint ? el("span", { class: "hint", title: hint, text: hint }) : null,
          field.required ? null : removeButton(words(field.name), (event) => { event.preventDefault(); drop(field)(); })));
      });
      const nested = visible.filter((field) => !isSimple(field)).map((field) => {
        const at = pointer + "/" + token(field.name), inner = el("div", { class: "df-inner" });
        const group = mark(at, el("div", { class: "df-group" },
          el("div", { class: "df-head" }, el("h4", { text: words(field.name) }),
            field.required ? null : removeButton(words(field.name), drop(field))),
          field.description ? el("p", { class: "hint", text: prose(field.description) }) : null, inner));
        drawNode(field, child(field), at, choose, inner, 0);
        return group;
      });
      m.set(box, simple.length ? el("div", { class: "df-grid" }, simple) : null, nested,
        absent.length ? el("div", { class: "df-add" }, el("span", { class: "muted", text: "Add" }),
          absent.map((field) => el("button", { type: "button", class: "btn small quiet", title: prose(field.description) || null, text: "+ " + words(field.name).toLowerCase(),
            onclick: () => { opened.add(field.name); const first = start(field); if (first !== undefined) held[field.name] = first; redraw(); changed(); } }))) : null);
    }

    // Entries by key: a table of key and value where the value is plain, else one block a key.
    function drawMap(node, slot, pointer, choose, box) {
      let held = slot.get();
      if (!isObject(held)) { held = {}; slot.set(held); }
      const value = node.element;
      if (value.truncated && !/^recursive/.test(value.truncated) && !value.read) {
        m.set(box, el("div", { class: "skel", style: "min-height: 2.5rem" }));
        const again = (full) => drawMap(Object.assign({}, node, { element: Object.assign({}, full, { read: true }) }), slot, pointer, choose, box);
        view(S.key, pointer + "/0", choose).then(again, () => again(value));
        return;
      }
      const redraw = () => drawMap(node, slot, pointer, choose, box);
      const entry = (key) => ({ get: () => held[key], set: (next) => { if (next === undefined) delete held[key]; else held[key] = next; } });
      const rename = (key, input) => () => {
        const next = input.value.trim();
        if (!next || next === key || next in held) { input.value = key; return; }
        const kept = Object.entries(held).map(([name, item]) => [name === key ? next : name, item]);
        for (const name of Object.keys(held)) delete held[name];
        for (const [name, item] of kept) held[name] = item;
        redraw(); changed();
      };
      const fresh = el("input", { type: "text", autocomplete: "off", spellcheck: "false", placeholder: "new key", "aria-label": "New key" });
      const add = () => {
        const key = fresh.value.trim();
        if (!key || key in held) return;
        const first = start(value);
        held[key] = first === undefined ? null : first;
        redraw(); changed();
      };
      fresh.onkeydown = (event) => { if (event.key === "Enter") { event.preventDefault(); add(); } };
      const adder = el("div", { class: "df-add" }, fresh, el("button", { type: "button", class: "btn small", text: "Add entry", onclick: add }));
      const keys = Object.keys(held);
      if (isSimple(value)) {
        m.set(box, keys.length ? el("div", { class: "table-wrap" }, el("table", { class: "df-table" },
          el("thead", {}, el("tr", {}, el("th", { scope: "col", text: "Key" }), el("th", { scope: "col", text: "Value" }), el("th", {}))),
          el("tbody", {}, keys.map((key) => {
            const input = el("input", { type: "text", autocomplete: "off", spellcheck: "false", "aria-label": "Key" });
            input.value = key; input.onchange = rename(key, input);
            const made = [control(value, { get: () => (held[key] === null ? undefined : held[key]), set: (next) => { held[key] = next === undefined ? null : next; } }, true)].flat();
            made[0].setAttribute("aria-label", "Value of " + key);
            return el("tr", {}, el("td", {}, input), mark(pointer + "/" + token(key), el("td", {}, made.filter((part) => !part.classList.contains("hint")))),
              el("td", { class: "df-act" }, removeButton(key, () => { delete held[key]; redraw(); changed(); })));
          })))) : null, adder);
        return;
      }
      m.set(box, keys.map((key) => {
        const at = pointer + "/" + token(key), inner = el("div", { class: "df-inner" });
        const card = mark(at, el("div", { class: "df-item" }, el("div", { class: "df-head" }, el("h4", { text: key }),
          removeButton(key, () => { delete held[key]; redraw(); changed(); })), inner));
        drawNode(value, entry(key), at, choose, inner, 0);
        return card;
      }), adder);
    }

    function drawArray(node, slot, pointer, choose, box) {
      if (!node.element) { asJson(box, slot); return; }
      if (isList(node)) { m.set(box, list(node, slot)); return; }
      let held = slot.get();
      if (!Array.isArray(held)) { held = []; slot.set(held); }
      // Items that are a few plain fields each are rows of a table. What an item holds is
      // known once its part of the contract has been read.
      if (node.element.truncated && !/^recursive/.test(node.element.truncated) && !node.element.read) {
        m.set(box, el("div", { class: "skel", style: "min-height: 2.5rem" }));
        const element = () => view(S.key, pointer + "/0", choose);
        element().then((full) => drawArray(Object.assign({}, node, { element: Object.assign({}, full, { read: true }) }), slot, pointer, choose, box),
          () => drawArray(Object.assign({}, node, { element: Object.assign({}, node.element, { read: true }) }), slot, pointer, choose, box));
        return;
      }
      const columns = node.element.type === "object" && !node.element.truncated ? (node.element.fields || []).filter((field) => !isConst(field)) : [];
      if (columns.length && columns.length <= 6 && columns.every(isSimple)) { drawTable(node, columns, held, pointer, choose, box); return; }
      const redraw = () => drawArray(node, slot, pointer, choose, box);
      const name = words(pointer.slice(pointer.lastIndexOf("/") + 1)).replace(/s$/, "");
      const items = held.map((item, index) => {
        const at = pointer + "/" + index, inner = el("div", { class: "df-inner" });
        const called = isObject(item) && (item.id || item.name || item.label);
        const card = mark(at, el("div", { class: "df-item" },
          el("div", { class: "df-head" }, el("h4", {}, name + " " + (index + 1), called ? el("i", { text: String(called) }) : null),
            removeButton(name + " " + (index + 1), () => { held.splice(index, 1); redraw(); changed(); })), inner));
        drawNode(node.element, { get: () => held[index], set: (next) => { held[index] = next === undefined ? null : next; } }, at, choose, inner, 0);
        return card;
      });
      m.set(box, items, el("div", { class: "df-add" }, el("button", { type: "button", class: "btn small", text: "Add " + name.toLowerCase(),
        onclick: () => { const first = start(node.element); held.push(first === undefined ? null : first); redraw(); changed(); } })));
    }

    function drawTable(node, columns, held, pointer, choose, box) {
      const redraw = () => drawTable(node, columns, held, pointer, choose, box);
      const name = words(pointer.slice(pointer.lastIndexOf("/") + 1)).replace(/s$/, "");
      const constants = (node.element.fields || []).filter((field) => isConst(field) && field.required);
      const rows = held.map((item, index) => {
        if (!isObject(item)) { item = {}; held[index] = item; }
        for (const field of constants) item[field.name] = field.constant;
        return el("tr", {}, columns.map((field) => {
          const slot_ = { get: () => item[field.name], set: (next) => { if (next === undefined) delete item[field.name]; else item[field.name] = next; } };
          const made = [control(field, slot_, field.required)].flat();
          made[0].setAttribute("aria-label", words(field.name) + " of " + name.toLowerCase() + " " + (index + 1));
          // In a table the column says what the alternatives mean, not each cell.
          return mark(pointer + "/" + index + "/" + token(field.name), el("td", {}, made.filter((part) => !part.classList.contains("hint"))));
        }), el("td", { class: "df-act" }, removeButton(name + " " + (index + 1), () => { held.splice(index, 1); redraw(); changed(); })));
      });
      m.set(box, el("div", { class: "table-wrap" }, el("table", { class: "df-table" },
        el("thead", {}, el("tr", {}, columns.map((field) => el("th", { scope: "col", title: prose(field.description) || null },
          words(field.name), field.required ? null : el("i", { text: " optional" }))), el("th", {}))),
        el("tbody", {}, rows))),
        el("div", { class: "df-add" }, el("button", { type: "button", class: "btn small", text: "Add " + name.toLowerCase(),
          onclick: () => { held.push({}); redraw(); changed(); } })));
    }

    function chosen(node, current) {
      const tag = node.alternatives.tag;
      const kind = (entry) => (entry === null ? "null" : Array.isArray(entry) ? "array" : typeof entry === "number" ? "number" : typeof entry);
      return real(node).find((option) => {
        if (isConst(option.node)) return option.node.constant === current;
        if (tag) return isObject(current) && current[tag] === option.label;
        const type = option.node.type === "integer" ? "number" : option.node.type;
        return current !== undefined && kind(current) === type;
      });
    }
    function drawChoice(outer, slot, pointer, choose, box, depth) {
      const node = peel(outer);
      const candidates = real(node), tag = node.alternatives.tag;
      const resolved = (option) => choose.concat(normal(pointer) + "=" + option.label);
      if (isPick(node)) { m.set(box, pick(node, slot, true)); return; }
      // "This, or nothing": the one alternative, drawn as itself.
      if (candidates.length === 1) {
        const only = candidates[0];
        drawNode(only.node.type === "choice" ? Object.assign({}, only.node, { truncated: "depth" }) : only.node, slot, pointer, resolved(only), box, depth + 1);
        return;
      }
      const current = chosen(node, slot.get());
      const inner = el("div", { class: "df-inner" }), hint = el("span", { class: "hint" });
      const select = el("select", { "aria-label": "Alternative" }, el("option", { value: "", text: "Choose…" }),
        candidates.map((option, index) => el("option", { value: String(index), text: words(option.label) })));
      const at = current ? candidates.findIndex((option) => option.label === current.label) : -1;
      select.value = at < 0 ? "" : String(at);
      const body_ = (option) => {
        hint.textContent = option ? prose(option.description) : ""; hint.hidden = !hint.textContent;
        if (!option || isConst(option.node)) { m.set(inner); return; }
        drawNode(option.node, slot, pointer, resolved(option), inner, depth + 1);
      };
      select.onchange = () => {
        const option = select.value === "" ? null : candidates[Number(select.value)];
        if (!option) slot.set(undefined);
        else if (isConst(option.node)) slot.set(option.node.constant);
        else if (tag) slot.set({ [tag]: option.label });
        else if (option.node.type === "object") slot.set({});
        else slot.set(start(option.node));
        body_(option); changed();
      };
      m.set(box, el("div", { class: "df-choice" }, select, hint), inner);
      body_(at < 0 ? null : candidates[at]);
    }

    // A part this page cannot draw does not take the rest of the form with it.
    function drawNode(node, slot, pointer, choose, box, depth) {
      try { drawPart(node, slot, pointer, choose, box, depth); }
      catch (error) { asJson(box, slot); }
    }
    function drawPart(node, slot, pointer, choose, box, depth) {
      if (node.truncated) {
        if (/^recursive/.test(node.truncated) || depth > 4) { asJson(box, slot); return; }
        m.set(box, el("div", { class: "skel", style: "min-height: 2.5rem" }));
        view(S.key, pointer, choose).then((full) => {
          if (full.truncated) asJson(box, slot); else drawNode(full, slot, pointer, choose, box, depth + 1);
        }, (error) => { asJson(box, slot); box.append(el("span", { class: "bad-text", text: error.message })); });
        return;
      }
      if (isMap(node)) drawMap(node, slot, pointer, choose, box);
      else if (node.type === "object") drawObject(node, slot, pointer, choose, box);
      else if (node.type === "array") drawArray(node, slot, pointer, choose, box);
      else if (node.type === "choice" && node.alternatives) drawChoice(node, slot, pointer, choose, box, depth);
      else if (isScalar(node)) m.set(box, scalar(node, slot, true));
      else asJson(box, slot);
    }

    function show() {
      const form = S.mode === "form";
      formTab.setAttribute("aria-pressed", String(form)); jsonTab.setAttribute("aria-pressed", String(!form));
      body.hidden = !form; raw.hidden = form;
      S.fields.clear();
      if (form) drawNode({ type: "object", truncated: "depth" }, { get: () => value, set: (next) => { value = next; } }, "", [], body, 0);
      else raw.value = value === undefined ? (options.text || "") : JSON.stringify(value, null, 1);
      check();
    }
    formTab.onclick = () => {
      if (S.mode === "form") return;
      try { value = JSON.parse(raw.value); } catch (error) { m.set(checks, el("span", { class: "bad-text", text: "This is not JSON yet: " + error.message })); return; }
      S.mode = "form"; show();
    };
    jsonTab.onclick = () => { if (S.mode !== "json") { S.mode = "json"; show(); } };
    raw.oninput = changed;

    const node = el("div", { class: "docform" },
      el("div", { class: "df-bar" }, el("span", { class: "eyebrow", text: options.title || "Request" }), el("span", { class: "spacer" }),
        el("div", { class: "seg", role: "group", "aria-label": "How the document is written" }, formTab, jsonTab)),
      body, raw, checks);
    show();
    return { node, text, key: S.key, check, mode: () => S.mode };
  }

  // A request wherever one is asked for: the form of its contract when MANTRA registers one
  // (found from the command that reads it, or from the version the document names), else the
  // text. `load` puts another document in its place; a lazy box draws nothing until `open`.
  function requestBox(options) {
    const node = el("div", { class: "df-holder" });
    let doc = null, mode = null, latest = options.text || "", command = options.command || null, serial = 0, shown = !options.lazy;
    const told = (text) => { latest = text; if (options.onChange) options.onChange(text); };
    async function draw() {
      const mine = ++serial;
      // Another document opens as the last one was shown.
      if (doc) mode = doc.mode();
      doc = null;
      m.set(node, el("div", { class: "skel", style: "min-height: 6rem" }));
      let key = null;
      // A document that names no contract itself (a list of operations) is given its key.
      try { key = options.key || await contractFor(command, latest); } catch (error) { key = null; }
      if (mine !== serial) return;
      if (!key) {
        const area = el("textarea", { class: "df-raw", spellcheck: "false", "aria-label": options.title || "Request" });
        area.value = latest;
        area.oninput = () => told(area.value);
        m.set(node, area);
        return;
      }
      doc = docform(Object.assign({}, options, { key, mode, text: latest || "{}", onChange: told }));
      m.set(node, doc.node);
    }
    if (shown) draw();
    return {
      node,
      text: () => (doc ? doc.text() : latest),
      load: (text, reads) => { latest = text || ""; if (reads !== undefined) command = reads; if (shown) draw(); },
      open: () => { if (!shown) { shown = true; draw(); } },
      check: () => { if (doc) doc.check(); }
    };
  }

  m.docform = docform;
  m.requestBox = requestBox;
  m.documents = documents;
  m.contractFor = contractFor;
  // A description cut at two lines opens, and closes, where it is clicked; nothing moves on
  // hover. The whole text is in the page either way, so it is read aloud whole.
  const cut = (hint) => hint.scrollHeight > hint.clientHeight + 1;
  const described = (event) => (event.target instanceof Element ? event.target.closest(".docform .hint, .fig-edit .hint") : null);
  document.addEventListener("pointerover", (event) => {
    const hint = described(event);
    if (hint && !hint.classList.contains("open")) hint.classList.toggle("cut", cut(hint));
  });
  document.addEventListener("click", (event) => {
    const hint = described(event);
    if (!hint || !(hint.classList.contains("open") || cut(hint))) return;
    // Inside a label a click would otherwise go to the field.
    event.preventDefault();
    const before = hint.getBoundingClientRect().height;
    const opened = hint.classList.toggle("open");
    hint.classList.toggle("cut", !opened);
    const after = hint.getBoundingClientRect().height;
    if (hint.animate && !window.matchMedia("(prefers-reduced-motion: reduce)").matches && before !== after) {
      hint.animate([{ maxHeight: before + "px" }, { maxHeight: after + "px" }], { duration: 180, easing: "ease-in-out" });
    }
  });
})();
