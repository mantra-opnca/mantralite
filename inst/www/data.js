// Add data: a CSV of the workspace, or one from this computer, described by a binding profile or an
// ADPPK request and bound to MANTRA's events. The document is the only thing held here. A part of it
// is filled in as a form, and the server writes that part with the package's own functions; the
// rest of it is open as the contract's form or as JSON. Nothing of the project changes until
// "Bind and add".
"use strict";
(function (m) {
  const { el, api } = m;
  const KINDS = [["data-binding", "CSV binding"], ["adppk-import", "ADPPK import"]];
  const SCHEMAS = { "mantra.data-binding/v1alpha2": "data-binding", "mantra.adppk-import/v1alpha1": "adppk-import" };
  const BLANK = "<blank>";
  const shownCode = (code) => (code === "" || code === BLANK ? "(blank)" : code);

  function save(name, text) {
    const link = el("a", { href: URL.createObjectURL(new Blob([text], { type: name.endsWith(".csv") ? "text/csv" : "application/json" })), download: name });
    document.body.append(link); link.click(); link.remove();
    setTimeout(() => URL.revokeObjectURL(link.href), 1000);
  }
  async function copy(text, button) {
    const before = button.textContent;
    try { await navigator.clipboard.writeText(text); button.textContent = "Copied"; } catch (error) { button.textContent = "Select the code below to copy it"; }
    setTimeout(() => { button.textContent = before; }, 1600);
  }
  const text = (value, attributes) => el("input", Object.assign({ type: "text", autocomplete: "off", spellcheck: "false", value: value === undefined || value === null ? "" : String(value) }, attributes));
  function choose(options, value, none) {
    const select = el("select", {}, el("option", { value: "", text: none || "—" }), options.map((option) => el("option", { value: option, text: option })));
    select.value = value || "";
    return select;
  }
  const group = (arg, narrow, ...children) => el("fieldset", { class: narrow ? "narrow" : null }, el("legend", { text: arg.label + (arg.required ? "" : " (optional)") }), children, arg.hint ? el("span", { class: "hint", text: arg.hint }) : null);

  // ---- one argument of a part: its control, and what it says ----

  // `ctx.column(of)` gives the file's column whose codes are asked for.
  function control(arg, value, ctx) {
    const label = arg.label + (arg.required ? "" : " (optional)");
    const simple = (input, read) => ({ node: m.field(label, input, arg.hint), read: read || (() => input.value.trim()) });
    if (arg.type === "column") {
      const input = text(value, { list: ctx.columns, placeholder: "column", "data-arg": arg.name });
      input.addEventListener("change", ctx.recode);
      return simple(input);
    }
    if (arg.type === "text" || arg.type === "number") return simple(text(value, { "data-arg": arg.name }));
    if (arg.type === "tokens" || arg.type === "columns") return tokens(arg, value, label);
    if (arg.type === "choice") { const select = choose(arg.options, value); select.dataset.arg = arg.name; return simple(select); }
    if (arg.type === "unit") return unit(arg, value);
    if (arg.type === "codes" || arg.type === "levels") return codes(arg, value, ctx);
    if (arg.type === "missing") return missing(arg, value, ctx);
    if (arg.type === "flag") return flag(arg, value, ctx);
    if (arg.type === "flags") return flags(arg, value, ctx);
    if (arg.type === "conversions") return conversions(arg, value, ctx);
    return pairs(arg, value);
  }
  function tokens(arg, value, label) {
    const input = text((value || []).join(", "), { "data-arg": arg.name });
    return { node: m.field(label, input, arg.hint || "Separate them by commas."), read: () => input.value.split(",").map((one) => one.trim()).filter(Boolean) };
  }
  // The factor MANTRA gave goes back with the units it was given for, and is asked again for others.
  function unitInputs(value, name) {
    value = value || {};
    const from = text(value.source, { placeholder: "in the file", "aria-label": name + ": unit in the file" });
    const to = text(value.canonical, { placeholder: "in the events", "aria-label": name + ": unit in the events" });
    const factor = el("span", { class: "hint", text: value.factor && Number(value.factor) !== 1 ? "× " + Number(Number(value.factor).toPrecision(6)) : "" });
    from.addEventListener("input", () => { factor.textContent = ""; });
    to.addEventListener("input", () => { factor.textContent = ""; });
    return { nodes: [from, el("span", { class: "muted", text: "to" }), to, factor],
      read: () => ({ source: from.value.trim(), canonical: to.value.trim(), factor: value.factor, made: value.made }) };
  }
  function unit(arg, value) {
    const inputs = unitInputs(value, arg.label);
    return { node: group(arg, true, el("div", { class: "unit-pair" }, inputs.nodes)), read: inputs.read };
  }

  // The codes a column has, with the rows of each in the whole file, and those already declared.
  function rowsFor(declared, column, blank) {
    const rows = declared.map((one) => ({ code: one.code, count: null, value: one }));
    if (column) {
      for (const one of column.values) {
        const known = rows.find((row) => row.code === one.value);
        if (known) known.count = one.rows; else rows.push({ code: one.value, count: one.rows });
      }
      if (blank !== undefined && column.blank) {
        const known = rows.find((row) => row.code === blank);
        if (known) known.count = column.blank; else rows.push({ code: blank, count: column.blank });
      }
      for (const row of rows) if (row.count === null) row.count = 0;
    }
    return rows;
  }
  // A table with a row for each code. `cell` makes the control of a row and says what it reads.
  function codeTable(heads, rows, column, cell, options) {
    options = options || {};
    const body = el("tbody"), made = [];
    const add = (row) => {
      const one = cell(row);
      made.push(Object.assign({ code: () => row.code }, one));
      body.append(el("tr", {}, el("td", { class: "mono", text: shownCode(row.code) }),
        el("td", { class: "count", text: row.count === null || row.count === undefined ? "" : row.count === 0 ? "not in the file" : row.count + (row.count === 1 ? " row" : " rows") }),
        one.nodes.map((node) => el("td", {}, node))));
    };
    rows.forEach(add);
    const entry = text("", { placeholder: "another code", "aria-label": "Another code" });
    const more = el("button", { type: "button", class: "btn small quiet", text: "Add the code", onclick: () => {
      const code = entry.value.trim();
      if (code && !made.some((one) => one.code() === code)) { add({ code, count: column ? 0 : null }); entry.value = ""; entry.dispatchEvent(new Event("input", { bubbles: true })); }
    } });
    const said = [];
    if (column && column.distinct > column.values.length) said.push(`The ${column.values.length} most frequent of ${column.distinct} values are listed.`);
    if (options.wait) said.push(options.wait);
    return { made, node: el("div", {},
      rows.length ? el("table", { class: "codes" }, el("thead", {}, el("tr", {}, heads.map((head) => el("th", { class: "hint", scope: "col", text: head })))), body) : el("table", { class: "codes" }, body),
      said.length ? el("p", { class: "hint", text: said.join(" ") }) : null, el("div", { class: "df-add" }, entry, more)) };
  }
  function codes(arg, value, ctx) {
    const holder = el("div");
    let table = null, held = value || [], name = null;
    // A covariate may be a number, whose values are no levels: they are listed when that is asked.
    let listed = arg.type === "codes" || arg.required || held.length > 0;
    const read = () => (table ? table.made.map((one) => ({ code: one.code(), meaning: one.read() })).filter((one) => one.meaning) : held);
    const draw = () => {
      const column = ctx.column(arg.of);
      if (table && column && name && column.name !== name) held = []; else if (table) held = read();
      name = column && column.name;
      if (!listed) {
        table = null;
        m.set(holder, el("button", { type: "button", class: "btn small quiet", text: "List the codes of the column", onclick: () => { listed = true; draw(); } }));
        return;
      }
      table = codeTable(["Code", "In the file", arg.type === "levels" ? "Level" : "Meaning"], rowsFor(held, column), column, (row) => {
        const input = arg.options ? choose(arg.options, row.value && row.value.meaning, "not mapped") : text(row.value && row.value.meaning, { placeholder: arg.type === "levels" ? "level" : "name in the model" });
        input.setAttribute("aria-label", `${arg.label}: ${shownCode(row.code)}`);
        return { nodes: [input], read: () => input.value.trim() };
      }, { wait: column ? null : "Choose the column to list its codes." });
      const same = arg.type === "levels" && column ? el("button", { type: "button", class: "btn small quiet", text: "Use each code as its level", onclick: () => {
        for (const row of holder.querySelectorAll("tbody tr")) { const input = row.querySelector("input"); if (!input.value) input.value = row.cells[0].textContent; }
        holder.dispatchEvent(new Event("input", { bubbles: true }));
      } }) : null;
      m.set(holder, table.node, same);
    };
    draw();
    return { node: group(arg, false, holder), read, draw };
  }
  function missing(arg, value, ctx) {
    value = value || {};
    const policy = el("select", { "aria-label": arg.label }, [["", "say how"], ["forbidden", "every row has a value"], ["codes", "some codes mean a missing value"]].map(([key, label]) => el("option", { value: key, text: label })));
    policy.value = value.policy || "";
    const holder = el("div");
    let held = value.codes || [], table = null;
    const read = () => (table ? table.made.map((one) => ({ code: one.code(), meaning: one.read() })).filter((one) => one.meaning) : held);
    const draw = () => {
      held = read(); table = null;
      if (policy.value !== "codes") { m.set(holder); return; }
      const column = ctx.column(arg.of);
      const rows = held.map((one) => ({ code: one.code, count: null, value: one }));
      if (!rows.some((row) => row.code === BLANK)) rows.unshift({ code: BLANK, count: column ? column.blank : null });
      table = codeTable(["Code", "In the file", "State"], rows, null, (row) => {
        const input = text(row.value && row.value.meaning, { placeholder: "such as not_recorded", "aria-label": "State of " + shownCode(row.code) });
        return { nodes: [input], read: () => input.value.trim() };
      });
      m.set(holder, table.node);
    };
    policy.addEventListener("change", draw);
    draw();
    return { node: group(arg, false, policy, holder), read: () => ({ policy: policy.value, codes: policy.value === "codes" ? read() : [] }), draw };
  }
  function flag(arg, value, ctx) {
    const holder = el("div");
    let held = value || { true: [], false: [], blank: false }, table = null, blank = null;
    const read = () => (table ? { true: table.made.filter((one) => one.read() === "raised").map((one) => one.code()), false: table.made.filter((one) => one.read() === "not raised").map((one) => one.code()), blank: blank.checked } : held);
    const draw = () => {
      held = read();
      const column = ctx.column(arg.of);
      const declared = [...held.true.map((code) => ({ code, meaning: "raised" })), ...held.false.map((code) => ({ code, meaning: "not raised" }))];
      table = codeTable(["Code", "In the file", "Meaning"], rowsFor(declared, column), column, (row) => {
        const input = choose(["raised", "not raised"], row.value && row.value.meaning, "not mapped");
        input.setAttribute("aria-label", `${arg.label}: ${shownCode(row.code)}`);
        return { nodes: [input], read: () => input.value };
      }, { wait: column ? null : "Choose the column to list its codes." });
      blank = el("input", { type: "checkbox", checked: held.blank });
      m.set(holder, table.node, el("label", { class: "muted", style: "display: flex; gap: 8px; align-items: center" }, blank, "A blank cell is not raised" + (column ? ` (${column.blank} blank)` : "")));
    };
    draw();
    return { node: group(arg, false, holder), read, draw, write: (next) => { table = null; held = next; draw(); } };
  }
  function flags(arg, value, ctx) {
    const list = el("div"), items = [];
    const add = (one) => {
      const column = text(one && one.column, { list: ctx.columns, placeholder: "column", "aria-label": "Flag column" });
      const item = { column };
      item.flag = flag({ label: "Codes", required: true }, one, { columns: ctx.columns, column: () => ctx.named(column.value.trim()) });
      column.addEventListener("change", () => item.flag.draw());
      const node = el("div", { class: "entry" }, m.field("Column", column), item.flag.node,
        el("div", {}, el("button", { type: "button", class: "btn small quiet", text: "Remove this flag", onclick: () => { items.splice(items.indexOf(item), 1); node.remove(); list.dispatchEvent(new Event("input", { bubbles: true })); } })));
      items.push(item); list.append(node);
    };
    (value && value.length ? value : [null]).forEach(add);
    return { node: group(arg, false, list, el("button", { type: "button", class: "btn small quiet", text: "Another flag", onclick: () => add(null) })),
      read: () => items.map((item) => Object.assign({ column: item.column.value.trim() }, item.flag.read())) };
  }
  function conversions(arg, value, ctx) {
    const holder = el("div");
    let held = value || [], table = null;
    const read = () => (table ? table.made.map((one) => Object.assign({ code: one.code() }, one.read())).filter((one) => one.source) : held);
    const draw = () => {
      held = read();
      const column = ctx.column(arg.of);
      table = codeTable(["Code", "In the file", "Unit"], rowsFor(held, column), column, (row) => {
        const inputs = unitInputs(row.value, shownCode(row.code));
        return { nodes: [el("div", { class: "unit-pair" }, inputs.nodes)], read: inputs.read };
      }, { wait: column ? null : "Choose the column to list its codes." });
      m.set(holder, table.node);
    };
    draw();
    return { node: group(arg, false, holder), read, draw };
  }
  function pairs(arg, value) {
    const list = el("div", { class: "df-body" }), items = [];
    const add = (one) => {
      const code = text(one && one.code, { placeholder: "id", "aria-label": "Id" }), meaning = text(one && one.meaning, { placeholder: "description", "aria-label": "Description" });
      items.push({ code, meaning }); list.append(el("div", { class: "unit-pair" }, code, meaning));
    };
    (value && value.length ? value : [null]).forEach(add);
    return { node: group(arg, false, list, el("button", { type: "button", class: "btn small quiet", text: "Another", onclick: () => add(null) })),
      read: () => items.map((item) => ({ code: item.code.value.trim(), meaning: item.meaning.value.trim() })).filter((item) => item.code) };
  }

  // ---- what a part says in one line ----
  function said(arg, value) {
    if (value === undefined || value === null) return "";
    if (arg.type === "codes" || arg.type === "levels" || arg.type === "pairs") return value.map((one) => (one.code === one.meaning ? shownCode(one.code) : `${shownCode(one.code)} = ${one.meaning}`)).join(", ");
    if (arg.type === "missing") return value.policy === "forbidden" ? "no missing values" : "missing: " + value.codes.map((one) => shownCode(one.code)).join(", ");
    if (arg.type === "flag") return `${value.true.map(shownCode).join(", ")} raised, ${value.false.map(shownCode).join(", ")} not`;
    if (arg.type === "flags") return value.map((one) => one.column).join(", ");
    if (arg.type === "unit") return value.source === value.canonical ? value.source : `${value.source} to ${value.canonical}`;
    if (arg.type === "conversions") return value.map((one) => `${one.source} to ${one.canonical}`).join(", ");
    if (Array.isArray(value)) return value.map(shownCode).join(", ");
    return String(value);
  }
  function summary(part) {
    if (!part.entries.length) return "";
    if (part.many) return part.entries.map((one) => one.entry).join(", ");
    return part.args.map((arg) => [arg, said(arg, part.entries[0].values[arg.name])]).filter(([, value]) => value)
      .map(([arg, value]) => (["column", "flag", "unit"].includes(arg.type) ? arg.label + ": " + value : value)).join(" · ");
  }

  // ---- the form ----
  async function addData(project, view) {
    const S = { kind: "data-binding", state: null, texts: {}, touched: {}, serial: 0, dirty: null, open: new Set(["columns"]), preview: null, broken: false };
    const list = "data-columns-" + Math.random().toString(36).slice(2);
    const source = el("select", {}), file = el("input", { type: "file", accept: ".csv,text/csv" });
    const profile = el("input", { type: "file", accept: ".json,application/json" });
    const name = el("input", { type: "text", placeholder: "study", pattern: "[A-Za-z0-9][A-Za-z0-9._\\-]*", autocomplete: "off", required: true });
    const rows = el("div", { class: "table-wrap df-preview" }), columns = el("div"), open = el("div", { role: "status" }), suggestions = el("div");
    const guide = el("div", { class: "guide" }), records = el("div", { "aria-live": "polite" }), code = el("pre", { class: "code", hidden: true });
    const status = el("div", { role: "status" }), options = el("datalist", { id: list });
    const seg = el("div", { class: "seg", role: "group", "aria-label": "What the CSV file is" }, KINDS.map(([key, label]) => el("button", { type: "button", text: label, "data-kind": key, onclick: () => swap(key) })));
    const fail = (node, error) => m.set(node, el("div", { class: "notice bad", role: "alert", text: error.message }));
    const document_ = () => S.texts[S.kind];
    const ask = (path, body) => api(path, Object.assign({ source: source.value, kind: S.kind }, body));

    const box = m.requestBox({ title: "The whole document", text: "", lazy: true, source: () => source.value, onChange: (next) => {
      S.texts[S.kind] = next; S.touched[S.kind] = true;
      clearTimeout(S.timer); S.timer = setTimeout(reread, 500);
    } });
    const whole = el("details", { class: "df-request" }, el("summary", { text: "The whole document, as a form or JSON" }), box.node);
    whole.addEventListener("toggle", () => { if (whole.open) box.open(); });

    const held = () => m.set(status, S.dirty ? el("p", { class: "hint", text: `Apply or undo the changes in “${S.dirty.title}” first. The form and the JSON below wait for it.` }) : null);
    function lock(part) { S.dirty = part; box.node.inert = Boolean(part); for (const one of tools.querySelectorAll("button")) one.disabled = Boolean(part) || (S.broken && one.dataset.always === undefined); held(); }

    // ---- the columns of the file ----
    function drawFile() {
      const state = S.state;
      m.set(options, state.columns.map((column) => el("option", { value: column.name, text: column.uses.length ? "used as " + column.uses.join(", ") : column.state })));
      m.set(columns, el("details", { class: "df-request" }, el("summary", { text: `Columns: ${["matched", "ambiguous", "unmapped", "unused"].map((key) => [key, state.columns.filter((column) => column.state === key).length]).filter(([, count]) => count).map(([key, count]) => `${count} ${key}`).join(", ")}` }),
        el("div", { class: "table-wrap df-preview" }, el("table", {}, el("thead", {}, el("tr", {}, ["Column", "State", "Used as", "Values in the file", "Blank", "Changes within"].map((head) => el("th", { scope: "col", text: head })))),
          el("tbody", {}, state.columns.map((column) => el("tr", {}, el("td", { class: "mono", text: column.name }), el("td", {}, el("span", { class: "column-state " + column.state, text: column.state })),
            el("td", { text: column.uses.join(", ") || (column.role ? "could be " + column.role : "") }),
            el("td", { class: "mono", title: column.note || "", text: column.values.slice(0, 5).map((one) => `${one.value} (${one.rows})`).join(", ") + (column.distinct > 5 ? ` and ${column.distinct - 5} more` : "") }),
            el("td", { text: String(column.blank) }),
            el("td", { text: column.changes === null || column.changes === undefined ? "" : `${column.changes} of ${column.subjects} participants` })))))))) ;
      m.set(suggestions, state.suggestions.length ? el("div", { class: "df-add" }, el("span", { class: "muted", text: "Columns that could fill a role:" }),
        state.suggestions.map((one) => el("button", { type: "button", class: "btn small quiet", title: one.conflict || "", text: `${one.column} as ${one.role}`, onclick: () => {
          const part = state.parts.find((entry) => entry.key === "columns");
          if (part.args.some((arg) => arg.name === one.role)) write(part, null, Object.assign({}, part.entries.length ? part.entries[0].values : {}, { [one.role]: one.column }));
          else { const other = state.parts.find((entry) => entry.args.some((arg) => arg.name === "column") && entry.key === ({ observation_unit: "observation_units", ss: "steady_state", cens_direction: "censoring" }[one.role] || one.role)); if (other) { S.open.add(other.key); drawGuide({ [other.key]: { column: one.column } }); } }
        } }))) : null);
      const unmapped = state.codes.filter((row) => row.meaning === null || row.meaning === undefined);
      m.set(open,
        state.lost.length ? el("div", { class: "notice bad", text: `This file has no column named ${state.lost.join(", ")}. Choose another for it, or choose another file.` }) : null,
        unmapped.length ? el("div", { class: "notice bad", text: "Codes without a meaning: " + unmapped.map((row) => `${shownCode(row.code)} in ${row.column} (${row.rows} ${row.rows === 1 ? "row" : "rows"})`).join(", ") + "." }) : null,
        state.open.length ? el("div", {}, el("p", { class: "muted", text: "Still to declare:" }), el("ul", {}, state.open.map((one) => el("li", { text: one.text })))) : el("p", { class: "muted", text: "Every part that is always needed is declared. Preview the records to see what MANTRA makes of the file." }));
      code.hidden = !S.showCode || !state.code; code.textContent = state.code || "";
    }

    // ---- the parts ----
    function drawGuide(preset) {
      const state = S.state;
      m.set(guide, state.parts.map((part) => {
        const body = el("div", { class: "part-body" }), isOpen = S.open.has(part.key);
        const node = el("details", { class: "part", "data-part": part.key, open: isOpen }, el("summary", {}, el("b", { text: part.title }), el("span", { class: "said", text: summary(part) }), part.needed ? el("span", { class: "needed", text: "to declare" }) : null), body);
        let drawn = false;
        const draw = () => {
          if (drawn) return;
          drawn = true;
          body.append(el("p", { class: "hint", text: part.about }));
          if (part.locked) { body.append(el("div", { class: "notice", text: part.locked })); return; }
          if (!part.many) { body.append(editor(part, part.entries[0] || null, preset && preset[part.key])); return; }
          for (const entry of part.entries) body.append(editor(part, entry));
          const another = el("button", { type: "button", class: "btn small quiet", text: part.entries.length ? "Another" : "Add one", onclick: () => { another.before(editor(part, null)); another.hidden = true; } });
          body.append(another);
        };
        node.addEventListener("toggle", () => { if (node.open) { S.open.add(part.key); draw(); } else S.open.delete(part.key); });
        if (isOpen) draw();
        return node;
      }));
    }
    function editor(part, entry, preset) {
      const values = Object.assign({}, entry ? entry.values : {}, preset), made = {};
      const columnsPart = S.state.parts.find((one) => one.key === "columns");
      const named = (wanted) => S.state.columns.find((column) => column.name === wanted);
      const ctx = { columns: list, named,
        column: (of) => {
          if (!of) return null;
          if (of.startsWith("@")) return named(columnsPart && columnsPart.entries.length ? columnsPart.entries[0].values[of.slice(1)] : null);
          return named(made[of] ? made[of].read() : values[of]);
        },
        recode: () => { for (const one of Object.values(made)) if (one.draw) one.draw(); } };
      const grid = el("div", { class: "df-grid" }), message = el("div", { class: "bad-text", role: "alert" });
      for (const arg of part.args) { made[arg.name] = control(arg, values[arg.name], ctx); grid.append(made[arg.name].node); }
      const apply = el("button", { type: "button", class: "btn small", text: "Apply", disabled: !preset });
      const undo = el("button", { type: "button", class: "btn small quiet", text: "Undo", hidden: !preset, onclick: () => { lock(null); drawGuide(); } });
      const remove = entry && part.key !== "columns" ? el("button", { type: "button", class: "btn small quiet", text: "Remove", onclick: () => write(part, entry, null, message) }) : null;
      const changed = () => { if (S.dirty && S.dirty.node !== node) return; apply.disabled = false; undo.hidden = false; lock({ title: part.title, node }); };
      apply.onclick = () => write(part, entry, Object.fromEntries(Object.entries(made).map(([key, one]) => [key, one.read()])), message);
      const flagsCopy = part.key === "flags" ? el("button", { type: "button", class: "btn small quiet", text: "Copy the missing flag's codes to the censoring flag", onclick: () => { made.cens.write(made.mdv.read()); changed(); } }) : null;
      const node = el("div", { class: part.many ? "entry" : "part-form" }, grid, el("div", { class: "actions" }, apply, undo, remove, flagsCopy), message);
      // Changes wait for each other: a part is applied or undone before another is begun.
      node.addEventListener("input", changed); node.addEventListener("change", changed);
      node.addEventListener("keydown", (event) => { if (event.key === "Enter" && event.target.tagName === "INPUT") { event.preventDefault(); if (!apply.disabled) apply.click(); } });
      node.addEventListener("focusin", () => { if (S.dirty && S.dirty.node !== node) { message.textContent = `Apply or undo the changes in “${S.dirty.title}” first.`; for (const input of node.querySelectorAll("input, select")) input.disabled = true; } });
      if (preset) queueMicrotask(changed);
      return node;
    }

    // ---- asking the server ----
    function take(state, loaded) {
      S.state = state; S.texts[S.kind] = state.document; S.preview = null; S.broken = false;
      guide.inert = false; m.set(records); lock(null);
      drawFile(); drawGuide();
      if (loaded) { box.load(state.document); if (whole.open) box.open(); }
    }
    async function write(part, entry, values, message) {
      const mine = ++S.serial;
      try {
        const state = await ask("data/guide", { text: document_(), edit: JSON.stringify({ part: part.key, entry: entry && entry.entry, values: values || undefined, remove: values ? undefined : true }) });
        if (mine !== S.serial) return;
        S.touched[S.kind] = true; take(state, true);
      } catch (error) { if (message) message.textContent = error.message; else fail(status, error); }
    }
    // The document as the form or the JSON left it.
    async function reread() {
      const mine = ++S.serial;
      try { const state = await ask("data/guide", { text: document_() }); if (mine === S.serial) take(state, false); }
      catch (error) {
        if (mine !== S.serial) return;
        S.broken = true; guide.inert = true; m.set(records); lock(null);
        fail(status, new Error(error.message + " The parts above wait until the document reads again, so that nothing in it is lost."));
      }
    }
    async function start() {
      const mine = ++S.serial;
      if (!source.value) { m.set(rows, el("p", { class: "empty", text: "Choose a CSV file, or send one from this computer." })); return; }
      m.set(rows, el("div", { class: "skel" }));
      try {
        const begun = await ask("data/start", {});
        if (mine !== S.serial) return;
        m.set(rows, el("table", {}, el("thead", {}, el("tr", {}, begun.preview.columns.map((column) => el("th", { scope: "col", class: "mono", text: column })))),
          el("tbody", {}, begun.preview.rows.map((row) => el("tr", {}, row.map((cell) => el("td", { class: "mono", text: cell })))))));
        // The name follows the file until one is written.
        if (!name.value || name.value === S.named) name.value = S.named = begun.name;
        // A document that was worked on stays, to be seen against the new file.
        if (S.touched[S.kind]) { await show(S.texts[S.kind]); return; }
        take(begun, true);
      } catch (error) { if (mine === S.serial) fail(rows, error); }
    }
    async function show(next) {
      const mine = ++S.serial;
      const state = await ask("data/guide", { text: next });
      if (mine === S.serial) take(state, true);
    }
    function swap(kind) {
      if (kind === S.kind || S.dirty) { held(); return; }
      // Neither document says what the other does: each is kept apart.
      S.kind = kind; S.open = new Set(kind === "data-binding" ? ["columns"] : ["mantra_adppk"]);
      press(); start();
    }
    const press = () => { for (const button of seg.children) button.setAttribute("aria-pressed", String(button.dataset.kind === S.kind)); };

    source.onchange = start;
    file.onchange = async () => {
      const chosen = file.files[0];
      if (!chosen) return;
      try {
        const sent = await api("data", { name: chosen.name, text: await chosen.text() });
        fill((await api("data")).sources);
        source.value = sent.id; name.value = "";
        start();
      } catch (error) { fail(rows, error); }
    };
    profile.onchange = async () => {
      const chosen = profile.files[0];
      if (!chosen) return;
      try {
        const next = await chosen.text();
        let version = null;
        try { version = JSON.parse(next).schema_version; } catch (error) { throw new Error("This file is not JSON."); }
        if (!SCHEMAS[version]) throw new Error("This file is neither a binding profile nor an ADPPK request.");
        S.kind = SCHEMAS[version]; press();
        S.texts[S.kind] = next; S.touched[S.kind] = true;
        await show(next);
      } catch (error) { fail(status, error); }
      profile.value = "";
    };
    const fill = (sources) => m.set(source, sources.length ? null : el("option", { value: "", text: "no CSV file in the workspace" }),
      sources.map((entry) => el("option", { value: entry.id, text: entry.name + " · " + m.bytes(entry.size) + (entry.kind === "sent" ? " · from this computer" : "") })));

    // ---- the records, the files and the code ----
    const stateSaid = (states) => Object.entries(states || {}).map(([state, count]) => `${count} ${state.replace(/_/g, " ")}`).join(", ");
    const assessed = (assessment) => (assessment ? el("p", {}, `Supported ADPPK layout: ${assessment.supported_profile}. Binding: ${assessment.semantic_binding}. Conformance to ADaM: ${String(assessment.adam_conformance).replace(/_/g, " ")}.`) : null);
    async function preview(button) {
      button.disabled = true; m.set(records, el("div", { class: "skel" }));
      const mine = S.serial;
      try {
        const done = await ask("data/preview", { text: document_() });
        if (mine !== S.serial) return;
        S.preview = done;
        const units = done.units || {}, heads = [["source_row", "Row"], ["subject", "Participant"], ["time", "Time", units.time], ["order", "Order"], ["state", "Record"], ["id", "Name"], ["endpoint", "Endpoint"],
          ["value", "Value"], ["level", "Level"], ["lloq", "Lower limit", units.concentration], ["uloq", "Upper limit", units.concentration], ["amount", "Amount", units.amount], ["rate", "Rate", units.rate], ["duration", "Duration", units.time], ["route", "Route"], ["tags", "Dose tags"], ["reason", "Reason"]]
          .filter(([key]) => done.records.some((row) => row[key] !== null && row[key] !== undefined));
        const cell = (row, key) => (row[key] === null || row[key] === undefined ? "" : typeof row[key] === "number" ? String(Number(row[key].toPrecision(6))) : String(row[key]).replace(key === "state" ? /_/g : /$^/, " "));
        m.set(records, el("p", {}, `${done.source_rows} rows give ${done.total} records: ${stateSaid(done.states)}.` + (done.total > done.records.length ? ` The first ${done.records.length} are shown.` : "")), assessed(done.assessment),
          el("div", { class: "table-wrap df-preview records" }, el("table", {}, el("thead", {}, el("tr", {}, heads.map(([, label, given]) => el("th", { scope: "col", text: label + (given ? ` (${given})` : "") })))),
            el("tbody", {}, done.records.map((row) => el("tr", {}, heads.map(([key]) => el("td", { class: typeof row[key] === "number" ? "df-num" : null, text: cell(row, key) }))))))),
          S.kind === "adppk-import" ? el("p", { class: "hint", text: "The resolved profile is for the normalized table's columns. For a new cut of the ADPPK table, use the request again." }) : null,
          el("div", { class: "df-add" }, el("span", { class: "muted", text: "Files of this preview:" }), done.files.map((one) => el("button", { type: "button", class: "btn small quiet", text: one, onclick: async () => {
            try { save(one, (await api(`data/result/${encodeURIComponent(done.id)}/${encodeURIComponent(one)}`)).text); } catch (error) { fail(records, error); }
          } }))));
      } catch (error) { if (mine === S.serial) m.set(records, el("div", { class: "notice bad", role: "alert", style: "white-space: pre-line", text: error.message })); }
      finally { button.disabled = Boolean(S.dirty); }
    }
    const showing = el("button", { type: "button", class: "btn small", text: "Preview records", onclick: () => preview(showing) });
    const copying = el("button", { type: "button", class: "btn small quiet", text: "Copy R", onclick: () => {
      S.showCode = true;
      if (!S.state || !S.state.code) { fail(status, new Error("There is no R to copy until the document names only columns of this file.")); return; }
      code.hidden = false; code.textContent = S.state.code; copy(S.state.code, copying);
    } });
    const download = el("button", { type: "button", class: "btn small quiet", text: "Download", "data-always": "", onclick: () => save(S.kind === "adppk-import" ? "request.json" : "binding.json", document_()) });
    const tools = el("div", { class: "actions" }, showing, download, copying);

    press();
    m.form("Add data to " + project.name, "Say what the columns and the codes of a CSV file mean, look at the records MANTRA makes of it, and add them to the project with the file, the profile and the binding report.",
      el("div", { class: "df-request guide-form" }, options, seg, el("div", { class: "df-grid" }, m.field("CSV file", source, "The CSV files under the workspace."), m.field("Or from this computer", file, "Read by the browser and kept for this session."),
        m.field("Name of the data", name, "Runs name the data by this."), m.field("Start from a profile", profile, "A binding.json or an ADPPK request.json made before, to use or change for this file.")),
        el("h3", { class: "eyebrow", text: "First rows" }), rows, columns, suggestions, el("h3", { class: "eyebrow", text: "What the columns mean" }), guide, open, whole, status, tools, records, code),
      "Bind and add", async () => {
        if (S.dirty) throw new Error(`Apply or undo the changes in “${S.dirty.title}” first.`);
        const done = await api(`p/${project.id}/bind`, { source: source.value, kind: S.kind, binding: document_(), name: name.value });
        view.onChanged();
        return { message: `Added ${done.name}: ${done.subjects} subjects, ${done.source_rows} rows bound to ${done.records} records (${stateSaid(done.states)}).`, node: assessed(done.assessment), code: done.code };
      });
    try { fill((await api("data")).sources); start(); } catch (error) { fail(rows, error); }
  }

  m.addData = addData;
  m.files = { save, copy };
})(window.mantra);
