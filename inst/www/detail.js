// One model of a project: what it is and where it came from, its estimates, its figures with
// the plotset shelf, and the comparisons it stands in. Every value shown is one a MANTRA
// report holds.
"use strict";
(function (m) {
  const { el, api } = m;
  const KINDS = [
    ["Fixed effects", /^(structural|fixed_)/], ["Residual error", /^residual/],
    ["Random-effect variances", /^omega_variance/], ["Random-effect covariances", /^omega_covariance/],
    ["Between-occasion variances", /^pi_variance/], ["Between-occasion covariances", /^pi_covariance/],
    ["Between-period variances", /^rho_variance/], ["Between-period covariances", /^rho_covariance/],
  ];
  // The rows of a parameter table by kind. A kind with no heading of its own is headed by its
  // name, so every row the report has is shown.
  function byKind(rows) {
    const groups = KINDS.map(([label, pattern]) => [label, rows.filter((row) => pattern.test(row.kind || ""))]);
    const others = rows.filter((row) => !KINDS.some(([, pattern]) => pattern.test(row.kind || "")));
    for (const kind of new Set(others.map((row) => row.kind || ""))) groups.push([kind.replace(/_/g, " ") || "Other", others.filter((row) => (row.kind || "") === kind)]);
    return groups.filter(([, found]) => found.length);
  }

  function fail(node, error) {
    m.set(node, el("div", { class: "notice bad", role: "alert", text: error.message }));
  }
  function runLabel(project, attempt) {
    const run = project.runs.find((entry) => entry.attempt_id === attempt);
    if (!run) return attempt;
    // The model says which `fit …8a79` is meant; a run's own name needs only its command.
    const name = runName(project, run);
    return name + (name.startsWith(run.command) ? "" : " · " + run.command) + (run.model && run.model.label !== name ? " · " + run.model.label : "");
  }
  const runName = m.runName;
  function attemptsOf(model) { return new Set(model.runs.map((run) => run.attempt_id)); }
  function fitsOf(model) { return model.runs.filter((run) => typeof run.objective === "number"); }

  function hasReport(run, kind) { return (run.artifacts || []).includes(kind); }
  function projectFits(project) { return project.runs.filter((run) => typeof run.objective === "number"); }
  function tabsFor(project, model) {
    const uncertain = model.runs.some((run) => hasReport(run, "parameter_uncertainty_report"));
    const comparable = fitsOf(model).length && projectFits(project).length > 1;
    return [["overview", "Overview"], ["structure", "Model"], ["parameters", "Parameters"],
      uncertain && ["uncertainty", "Uncertainty"], ["figures", "Figures"], comparable && ["compare", "Compare"], ["dosing", "Design"]].filter(Boolean);
  }

  // ---- What the page asks MANTRA to write ----
  function nameField(placeholder) { return el("input", { type: "text", placeholder, pattern: "[A-Za-z0-9][A-Za-z0-9._\\-]*", autocomplete: "off" }); }
  // A data view in a choice: its name, how many subjects, and that it was drawn where it was.
  function viewLabel(entry) {
    return (entry.names[0] || entry.id.slice(0, 17)) + (entry.subjects ? ` · ${entry.subjects} subjects` : "") + (entry.origin === "generated" ? " · virtual population" : "");
  }
  const NEW_POPULATION = "new-population";
  const newPopulationOption = () => el("option", { value: NEW_POPULATION, text: "new population…" });
  // The project as it stands after something was added to it, for a form opened next.
  async function again(project, model) {
    const fresh = m.relate(await api("p/" + encodeURIComponent(project.id)));
    return [fresh, m.modelOf(fresh, model.id)];
  }
  // Events no data drive: arms, doses, samples and covariates, drawn by MANTRA from a request.
  // `then` is what the person was doing: it is offered again with the new population chosen.
  async function newPopulation(project, model, view, options) {
    const then = options && options.then;
    const name = nameField("virtual"); name.required = true;
    const from = el("select", {}, el("option", { value: "", text: "nothing" }), project.views.map((entry) => el("option", { value: entry.id, text: viewLabel(entry) })));
    let request = options && options.request, start = {};
    if (!request) {
      try { start = await api(`p/${project.id}/rev/${encodeURIComponent(model.id)}/population`); request = start.request; } catch (error) { request = ""; }
    }
    from.value = (options && options.resample) || start.resample_from || "";
    const box = m.requestBox({ title: "Population", key: "virtual-population-request", text: request, project: project.id, revision: model.id });
    const data = start.data && project.views.find((entry) => entry.id === start.data);
    m.form("Virtual population for " + model.label, "MANTRA draws the subjects from what is declared here: their doses, their samples, and a value of each covariate. The project keeps the events with this request and a report of what was drawn, as data any run can use.",
      el("div", { class: "df-request" }, el("div", { class: "df-grid" }, m.field("Name of the population", name, "Runs name the data by this."),
        m.field("Resample covariates from", from, "Used by covariates whose source is resampled: whole subjects of this data, drawn with replacement.")),
        data ? el("p", { class: "hint", text: `Started from ${viewLabel(data)}: its units, and its first subject's first dose and sampling times. Change what differs.` }) : null,
        el("p", { class: "hint", text: "A sample here is a time to predict at. A simulation gives it a simulated observation, which an envelope or a VPC draws, only where the sampling has a placeholder value; a placeholder is nobody's measurement, so never fit such data." }), box.node),
      "Draw the population", async () => {
        const task = await api(`p/${project.id}/population`, { revision: model.id, request: box.text(), name: name.value, resample: from.value });
        const done = await m.wait(task, () => {});
        view.onChanged();
        const open = async (action) => { const [fresh, same] = await again(project, model); action(fresh, same); };
        return { message: `Added ${done.name}: ${done.subjects} subjects, seed ${done.seed}.`, code: done.code,
          node: el("div", { class: "df-request" }, drawnTable(done),
            el("div", { class: "actions" }, el("button", { type: "button", class: "btn", text: then ? then.label : "Simulate on it",
              onclick: () => (then ? then.run(done.view) : open((fresh, same) => submitRun(fresh, same, view, { command: "simulate", view: done.view }))) }))) };
      });
  }
  // What was drawn of each covariate, over everybody and by arm: MANTRA's report, as a table.
  function drawnTable(done) {
    if (!done.covariates.length) return el("p", { class: "hint", text: "The population has no covariates." });
    const number = (value) => (value === undefined ? "" : m.significant(value, 3));
    return el("div", { class: "table-wrap" }, el("table", {},
      el("thead", {}, el("tr", {}, ["Covariate", "Arm", "Level", "Subjects", "Mean", "SD", "Minimum", "Median", "Maximum"].map((head, index) => el("th", { scope: "col", class: index > 2 ? "num" : null, text: head })))),
      el("tbody", {}, done.covariates.map((row) => el("tr", {}, el("th", { scope: "row", class: "name", text: row.covariate }), el("td", { text: row.arm || "all" }), el("td", { text: row.level || "" }),
        el("td", { class: "num", text: row.count === undefined ? row.values : row.count }), [row.mean, row.sd, row.minimum, row.median, row.maximum].map((value) => el("td", { class: "num", text: number(value) })))))));
  }
  // The request of a population the project holds, with what it drew.
  async function showPopulation(project, model, view, entry) {
    let kept;
    try { kept = await api(`p/${project.id}/view/${encodeURIComponent(entry.id)}/population`); } catch (error) { view.onChanged(null, error.message); return; }
    m.form(entry.names[0] || entry.id.slice(0, 17), `${kept.subjects} subjects and ${kept.records} records, drawn with seed ${kept.seed}.`,
      el("div", { class: "df-request" }, drawnTable(kept), el("details", {}, el("summary", { class: "muted", text: "The request it was drawn from" }), el("pre", { class: "code", text: kept.request }))),
      "Start another from it", async () => { await newPopulation(project, model, view, { request: kept.request }); return {}; });
  }
  function submitRun(project, model, view, preset) {
    const command = el("select", {}, (view.commands || ["fit"]).map((name) => el("option", { value: name, text: "mantra " + name })));
    const used = new Set(model.runs.filter((run) => run.execution_state !== "failed").map((run) => run.view_id));
    // The views this model's runs used come first, then those the project's runs use most.
    const uses = (entry) => (used.has(entry.id) ? 1000 : 0) + project.runs.filter((run) => run.view_id === entry.id).length;
    const views = [...project.views].sort((a, b) => uses(b) - uses(a));
    const data = el("select", {}, views.map((entry) => el("option", { value: entry.id,
      text: viewLabel(entry) + (used.has(entry.id) ? " · used by this model's runs" : uses(entry) ? ` · used by ${uses(entry)} runs` : "") })), newPopulationOption());
    if (preset && preset.view) data.value = preset.view;
    data.onchange = () => {
      if (data.value !== NEW_POPULATION) return;
      const doing = command.value, asking = requestField.hidden ? "" : request.text();
      newPopulation(project, model, view, { then: { label: "Go on with mantra " + doing, run: async (chosen) => { const [fresh, same] = await again(project, model); submitRun(fresh, same, view, { command: doing, request: asking, view: chosen }); } } });
    };
    const name = nameField("fit-" + model.label); name.required = true;
    const args = el("input", { type: "text", placeholder: "--max-iterations 50", autocomplete: "off" });
    // A simulation of the fitted model reads a fit of this model; without one it is run at the
    // model's own values.
    const fits = fitsOf(model);
    const from = el("select", {}, el("option", { value: "", text: "The model's own values" }),
      fits.map((run) => el("option", { value: run.attempt_id, text: "The estimates of " + runLabel(project, run.attempt_id) })));
    const fromHint = "A visual predictive check needs a simulation of the fit it checks.";
    const fromField = m.field("Parameter values", from, fromHint);
    // Over parameter uncertainty: a run of this model whose uncertainty report kept draws.
    let sources = [];
    const tell = () => {
      const hint = fromField.querySelector(".hint");
      const drawn = sources.find((source) => "pu:" + source.attempt === from.value);
      if (command.value === "uncertainty") hint.textContent = "The fit whose parameter uncertainty is computed. With --draws the report keeps draws a simulation can take.";
      else if (drawn) hint.textContent = `One replicate from each of the ${drawn.draws} draws: the parameters vary between replicates as the fit leaves them uncertain. The number of replicates is the number of draws.`;
      else if (!fits.length) hint.textContent = "This model has no fit: it is simulated at the values written in it.";
      else hint.textContent = fromHint + (fits.length && !sources.some((source) => source.draws > 0) ? " To simulate over parameter uncertainty, first submit mantra uncertainty on a fit with --draws." : "");
      if (drawn) args.value = args.value.replace(/--replicates(=|\s+)\S+\s*/, "").trim();
    };
    api(`p/${project.id}/rev/${encodeURIComponent(model.id)}/uncertainty-sources`).then((found) => {
      sources = found.sources;
      for (const source of sources.filter((entry) => entry.draws > 0)) {
        from.append(el("option", { value: "pu:" + source.attempt, hidden: command.value !== "simulate",
          text: `Parameter uncertainty of ${runLabel(project, source.attempt)} · ${source.draws} draws${source.qualified ? "" : " · not qualified"}` }));
      }
      tell();
    }, () => {});
    // The request document a command reads, as the form of its contract. Commands that cannot
    // run without one show it; for the others it is there to be opened.
    const request = m.requestBox({ title: "Request", text: (preset && preset.request) || "", lazy: true, project: project.id, revision: model.id });
    const requestField = el("details", { class: "df-request", ontoggle: (event) => { if (event.target.open) request.open(); } },
      el("summary", { class: "muted", text: "Request document" }), request.node,
      el("p", { class: "hint", text: "What this command is asked to do. MANTRA checks it as it is filled in; the step keeps its own copy." }));
    // What an event-time model's run can be told beside its data. Other models have none of it.
    const EVENT_FIELDS = {
      entry_law: ["Entry law", "not declared", "Whose random effects subjects with a delayed entry have: those of the subjects who entered, or of the population they survived from. MANTRA refuses such a subject without a law, and a law no subject needs."],
      follow_up_ends_at: ["Follow-up ends at", "no endpoint", "The endpoint whose event ends a subject's follow-up. Later records of the other endpoints are kept as excluded."],
    };
    const eventBox = el("div", { hidden: true });
    let eventOptions = [];
    const adaptEvents = () => {
      for (const option of eventOptions) {
        const taken = option.commands.includes(command.value);
        const fromFit = option.id === "entry_law" && command.value === "simulate" && from.value !== "";
        option.field.hidden = !taken;
        option.select.disabled = fromFit;
        if (!taken || fromFit) option.select.value = "";
        option.field.querySelector(".hint").textContent = fromFit ? "A simulation of a fit takes the law the fit was made under." : EVENT_FIELDS[option.id][2];
      }
      eventBox.hidden = !eventOptions.some((option) => !option.field.hidden);
    };
    api(`p/${project.id}/rev/${encodeURIComponent(model.id)}/run-options`).then((found) => {
      eventOptions = found.options.filter((option) => EVENT_FIELDS[option.id]).map((option) => {
        const [label, none, hint] = EVENT_FIELDS[option.id];
        const select = el("select", {}, el("option", { value: "", text: none }), option.choices.map((choice) => el("option", { value: choice, text: choice.replace(/_/g, " ") })));
        return { ...option, select, field: m.field(label, select, hint) };
      });
      m.set(eventBox, eventOptions.map((option) => option.field));
      adaptEvents();
    }, () => {});
    let asked = null, reads = new Set(["design-sampling", "screen-models", "fit-pipeline"]);
    m.documents().then((catalog) => { reads = new Set(catalog.contracts.flatMap((entry) => entry.consumers.filter((use) => use.argument === "request").map((use) => use.command))); adapt(); }, () => {});
    const adapt = () => {
      const simulate = command.value === "simulate";
      requestField.hidden = !reads.has(command.value);
      if (asked !== command.value) {
        // The request a form was opened with belongs to the command it was opened on.
        request.load(asked === null ? ((preset && preset.request) || "") : "", command.value);
        requestField.open = ["design-sampling", "screen-models", "fit-pipeline"].includes(command.value);
        if (requestField.open) request.open();
        asked = command.value;
      }
      const uncertain = command.value === "uncertainty";
      fromField.hidden = !(simulate || uncertain);
      fromField.firstChild.textContent = uncertain ? "Fit" : "Parameter values";
      for (const option of from.options) if (option.value.startsWith("pu:")) option.hidden = !simulate;
      if (!simulate && from.value.startsWith("pu:")) from.value = "";
      if ((simulate || uncertain) && fits.length && !from.dataset.touched) from.value = (fits.find((run) => run.selected_by.length) || fits[0]).attempt_id;
      if (simulate && !args.value) args.value = "--replicates 200 --seed 1";
      if (uncertain && (!args.value || args.value === "--replicates 200 --seed 1")) args.value = "--draws 200";
      tell();
      adaptEvents();
      name.placeholder = (simulate ? "sim-" : command.value + "-") + model.label;
    };
    from.onchange = () => { from.dataset.touched = "1"; tell(); adaptEvents(); };
    command.onchange = adapt;
    if (preset) command.value = preset.command || preset;
    adapt();
    m.form("Run " + model.label, "MANTRA writes a step for this model on a data view and runs it as a detached job under the project. It keeps running if this application is closed.",
      [m.field("Command", command), fromField, eventBox, requestField, m.field("Data view", data), m.field("Step name", name, "Letters, digits, dots, dashes and underscores."),
        m.field("Further arguments", args, "Passed to the command as written, split at spaces. Optional.")],
      "Submit", async () => {
        const done = await api(`p/${project.id}/submit`, { revision: model.id, view: data.value, command: command.value, name: name.value,
          args: [...eventOptions.filter((option) => option.select.value).flatMap((option) => [option.flag, option.select.value]), ...(args.value.trim() ? args.value.trim().split(/\s+/) : [])], fit: fromField.hidden || from.value.startsWith("pu:") ? "" : from.value,
          uncertainty: !fromField.hidden && from.value.startsWith("pu:") ? from.value.slice(3) : "", request: requestField.hidden || !requestField.open ? "" : request.text() });
        view.onChanged();
        return { message: "Submitted as " + done.receipt.attempt_id + ". It is listed under this model while it runs.", code: done.code };
      });
  }
  // Data for the project: a CSV of the workspace, or one from this computer, bound to MANTRA's
  // events by a binding profile and registered with the file, the profile and the report.
  async function addData(project, view) {
    const source = el("select", {});
    const file = el("input", { type: "file", accept: ".csv,text/csv" });
    const preview = el("div", { class: "table-wrap df-preview" });
    const name = nameField("study");
    name.required = true;
    const binding = m.requestBox({ title: "Binding profile", text: "", lazy: true, source: () => source.value });
    const fill = (sources) => m.set(source, sources.length ? null : el("option", { value: "", text: "no CSV file in the workspace" }),
      sources.map((entry) => el("option", { value: entry.id, text: entry.name + " · " + m.bytes(entry.size) + (entry.kind === "sent" ? " · from this computer" : "") })));
    const load = async () => {
      if (!source.value) { m.set(preview, el("p", { class: "empty", text: "Choose a CSV file, or send one from this computer." })); return; }
      m.set(preview, el("div", { class: "skel" }));
      try {
        const start = await api("data/start", { source: source.value });
        m.set(preview, el("table", {}, el("thead", {}, el("tr", {}, start.preview.columns.map((column) => el("th", { scope: "col", class: "mono", text: column })))),
          el("tbody", {}, start.preview.rows.map((row) => el("tr", {}, row.map((cell) => el("td", { class: "mono", text: cell })))))));
        if (!name.value) name.value = start.name;
        binding.load(start.binding);
        binding.open();
      } catch (error) { fail(preview, error); }
    };
    source.onchange = load;
    file.onchange = async () => {
      const chosen = file.files[0];
      if (!chosen) return;
      try {
        const sent = await api("data", { name: chosen.name, text: await chosen.text() });
        fill((await api("data")).sources);
        source.value = sent.id; name.value = "";
        load();
      } catch (error) { fail(preview, error); }
    };
    m.form("Add data to " + project.name, "MANTRA binds each row of a CSV to a dose, an observation, a covariate value or a reset, as a binding profile says, and the project keeps the events with the file, the profile and the binding report they came from.",
      el("div", { class: "df-request" }, el("div", { class: "df-grid" }, m.field("CSV file", source, "The CSV files under the workspace."), m.field("Or from this computer", file, "Read by the browser and kept for this session."),
        m.field("Name of the data", name, "Runs name the data by this.")),
        el("h3", { class: "eyebrow", text: "First rows" }), preview, binding.node,
        el("p", { class: "hint", text: "The profile is checked against the file as it is filled in: MANTRA binds it in memory and writes nothing." })),
      "Bind and add", async () => {
        const done = await api(`p/${project.id}/bind`, { source: source.value, binding: binding.text(), name: name.value });
        view.onChanged();
        const states = Object.entries(done.states || {}).map(([state, count]) => `${count} ${state.replace(/_/g, " ")}`).join(", ");
        return { message: `Added ${done.name}: ${done.subjects} subjects, ${done.source_rows} rows bound to ${done.records} records (${states}).`, code: done.code };
      });
    try { fill((await api("data")).sources); load(); } catch (error) { fail(preview, error); }
  }
  function keepEstimates(project, model, view) {
    const fits = fitsOf(model);
    const from = el("select", {}, fits.map((run) => el("option", { value: run.attempt_id, text: runLabel(project, run.attempt_id) + (run.converged === false ? " · not converged" : "") })));
    const name = nameField(model.label + "-fitted"), note = el("input", { type: "text", autocomplete: "off" });
    const allow = el("input", { type: "checkbox" });
    m.form("Keep a fit's estimates", "MANTRA makes this model again with the fit's estimates as its values. It has no runs of its own yet: it is where a next fit starts, or what to change next. A simulation at the estimates does not need it.",
      [m.field("Fit", from), m.field("Name", name, "A ref for the new model. Optional."), m.field("Note", note),
        el("label", { class: "muted", style: "display: flex; gap: 8px; align-items: center" }, allow, "Allow a fit that did not converge")],
      "Keep", async () => {
        const done = await api(`p/${project.id}/transfer`, { attempt: from.value, to: model.id, name: name.value, note: note.value, allow_unconverged: allow.checked });
        const id = typeof done.revision === "string" ? done.revision : done.revision.revision_id;
        view.onChanged(id);
        return { message: "Recorded " + String(id).slice(0, 16) + ".", code: done.code };
      });
  }
  async function derive(project, model, view) {
    let help = { examples: [] };
    try { help = await api(`p/${project.id}/transform`); } catch (error) { /* the form needs no examples */ }
    const examples = help.examples.filter((example, index, all) => all.findIndex((other) => other.json === example.json) === index);
    const name = nameField(model.label + "-2"), note = el("input", { type: "text", autocomplete: "off" });
    const box = m.requestBox({ title: "Changes", key: "transform-operations", text: '[{"kind": "set_initial"}]', project: project.id, revision: model.id });
    m.form("Change " + model.label, "MANTRA makes a new model with the changes and records what they were. It refuses a result that does not compile or that changes nothing. " + model.label + " stays as it is.",
      el("div", { class: "df-request" },
        el("div", { class: "df-grid" }, m.field("Name", name, "What the new model is called in the tree. Optional."), m.field("Note", note, "Why the change was made. Optional.")),
        el("h3", { class: "eyebrow", text: "Changes, applied in order" }),
        examples.length ? el("div", { class: "actions" }, el("span", { class: "muted", text: "Already made in this project:" }),
          examples.slice(0, 8).map((example) => el("button", { type: "button", class: "btn small", text: example.text, onclick: () => box.load("[" + example.json + "]") }))) : null,
        box.node),
      "Make the model", async () => {
        const done = await api(`p/${project.id}/transform`, { revision: model.id, operations: box.text(), name: name.value, note: note.value });
        view.onChanged(done.revision.revision_id);
        return { message: "Made " + (name.value || done.revision.revision_id.slice(0, 16)) + ". It is listed under " + model.label + ".", code: done.code };
      });
  }
  // An imported model with no recorded parent, given one by the person who knows it.
  function setParent(project, model, view) {
    const g = m.graph(project), below = new Set([model.id]), queue = [model.id];
    while (queue.length) for (const next of g.down.get(queue.pop()) || []) if (!below.has(next)) { below.add(next); queue.push(next); }
    const from = el("select", { required: true }, el("option", { value: "", text: "choose a model" }),
      project.models.filter((other) => !below.has(other.id)).map((other) => el("option", { value: other.id, text: other.label })));
    const note = el("input", { type: "text", autocomplete: "off", placeholder: "WT on CL and V, sex on CL" });
    m.form("Where " + model.label + " came from", "The project has no record of this, so what you say here is kept as your statement: the link is drawn dashed, and MANTRA records it as asserted. It cannot be taken back from the project.",
      [m.field("It was made from", from), m.field("What changed", note, "Shown beside the model in the tree. Optional.")],
      "Record", async () => {
        const done = await api(`p/${project.id}/parent`, { revision: model.id, parent: from.value, note: note.value });
        view.onChanged(done.revision);
        return { message: model.label + " is now listed under " + from.selectedOptions[0].text + ".", code: done.code };
      });
  }
  function newComparison(project, model, view) {
    const fits = projectFits(project), own = fitsOf(model)[0];
    const reference = el("select", {}, fits.map((run) => el("option", { value: run.attempt_id, selected: run === own, text: runLabel(project, run.attempt_id) })));
    const candidates = el("select", { multiple: true, required: true }, fits.map((run) => el("option", { value: run.attempt_id, text: runLabel(project, run.attempt_id) })));
    const others = () => { for (const option of candidates.options) { option.disabled = option.value === reference.value; if (option.disabled) option.selected = false; } };
    reference.onchange = others; others();
    const name = nameField("base-vs-" + model.label), note = el("input", { type: "text", autocomplete: "off" });
    m.form("Compare runs", "MANTRA checks whether the runs are commensurate (same data, same likelihood, same objective) before it ranks them, and records what it found.",
      [m.field("Reference", reference), m.field("Candidates", candidates, "Select one or more."), m.field("Name", name, "Optional."), m.field("Note", note)],
      "Compare", async () => {
        const done = await api(`p/${project.id}/compare`, { reference: reference.value, candidates: [...candidates.selectedOptions].map((option) => option.value), name: name.value, note: note.value });
        view.onChanged();
        return { message: "Recorded " + done.comparison.slice(0, 16) + ".", code: done.code };
      });
  }
  function decide(project, comparison, view) {
    const select = el("select", {}, el("option", { value: "", text: "None: the comparison is indeterminate" }),
      comparison.results.map((result) => { const run = project.runs.find((entry) => entry.attempt_id === result.attempt_id) || {};
        return el("option", { value: result.attempt_id, text: runLabel(project, result.attempt_id) + " · objective " + m.objective(result.objective) + (run.converged === false ? " · not converged" : "") }); }));
    const rationale = el("textarea", { required: true, style: "font-family: inherit; font-size: inherit; min-height: 5rem" });
    const criteria = el("input", { type: "text", autocomplete: "off" }), name = nameField("selected-model");
    const standing = project.decisions.filter((decision) => decision.comparison === comparison.id && !decision.superseded);
    const supersedes = el("select", {}, el("option", { value: "", text: "Nothing: this is a new decision" }),
      standing.map((decision) => el("option", { value: decision.id, text: (decision.names[0] || decision.id.slice(0, 16)) + " · " + decision.outcome.kind })));
    if (standing.length === 1) supersedes.value = standing[0].id;
    m.form("Record a decision", "A decision names the run selected on this comparison, or that none was, with the reasons. It is a record: a later decision can supersede it, nothing is deleted.",
      [m.field("Selected run", select), m.field("Rationale", rationale), m.field("Criteria", criteria, "Separate several with semicolons. Optional."),
        standing.length ? m.field("Supersedes", supersedes, "The decision this one replaces. The earlier one is kept and marked.") : null, m.field("Name", name, "Optional.")],
      "Record", async () => {
        const done = await api(`p/${project.id}/decide`, { comparison: comparison.id, rationale: rationale.value, select: select.value || null,
          criteria: criteria.value.split(";").map((text) => text.trim()).filter(Boolean), name: name.value, supersedes: supersedes.value });
        view.onChanged();
        return { message: "Recorded " + done.decision.slice(0, 16) + ".", code: done.code };
      });
  }

  // A link to a model, or to a run of one.
  function opener(project, view) {
    return (model, run) => el("a", { href: "#", text: run ? runName(project, run) : model.label,
      onclick: (event) => { event.preventDefault(); view.onSelect(model, run && run.attempt_id); } });
  }

  // ---- Model ----
  function overview(panel, project, model, view) {
    const g = m.graph(project);
    const open = opener(project, view);
    const made = [...(g.down.get(model.id) || [])].map((id) => g.byId.get(id));
    const decisions = project.decisions.filter((decision) => !decision.superseded && decision.outcome && attemptsOf(model).has(decision.outcome.attempt_id));
    const fact = (label, value) => el("div", {}, el("dt", { text: label }), el("dd", {}, value));
    const jobs = (view.jobs || []).filter((job) => job.state === "running" || job.state === "queued" || job.state === "cancelling");
    const act = (label, does, run, quiet) => el("div", {}, el("button", { type: "button", class: "btn" + (quiet ? " quiet" : ""), disabled: !view.writable, text: label, onclick: run }), el("p", { class: "hint", text: does }));
    const fitted = fitsOf(model).length > 0;
    m.set(panel,
      view.flash ? el("div", { class: "notice", role: "status", text: view.flash }) : null,
      el("p", { class: "origin" }, m.sentence(project, model, open)),
      el("div", { class: "explain" },
        act("Run", "Fit, simulate or evaluate this model on data. The run is listed under the model.", () => submitRun(project, model, view)),
        act("Simulate", fitted ? "At a fit's estimates, listed under that fit, or at the model's own values." : "At the values written in the model.", () => submitRun(project, model, view, "simulate")),
        act("Change this model", "Makes a new model beside this one: a branch of the tree. This one stays as it is.", () => derive(project, model, view)),
        fitted ? act("Keep a fit's estimates", "Makes this model again with the estimates as its values, listed under the fit: where a next fit or a change can start.", () => keepEstimates(project, model, view)) : null,
        fitted && projectFits(project).length > 1 ? act("Compare runs", "Checks that fits can be compared, then ranks them. A decision is recorded on a comparison.", () => newComparison(project, model, view), true) : null,
        model.imported && project.models.length > 1 ? act("Set parent", "Says which model this imported one was made from, so it takes its place in the tree.", () => setParent(project, model, view)) : null,
        act("Add data", "A CSV, for this project's runs to use.", () => addData(project, view), true),
        act("Virtual population", "Subjects, doses, samples and covariates drawn from what you declare, to simulate on without data.", () => newPopulation(project, model, view), true)),
      jobs.length ? el("div", { class: "jobs", role: "status" }, jobs.map((job) => el("div", { class: "job" },
        el("span", { class: "dot fit", "aria-hidden": "true" }), el("b", { text: job.id }),
        el("span", { class: "muted", text: job.state + (job.last ? " · " + job.last : "") + (job.elapsed ? " · " + job.elapsed : "") }), el("span", { class: "spacer" }),
        el("button", { type: "button", class: "btn small", text: "Cancel", onclick: () => view.onCancel(job.id) })))) : null,
      decisions.map((decision) => el("div", { class: "block fit" },
        el("div", { class: "bar2" }, el("span", { class: "chip fit", text: decision.outcome.kind }),
          el("b", { text: "Decision " + (decision.names[0] || "") }), el("span", { class: "muted", text: (decision.recorded_at || "").slice(0, 10) })),
        el("div", { style: "margin-top: 6px", text: decision.rationale }),
        (decision.criteria || []).map((criterion) => el("div", { class: "muted", text: criterion })))),
      el("div", { class: "split" },
        el("div", { class: "main table-wrap" }, model.runs.length ? el("table", {},
          el("thead", {}, el("tr", {}, ["Run", "Command", "Read", "State", "Objective", "Warnings"].map((head, index) => el("th", { scope: "col", class: index > 3 ? "num" : null, text: head })))),
          el("tbody", {}, model.runs.map((run) => el("tr", { class: run.attempt_id === view.run ? "is-run" : null },
            el("th", { scope: "row", class: "name", title: run.attempt_id, text: runName(project, run) }),
            el("td", { class: "mono", text: "mantra " + run.command }),
            el("td", {}, (() => { const from = run.reads && m.runOf(project, run.reads.attempt); return from && from.model ? open(from.model, from) : ""; })()),
            el("td", {}, el("span", { class: "chip" + (run.execution_state === "completed" ? " sea" : ""), text: run.execution_state }),
              run.converged === false ? [" ", el("span", { class: "chip", text: "not converged" })] : null),
            el("td", { class: "num" }, typeof run.objective === "number" ? el("span", { class: run.selected_by.length ? "fitv" : null, text: m.objective(run.objective) }) : ""),
            el("td", { class: "num", text: run.warnings_count || "" }))).concat(
            model.runs.map((run) => { const job = (view.jobs || []).find((other) => other.id === run.attempt_id && other.message);
              return job ? el("tr", {}, el("td", { colspan: "6", class: "bad-text", text: run.attempt_id + ": " + job.message })) : null; }).filter(Boolean)))) : el("p", { class: "empty", text: "This model has no run yet." })),
        el("div", { class: "side" }, el("dl", { class: "facts" },
          fact("Model", model.model_id), fact("Origin", (model.origin || "").replace(/_/g, " ") + " · " + (model.capture || "unknown")),
          made.length ? fact("Made from it", made.flatMap((other, index) => (index ? [", ", open(other)] : [open(other)]))) : null,
          project.views.length ? fact("Data of the project", el("div", {}, project.views.map((entry) => el("div", {}, entry.origin === "generated"
            ? el("a", { href: "#", title: "What was drawn, and the request it was drawn from", text: viewLabel(entry), onclick: (event) => { event.preventDefault(); showPopulation(project, model, view, entry); } })
            : viewLabel(entry) + (entry.origin === "bound" ? " · from a CSV" : ""))))) : null,
          model.note ? fact("Note", model.note) : null, fact("Recorded", (model.recorded_at || "").replace("T", " ").replace("Z", "")),
          fact(model.revisions.length > 1 ? "Revisions, all the same model" : "Revision", el("span", { class: "mono" }, model.revisions.map((id) => el("div", { text: id.slice(0, 16) }))))))));
  }

  // ---- Model structure ----
  async function structure(panel, project, model) {
    m.set(panel, el("div", { class: "skel", style: "min-height: 14rem" }));
    try {
      const data = await api(`p/${project.id}/rev/${encodeURIComponent(model.id)}/model`);
      const fact = (label, value) => (value === null || value === undefined || value === "" ? null : el("div", {}, el("dt", { text: label }), el("dd", {}, value)));
      const inspection = data.inspection || {};
      const table = (title, heads, rows) => rows.length ? [el("h2", { class: "eyebrow", text: title }), el("div", { class: "table-wrap" }, el("table", {},
        el("thead", {}, el("tr", {}, heads.map((head) => el("th", { scope: "col", text: head })))),
        el("tbody", {}, rows.map((row) => el("tr", {}, row.map((cell, index) => index ? el("td", { text: cell === null || cell === undefined ? "" : String(cell) }) : el("th", { scope: "row", class: "name", text: cell })))))))] : null;
      m.set(panel,
        el("dl", { class: "facts" },
          fact("Model", data.id), fact("Schema", el("span", { class: "mono", text: data.schema_version })),
          fact("Structure", (data.components || []).map((component) => component.kind + (component.administration ? " (" + component.administration + ")" : "")).join("; ")),
          inspection.compiles === true || inspection.compiles === false ? fact("Compiles", el("span", { class: "chip " + (inspection.compiles ? "sea" : "bad"), text: inspection.compiles ? "yes" : "no" })) : null,
          fact("Compile error", inspection.compile_error),
          fact("Semantic hash", el("span", { class: "mono", text: inspection.semantic_hash || model.semantic_hash }))),
        table("Parameters", ["Parameter", "Initial value", "Unit", "Domain", "Role"], (data.parameters || []).map((row) => [row.id, m.significant(row.value, 4), row.unit, row.domain, row.role])),
        table("Random effects", ["Block", "Level", "Effects"], (data.random_effects || []).map((row) => [row.id, row.level, (row.effects || []).join(", ")])),
        table("Individual parameters", ["Parameter", "Unit"], (data.individual_parameters || []).map((row) => [row.id, row.unit])),
        table("Endpoints", ["Endpoint", "Component", "Prediction", "Likelihood"], (data.endpoints || []).map((row) => [row.id, row.component, row.prediction, row.likelihood])));
    } catch (error) { fail(panel, error); }
  }

  // ---- Uncertainty ----
  // Every number is the report's. The grid's tone is the correlation the report states; the
  // bars are its eigenvalues on a log scale between the smallest and largest it lists.
  async function uncertainty(panel, project, model, view) {
    const runs = model.runs.filter((run) => hasReport(run, "parameter_uncertainty_report"));
    const chosen = runs.find((run) => run.attempt_id === view.run) || runs.find((run) => run.selected_by.length) || runs[0];
    m.set(panel, el("div", { class: "skel", style: "min-height: 14rem" }));
    try {
      const data = await api(`p/${project.id}/run/${encodeURIComponent(chosen.attempt_id)}/uncertainty`);
      const q = data.qualification || {}, fit = q.fit || {}, spectrum = data.spectrum, correlation = data.correlation, provenance = data.provenance || {};
      const yes = (value, good, bad) => el("span", { class: "chip " + (value ? "sea" : "bad"), text: value ? good : bad });
      const fact = (label, value) => (value === null || value === undefined || value === "" ? null : el("div", {}, el("dt", { text: label }), el("dd", {}, value)));
      const reasons = [...(fit.failures || []), ...(fit.boundary_diagnostics || []), ...(data.diagnostics || [])].map((entry) => (typeof entry === "string" ? entry : entry.message || JSON.stringify(entry)));
      let bars = null;
      if (spectrum && spectrum.directions && spectrum.directions.length) {
        const sizes = spectrum.directions.map((direction) => Math.abs(Number(direction.eigenvalue))).filter((size) => size > 0);
        const low = Math.log10(Math.min(...sizes)), high = Math.log10(Math.max(...sizes));
        const width = (value) => { const size = Math.abs(Number(value)); return size > 0 && high > low ? 6 + 94 * (Math.log10(size) - low) / (high - low) : 100; };
        bars = el("div", { class: "spectrum" }, spectrum.directions.flatMap((direction) => [
          el("span", { class: "mono", text: m.significant(direction.eigenvalue, 4) }),
          el("div", { class: "track" }, el("div", { class: "fill" + (direction.sign === "positive" ? "" : " neg"), style: `width: ${width(direction.eigenvalue)}%` })),
          el("span", { class: "muted", text: direction.loadings.map((loading) => `${loading.parameter} ${m.significant(loading.value, 2)}`).join(" · ") })]));
      }
      let grid = null;
      if (correlation && correlation.matrix) {
        const names = correlation.parameters, n = names.length;
        const tone = (value) => { const r = Number(value); return `color-mix(in srgb, ${r < 0 ? "var(--info)" : "var(--accent)"} ${Math.round(Math.min(1, Math.abs(r)) * 78)}%, transparent)`; };
        grid = el("div", { class: "corr", role: "table", "aria-label": "Correlation of the estimates", style: `grid-template-columns: max-content repeat(${n}, minmax(1.6rem, 2.6rem))` },
          el("div", { class: "lab" }), names.map((name) => el("div", { class: "lab top" }, m.parameter(name, data.symbols))),
          correlation.matrix.flatMap((row, i) => [el("div", { class: "lab" }, m.parameter(names[i], data.symbols)),
            ...row.map((value, j) => el("div", { class: "cell", style: "background: " + tone(value), title: `${names[i]} × ${names[j]}: ${m.significant(value, 3)}`,
              text: i === j ? "" : Math.abs(Number(value)) >= 0.3 ? Number(value).toFixed(2).replace("0.", ".") : "" }))]));
      }
      m.set(panel,
        el("div", { class: "bar2" },
          runs.length > 1 ? el("select", { "aria-label": "Run", onchange: (event) => view.onRun(event.target.value) }, runs.map((run) => el("option", { value: run.attempt_id, selected: run === chosen, text: runLabel(project, run.attempt_id) }))) : el("span", { class: "muted", text: runLabel(project, chosen.attempt_id) }),
          yes(q.qualified, "qualified", "not qualified"), el("span", { class: "muted", text: "metric " + String(q.metric || (spectrum && spectrum.outcome) || "").replace(/_/g, " ") })),
        reasons.length ? el("div", { class: "notice" }, reasons.map((reason) => el("div", { text: reason }))) : null,
        el("div", { class: "split" },
          el("div", { class: "main" }, el("h2", { class: "eyebrow", text: "Spectrum of the " + ((spectrum && spectrum.operator) || "metric") }), bars || el("p", { class: "empty", text: "The report lists no spectrum." })),
          el("div", { class: "side" }, el("dl", { class: "facts" },
            fact("Converged", fit.converged === undefined ? null : yes(fit.converged, "yes", "no")),
            fact("Subjects evaluated", fit.total_subjects === undefined ? null : `${fit.evaluated_subjects} of ${fit.total_subjects}`),
            spectrum ? [fact("Positive · negative · zero", `${spectrum.positive} · ${spectrum.negative} · ${spectrum.numerically_zero}`),
              fact("Numerical rank", spectrum.numerical_rank), fact("Condition number", m.significant(spectrum.condition_number, 4)),
              fact("Ridge", m.significant(spectrum.effective_relative_ridge, 3) || "0")] : null,
            fact("Draws", q.draws === null || q.draws === undefined ? "none requested" : typeof q.draws === "object" ? JSON.stringify(q.draws) : String(q.draws))))),
        grid ? [el("div", { class: "bar2" }, el("h2", { class: "eyebrow", text: "Correlation of the estimates" }), el("span", { class: "spacer" }), m.symbolSwitch(view.onSymbols)), grid, el("p", { class: "muted", text: correlation.method })] : null,
        el("h2", { class: "eyebrow", text: "How it was computed" }),
        el("dl", { class: "facts" }, fact("Provider", provenance.provider), fact("Metric", provenance.metric && provenance.metric.kind), fact("Expectation", provenance.metric && provenance.metric.expectation),
          fact("Random effects", provenance.metric && provenance.metric.random_effect_treatment), fact("Chart", provenance.chart), fact("Covariance", provenance.covariance_approximation)),
        el("pre", { class: "code", text: data.code }));
    } catch (error) { fail(panel, error); }
  }

  // ---- Parameters ----
  // The values of a model that has no fit: those it was given from a fit, and those written in it.
  async function declared(panel, project, model, view) {
    m.set(panel, el("div", { class: "skel", style: "min-height: 14rem" }));
    try {
      const read = await api(`p/${project.id}/rev/${encodeURIComponent(model.id)}/model`);
      const written = read.parameters || [], symbols = read.symbols;
      const carried = model.carried, open = opener(project, view);
      const fit = carried && m.runOf(project, carried.attempt);
      const from = fit && fit.model ? open(fit.model, fit) : carried && carried.attempt;
      const taken = new Set(carried ? carried.parameters.map((entry) => entry.id) : []);
      const about = new Map(written.map((entry) => [entry.id, entry]));
      const rows = [...(carried ? carried.parameters.map((entry) => ({ id: entry.id, value: entry.value, source: "the fit" })) : []),
        ...written.filter((entry) => !taken.has(entry.id)).map((entry) => ({ id: entry.id, value: entry.value, source: "written in the model" }))];
      m.set(panel,
        el("div", { class: "notice" }, carried ? ["Values, not estimates of this model: they were taken from ", from, carried.converged === false ? ", which did not converge" : "", fit && fit.model ? [" of ", open(fit.model)] : "",
          ". Their uncertainty is that fit's. Run a fit of this model for estimates of its own."]
          : "Starting values: this model has not been fitted."),
        el("div", { class: "bar2" }, el("span", { class: "spacer" }), m.symbolSwitch(view.onSymbols)),
        el("div", { class: "table-wrap" }, el("table", {},
          el("thead", {}, el("tr", {}, el("th", { scope: "col", text: "Parameter" }), el("th", { scope: "col", class: "num", text: "Value" }), el("th", { scope: "col", text: "Unit" }), carried ? el("th", { scope: "col", text: "From" }) : null)),
          el("tbody", {}, rows.map((entry) => { const unit = (about.get(entry.id) || {}).unit;
            return el("tr", {}, el("th", { scope: "row", class: "name" }, m.parameter(entry.id, symbols)), el("td", { class: "num", text: m.significant(entry.value, view.digits) }),
              el("td", { class: "muted", text: unit && unit !== "1" ? unit : "" }), carried ? el("td", { class: "muted", text: entry.source }) : null); })))));
    } catch (error) { fail(panel, error); }
  }
  async function parameters(panel, project, model, view) {
    const fits = fitsOf(model);
    if (!fits.length) { declared(panel, project, model, view); return; }
    const chosen = fits.find((run) => run.attempt_id === view.run) || fits.find((run) => run.selected_by.length) || fits[0];
    m.set(panel, el("div", { class: "skel", style: "min-height: 14rem" }));
    try {
      const data = await api(`p/${project.id}/run/${encodeURIComponent(chosen.attempt_id)}/parameters`);
      const body = [];
      for (const [label, rows] of byKind(data.rows)) {
        body.push(el("tr", { class: "group" }, el("td", { text: label }), el("td"), el("td"), el("td"), el("td")));
        for (const row of rows) body.push(el("tr", {},
          el("th", { scope: "row", class: "name" }, m.parameter(row.parameter, data.symbols)),
          el("td", { class: "num fitv", text: m.significant(row.estimate, view.digits) }), el("td", { class: "muted", text: row.unit && row.unit !== "1" ? row.unit : "" }),
          el("td", { class: "num", text: m.significant(row.rse_percent, view.digits) }), el("td", { class: "num", text: m.significant(row.shrinkage_percent, view.digits) })));
      }
      m.set(panel, 
        el("div", { class: "bar2" },
          fits.length > 1 ? el("select", { "aria-label": "Fit", onchange: (event) => view.onRun(event.target.value) }, fits.map((run) => el("option", { value: run.attempt_id, selected: run === chosen, text: runLabel(project, run.attempt_id) }))) : el("span", { class: "muted", text: runLabel(project, chosen.attempt_id) }),
          el("span", { class: "muted" }, data.objective && data.objective.name ? data.objective.name + " " : "", el("span", { class: "fitv", text: m.objective(chosen.objective) }), chosen.converged === false ? " · not converged" : " · converged"),
          el("span", { class: "spacer" }),
          m.symbolSwitch(view.onSymbols),
          el("label", { class: "muted", for: "digits", text: "Digits" }),
          el("select", { id: "digits", onchange: (event) => view.onDigits(Number(event.target.value)) }, [2, 3, 4, 5].map((digits) => el("option", { value: digits, selected: digits === view.digits, text: digits })))),
        el("div", { class: "table-wrap" }, el("table", {},
          el("thead", {}, el("tr", {}, el("th", { scope: "col", text: "Parameter" }), el("th", { scope: "col", class: "num", text: "Estimate" }), el("th", { scope: "col", text: "Unit" }), el("th", { scope: "col", class: "num", text: "RSE %" }), el("th", { scope: "col", class: "num", text: "Shrinkage %" }))),
          el("tbody", {}, body))),
        data.uncertainty_unavailable ? el("div", { class: "notice", text: "This fit was kept without uncertainty." }) : null,
        el("pre", { class: "code", text: data.code + "\nmantra_table(fit" + (m.symbolsOn() ? ", symbols = TRUE" : "") + ")" }));
    } catch (error) { fail(panel, error); }
  }

  // ---- Figures ----
  function figureCard(project, figure, view) {
    const frame = el("button", { type: "button", class: "print wait", "aria-label": "Open figure " + figure.plot });
    const load = async () => {
      try {
        const file = await api(`p/${project.id}/figure/${encodeURIComponent(figure.id)}`);
        frame.classList.remove("wait");
        m.set(frame, el("img", { src: new URL(file.url, document.baseURI), alt: `${figure.title}: ${figure.plot}, drawn by MANTRA`, loading: "lazy" }));
        frame.onclick = () => lightbox(project, figure, file, view);
      } catch (error) { m.set(frame, el("span", { class: "muted", text: error.message })); }
    };
    load();
    return el("div", { class: "figure" }, frame,
      el("div", { class: "cap" }, el("b", { text: figure.plot }), el("span", { class: "chip" + (figure.lifecycle === "final" ? " fit" : figure.lifecycle === "reviewed" ? " sea" : ""), text: figure.lifecycle })),
      el("div", { class: "mono muted", text: figure.short_id + " · " + figure.builder }));
  }
  function lightbox(project, figure, file, view) {
    const dialog = document.getElementById("lightbox");
    const open = async (format) => {
      const other = await api(`p/${project.id}/figure/${encodeURIComponent(figure.id)}?format=${format}`);
      const anchor = el("a", { href: new URL(other.url, document.baseURI), download: `${figure.plot}.${format}` });
      document.body.append(anchor); anchor.click(); anchor.remove();
    };
    const next = { draft: "reviewed", reviewed: "final" }[figure.lifecycle];
    const note = el("div", { class: "muted", role: "status" });
    const forward = async () => {
      note.className = "muted"; note.textContent = "MANTRA is drawing it again as " + next + "…";
      try { const done = await api(`p/${project.id}/figure-status`, { figure: figure.id, to: next }); dialog.close(); view.onChanged(null, `${figure.plot} is now ${next}. ${done.code}`); }
      catch (error) { note.className = "bad-text"; note.textContent = error.message; }
    };
    // The figure's settings: its builder's options as MANTRA's command catalog has them, its
    // page and its text sizes and colours. Applying them draws the figure again; the new one
    // supersedes this one, which the project keeps.
    const editor = el("div", { class: "fig-edit", hidden: true });
    const recorded = new URL(file.url, document.baseURI);
    const picture = el("img", { src: recorded, alt: figure.title });
    const tag = el("span", { class: "chip", text: "Preview · not recorded", hidden: true });
    const back = el("button", { type: "button", class: "btn small", text: "Show the recorded figure", hidden: true });
    const edit = async () => {
      editor.hidden = !editor.hidden;
      if (editor.hidden || editor.dataset.drawn) return;
      editor.dataset.drawn = "1";
      m.set(editor, el("div", { class: "skel", style: "min-height: 6rem" }));
      let settings;
      try { settings = await api(`p/${project.id}/figure/${encodeURIComponent(figure.id)}/settings`); }
      catch (error) { m.set(editor, el("p", { class: "bad-text", text: error.message })); return; }
      const words = (text) => { const said = String(text).replace(/[-_]/g, " "); return said.charAt(0).toUpperCase() + said.slice(1); };
      const brief = (text) => String(text || "").replace(/`/g, "");
      const field = (label, control, hint) => el("label", { class: "field df-field" }, el("span", { class: "df-label", text: label }), control, hint ? el("span", { class: "hint", text: hint }) : null);
      const readers = {};
      const optionField = (option) => {
        if (option.type === "flag") {
          const box = el("input", { type: "checkbox" });
          box.checked = option.value === true;
          readers[option.id] = () => box.checked;
          return el("label", { class: "field df-field" }, el("span", { class: "df-label" }, box, " ", words(option.id)), option.help ? el("span", { class: "hint", text: brief(option.help) }) : null);
        }
        const given = [].concat(option.value === null || option.value === undefined || option.value === true ? [] : option.value).join("; ");
        let control;
        if (option.choices.length && !option.multiple) {
          control = el("select", {}, el("option", { value: "", text: option.default ? "default · " + option.default : "not set" }), option.choices.map((choice, i) => el("option", { value: choice, text: option.labels?.[i] ?? choice })));
          control.value = given;
          readers[option.id] = () => (control.value ? [control.value] : []);
        } else {
          control = el("input", { type: "text", autocomplete: "off", spellcheck: "false", inputmode: ["number", "integer"].includes(option.type) ? "decimal" : "text",
            placeholder: option.default ? "default · " + option.default : (option.multiple ? "several, separated by ;" : "not set") });
          control.value = given;
          readers[option.id] = () => control.value.split(";").map((part) => part.trim()).filter(Boolean);
        }
        return field(words(option.id), control, brief(option.help));
      };
      // Every control of the page and the theme reads as text, so what a person changed is
      // what differs from how the panel opened: only that is sent, and only that is changed.
      const controls = {};
      const hold = (key, read) => { controls[key] = read; };
      const pageField = (name, label, hint) => { const input = el("input", { type: "text", inputmode: "decimal", autocomplete: "off" }); input.value = settings.size[name]; hold("size." + name, () => input.value.trim()); return field(label, input, hint); };
      const themeField = (part, entry) => {
        const under = (settings.theme.effective[part] || {})[entry.name];
        const control = el("input", { type: "text", autocomplete: "off", spellcheck: "false", inputmode: part === "typography" ? "decimal" : "text", placeholder: under === undefined ? "the theme's" : "the theme's · " + under });
        const held = settings.theme[part][entry.name];
        control.value = held === undefined || held === null ? "" : held;
        hold(part + "." + entry.name, () => control.value.trim());
        return field(words(entry.name), control, brief(entry.description));
      };
      // What the figure keeps: each part of the theme that can be left out, as a checkbox,
      // and the fields its footer prints.
      const partName = (path) => words(path.replace(/\.visible$/, "").replace(/^major_grid$/, "grid lines"));
      const boxes = {};
      const keepField = (control) => {
        if (control.kind === "toggle") {
          const box = el("input", { type: "checkbox" });
          box.checked = control.value === true;
          boxes[control.path] = box;
          hold("show." + control.path, () => box.checked);
          return el("label", { class: "keep" }, box, el("span", { text: partName(control.path) }));
        }
        const select = el("select", {}, control.choices.map((choice) => el("option", { value: choice, text: words(choice) })));
        select.value = control.value;
        hold("show." + control.path, () => select.value);
        return el("label", { class: "keep" }, el("span", { text: partName(control.path) }), select);
      };
      const footerBoxes = settings.theme.footer_fields.map((name) => {
        const box = el("input", { type: "checkbox", value: name });
        box.checked = settings.theme.footer.includes(name);
        return el("label", { class: "keep" }, box, el("span", { text: words(name) }));
      });
      hold("footer", () => footerBoxes.map((label) => label.querySelector("input")).filter((box) => box.checked).map((box) => box.value).join(","));
      // The watermark: its text is the figure's status unless one is given here.
      const markField = (entry) => {
        const input = el("input", { type: "text", autocomplete: "off", spellcheck: "false", inputmode: entry.kind === "number" ? "decimal" : "text",
          placeholder: entry.kind === "text" ? "by status · DRAFT, REVIEWED, none when final" : "" });
        input.value = entry.value === undefined || entry.value === null ? "" : entry.value;
        hold("watermark." + entry.name, () => input.value.trim());
        // A mark given a text is one a person wants drawn.
        if (entry.kind === "text") input.addEventListener("input", () => { const box = boxes["watermark.visible"]; if (box && input.value.trim()) box.checked = true; });
        return field(entry.name === "text" ? "Text" : words(entry.name), input, entry.description);
      };
      const base = el("select", {}, settings.theme.bases.map((entry) => el("option", { value: entry.id, text: entry.name + (entry.builtin ? "" : " · this project's") + (entry.id === settings.theme.plotset_base ? " · the plotset's" : "") })));
      base.value = settings.theme.base;
      if (base.value !== settings.theme.base) { base.append(el("option", { value: settings.theme.base, text: settings.theme.base })); base.value = settings.theme.base; }
      hold("base", () => base.value);
      // How far a change reaches: this figure, or every figure of its plotset.
      const several = settings.plots > 1;
      const reach = (value, text, checked) => { const radio = el("input", { type: "radio", name: "fig-reach", value }); radio.checked = checked; return el("label", { class: "keep" }, radio, el("span", { text })); };
      const one = reach("figure", "This figure", true);
      const every = reach("plotset", `All ${settings.plots} figures of ${settings.plotset} drawn on these runs`, false);
      const scope = () => (several && every.querySelector("input").checked ? "plotset" : "figure");
      const alike = el("input", { type: "checkbox" });
      const themeHint = el("span", { class: "hint" });
      const sayReach = () => {
        themeHint.textContent = scope() === "plotset"
          ? "Choosing a theme here draws every figure of the plotset under it. What you change replaces what each figure had of its own."
          : several ? "Only this figure is drawn under the theme chosen here; the others keep the plotset's." : "A theme of MANTRA's or one recorded in this project (Themes, on the Figures tab).";
      };
      sayReach();
      const status = el("span", { class: "muted", role: "status" });
      const apply = el("button", { type: "button", class: "btn primary", text: "Draw again" });
      const look = el("button", { type: "button", class: "btn", text: "Preview" });
      const live = el("input", { type: "checkbox" });
      live.checked = m.stored("figure-preview-live") !== "off";
      live.onchange = () => m.store("figure-preview-live", live.checked ? "on" : "off");
      const first = {};
      const gather = () => {
        const values = {};
        for (const [id, read] of Object.entries(readers)) values[id] = read();
        const body = { figure: figure.id, values, scope: scope(), options_scope: alike.checked ? "builder" : "figure" };
        const theme = { show: {}, typography: {}, colors: {}, watermark: {} };
        let themed = false;
        for (const [key, read] of Object.entries(controls)) {
          const now = read();
          if (String(now) === String(first[key])) continue;
          const [part, ...rest] = key.split(".");
          const name = rest.join(".");
          if (part === "size") { body.size = body.size || {}; body.size[name] = now; continue; }
          themed = true;
          if (part === "base") theme.base = now;
          else if (part === "footer") theme.footer = now ? now.split(",") : [];
          else theme[part][name] = now;
        }
        // For every figure, the page is sent whole: each takes the plotset's.
        if (body.scope === "plotset" && body.size) for (const name of ["width", "height", "dpi"]) body.size[name] = controls["size." + name]();
        // A mark given a text is drawn wherever the text goes, as it is here.
        if (theme.watermark.text && boxes["watermark.visible"]) theme.show["watermark.visible"] = boxes["watermark.visible"].checked;
        if (themed) body.theme = theme;
        return body;
      };
      const said = (done) => ((done.cleared || []).length ? ` Colours of their own on ${done.cleared.join(", ")} are dropped for the new theme's.` : "");
      let drawing = 0;
      const preview = async (asked) => {
        const mine = ++drawing;
        look.disabled = true; status.className = "muted"; status.textContent = "Previewing…";
        try {
          const done = await m.wait(await api(`p/${project.id}/figure-preview`, gather()), () => {});
          if (mine !== drawing) return;
          picture.src = new URL(done.url, document.baseURI);
          tag.hidden = false; back.hidden = false;
          status.textContent = (done.note || "Preview: nothing is recorded until you draw it again.") + (scope() === "plotset" ? " This figure is shown; the others follow when drawn." : "") + said(done);
        } catch (error) {
          if (mine !== drawing) return;
          // A change made while another task runs is previewed on the next change.
          if (!asked && error.code === "JOB_RUNNING") { status.textContent = "Another task is running; the preview waits for it."; }
          else { status.className = "bad-text"; status.textContent = error.message; }
        } finally { if (mine === drawing) look.disabled = false; }
      };
      look.onclick = () => preview(true);
      let waiting = null;
      editor.addEventListener("change", (event) => {
        if (event.target === live) return;
        sayReach();
        if (!live.checked) return;
        clearTimeout(waiting);
        waiting = setTimeout(() => preview(false), 250);
      });
      back.onclick = () => { drawing += 1; picture.src = recorded; tag.hidden = true; back.hidden = true; status.className = "muted"; status.textContent = "Showing the recorded figure."; };
      apply.onclick = async () => {
        drawing += 1;
        apply.disabled = true; look.disabled = true; status.className = "muted"; status.textContent = "MANTRA is drawing…";
        try {
          const task = await api(`p/${project.id}/figure-edit`, gather());
          const done = await m.wait(task, (state) => { status.textContent = `MANTRA is drawing… ${Math.round(state.elapsed)} s`; });
          dialog.close();
          const also = (done.also || []).length ? ` Also drawn again: ${done.also.join(", ")}.` : "";
          const failed = (done.failed || []).length ? ` MANTRA could not draw ${done.failed.join(", ")} with these settings; their earlier figures stand.` : "";
          view.onChanged(null, done.outcome === "unchanged" && !also ? `${figure.plot}: nothing changed, so nothing was drawn.` : `${figure.plot} was drawn again with its new settings; the earlier figure is kept as superseded.${also}${failed}${said(done)} ${done.code}`);
        } catch (error) { status.className = "bad-text"; status.textContent = error.message; apply.disabled = false; look.disabled = false; }
      };
      const others = settings.same_builder - 1;
      m.set(editor,
        settings.current ? null : el("p", { class: "notice", text: "A later figure has superseded this one. Settings shown are the plot's current ones, and drawing again supersedes the latest." }),
        several ? [el("h3", { class: "eyebrow", text: "Change" }), el("div", { class: "keeps" }, one, every),
          el("p", { class: "hint", text: "The page, what is kept on the figure, the watermark and the theme reach as far as chosen here. Only what you change is changed." })] : null,
        el("h3", { class: "eyebrow", text: `mantra plot ${settings.builder}` }),
        settings.options.length ? el("div", { class: "df-grid" }, settings.options.map(optionField)) : el("p", { class: "muted", text: "This builder has no options of its own." }),
        settings.options.length && others > 0 ? el("label", { class: "keep" }, alike, el("span", { text: `Give these options to the other ${others === 1 ? "figure" : others + " figures"} of the plotset drawn by ${settings.builder}` })) : null,
        settings.options.length && several && !others ? el("p", { class: "hint", text: `These options are this figure's: no other figure of the plotset is drawn by ${settings.builder}.` }) : null,
        el("h3", { class: "eyebrow", text: "Page" }),
        el("div", { class: "df-grid" }, pageField("width", "Width", "CSS pixels, 96 to the inch."), pageField("height", "Height", "CSS pixels."), pageField("dpi", "PNG resolution", "Pixels per inch of the PNG. A preview is an SVG and does not show it.")),
        el("h3", { class: "eyebrow", text: "Keep on the figure" }),
        el("div", { class: "keeps" }, settings.theme.controls.map(keepField)),
        settings.theme.footer_fields.length ? [el("h3", { class: "eyebrow", text: "The footer prints" }), el("div", { class: "keeps" }, footerBoxes),
          el("p", { class: "hint", text: "Leaving a field out of the caption never removes it from the figure's recorded provenance." })] : null,
        el("h3", { class: "eyebrow", text: "Watermark" }),
        el("div", { class: "df-grid" }, settings.theme.watermark_fields.map(markField)),
        el("h3", { class: "eyebrow", text: "Theme" }),
        el("div", { class: "df-grid" }, el("label", { class: "field df-field" }, el("span", { class: "df-label", text: "Theme" }), base, themeHint)),
        settings.theme.fields.typography.length ? el("details", {}, el("summary", { text: "Text sizes" }), el("div", { class: "df-grid" }, settings.theme.fields.typography.map((entry) => themeField("typography", entry)))) : null,
        settings.theme.fields.colors.length ? el("details", {}, el("summary", { text: "Colours" + (Object.keys(settings.theme.colors).length ? ` · ${Object.keys(settings.theme.colors).length} of this figure's own` : "") }),
          el("p", { class: "hint", text: "A colour given here overrides the theme. Choosing another theme drops them." }), el("div", { class: "df-grid" }, settings.theme.fields.colors.map((entry) => themeField("colors", entry)))) : null,
        el("div", { class: "bar2 fig-edit-bar" }, apply, look, el("label", { class: "keep" }, live, el("span", { text: "Preview as I change" })), status));
      for (const [key, read] of Object.entries(controls)) first[key] = read();
      const folds = editor.querySelectorAll("details");
      ["typography", "colors"].forEach((part, index) => { if (folds[index] && Object.keys(settings.theme[part]).length) folds[index].open = true; });
    };
    dialog.setAttribute("aria-label", "Figure");
    m.set(dialog,
      el("div", { class: "bar2", style: "margin-bottom: 12px" }, el("b", { text: figure.title + " · " + figure.plot }), el("span", { class: "mono muted", text: figure.short_id }), el("span", { class: "spacer" }),
        figure.formats.map((format) => el("button", { type: "button", class: "btn small", text: "Download " + format.toUpperCase(), onclick: () => open(format) })),
        view && view.writable && figure.lifecycle === "draft" ? el("button", { type: "button", class: "btn small", text: "Edit", onclick: edit }) : null,
        next && view && view.writable ? el("button", { type: "button", class: "btn small", text: "Mark " + next, onclick: forward }) : null,
        el("button", { type: "button", class: "btn small", text: "Close", onclick: () => dialog.close() })),
      note,
      view && view.writable && figure.lifecycle !== "draft" ? el("p", { class: "hint", text: `A ${figure.lifecycle} figure is not edited here: its settings are what was ${figure.lifecycle}. Draw its plotset again for a new draft.` }) : null,
      el("div", { class: "fig-work" }, editor,
        el("div", { class: "fig-seen" }, el("div", { class: "bar2 fig-preview-bar" }, tag, back), el("div", { class: "print" }, picture))),
      el("pre", { class: "code", style: "margin-top: 12px", text: file.code }));
    dialog.showModal();
  }

  // The project's themes, and a new one: a whole theme as a form drawn from the theme
  // contract, started from one of MANTRA's or one of the project's.
  async function themes(project, view) {
    const list = el("div", { class: "keeps" });
    const from = el("select", {});
    const name = nameField("house-dark");
    name.required = true;
    const box = m.requestBox({ title: "Theme", text: "", lazy: true, key: "plot-theme" });
    const use = el("select", {});
    const load = async () => { try { const start = await api(`p/${project.id}/theme/start`, { base: from.value }); box.load(start.text); box.open(); } catch (error) { fail(list, error); } };
    const fill = async () => {
      const known = (await api(`p/${project.id}/themes`)).themes;
      m.set(list, known.map((entry) => el("span", { class: "chip" + (entry.builtin ? "" : " sea"), text: entry.name + (entry.builtin ? " · MANTRA's" : "") })));
      const options = () => known.map((entry) => el("option", { value: entry.id, text: entry.name + (entry.builtin ? "" : " · this project's") }));
      const held = from.value;
      m.set(from, options()); if (held) from.value = held;
      m.set(use, el("option", { value: "", text: "each plotset's own" }), options());
      use.value = m.stored("figure-theme:" + project.id, "");
      if (use.selectedIndex < 0) use.value = "";
    };
    from.onchange = load;
    use.onchange = () => { m.store("figure-theme:" + project.id, use.value); };
    m.form("Themes of " + project.name, "MANTRA draws every figure under a theme: its colours, text sizes, line widths, grid, legend, footer and watermark. A theme recorded here is the project's, and any plotset can be drawn under it.",
      el("div", { class: "df-request" },
        el("h3", { class: "eyebrow", text: "Themes" }), list,
        el("div", { class: "df-grid" }, m.field("New figures are drawn under", use, "Applies when a plotset is drawn from the shelf, in this browser.")),
        el("h3", { class: "eyebrow", text: "A new theme" }),
        el("div", { class: "df-grid" }, m.field("Start from", from, "Every setting starts as this theme has it."), m.field("Name", name, "Plotsets name the theme by this.")),
        box.node),
      "Record the theme", async () => {
        const done = await api(`p/${project.id}/theme`, { text: box.text(), name: name.value });
        m.store("figure-theme:" + project.id, done.id);
        view.onChanged();
        return { message: `Recorded ${done.name}. New figures in this project are now drawn under it; a figure already drawn takes it from its Edit panel.`, code: done.code };
      });
    try { await fill(); await load(); } catch (error) { fail(list, error); }
  }

  // A simulation over parameter uncertainty has no recorded figures yet (MANTRA's builders do
  // not read its report from a project): MANTRA draws the simulation inside it as a preview.
  // A plotset serves several runs, so its figures are told apart by the run they were drawn on:
  // the one most of the plotset's figures read. A figure that does not read it goes with those
  // it shares a run with.
  function drawings(project, pool) {
    const sets = new Map();
    for (const figure of pool) sets.set(figure.plotset, [...(sets.get(figure.plotset) || []), figure]);
    return [...sets].flatMap(([plotset, figures]) => {
      const count = new Map();
      for (const figure of figures) for (const source of figure.sources) count.set(source.name, (count.get(source.name) || 0) + 1);
      const main = [...count].sort((a, b) => b[1] - a[1])[0];
      const runs = new Map(), rest = [];
      for (const figure of figures) {
        const source = main && figure.sources.find((entry) => entry.name === main[0]);
        if (source) runs.set(source.attempt_id, [...(runs.get(source.attempt_id) || []), figure]); else rest.push(figure);
      }
      for (const figure of rest) {
        const beside = [...runs.values()].find((group) => group.some((other) => other.sources.some((source) => figure.sources.some((mine) => mine.attempt_id === source.attempt_id)))) || [...runs.values()][0];
        if (beside) beside.push(figure); else runs.set("", [figure]);
      }
      return [...runs].map(([run, group]) => ({ key: plotset + "@" + run, plotset, run, figures: group, label: plotset + (runs.size > 1 && run ? " · " + runLabel(project, run) : "") }));
    });
  }
  // A simulation nothing is drawn of yet is offered its figures.
  function undrawn(project, model, view) {
    const drawn = new Set(project.figures.flatMap((figure) => figure.sources.map((source) => source.attempt_id)));
    const runs = model.runs.filter((run) => run.command === "simulate" && run.execution_state === "completed" && !drawn.has(run.attempt_id));
    const item = ((view.shelf && view.shelf.items) || []).find((entry) => entry.id === "mantralite:simulation");
    if (!runs.length || !item || !view.writable) return null;
    return runs.map((run) => {
      const status = el("span", { class: "muted", role: "status" });
      return el("div", { class: "bar2" }, el("span", {}, "Nothing is drawn of ", el("b", { text: runLabel(project, run.attempt_id) }), " yet."),
        el("button", { type: "button", class: "btn small", text: "Draw the simulation", onclick: (event) => drawPlotset(project, view, item.id, { simulation: run.attempt_id }, "", event.currentTarget, status) }), status);
    });
  }
  async function drawPlotset(project, view, template, bindings, request, button, status, coordinates) {
    button.disabled = true; status.textContent = "MANTRA is drawing…";
    try {
      const task = await api(`p/${project.id}/draw`, { template, bindings, coordinates, vpc_request: request, theme: m.stored("figure-theme:" + project.id, "") });
      const drawn = await m.wait(task, (state) => { status.textContent = `MANTRA is drawing… ${Math.round(state.elapsed)} s`; });
      const plots = (drawn.report && drawn.report.plots) || [];
      const failed = plots.filter((plot) => plot.outcome === "failed");
      const same = plots.length && plots.every((plot) => plot.outcome === "unchanged");
      status.textContent = `${drawn.name}: ` + (same ? "already drawn on these runs, nothing changed" : `${plots.filter((plot) => plot.outcome !== "failed").length} drawn`) +
        (failed.length ? `, ${failed.length} not: ` + failed.map((plot) => `${plot.plot} (${plot.reason})`).join("; ") : "") +
        ((drawn.omitted || []).length ? `. Omitted: ` + drawn.omitted.map((plot) => `${plot.name} (${plot.reason})`).join("; ") : "");
      view.onDrawn({ name: drawn.name, runs: Object.values(drawn.runs || {}) }, status.textContent);
    } catch (error) { status.textContent = error.message; }
    button.disabled = false;
  }
  function figures(panel, project, model, view, withShelf) {
    const mine = attemptsOf(model);
    const earlier = project.figures.filter((figure) => figure.superseded).length;
    const live = view.earlier ? project.figures : project.figures.filter((figure) => !figure.superseded);
    const ofModel = live.filter((figure) => figure.sources.some((source) => mine.has(source.attempt_id)));
    const scope = view.figureScope === "project" || !ofModel.length ? "project" : "model";
    const pool = scope === "model" ? ofModel : live;
    const sets = drawings(project, pool);
    const asked = view.plotset || {};
    const current = sets.find((set) => set.key === asked.key) || sets.find((set) => set.plotset === asked.name && (asked.runs || []).includes(set.run)) || sets[0];
    const shown = current ? current.figures : [];
    const recorded = current && project.plotsets.filter((plotset) => plotset.name === current.plotset).pop();
    const note = el("div", { class: "notice", role: "status", hidden: !view.flash, text: view.flash || "" });
    const collect = async (shelf) => {
      try { const kept = await api(`p/${project.id}/collect`, { plotset: recorded.id, shelf }); view.onShelf(`Collected as ${kept.name} on the ${shelf === "user" ? "personal" : "workspace"} shelf.`); }
      catch (error) { note.hidden = false; note.textContent = error.message; }
    };
    m.set(panel, 
      el("div", { class: "bar2" },
        el("div", { class: "seg", role: "group", "aria-label": "Whose figures" },
          el("button", { type: "button", "aria-pressed": String(scope === "model"), disabled: !ofModel.length, text: "This model · " + ofModel.length, onclick: () => view.onFigureScope("model") }),
          el("button", { type: "button", "aria-pressed": String(scope === "project"), text: "Whole project · " + live.length, onclick: () => view.onFigureScope("project") })),
        sets.map((set) => el("button", { type: "button", class: "btn small" + (set === current ? "" : " quiet"), "aria-pressed": String(set === current),
          text: set.label + " · " + set.figures.length, onclick: () => view.onPlotset({ key: set.key }) })),
        earlier ? el("button", { type: "button", class: "btn small quiet", "aria-pressed": String(Boolean(view.earlier)), title: "Figures a later state of the same figure superseded",
          text: (view.earlier ? "Hide " : "Show ") + earlier + " earlier", onclick: () => view.onEarlier(!view.earlier) }) : null,
        el("span", { class: "spacer" }),
        view.writable ? el("button", { type: "button", class: "btn small quiet", text: "Themes", onclick: () => themes(project, view) }) : null,
        recorded ? [el("button", { type: "button", class: "btn small", text: "Collect to workspace shelf", onclick: () => collect("workspace") }),
          el("button", { type: "button", class: "btn small quiet", text: "to my shelf", onclick: () => collect("user") })] : null),
      note,
      shown.length ? el("div", { class: "wall" }, shown.map((figure) => figureCard(project, figure, view)))
        : el("p", { class: "empty", text: "No figure is recorded yet. Draw a plotset from the shelf on one of this model's runs." }),
      scope === "model" || !ofModel.length ? undrawn(project, model, view) : null,
      withShelf ? [el("div", { class: "bar2", style: "border-top: 1px solid var(--border); padding-top: 14px" },
        el("h2", { class: "serif", style: "font-size: 1.1rem" }, "Plotset ", el("em", { text: "shelf" })),
        el("span", { class: "muted", text: "draw any of these on a run of " + model.label })), shelf(project, model, view)] : null);
  }

  // ---- The shelf ----
  const SLOT_COMMANDS = { simulation: "simulate", refit_simulation: "simulate", base_simulation: "simulate", sim: "simulate", search: "search", frem_report: "frem", frem: "frem", full_model: "full-model" };
  function guess(project, model, slot) {
    const wanted = SLOT_COMMANDS[slot];
    const own = model.runs.find((run) => (wanted ? run.command.includes(wanted) : run.command === "fit"));
    if (own) return own.attempt_id;
    const any = wanted && project.runs.find((run) => run.command.includes(wanted));
    return any ? any.attempt_id : "";
  }
  // Traces of a posterior sample's draws, one figure for each coordinate chosen: offered where
  // the project holds a sample. A sample's coordinates are its own, so they are read from the run.
  function posteriorCard(project, model, view) {
    const samples = project.runs.filter((run) => (run.artifacts || []).includes("posterior_draws"));
    if (!samples.length) return null;
    const run = el("select", {}, samples.map((entry) => el("option", { value: entry.attempt_id, text: runLabel(project, entry.attempt_id) })));
    const own = samples.find((entry) => attemptsOf(model).has(entry.attempt_id));
    if (own) run.value = own.attempt_id;
    const coordinates = el("select", { multiple: true, size: 5 });
    const status = el("div", { class: "muted", role: "status", style: "font-size: var(--text-xs)" });
    const button = el("button", { type: "button", class: "btn small", text: "Draw the traces" });
    const adapt = () => { button.disabled = !view.writable || !coordinates.selectedOptions.length; };
    const load = async () => {
      const wanted = run.value;
      m.set(coordinates); adapt();
      try {
        const found = await api(`p/${project.id}/run/${encodeURIComponent(wanted)}/coordinates`);
        if (run.value !== wanted) return;
        m.set(coordinates, found.coordinates.map((value, i) => el("option", { value, text: found.labels[i] })));
        status.textContent = found.qualified ? "" : "MANTRA did not qualify this sample. Its figures say so.";
      } catch (error) { status.textContent = error.message; }
      adapt();
    };
    run.onchange = load; coordinates.onchange = adapt;
    button.onclick = () => drawPlotset(project, view, "posterior-trace", { sample: run.value }, "", button, status, [...coordinates.selectedOptions].map((option) => option.value));
    load();
    return el("div", { class: "card" },
      el("div", { class: "head" }, el("b", { text: "posterior traces" })),
      el("div", { class: "muted", style: "font-size: var(--text-xs)", text: "Comes with mantralite" }),
      el("label", {}, "sample", run), el("label", {}, "coordinates", coordinates, el("span", { class: "hint", text: "Select one or more: each is a figure." })), button, status);
  }
  // The plotsets the project holds come first: drawn on another run, they stay one plotset.
  function shelf(project, model, view) {
    const held = new Map(project.plotsets.map((plotset) => [plotset.name, plotset]));
    const items = [...held.values()].reverse().map((plotset) => ({ id: "plotset:" + plotset.name, name: plotset.name, starter: false, held: true, inputs: plotset.inputs, plots: plotset.plots, description: plotset.description }))
      .concat((view.shelf && view.shelf.items) || []);
    const posterior = posteriorCard(project, model, view);
    if (!items.length && !posterior) return el("p", { class: "empty", text: "The shelf is empty." });
    return el("div", { class: "shelf" }, posterior, items.map((item) => {
      const selects = new Map();
      const said = (slot) => slot.replace(/_/g, " ");
      const pick = (input) => {
        const slot = input.slot;
        const select = el("select", { title: input.description || null }, el("option", { value: "", text: input.required ? "choose a run" : "none" }),
          project.runs.map((run) => el("option", { value: run.attempt_id, text: runLabel(project, run.attempt_id) })));
        select.value = input.required || !item.starter ? guess(project, model, slot) : "";
        // A starter's simulation is this model's own latest one, when it has one.
        if (item.id === "starter:fit-diagnostics" && slot === "simulation") { const sims = model.runs.filter((run) => run.command === "simulate" && run.execution_state === "completed"); if (sims.length) select.value = sims[sims.length - 1].attempt_id; }
        if (!select.value) select.value = "";
        selects.set(slot, select);
        // The runs an input is read with; the VPC request has a box of its own.
        const beside = (input.together_with || []).filter((other) => other !== "vpc_request");
        return el("label", {}, said(slot), select, beside.length ? el("span", { class: "hint", text: "With " + beside.map(said).join(", ") + "." }) : null);
      };
      const status = el("div", { class: "muted", role: "status", style: "font-size: var(--text-xs)" });
      const button = el("button", { type: "button", class: "btn small", disabled: !view.writable, text: "Draw on " + model.label });
      button.onclick = () => {
        const bindings = {};
        for (const [slot, select] of selects) if (select.value) bindings[slot] = select.value;
        const simulated = Object.keys(bindings).some((slot) => slot.includes("simulation"));
        drawPlotset(project, view, item.id, bindings, item.vpc_request && simulated ? request.text() : "", button, status);
      };
      // A starter that is given a simulation draws a VPC from a request: one to start from for
      // each endpoint of the fitted model, to be changed here.
      const request = m.requestBox({ title: "VPC request", text: item.vpc_request || "", lazy: true });
      const endpoint = el("select", { "aria-label": "Endpoint of the VPC", hidden: true });
      let offered = [];
      const offer = async () => {
        const fit = selects.get("fit") && selects.get("fit").value;
        if (!fit) return;
        try { offered = (await api(`p/${project.id}/run/${encodeURIComponent(fit)}/vpc-requests`)).endpoints; } catch (error) { offered = []; }
        m.set(endpoint, offered.map((entry) => el("option", { value: entry.id, text: entry.id + " · " + entry.likelihood })));
        endpoint.hidden = offered.length < 1;
        if (offered.length) request.load(offered[0].request);
      };
      endpoint.onchange = () => { const entry = offered.find((other) => other.id === endpoint.value); if (entry) request.load(entry.request); };
      const vpc = item.vpc_request ? el("details", { ontoggle: (event) => { if (event.target.open) { request.open(); if (!offered.length) offer(); } } },
        el("summary", { class: "muted", style: "font-size: var(--text-xs); cursor: pointer", text: "VPC request" }), endpoint, request.node,
        el("div", { class: "muted", style: "font-size: var(--text-xs)", text: "Used when a simulation is given." })) : null;
      const required = (item.inputs || []).filter((input) => input.required), optional = (item.inputs || []).filter((input) => !input.required);
      return el("div", { class: "card" },
        el("div", { class: "head" }, el("b", { text: item.name }), el("span", { class: "muted", style: "font-size: var(--text-xs)", text: item.plots.length ? item.plots.length + " plots" : "" })),
        el("div", { class: "muted", style: "font-size: var(--text-xs)", title: item.description || null, text: item.held ? "Recorded in this project" : item.starter ? "MANTRA starter" : (item.shelf === "user" ? "My shelf" : item.shelf === "mantralite" ? "Comes with mantralite" : "Workspace shelf") + (item.origin ? " · from " + item.origin.project : "") }),
        required.map(pick),
        !item.starter ? optional.map(pick) : optional.length ? el("details", {}, el("summary", { class: "muted", style: "font-size: var(--text-xs); cursor: pointer", text: optional.length + (optional.length === 1 ? " more source" : " more sources") }), optional.map(pick)) : null,
        vpc, button, status);
    }));
  }

  // ---- Compare ----
  function compare(panel, project, model, view) {
    const mine = attemptsOf(model);
    const list = project.comparisons.filter((comparison) => mine.has(comparison.reference) || comparison.candidates.some((candidate) => mine.has(candidate.attempt_id)));
    const chosen = new Set(project.decisions.filter((decision) => !decision.superseded && decision.outcome && decision.outcome.kind === "selected").map((decision) => decision.outcome.attempt_id));
    m.set(panel, el("div", { class: "actions" }, el("button", { type: "button", class: "btn", disabled: !view.writable, text: "New comparison", onclick: () => newComparison(project, model, view) }), list.length ? m.symbolSwitch(view.onSymbols) : null),
      list.length ? null : el("p", { class: "empty", text: "No comparison names a run of this model yet." }),
      list.map((comparison) => {
      const results = comparison.results;
      const names = [...new Set(results.flatMap((result) => (result.parameters || []).map((parameter) => parameter.id)))];
      const value = (result, id) => { const found = (result.parameters || []).find((parameter) => parameter.id === id); return found ? found.estimate : null; };
      const head = (result) => { const run = project.runs.find((entry) => entry.attempt_id === result.attempt_id); return run ? runName(project, run) : result.attempt_id || ""; };
      const cls = (result) => "num" + (chosen.has(result.attempt_id) ? " fitv" : "");
      return el("section", { class: "panel" },
        el("div", { class: "title" }, el("h2", { class: "serif", style: "font-size: var(--text-xl)" }, head(results[0] || {}), el("em", { text: " against " }), results.slice(1).map(head).join(", ")),
          el("span", { class: "muted", text: (comparison.names[0] ? comparison.names[0] + " · " : "") + "ranking " + comparison.ranking + " · uncertainty " + comparison.uncertainty }),
          el("span", { class: "spacer" }), el("button", { type: "button", class: "btn small", disabled: !view.writable, text: "Record a decision", onclick: () => decide(project, comparison, view) })),
        project.decisions.filter((decision) => decision.comparison === comparison.id).map((decision) => el("div", { class: "block" + (decision.superseded ? "" : decision.outcome.kind === "selected" ? " fit" : ""), style: decision.superseded ? "opacity: .65" : null },
          el("div", { class: "bar2" }, el("span", { class: "chip" + (decision.outcome.kind === "selected" && !decision.superseded ? " fit" : ""), text: decision.outcome.kind }),
            el("b", { text: "Decision " + (decision.names[0] || decision.id.slice(0, 16)) }),
            decision.outcome.attempt_id ? el("span", { text: runLabel(project, decision.outcome.attempt_id) }) : null,
            el("span", { class: "muted", text: (decision.recorded_at || "").slice(0, 10) + (decision.superseded ? " · superseded by a later decision" : "") })),
          el("div", { style: "margin-top: 6px", text: decision.rationale }))),
        el("div", { class: "checks" }, comparison.checks.map((check) => el("div", { class: "check" },
          el("div", { class: "head" }, el("span", { class: "mono", text: check.rule }), el("span", { class: "chip" + (check.holds ? " sea" : " bad"), text: check.holds ? "holds" : "does not hold" })),
          el("div", { class: "value", text: String(check.reference).slice(0, 110) })))),
        el("div", { class: "table-wrap" }, el("table", {},
          el("thead", {}, el("tr", {}, el("th", { scope: "col" }), results.map((result) => el("th", { scope: "col", class: "num", text: head(result) + (result.attempt_id === comparison.reference ? " · reference" : "") + (chosen.has(result.attempt_id) ? " · selected" : "") })))),
          el("tbody", {},
            el("tr", {}, el("th", { scope: "row", text: "Objective" }), results.map((result) => el("td", { class: cls(result), text: m.objective(result.objective) }))),
            names.map((id) => el("tr", {}, el("th", { scope: "row", class: "name" }, m.parameter(id, comparison.symbols)), results.map((result) => el("td", { class: cls(result), text: m.significant(value(result, id)) }))))))));
    }));
  }

  // ---- Dosing: an intervention chosen against declared criteria ----
  // `mantra design` on this model's values and a scenario population of the project. MANTRA
  // keeps no record of it in the project; the reports are kept with the workspace.
  function designCard(design) {
    const sum = design.summary;
    const cost = (value) => (typeof value === "number" ? m.significant(value, 3) : "");
    return el("section", { class: "block design" },
      el("div", { class: "bar2" }, el("h2", { class: "serif", style: "font-size: var(--text-xl)", text: design.name }),
        el("span", { class: "chip " + (sum.status === "selected" ? "sea" : "bad"), text: sum.status }),
        el("span", { class: "muted", text: (design.made_at || "").slice(0, 10) + " · " + sum.candidates + " candidates" + (sum.failed ? ", " + sum.failed + " failed" : "") + " · " + String(sum.treatment || "").replace(/_/g, " ") })),
      sum.decisions.map((decision) => {
        const lows = decision.bands.flatMap((band) => band.alternatives.map((other) => other.cost).filter((value) => typeof value === "number"));
        const low = Math.min(...lows), high = Math.max(...lows);
        const tone = (value) => (typeof value === "number" && high > low ? `color-mix(in srgb, var(--accent) ${Math.round(70 * (1 - (value - low) / (high - low)))}%, transparent)` : "transparent");
        return el("div", { class: "table-wrap" }, el("table", { class: "choice" },
          el("caption", { class: "muted", text: `${decision.id}: ${String(decision.kind).replace(/_/g, " ")}${decision.covariate ? ", one per band of " + decision.covariate : ""}. Each cell is the objective cost with that value in that band and the rest as chosen; lower is better.` }),
          el("thead", {}, el("tr", {}, el("th", { scope: "col", text: decision.covariate ? "Band" : "" }), el("th", { scope: "col", class: "num", text: "Chosen" }),
            decision.domain.map((value) => el("th", { scope: "col", class: "num", text: value + (decision.unit ? " " + decision.unit : "") })))),
          el("tbody", {}, decision.bands.map((band) => el("tr", {},
            el("th", { scope: "row", class: "name", text: band.label }),
            el("td", { class: "num chosen", text: band.value + (decision.unit ? " " + decision.unit : "") }),
            band.alternatives.map((other) => el("td", { class: "num" + (other.value === band.value ? " is-chosen" : ""), style: "background: " + tone(other.cost),
              title: other.feasible === false ? "does not meet a constraint" : null, text: cost(other.cost) + (other.feasible === false ? " ×" : "") })))))));
      }),
      el("dl", { class: "facts" }, sum.criteria.map((criterion) => el("div", {}, el("dt", { text: criterion.id + " · " + criterion.role }),
        el("dd", { text: m.significant(criterion.value, 4) + ` · ${criterion.evaluated} of ${criterion.requested} evaluated` + (criterion.failed ? `, ${criterion.failed} failed` : "") })))),
      el("p", { class: "muted", text: (sum.rule ? "Rule: " + sum.rule + ". " : "") + (sum.note || "") }),
      el("details", {}, el("summary", { class: "muted", style: "cursor: pointer", text: "Request and R code" }),
        el("pre", { class: "code", text: design.code }), el("pre", { class: "code", text: design.request_text })));
  }
  function samplingCard(project, design) {
    const [start, end] = design.horizon.map(Number), at = (time) => (100 * (time - start)) / (end - start) + "%";
    const hours = (time) => (typeof time === "number" ? m.significant(time, 3) : "left out");
    return el("section", { class: "block design" },
      el("div", { class: "bar2" }, el("h2", { class: "serif", style: "font-size: var(--text-xl)", text: runLabel(project, design.attempt) }),
        el("span", { class: "chip sea", text: String(design.criterion).replace(/_/g, " ") }),
        el("span", { class: "muted", text: `${design.operator} · ${design.chart} chart · ${design.parameters.length} parameters · ${design.agreeing} of ${design.starts} starts agree` })),
      design.groups.map((group) => el("div", {},
        el("div", { class: "strip", role: "img", "aria-label": `Sample times of group ${group.id}: ` + group.samples.map((sample) => `${sample.id} from ${hours(sample.baseline)} to ${hours(sample.selected)}`).join("; ") },
          group.samples.flatMap((sample) => [
            typeof sample.baseline === "number" ? el("i", { class: "was", style: "left: " + at(sample.baseline) }) : null,
            typeof sample.selected === "number" ? el("i", { class: "now", style: "left: " + at(sample.selected) }) : null])),
        el("div", { class: "strip-axis muted" }, el("span", { text: String(start) }), el("span", { text: "time · group " + group.id + " · " + group.size + " subjects" }), el("span", { text: String(end) })),
        el("div", { class: "table-wrap" }, el("table", {},
          el("thead", {}, el("tr", {}, el("th", { scope: "col", text: "Sample" }), el("th", { scope: "col", text: "Role" }), el("th", { scope: "col", class: "num", text: "Baseline" }), el("th", { scope: "col", class: "num", text: "Selected" }), el("th", { scope: "col", class: "num", text: "Moved" }))),
          el("tbody", {}, group.samples.map((sample) => el("tr", {}, el("th", { scope: "row", class: "name", text: sample.id }), el("td", { text: sample.role }),
            el("td", { class: "num", text: hours(sample.baseline) }), el("td", { class: "num chosen-time", text: hours(sample.selected) }),
            el("td", { class: "num muted", text: typeof sample.baseline === "number" && typeof sample.selected === "number" ? (sample.selected >= sample.baseline ? "+" : "") + m.significant(sample.selected - sample.baseline, 3) : "" })))))))),
      el("dl", { class: "facts" },
        el("div", {}, el("dt", { text: "Criterion at the baseline" }), el("dd", { text: m.significant(design.baseline.value, 5) + " · " + design.baseline.status })),
        el("div", {}, el("dt", { text: "Criterion at the selected design" }), el("dd", { text: m.significant(design.selected.value, 5) + " · " + design.selected.status + " · " + design.direction })),
        typeof design.efficiency === "number" ? el("div", {}, el("dt", { text: "Efficiency of the baseline against the selected" }), el("dd", { text: m.significant(100 * design.efficiency, 3) + "%" })) : null),
      el("details", {}, el("summary", { class: "muted", style: "cursor: pointer", text: "What MANTRA says of this result" }), el("ul", { class: "muted" }, design.notes.map((note) => el("li", { text: note })))));
  }
  async function sampling(holder, project, model, view) {
    const runs = model.runs.filter((run) => (run.artifacts || []).includes("experimental_design_report"));
    let designs = [];
    try { designs = await Promise.all(runs.map((run) => api(`p/${project.id}/run/${encodeURIComponent(run.attempt_id)}/sampling`))); } catch (error) { fail(holder, error); return; }
    const last = designs[0];
    m.set(holder, el("div", { class: "bar2" }, el("h2", { class: "eyebrow", text: "Sampling designs" }),
        el("button", { type: "button", class: "btn", disabled: !view.writable, onclick: () => submitRun(project, model, view, { command: "design-sampling", request: last ? last.request_text : "" }), text: "New sampling design" })),
      designs.length ? designs.map((design) => samplingCard(project, design)) : el("p", { class: "empty", text: "No sampling design has been run on this model. A sampling design is a run: it is recorded in the project with its request and the event documents it selected." }));
  }
  async function dosing(panel, project, model, view) {
    m.set(panel, el("div", { class: "skel", style: "min-height: 14rem" }));
    let start, kept;
    try {
      [start, kept] = await Promise.all([api(`p/${project.id}/rev/${encodeURIComponent(model.id)}/design`), api(`p/${project.id}/designs`)]);
    } catch (error) { fail(panel, error); return; }
    const mine = kept.designs.filter((design) => model.revisions.includes(design.revision));
    const holder = el("div", { class: "sampling" });
    const population = el("select", {}, project.views.map((entry) => el("option", { value: entry.id,
      text: viewLabel(entry) + (entry.subjects ? `, ${entry.records} records` : "") })), newPopulationOption());
    population.onchange = () => {
      if (population.value !== NEW_POPULATION) return;
      population.selectedIndex = 0;
      newPopulation(project, model, view, { then: { label: "Decide on it", run: (chosen) => { view.onDesignDraft(chosen, request.text()); document.getElementById("lightbox").close(); view.onChanged(); } } });
    };
    if (view.designView) population.value = view.designView;
    const request = m.requestBox({ title: "Decision request", text: view.designRequest || start.request, project: project.id, revision: model.id,
      onChange: (text) => view.onDesignDraft(population.value, text) });
    const name = el("input", { type: "text", placeholder: "dose-" + model.label, pattern: "[A-Za-z0-9][A-Za-z0-9._\\-]*", required: true, autocomplete: "off" });
    const status = el("div", { class: "muted", role: "status" });
    const button = el("button", { type: "submit", class: "btn primary", disabled: !view.writable, text: "Choose" });
    const form = el("form", { class: "form", style: "min-width: 0" },
      el("p", { class: "muted", text: "MANTRA chooses the intervention (a dose, an interval, one dose per covariate band) that best meets the criteria, for this model at its values on a scenario population. The model is not fitted or changed." +
        (fitsOf(model).length ? " This model's values are its declared ones: to decide at a fit's estimates, keep them as a model and decide there." : "") }),
      el("div", { class: "df-grid" }, m.field("Scenario population", population, "A data view of the project: the subjects and dosing records the decision is bound into."),
        m.field("Name", name, "The decision is kept with the workspace under this name.")),
      request.node,
      el("p", { class: "hint", text: start.from ? "Started from the request of " + start.from + "." : "Endpoints of this model: " + start.endpoints.join(", ") + "." }),
      el("div", { class: "actions" }, button), status);
    form.onsubmit = async (event) => {
      event.preventDefault();
      button.disabled = true; status.className = "muted";
      try {
        const task = await api(`p/${project.id}/design`, { revision: model.id, view: population.value, request: request.text(), name: name.value });
        const done = await m.wait(task, (state) => { status.textContent = `MANTRA is evaluating candidates… ${Math.round(state.elapsed)} s`; });
        view.onDesign(`Kept as ${done.name}.`);
      } catch (error) { status.className = "bad-text"; status.textContent = error.message; button.disabled = false; view.onDesignDraft(population.value, request.text()); }
    };
    m.set(panel, view.flash ? el("div", { class: "notice", role: "status", text: view.flash }) : null,
      el("h2", { class: "eyebrow", text: "Dose and intervention" }),
      mine.length ? mine.map(designCard) : el("p", { class: "empty", text: "No dose or intervention has been chosen with this model yet." }),
      el("details", { class: "new-design", open: !mine.length || Boolean(view.designRequest) }, el("summary", { class: "btn", text: "New dose decision" }), form),
      holder);
    sampling(holder, project, model, view);
  }

  function render(container, project, model, view, options) {
    const tabs = tabsFor(project, model);
    const tab = tabs.some(([id]) => id === view.tab) ? view.tab : "overview";
    const fit = fitsOf(model).find((run) => run.selected_by.length) || fitsOf(model)[0];
    const panel = el("div", { class: "panel fade-in", role: "tabpanel", id: "panel", "aria-labelledby": "tab-" + tab });
    m.set(container, 
      el("div", { class: "title" }, el("h1", { text: model.label }),
        el("span", { class: "muted" }, model.model_id, fit ? [" · fit · objective ", el("span", { class: fit.selected_by.length ? "fitv" : null, text: m.objective(fit.objective) })] : null,
          model.selected ? " · selected" : "")),
      el("div", { class: "tabs", role: "tablist", "aria-label": "Views of " + model.label }, tabs.map(([id, label]) => el("button", {
        type: "button", class: "tab", role: "tab", id: "tab-" + id, "aria-selected": String(id === tab), "aria-controls": "panel",
        tabindex: id === tab ? "0" : "-1", text: label, onclick: () => view.onTab(id),
        onkeydown: (event) => {
          const step = event.key === "ArrowRight" ? 1 : event.key === "ArrowLeft" ? -1 : 0;
          if (!step) return;
          const next = tabs[(tabs.findIndex(([other]) => other === id) + step + tabs.length) % tabs.length][0];
          view.onTab(next, true);
        },
      }))),
      panel);
    if (tab === "overview") overview(panel, project, model, view);
    else if (tab === "parameters") parameters(panel, project, model, view);
    else if (tab === "figures") figures(panel, project, model, view, !options || options.shelf !== false);
    else if (tab === "structure") structure(panel, project, model);
    else if (tab === "dosing") dosing(panel, project, model, view);
    else if (tab === "uncertainty") uncertainty(panel, project, model, view);
    else compare(panel, project, model, view);
  }

  m.detail = { render, shelf };
})(window.mantra);
