# Copied from mantra-r `tools/generate-commands.R` by tools/sync-upstream.R; do not edit. Change it in mantra-r
# and run `just sync`. `tools/UPSTREAM` names the commit.

# Generates R/commands.R, one exported function per `mantra` CLI subcommand, from the parser's
# own spec: the catalog snapshot `inst/catalog/commands.json.xz`. Run from the package
# root; `--check` fails instead of writing when R/commands.R is out of date.
#
#   Rscript tools/generate-commands.R [--check]

args <- commandArgs(trailingOnly = TRUE)
check <- "--check" %in% args
spec <- jsonlite::fromJSON(
  paste(readLines(xzfile(file.path("inst", "catalog", "commands.json.xz")), warn = FALSE),
    collapse = "\n"),
  simplifyVector = FALSE
)

# `schema` writes the repository's JSON schemas: a build tool, not an analysis. An interactive
# command (`ui`, issue #189) takes the terminal over and runs a separate executable: the spec
# marks it, and no function is generated for it, so the package stays headless.
interactive <- vapply(spec$commands, function(entry) isTRUE(entry$interactive), logical(1))
skipped <- c("schema", vapply(spec$commands[interactive], function(entry) entry$name, ""))

titles <- c(
  "bind-data" = "Bind a CSV dataset to canonical events",
  "generate-events" = "Generate the events of a virtual population from a declared request",
  "validate-data" = "Validate and segment a canonical event document",
  "inspect-model" = "Inspect a model package",
  "compose" = "Flatten a model composition",
  "compose-stage" = "Build a sequential stage of a model composition",
  "compose-rebind-events" = "Rebind events to a flattened composition's names",
  "lower-model" = "Lower an analytical component to the generic_ode it solves",
  "units" = "Parse and compare UCUM units",
  "inspect-occasions" = "Resolve a model's occasion rule against events",
  "inspect-segmentation" = "Segment an inferred occasion process at the model's parameters",
  "imm" = "Filter each subject over a frozen support by the sequential IMM",
  "model-events" = "Trace the events a model's rules generate",
  "simulate" = "Simulate a model",
  "metrics" = "Compute derived exposure metrics",
  "score" = "Score composite items at each assessment, observed or simulated",
  "outputs" = "Read declared model outputs at selected events and times",
  "design" = "Choose an intervention against declared criteria",
  "design-sampling" = "Choose D-optimal observation times",
  "geometric-residuals" = "Shortest-distance residuals of one endpoint (research)",
  "average-models" = "Average one target over a frozen set of fitted models",
  "design-mie-be" = "Evaluate candidate designs for MIE bioequivalence",
  "explore" = "Evaluate the objective over slices or profiles of the parameters",
  "explore-sensitivity" = "Local parametric sensitivity of an endpoint",
  "evaluate-population" = "Evaluate the population objective",
  "evaluate-point" = "Evaluate LaplaceContinuous with exact derivatives at a declared point",
  "diagnostics" = "Compute population diagnostics",
  "information" = "Compute an information operator",
  "decode" = "Decode hidden Markov states",
  "vpc" = "Compute a visual predictive check of a fitted model",
  "nca-check" = "Compute an NCA predictive check of a model's simulations",
  "classify" = "Classify subjects of a population mixture",
  "geometry" = "Report the local geometry of the population objective",
  "laplace-adequacy" = "Adequacy of the Laplace approximation per subject",
  "identifiability" = "Assess local identifiability",
  "benchmark-fit" = "Time the attempted outer iterations of a declared fit per thread count",
  "causal-er" = "Causal exposure-response curves by the parametric g-formula",
  "mie-be" = "Model-integrated-evidence bioequivalence of a 2x2 crossover",
  "mmf check" = "Assess Model Master File evidence against its pinned plan",
  "mmf build" = "Freeze Model Master File evidence, its assessment and its reports into a packet",
  "mmf verify" = "Verify a Model Master File packet offline",
  "propose-effect folds" = "Deal subjects into cross-fitting folds and write each fold's training events (research)",
  "propose-effect sample" = "Sample a fitted teacher's effect function into typed samples (research)",
  "propose-effect propose" = "Propose sparse library expressions for sampled effect values (research)",
  "propose-effect lower" = "Write a proposed expression into its model slot (research)",
  "propose-effect refit" = "Refit lowered proposals beside declared comparators (research)",
  "propose-effect replay" = "Score a scripted list of network edits against a parent model (research)",
  "uncertainty" = "Estimate parameter uncertainty",
  "sir" = "Estimate parameter uncertainty by sampling-importance-resampling",
  "fit" = "Fit a population model",
  "fit-pipeline" = "Fit ordered stages, each from the one before",
  "screen-models" = "Screen a bounded candidate model space",
  "screen-covariates" = "Screen covariate terms by a score test at a fitted null",
  "search-covariates" = "Build a covariate model by COSSAC, SAMBA or covSAMBA on exact fits",
  "update-check" = "Check for a newer MANTRA release",
  "verify-bundle" = "Verify a run bundle",
  "objective-decomposition" = "An objective decomposed by endpoint and shared term",
  "optimizers" = "The population optimizer catalog",
  "commands" = "The command catalog",
  "references" = "Credit for the published methods MANTRA implements",
  "project init" = "Create a modeling project",
  "project add-model" = "Register a model package as a project revision",
  "project add-data" = "Register a canonical event document as project data and a view",
  "project add-view" = "Record a filtered view of project data, derived from its source on demand",
  "project new-step" = "Create a copyable step directory in a project",
  "project submit" = "Submit a step as a job whose result is a run record",
  "project record-attempt" = "Record an attempt from a bundle or a job directory",
  "project materialize" = "Write a project run record back as a standalone bundle",
  "project tune" = "Plan or run a tuning sweep over declared modeling and analysis choices",
  "project tune-resume" = "Resume a tuning sweep from its frozen inventory",
  "project tune-rerun" = "Run a tuning candidate's full-data analysis again as a new attempt",
  "project tune-show" = "Show a tuning inventory or report",
  "project tune-export" = "Write a new standalone bundle of a tuning sweep's selected run",
  "project verify" = "Verify a project's manifests, payloads and refs",
  "project ls" = "List a project's manifests and refs",
  "project find" = "Find the projects under a directory",
  "project show" = "Show one project manifest by id or name",
  "project artifact" = "Print a run's artifact of one kind, checked against its digest",
  "project compare" = "Compare candidate attempts with a reference attempt and record the comparison",
  "project decide" = "Record a decision over a comparison",
  "project runs" = "The run table of a project",
  "project export" = "Export a project as an archive directory",
  "project import" = "Import a project archive into a store",
  "project transform" = "Record a transformation of a project revision",
  "project compose" = "Record a composition of project revisions",
  "project transfer" = "Record a warm start from a fit attempt's estimates",
  "project extract" = "Write a project revision's model package to a file",
  "project lineage" = "The lineage of a project revision",
  "project stale" = "Analyses on corrected data and whether they were recomputed",
  "project gc" = "Collect the outputs of runs no root reaches, as a dry run unless applied",
  "project add-theme" = "Record a plot theme in a project",
  "project validate-plotset" = "Check a plotset document against the project without recording it",
  "project add-plotset" = "Record a plotset in a project",
  "project render-plotset" = "Draw a plotset's plots from the project's runs and record their figures",
  "project starter-kinds" = "List the kinds of starter plotset",
  "project starter-plotset" = "Write a starter plotset: a fit's diagnostics, a FREM analysis's figures or a covariate search's",
  "project figures" = "List a project's figures",
  "project figure-status" = "Move a figure forward in its lifecycle",
  "project verify-figure" = "Verify figures by drawing them again from their manifests",
  "project resolve-figure" = "Find the figure a short id, ref or detached file names",
  "project export-figure" = "Write one export of a figure, verified",
  "frem construct" = "Construct a FREM package from a base model and declared covariates",
  "postre bank" = "Bank subject Laplace terms at design points of a base fit (research)",
  "postre check" = "Check a PostRe subject-surface bank from its file",
  "postre surface" = "Fit subject surfaces to a PostRe bank with their support certificate",
  "postre select" = "Select covariate structures on the recycled objective (research)",
  "postre stepwise" = "Recycled stepwise covariate selection on a PostRe bank (research)",
  "postre lasso" = "Recycled group LASSO covariate selection on a PostRe bank (research)",
  "postre search" = "COSSAC-like or SAMBA-like covariate selection on a PostRe draw bank (research)",
  "postre full-model" = "Read the full covariate model on a PostRe bank as effect sizes (research)",
  "postre frem" = "Fit FREM on a PostRe draw bank (research)",
  "postre library" = "Search a sparse effect-function library on a PostRe draw bank (research)",
  "aggregate check" = "Check a population description and aggregation request against a model and events (research)",
  "aggregate moments" = "Integrate each arm's moments over its declared population law (research)",
  "aggregate evaluate" = "Evaluate the nested aggregate objective and its gradient (research)",
  "aggregate fit" = "Fit a model to arm means and individual records by the nested aggregate objective (research)",
  "aggregate simulate" = "Simulate arm means and individual records from a population description (research)",
  "qsp compile" = "Compile a QSP protocol, its measurements and a calibration request into one event document",
  "exchange sbml-import" = "Import an SBML Core document as a model package with a translation certificate",
  "exchange sbml-export" = "Export a generic_ode model package as SBML with a translation certificate",
  "qsp simulate" = "Simulate each experiment of a QSP protocol at its output times, or a fit's residual and trajectory view",
  "qsp fit" = "Fit a QSP protocol's calibration experiments under its declared objective",
  "qsp profile" = "Profile a QSP calibration's declared objective and classify its local rank",
  "qsp cohort" = "Draw QSP virtual patients and hold each to the declared plausibility rules",
  "pbpk compile" = "Compile PBPK system, compound and model documents into an ordinary generic_ode model package",
  "pbpk audit" = "Audit a PBPK model's flow closure, units, reactions and mass ledger along a protocol",
  "pbpk trial" = "Simulate a PBPK protocol's arms and report exposure metrics and paired ratios",
  "pbpk population" = "Draw a PBPK virtual population and hold each candidate to the declared rules",
  "pbpk calibrate" = "Calibrate a PBPK model's declared parameters to measurements under a named objective",
  "pbpk credibility" = "Run a PBPK credibility plan's verification and validation activities and write its report",
  "qsp vpop" = "Weight a QSP cohort's accepted virtual patients to declared population targets",
  "qsp sensitivity" = "Global sensitivity of one QSP protocol output over the model's chart coordinates",
  "qsp surrogate-cohort" = "Screen a QSP cohort's candidates by Gaussian-process surrogates of the rules (research)",
  "qsp posterior" = "Sample the posterior of a QSP calibration's parameters under a declared prior",
  "qsp pareto" = "Calibrate a QSP protocol with its experiments' or endpoints' costs held apart",
  "qsp abc" = "Calibrate one QSP patient by approximate Bayesian computation with sequential Monte Carlo (research)",
  "exchange petab-import" = "Import a PEtab v2 problem as a QSP model, protocol, measurement set and calibration request",
  "exchange omex-export" = "Export a QSP protocol's simulations as a COMBINE archive with SED-ML",
  "structural-identifiability" = "Test the structural identifiability of a generic_ode model's unknowns",
  "spatial-refinement" = "Check a spatial field's declared mesh against twice and four times as many cells",
  "reduce trace" = "Trace the weakest direction of a model's QoI manifold to a candidate boundary",
  "reduce limit" = "Compile, calibrate and gate a declared limit of a traced boundary",
  "discriminate check" = "Check a model-discrimination request against two models and the events (research)",
  "discriminate apply" = "Judge one observed dataset between two models by the request's rule (research)",
  "discriminate study" = "Simulate and refit a model pair's operating characteristics (research)",
  "discriminate mapped" = "Mapped power of a model pair from one large fit pair (research)",
  "discriminate parametric" = "Parametric power of a nested pair by estimated and local noncentrality (research)",
  "discriminate geometry" = "Report the separation and tested-direction diagnostics of a model pair (research)",
  "postre projpred" = "Projection predictive covariate selection on a PostRe draw bank (research)",
  "postre refit" = "Refit the structures a PostRe selection names under LaplaceContinuous",
  "postre export" = "Write a selected structure's model, shrinkage prior and held request for a direct fit (research)",
  "postre decide" = "A declared selection decision from a posterior sample's draws (research)",
  "held-out-density" = "Held-out subjects' log predictive density under a posterior sample or a fit",
  "frem report" = "Report a fitted FREM model's covariate subsets",
  "frem simulate" = "Simulate a FREM model under a named experiment",
  "frem predict" = "Predict a FREM model's subjects from their history up to a cutoff",
  "prior check" = "Resolve a population prior against a model and report each factor",
  "prior predictive" = "Simulate what a population prior implies for the data",
  "prior from-fit" = "Make a population prior from an earlier fit, by digest",
  "prior policy" = "Derive a population prior from a base prior by a declared policy",
  "document schemas" = "List the registered contracts and the commands that read them",
  "document show" = "Explain a contract, or show a document beside its contract",
  "document check" = "Check a document by layer: schema, typed reader, owner, context",
  "document new" = "Start a draft of a contract",
  "document open" = "Start a draft from an existing document",
  "document set" = "Write one value at a pointer of a draft",
  "document unset" = "Remove a field from a draft",
  "document choose" = "Choose an alternative of a union in a draft",
  "document insert" = "Insert an array element in a draft",
  "document remove" = "Remove an array element or a field from a draft",
  "document move" = "Move a value within a draft",
  "document import" = "Place a JSON value whole at a pointer of a draft",
  "document apply" = "Apply a list of draft operations, all or none",
  "document status" = "Report what a draft lacks and the commands that move it on",
  "document prompt" = "Take one step of guided entry on a draft",
  "document export" = "Write a draft's document through the check gate",
  "document migrate" = "Rewrite a document of an older version as the current one",
  "plot timeline" = "Build an event-timeline figure from an event document or run bundle",
  "plot observations" = "Build an observations figure, with a fit's predictions drawn over it",
  "plot residuals" = "Build a residual figure from a diagnostics report or run bundle",
  "plot goodness-of-fit" = "Build an observations-against-predictions figure from a diagnostics report or run bundle",
  "plot shrinkage" = "Build an eta-shrinkage figure from a diagnostics report or run bundle",
  "plot random-effects" = "Build a figure of the random effects' estimates against their prior",
  "plot simulation" = "Build a simulated-observations figure from a simulation report or run bundle",
  "plot trace" = "Build a fit-trace figure from a fit result or run bundle",
  "plot posterior-trace" = "Build a figure of a posterior sample's retained draws by chain",
  "plot residual-histogram" = "Build a residual distribution figure with the standard normal density",
  "plot residual-qq" = "Build a normal QQ figure of a residual",
  "plot forest" = "Build a figure of estimates with qualified intervals from uncertainty reports",
  "plot correlation" = "Build a correlation figure of the estimates",
  "plot spectrum" = "Build a figure of the metric's eigenvalue spectrum",
  "plot comparison" = "Build a figure of a project comparison: estimates, spectra or subject terms",
  "plot slice" = "Build a figure of the objective along an exploration's grid or a geometry report's probes",
  "plot vectors" = "Build a figure of a report's typed vectors: differentials, tangents, steps or eigenaxes",
  "plot decision" = "Build a figure of a multi-objective decision report's candidates",
  "plot surface" = "Build a 3-D surface figure of a quantity over a complete grid: an exploration's objective or a decision criterion",
  "plot frames" = "Draw each frame of a figure with a frame axis alone, in the declared order",
  "plot sensitivity" = "Build a figure of a local sensitivity report: against time, or a tornado",
  "plot trajectories" = "Build a figure of simulated trajectories",
  "plot qsp-fit" = "Build a figure of a QSP fit's trajectories, records and bands",
  "plot envelope" = "Build a figure of simulated quantiles by time",
  "plot ridgeline" = "Build a time ridgeline of simulated distributions, time running down",
  "plot exposure-forest" = "Build a forest of exposure ratios by scenario against a reference",
  "plot covariate-effects" = "Build a figure of covariate effects: a forest, a ridgeline of draws, both combined, or an effect profile",
  "plot frem-variability" = "Build a figure of a FREM model's remaining variability by conditioning subset",
  "plot covariate-search" = "Build a figure of a covariate search's path or candidate evidence",
  "plot covariate-correlation" = "Build a correlation matrix of observed covariates or of a FREM model's joint block",
  "plot vpc" = "Build a visual predictive check figure from its summary",
  "plot nca-check" = "Build an NCA predictive check figure from its summary",
  "plot model-map" = "Build a figure of a model's structural map: its matrix and relation ledger",
  "plot render" = "Draw a figure as SVG or PNG under a theme, a 3-D scene through its camera or from above",
  "plot validate" = "Check a figure against the plot specification",
  "plot migrate" = "Read a figure of any known version and write it as v1alpha2",
  "plot theme" = "Print a built-in plot theme",
  "model new" = "Write a new model package, from a template or empty",
  "model show" = "Print a model package as a reader sees it",
  "model check" = "Compile a model package and report the outcome",
  "model kinds" = "List the structural component kinds and their fields",
  "model templates" = "List the templates a new model can start from",
  "model expand" = "Expand a model source and its Lua modules into an ordinary model package",
  "model apply" = "Apply typed operations to a model package",
  "model apply-network" = "Apply one checked network edit: a network and every expression that calls it",
  "model patch" = "Apply an RFC 6902 patch to a model package",
  "model add-parameter" = "Declare a population parameter",
  "model set-parameter" = "Change a population parameter's value, unit or domain",
  "model remove-parameter" = "Remove a population parameter",
  "model status" = "Report what a model under construction still lacks",
  "model explain" = "Say what a component, likelihood, expression node or operation takes",
  "model review" = "Review what a model means before it is fit",
  "model coordinates" = "List what a fit of a model would step, and a request's limits on it",
  "model add-structural" = "Declare a structural parameter with its individual parameter and random effect",
  "model set-residual-error" = "Replace an endpoint's residual error with a built-in normal kind",
  "model add-covariate-effect" = "Add a power, linear or exponential covariate effect",
  "model add-covariate-term" = "Add a covariate term on a chart with one coefficient per function",
  "model add-effect" = "Add a random effect to a block",
  "model remove-effect" = "Remove a random effect",
  "model set-covariance" = "Set a covariance cell of a random-effect block",
  "model add-individual" = "Declare an individual parameter from an expression written as text",
  "model set-expression" = "Replace an individual parameter's expression",
  "model remove-individual" = "Remove an individual parameter",
  "model add-component" = "Set the model's structural component",
  "model add-endpoint" = "Add an endpoint with its likelihood",
  "model remove-endpoint" = "Remove an endpoint",
  "model add-trajectory" = "Add a FREM curve trajectory of a covariate measured with error over time",
  "model relate" = "Relate parameters: same, a factor or an ordering through an auxiliary",
  "model remove-relation" = "Remove a parameter relation",
  "model add-mixture" = "Introduce a population mixture whose classes split named parameters",
  "model remove-mixture" = "Remove the population mixture, keeping one class's branch of every read",
  "model add-hidden-chain" = "Declare a hidden chain several endpoints share, written as text",
  "model add-iov-lumped" = "Add lumped occasion effects on an individual parameter",
  "model remove-hidden-chain" = "Remove a hidden chain no endpoint is a member of",
  "model add-reaction" = "Declare a reaction of a generic_ode component",
  "model remove-reaction" = "Remove a declared reaction of a generic_ode component",
  "model add-assignment" = "Declare a state assignment of a generic_ode component",
  "model remove-assignment" = "Remove a declared state assignment of a generic_ode component",
  "model derive-derivatives" = "Write a generic_ode component's derivatives from its declared reactions",
  "model add-model-event" = "Declare a model-event rule, written as text",
  "model remove-model-event" = "Remove a model-event rule no other rule is triggered by",
  "model add-model-event-register" = "Declare a model-event register the rules remember",
  "model remove-model-event-register" = "Remove a model-event register",
  "model add-network" = "Declare a feed-forward network with its weights drawn by a seeded Glorot recipe",
  "model add-output" = "Declare an output port of the model's interface from an expression",
  "model remove-output" = "Remove an output port no endpoint observes",
  "model add-input" = "Declare an input port naming a covariate the model reads",
  "model remove-input" = "Remove an input port",
  "model set-block-structure" = "Declare or remove a block-diagonal structure of a random-effect block",
  "model set-imputation" = "Declare how a covariate is imputed between its series values",
  "model set-level" = "Set the level a random-effect block is drawn at",
  "model add-occasion-effect" = "Add an occasion-level random effect on an individual parameter",
  "model set-dose-value" = "Set a dose-value slot's source",
  "model rename" = "Rename an id of one class everywhere the package reads it",
  "project set-ref" = "Point a project name at a manifest id",
  "project remove-ref" = "Remove a project name",
  "job submit" = "Submit a mantra command as a detached job",
  "job list" = "List the jobs under a jobs root",
  "job status" = "Report one job's records and state",
  "job attach" = "Reattach to a job until its command has ended",
  "job cancel" = "Request a job's cancellation",
  "job reconcile" = "Record a lost job's exit, or resolve an uncertain remote submission",
  "job sync" = "Bring a job at another site up to date",
  "job retrieve" = "Copy a remote job's verified result back",
  "site check" = "Check an execution site described by a profile"
)

# Roxygen markdown: escape what Rd or roxygen would read as markup (it escapes `%` itself),
# outside code spans only, where markdown reads no escapes and roxygen quotes the text itself.
escape_plain <- function(text) {
  text <- gsub("\\", "\\\\", text, fixed = TRUE)
  text <- gsub("{", "\\{", text, fixed = TRUE)
  text <- gsub("}", "\\}", text, fixed = TRUE)
  text <- gsub("[", "\\[", text, fixed = TRUE)
  text <- gsub("]", "\\]", text, fixed = TRUE)
  gsub("@", "@@", text, fixed = TRUE)
}

escape <- function(text) {
  spans <- gregexpr("`[^`\n]*`", text)[[1]]
  if (spans[[1]] == -1L) {
    return(escape_plain(text))
  }
  lengths <- attr(spans, "match.length")
  out <- character()
  position <- 1L
  for (index in seq_along(spans)) {
    start <- spans[[index]]
    out <- c(out, escape_plain(substr(text, position, start - 1L)),
      substr(text, start, start + lengths[[index]] - 1L))
    position <- start + lengths[[index]]
  }
  paste(c(out, escape_plain(substr(text, position, nchar(text)))), collapse = "")
}

# The catalog's help cites the MANTRA issues a behaviour came from. R help leaves those out and
# keeps the rest of a parenthesis: a schema name, a design page or a method's authors.
issue_reference <- paste0(
  "[Ii]ssues? #[0-9]+(?:(?:, | and )#[0-9]+)*",
  "(?: (?:follow-up|stages? [0-9a-z-]+|axis [0-9]+ item [0-9A-Za-z]+))?",
  "(?:, (?:slice|stages?|gate|phase|Stage|PDE slice) [0-9A-Za-z-]+)*"
)

without_history <- function(text) {
  drop <- function(pattern, replacement, x) gsub(pattern, replacement, x, perl = TRUE)
  # A sentence opened by its issue number starts at the next word.
  text <- drop("(^|\\n|[.] )Issue #[0-9]+(?: [(]gate [A-Z0-9]+[)])?: (.)", "\\1\\U\\2", text)
  text <- drop("[,;] #[0-9]+'s staged pipeline", "", text)
  text <- drop(" #[0-9]+(?= derived metrics)", "", text)
  text <- drop(issue_reference, "", text)
  text <- drop("[(]#[0-9]+[)]", "()", text)
  text <- drop("[(]\\s*[,;:]\\s*", "(", text)
  text <- drop("\\s*[,;:]\\s*[)]", ")", text)
  text <- drop("[ \n]*(?<![A-Za-z0-9_.])[(]\\s*[)]", "", text)
  if (grepl("[Ii]ssues? #|#[0-9]{2,}", text)) {
    stop("an issue reference is left in the help text: ", text)
  }
  text
}

roxygen_lines <- function(text) {
  if (is.null(text) || !nzchar(text)) {
    return(character())
  }
  lines <- unlist(strsplit(escape(without_history(text)), "\n", fixed = TRUE))
  paste0("#' ", lines)
}

output_arguments <- c(
  "output", "report_output", "record", "uncertainty_output", "bundle", "out_dir",
  "output_dir", "solver_telemetry"
)

describe <- function(arg) {
  flag <- if (is.null(arg$positional)) sprintf("`--%s`", arg$long) else "positional"
  kind <- if (identical(arg$action, "set_true")) {
    "`TRUE` or `FALSE`"
  } else if (identical(arg$value_type, "path") && arg$id %in% output_arguments) {
    "A path the command writes"
  } else if (identical(arg$value_type, "path") && identical(arg$id, "source")) {
    "A path, or a data frame (written as CSV)"
  } else if (identical(arg$value_type, "path")) {
    "A path, or an R object (a MANTRA result, a list, a `mantra_model`)"
  } else if (!is.null(arg$value_name) && grepl("=", arg$value_name, fixed = TRUE)) {
    sprintf("`%s` strings, or a named vector", arg$value_name)
  } else if (identical(arg$min_values, 0L)) {
    sprintf("A %s, or `TRUE` for the bare flag", arg$value_type)
  } else {
    switch(arg$value_type,
      integer = "A whole number",
      number = "A number",
      logical = "`TRUE` or `FALSE`",
      "A string"
    )
  }
  if (identical(arg$action, "append")) kind <- paste(kind, "(several allowed)")
  default <- if (length(arg$default_values)) {
    sprintf(" CLI default `%s`.", paste(unlist(arg$default_values), collapse = ", "))
  } else {
    ""
  }
  values <- if (length(arg$possible_values)) {
    sprintf(" One of %s.", paste0("`", unlist(arg$possible_values), "`", collapse = ", "))
  } else {
    ""
  }
  required <- if (isTRUE(arg$required) || (!is.null(arg$positional) && !identical(arg$required, FALSE))) " Required." else ""
  help <- if (is.null(arg$help)) "" else paste0(" ", arg$help)
  help <- sub("a program built without a device back end (the R package)",
    "an executable built without a device back end", help, fixed = TRUE)
  # The contracts the argument reads, from the document catalog (issue #384).
  reads <- if (length(arg$documents)) {
    # The sentence before it ends with its stop.
    if (nzchar(help) && !grepl("[.!?]$", help)) help <- paste0(help, ".")
    sprintf(" Reads %s (`mantra_document_show()`).",
      paste0("`", unlist(arg$documents), "`", collapse = ", "))
  } else {
    ""
  }
  paste0(kind, " (", flag, ").", required, default, values, help, reads)
}

# The verified credits of the methods a command runs, as a Credit section and
# @references; `mantra_references()`'s own page lists every credited work.
credit_lines <- function(credits) {
  keys <- vapply(credits, function(credit) credit$key, "")
  citations <- vapply(credits, function(credit) credit$citation, "")[!duplicated(keys)]
  unlist(lapply(seq_along(citations), function(index) {
    c(if (index > 1L) "#'", roxygen_lines(citations[[index]]))
  }))
}

credit_docs <- function(entry) {
  if (identical(entry$name, "references")) {
    credits <- unlist(lapply(spec$commands, function(command) command$credits), recursive = FALSE)
    if (!length(credits)) return(character())
    keys <- vapply(credits, function(credit) credit$key, "")
    credits <- credits[order(keys)]
    listed <- paste0("`", sort(unique(keys), method = "radix"), "`", collapse = ", ")
    return(c(
      "#' @section Keys:",
      roxygen_lines(paste0("The keys of the works under References: ", listed, ".")),
      "#' @references", credit_lines(credits)
    ))
  }
  credits <- entry$credits
  if (!length(credits)) return(character())
  methods <- unique(vapply(credits, function(credit) credit$method, ""))
  section <- vapply(methods, function(method) {
    mine <- Filter(function(credit) identical(credit$method, method), credits)
    roles <- vapply(mine, function(credit) sprintf("`%s` (%s)", credit$key, gsub("_", " ", credit$role)), "")
    sprintf("`%s`: %s; `mantra_references(\"%s\")`.", method, paste(roles, collapse = ", "), method)
  }, "")
  c(
    "#' @section Credit:",
    "#' Published methods this command runs. [mantra_references()] gives the passage of each work",
    "#' that supports the credit.",
    "#'",
    unlist(lapply(section, function(line) c(roxygen_lines(paste0("- ", line))))),
    "#' @references", credit_lines(credits)
  )
}

# A command group's leaf is named by two words in the spec (`project init`); its function is
# `mantra_project_init`, and `mantra_run()` splits the words back into argv.
function_name <- function(command) paste0("mantra_", gsub("[- ]", "_", command))

# The document commands that write a draft return it, to pass to the next edit.
draft_edits <- paste("document", c(
  "new", "open", "set", "unset", "choose", "insert", "remove", "move", "import", "apply"
))

# What the function returns, by what the command's stdout is (see `mantra_run()`).
returns <- function(entry) {
  name <- function_name(entry$name)
  kind <- if (is.null(entry$result)) "report" else entry$result
  # As in R/invoke.R: the catalog calls `update-check` a report and it prints text.
  if (identical(entry$name, "update-check")) kind <- "text"
  if (entry$name %in% draft_edits) {
    return(sprintf("The draft, a `mantra_document` that is also of class `%s`.", name))
  }
  switch(kind,
    model = sprintf(paste(
      "A `%s` result. When the command wrote a model package, the result is also a",
      "`mantra_model` that can be passed as `model`."
    ), name),
    text = sprintf(paste(
      "The printed text, of class `%s` and `mantra_text`. With `format = \"json\"`, where the",
      "command has it, a `mantra_result` of class `%s`."
    ), name, name),
    artifact = sprintf(paste(
      "A `mantra_result` of class `%s` for a JSON artifact, or the text of any other artifact",
      "(class `mantra_text`)."
    ), name),
    file = sprintf("The record of the file written, a `mantra_result` of class `%s`.", name),
    sprintf("The report, a `mantra_result` of class `%s`.", name)
  )
}

generate <- function(entry) {
  arguments <- entry$arguments
  positional <- Filter(function(arg) !is.null(arg$positional), arguments)
  positional <- positional[order(vapply(positional, function(arg) arg$positional, numeric(1)))]
  required <- Filter(function(arg) is.null(arg$positional) && isTRUE(arg$required), arguments)
  optional <- Filter(function(arg) is.null(arg$positional) && !isTRUE(arg$required), arguments)
  ordered <- c(positional, required, optional)
  formal <- vapply(ordered, function(arg) {
    # A positional the parser does not require (`model explain`'s KIND, `model set-covariance`'s
    # VALUE beside `--correlation`) is left out when `NULL`.
    if (isTRUE(arg$required) || (!is.null(arg$positional) && !identical(arg$required, FALSE))) {
      arg$id
    } else if (identical(arg$action, "set_true")) {
      paste0(arg$id, " = FALSE")
    } else {
      paste0(arg$id, " = NULL")
    }
  }, "")
  formal <- c(formal, "solver = NULL", "solver_telemetry = NULL", "progress = NULL")
  title <- titles[[entry$name]]
  about <- if (!is.null(entry$about)) roxygen_lines(entry$about)
  docs <- c(
    paste0("#' ", title),
    "#'",
    if (length(about)) c(about, "#'"),
    sprintf("#' The command is `mantra %s`. [mantra_run()] describes how arguments, defaults,", entry$name),
    "#' input objects and output files work in every command function.",
    "#'",
    unlist(lapply(ordered, function(arg) {
      lines <- roxygen_lines(describe(arg))
      lines[[1]] <- sub("^#' ", sprintf("#' @param %s ", arg$id), lines[[1]])
      lines
    })),
    "#' @param solver Solver and device settings from [mantra_solver()].",
    "#' @param solver_telemetry A file for solver cost measurements (`--solver-telemetry`).",
    "#' @param progress Live status settings from [mantra_progress()].",
    paste0("#' @return ", returns(entry)),
    sprintf("#' @seealso `mantra_cli_help(\"%s\")` prints the command line help.", entry$name),
    credit_docs(entry),
    "#' @export"
  )
  values <- paste0(vapply(ordered, function(arg) sprintf("%s = %s", arg$id, arg$id), ""), collapse = ",\n    ")
  body <- c(
    sprintf("%s <- function(", function_name(entry$name)),
    paste0("    ", formal, c(rep(",", length(formal) - 1L), ") {")),
    sprintf("  mantra_run(\"%s\",", entry$name),
    if (length(ordered)) sprintf("    list(\n    %s\n    ),", values) else "    list(),",
    "    solver = solver,",
    "    solver_telemetry = solver_telemetry,",
    "    progress = progress,",
    "    call = sys.call()",
    "  )",
    "}"
  )
  c(docs, body, "")
}

generate_solver <- function(globals) {
  # Status presentation flags reach R through `mantra_progress()` (R/progress.R), not here.
  status <- c("solver_telemetry", local({
    env <- new.env()
    sys.source(file.path("R", "progress.R"), env)
    env$progress_flags
  }))
  globals <- Filter(function(arg) !(arg$id %in% status), globals)
  docs <- c(
    "#' Solver and device settings",
    "#'",
    "#' Sets ODE solver methods and tolerances, or the hardware that solves batches of models, for",
    "#' the `solver` argument of a command function. These are the global options of the `mantra`",
    "#' command line. Set an argument to `NULL` to use the CLI default.",
    "#'",
    unlist(lapply(globals, function(arg) {
      lines <- roxygen_lines(describe(arg))
      lines[[1]] <- sub("^#' ", sprintf("#' @param %s ", arg$id), lines[[1]])
      lines
    })),
    "#' @return A `mantra_solver` list.",
    "#' @export"
  )
  ids <- vapply(globals, function(arg) arg$id, "")
  body <- c(
    "mantra_solver <- function(",
    paste0("    ", ids, " = NULL", c(rep(",", length(ids) - 1L), ") {")),
    sprintf("  settings <- list(%s)", paste0(ids, " = ", ids, collapse = ", ")),
    "  structure(settings[!vapply(settings, is.null, logical(1))], class = \"mantra_solver\")",
    "}"
  )
  c(docs, body, "")
}

missing <- setdiff(
  vapply(spec$commands, function(entry) entry$name, ""),
  c(names(titles), skipped)
)
if (length(missing)) stop("no title for: ", paste(missing, collapse = ", "))

lines <- c(
  "# Generated by tools/generate-commands.R from mantra_command_spec(); do not edit.",
  sprintf("# mantra CLI %s.", spec$version),
  "",
  generate_solver(spec$global),
  unlist(lapply(Filter(function(entry) !(entry$name %in% skipped), spec$commands), generate))
)
text <- paste0(paste(lines, collapse = "\n"), "\n")
target <- file.path("R", "commands.R")
if (check) {
  current <- if (file.exists(target)) paste0(paste(readLines(target), collapse = "\n"), "\n") else ""
  if (!identical(current, text)) {
    stop("R/commands.R is out of date; run Rscript tools/generate-commands.R")
  }
  cat("R/commands.R is current\n")
} else {
  writeLines(text, target, sep = "")
  cat("wrote", target, "\n")
}
