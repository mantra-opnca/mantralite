# The examples of the generated and copied help pages. Those files (R/commands.R, R/invoke.R and
# the others tools/sync-upstream.R lists) are never edited here, so an example is written in a
# block of its own that joins the page by `@rdname`.
#
# An example runs a command only where the executable is installed, writes only below tempdir(),
# uses at most two threads and takes a second or two. `just document` after a change.

# ---- Read, check and fit ----

#' @name mantra_model
#' @rdname mantra_model
#' @examplesIf mantralite::mantra_cli_available()
#' model <- system.file("extdata", "simple.model.json", package = "mantralite")
#' package <- mantra_model(model)
#' package
NULL

#' @name mantra_inspect_model
#' @rdname mantra_inspect_model
#' @examplesIf mantralite::mantra_cli_available()
#' model <- system.file("extdata", "simple.model.json", package = "mantralite")
#' names(mantra_inspect_model(model))
NULL

#' @name mantra_validate_data
#' @rdname mantra_validate_data
#' @examplesIf mantralite::mantra_cli_available()
#' events <- system.file("extdata", "simple.events.json", package = "mantralite")
#' checked <- mantra_validate_data(events)
#' length(checked$subjects)
NULL

#' @name mantra_bind_data
#' @rdname mantra_bind_data
#' @examplesIf mantralite::mantra_cli_available()
#' study <- system.file("extdata", "study", package = "mantralite")
#' report <- tempfile(fileext = ".json")
#' events <- mantra_bind_data(file.path(study, "study.csv"),
#'   binding = file.path(study, "binding.json"), report_output = report)
#'
#' # What the rows became.
#' unlist(mantra_read_result(report)$state_counts)
NULL

#' @name mantra_units
#' @rdname mantra_units
#' @examplesIf mantralite::mantra_cli_available()
#' mantra_units("mg/L", to = "ng/mL")$factor
NULL

#' @name mantra_fit
#' @rdname mantra_fit
#' @examplesIf mantralite::mantra_cli_available()
#' model <- system.file("extdata", "simple.model.json", package = "mantralite")
#' events <- system.file("extdata", "simple.events.json", package = "mantralite")
#' bundle <- tempfile("fit-")
#' fit <- mantra_fit(model, events, threads = 2, bundle = bundle)
#'
#' # A fit that reaches the iteration limit is returned without an error.
#' fit$converged
#' mantra_parameters(fit)[, c("parameter", "estimate", "rse_percent")]
NULL

#' @name mantra_verify_bundle
#' @rdname mantra_verify_bundle
#' @examplesIf mantralite::mantra_cli_available()
#' model <- system.file("extdata", "simple.model.json", package = "mantralite")
#' events <- system.file("extdata", "simple.events.json", package = "mantralite")
#' bundle <- tempfile("simulation-")
#' simulation <- mantra_simulate(model, events, seed = 1, bundle = bundle)
#' mantra_verify_bundle(bundle)$valid
NULL

#' @name mantra_uncertainty
#' @rdname mantra_uncertainty
#' @examplesIf mantralite::mantra_cli_available()
#' model <- system.file("extdata", "simple.model.json", package = "mantralite")
#' events <- system.file("extdata", "simple.events.json", package = "mantralite")
#' fit <- mantra_read_result(
#'   system.file("extdata", "simple.fit.json", package = "mantralite"), "fit"
#' )
#' uncertainty <- mantra_uncertainty(model, events, fit_result = fit, draws = 100, threads = 2)
#' uncertainty$qualification$qualified
#' mantra_parameters(uncertainty)[, c("parameter", "estimate", "lower", "upper")]
NULL

#' @name mantra_diagnostics
#' @rdname mantra_diagnostics
#' @examplesIf mantralite::mantra_cli_available()
#' model <- system.file("extdata", "simple.model.json", package = "mantralite")
#' events <- system.file("extdata", "simple.events.json", package = "mantralite")
#' diagnostics <- mantra_diagnostics(model, events)
#' names(diagnostics$residuals[[1]])
NULL

#' @name mantra_evaluate_population
#' @rdname mantra_evaluate_population
#' @examplesIf mantralite::mantra_cli_available()
#' model <- system.file("extdata", "simple.model.json", package = "mantralite")
#' events <- system.file("extdata", "simple.events.json", package = "mantralite")
#' names(mantra_evaluate_population(model, events))
NULL

#' @name mantra_information
#' @rdname mantra_information
#' @examplesIf mantralite::mantra_cli_available()
#' model <- system.file("extdata", "simple.model.json", package = "mantralite")
#' events <- system.file("extdata", "simple.events.json", package = "mantralite")
#' names(mantra_information(model, events, threads = 2))
NULL

# ---- Simulate ----

#' @name mantra_simulate
#' @rdname mantra_simulate
#' @examplesIf mantralite::mantra_cli_available()
#' model <- system.file("extdata", "simple.model.json", package = "mantralite")
#' events <- system.file("extdata", "simple.events.json", package = "mantralite")
#' fit <- mantra_read_result(
#'   system.file("extdata", "simple.fit.json", package = "mantralite"), "fit"
#' )
#' # At the estimates of a fit; without `fit`, at the values in the model file.
#' simulation <- mantra_simulate(model, events, fit = fit, replicates = 2, seed = 1)
#' simulation$records[[1]]$prediction
NULL

#' @name mantra_vpc
#' @rdname mantra_vpc
#' @examplesIf mantralite::mantra_cli_available()
#' model <- system.file("extdata", "simple.model.json", package = "mantralite")
#' events <- system.file("extdata", "simple.events.json", package = "mantralite")
#' fit <- mantra_read_result(
#'   system.file("extdata", "simple.fit.json", package = "mantralite"), "fit"
#' )
#' study <- system.file("extdata", "study", package = "mantralite")
#' simulation <- mantra_simulate(model, events, fit = fit,
#'   replicates = 100, seed = 1, threads = 2)
#'
#' # The request says how to bin the data and which percentiles to compare.
#' check <- mantra_vpc(model, events, simulation = simulation,
#'   request = file.path(study, "vpc.request.json"), fit = fit)
#' spec <- mantra_plot_vpc(check)
NULL

#' @name mantra_metrics
#' @rdname mantra_metrics
#' @examplesIf mantralite::mantra_cli_available()
#' model <- system.file("extdata", "simple.model.json", package = "mantralite")
#' events <- system.file("extdata", "simple.events.json", package = "mantralite")
#' request <- list(
#'   schema_version = "mantra.derived-metric-request/v1alpha1",
#'   target = list(endpoint = "DV"),
#'   trajectory = list(kind = "continuous_prediction",
#'     window = list(start = 0, end = 24), event_side = "after"),
#'   metrics = list(list(id = "auc", kind = "integral"), list(id = "cmax", kind = "maximum"))
#' )
#'
#' # For a typical person, at the values in the model file.
#' exposure <- mantra_metrics(model, events, request = request)
#' exposure$results[[1]]$metrics[[1]]$value
NULL

#' @name mantra_generate_events
#' @rdname mantra_generate_events
#' @examplesIf mantralite::mantra_cli_available()
#' study <- system.file("extdata", "study", package = "mantralite")
#' report <- tempfile(fileext = ".json")
#' people <- mantra_generate_events(file.path(study, "population.request.json"),
#'   report_output = report)
#' mantra_population_covariates(report)
NULL

# ---- Figures ----

#' @name mantra_plot_render
#' @rdname mantra_plot_render
#' @examplesIf mantralite::mantra_cli_available()
#' fit <- mantra_read_result(
#'   system.file("extdata", "simple.fit.json", package = "mantralite"), "fit"
#' )
#' spec <- mantra_plot_trace(fit)
#' file <- tempfile(fileext = ".svg")
#' drawn <- mantra_plot_render(spec, format = "svg", output = file)
#' file.exists(file)
NULL

#' @name mantra_plot_trace
#' @rdname mantra_plot_trace
#' @examplesIf mantralite::mantra_cli_available()
#' fit <- mantra_read_result(
#'   system.file("extdata", "simple.fit.json", package = "mantralite"), "fit"
#' )
#' spec <- mantra_plot_trace(fit)
#' spec$title
NULL

#' @name mantra_plot_observations
#' @rdname mantra_plot_observations
#' @examplesIf mantralite::mantra_cli_available()
#' events <- system.file("extdata", "simple.events.json", package = "mantralite")
#' spec <- mantra_plot_observations(events)
#' spec$title
NULL

#' @name mantra_plot_residuals
#' @rdname mantra_plot_residuals
#' @examplesIf mantralite::mantra_cli_available()
#' fit <- mantra_read_result(
#'   system.file("extdata", "simple.fit.json", package = "mantralite"), "fit"
#' )
#' # Residuals are in the diagnostics of a fit.
#' spec <- mantra_plot_residuals(fit$diagnostics, kind = "cwres", against = "time")
#' spec$title
NULL

#' @name mantra_plot_goodness_of_fit
#' @rdname mantra_plot_goodness_of_fit
#' @examplesIf mantralite::mantra_cli_available()
#' fit <- mantra_read_result(
#'   system.file("extdata", "simple.fit.json", package = "mantralite"), "fit"
#' )
#' spec <- mantra_plot_goodness_of_fit(fit$diagnostics)
#' spec$title
NULL

#' @name mantra_plot_theme
#' @rdname mantra_plot_theme
#' @examplesIf mantralite::mantra_cli_available()
#' names(mantra_plot_theme("dark"))
NULL

# ---- Models ----

#' @name mantra_model_templates
#' @rdname mantra_model_templates
#' @examplesIf mantralite::mantra_cli_available()
#' templates <- mantra_model_templates()$templates
#' vapply(templates, function(template) template$name, "")
NULL

#' @name mantra_model_new
#' @rdname mantra_model_new
#' @examplesIf mantralite::mantra_cli_available()
#' model <- tempfile(fileext = ".json")
#' mantra_model_new(model, id = "my-model", template = "one_compartment_oral")
#' mantra_model_check(model)$compiles
NULL

#' @name mantra_model_show
#' @rdname mantra_model_show
#' @examplesIf mantralite::mantra_cli_available()
#' model <- system.file("extdata", "simple.model.json", package = "mantralite")
#' mantra_model_show(model)
NULL

#' @name mantra_model_check
#' @rdname mantra_model_check
#' @examplesIf mantralite::mantra_cli_available()
#' model <- system.file("extdata", "simple.model.json", package = "mantralite")
#' mantra_model_check(model)$compiles
NULL

#' @name mantra_model_explain
#' @rdname mantra_model_explain
#' @examplesIf mantralite::mantra_cli_available()
#' mantra_model_explain("component", "one_compartment_linear")$route
NULL

#' @name mantra_model_set_parameter
#' @rdname mantra_model_set_parameter
#' @examplesIf mantralite::mantra_cli_available()
#' model <- tempfile(fileext = ".json")
#' file.copy(system.file("extdata", "simple.model.json", package = "mantralite"), model)
#'
#' # The file is changed; with `output` a new one is written instead.
#' changed <- mantra_model_set_parameter(model, "CL", value = 3.5)
NULL

#' @name mantra_model_apply
#' @rdname mantra_model_apply
#' @examplesIf mantralite::mantra_cli_available()
#' model <- tempfile(fileext = ".json")
#' file.copy(system.file("extdata", "simple.model.json", package = "mantralite"), model)
#'
#' changed <- mantra_model_apply(model, '{
#'   "kind": "add_peripheral",
#'   "clearance": {"id": "Q", "value": 2, "unit": "L/h", "domain": "positive"},
#'   "volume": {"id": "VP", "value": 30, "unit": "L", "domain": "positive"}
#' }')
#' mantra_model_check(model)$compiles
NULL

#' @name mantra_model_add_covariate_effect
#' @rdname mantra_model_add_covariate_effect
#' @examplesIf mantralite::mantra_cli_available()
#' study <- system.file("extdata", "study", package = "mantralite")
#' model <- tempfile(fileext = ".json")
#' file.copy(file.path(study, "base.model.json"), model)
#'
#' # Clearance as a power of body weight, relative to 70 kg.
#' changed <- mantra_model_add_covariate_effect(model, "CL_i", "WT",
#'   form = "power", reference = 70, coefficient = "WT_CL=0.75:1:real")
#' mantra_model_check(model)$compiles
NULL

# ---- Projects ----

#' @name mantra_project_init
#' @rdname mantra_project_init
#' @examplesIf mantralite::mantra_cli_available()
#' project <- tempfile("project-")
#' mantra_project_init(project, name = "Example")
#' list.files(project)
NULL

#' @name mantra_project_add_data
#' @rdname mantra_project_add_data
#' @examplesIf mantralite::mantra_cli_available()
#' project <- tempfile("project-")
#' mantra_project_init(project, name = "Example")
#' events <- system.file("extdata", "simple.events.json", package = "mantralite")
#' added <- mantra_project_add_data(events, project, name = "trial")
NULL

#' @name mantra_project_add_model
#' @rdname mantra_project_add_model
#' @examplesIf mantralite::mantra_cli_available()
#' project <- tempfile("project-")
#' mantra_project_init(project, name = "Example")
#' model <- system.file("extdata", "simple.model.json", package = "mantralite")
#' added <- mantra_project_add_model(model, project, name = "base")
NULL

#' @name mantra_project_submit
#' @rdname mantra_project_submit
#' @examplesIf mantralite::mantra_cli_available()
#' project <- tempfile("project-")
#' mantra_project_init(project, name = "Example")
#' model <- system.file("extdata", "simple.model.json", package = "mantralite")
#' events <- system.file("extdata", "simple.events.json", package = "mantralite")
#' mantra_project_add_model(model, project, name = "base")
#' mantra_project_add_data(events, project, name = "trial")
#' mantra_project_new_step("base-fit", project = project,
#'   revision = "base", view = "trial", command = "fit", args = c("--threads", "2"))
#' attempt <- mantra_project_submit(file.path(project, "steps", "base-fit"), wait = TRUE)
#' attempt$execution$state
NULL

#' @name mantra_project_verify
#' @rdname mantra_project_verify
#' @examplesIf mantralite::mantra_cli_available()
#' project <- tempfile("project-")
#' mantra_project_init(project, name = "Example")
#' mantra_project_verify(project)$valid
NULL

# ---- Documents and commands ----

#' @name mantra_document_show
#' @rdname mantra_document_show
#' @examplesIf mantralite::mantra_cli_available()
#' cat(head(strsplit(mantra_document_show("vpc-request"), "\n")[[1]], 8), sep = "\n")
NULL

#' @name mantra_document_check
#' @rdname mantra_document_check
#' @examplesIf mantralite::mantra_cli_available()
#' study <- system.file("extdata", "study", package = "mantralite")
#' mantra_document_check(file.path(study, "vpc.request.json"))$passed
NULL

#' @name mantra_run
#' @rdname mantra_run
#' @examplesIf mantralite::mantra_cli_available()
#' # The same as mantra_units("mg/L", to = "ng/mL").
#' mantra_run("units", list(from = "mg/L", to = "ng/mL"))$factor
NULL

#' @name mantra_solver
#' @rdname mantra_solver
#' @examplesIf mantralite::mantra_cli_available()
#' model <- system.file("extdata", "simple.model.json", package = "mantralite")
#' events <- system.file("extdata", "simple.events.json", package = "mantralite")
#' # A tighter tolerance, for a model solved as differential equations.
#' simulation <- mantra_simulate(model, events, seed = 1,
#'   solver = mantra_solver(generic_ode_rtol = 1e-8))
NULL
