# What mantra_app() starts and writes: tasks the page waits on, checked with a stand-in for the
# worker process, and the project commands, checked against a copy of MANTRA's project fixture.

# A worker that has already ended, or that never does.
stand_in <- function(finish = TRUE) {
  function(spec_path) {
    if (finish) app_job_worker(spec_path)
    alive <- !finish
    list(is_alive = function() alive, kill_tree = function() NULL, kill = function() { alive <<- FALSE; TRUE },
      read_all_error_lines = function() "the worker said this")
  }
}

test_that("a task is started, answers with its value, and reports a refusal as one", {
  root <- withr::local_tempdir()
  workspace <- app_workspace(root)
  task <- app_job_start(workspace, "Listing", "app_workspace_payload", list(FALSE), launch = stand_in())
  expect_identical(task$state, "done")
  expect_identical(task$result$root, workspace$root)
  expect_identical(app_job_state(workspace, task$id)$result$projects, list())

  refused <- app_job_start(workspace, "Reading", "app_project", list("nothing"), launch = stand_in())
  expect_identical(refused$state, "failed")
  expect_identical(refused$error$code, "NO_PROJECT")
  expect_error(app_job_state(workspace, "job-none"), class = "mantra_app_refusal")
  expect_length(app_jobs(workspace), 2L)
  expect_null(app_jobs(workspace)[[1]]$result)
})

test_that("one task runs at a time, and a running one is cancelled", {
  workspace <- app_workspace(withr::local_tempdir())
  running <- app_job_start(workspace, "Waiting", "app_workspace_payload", list(FALSE), launch = stand_in(FALSE))
  expect_identical(running$state, "running")
  refusal <- tryCatch(
    app_job_start(workspace, "Second", "app_workspace_payload", list(FALSE), launch = stand_in()),
    mantra_app_refusal = identity
  )
  expect_identical(refusal$code, "JOB_RUNNING")
  expect_identical(app_job_cancel(workspace, running$id)$state, "cancelled")
  expect_identical(app_job_start(workspace, "Third", "app_workspace_payload", list(FALSE), launch = stand_in())$state, "done")
})

test_that("a worker that ends without a value fails with what it said", {
  workspace <- app_workspace(withr::local_tempdir())
  launch <- function(spec_path) {
    list(is_alive = function() FALSE, read_all_error_lines = function() "the worker said this")
  }
  ended <- app_job_start(workspace, "Ending", "app_workspace_payload", list(FALSE), launch = launch)
  expect_identical(ended$state, "failed")
  expect_match(ended$error$message, "the worker said this")
})

test_that("the uncertainty payload is the report's own qualification, spectrum and correlation", {
  report <- read_json_file(extdata("simple.uncertainty.json"))
  payload <- app_uncertainty_payload(report)
  expect_identical(payload$qualification, report$qualification)
  expect_identical(payload$correlation$matrix, report$natural_matrix_summary$correlation)
  expect_identical(payload$spectrum$condition_number, report$metric_spectrum$condition_number)
  expect_length(payload$spectrum$directions, length(report$metric_spectrum$directions))
  first <- report$metric_spectrum$directions[[1]]
  largest <- which.max(abs(unlist(first$vector)))
  expect_identical(payload$spectrum$directions[[1]]$loadings[[1]]$parameter, report$metric_spectrum$parameters[[largest]])
  expect_identical(payload$spectrum$directions[[1]]$loadings[[1]]$value, first$vector[[largest]])
  expect_null(app_uncertainty_payload(list(status = "ok")))
})

test_that("a run that failed has a row without a result", {
  row <- app_run_row(list(attempt_id = "fit-1", command = "fit", execution_state = "failed", result = NULL), list())
  expect_null(row$objective)
  expect_identical(row$execution_state, "failed")
})

test_that("the R call an action answers with is the call that does it", {
  expect_identical(
    r_call("mantra_project_transform", "rev:1", "dir", note = NULL, name = "child"),
    'mantra_project_transform("rev:1", "dir", name = "child")'
  )
  expect_identical(r_call("f", c("a", "b"), indeterminate = TRUE), 'f(c("a", "b"), indeterminate = TRUE)')
})

test_that("a project is written through MANTRA's commands, and an unknown id never reaches one", {
  skip_on_cran()
  root <- fixture_store()
  workspace <- app_workspace(root)
  pid <- workspace$projects[[1]]$id
  path <- workspace$projects[[1]]$path
  payload <- app_project_payload(workspace, pid)
  base <- Filter(function(model) "base" %in% model$names, payload$models)[[1]]
  code_of <- function(expr) tryCatch(expr, mantra_app_refusal = function(refusal) refusal$code)

  expect_identical(code_of(app_transform(workspace, pid, "rev:none", "{}")), "UNKNOWN_ID")
  expect_identical(code_of(app_transform(workspace, pid, base$id, "not json")), "BAD_JSON")
  expect_identical(code_of(app_transform(workspace, pid, base$id, '{"kind": "set_initial"}', name = "../x")), "BAD_NAME")
  expect_identical(code_of(app_submit(workspace, pid, base$id, payload$views[[1]]$id, "rm", "step")), "BAD_COMMAND")
  expect_identical(code_of(app_submit(workspace, pid, base$id, "view:none", "fit", "step")), "UNKNOWN_ID")
  expect_identical(code_of(app_compare(workspace, pid, "none", list("none"))), "UNKNOWN_ID")
  expect_identical(code_of(app_decide(workspace, pid, "cmp:none", "why")), "UNKNOWN_ID")
  expect_identical(code_of(app_figure_status(workspace, pid, "fig:none", "final")), "UNKNOWN_ID")

  # The model of a revision is the store's object, and its uncertainty the run's own report.
  model <- app_revision_model(workspace, pid, base$id)
  expect_identical(model$id, base$model_id)
  fit <- Filter(function(run) "parameter_uncertainty_report" %in% run$artifacts, payload$runs)[[1]]
  uncertainty <- app_run_uncertainty(workspace, pid, fit$attempt_id)
  artifact <- withr::local_tempfile(fileext = ".json")
  try(mantra_project_artifact(fit$attempt_id, path, "parameter_uncertainty_report", output = artifact, progress = FALSE), silent = TRUE)
  expect_identical(uncertainty$qualification, read_json_file(artifact)$qualification)

  # A recorded transform of this project, applied again under new ids, derives a child.
  help <- app_transform_help(workspace, pid)
  expect_identical(help$examples[[1]]$text, "peripheral compartment added")
  operation <- gsub('"VP"', '"VP2"', gsub('"Q"', '"Q2"', help$examples[[1]]$json, fixed = TRUE), fixed = TRUE)
  derived <- app_transform(workspace, pid, base$id, operation, note = "a test", name = "test-child")
  expect_match(derived$code, "^mantra_project_transform\\(")
  after <- app_project_payload(workspace, pid)
  child <- Filter(function(model) "test-child" %in% model$names, after$models)[[1]]
  expect_identical(child$id, derived$revision$revision_id)
  expect_identical(unlist(child$parents), base$id)
  expect_identical(child$capture, "recorded")

  # Comparing and deciding record what MANTRA lists afterwards.
  fits <- Filter(function(run) is.numeric(run$objective), payload$runs)
  compared <- app_compare(workspace, pid, fits[[1]]$attempt_id, list(fits[[2]]$attempt_id), name = "test-compare")
  listed <- unclass(mantra_project_ls(path, progress = FALSE))
  expect_true(compared$comparison %in% vapply(listed$comparisons, function(entry) entry$comparison_id, ""))
  decided <- app_decide(workspace, pid, compared$comparison, "nothing separates them")
  listed <- unclass(mantra_project_ls(path, progress = FALSE))
  mine <- Filter(function(entry) identical(entry$decision_id, decided$decision), listed$decisions)[[1]]
  expect_identical(mine$outcome$kind, "indeterminate")
  expect_match(decided$code, "indeterminate = TRUE")
})

test_that("a submitted run is MANTRA's job, and is a run of the model when it ends", {
  skip_on_cran()
  root <- fixture_store()
  workspace <- app_workspace(root)
  pid <- workspace$projects[[1]]$id
  payload <- app_project_payload(workspace, pid)
  expect_identical(app_project_jobs(workspace, pid)$jobs, list())
  golden <- Filter(function(run) "golden" %in% run$names, payload$runs)[[1]]
  submitted <- app_submit(workspace, pid, golden$revision_id, golden$view_id, "fit", "test-fit")
  expect_match(submitted$code, "mantra_project_new_step\\(.*\nmantra_project_submit\\(")
  refusal <- tryCatch(app_submit(workspace, pid, golden$revision_id, golden$view_id, "fit", "test-fit"),
    mantra_app_refusal = identity)
  expect_identical(refusal$code, "STEP_EXISTS")
  state <- "running"
  for (attempt in seq_len(120)) {
    jobs <- app_project_jobs(workspace, pid)$jobs
    state <- jobs[[1]]$state
    if (!state %in% c("running", "queued")) break
    Sys.sleep(0.5)
  }
  expect_identical(jobs[[1]]$id, submitted$receipt$attempt_id)
  expect_identical(state, "completed")
  runs <- app_project_payload(workspace, pid)$runs
  mine <- Filter(function(run) identical(run$attempt_id, submitted$receipt$attempt_id), runs)[[1]]
  expect_identical(mine$revision_id, golden$revision_id)
  expect_true(is.numeric(mine$objective))
  expect_identical(tryCatch(app_project_job_cancel(workspace, pid, "../x"), mantra_app_refusal = function(r) r$code), "NO_JOB")
})

test_that("the sources a plot names are found in its arguments and its checks", {
  plot <- list(name = "vpc", arguments = list(list(summary_of = "base"), "--against", list(source = "refit")),
    checks = list(list(arguments = list(list(part = "model", source = "base"), "--request", list(document = "request")))))
  expect_setequal(app_plot_sources(plot), c("refit", "base"))
  expect_identical(app_plot_names(plot, "document"), "request")
  expect_identical(app_plot_sources(list(name = "none", arguments = list("--view", "path"))), character())
})

test_that("a shelf plotset draws the plots its bound sources allow, and a moved figure marks the earlier one", {
  skip_on_cran()
  root <- fixture_store()
  withr::local_envvar(R_USER_DATA_DIR = withr::local_tempdir())
  workspace <- app_workspace(root)
  pid <- workspace$projects[[1]]$id
  fit <- Filter(function(run) "golden" %in% run$names, app_project_payload(workspace, pid)$runs)[[1]]$attempt_id
  first <- app_draw(workspace, pid, "starter:fit-diagnostics", list(fit = fit))
  collected <- app_collect(workspace, pid, first$plotset, "workspace")

  # The same plotset with a second source and a plot that needs it.
  path <- app_shelf_path(workspace, collected$id)
  template <- read_json_file(path)
  kept <- length(template$plotset$plots)
  template$slots$simulation <- list(was = NULL)
  template$plotset$plots[[kept + 1L]] <- list(name = "needs-simulation", builder = "envelope",
    arguments = list(list(source = "simulation")))
  writeLines(jsonlite::toJSON(template, auto_unbox = TRUE, null = "null", digits = NA), path)

  partial <- app_draw(workspace, pid, collected$id, list(fit = fit), name = "partial")
  left_out <- Filter(function(entry) identical(entry$name, "needs-simulation"), partial$omitted)
  expect_length(left_out, 1L)
  expect_match(left_out[[1]]$reason, "no run was given for simulation")
  expect_length(partial$report$plots, kept)
  refusal <- tryCatch(app_draw(workspace, pid, collected$id, list(other = fit)), mantra_app_refusal = identity)
  expect_identical(refusal$code, "BAD_SLOT")

  figures <- Filter(function(figure) identical(figure$plotset, "partial"), app_project_payload(workspace, pid)$figures)
  expect_false(any(vapply(figures, function(figure) figure$superseded, logical(1))))
  moved <- app_figure_status(workspace, pid, figures[[1]]$id, "reviewed")
  after <- app_project_payload(workspace, pid)$figures
  earlier <- Filter(function(figure) identical(figure$id, figures[[1]]$id), after)[[1]]
  later <- Filter(function(figure) identical(figure$supersedes, figures[[1]]$id), after)[[1]]
  expect_true(earlier$superseded)
  expect_false(later$superseded)
  expect_identical(later$lifecycle, "reviewed")
})

test_that("a run submitted with its own arguments keeps them as the step's", {
  skip_on_cran()
  root <- fixture_store()
  workspace <- app_workspace(root)
  pid <- workspace$projects[[1]]$id
  golden <- Filter(function(run) "golden" %in% run$names, app_project_payload(workspace, pid)$runs)[[1]]
  submitted <- app_submit(workspace, pid, golden$revision_id, golden$view_id, "fit", "with-arguments",
    list("--max-iterations", "5"))
  analysis <- read_json_file(file.path(workspace$projects[[1]]$path, "steps", "with-arguments", "source", "analysis.json"))
  expect_identical(unlist(analysis$arguments), c("--max-iterations", "5"))
  expect_match(submitted$code, 'args = c\\("--max-iterations", "5"\\)')
})

test_that("a fit is simulated from its estimates, kept as a model, and checked by a VPC of that simulation", {
  skip_on_cran()
  root <- fixture_store()
  withr::local_envvar(R_USER_DATA_DIR = withr::local_tempdir())
  workspace <- app_workspace(root)
  pid <- workspace$projects[[1]]$id
  path <- workspace$projects[[1]]$path
  payload <- app_project_payload(workspace, pid)
  golden <- Filter(function(run) "golden" %in% run$names, payload$runs)[[1]]
  code_of <- function(expr) tryCatch(expr, mantra_app_refusal = function(refusal) refusal$code)

  # Only a simulation reads a fit, and only on the model the fit fitted.
  expect_identical(code_of(app_submit(workspace, pid, golden$revision_id, golden$view_id, "fit", "x", fit = golden$attempt_id)), "BAD_VALUE")
  other <- Filter(function(model) !identical(model$id, golden$revision_id), payload$models)[[1]]
  expect_identical(code_of(app_submit(workspace, pid, other$id, golden$view_id, "simulate", "x", fit = golden$attempt_id)), "BAD_VALUE")
  expect_false(dir.exists(file.path(path, "steps", "x")))

  submitted <- app_submit(workspace, pid, golden$revision_id, golden$view_id, "simulate", "sim-golden",
    list("--replicates", "20", "--seed", "4"), fit = golden$attempt_id)
  step <- file.path(path, "steps", "sim-golden", "source")
  kept_fit <- read_json_file(file.path(step, "analysis.json"))$requests$fit
  expect_true(file.exists(file.path(step, kept_fit)))
  expect_match(submitted$code, 'requests = "fit=estimates.json"', fixed = TRUE)
  for (attempt in seq_len(240)) {
    jobs <- app_project_jobs(workspace, pid)$jobs
    if (!jobs[[1]]$state %in% c("running", "queued")) break
    Sys.sleep(0.5)
  }
  expect_identical(jobs[[1]]$state, "completed")

  requests <- app_run_vpc_requests(workspace, pid, golden$attempt_id)$endpoints
  expect_gt(length(requests), 0L)
  expect_identical(jsonlite::fromJSON(requests[[1]]$request)$schema_version, "mantra.vpc-request/v1alpha1")
  drawn <- app_draw(workspace, pid, "starter:fit-diagnostics",
    list(fit = golden$attempt_id, simulation = submitted$receipt$attempt_id), vpc_request = requests[[1]]$request)
  vpc <- Filter(function(plot) identical(plot$plot, "vpc"), drawn$report$plots)
  expect_length(vpc, 1L)
  expect_identical(vpc[[1]]$outcome, "written")
  expect_identical(code_of(app_draw(workspace, pid, "starter:fit-diagnostics", list(fit = golden$attempt_id),
    name = "bad", vpc_request = "{not json")), "BAD_JSON")

  kept <- app_transfer(workspace, pid, golden$attempt_id, name = "golden-fitted")
  models <- app_project_payload(workspace, pid)$models
  child <- Filter(function(model) "golden-fitted" %in% model$names, models)[[1]]
  expect_identical(child$relation, "initialized_from")
  expect_true(golden$revision_id %in% unlist(child$parents))
  expect_match(kept$code, "^mantra_project_transfer\\(")
})

test_that("a decision a later one supersedes no longer marks its run as selected", {
  skip_on_cran()
  root <- fixture_store()
  workspace <- app_workspace(root)
  pid <- workspace$projects[[1]]$id
  fits <- Filter(function(run) is.numeric(run$objective), app_project_payload(workspace, pid)$runs)
  target <- Filter(function(run) !length(run$selected_by), fits)[[1]]
  reference <- Filter(function(run) !identical(run$attempt_id, target$attempt_id), fits)[[1]]
  compared <- app_compare(workspace, pid, reference$attempt_id, list(target$attempt_id))
  first <- app_decide(workspace, pid, compared$comparison, "a first reading", select = target$attempt_id)
  selected <- function() {
    runs <- app_project_payload(workspace, pid)$runs
    length(Filter(function(run) identical(run$attempt_id, target$attempt_id), runs)[[1]]$selected_by) > 0L
  }
  expect_true(selected())
  second <- app_decide(workspace, pid, compared$comparison, "nothing separates them", supersedes = first$decision)
  expect_false(selected())
  decisions <- app_project_payload(workspace, pid)$decisions
  by_id <- function(id) Filter(function(decision) identical(decision$id, id), decisions)[[1]]
  expect_true(by_id(first$decision)$superseded)
  expect_false(by_id(second$decision)$superseded)
  expect_identical(by_id(second$decision)$supersedes, first$decision)
  refusal <- tryCatch(app_decide(workspace, pid, compared$comparison, "x", supersedes = "dec:none"), mantra_app_refusal = identity)
  expect_identical(refusal$code, "UNKNOWN_ID")
})

test_that("a simulation over parameter uncertainty takes one replicate from each draw of an uncertainty run", {
  skip_on_cran()
  root <- fixture_store()
  workspace <- app_workspace(root)
  pid <- workspace$projects[[1]]$id
  path <- workspace$projects[[1]]$path
  golden <- Filter(function(run) "golden" %in% run$names, app_project_payload(workspace, pid)$runs)[[1]]
  code_of <- function(expr) tryCatch(expr, mantra_app_refusal = function(refusal) refusal$code)
  finish <- function() {
    for (attempt in seq_len(240)) {
      jobs <- app_project_jobs(app_workspace(root), pid)$jobs
      if (!jobs[[1]]$state %in% c("running", "queued")) break
      Sys.sleep(0.5)
    }
    jobs[[1]]$state
  }
  expect_identical(code_of(app_submit(workspace, pid, golden$revision_id, golden$view_id, "fit", "x", uncertainty = golden$attempt_id)), "BAD_VALUE")
  # The uncertainty of a fit, with draws: the step reads the fit as its fit result.
  drawn <- app_submit(workspace, pid, golden$revision_id, golden$view_id, "uncertainty", "draws", list("--draws", "12"), fit = golden$attempt_id)
  expect_match(drawn$code, 'requests = "fit_result=estimates.json"', fixed = TRUE)
  expect_identical(finish(), "completed")
  workspace <- app_workspace(root)
  sources <- app_uncertainty_sources(workspace, pid, golden$revision_id)$sources
  source <- Filter(function(entry) identical(entry$draws, 12L), sources)
  expect_length(source, 1L)
  # Whatever number of replicates was asked for, the draws decide it.
  submitted <- app_submit(workspace, pid, golden$revision_id, golden$view_id, "simulate", "sim-draws",
    list("--replicates", "200", "--seed", "4"), uncertainty = source[[1]]$attempt)
  expect_identical(submitted$replicates, 12L)
  expect_match(submitted$code, 'args = c("--seed", "4", "--replicates", "12")', fixed = TRUE)
  expect_match(submitted$code, 'requests = "parameter_uncertainty_report=uncertainty.json"', fixed = TRUE)
  expect_identical(finish(), "completed")
  workspace <- app_workspace(root)
  run <- Filter(function(run) "parameter_uncertainty_simulation_report" %in% unlist(run$artifacts), app_project_payload(workspace, pid)$runs)
  expect_length(run, 1L)
  drawn <- app_draw(workspace, pid, "mantralite:simulation", list(simulation = run[[1]]$attempt_id))
  expect_identical(vapply(drawn$report$plots, function(plot) plot$plot, ""), c("envelope", "trajectories", "records"))
  expect_true(all(vapply(drawn$report$plots, function(plot) identical(plot$outcome, "written"), TRUE)))
})

test_that("a plot's arguments are read against its builder's options, the inputs kept as they are", {
  options <- list(
    list(id = "limit", flag = "--limit", type = "integer", multiple = FALSE),
    list(id = "facet_by", flag = "--facet-by", type = "string", multiple = TRUE),
    list(id = "continuous_color", flag = "--continuous-color", type = "flag", multiple = FALSE),
    list(id = "vpc", flag = "--vpc", type = "string", multiple = FALSE)
  )
  read <- app_plot_settings(list(list(source = "fit"), "--limit=60", "--facet-by", "SEX", "--facet-by", "ARM",
    "--continuous-color", "--vpc", list(summary = TRUE), "--unknown", "x"), options)
  expect_identical(read$values, list(limit = "60", facet_by = c("SEX", "ARM"), continuous_color = TRUE))
  expect_identical(read$kept, list(list(source = "fit"), "--vpc", list(summary = TRUE), "--unknown", "x"))
})

test_that("a figure's settings are changed by drawing its plot again, which supersedes it", {
  skip_on_cran()
  root <- fixture_store()
  withr::local_envvar(R_USER_DATA_DIR = withr::local_tempdir())
  workspace <- app_workspace(root)
  pid <- workspace$projects[[1]]$id
  fit <- Filter(function(run) "golden" %in% run$names, app_project_payload(workspace, pid)$runs)[[1]]$attempt_id
  app_draw(workspace, pid, "starter:fit-diagnostics", list(fit = fit), name = "to-edit")
  workspace <- app_workspace(root)
  figure <- Filter(function(figure) identical(figure$plotset, "to-edit") && identical(figure$builder, "observations"),
    app_project_payload(workspace, pid)$figures)[[1]]
  settings <- app_figure_settings(workspace, pid, figure$id)
  expect_identical(settings$builder, "observations")
  expect_true(settings$current)
  ids <- vapply(settings$options, function(option) option$id, "")
  expect_false("output" %in% ids)
  code_of <- function(expr) tryCatch(expr, mantra_app_refusal = function(refusal) refusal$code)
  expect_identical(code_of(app_figure_edit(workspace, pid, figure$id, values = list(nothing = "1"))), "BAD_OPTION")
  expect_identical(code_of(app_figure_edit(workspace, pid, figure$id, size = list(width = 0, height = 400, dpi = 96))), "BAD_VALUE")
  expect_identical(code_of(app_figure_edit(workspace, pid, figure$id, theme = list(colors = list(panel = "red")))), "BAD_VALUE")
  drawn <- app_figure_edit(workspace, pid, figure$id, size = list(width = 640, height = 400, dpi = 96),
    theme = list(typography = list(title = "18")))
  expect_identical(drawn$outcome, "written")
  expect_identical(drawn$supersedes, figure$id)
  workspace <- app_workspace(root)
  figures <- app_project_payload(workspace, pid)$figures
  expect_true(Filter(function(entry) identical(entry$id, figure$id), figures)[[1]]$superseded)
  again <- app_figure_settings(workspace, pid, drawn$figure)
  expect_equal(again$size$width, 640)
  expect_equal(again$theme$typography$title, 18)
  # The other plots of the plotset were not drawn again.
  others <- Filter(function(entry) identical(entry$plotset, "to-edit") && !identical(entry$plot, figure$plot), figures)
  expect_false(any(vapply(others, function(entry) isTRUE(entry$superseded), TRUE)))
})

test_that("an imported model is given a parent as a person's statement, and never a circular one", {
  skip_on_cran()
  root <- fixture_store()
  workspace <- app_workspace(root)
  pid <- workspace$projects[[1]]$id
  models <- app_project_payload(workspace, pid)$tree$models
  named <- function(models, name) Filter(function(model) identical(model$label, name), models)[[1]]
  code_of <- function(expr) tryCatch(expr, mantra_app_refusal = function(refusal) refusal$code)
  golden <- named(models, "golden")
  base <- named(models, "base")
  expect_true(golden$imported)
  expect_identical(code_of(app_set_parent(workspace, pid, "rev:none", base$id)), "UNKNOWN_ID")
  expect_identical(code_of(app_set_parent(workspace, pid, golden$id, golden$id)), "BAD_PARENT")
  expect_identical(code_of(app_set_parent(workspace, pid, base$id, golden$id)), "HAS_ORIGIN")

  done <- app_set_parent(workspace, pid, golden$id, base$id, note = "refitted elsewhere")
  after <- named(app_project_payload(workspace, pid)$tree$models, "golden")
  expect_identical(after$parent, base$id)
  expect_identical(after$link$capture, "asserted")
  expect_identical(after$link$note, "refitted elsewhere")
  expect_setequal(unlist(after$revisions), c(unlist(golden$revisions), done$revision))
  expect_identical(after$runs, golden$runs)
  # The other model, already an ancestor of nothing imported, cannot be given its own child.
  other <- Filter(function(model) isTRUE(model$imported), app_project_payload(workspace, pid)$tree$models)[[1]]
  app_transform(workspace, pid, other$id, '{"kind": "json_patch", "patch": [{"op": "replace", "path": "/scientific_model/id", "value": "renamed"}]}', name = "child")
  child <- named(app_project_payload(workspace, pid)$tree$models, "child")
  expect_identical(code_of(app_set_parent(workspace, pid, other$id, child$id)), "BAD_PARENT")
})

test_that("a list of operations is a contract of its own, checked against the model it changes", {
  skip_on_cran()
  root <- fixture_store()
  workspace <- app_workspace(root)
  pid <- workspace$projects[[1]]$id
  base <- Filter(function(model) identical(model$label, "base"), app_project_payload(workspace, pid)$tree$models)[[1]]
  check <- function(text) app_document_check(workspace, "transform-operations", text, pid, base$id)
  expect_true(check('[{"kind": "set_initial", "parameter": "CL", "value": 9.5}]')$passed)
  expect_false(check('[{"kind": "set_initial", "parameter": "NOT_THERE", "value": 9.5}]')$passed)
  expect_false(check('[{"kind": "set_initial"}]')$passed)
})

test_that("one plotset serves several runs, and a change to one run's figures leaves the others", {
  skip_on_cran()
  root <- fixture_store()
  withr::local_envvar(R_USER_DATA_DIR = withr::local_tempdir())
  workspace <- app_workspace(root)
  pid <- workspace$projects[[1]]$id
  payload <- app_project_payload(workspace, pid)
  fits <- vapply(Filter(function(run) is.numeric(run$objective) && identical(run$command, "fit"), payload$runs), function(run) run$attempt_id, "")
  expect_gte(length(fits), 2L)
  before <- length(payload$plotsets)
  code_of <- function(expr) tryCatch(expr, mantra_app_refusal = function(refusal) refusal$code)
  expect_identical(code_of(app_draw(workspace, pid, "starter:covariate-frem", list(fit = fits[[1]]))), "MISSING_SLOT")
  expect_identical(code_of(app_draw(workspace, pid, "starter:fit-diagnostics", list(frem_report = fits[[1]]))), "BAD_SLOT")

  one <- app_draw(workspace, pid, "starter:fit-diagnostics", list(fit = fits[[1]]))
  two <- app_draw(workspace, pid, paste0("plotset:", one$name), list(fit = fits[[2]]))
  expect_identical(two$name, one$name)
  expect_identical(two$plotset, one$plotset)
  again <- app_draw(workspace, pid, "starter:fit-diagnostics", list(fit = fits[[1]]))
  expect_identical(again$name, one$name)
  expect_true(all(vapply(again$report$plots, function(plot) identical(plot$outcome, "unchanged"), TRUE)))
  expect_length(app_project_payload(workspace, pid)$plotsets, before + 1L)

  # Listed as the plotset has its plots, each with the first run's figure before the second's.
  payload <- app_project_payload(workspace, pid)
  listed <- Filter(function(figure) identical(figure$plotset, one$name), payload$figures)
  plots <- Filter(function(plotset) identical(plotset$id, one$plotset), payload$plotsets)[[1]]$plots
  shown <- unique(vapply(listed, function(figure) figure$plot, ""))
  expect_identical(shown, intersect(vapply(plots, function(plot) plot$name, ""), shown))

  ids <- function(drawn) vapply(drawn$report$plots, function(plot) plot$figure_id, "")
  standing <- function() {
    figures <- app_project_payload(workspace, pid)$figures
    vapply(Filter(function(figure) !figure$superseded, figures), function(figure) figure$id, "")
  }
  expect_true(all(c(ids(one), ids(two)) %in% standing()))

  # A page for one run's figure, then for another figure of the other run, then a theme for all
  # of the second run's: the first run keeps what it was given and is drawn no differently.
  wide <- app_figure_edit(workspace, pid, ids(one)[[1]], size = list(width = 640))
  expect_identical(wide$supersedes, ids(one)[[1]])
  expect_true(all(ids(two) %in% standing()))
  app_figure_edit(workspace, pid, ids(two)[[2]], size = list(width = 800))
  expect_true(all(c(wide$figure, ids(one)[-1], ids(two)[[1]]) %in% standing()))
  expect_equal(app_figure_settings(workspace, pid, wide$figure)$size$width, 640)
  expect_false(isTRUE(all.equal(app_figure_settings(workspace, pid, ids(two)[[1]])$size$width, 640)))
  dark <- app_figure_edit(workspace, pid, ids(two)[[1]], theme = list(base = "dark"), scope = "plotset")
  expect_length(dark$also, length(ids(two)) - 1L)
  expect_true(all(c(wide$figure, ids(one)[-1]) %in% standing()))
  expect_identical(app_figure_settings(workspace, pid, wide$figure)$theme$base, "light")
})

# An event-time endpoint as a model package has it, with or without a delayed entry.
timed_model <- function(..., others = list(list(id = "CONC", likelihood = list(kind = "proportional_normal")))) {
  list(endpoints = c(others, list(list(id = "EVENT", likelihood = list(kind = "time_to_event", ...)))))
}

test_that("an entry law and the end of follow-up are offered only to the models and commands they apply to", {
  expect_identical(app_event_options(list(endpoints = list(list(id = "CONC", likelihood = list(kind = "additive_normal"))))), list())
  by_id <- function(options) stats::setNames(options, vapply(options, function(option) option$id, ""))

  delayed <- by_id(app_event_options(timed_model(entry = "ENTRY")))
  expect_setequal(names(delayed), c("entry_law", "follow_up_ends_at"))
  expect_identical(delayed$entry_law$flag, "--entry-law")
  expect_setequal(unlist(delayed$entry_law$choices), c("entrant_population", "origin_population"))
  expect_setequal(unlist(delayed$entry_law$commands), c("fit", "simulate", "evaluate-population"))
  expect_identical(unlist(delayed$follow_up_ends_at$commands), "simulate")
  expect_identical(unlist(delayed$follow_up_ends_at$choices), "EVENT")

  # Without a delayed entry there is no law to declare; alone, an event has no other record to end.
  expect_identical(names(by_id(app_event_options(timed_model()))), "follow_up_ends_at")
  expect_identical(names(by_id(app_event_options(timed_model(entry = "ENTRY", others = list())))), "entry_law")
})

test_that("an event option a run does not take is refused before a step is written", {
  options <- app_event_options(timed_model(entry = "ENTRY"))
  code_of <- function(...) tryCatch(app_check_event_arguments(...), mantra_app_refusal = function(refusal) refusal$code)
  expect_null(code_of(c("--entry-law", "origin_population"), "fit", options))
  expect_null(code_of(c("--seed", "1", "--entry-law=entrant_population", "--follow-up-ends-at", "EVENT"), "simulate", options))
  expect_null(code_of(c("--max-iterations", "5"), "fit", list()))
  expect_identical(code_of(c("--entry-law", "somebody"), "fit", options), "BAD_VALUE")
  expect_identical(code_of("--entry-law", "fit", options), "BAD_VALUE")
  expect_identical(code_of(c("--entry-law", "origin_population", "--entry-law=origin_population"), "fit", options), "BAD_VALUE")
  expect_identical(code_of(c("--follow-up-ends-at", "EVENT"), "fit", options), "BAD_VALUE")
  expect_identical(code_of(c("--follow-up-ends-at", "CONC"), "simulate", options), "BAD_VALUE")
  expect_identical(code_of(c("--entry-law", "origin_population"), "fit", list()), "BAD_VALUE")
})

# A project of the test's own with one of MANTRA's models and its data, opened in the app.
project_of <- function(model, events, env = parent.frame()) {
  model <- mantra_file(model)
  events <- mantra_file(events)
  skip_without_cli(env)
  root <- withr::local_tempdir(.local_envir = env)
  path <- file.path(root, "own")
  mantra_project_init(path, "own", progress = FALSE)
  suppressWarnings(mantra_project_add_model(model, path, name = "base", progress = FALSE))
  suppressWarnings(mantra_project_add_data(events, path, name = "study", progress = FALSE))
  workspace <- app_workspace(root)
  pid <- workspace$projects[[1]]$id
  payload <- app_project_payload(workspace, pid)
  list(root = root, path = workspace$projects[[1]]$path, workspace = workspace, pid = pid,
    revision = payload$models[[1]]$id, view = payload$views[[1]]$id)
}

ended <- function(own) {
  for (attempt in seq_len(240)) {
    jobs <- app_project_jobs(app_workspace(own$root), own$pid)$jobs
    if (length(jobs) && !jobs[[1]]$state %in% c("running", "queued")) break
    Sys.sleep(0.5)
  }
  jobs[[1]]
}

test_that("a run of subjects with a delayed entry is submitted under the law it is given", {
  skip_on_cran()
  own <- project_of("validation/tte_processes/fixtures/entrant.model.json", "validation/tte_processes/fixtures/entrant.events.json")
  offered <- app_run_options(own$workspace, own$pid, own$revision)$options
  expect_identical(vapply(offered, function(option) option$id, ""), "entry_law")
  refused <- tryCatch(app_submit(own$workspace, own$pid, own$revision, own$view, "simulate", "bad", list("--entry-law", "nobody")),
    mantra_app_refusal = identity)
  expect_identical(refused$code, "BAD_VALUE")
  expect_false(dir.exists(file.path(own$path, "steps", "bad")))

  submitted <- app_submit(own$workspace, own$pid, own$revision, own$view, "simulate", "sim",
    list("--entry-law", "entrant_population", "--replicates", "1", "--seed", "1"))
  analysis <- read_json_file(file.path(own$path, "steps", "sim", "source", "analysis.json"))
  expect_identical(unlist(analysis$arguments)[1:2], c("--entry-law", "entrant_population"))
  expect_match(submitted$code, '"--entry-law", "entrant_population"', fixed = TRUE)
  expect_identical(ended(own)$state, "completed")
})

test_that("the traces of a posterior sample are drawn, one figure for each coordinate chosen", {
  skip_on_cran()
  own <- project_of("validation/basic/fixtures/simple_initial.model.json", "validation/basic/fixtures/simple_population.events.json")
  withr::local_envvar(R_USER_DATA_DIR = withr::local_tempdir())
  given <- mantra_file("crates", "mantra-cli", "tests", "fixtures")
  mantra_project_new_step("nuts", c("--optimizer", "nuts", "--population-objective", "bayesian-joint-continuous"),
    own$path, own$revision, own$view, "fit", requests = c(
      paste0("population_prior=", file.path(given, "probe_population_prior.json")),
      paste0("sampling_request=", file.path(given, "probe_sampling.json"))), progress = FALSE)
  mantra_project_submit(file.path(own$path, "steps", "nuts"), progress = FALSE)
  job <- ended(own)
  expect_identical(job$state, "completed")
  workspace <- app_workspace(own$root)
  run <- app_project_payload(workspace, own$pid)$runs[[1]]
  # What the page offers the traces by.
  expect_true("posterior_draws" %in% unlist(run$artifacts))
  found <- app_run_coordinates(workspace, own$pid, run$attempt_id)
  expect_gte(length(found$coordinates), 2L)
  expect_length(found$labels, length(found$coordinates))
  selected <- found$coordinates[1:2]
  expect_false(found$qualified)

  draw <- function(coordinates) app_draw(workspace, own$pid, "posterior-trace", list(sample = run$attempt_id), coordinates = coordinates)
  code_of <- function(expr) tryCatch(expr, mantra_app_refusal = function(refusal) refusal$code)
  expect_identical(code_of(draw(NULL)), "MISSING")
  expect_identical(code_of(draw("log_NONE")), "BAD_VALUE")
  drawn <- draw(selected)
  expect_identical(vapply(drawn$report$plots, function(plot) plot$outcome, ""), c("written", "written"))
  # Drawn like any other figure: it has settings, its coordinate among them.
  figure <- drawn$report$plots[[1]]$figure_id
  options <- app_figure_settings(workspace, own$pid, figure)$options
  coordinate <- Filter(function(option) identical(option$id, "coordinate"), options)[[1]]
  expect_identical(unlist(coordinate$value), selected[[1]])
  expect_identical(coordinate$labels, found$labels)
  expect_identical(coordinate$choices, found$coordinates)
})

test_that("the settings of a figure have the builders' newer options", {
  ids <- function(builder) vapply(app_builder_options(builder), function(option) option$id, "")
  expect_true("percentiles" %in% ids("vpc"))
  expect_true("values" %in% ids("envelope"))
  expect_true("values" %in% ids("simulation"))
})

test_that("a posterior trace names each coordinate by its target and a hyperparameter by name", {
  targets <- list(list(kind = "parameter", id = "CL"), list(kind = "variance", effect = "ETA_V"),
    list(kind = "covariance_factor", effects = list("other", "ETA_V")))
  sample <- list(parameters = list("a", "b", "c"), auxiliary = list(list(name = "ln tau")))
  choices <- app_sample_coordinates(sample, targets)
  expect_identical(choices$labels, c("Parameter CL", "Variance of ETA_V", "Factor entry for other, ETA_V", "ln tau"))
  plots <- app_posterior_plotset("sample", choices$values, choices$labels)$plots
  expect_identical(vapply(plots, function(plot) plot$arguments[[2]], ""),
    c("--coordinate", "--coordinate", "--coordinate", "--hyperparameter"))
  expect_identical(lapply(plots[1:3], function(plot) {
    jsonlite::fromJSON(plot$arguments[[3]], simplifyVector = FALSE)
  }), targets)
  expect_identical(plots[[4]]$arguments[[3]], "ln tau")
  expect_identical(refusal_code(app_sample_coordinates(sample, targets[1:2])), "UNMATCHED_COORDINATE")
})
