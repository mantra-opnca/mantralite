# Copied from mantra-r `tests/testthat/test-project.R` by tools/sync-upstream.R; do not edit. Change it in mantra-r
# and run `just sync`. `tools/UPSTREAM` names the commit.

# Issue #288: a project the CLI built reopens in R, a project R built reopens in the CLI, and
# the R authoring path records the same revisions the CLI records (the same model digests and
# derivations; a content id also carries who recorded it and when).
root <- normalizePath(Sys.getenv("MANTRA_ROOT", unset = file.path("..", "..", "..")), mustWork = FALSE)
cli <- normalizePath(Sys.getenv("MANTRA_CLI", unset = file.path(root, "target", "release", "mantra")), mustWork = FALSE)
model <- file.path(root, "validation", "basic", "fixtures", "simple_initial.model.json")
events <- file.path(root, "validation", "basic", "fixtures", "simple_population.events.json")
skip_if_not(file.exists(cli) && file.exists(model), "needs MANTRA_ROOT and a built MANTRA_CLI")

run_cli <- function(...) {
  text <- system2(cli, shQuote(c(...)), stdout = TRUE, stderr = FALSE)
  status <- attr(text, "status")
  if (!is.null(status) && status != 0L) stop("mantra ", paste(c(...), collapse = " "), " failed")
  jsonlite::fromJSON(paste(text, collapse = "\n"), simplifyVector = FALSE)
}

edit_clearance <- function(path, value) {
  package <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  package$scientific_model$parameters[[1]]$value <- value
  out <- tempfile(fileext = ".json")
  writeLines(jsonlite::toJSON(package, auto_unbox = TRUE, digits = NA, null = "null", pretty = TRUE), out)
  out
}

test_that("a project the CLI built reopens in R", {
  dir <- tempfile("mantra-project-cli-")
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  run_cli("project", "init", dir, "--name", "from-cli")
  revision <- run_cli("project", "add-model", "--project", dir, model, "--name", "base")
  run_cli("project", "add-data", "--project", dir, events, "--name", "trial")

  listing <- mantra_project_ls(project = dir)
  expect_s3_class(listing, "mantra_project_ls")
  expect_identical(listing$project$name, "from-cli")
  expect_identical(listing$refs$refs$base$id, revision$revision_id)
  expect_length(listing$revisions, 1L)
  shown <- mantra_project_show(project = dir, id = "base")$manifest
  expect_identical(shown$revision_id, revision$revision_id)
  expect_identical(shown$model$digest$hex, revision$model$digest$hex)
  verification <- mantra_project_verify(project = dir)
  expect_true(verification$valid)
})

test_that("a project R built reopens in the CLI and records what the CLI records", {
  r_dir <- tempfile("mantra-project-r-")
  cli_dir <- tempfile("mantra-project-cli-")
  on.exit(unlink(c(r_dir, cli_dir), recursive = TRUE), add = TRUE)

  # The R authoring chain: a root, a transform of it, the data and a step.
  project <- mantra_project_init(dir = r_dir, name = "from-r")
  expect_match(project$project_id, "^proj-")
  base <- mantra_project_add_model(project = r_dir, model = model, name = "base")
  expect_identical(base$agent$frontend, "mantralite")
  edited <- edit_clearance(model, 1.5)
  child <- mantra_project_add_model(project = r_dir, model = edited, from = "base", note = "CL 1.5")
  expect_identical(child$derivation$kind, "transformed_from")
  expect_identical(child$derivation$source, base$revision_id)
  expect_identical(child$capture, "asserted")
  data <- mantra_project_add_data(project = r_dir, events = events, name = "trial")
  expect_identical(data$view$selection$kind, "whole")

  # The same chain through the binary records the same digests and derivations.
  run_cli("project", "init", cli_dir, "--name", "from-cli")
  cli_base <- run_cli("project", "add-model", "--project", cli_dir, model, "--name", "base")
  cli_child <- run_cli("project", "add-model", "--project", cli_dir, edited, "--from", "base", "--note", "CL 1.5")
  expect_identical(cli_base$model$digest, base$model$digest)
  expect_identical(cli_child$model$digest, child$model$digest)
  expect_identical(cli_child$derivation$kind, child$derivation$kind)
  expect_identical(cli_base$model$semantic_hash, base$model$semantic_hash)
  # A content id also names who recorded it: the two frontends are two revisions.
  expect_false(identical(cli_base$revision_id, base$revision_id))

  # The CLI reads what R wrote.
  shown <- run_cli("project", "show", "--project", r_dir, "base")$manifest
  expect_identical(shown$revision_id, base$revision_id)
  verification <- run_cli("project", "verify", "--project", r_dir)
  expect_true(verification$valid)

  # A step made and submitted from R runs the binary as a job and records the attempt.
  step <- mantra_project_new_step(
    project = r_dir, name = "s1", revision = "base", view = "trial", command = "fit",
    args = c("--max-iterations", "1")
  )
  expect_true(file.exists(file.path(step$step, "source", "step.json")))
  # `submit` starts the `mantra` executable named by MANTRA_CLI (which this test needs anyway)
  # as a detached supervisor; `wait = TRUE` returns the attempt its registrar recorded.
  receipt <- mantra_project_submit(step = file.path(r_dir, "steps", "s1"))
  expect_match(receipt$attempt_id, "^fit-")
  expect_true(file.exists(file.path(receipt$job_dir, "request.json")))
  waited <- mantra_job_attach(job = receipt$job_dir)
  expect_true(waited$state %in% c("completed", "partial"))
  attempt <- mantra_project_submit(step = file.path(r_dir, "steps", "s1"), wait = TRUE)
  expect_identical(attempt$execution$state, "completed")
  expect_match(attempt$run_id, "^run-fit-")
  expect_identical(run_cli("project", "show", "--project", r_dir, attempt$attempt_id)$manifest$attempt_id, attempt$attempt_id)
  listing <- run_cli("project", "ls", "--project", r_dir, "--kind", "runs")
  expect_length(listing$runs, 2L)

  # An export writes the figure and returns the command's record of it, for every format
  # (mantra-r issue #6); the image is never parsed as a report.
  starter <- mantra_project_starter_plotset(project = r_dir, fit = attempt$attempt_id)
  mantra_project_add_plotset(starter, r_dir, name = "starter")
  # The visual check has no simulation to read, and the command says so.
  expect_warning(mantra_project_render_plotset("starter", r_dir), "`vpc`")
  figure <- mantra_project_figures(r_dir)$figures[[1]]$figure_id
  for (format in c("svg", "png")) {
    path <- tempfile(fileext = paste0(".", format))
    record <- mantra_project_export_figure(figure, r_dir, format = format, output = path)
    expect_identical(record$figure_id, figure)
    expect_identical(record$output, path)
    expect_gt(file.size(path), 1000)
  }

  # A stored artifact that is one JSON document is read as it was.
  estimates <- mantra_project_artifact(attempt$attempt_id, r_dir, kind = "fit_estimates")
  expect_s3_class(estimates, "mantra_result")
})

test_that("a build of a model document is the same revisions from R and from the binary", {
  # MANTRA issue #503: the binary alone reads a document; its build's directory is for both.
  work <- tempfile("mantra-project-build-")
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  document <- file.path(work, "study.mantra")
  build <- file.path(work, "base")
  dsl <- function(...) expect_identical(system2(cli, shQuote(c("dsl", ...)), stdout = FALSE, stderr = FALSE), 0L)
  dsl("export", model, "-o", document)
  dsl("build", document, "--build", "base", "--out-dir", build)
  projects <- file.path(work, c("r", "cli"))
  for (dir in projects) mantra_project_init(dir, name = "builds")

  from_r <- mantra_project_add_build(build, project = projects[[1]], name = "base")
  from_cli <- run_cli("project", "add-build", "--project", projects[[2]], build, "--name", "base")
  expect_length(from_r$revisions, length(from_cli$revisions))
  held <- lapply(projects, function(dir) mantra_project_show(project = dir, id = "base")$manifest)
  expect_identical(held[[1]]$model, held[[2]]$model)
  expect_identical(held[[1]]$derivation, held[[2]]$derivation)

  # Given again, it is the revision the project has.
  again <- run_cli("project", "add-build", "--project", projects[[1]], build)
  expect_true(all(vapply(again$revisions, function(one) one$known, logical(1))))
})

test_that("a step's own arguments hold only what the caller gave", {
  # mantra-r issue #7: `ARGS` takes the rest of the line, so a global flag after it was the step's.
  argv <- function(...) attr(mantra_project_new_step(..., project = dir, revision = "base",
    view = "trial", command = "fit", solver = mantra_solver(generic_ode_rtol = 1e-7),
    progress = FALSE), "argv")
  dir <- tempfile("mantra-project-step-")
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  mantra_project_init(dir, name = "steps")
  mantra_project_add_model(model, project = dir, name = "base")
  mantra_project_add_data(events, project = dir, name = "trial")
  given <- c("--max-iterations", "40")
  line <- argv("s1", args = given)
  expect_identical(utils::tail(line, 2L), given)
  expect_lt(match("--generic-ode-rtol", line), match("new-step", line))
  analysis <- jsonlite::fromJSON(file.path(dir, "steps", "s1", "source", "analysis.json"), simplifyVector = FALSE)
  expect_identical(unlist(analysis$arguments), given)
})

test_that("R records transforms, transfers and corrections the CLI reads, and reads the CLI's", {
  dir <- tempfile("mantra-project-authoring-")
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  run_cli("project", "init", dir, "--name", "authoring")
  run_cli("project", "add-model", "--project", dir, model, "--name", "base")
  run_cli("project", "add-data", "--project", dir, events, "--name", "trial")

  # A recorded transform from R is the revision the CLI records for the same operation.
  op <- '{"kind": "set_initial", "parameter": "CL", "value": 3.5}'
  from_r <- mantra_project_transform(project = dir, revision = "base", operations = op, name = "cl-r")
  from_cli <- run_cli("project", "transform", "--project", dir, "base", "--op", op, "--name", "cl-cli")
  expect_identical(from_r$derivation$kind, "transformed_from")
  expect_identical(from_r$capture, "recorded")
  expect_identical(from_r$agent$frontend, "mantralite")
  expect_identical(from_r$model$digest, from_cli$model$digest)
  expect_identical(from_r$derivation$operations, from_cli$derivation$operations)
  expect_identical(from_r$derivation$diff, from_cli$derivation$diff)

  # Extract writes the bytes the store holds.
  path <- tempfile(fileext = ".json")
  extracted <- mantra_project_extract(project = dir, revision = "cl-r", model_file = path)
  hex <- extracted$model$digest$hex
  object <- file.path(dir, "objects", "sha256", substr(hex, 1, 2), hex)
  expect_identical(readBin(path, "raw", file.info(path)$size), readBin(object, "raw", file.info(object)$size))

  # A fit from the CLI, a warm start of the transformed revision from R.
  run_cli("project", "new-step", "--project", dir, "fit", "--revision", "base", "--view", "trial",
    "--command", "fit", "--", "--max-iterations", "3")
  attempt <- run_cli("project", "submit", "--step", file.path(dir, "steps", "fit"), "--wait")
  warm <- mantra_project_transfer(project = dir, from_attempt = attempt$attempt_id, to = "cl-r",
    allow_unconverged = TRUE, name = "warm")
  expect_identical(warm$derivation$kind, "initialized_from")
  expect_identical(warm$derivation$base, from_r$revision_id)
  expect_identical(run_cli("project", "show", "--project", dir, "warm")$manifest$revision_id, warm$revision_id)

  # A correction recorded by the CLI is the staleness R reads.
  corrected <- jsonlite::fromJSON(events, simplifyVector = FALSE)
  first <- which(vapply(corrected$records, function(r) identical(r$kind, "observation"), logical(1)))[[1]]
  corrected$records[[first]]$value <- corrected$records[[first]]$value / 10
  corrected_path <- tempfile(fileext = ".json")
  writeLines(jsonlite::toJSON(corrected, auto_unbox = TRUE, digits = NA, null = "null", pretty = TRUE), corrected_path)
  run_cli("project", "add-data", "--project", dir, corrected_path, "--corrects", "trial",
    "--reason", "a decimal point", "--name", "trial-corrected")
  stale <- mantra_project_stale(project = dir)
  expect_identical(stale$counts$requires_recomputation, 1L)
  expect_identical(stale, run_cli("project", "stale", "--project", dir), ignore_attr = TRUE)
  lineage <- mantra_project_lineage(project = dir, revision = "base")
  relations <- vapply(lineage$descendants, function(e) e$relation, "")
  expect_true(all(c("transformed_from", "initialized_from_attempt") %in% relations))
})

sha256_of <- function(path) {
  tool <- if (nzchar(Sys.which("sha256sum"))) c("sha256sum") else c("shasum", "-a", "256")
  out <- system2(tool[1], c(tool[-1], shQuote(path)), stdout = TRUE)
  # GNU sha256sum starts the line with a backslash when it escapes the file name, which a Windows
  # path's separators make it do.
  sub("^\\\\", "", strsplit(out[1], " ")[[1]][1])
}

test_that("R names, releases and collects what the CLI sees the same way (issue #274)", {
  dir <- tempfile("mantra-project-gc-")
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  file.copy(file.path(root, "validation", "project", "fixtures", "store"), tempdir(), recursive = TRUE)
  file.rename(file.path(tempdir(), "store"), dir)
  bundle <- tempfile("mantra-gc-bundle-")
  on.exit(unlink(bundle, recursive = TRUE), add = TRUE)
  file.copy(file.path(root, "validation", "run-bundle", "golden_bundle"), tempdir(), recursive = TRUE)
  file.rename(file.path(tempdir(), "golden_bundle"), bundle)
  # A second attempt of the golden fit, its estimates' objective shifted: an output of its own.
  estimates_path <- file.path(bundle, "estimates.json")
  estimates <- jsonlite::fromJSON(estimates_path, simplifyVector = FALSE)
  estimates$objective <- estimates$objective + 0.5
  writeLines(jsonlite::toJSON(estimates, auto_unbox = TRUE, digits = NA, null = "null", pretty = TRUE),
             estimates_path)
  manifest_path <- file.path(bundle, "manifest.json")
  manifest <- jsonlite::fromJSON(manifest_path, simplifyVector = FALSE)
  manifest$bundle_id <- "run-20261019120000"
  for (i in seq_along(manifest$artifacts)) {
    if (identical(manifest$artifacts[[i]]$path, "estimates.json")) {
      manifest$artifacts[[i]]$sha256 <- sha256_of(estimates_path)
      manifest$artifacts[[i]]$size_bytes <- file.size(estimates_path)
    }
  }
  writeLines(jsonlite::toJSON(manifest, auto_unbox = TRUE, digits = NA, null = "null", pretty = TRUE),
             manifest_path)
  attempt <- run_cli("project", "record-attempt", "--project", dir, "--bundle", bundle)

  plan <- mantra_project_gc(project = dir)
  expect_false(plan$applied)
  expect_identical(unlist(plan$unreached_runs), attempt$run_id)
  mantra_project_set_ref(project = dir, name = "keep", id = attempt$attempt_id)
  expect_length(run_cli("project", "gc", "--project", dir)$unreached_runs, 0L)
  mantra_project_remove_ref(project = dir, name = "keep")
  applied <- mantra_project_gc(project = dir, apply = TRUE)
  expect_true(applied$applied)
  verification <- run_cli("project", "verify", "--project", dir)
  expect_true(verification$valid)
  expect_identical(verification$counts$payloads_collected, 1L)
})

test_that("R records and draws a plotset whose figures the CLI verifies, and moves one (issue #87)", {
  dir <- tempfile("mantra-project-figures-")
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  golden <- file.path(root, "validation", "plotting", "fixtures", "golden_bundle")
  run_cli("project", "init", dir, "--name", "figures")
  run_cli("project", "record-attempt", "--project", dir, "--bundle", golden, "--name", "fit")
  plotset <- tempfile(fileext = ".json")
  writeLines(jsonlite::toJSON(list(
    schema_version = "mantra.plotset/v1alpha1",
    name = "review",
    sources = list(fit = list(kind = "ref", name = "fit")),
    formats = list("svg"),
    plots = list(
      list(name = "trace", builder = "trace", arguments = list(list(source = "fit"))),
      list(name = "shrinkage", builder = "shrinkage", arguments = list(list(source = "fit")))
    )
  ), auto_unbox = TRUE, pretty = TRUE), plotset)

  checked <- mantra_project_validate_plotset(project = dir, plotset = plotset)
  expect_true(checked$valid)
  recorded <- mantra_project_add_plotset(project = dir, plotset = plotset, name = "review")
  expect_match(recorded$plotset_id, "^pls:")
  rendered <- mantra_project_render_plotset(project = dir, plotset = "review")
  expect_identical(rendered$written, 2L)
  again <- mantra_project_render_plotset(project = dir, plotset = "review")
  expect_identical(again$unchanged, 2L)

  trace <- rendered$plots[[1]]
  moved <- mantra_project_figure_status(project = dir, figure = trace$short_id, to = "final",
                                        note = "read")
  expect_identical(moved$supersedes, trace$figure_id)
  expect_identical(moved$lifecycle, "final")
  listing <- mantra_project_figures(project = dir)
  expect_length(listing$figures, 2L)
  resolved <- mantra_project_resolve_figure(project = dir, figure = substr(moved$figure_id, 5, 16))
  expect_identical(resolved$figure_id, moved$figure_id)

  # The CLI holds every figure R recorded to its manifest, drawing each again.
  verified <- run_cli("project", "verify-figure", "--project", dir)
  expect_true(verified$valid)
  expect_length(verified$figures, 3L)
})

# Issue #176: a tuning sweep's dry run reads the same request and store from R as from the CLI
# and plans the same candidates; nothing is recorded by either.
test_that("a tuning dry run plans the same sweep from R and from the CLI", {
  dir <- tempfile("mantra-project-tune-")
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  run_cli("project", "init", dir, "--name", "tune")
  revision <- run_cli("project", "add-model", "--project", dir, model)
  data <- run_cli("project", "add-data", "--project", dir, events)
  request <- list(
    schema_version = "mantra.tuning-request/v1alpha1",
    base = list(revision = revision$revision_id, view = data$view$view_id,
                analysis = list(command = "fit", arguments = list("--max-iterations", "20"))),
    axes = list(list(id = "optimizer", target = "fit.optimizer",
                     values = list(list(id = "rtr", value = "rtr"), list(id = "bfgs", value = "bfgs")))),
    max_candidates = 4,
    selection = list(gates = list(converged = TRUE, completed = FALSE, uncertainty_qualified = FALSE,
                                  conditional_hessian_audit_clear = FALSE),
                     order = list(list(metric = "objective", direction = "minimize")),
                     ties = list(rule = "canonical_order")),
    seed = 1
  )
  path <- tempfile(fileext = ".json")
  writeLines(jsonlite::toJSON(request, auto_unbox = TRUE, pretty = TRUE), path)
  from_r <- mantra_project_tune(project = dir, request = path, dry_run = TRUE)
  from_cli <- run_cli("project", "tune", "--project", dir, "--request", path, "--dry-run")
  expect_false(from_r$recorded)
  expect_identical(from_r$counts$candidates, 2L)
  keys <- function(plan) vapply(plan$candidates, function(c) c$key, character(1))
  expect_identical(keys(from_r), keys(from_cli))
  expect_null(mantra_project_verify(project = dir)$counts$tuning_inventories)
})
