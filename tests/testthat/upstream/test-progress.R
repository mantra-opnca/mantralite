# Copied from mantra-r `tests/testthat/test-progress.R` by tools/sync-upstream.R; do not edit. Change it in mantra-r
# and run `just sync`. `tools/UPSTREAM` names the commit.

root <- Sys.getenv("MANTRA_ROOT", unset = file.path("..", "..", ".."))
model <- file.path(root, "validation", "basic", "fixtures", "simple_initial.model.json")
events <- file.path(root, "validation", "basic", "fixtures", "simple_population.events.json")

test_that("status settings become the CLI's flags, and nothing when status is off", {
  # Not interactive and nothing asked: no flag, so argv and bundles are what they were.
  old <- options(mantra.progress = NULL)
  on.exit(options(old), add = TRUE)
  plan <- mantralite:::progress_plan(NULL)
  expect_length(plan$values, 0)
  expect_null(plan$callback)

  plan <- mantralite:::progress_plan(mantra_progress(show = TRUE, verbosity = "verbose", interval = "500ms"))
  expect_identical(plan$values, list(verbosity = "verbose", progress_interval = "500ms", progress = "on"))
  expect_true(is.function(plan$callback))

  plan <- mantralite:::progress_plan(mantra_progress(file = "status.jsonl"))
  expect_identical(plan$values$progress_file, "status.jsonl")
  expect_identical(plan$values$progress_format, "jsonl")
  expect_null(plan$callback)

  expect_identical(mantralite:::progress_plan(FALSE)$values, list(progress = "off"))
  options(mantra.progress = mantra_progress(show = TRUE))
  expect_identical(mantralite:::progress_plan(NULL)$values$progress, "on")

  expect_error(mantra_progress(show = NA), "TRUE, FALSE or NULL")
  expect_error(mantra_progress(verbosity = "loud"))
  expect_error(mantralite:::progress_plan("on"), "mantra_progress")
})

test_that("a run with status gives the same result and its events in order", {
  skip_if_not(file.exists(model))
  received <- list()
  collect <- function(event) received[[length(received) + 1L]] <<- event
  with_status <- mantra_information(
    model, events,
    kind = "monte_carlo_expected_fim", samples = 60,
    progress = mantra_progress(show = TRUE, verbosity = "verbose", interval = "250ms", on_event = collect)
  )
  without <- mantra_information(
    model, events,
    kind = "monte_carlo_expected_fim", samples = 60, progress = FALSE
  )
  expect_identical(as.character(with_status), as.character(without))
  kinds <- vapply(received, function(event) event$event, "")
  expect_identical(kinds[[1]], "run_started")
  expect_identical(kinds[[length(kinds)]], "run_completed")
  expect_true("phase_started" %in% kinds)
  for (index in seq_along(received)) {
    expect_identical(received[[index]]$schema_version, "mantra.progress-event/v1alpha1")
    expect_identical(received[[index]]$sequence, index - 1L)
  }
  information <- Filter(function(event) identical(event$phase, "information"), received)
  expect_identical(information[[1]]$information_kind, "monte_carlo_expected_fim")
})

test_that("a progress file receives the JSON lines and nothing is drawn", {
  skip_if_not(file.exists(model))
  path <- tempfile(fileext = ".jsonl")
  on.exit(unlink(path), add = TRUE)
  mantra_fit(model, events, max_iterations = 2, no_uncertainty = TRUE,
    progress = mantra_progress(file = path))
  lines <- readLines(path)
  first <- jsonlite::fromJSON(lines[[1]], simplifyVector = FALSE)
  last <- jsonlite::fromJSON(lines[[length(lines)]], simplifyVector = FALSE)
  expect_identical(first$event, "run_started")
  expect_identical(last$event, "run_completed")
  expect_true("--progress-file" %in% attr(mantra_fit(model, events, max_iterations = 1,
    no_uncertainty = TRUE, progress = mantra_progress(file = path)), "argv"))
})

test_that("the cli drawing says each state in words", {
  draw <- mantralite:::progress_renderer()
  event <- function(kind, ...) {
    c(list(schema_version = "mantra.progress-event/v1alpha1", event = kind, command = "fit"), list(...))
  }
  text <- cli::cli_fmt({
    draw(event("run_started"))
    draw(event("phase_started", phase = "information", information_kind = "monte_carlo_expected_fim"))
    draw(event("progress", phase = "information", unit = "replicate", completed = 3, total = 8))
    draw(event("fit_iteration", phase = "fit", unit = "outer_iteration", completed = 4,
      metrics = list(objective = 128.44, gradient_norm = 0.031), rejection = "poor-model-agreement"))
    draw(event("phase_completed", phase = "fit", message = "1.2s"))
    draw(event("warning_summary", counts = list(warnings = 2)))
    draw(event("artifact_written", path = "out/{braces}.json"))
    draw(event("run_partial", elapsed_ms = 2500, counts = list(failed_subjects = 2)))
    draw(event("run_failed", message = "read model.json"))
    draw(event("a_future_event"))
  })
  text <- paste(text, collapse = "\n")
  expect_match(text, "Running `mantra fit`", fixed = TRUE)
  expect_match(text, "monte_carlo_expected_fim")
  expect_match(text, "2 warnings")
  expect_match(text, "out/{braces}.json", fixed = TRUE)
  expect_match(text, "captured failures in 2.5s: 2 failed subjects")
  expect_match(text, "failed: read model.json")
})
