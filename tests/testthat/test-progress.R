# The status settings and the drawing of status events, which are mantra-r's code (R/progress.R).

progress_text <- function(events) {
  draw <- progress_renderer()
  text <- cli::cli_fmt(for (event in events) draw(event))
  paste(cli::ansi_strip(text), collapse = "\n")
}
event <- function(kind, ...) c(list(schema_version = "mantra.progress-event/v1alpha1", event = kind, command = "fit"), list(...))

test_that("status settings become the command line's flags, and nothing when status is off", {
  withr::local_options(mantra.progress = NULL, rlang_interactive = FALSE)
  plan <- progress_plan(mantra_progress(show = TRUE, verbosity = "verbose", interval = "500ms"))
  expect_identical(plan$values, list(verbosity = "verbose", progress_interval = "500ms", progress = "on"))
  expect_true(is.function(plan$callback))

  plan <- progress_plan(mantra_progress(file = "status.jsonl"))
  expect_identical(plan$values$progress_file, "status.jsonl")
  expect_identical(plan$values$progress_format, "jsonl")
  expect_null(plan$callback)

  # Off says so, and a verbosity without status is not passed.
  expect_identical(progress_plan(FALSE)$values, list(progress = "off"))
  expect_identical(progress_plan(mantra_progress(show = FALSE, verbosity = "quiet"))$values, list(progress = "off"))
  withr::local_options(mantra.progress = mantra_progress(show = TRUE))
  expect_identical(progress_plan(NULL)$values$progress, "on")
})

test_that("a setting that is not one is refused", {
  expect_error(mantra_progress(show = NA), "TRUE, FALSE or NULL")
  expect_error(mantra_progress(verbosity = "loud"))
  expect_error(mantra_progress(on_event = "print"), "must be a function")
  expect_error(progress_plan("on"), "mantra_progress")
})

test_that("the callback gives each status line to the handler as a list", {
  seen <- list()
  plan <- progress_plan(mantra_progress(show = TRUE, on_event = function(event) seen[[length(seen) + 1L]] <<- event))
  plan$callback('{"event": "progress", "completed": 3, "counts": {"warnings": 1}}')
  expect_identical(seen, list(list(event = "progress", completed = 3L, counts = list(warnings = 1L))))
})

test_that("each state of a run is said in words", {
  text <- progress_text(list(
    event("run_started"),
    event("phase_started", phase = "information", information_kind = "monte_carlo_expected_fim"),
    event("phase_started", phase = "covariance"),
    event("phase_completed", phase = "fit", message = "1.2s"),
    event("warning_summary", counts = list(warnings = 2)),
    event("artifact_written", path = "out/{braces}.json"),
    event("run_partial", elapsed_ms = 2500, counts = list(failed_subjects = 2, warnings = 1)),
    event("run_failed", message = "read model.json"),
    event("run_completed", elapsed_ms = 61234)
  ))
  expect_match(text, "Running `mantra fit`", fixed = TRUE)
  expect_match(text, "information (\"monte_carlo_expected_fim\")", fixed = TRUE)
  expect_match(text, "covariance")
  expect_match(text, "fit [1.2s]", fixed = TRUE)
  expect_match(text, "2 warnings; R raises them", fixed = TRUE)
  expect_match(text, "out/{braces}.json", fixed = TRUE)
  expect_match(text, "captured failures in 2.5s: 2 failed subjects, 1 warnings", fixed = TRUE)
  expect_match(text, "failed: read model.json", fixed = TRUE)
  expect_match(text, "completed in 61.2s", fixed = TRUE)
  expect_identical(progress_text(list(event("a_future_event"))), "")
})

test_that("counts and iterations drive one bar for each phase, closed when the phase ends", {
  calls <- list()
  note <- function(what) function(...) {
    calls[[length(calls) + 1L]] <<- c(list(what = what), list(...))
    paste0("bar-", sum(vapply(calls, function(call) call$what == "open", TRUE)))
  }
  local_mocked_bindings(cli_progress_bar = note("open"), cli_progress_update = note("update"),
    cli_progress_done = note("done"), .package = "cli")
  progress_text(list(
    event("progress", phase = "information", unit = "replicate_set", completed = 3, total = 8),
    event("progress", phase = "information", unit = "replicate_set", completed = 4, total = 8),
    event("fit_iteration", phase = "fit", unit = "outer_iteration", completed = 4,
      metrics = list(objective = 128.44, gradient_norm = 0.00031), rejection = "poor-model-agreement"),
    event("phase_completed", phase = "fit")
  ))
  expect_identical(vapply(calls, function(call) call$what, ""),
    c("open", "update", "update", "done", "open", "update", "done"))
  expect_identical(calls[[1]]$name, "information (replicate set)")
  expect_identical(calls[[1]]$total, 8)
  expect_identical(vapply(calls[c(2, 3, 6)], function(call) call$set, 1), c(3, 4, 4))
  # The iterations of a fit have no total.
  expect_true(is.na(calls[[5]]$total))
  expect_identical(calls[[6]]$status, "objective 128.44, gradient 3.1e-04, rejected: poor-model-agreement")
  expect_identical(calls[[7]]$id, "bar-2")
})
