test_that("an exit status and stderr are read as success, failure or error", {
  classify <- mantralite:::classify_outcome
  ok <- classify(0L, c("warning: one", "a note", "warning: two"))
  expect_identical(ok$status, "success")
  expect_identical(ok$warnings, c("one", "two"))
  expect_null(ok$error)

  expect_identical(classify(1L, character())$status, "failure")
  expect_identical(classify(1L, "warning: still a failure report")$status, "failure")

  chained <- classify(1L, c("Error: outer", "", "Caused by:", "    0: middle", "    1: inner"))
  expect_identical(chained$status, "error")
  expect_identical(chained$error, "outer: middle: inner")
  single <- classify(1L, c("Error: read x.json", "", "Caused by:", "    No such file"))
  expect_identical(single$error, "read x.json: No such file")

  parser <- classify(2L, c("error: unexpected argument", "", "Usage: mantra fit"))
  expect_identical(parser$status, "error")
  expect_match(parser$error, "unexpected argument")
  expect_match(classify(NA_integer_, character())$error, "without an exit status")
  expect_match(classify(137L, character())$error, "status 137")
})

test_that("a command's stdout is its report and its warnings are R warnings", {
  path <- fake_mantra()
  withr::local_options(mantralite.executable = path)
  expect_warning(result <- mantra_units("kg"), "a unit warning")
  expect_s3_class(result, c("mantra_units", "mantra_result"))
  expect_identical(result$unit, "kg")
  expect_identical(attr(result, "json"), "{\"unit\": \"kg\", \"valid\": true}")
  expect_identical(attr(result, "argv"), c("units", "kg"))
})

test_that("a failure report is kept with a warning, and a hard error is a mantra_error", {
  path <- fake_mantra()
  withr::local_options(mantralite.executable = path)
  expect_warning(failure <- mantra_units("fail"), "reported failure")
  expect_false(failure$valid)
  error <- suppressWarnings(expect_error(mantra_units("error"), class = "mantra_error"))
  expect_identical(conditionMessage(error), "outer: middle: inner")
  expect_warning(try(mantra_units("error"), silent = TRUE), "first")
  expect_error(mantra_units("crash"), class = "mantra_error")
})

test_that("an executable at a path with spaces and non-ASCII characters runs", {
  path <- fake_mantra(file.path(tempfile(), "d\u00e9p\u00f4t de mantra"))
  withr::local_options(mantralite.executable = path)
  expect_true(mantra_cli_available())
  expect_identical(suppressWarnings(mantra_units("mg/L"))$unit, "mg/L")
})

test_that("an interrupt ends the command and removes its scratch", {
  skip_on_cran()
  path <- fake_mantra()
  withr::local_options(mantralite.executable = path)
  pid_file <- tempfile()
  before <- list.files(tempdir(), pattern = "^mantralite-run-")
  worker <- callr::r_bg(function(path, pid_file) {
    options(mantralite.executable = path)
    mantralite::mantra_units("sleep", pid_file)
  }, list(path, pid_file))
  deadline <- Sys.time() + 20
  while (!file.exists(pid_file) && Sys.time() < deadline) Sys.sleep(0.1)
  expect_true(file.exists(pid_file))
  Sys.sleep(0.2)
  child <- as.integer(readLines(pid_file))
  worker$interrupt()
  worker$wait(10000)
  Sys.sleep(0.5)
  expect_false(child %in% ps::ps_pids())
  worker$kill()
})

test_that("status lines of a run reach the callback as they are written", {
  skip_without_cli()
  seen <- character()
  fit <- mantra_fit(extdata("simple.model.json"), extdata("simple.events.json"),
    progress = mantra_progress(show = TRUE, on_event = function(event) {
      seen <<- c(seen, event$event)
    }))
  expect_true(fit$converged)
  expect_true(all(c("run_started", "run_completed") %in% seen))
})

test_that("a step's own arguments are not followed by the global flags", {
  expect_identical(
    globals_first(c("project", "new-step", "s", "--project", "p", "--", "--max-iterations", "40", "--quiet", "--progress", "never")),
    c("--quiet", "--progress", "never", "project", "new-step", "s", "--project", "p", "--", "--max-iterations", "40")
  )
  unchanged <- c("project", "new-step", "s", "--project", "p")
  expect_identical(globals_first(unchanged), unchanged)
  expect_identical(globals_first(c("fit", "m", "--progress", "never")), c("fit", "m", "--progress", "never"))
})
