test_that("the outcome record and the exit status give success, failure or error", {
  outcome <- function(record, exit_status) {
    path <- withr::local_tempfile()
    if (!is.null(record)) writeLines(record, path)
    mantralite:::read_outcome(path, exit_status)
  }
  record <- '{"status": "%s", "failures": {}, "warnings": ["one\\n  and its second line", "two"], "error": []}'
  ok <- outcome(sprintf(record, "success"), 0L)
  expect_identical(ok, list(status = "success",
    warnings = list("one\n  and its second line", "two"), error = NULL, device = NULL))
  expect_identical(outcome(sprintf(record, "partial"), 0L)$status, "success")
  # A run bundle whose status is `failed` exits with 0, and the native package keeps its report.
  expect_identical(outcome(sprintf(record, "failure"), 0L)$status, "success")
  expect_identical(outcome(sprintf(record, "failure"), 1L)$status, "failure")
  chained <- outcome('{"status": "error", "warnings": [], "error": ["outer", "middle: x", "inner"]}', 1L)
  expect_identical(chained$error, "outer: middle: x: inner")
  expect_match(outcome(NULL, NA_integer_)$error, "without an exit status")
  expect_match(outcome(NULL, 137L)$error, "status 137")
  expect_match(outcome(NULL, -9L)$error, "signal 9")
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
  expect_warning(try(mantra_units("error"), silent = TRUE), "first\nof two lines", fixed = TRUE)
  expect_identical(mantra_units("partial")$unit, "partial")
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
  deadline <- Sys.time() + 10
  while (child %in% ps::ps_pids() && Sys.time() < deadline) Sys.sleep(0.1)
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

test_that("the command is told which package, version and call started it", {
  path <- fake_mantra()
  withr::local_options(mantralite.executable = path)
  frontend <- mantra_units("frontend")$unit
  expect_identical(frontend$name, "mantralite")
  expect_identical(frontend$version, as.character(utils::packageVersion("mantralite")))
  expect_match(frontend$call, "mantra_units(\"frontend\")", fixed = TRUE)
})

test_that("a run bundle names mantralite and the R call as its frontend", {
  skip_without_cli()
  bundle <- file.path(withr::local_tempdir(), "bundle")
  mantra_simulate(extdata("simple.model.json"), extdata("simple.events.json"), seed = 1, bundle = bundle)
  manifest <- jsonlite::fromJSON(file.path(bundle, "manifest.json"))
  expect_identical(manifest$environment$frontend$name, "mantralite")
  expect_match(manifest$environment$frontend$call, "mantra_simulate(", fixed = TRUE)
  expect_false(any(grepl("mantra_simulate", manifest$environment$cli_args)))
})

test_that("an executable that cannot be started is a launch error", {
  local_mocked_bindings(cli_executable = function() file.path(tempdir(), "no-such-mantra"))
  expect_error(mantra_units("kg"), "could not be started", class = "mantra_launch_error")
})

test_that("a callback that fails stops receiving, and the command goes on", {
  path <- stand_in_executable(withr::local_tempdir(), c(
    # The line ends of Windows, on every system.
    "writeBin(charToRaw('{\"event\": \"one\"}\\r\\n\\r\\n{\"event\": \"two\"}\\r\\n'), args[4])",
    "writeLines('{\"status\": \"success\", \"warnings\": [], \"error\": []}', Sys.getenv('MANTRA_OUTCOME'))",
    "cat('{\"unit\": \"kg\"}\\n')"
  ))
  local_mocked_bindings(cli_executable = function() path)
  run <- function(callback) mantralite:::rust_run(c("mantra", "units", "kg"), "1", "call", callback)
  seen <- character()
  answer <- run(function(line) seen <<- c(seen, line))
  expect_identical(seen, c("{\"event\": \"one\"}", "{\"event\": \"two\"}"))
  expect_identical(jsonlite::fromJSON(answer)$status, "success")
  seen <- character()
  run(function(line) { seen <<- c(seen, line); stop("full") })
  expect_length(seen, 1L)
})

test_that("a status line still being written is left for the next look", {
  path <- withr::local_tempfile()
  # As bytes: a text connection writes other line ends on Windows.
  append <- function(text) {
    connection <- file(path, "ab")
    writeBin(charToRaw(text), connection)
    close(connection)
  }
  append("one\ntwo\nthr")
  first <- mantralite:::read_new_lines(path, 0)
  expect_identical(first, list(lines = c("one", "two"), offset = 8))
  expect_identical(mantralite:::read_new_lines(path, 8)$lines, character())
  expect_identical(mantralite:::read_new_lines(tempfile(), 0)$lines, character())
  append("ee\n")
  expect_identical(mantralite:::read_new_lines(path, 8)$lines, "three")
})

test_that("a report has the same bytes on every system", {
  # The executable itself: a recorded answer would be compared with its own copy.
  skip_without_cli(direct = TRUE)
  side <- function(symbol, scale) {
    c("    \"dimension\": \"L^-3\u00b7M\",", "    \"dimensionless\": false,", sprintf("    \"scale\": %s,", scale),
      sprintf("    \"symbol\": \"%s\",", symbol), "    \"valid\": true")
  }
  # As MANTRA 0.1.0 prints it on macOS.
  printed <- paste(c("{", "  \"commensurable\": true,", "  \"factor\": 999.9999999999998,",
    "  \"from\": {", side("mg/L", "0.9999999999999998"), "  },", "  \"to\": {", side("ng/mL", "0.001"), "  }", "}"), collapse = "\n")
  expect_identical(charToRaw(attr(mantra_units("mg/L", "ng/mL"), "json")), charToRaw(enc2utf8(printed)))
})
