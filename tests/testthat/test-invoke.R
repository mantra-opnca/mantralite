# How arguments become a command line and an answer becomes an R object, which is mantra-r's code
# (R/invoke.R). `rust_run()` is replaced where a command would run.

scratch_env <- function() list2env(list(paths = character()))

test_that("a number is written as the command line parses it", {
  expect_identical(format_value(20000000, "integer", "n"), "20000000")
  expect_identical(as.numeric(format_value(0.1, "number", "x")), 0.1)
  expect_identical(format_value("a", "string", "x"), "a")
  expect_error(format_value(1.5, "integer", "seed"), "`seed` must be a non-negative whole number")
  expect_error(format_value(-1, "integer", "seed"), "non-negative")
  expect_error(format_value("1", "number", "tol"), "`tol` must be a number")
})

test_that("an R object given where a file is read is written as that file", {
  scratch <- scratch_env()
  withr::defer(unlink(scratch$paths))
  expect_identical(materialize("a/path.json", "model", scratch), "a/path.json")
  expect_identical(materialize(structure(list(path = "m.json"), class = "mantra_model"), "model", scratch), "m.json")
  data <- data.frame(ID = 1:2, DV = c(0.5, NA))
  csv <- materialize(data, "source", scratch)
  expect_identical(readLines(csv), c("\"ID\",\"DV\"", "1,0.5", "2,"))
  # A result goes on as its bytes; one edited since, and any other list, as JSON.
  fit <- mantra_read_result(extdata("simple.fit.json"), "fit")
  # On Windows the line ends are not the report's: `materialize()` writes them as text, in mantra-r too.
  if (.Platform$OS.type != "windows") {
    expect_identical(read_text(materialize(fit, "fit", scratch)), paste0(attr(fit, "json"), "\n"))
  }
  fit$converged <- FALSE
  expect_false(read_json_file(materialize(fit, "fit", scratch))$converged)
  # A number an R list holds is written with 15 significant digits (jsonlite's most).
  expect_equal(read_json_file(materialize(list(a = 1 / 3, b = NULL), "x", scratch)), list(a = 1 / 3, b = NULL), tolerance = 1e-14)
  expect_error(materialize(1, "model", scratch), "`model` must be a path or an R object")
})

test_that("each kind of flag is written as it is declared", {
  flag <- function(value, ...) {
    arg <- utils::modifyList(list(id = "a_flag", long = "a-flag", value_type = "string", action = "set"), list(...))
    flag_values(arg, value, scratch_env())
  }
  expect_identical(flag(TRUE, action = "set_true"), "--a-flag")
  expect_identical(flag(FALSE, action = "set_true"), character())
  expect_error(flag(NA, action = "set_true"), "TRUE or FALSE")
  expect_identical(flag(FALSE, value_type = "logical"), c("--a-flag", "false"))
  # A flag that may stand alone.
  expect_identical(flag(TRUE, min_values = 0L, value_type = "integer"), "--a-flag")
  expect_identical(flag(FALSE, min_values = 0L, value_type = "integer"), character())
  expect_identical(flag(12, min_values = 0L, value_type = "integer"), c("--a-flag", "12"))
  # A repeated flag, plain and keyed.
  expect_identical(flag(c("a", "b"), action = "append"), c("--a-flag", "a", "--a-flag", "b"))
  expect_identical(flag(c(A = 0.5, B = 2), action = "append", value_name = "STATE=ATOL"), c("--a-flag", "A=0.5", "--a-flag", "B=2"))
  expect_identical(flag(list(pk = "pk.json"), action = "append", value_name = "NAMESPACE=PATH"), c("--a-flag", "pk=pk.json"))
})

test_that("a command that is not one, and an argument it lacks or does not have, are named", {
  expect_error(mantra_run("no such command", list()), "no command `no such command`")
  expect_error(mantra_run("fit", list(nonsense = 1)), "`mantra fit` has no argument `nonsense`")
  expect_error(mantra_run("fit", list()), "`model` is required")
  expect_error(mantra_solver(nonsense = 1))
})

# Runs `expr` with an executable that answers with `stdout`, or writes `file` where `--output`
# says, and keeps what it was given.
answering <- function(expr, stdout = NULL, file = NULL, status = "success", env = parent.frame()) {
  args <- NULL
  local_mocked_bindings(rust_run = function(arguments, version, call, progress = NULL) {
    args <<- arguments
    if (!is.null(file)) writeLines(file, arguments[[match("--output", arguments) + 1L]])
    as.character(jsonlite::toJSON(list(status = status, stdout = as.list(stdout), warnings = list(), error = NULL),
      auto_unbox = TRUE, null = "null"))
  }, .package = "mantralite")
  value <- force(expr)
  list(value = value, args = args)
}

test_that("a report, a stored file that is not JSON and a list of records keep their shapes", {
  report <- answering(mantra_inspect_model("m.json"), file = '{"schema_version": "s", "compiles": true}')
  expect_s3_class(report$value, c("mantra_inspect_model", "mantra_result"), exact = TRUE)
  expect_identical(report$args[1:2], c("mantra", "inspect-model"))
  expect_true(report$value$compiles)
  drawn <- answering(mantra_project_artifact("fit-1", "dir", "draws"), file = c('{"a": 1}', '{"a": 2}'))$value
  expect_s3_class(drawn, "mantra_text")
  expect_output(print(drawn), "{\"a\": 2}", fixed = TRUE)

  records <- answering(mantra_simulate("m.json", "e.json"), file = '[{"time": 0, "value": 1}, {"time": 1, "value": 2}]')$value
  expect_identical(as.data.frame(records)$value, 1:2)
  expect_output(print(records), "entries: 2")
  expect_error(as.data.frame(report$value), "not an array of records")
  expect_identical(as.character(records), attr(records, "json"))
})

test_that("an edit that wrote a package is the package", {
  package <- withr::local_tempfile(fileext = ".json")
  writeLines("{}", package)
  report <- jsonlite::toJSON(list(output = package, scientific_model = "m", schema_version = "s", semantic_hash = "h",
    compiles = FALSE, compile_error = "no endpoint"), auto_unbox = TRUE)
  edited <- answering(mantra_model_remove_mixture("m.json", keep = "a", output = package), stdout = as.character(report))$value
  expect_s3_class(edited, "mantra_model")
  expect_identical(edited$path, normalizePath(package))
  expect_identical(materialize(edited, "model", scratch_env()), edited$path)
  expect_output(print(edited), "compiles: no, no endpoint")
})

test_that("a bundle is printed with where it is and how it ended", {
  bundle <- extdata("bundle")
  manifest <- structure(read_json_file(file.path(bundle, "manifest.json")), class = "mantra_bundle_manifest", dir = bundle)
  expect_output(print(manifest), "command: fit  status: ")
  fit <- mantra_read_result(extdata("simple.fit.json"), "fit")
  attr(fit, "bundle") <- manifest
  text <- paste(capture.output(print(fit)), collapse = "\n")
  expect_match(text, "<mantra fit result>", fixed = TRUE)
  expect_match(text, paste0("bundle: ", bundle), fixed = TRUE)
  expect_match(text, "more)", fixed = TRUE)
})

test_that("a command's help is printed and returned", {
  local_mocked_bindings(rust_run = function(args, ...) {
    expect_identical(args, c("mantra", "model", "show", "--help"))
    '{"status": "success", "error": "Usage: mantra model show"}'
  })
  expect_output(text <- mantra_cli_help("model show"), "Usage")
  expect_identical(text, "Usage: mantra model show")
})
