# Copied from mantra-r `tests/testthat/test-commands.R` by tools/sync-upstream.R; do not edit. Change it in mantra-r
# and run `just sync`. `tools/UPSTREAM` names the commit.

spec <- mantra_command_spec()
commands <- Filter(function(entry) entry$name != "schema" && !isTRUE(entry$interactive), spec$commands)
function_name <- function(command) paste0("mantra_", gsub("[- ]", "_", command))

test_that("every CLI subcommand has an R function taking every one of its flags", {
  for (entry in commands) {
    name <- function_name(entry$name)
    expect_true(exists(name, envir = asNamespace("mantralite")), info = name)
    formals <- names(formals(get(name, envir = asNamespace("mantralite"))))
    ids <- vapply(entry$arguments, function(arg) arg$id, "")
    expect_setequal(setdiff(formals, c("solver", "solver_telemetry", "progress")), ids)
  }
  globals <- setdiff(
    vapply(spec$global, function(arg) arg$id, ""),
    c("solver_telemetry", mantralite:::progress_flags)
  )
  expect_setequal(names(formals(mantra_solver)), globals)
})

test_that("arguments become the CLI's argv", {
  root <- Sys.getenv("MANTRA_ROOT", unset = file.path("..", "..", ".."))
  model <- file.path(root, "fixtures", "one_compartment_oral.model.json")
  events <- file.path(root, "fixtures", "one_compartment_oral.events.json")
  skip_if_not(file.exists(model))
  result <- mantra_information(
    model, events,
    kind = "individual_expected_fim_at_eta_zero", seed = 7,
    solver = mantra_solver(generic_ode_rtol = 1e-9, generic_ode_state_atol = c(central = 1e-12))
  )
  argv <- attr(result, "argv")
  # The global flags come before the subcommand (mantra-r issue #7).
  at <- match("information", argv)
  expect_identical(argv[at + 0:2], c("information", model, events))
  expect_lt(match("--generic-ode-rtol", argv), at)
  expect_true(all(c("--seed", "7", "--generic-ode-rtol", "1.0000000000000001e-09") %in% argv))
  expect_true("central=9.9999999999999998e-13" %in% argv)
})

test_that("CLI errors are R conditions and unknown arguments are refused before running", {
  expect_error(mantra_units("m/s", to = "km/h", nonsense = 1))
  expect_error(mantra_run("units", list(from = "m", bogus = TRUE)), "no argument `bogus`")
  expect_error(mantra_run("no-such-command"), "no command")
  error <- tryCatch(mantra_information("missing.json", "missing.json"), error = identity)
  expect_s3_class(error, "mantra_error")
  expect_match(conditionMessage(error), "missing.json")
})

test_that("stdout-only commands return their JSON", {
  units <- mantra_units("mg", to = "ug")
  expect_true(units$commensurable)
  expect_equal(units$factor, 1000)
  catalog <- mantra_optimizers()
  expect_true(any(vapply(catalog, function(entry) identical(entry$name, "rtr"), logical(1))))
  utils::capture.output(help <- mantra_cli_help("fit"))
  expect_match(help, "--optimizer", fixed = TRUE)
})

test_that("the package exposes no interactive command and refuses one by name", {
  interactive <- Filter(function(entry) isTRUE(entry$interactive), spec$commands)
  expect_true(any(vapply(interactive, function(entry) entry$name == "ui", logical(1))))
  for (entry in interactive) {
    expect_false(exists(function_name(entry$name), envir = asNamespace("mantralite")), info = entry$name)
  }
  result <- jsonlite::fromJSON(
    mantralite:::rust_run(c("mantra", "ui"), mantralite:::package_version(), "test", NULL),
    simplifyVector = FALSE
  )
  expect_identical(result$status, "error")
  expect_match(result$error, "interactive")
})

test_that("an edit of a model package is a model that pipes to the next edit (issue #59)", {
  path <- file.path(tempdir(), "piped.model.json")
  unlink(path)
  model <- mantra_model_new(path, id = "pk", template = "one_compartment_oral") |>
    mantra_model_add_parameter("F", 0.9, unit = "1", domain = "bounded:0,1") |>
    mantra_model_set_covariance("ETA_CL", "ETA_V", 0.02)
  expect_s3_class(model, "mantra_model")
  expect_s3_class(model, "mantra_model_set_covariance")
  expect_identical(model$path, normalizePath(path))
  expect_true(model$compiles)
  expect_identical(model$operations[[1]]$kind, "set_covariance")
  # The file at `path` is what was edited: no temporary `--output` was injected.
  inspected <- mantra_inspect_model(path)
  expect_identical(inspected$semantic_hash, model$semantic_hash)
  package <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  expect_identical(package$scientific_model$parameters[[6]]$id, "F")
  expect_equal(package$scientific_model$random_effects[[1]]$covariance[[1]][[2]], 0.02)
  # A dry run reports and writes nothing, so it is not a model.
  dry <- mantra_model_set_parameter(model, "CL", value = 9, dry_run = TRUE)
  expect_false(inherits(dry, "mantra_model"))
  expect_null(dry$output)
  expect_identical(mantra_inspect_model(path)$semantic_hash, model$semantic_hash)
  # `show` is text by default and a list with `format = "json"`.
  shown <- mantra_model_show(model)
  expect_s3_class(shown, "mantra_text")
  expect_match(shown, "CL_i = CL * exp(ETA_CL)", fixed = TRUE)
  described <- mantra_model_show(model, format = "json")
  expect_true(is.list(described))
  expect_identical(described$text[["/individual_parameters/0/expression"]], "CL * exp(ETA_CL)")
  # A non-compiling edit is reported, not refused, and `check` reports failure.
  broken <- mantra_model_remove_parameter(model, "CL")
  expect_false(broken$compiles)
  expect_warning(checked <- mantra_model_check(broken), "failure")
  expect_false(checked$compiles)
  unlink(path)
})

test_that("the package computes on the host only and refuses a device by name", {
  root <- Sys.getenv("MANTRA_ROOT", unset = file.path("..", "..", ".."))
  model <- file.path(root, "fixtures", "one_compartment_oral.model.json")
  events <- file.path(root, "fixtures", "one_compartment_oral.events.json")
  skip_if_not(file.exists(model))
  expect_error(mantra_simulate(model, events, solver = mantra_solver(device = "cuda")), "cuda")
  host <- mantra_simulate(model, events, solver = mantra_solver(device = "off"))
  expect_identical(unclass(host)[], unclass(mantra_simulate(model, events))[], ignore_attr = TRUE)
})

test_that("the update check answers as text or as a result, from the address it is given", {
  release <- tempfile(fileext = ".json")
  on.exit(unlink(release), add = TRUE)
  writeLines("{\"tag_name\":\"v999.0.0\"}", release)
  # A file address: the test reaches no network.
  previous <- Sys.getenv("MANTRA_UPDATE_URL", unset = NA)
  on.exit(if (is.na(previous)) Sys.unsetenv("MANTRA_UPDATE_URL") else
    Sys.setenv(MANTRA_UPDATE_URL = previous), add = TRUE)
  path <- normalizePath(release, winslash = "/")
  Sys.setenv(MANTRA_UPDATE_URL = paste0("file://", if (startsWith(path, "/")) "" else "/", path))
  expect_match(mantra_update_check(), "mantra 999.0.0 is available", fixed = TRUE)
  expect_identical(mantra_update_check(format = "json")$status, "newer")
  Sys.setenv(MANTRA_UPDATE_URL = "file:///no-such-release")
  expect_identical(mantra_update_check(format = "json")$status, "unavailable")
})
