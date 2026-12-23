test_that("the executable is taken from the option, then MANTRA_CLI, then the PATH", {
  first <- fake_mantra()
  second <- fake_mantra()
  withr::local_envvar(MANTRA_CLI = second)
  withr::local_options(mantralite.executable = first)
  info <- mantra_cli_info()
  expect_true(info$available)
  expect_identical(info$path, normalizePath(first))
  expect_match(info$source, "mantralite.executable")
  withr::local_options(mantralite.executable = NULL)
  info <- mantra_cli_info()
  expect_identical(info$path, normalizePath(second))
  expect_match(info$source, "MANTRA_CLI")
  withr::local_envvar(MANTRA_CLI = NA, PATH = dirname(first))
  info <- mantra_cli_info()
  expect_identical(info$path, normalizePath(first))
  expect_identical(info$source, "PATH")
  expect_length(unlist(info$differences), 0L)
})

test_that("a setting that names no file is an error and nothing else is tried", {
  good <- fake_mantra()
  withr::local_envvar(MANTRA_CLI = good)
  withr::local_options(mantralite.executable = file.path(tempdir(), "no such mantra"))
  info <- mantra_cli_info()
  expect_false(info$available)
  expect_match(info$reason, "is not a file")
  expect_false(mantra_cli_available())
  expect_error(mantra_units("kg"), class = "mantra_cli_missing")
})

test_that("with no executable, commands fail by name and everything local works", {
  withr::local_envvar(MANTRA_CLI = NA, PATH = tempdir())
  withr::local_options(mantralite.executable = NULL)
  expect_false(mantra_cli_available())
  expect_output(print(mantra_cli_info()), "not available")
  error <- expect_error(mantra_units("kg"), class = "mantra_cli_missing")
  expect_match(conditionMessage(error), "mantralite.executable")
  # The catalog, argument checks and result readers need no executable.
  expect_identical(mantra_command_spec()$schema_version, "mantra.command-spec/v1alpha1")
  expect_error(mantra_run("fit", list(nonsense = 1)), "has no argument")
  expect_s3_class(mantra_read_result(extdata("simple.fit.json"), "fit"), "mantra_fit")
})

test_that("an executable that is not a compatible MANTRA is refused with the reason", {
  skip_on_os("windows")
  dir <- tempfile()
  dir.create(dir)
  not_mantra <- file.path(dir, "mantra")
  writeLines(c("#!/bin/sh", "echo hello"), not_mantra)
  Sys.chmod(not_mantra, "0755")
  withr::local_options(mantralite.executable = not_mantra)
  expect_false(mantra_cli_available())
  expect_error(mantra_units("kg"), class = "mantra_cli_incompatible")

  writeLines(c("#!/bin/sh", "echo '{\"schema_version\": \"mantra.command-spec/v9\", \"version\": \"9.0.0\", \"commands\": []}'"), not_mantra)
  Sys.chmod(not_mantra, "0755")
  Sys.setFileTime(not_mantra, Sys.time() + 5)
  expect_match(mantra_cli_info()$reason, "command-spec/v9")
})

test_that("an executable with other commands is used, and named once", {
  skip_on_os("windows")
  path <- fake_mantra()
  catalog <- jsonlite::fromJSON(mantralite:::snapshot_text(), simplifyVector = FALSE)
  catalog$commands <- c(catalog$commands, list(list(name = "brand-new", arguments = list())))
  writeLines(jsonlite::toJSON(catalog, auto_unbox = TRUE, null = "null"),
    file.path(dirname(path), "catalog.json"))
  withr::local_options(mantralite.executable = path)
  expect_identical(mantra_cli_info()$differences$only_in_cli, "brand-new")
  seen <- character()
  withCallingHandlers(
    for (run in 1:2) mantra_units("kg"),
    warning = function(warning) {
      seen <<- c(seen, conditionMessage(warning))
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(sum(grepl("brand-new", seen)), 1L)
})
