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
  catalog$surface <- "sha256:another"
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

test_that("compatibility is read from the surface, and a changed default is named", {
  skip_on_os("windows")
  path <- fake_mantra()
  withr::local_options(mantralite.executable = path)
  file <- file.path(dirname(path), "catalog.json")
  # `commands.json` as text, so an empty list stays one.
  text <- mantralite:::snapshot_text()
  info <- mantra_cli_info()
  expect_match(info$surface, "^sha256:")
  expect_match(info$build$commit, "^([0-9a-f]{40}|unknown)$")
  expect_output(print(info), substr(info$build$commit, 1, 12), fixed = TRUE)
  rewrite <- function(edit, seconds) {
    writeLines(edit, file, useBytes = TRUE)
    Sys.setFileTime(path, Sys.time() + seconds)
    mantra_cli_info()
  }
  # Another build with the same surface: no difference, whatever its help says.
  same <- rewrite(sub(info$build$commit, strrep("0", 40), text, fixed = TRUE), 5)
  expect_identical(same$build$commit, strrep("0", 40))
  expect_length(unlist(same$differences), 0L)
  other <- sub(info$surface, paste0("sha256:", strrep("0", 64)), text, fixed = TRUE)
  catalog <- jsonlite::fromJSON(other, simplifyVector = FALSE)
  at <- which(vapply(catalog$commands, function(entry) entry$name, "") == "simulate")
  catalog$commands[[at]]$arguments[[1]]$default_values <- list("changed")
  changed <- rewrite(jsonlite::toJSON(catalog, auto_unbox = TRUE, null = "null"), 10)
  expect_identical(changed$differences$changed, "simulate")
  expect_true(changed$available)
  older <- rewrite(sub("\"surface\"", "\"unread\"", text, fixed = TRUE), 15)
  expect_false(older$available)
  expect_match(older$reason, "no command surface")
})

test_that("the executable's facts are printed with what differs from this package", {
  info <- structure(list(available = TRUE, version = "0.2.0", path = "/opt/mantra", source = "PATH",
    catalog_schema = "mantra.command-spec/v1alpha1", differences = list(only_in_cli = "new-command", only_in_package = character(),
      changed = c("fit", "simulate"))), class = "mantra_cli_info")
  text <- paste(capture.output(print(info)), collapse = "\n")
  expect_match(text, "<MANTRA command line 0.2.0>", fixed = TRUE)
  expect_match(text, "commands without a function: new-command", fixed = TRUE)
  expect_match(text, "commands with other arguments: fit, simulate", fixed = TRUE)
  expect_no_match(text, "functions without a command")
  probed <- mantralite:::probe_executable(file.path(tempdir(), "no-such-mantra"))
  expect_false(probed$compatible)
  expect_match(probed$reason, "could not be run")
})
