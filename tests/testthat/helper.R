# The application's API on the files shipped with the package, and a response to write to.
demo_state <- function() {
  inputs <- mantralite:::app_inputs(NULL, NULL, NULL, NULL, tempdir())
  mantralite:::app_state(inputs)
}
fake_response <- function() {
  response <- new.env()
  response$status <- 200L
  response
}

extdata <- function(name) system.file("extdata", name, package = "mantralite", mustWork = TRUE)

# An executable that runs the given R code with the command line as `args`: a `.cmd` shim on
# Windows and a shell script elsewhere, both naming the script by their own directory, so a path
# with spaces or non-ASCII characters is not written into either.
stand_in_executable <- function(dir, code) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  writeLines(c("args <- commandArgs(trailingOnly = TRUE)",
    "# Rscript writes a space in its own file name as ~+~.",
    "here <- dirname(gsub('~+~', ' ', sub('^--file=', '', grep('^--file=', commandArgs(), value = TRUE)), fixed = TRUE))",
    code), file.path(dir, "stand-in.R"), useBytes = TRUE)
  if (.Platform$OS.type == "windows") {
    path <- file.path(dir, "mantra.cmd")
    writeLines(c("@echo off",
      sprintf('"%s" --vanilla "%%~dp0stand-in.R" %%*', normalizePath(file.path(R.home("bin"), "Rscript.exe")))), path)
  } else {
    path <- file.path(dir, "mantra")
    # A test may leave the PATH without the tools R's own start script uses.
    writeLines(c("#!/bin/sh", "PATH=\"$PATH:/usr/bin:/bin\"", "export PATH",
      sprintf('exec "%s" --vanilla "${0%%/*}/stand-in.R" "$@"', file.path(R.home("bin"), "Rscript"))), path)
    Sys.chmod(path, "0755")
  }
  path
}

# A stand-in `mantra` for the transport's tests: it answers `commands` with the package's own
# catalog and otherwise does what its first argument names.
fake_mantra <- function(dir = tempfile("fake mantra \u00e9 ")) {
  path <- stand_in_executable(dir, c(
    "out <- function(text) cat(text, '\\n', sep = '')",
    "outcome <- function(status, warnings = '[]', error = '[]', extra = '') writeLines(sprintf(",
    "  '{\"status\": \"%s\", \"failures\": {}, \"warnings\": %s, \"error\": %s%s}', status, warnings, error, extra),",
    "  Sys.getenv('MANTRA_OUTCOME'))",
    "if (args[1] == 'commands') {",
    "  catalog <- file.path(here, 'catalog.json')",
    "  cat(readLines(catalog, encoding = 'UTF-8'), sep = '\\n', file = stdout())",
    "} else if (args[1] == '--device') {",
    "  outcome('success', extra = paste0(', \"device\": {\"name\": \"cuda (a card)\", \"items_on_device\": 45, ',",
    "    '\"items_on_host\": {\"step limit\": 3}, \"start_seconds\": 0.3871234}'))",
    "  out(sprintf('{\"unit\": \"on %s\"}', args[2]))",
    "} else if (args[1] == 'units') {",
    "  # A report on stdout with a warning, or a behaviour named by the unit. What stderr says",
    "  # is not what the record says, so a test sees which of the two was read.",
    "  switch(args[2],",
    "    fail = { message('Error: read from stderr'); out('{\"valid\": false}'); outcome('failure'); quit(status = 1) },",
    "    error = { message('warning: read from stderr')",
    "      outcome('error', '[\"first\\\\nof two lines\"]', '[\"outer\", \"middle\", \"inner\"]'); quit(status = 1) },",
    "    partial = { out('{\"unit\": \"partial\"}'); outcome('partial') },",
    "    frontend = { out(sprintf('{\"unit\": %s}', Sys.getenv('MANTRA_FRONTEND'))); outcome('success') },",
    "    crash = tools::pskill(Sys.getpid(), 9L),",
    "    sleep = { writeLines(as.character(Sys.getpid()), args[length(args)]); Sys.sleep(30) },",
    "    { outcome('success', '[\"a unit warning\"]')",
    "      out(sprintf('{\"unit\": \"%s\", \"valid\": true}', args[2])) })",
    "} else {",
    "  outcome('error', error = '[\"unrecognized subcommand\"]'); quit(status = 2)",
    "}"
  ))
  writeLines(mantralite:::snapshot_text(), file.path(dir, "catalog.json"), useBytes = TRUE)
  path
}

# A copy of MANTRA's project fixture in a workspace directory of the test's own.
fixture_store <- function(env = parent.frame()) {
  store <- mantra_file("validation", "project", "fixtures", "store")
  skip_without_cli(env)
  workspace <- withr::local_tempdir(.local_envir = env)
  file.copy(store, workspace, recursive = TRUE)
  # Git keeps no empty directory.
  for (name in c("jobs", "steps")) dir.create(file.path(workspace, "store", name), showWarnings = FALSE)
  workspace
}

# Replaces functions of the package, given by name, for the test that calls it.
local_replaced <- function(replacements, env = parent.frame()) {
  do.call(testthat::local_mocked_bindings, c(replacements, list(.package = "mantralite", .env = env)))
}

refusal_code <- function(expr) tryCatch({ expr; "none" }, mantra_app_refusal = function(refusal) refusal$code)
