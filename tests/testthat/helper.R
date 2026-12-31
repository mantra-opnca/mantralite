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

# A stand-in `mantra` for the transport's tests: a shell script that answers `commands` with the
# package's own catalog and otherwise does what its first argument names.
fake_mantra <- function(dir = tempfile("fake mantra \u00e9 ")) {
  testthat::skip_on_os("windows")
  dir.create(dir, recursive = TRUE)
  catalog <- file.path(dir, "catalog.json")
  writeLines(mantralite:::snapshot_text(), catalog, useBytes = TRUE)
  path <- file.path(dir, "mantra")
  writeLines(c(
    "#!/bin/sh",
    sprintf("catalog='%s'", catalog),
    "outcome() { printf '{\"status\": \"%s\", \"failures\": {}, \"warnings\": %s, \"error\": %s}' \"$1\" \"$2\" \"$3\" > \"$MANTRA_OUTCOME\"; }",
    "case \"$1\" in",
    "  commands) cat \"$catalog\" ;;",
    "  --device) printf '{\"status\": \"success\", \"failures\": {}, \"warnings\": [], \"error\": [], \"device\": %s}' \\",
    "      '{\"name\": \"cuda (a card)\", \"items_on_device\": 45, \"items_on_host\": {\"step limit\": 3}, \"start_seconds\": 0.3871234}' > \"$MANTRA_OUTCOME\";",
    "    printf '{\"unit\": \"on %s\"}\\n' \"$2\" ;;",
    "  units)",
    "    # A report on stdout with a warning, or a behaviour named by the unit. What stderr says",
    "    # is not what the record says, so a test sees which of the two was read.",
    "    case \"$2\" in",
    "      fail) echo 'Error: read from stderr' >&2; echo '{\"valid\": false}'; outcome failure '[]' '[]'; exit 1 ;;",
    "      error) echo 'warning: read from stderr' >&2;",
    "             outcome error '[\"first\\nof two lines\"]' '[\"outer\", \"middle\", \"inner\"]'; exit 1 ;;",
    "      partial) echo '{\"unit\": \"partial\"}'; outcome partial '[]' '[]' ;;",
    "      frontend) printf '{\"unit\": %s}\\n' \"$MANTRA_FRONTEND\"; outcome success '[]' '[]' ;;",
    "      crash) kill -9 $$ ;;",
    "      sleep) for last; do :; done; echo $$ > \"$last\"; exec sleep 30 ;;",
    "      *) outcome success '[\"a unit warning\"]' '[]'; printf '{\"unit\": \"%s\", \"valid\": true}\\n' \"$2\" ;;",
    "    esac ;;",
    "  *) outcome error '[]' '[\"unrecognized subcommand\"]'; exit 2 ;;",
    "esac"
  ), path)
  Sys.chmod(path, "0755")
  path
}

skip_without_cli <- function() {
  testthat::skip_if_not(mantra_cli_available(), "needs the MANTRA command line")
}

# A copy of MANTRA's project fixture in a workspace directory of the test's own.
fixture_store <- function() {
  root <- Sys.getenv("MANTRA_ROOT", path.expand("~/mantra"))
  store <- file.path(root, "validation", "project", "fixtures", "store")
  testthat::skip_if_not(dir.exists(store), "needs MANTRA's project fixture (MANTRA_ROOT)")
  skip_without_cli()
  workspace <- withr::local_tempdir(.local_envir = parent.frame())
  file.copy(store, workspace, recursive = TRUE)
  workspace
}

# Replaces functions of the package, given by name, for the test that calls it.
local_replaced <- function(replacements, env = parent.frame()) {
  do.call(testthat::local_mocked_bindings, c(replacements, list(.package = "mantralite", .env = env)))
}

refusal_code <- function(expr) tryCatch({ expr; "none" }, mantra_app_refusal = function(refusal) refusal$code)
