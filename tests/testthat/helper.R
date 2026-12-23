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
    "case \"$1\" in",
    "  commands) cat \"$catalog\" ;;",
    "  units)",
    "    # A report on stdout with a warning, or a behaviour named by the unit.",
    "    case \"$2\" in",
    "      fail) echo '{\"valid\": false}'; exit 1 ;;",
    "      error) echo 'warning: first' >&2; echo 'Error: outer' >&2; echo '' >&2;",
    "             echo 'Caused by:' >&2; echo '    0: middle' >&2; echo '    1: inner' >&2; exit 1 ;;",
    "      crash) kill -9 $$ ;;",
    "      sleep) for last; do :; done; echo $$ > \"$last\"; exec sleep 30 ;;",
    "      *) echo 'warning: a unit warning' >&2; printf '{\"unit\": \"%s\", \"valid\": true}\\n' \"$2\" ;;",
    "    esac ;;",
    "  *) echo \"error: unrecognized subcommand '$1'\" >&2; exit 2 ;;",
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
