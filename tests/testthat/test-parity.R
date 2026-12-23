# The native package's R/CLI parity matrix (MANTRA's `validation/r_cli_parity/parity.R`) with
# mantralite as the R side: every command function's report, written files and run bundle are
# the bytes the `mantra` binary writes for the same arguments. The matrix calls the native
# package by name, so its text is read with `mantra::` as `mantralite::`.
#
# Two declared differences, each a gap of the installed binary that the in-process library does
# not have (mantra-r issue #5, items 3 and 4), and nothing else:
#   - a bundle written through the binary records no frontend, so `mantra-r` is not asked for;
#   - the binary records its own path as the first argument, so the recorded arguments are
#     compared after it.
#
# Runs under `just parity-live` (MANTRALITE_PARITY=1) with a MANTRA checkout (MANTRA_ROOT) and
# its built executable (MANTRA_CLI).
root <- Sys.getenv("MANTRA_ROOT", unset = "")
cli <- Sys.getenv("MANTRA_CLI", unset = "")
parity <- file.path(root, "validation", "r_cli_parity", "parity.R")
skip_if_not(
  identical(Sys.getenv("MANTRALITE_PARITY"), "1") && file.exists(parity) && file.exists(cli),
  "needs MANTRALITE_PARITY=1, MANTRA_ROOT and a built MANTRA_CLI"
)
text <- paste(readLines(parity, warn = FALSE), collapse = "\n")
replace <- function(text, from, to) {
  if (!grepl(from, text, fixed = TRUE)) stop("the parity matrix no longer contains: ", from)
  gsub(from, to, text, fixed = TRUE)
}
text <- replace(text, "mantra:::", "mantralite:::")
text <- replace(text, "mantra::", "mantralite::")
text <- replace(text, 'utils::packageVersion("mantra")', 'utils::packageVersion("mantralite")')
text <- replace(text, ' && identical(frontend, "mantra-r")', "")
text <- replace(
  text,
  'identical(unlist(environment$cli_args), c("mantra", attr(r_value, "argv")))',
  'identical(unlist(environment$cli_args)[-1], attr(r_value, "argv"))'
)
eval(parse(text = text, keep.source = FALSE))

test_that("every subcommand's report, written files and run bundle match the binary's", {
  report <- suppressWarnings(run_parity(root, normalizePath(cli)))
  expect_length(report$uncovered_commands, 0L)
  for (case in report$cases) {
    expect_true(case$passed, info = paste(case$id, jsonlite::toJSON(case, auto_unbox = TRUE)))
  }
})

test_that("the comparison fails when the R call is not the CLI call", {
  old <- setwd(root)
  on.exit(setwd(old), add = TRUE)
  scratch <- tempfile("mantralite-parity-control-")
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  model <- "fixtures/one_compartment_oral.model.json"
  events <- "fixtures/one_compartment_oral.events.json"
  control <- list(
    id = "control", command = "diagnostics",
    r = function(out) mantra_diagnostics(model, events, npde_replicates = 20, seed = 7,
      bundle = file.path(out, "bundle")),
    cli = function(out) c("diagnostics", model, events, "--npde-replicates", "20", "--seed", "8",
      "--bundle", file.path(out, "bundle")),
    report = "output", files = character(), bundle = TRUE, volatile = NULL
  )
  result <- run_case(control, normalizePath(cli), scratch)
  expect_false(result$report_identical)
  expect_false(result$bundle$manifest_identical)
  expect_false(case_passed(result))
})
