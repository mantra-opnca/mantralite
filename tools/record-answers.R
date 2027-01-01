# The executable's answers that tests replay where there is no executable
# (`tests/testthat/helper-answers.R`).
#
#   Rscript tools/record-answers.R            # copy MANTRA's test files, run the tests, record
#   Rscript tools/record-answers.R --check    # seconds: are the answers those of the pinned MANTRA?
#
# Recording needs MANTRA_ROOT (default ~/mantra) and MANTRA_CLI (default its release build), and
# the executable to be the one `tools/UPSTREAM` names.

pin <- file.path("tools", "UPSTREAM")
answers <- file.path("tests", "testthat", "_answers")
recorded <- file.path(answers, "UPSTREAM")
surface <- function(path) if (file.exists(path)) grep("^catalog-surface:", readLines(path), value = TRUE) else "nothing"

if ("--check" %in% commandArgs(trailingOnly = TRUE)) {
  if (!identical(surface(recorded), surface(pin))) {
    cat("the recorded answers are not those of the MANTRA in tools/UPSTREAM: run `just answers`\n")
    quit(status = 1)
  }
  cat("recorded answers: of the pinned MANTRA\n")
  quit(status = 0)
}

root <- path.expand(Sys.getenv("MANTRA_ROOT", "~/mantra"))
cli <- path.expand(Sys.getenv("MANTRA_CLI", file.path(root, "target", "release", "mantra")))
live <- jsonlite::fromJSON(paste(system2(cli, "commands", stdout = TRUE), collapse = "\n"), simplifyVector = FALSE)
if (!identical(paste("catalog-surface:", live$surface), surface(pin))) {
  stop("the executable is not the one the package was synced with: run `just sync` first", call. = FALSE)
}

# MANTRA's own files that tests read. Synthetic, and copied without the paths of the computer
# that made them.
files <- c(
  "validation/project/fixtures/store",
  "validation/design_criteria/fixtures/oral_combined.model.json",
  "validation/design_criteria/fixtures/oral_four.events.json",
  "validation/design_criteria/requests/d_full_natural.design-request.json",
  "validation/tte_processes/fixtures/entrant.model.json",
  "validation/tte_processes/fixtures/entrant.events.json",
  "validation/basic/fixtures/simple_initial.model.json",
  "validation/basic/fixtures/simple_population.events.json",
  "validation/adppk_binding/fixtures/pooled.expected-events.json",
  "fixtures/neural_hybrid_ode.model.json",
  "crates/mantra-cli/tests/fixtures/probe_population_prior.json",
  "crates/mantra-cli/tests/fixtures/probe_sampling.json"
)
copies <- file.path("tests", "testthat", "_mantra")
unlink(copies, recursive = TRUE)
for (file in files) {
  source <- file.path(root, file)
  inside <- if (dir.exists(source)) list.files(source, recursive = TRUE) else ""
  for (name in inside) {
    from <- if (nzchar(name)) file.path(source, name) else source
    to <- file.path(copies, file, name)
    if (!nzchar(name)) to <- file.path(copies, file)
    dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
    text <- readChar(from, file.size(from), useBytes = TRUE)
    text <- gsub(root, "/home/user/mantra", text, fixed = TRUE, useBytes = TRUE)
    for (word in c(path.expand("~"), Sys.info()[["user"]], Sys.info()[["nodename"]])) {
      if (grepl(word, text, fixed = TRUE, useBytes = TRUE)) stop(file, " names something of this computer: ", word, call. = FALSE)
    }
    writeBin(charToRaw(text), to)
  }
}

unlink(answers, recursive = TRUE)
Sys.setenv(MANTRALITE_ANSWERS = "record", MANTRA_CLI = cli, NOT_CRAN = "true")
# A test's answers are a file of its own and the test files do not depend on each other, so they run
# in four processes at once.
tests <- sub("^test-(.*)[.]R$", "\\1", list.files(file.path("tests", "testthat"), "^test-.*[.]R$"))
shares <- split(tests, rep_len(1:4, length(tests)))
runs <- lapply(shares, function(share) {
  run <- sprintf("testthat::test_local(filter = \"^(%s)$\", reporter = \"check\", stop_on_failure = TRUE)", paste(share, collapse = "|"))
  processx::process$new(file.path(R.home("bin"), "Rscript"), c("-e", run), stdout = tempfile(), stderr = "2>&1")
})
for (run in runs) run$wait()
for (run in runs) cat(utils::tail(readLines(run$get_output_file(), warn = FALSE), if (run$get_exit_status() == 0L) 1L else 40L), sep = "\n")
if (any(vapply(runs, function(run) run$get_exit_status(), 0L) != 0L)) stop("a test failed: nothing was recorded for the pin", call. = FALSE)
file.copy(pin, recorded, overwrite = TRUE)
size <- sum(file.size(list.files(answers, full.names = TRUE)))
cat(sprintf("recorded %d tests' answers, %.1f MB\n", length(list.files(answers, "[.]xz$")), size / 1e6))
