# Add data in a real browser (tests/e2e/data.js), and the R it copied run in a session of its own; and
# the page for one result (tests/e2e/result.js):
#
#   just browser-test
#
# Needs what the screenshots need: Node with `npm ci` run in tests/e2e, and the MANTRA executable.

need <- function(ok, what) if (!isTRUE(ok)) stop("browser test: ", what, call. = FALSE)
need(nzchar(Sys.which("node")), "Node is not installed")
need(dir.exists(file.path("tests", "e2e", "node_modules", "playwright")),
  "Playwright is not installed: run `npm ci && npx playwright install chromium` in tests/e2e")

scratch <- tempfile("mantralite-browser-", tmpdir = dirname(tempdir()))
dir.create(scratch)
scratch <- normalizePath(scratch)
at <- function(...) file.path(scratch, ...)
for (dir in c("library", "studies", "out", "files")) dir.create(at(dir))
session <- NULL
result <- NULL

status <- tryCatch({
  log <- at("install.log")
  installed <- system2(file.path(R.home("bin"), "R"),
    c("CMD", "INSTALL", "--no-docs", "--no-test-load", "-l", shQuote(at("library")), "."), stdout = log, stderr = log)
  need(installed == 0L, paste(c("the package did not install:", readLines(log)), collapse = "\n"))
  Sys.setenv(R_LIBS = paste(c(at("library"), Sys.getenv("R_LIBS")), collapse = .Platform$path.sep))
  .libPaths(c(at("library"), .libPaths()))
  library(mantralite, lib.loc = at("library"))
  need(mantra_cli_available(), "the MANTRA executable was not found: set MANTRA_CLI")

  extdata <- function(name) system.file("extdata", name, package = "mantralite")
  result <- mantra_app(extdata("simple.fit.json"), model = extdata("simple.model.json"),
    events = extdata("simple.events.json"), browse = FALSE)
  code <- system2("node", file.path("tests", "e2e", "result.js"), env = paste0("RESULT_URL=", result$url()))
  need(code == 0L, "the page for a result did not do what it should")

  helper <- new.env(parent = globalenv())
  sys.source(file.path("tests", "testthat", "helper-binding.R"), helper)
  mixed <- helper$mixed_records()
  utils::write.csv(mixed, at("studies", "mixed.csv"), row.names = FALSE, na = "")
  names(mixed)[names(mixed) == "ROUTE"] <- "HOW"
  utils::write.csv(mixed, at("studies", "renamed.csv"), row.names = FALSE, na = "")
  adppk <- system.file("extdata", "adppk", package = "mantralite")
  file.copy(file.path(adppk, "pooled.adppk.csv"), at("studies"))
  file.copy(file.path(adppk, "pooled.request.json"), at("files"))
  project <- at("studies", "project")
  mantra_project_init(project, name = "project")
  mantra_project_add_model(system.file("extdata", "simple.model.json", package = "mantralite"), project, name = "base")

  session <- mantra_app(at("studies"), browse = FALSE)
  code <- system2("node", file.path("tests", "e2e", "data.js"), env = c(paste0("APP_URL=", session$url()),
    paste0("OUT=", shQuote(at("out"))), paste0("FILES=", shQuote(at("files")))))
  need(code == 0L, "the page did not do what it should")

  # The copied code, alone: it writes the profile that was downloaded, and the events of the project.
  views <- mantra_project_ls(project)$views
  refs <- jsonlite::fromJSON(file.path(project, "refs.json"), simplifyVector = FALSE)$refs
  parsed <- function(path) {
    sorted <- function(x) if (is.list(x)) { x <- lapply(x, sorted); if (is.null(names(x))) x else x[order(names(x))] } else x
    sorted(jsonlite::fromJSON(path, simplifyVector = FALSE))
  }
  for (case in list(c("mixed", "binding.json"), c("pool", "request.json"))) {
    place <- at("replay", case[[1]])
    dir.create(place, recursive = TRUE)
    script <- at("out", paste0(case[[1]], ".R"))
    ran <- processx::run(file.path(R.home("bin"), "Rscript"), c("--vanilla", script), wd = place, error_on_status = FALSE)
    need(ran$status == 0L, paste0("the copied R of `", case[[1]], "` failed: ", ran$stderr))
    need(identical(parsed(file.path(place, case[[2]])), parsed(at("out", paste0(case[[1]], ".json")))),
      paste0("the copied R of `", case[[1]], "` writes another profile than the download"))
    view <- Filter(function(view) identical(view$view_id, refs[[case[[1]]]]$id), views)
    need(length(view) == 1L, paste0("the project has no view `", case[[1]], "`"))
    hex <- view[[1]]$effective$digest$hex
    stored <- list.files(project, pattern = hex, recursive = TRUE, full.names = TRUE)
    need(length(stored) == 1L, "the project's events were not found")
    need(identical(parsed(file.path(place, "events.json")), parsed(stored)),
      paste0("the copied R of `", case[[1]], "` binds other events than the project has"))
  }
  need(identical(readLines(at("out", "normalized.csv")), readLines(at("replay", "pool", "normalized.csv"))),
    "the normalized table of the preview is another than the copied R writes")
  cat("browser test: the copied R gives the downloaded profiles and the project's events\n")
  0L
}, error = function(error) {
  cat(conditionMessage(error), "\n", file = stderr())
  1L
})
for (running in list(session, result)) if (!is.null(running)) invisible(try(running$stop(), silent = TRUE))
kept <- Sys.getenv("KEEP")
if (nzchar(kept)) file.copy(list.files(at("out"), full.names = TRUE), kept, overwrite = TRUE)
unlink(scratch, recursive = TRUE)
quit(status = as.integer(status))
