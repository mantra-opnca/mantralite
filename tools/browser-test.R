# Add data in a real browser (tests/e2e/data.js) and the figure editor (tests/e2e/figure.js), with the R
# they copied run in sessions of their own; and the page for one result (tests/e2e/result.js):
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
for (dir in c("library", "studies", "out", "files", "figures", "drawn")) dir.create(at(dir))
session <- NULL
figures <- NULL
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

  # A project with one participant's measurements and predictions, and two tables for figures of their own.
  study <- at("figures", "project")
  mantra_project_init(study, name = "project")
  mantra_project_add_model(extdata("simple.model.json"), study, name = "base")
  mantra_project_add_data(extdata("simple.events.json"), study, name = "events")
  mantra_project_new_step("fit", args = c("--max-iterations", "3"), project = study, revision = "base", view = "events", command = "fit")
  fit <- mantra_project_submit(file.path(study, "steps", "fit"), wait = TRUE)$attempt_id
  subject <- jsonlite::fromJSON(extdata("simple.events.json"), simplifyVector = FALSE)$records[[1]]$subject
  mantra_project_starter_plotset(study, fit = fit, output = at("plotset.json"))
  plotset <- jsonlite::fromJSON(at("plotset.json"), simplifyVector = FALSE)
  plotset$plots <- lapply(Filter(function(plot) identical(plot$builder, "observations"), plotset$plots), function(plot) {
    plot$arguments <- c(plot$arguments, list("--subject", subject))
    plot
  })
  mantra_project_add_plotset(plotset, study, name = "review")
  mantra_project_render_plotset("review", study)
  file.copy(extdata(file.path("figure", "profile.csv")), at("figures"))
  eight <- subset(utils::read.csv(at("figures", "profile.csv")), hour == 8)
  eight$caption <- "P01: 1.072 mg/L"
  utils::write.csv(eight, at("figures", "eight.csv"), row.names = FALSE)
  kept_as <- function() tools::md5sum(list.files(study, recursive = TRUE, all.files = TRUE, full.names = TRUE))
  before <- kept_as()

  session <- mantra_app(at("studies"), browse = FALSE)
  figures <- mantra_app(at("figures"), browse = FALSE)
  # The two pages have workspaces of their own, so their tests run at the same time.
  driven <- list(
    processx::process$new("node", file.path("tests", "e2e", "data.js"), stdout = at("data.log"), stderr = "2>&1",
      env = c("current", APP_URL = session$url(), OUT = at("out"), FILES = at("files"))),
    processx::process$new("node", file.path("tests", "e2e", "figure.js"), stdout = at("figure.log"), stderr = "2>&1",
      env = c("current", APP_URL = figures$url(), OUT = at("drawn"), SHOTS = Sys.getenv("SHOTS"))))
  for (one in driven) one$wait()
  for (log in c("data.log", "figure.log")) writeLines(readLines(at(log), warn = FALSE))
  need(all(vapply(driven, function(one) identical(one$get_exit_status(), 0L), NA)), "a page did not do what it should")
  need(identical(kept_as(), before), "the figure editor changed the project")

  # A figure's copied R, alone with the files it names: it makes the figure that was downloaded.
  for (case in list(list(name = "cohort", files = c("profile.csv", "eight.csv"), layers = 5L), list(name = "marked", files = character(), layers = 4L))) {
    place <- at("replay", case$name)
    dir.create(place, recursive = TRUE)
    file.copy(at("figures", case$files), place)
    if (identical(case$name, "marked")) {
      file.copy(at("drawn", "original.json"), file.path(place, readLines(at("drawn", "original.name"), warn = FALSE)))
      file.copy(at("drawn", "theme.json"), place)
    }
    code <- c(readLines(at("drawn", paste0(case$name, ".R")), warn = FALSE), "writeLines(attr(figure_spec(fig), \"json\"), \"again.json\")")
    writeLines(code, file.path(place, "copied.R"))
    ran <- processx::run(file.path(R.home("bin"), "Rscript"), c("--vanilla", "copied.R"), wd = place, error_on_status = FALSE)
    need(ran$status == 0L, paste0("the copied R of the figure `", case$name, "` failed: ", ran$stderr))
    need(file.size(file.path(place, "figure.svg")) > 0, "the copied R drew no figure")
    specs <- lapply(c(file.path(place, "again.json"), at("drawn", paste0(case$name, ".json"))), jsonlite::fromJSON, simplifyVector = FALSE)
    same <- c("title", "tables", "layers", "x", "y", "notes")
    need(identical(specs[[1]][same], specs[[2]][same]), paste0("the copied R of the figure `", case$name, "` makes another figure than the download"))
    need(length(specs[[1]]$layers) == case$layers, paste0("the figure `", case$name, "` has not the layers it was given"))
  }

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
  cat("browser test: the copied R gives the downloaded profiles, the project's events and the downloaded figures\n")
  0L
}, error = function(error) {
  cat(conditionMessage(error), "\n", file = stderr())
  1L
})
for (running in list(session, figures, result)) if (!is.null(running)) invisible(try(running$stop(), silent = TRUE))
kept <- Sys.getenv("KEEP")
if (nzchar(kept)) file.copy(list.files(c(at("out"), at("drawn")), full.names = TRUE), kept, overwrite = TRUE)
unlink(scratch, recursive = TRUE)
quit(status = as.integer(status))
