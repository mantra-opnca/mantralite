# The screenshots of the application's walkthrough (vignettes/articles/app-tour.Rmd).
#
#   Rscript tools/screenshots.R                # take them all
#   Rscript tools/screenshots.R overview map   # try some, into a temporary directory
#   Rscript tools/screenshots.R --check        # fail when they are older than the application
#   Rscript tools/screenshots.R --staged       # the same, for what is staged (the commit hook)
#
# They are stale when a file that decides what they show has changed since they were taken: the
# page (inst/www), the R code behind it (R/app*.R, R/tables.R, R/symbols.R), the study, and the
# scenario (tests/e2e). `manifest.json` beside the pictures holds the fingerprint of those
# files, so the check reads no picture and starts nothing. A new `mantra` executable alone does
# not make them stale: take them again when its figures or words change.
#
# Taking them needs Node with `npm ci` run in tests/e2e, the packages of mantra_app(), magick,
# and the MANTRA executable. The package is installed into a temporary library, and the project
# is built in a temporary directory: nothing of the user's is changed.

args <- commandArgs(trailingOnly = TRUE)
out <- file.path("vignettes", "articles", "img", "app")
article <- file.path("vignettes", "articles", "app-tour.Rmd")
manifest_path <- file.path(out, "manifest.json")
if (!file.exists("DESCRIPTION")) stop("run from the package root", call. = FALSE)

git <- function(...) system2("git", c(...), stdout = TRUE)
sources <- c("inst/www", "inst/extdata/study", "inst/extdata/figure", "R/app*.R", "R/tables.R", "R/symbols.R",
  "tests/e2e/shots.js", "tests/e2e/screenshots.js")

# One line per file, `blob path`, from the index or the working tree. Git's blob id is the same
# either way for the same bytes.
fingerprint <- function(staged = FALSE) {
  if (staged) {
    entries <- git("ls-files", "-s", "--", shQuote(sources))
    blobs <- sub("^[0-9]+ ([0-9a-f]+) .*$", "\\1", entries)
    paths <- sub("^[^\t]*\t", "", entries)
  } else {
    paths <- git("ls-files", "-co", "--exclude-standard", "--", shQuote(sources))
    paths <- unique(paths[file.exists(paths)])
    blobs <- git("hash-object", "--", shQuote(paths))
  }
  order <- order(paths, method = "radix")
  file <- tempfile()
  on.exit(unlink(file))
  writeLines(paste(blobs, paths)[order], file)
  unname(tools::md5sum(file))
}

# The pictures the site shows: the home page's, and the article's by its calls of shot("name", ...).
shown <- function() {
  text <- paste(readLines(article, warn = FALSE), collapse = "\n")
  calls <- regmatches(text, gregexpr("shot\\(\\s*\"[a-z-]+\"", text))[[1]]
  # The home page's picture is written as HTML.
  home <- paste(readLines(file.path("pkgdown", "index.Rmd"), warn = FALSE), collapse = "\n")
  pictures <- regmatches(home, gregexpr("img/app/[a-z-]+(?=-light[.]webp)", home, perl = TRUE))[[1]]
  unique(c(gsub("^shot\\(\\s*\"|\"$", "", calls), basename(pictures)))
}

problems <- function(staged = FALSE) {
  if (!file.exists(manifest_path)) return("there are no screenshots yet")
  manifest <- jsonlite::fromJSON(manifest_path, simplifyVector = FALSE)
  names <- vapply(manifest$shots, function(shot) shot$name, "")
  found <- character()
  if (!identical(manifest$fingerprint, fingerprint(staged))) {
    found <- "the application changed after its screenshots were taken"
  }
  files <- as.vector(outer(names, c("dark", "light"), function(name, scheme) paste0(name, "-", scheme, ".webp")))
  missing <- files[!file.exists(file.path(out, files))]
  if (length(missing)) found <- c(found, paste("missing pictures:", paste(missing, collapse = ", ")))
  unused <- setdiff(names, shown())
  unknown <- setdiff(shown(), names)
  if (length(unused)) found <- c(found, paste("taken but not shown:", paste(unused, collapse = ", ")))
  if (length(unknown)) found <- c(found, paste("shown but never taken:", paste(unknown, collapse = ", ")))
  found
}

if (any(c("--check", "--staged") %in% args)) {
  found <- problems("--staged" %in% args)
  if (length(found)) {
    cat(paste0("screenshots: ", found, "\n"), sep = "", file = stderr())
    cat("screenshots: take them with `just screenshots`\n", file = stderr())
    quit(status = 1)
  }
  cat("screenshots: current\n")
  quit(status = 0)
}

need <- function(ok, what) if (!isTRUE(ok)) stop("screenshots: ", what, call. = FALSE)
need(nzchar(Sys.which("node")), "Node is not installed")
need(dir.exists(file.path("tests", "e2e", "node_modules", "playwright")),
  "Playwright is not installed: run `npm ci && npx playwright install chromium` in tests/e2e")
for (package in c("magick", "jsonlite", "plumber2", "httpuv", "reqres")) {
  need(requireNamespace(package, quietly = TRUE), paste("the R package", package, "is not installed"))
}
started <- Sys.time()
print_before <- fingerprint()

scratch <- normalizePath(tempfile("mantralite-shots-", tmpdir = dirname(tempdir())), mustWork = FALSE)
dir.create(scratch)
scratch <- normalizePath(scratch)
library_dir <- file.path(scratch, "library")
studies <- file.path(scratch, "studies")
pictures <- file.path(scratch, "pictures")
for (dir in c(library_dir, studies, pictures)) dir.create(dir)
sessions <- list()
finish <- function() {
  for (session in sessions) try(session$stop(), silent = TRUE)
  unlink(scratch, recursive = TRUE)
}

status <- tryCatch({
  log <- file.path(scratch, "install.log")
  installed <- system2(file.path(R.home("bin"), "R"),
    c("CMD", "INSTALL", "--no-docs", "--no-test-load", "-l", shQuote(library_dir), "."), stdout = log, stderr = log)
  need(installed == 0L, paste(c("the package did not install:", readLines(log)), collapse = "\n"))
  # The application's server is another R process: it finds the library by the variable.
  Sys.setenv(R_LIBS = paste(c(library_dir, Sys.getenv("R_LIBS")), collapse = .Platform$path.sep))
  .libPaths(c(library_dir, .libPaths()))
  library(mantralite, lib.loc = library_dir)
  need(mantra_cli_available(), "the MANTRA executable was not found: set MANTRA_CLI")

  study <- system.file("extdata", "study", package = "mantralite")
  source(file.path(study, "build-project.R"))
  project <- build_study(file.path(studies, "oral-study"))
  file.copy(file.path(study, "study.csv"), studies)
  file.copy(system.file("extdata", "figure", "profile.csv", package = "mantralite"), studies)
  # The result page: one fit with its bundle, its model and its data.
  files <- file.path(scratch, c("two.model.json", "events.json", "fit-bundle"))
  extract(project, "two-compartment", files[[1]])
  mantra_bind_data(file.path(study, "study.csv"), binding = file.path(study, "binding.json"), output = files[[2]])
  fit <- mantra_fit(files[[1]], files[[2]], max_iterations = 200, threads = 2, bundle = files[[3]])
  sessions$app <- mantra_app(studies, browse = FALSE)
  sessions$result <- mantra_app(fit, model = files[[1]], events = files[[2]], browse = FALSE)

  trying <- args[!startsWith(args, "--")]
  code <- system2("node", c(file.path("tests", "e2e", "screenshots.js"), trying), env = c(
    paste0("APP_URL=", sessions$app$url()), paste0("RESULT_URL=", sessions$result$url()),
    paste0("OUT=", shQuote(pictures)), paste0("ROOT=", shQuote(studies)), paste0("SCRATCH=", shQuote(scratch))))
  if (length(trying) || code != 0L) {
    kept <- file.path(dirname(scratch), "mantralite-shots-tried")
    unlink(kept, recursive = TRUE)
    file.rename(pictures, kept)
    cat("screenshots: pictures are in", kept, "\n")
    need(code == 0L, "some were not taken; none were replaced")
  } else {
    need(identical(fingerprint(), print_before), "the application changed while they were taken; run again")
    shots <- jsonlite::fromJSON(file.path(pictures, "shots.json"), simplifyVector = FALSE)
    dir.create(out, recursive = TRUE, showWarnings = FALSE)
    unlink(list.files(out, pattern = "[.]webp$", full.names = TRUE))
    for (png in list.files(pictures, pattern = "[.]png$", full.names = TRUE)) {
      image <- magick::image_read(png)
      magick::image_write(image, file.path(out, sub("[.]png$", ".webp", basename(png))), format = "webp", quality = 82)
    }
    writeLines(jsonlite::toJSON(list(fingerprint = print_before, shots = shots), auto_unbox = TRUE, pretty = TRUE), manifest_path)
    size <- sum(file.size(list.files(out, full.names = TRUE)))
    cat(sprintf("screenshots: %d shots in two schemes, %.1f MB, %.0f seconds\n", length(shots), size / 1e6,
      as.numeric(Sys.time() - started, units = "secs")))
  }
  0L
}, error = function(error) {
  message(conditionMessage(error))
  1L
})
finish()
quit(status = status)
