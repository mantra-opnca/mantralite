# Builds the pkgdown site into docs/, or with --check compares its indexes with the package.
#
#   Rscript tools/build-site.R [--check]
#
# The package is installed to a temporary library first, so the articles run this source. The
# articles are independent R processes and are built side by side.

check <- "--check" %in% commandArgs(TRUE)
if (check) {
  # There is no public address yet (`url` in _pkgdown.yml), which pkgdown's own check asks for.
  pkg <- pkgdown::as_pkgdown(".", override = list(url = "https://github.com/jprybylski/mantralite"))
  pkgdown::check_pkgdown(pkg)
  quit(status = 0)
}

root <- normalizePath(".")
library_dir <- tempfile("site-library-")
dir.create(library_dir)
.libPaths(c(library_dir, .libPaths()))
status <- system2("R", c("CMD", "INSTALL", "--no-test-load", "-l", shQuote(library_dir), "."), stdout = FALSE, stderr = FALSE)
if (status != 0L) stop("the package did not install", call. = FALSE)
Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
if (!mantralite::mantra_cli_available()) stop("the articles run MANTRA: set MANTRA_CLI", call. = FALSE)

rmarkdown::render("pkgdown/index.Rmd", output_format = rmarkdown::md_document(variant = "gfm", preserve_yaml = FALSE),
  output_file = "index.md", quiet = TRUE)

pkgdown::clean_site(quiet = TRUE, force = TRUE)
pkg <- pkgdown::as_pkgdown(root)
pkgdown::init_site(pkg)
pkgdown::build_home(pkg, quiet = TRUE, preview = FALSE)

# pkgdown makes a page of every Markdown file at the top; these two are for coding agents.
unlink(file.path("docs", c("CLAUDE.html", "CLAUDE.md", "AGENTS.html", "AGENTS.md")))

# Each article, and the help pages in groups, is a process of its own, as many at a time as
# leaves some of the computer free. A log is a
# file: a process that fills a pipe nobody reads would stop.
articles <- pkg$vignettes$name
topics <- pkg$topics$name
at_once <- max(2L, min(10L, parallel::detectCores() - 4L, na.rm = TRUE))
groups <- split(topics, seq_along(topics) %% at_once)
names(groups) <- paste("help pages", seq_along(groups))
jobs <- c(lapply(stats::setNames(articles, articles), function(name) list(article = name)),
  lapply(groups, function(names) list(topics = names)))
start <- function(job) {
  log <- tempfile("site-log-")
  process <- callr::r_bg(function(root, job) {
    options(warn = 1)
    pkg <- pkgdown::as_pkgdown(root)
    if (length(job$article)) {
      pkgdown::build_article(job$article, pkg, quiet = TRUE)
    } else {
      pkgdown::build_reference(pkg, topics = job$topics, preview = FALSE, lazy = FALSE)
    }
    invisible()
  }, list(root = root, job = job), libpath = .libPaths(), stdout = log, stderr = "2>&1")
  list(process = process, log = log)
}
pkgdown::build_reference_index(pkg)
dir.create(file.path("docs", "articles"), showWarnings = FALSE)

running <- list()
failed <- character()
while (length(jobs) || length(running)) {
  while (length(jobs) && length(running) < at_once) {
    running[[names(jobs)[[1]]]] <- start(jobs[[1]])
    jobs <- jobs[-1]
  }
  Sys.sleep(0.1)
  for (name in names(running)) {
    process <- running[[name]]$process
    if (process$is_alive()) next
    said <- readLines(running[[name]]$log, warn = FALSE)
    ok <- identical(process$get_exit_status(), 0L)
    # After a failure the end of the log; otherwise only what warned.
    tell <- if (ok) said[grepl("^Warning|^! |^Error|not found|Missing alt", said)] else tail(said, 25)
    if (length(tell)) cat("\n--", name, "\n", paste(tell, collapse = "\n"), "\n")
    if (!ok) failed <- c(failed, name)
    running[[name]] <- NULL
  }
}
if (length(failed)) stop("not built: ", paste(failed, collapse = ", "), call. = FALSE)

# The home page shows a picture no article does, which pkgdown therefore leaves behind.
pictures <- list.files("vignettes/articles/img/app", pattern = "^home-.*[.]webp$", full.names = TRUE)
stopifnot(all(file.copy(pictures, "docs/articles/img/app", overwrite = TRUE)))

pkgdown::build_articles_index(pkg)
pkgdown::build_news(pkg, preview = FALSE)
pkgdown::build_search(pkg)
cat("site: docs/index.html,", length(articles), "articles\n")
