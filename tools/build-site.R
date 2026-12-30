# Builds the pkgdown site into docs/, or with --check compares its indexes with the package.
#
#   Rscript tools/build-site.R [--check | --home | --finish]
#
# GitHub Actions builds the deployed site with pkgdown::build_site_github_pages(), with --home
# before it and --finish after it: the parts of this site that pkgdown does not do itself.
# Without the executable the articles show their code and no output (vignettes/articles/_common.R).
#
# The package is installed to a temporary library first, so the articles run this source. The
# articles are independent R processes and are built side by side.

args <- commandArgs(TRUE)
if ("--check" %in% args) {
  pkgdown::check_pkgdown(pkgdown::as_pkgdown("."))
  quit(status = 0)
}

# pkgdown reads pkgdown/index.md and does not knit it.
knit_home <- function() {
  rmarkdown::render("pkgdown/index.Rmd", output_format = rmarkdown::md_document(variant = "gfm", preserve_yaml = FALSE),
    output_file = "index.md", quiet = TRUE)
}

finish <- function() {
  # pkgdown makes a page of every Markdown file at the top; these two are for coding agents.
  unlink(file.path("docs", c("CLAUDE.html", "CLAUDE.md", "AGENTS.html", "AGENTS.md")))

  # The home page shows a picture no article does, which pkgdown therefore leaves behind.
  pictures <- list.files("vignettes/articles/img/app", pattern = "^home-.*[.]webp$", full.names = TRUE)
  stopifnot(length(pictures) > 0L, all(file.copy(pictures, "docs/articles/img/app", overwrite = TRUE)))

  # Every link from a page to a page or file of the site has something at its end.
  pages <- setdiff(list.files("docs", pattern = "[.]html$", recursive = TRUE), "404.html")
  broken <- unlist(lapply(pages, function(page) {
    html <- xml2::read_html(file.path("docs", page))
    links <- xml2::xml_text(xml2::xml_find_all(html, "//a/@href | //img/@src | //link/@href | //script/@src"))
    links <- unique(sub("[?#].*$", "", links))
    links <- links[nzchar(links) & !grepl("^([a-z][a-z+.-]*:|//)", links, ignore.case = TRUE)]
    missing <- links[!file.exists(file.path("docs", dirname(page), utils::URLdecode(links)))]
    if (length(missing)) paste(page, "->", missing)
  }))
  if (length(broken)) stop("links to nothing:\n", paste(broken, collapse = "\n"), call. = FALSE)
}

if ("--home" %in% args) {
  knit_home()
  quit(status = 0)
}
if ("--finish" %in% args) {
  finish()
  quit(status = 0)
}

root <- normalizePath(".")
library_dir <- tempfile("site-library-")
dir.create(library_dir)
.libPaths(c(library_dir, .libPaths()))
status <- system2("R", c("CMD", "INSTALL", "--no-test-load", "-l", shQuote(library_dir), "."), stdout = FALSE, stderr = FALSE)
if (status != 0L) stop("the package did not install", call. = FALSE)
Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
if (!mantralite::mantra_cli_available()) {
  cat("site: no MANTRA executable (MANTRA_CLI), so the articles show their code without output\n")
}
knit_home()

pkgdown::clean_site(quiet = TRUE, force = TRUE)
pkg <- pkgdown::as_pkgdown(root)
pkgdown::init_site(pkg)
pkgdown::build_home(pkg, quiet = TRUE, preview = FALSE)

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

pkgdown::build_articles_index(pkg)
pkgdown::build_news(pkg, preview = FALSE)
pkgdown::build_search(pkg)
finish()
cat("site: docs/index.html,", length(articles), "articles\n")
