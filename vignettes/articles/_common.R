# What the site's articles share. Each article sources this, then works in a new directory that
# holds the demonstration study, so its code reads as a reader's own would.
suppressPackageStartupMessages(library(mantralite))
if (!mantra_cli_available()) {
  stop("the site's articles run MANTRA: set MANTRA_CLI (see mantra_cli_info())", call. = FALSE)
}
options(mantra.progress = FALSE, width = 88)
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")
article_dir <- normalizePath(".")
work <- tempfile("article-")
dir.create(work)
work <- normalizePath(work)
study_dir <- system.file("extdata", "study", package = "mantralite")
stopifnot(all(file.copy(list.files(study_dir, full.names = TRUE), work)))
knitr::opts_knit$set(root.dir = work)

# A figure MANTRA drew, set in the page. `alt` says what it shows.
figure <- function(file, alt) {
  data <- jsonlite::base64_enc(readBin(file.path(work, file), "raw", file.size(file.path(work, file))))
  type <- if (grepl("[.]svg$", file)) "image/svg+xml" else "image/png"
  knitr::asis_output(sprintf("\n\n<p><img class=\"mantra-figure\" src=\"data:%s;base64,%s\" alt=\"%s\"></p>\n\n",
    type, gsub("\n", "", data), htmltools::htmlEscape(alt, attribute = TRUE)))
}
