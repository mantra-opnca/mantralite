# What the site's articles share. Each article sources this, then works in a new directory that
# holds the demonstration study, so its code reads as a reader's own would.
#
# Without the executable, as on GitHub Actions until MANTRA is released, the article is its text and
# code with a notice at the top. A chunk that needs no executable says `eval = TRUE` and runs either way.
suppressPackageStartupMessages(library(mantralite))
has_cli <- mantra_cli_available()
options(mantra.progress = FALSE, width = 88)
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", eval = has_cli)
if (!has_cli) {
  # A number in the text that a command would have given.
  knitr::knit_hooks$set(evaluate.inline = function(code, envir) "[not computed]")
  cat("<div class=\"note\"><p>MANTRA has no public release yet, and this page was built without the executable.",
    "The code that runs a command is shown without its output.</p></div>\n")
}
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
