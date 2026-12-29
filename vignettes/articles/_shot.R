# A screenshot of the application in both schemes, with the text of its numbered callouts.
# The pictures and their callout counts come from `just screenshots`; a text for each callout is
# required, so a picture and its text cannot part without the article failing to build.
manifest <- jsonlite::fromJSON(file.path("img", "app", "manifest.json"), simplifyVector = FALSE)$shots
names(manifest) <- vapply(manifest, function(shot) shot$name, "")

shot <- function(name, caption, keys = character()) {
  taken <- manifest[[name]]
  if (is.null(taken)) stop("no screenshot `", name, "`; see tests/e2e/shots.js", call. = FALSE)
  if (length(keys) != taken$callouts) {
    stop(sprintf("`%s` has %d callouts and %d texts", name, taken$callouts, length(keys)), call. = FALSE)
  }
  picture <- function(scheme) {
    file <- sprintf("img/app/%s-%s.webp", name, scheme)
    sprintf("<a class=\"on-%s\" href=\"%s\"><img src=\"%s\" width=\"%s\" height=\"%s\" loading=\"lazy\" alt=\"%s\"></a>",
      scheme, file, file, taken$width, taken$height, htmltools::htmlEscape(taken$alt, attribute = TRUE))
  }
  text <- function(x) gsub("^<p>|</p>\n?$", "", commonmark::markdown_html(x))
  list_of_keys <- if (length(keys)) {
    paste0("<ol class=\"keys\">", paste0("<li>", vapply(keys, text, ""), "</li>", collapse = ""), "</ol>")
  }
  knitr::asis_output(paste0("\n\n<figure class=\"shot", if (taken$width < 600) " narrow", "\">", picture("light"), picture("dark"),
    "<figcaption>", text(caption), "</figcaption>", list_of_keys, "</figure>\n\n"))
}
