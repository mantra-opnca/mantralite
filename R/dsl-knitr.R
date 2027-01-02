# A 'knitr' engine for chunks of model text. It is set only when asked for.

#' Write model text in R Markdown and Quarto
#'
#' After `mantra_dsl_engine()` has run in a document, a chunk with the engine `mantra` is model text.
#' The chunk is shown, and a later R chunk finds the text as a [mantra_dsl()] value under the label
#' of the chunk.
#'
#' Showing the text and making the value do not need the executable. Chunk options of this engine:
#'
#' * `object`: another name for the value.
#' * `check = TRUE`: show the result of [mantra_dsl_check()] under the chunk. Without the executable a
#'   line says that the text was not checked.
#' * `echo = FALSE`: make the value and do not show the text.
#' * `eval = FALSE`: show the text and do not make the value.
#'
#' A character that cannot be in an R name is replaced by `_` in the name of the value, so the label
#' `one-compartment` gives `one_compartment`. A chunk without a label is only shown. Relative paths in
#' the text start from the directory in which the chunks run.
#'
#' @param name The name of the engine.
#' @return The name, invisibly.
#' @examplesIf requireNamespace("knitr", quietly = TRUE)
#' # In the setup chunk of a report:
#' mantra_dsl_engine()
#' @export
mantra_dsl_engine <- function(name = "mantra") {
  if (!requireNamespace("knitr", quietly = TRUE)) dsl_stop("the engine needs the package 'knitr'")
  knitr::knit_engines$set(rlang::set_names(list(knit_dsl), name))
  invisible(name)
}

knit_dsl <- function(options) {
  said <- character()
  if (!isFALSE(options$eval) && length(options$code)) {
    source <- new_dsl(inline_text(options$code))
    name <- or_default(options$object, options$label)
    if (!is.null(options$object) || !is_unnamed(options$label)) {
      name <- make.names(gsub("[^A-Za-z0-9_.]", "_", name))
      source$fragments$name <- name
      assign(name, source, envir = knitr::knit_global())
    }
    if (isTRUE(options$check)) {
      said <- if (mantra_cli_available()) utils::capture.output(print(mantra_dsl_check(source))) else {
        "Not checked: the MANTRA command line is not available."
      }
    }
  }
  # Shown as plain text: no highlighter knows the language.
  options$engine <- "text"
  knitr::engine_output(options, options$code, if (length(said)) paste0(paste(said, collapse = "\n"), "\n") else "")
}

# The label 'knitr' gives a chunk that has none.
is_unnamed <- function(label) {
  is.null(label) || startsWith(label, or_default(knitr::opts_knit$get("unnamed.chunk.label"), "unnamed-chunk"))
}
