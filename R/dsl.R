# Model text: the source of a `.mantra` document as an R value. Nothing in this file runs MANTRA,
# except `format()`. MANTRA reads, checks, builds and fits the text (R/dsl-run.R).

dsl_stop <- function(...) {
  stop(structure(class = c("mantra_dsl_error", "error", "condition"), list(message = sprintf(...), call = NULL)))
}

# `fragments` is a data frame: the `name` of each part, the `line` of the document it begins at, its
# number of `lines` and the file it is from. `directory_from` says how the base directory was
# chosen: `file`, `given` or `working directory`.
new_dsl <- function(text, origin = NULL, directory = getwd(), directory_from = "working directory", fragments = NULL) {
  text <- enc2utf8(text)
  if (is.null(fragments)) fragments <- fragment_row(NA_character_, 1L, text, origin)
  structure(list(text = text, origin = origin, directory = directory, directory_from = directory_from,
    fragments = fragments), class = "mantra_dsl")
}

fragment_row <- function(name, line, text, origin = NULL) {
  data.frame(name = name, line = line, lines = length(text_lines(text)), origin = or_default(origin, NA_character_))
}

# The lines of a text, without the line ends of either system.
text_lines <- function(text) {
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  if (!length(lines)) "" else sub("\r$", "", lines)
}

check_dsl <- function(source) {
  if (!inherits(source, "mantra_dsl")) dsl_stop("this is not model text from `mantra_dsl()`")
  invisible(source)
}

# A file's text, byte for byte: a comment, a blank line or a line end is kept as it is.
read_source <- function(path) {
  if (!file.exists(path) || dir.exists(path)) dsl_stop("there is no file `%s`", path)
  bytes <- readBin(path, "raw", file.size(path))
  text <- tryCatch(rawToChar(bytes), error = function(error) dsl_stop("`%s` is not a text file", path))
  Encoding(text) <- "UTF-8"
  if (!validUTF8(text)) dsl_stop("`%s` is not UTF-8 text", path)
  text
}

# Text written in R: the line break after an opening `r"(` is not a part of it, and it ends with one.
inline_text <- function(text) {
  if (anyNA(text)) dsl_stop("model text cannot be missing")
  text <- sub("^\r?\n", "", paste(text, collapse = "\n"))
  if (grepl("\n$", text)) text else paste0(text, "\n")
}

#' Write a model as text
#'
#' `mantra_dsl()` makes model text, the source of a `.mantra` document, from strings, from a file or
#' from parts that several models share. The text can be incomplete. [mantra_dsl_check()] checks it,
#' [mantra_dsl_build()] makes the model and [mantra_dsl_fit()] fits it.
#'
#' The parts are joined in the order given, with a blank line between them. A heading may occur in
#' more than one part, and a part may use a name that a later part declares. MANTRA reads the whole
#' document, and a finding of [mantra_dsl_check()] names the part and the line in it.
#'
#' Reading, combining, printing and writing model text does not need the executable.
#'
#' @section Relative paths:
#' A document can name data, other models and settings files by relative paths. They are relative to
#' the `directory` of the document: that of the file for text read from a file, and otherwise the
#' working directory at the time of the call. If parts come from files in different directories, say
#' which one is meant with `directory`.
#'
#' @param ... Model text: strings, results of `mantra_dsl()` and results of the `dsl_*()` functions.
#'   The name of an argument, or else the name of the variable, names the part in messages.
#' @param file A `.mantra` file to read, in place of `...`. The text is kept byte for byte.
#' @param directory The directory that relative paths in the document start from.
#' @param x Model text.
#' @param path The file to write.
#' @param overwrite Replace an existing file.
#' @return `mantra_dsl()` returns a `mantra_dsl`: a list with the `text`, its `origin` (the file, if
#'   any), its `directory` and the `fragments` it was joined from. `as.character()` gives the text.
#'   `mantra_dsl_write()` returns, invisibly, the text with the file as its origin.
#' @seealso [dsl_parameters()], [dsl_variability()] and [dsl_individual()], which write parts from R
#'   values; [mantra_dsl_export()], which writes an existing model as text
#' @examples
#' structural <- mantra_dsl(r"(
#' Structural parameters
#'     CL = 5  [L/h] positive
#'     V  = 50 [L]   positive
#' )")
#' residual <- mantra_dsl(r"(
#' Residual parameters
#'     SIGMA_PROP = 0.1 [1] nonnegative
#' )")
#' draft <- mantra_dsl("Model one-compartment", structural, residual)
#' draft
#' draft$fragments
#'
#' path <- tempfile(fileext = ".mantra")
#' mantra_dsl_write(draft, path)
#' identical(as.character(mantra_dsl(file = path)), as.character(draft))
#' @export
mantra_dsl <- function(..., file = NULL, directory = NULL) {
  parts <- list(...)
  if (!is.null(directory)) {
    if (!dir.exists(directory)) dsl_stop("there is no directory `%s`", directory)
    directory <- normalizePath(directory, winslash = "/")
  }
  if (!is.null(file)) {
    if (length(parts)) dsl_stop("give text or a `file`, not both; read the file first to combine them")
    text <- read_source(file)
    path <- normalizePath(file, winslash = "/")
    return(new_dsl(text, path, or_default(directory, dirname(path)), if (is.null(directory)) "file" else "given"))
  }
  if (!length(parts)) dsl_stop("give the text of a model, or a `file`")
  labels <- part_labels(as.list(substitute(list(...)))[-1], names(parts))
  parts <- lapply(seq_along(parts), function(index) {
    part <- parts[[index]]
    if (inherits(part, "mantra_dsl")) return(part)
    if (inherits(part, "mantra_text")) return(new_dsl(inline_text(unclass(part)[[1]])))
    if (!is.character(part) || !length(part)) {
      dsl_stop("part %d is not model text; give strings or `mantra_dsl()` values", index)
    }
    new_dsl(inline_text(part))
  })
  if (is.null(directory)) {
    chosen <- Filter(function(part) part$directory_from != "working directory", parts)
    directories <- unique(vapply(chosen, function(part) part$directory, ""))
    if (length(directories) > 1L) {
      dsl_stop("the parts come from different directories (%s); choose one with `directory`",
        paste0("`", directories, "`", collapse = ", "))
    }
    from <- if (length(directories)) chosen[[1]]$directory_from else "working directory"
    directory <- if (length(directories)) directories else getwd()
  } else {
    from <- "given"
  }
  if (length(parts) == 1L) {
    # The text and its origin stay as they are, but for a name where it has none.
    only <- parts[[1]]
    only$directory <- directory
    only$directory_from <- from
    if (nrow(only$fragments) == 1L && is.na(only$fragments$name)) only$fragments$name <- labels[[1]]
    return(only)
  }
  text <- ""
  fragments <- NULL
  line <- 1L
  for (index in seq_along(parts)) {
    part <- parts[[index]]
    if (index > 1L) {
      text <- paste0(text, "\n")
      line <- line + 1L
    }
    held <- part$fragments
    inner <- held$name
    held$name <- if (nrow(held) == 1L) labels[[index]] else {
      paste(labels[[index]], ifelse(is.na(inner), seq_along(inner), inner), sep = "/")
    }
    held$line <- held$line + line - 1L
    fragments <- rbind(fragments, held)
    body <- if (grepl("\n$", part$text)) part$text else paste0(part$text, "\n")
    text <- paste0(text, body)
    line <- line + length(text_lines(body))
  }
  new_dsl(text, NULL, directory, from, fragments)
}

# A part's name: the argument's, the variable's or the call's, and otherwise its place.
part_labels <- function(expressions, names) {
  vapply(seq_along(expressions), function(index) {
    if (!is.null(names) && nzchar(names[[index]])) return(names[[index]])
    expression <- expressions[[index]]
    if (is.symbol(expression) && !startsWith(as.character(expression), "..")) return(as.character(expression))
    if (is.call(expression) && is.symbol(expression[[1]]) && !identical(expression[[1]], quote(mantra_dsl))) {
      text <- paste0(as.character(expression[[1]]), "()")
      if (make.names(as.character(expression[[1]])) == as.character(expression[[1]])) return(text)
    }
    paste("part", index)
  }, "")
}

# Where a line of the document is: the part's name and the line in it, or `NULL` for one part.
locate_line <- function(source, line) {
  fragments <- source$fragments
  if (nrow(fragments) < 2L || is.null(line)) return(NULL)
  at <- which(fragments$line <= line)
  if (!length(at)) return(NULL)
  found <- fragments[max(at), ]
  list(fragment = found$name, line = min(line - found$line + 1L, found$lines))
}

#' @rdname mantra_dsl
#' @export
mantra_dsl_write <- function(x, path, overwrite = FALSE) {
  check_dsl(x)
  if (file.exists(path) && !isTRUE(overwrite)) dsl_stop("`%s` exists; use `overwrite = TRUE` to replace it", path)
  # Relative paths in the text start from the directory of the file, once it is one.
  written <- normalizePath(dirname(path), winslash = "/", mustWork = FALSE)
  if (!dir.exists(written)) dsl_stop("there is no directory `%s`", dirname(path))
  writeBin(charToRaw(x$text), path)
  x$origin <- normalizePath(path, winslash = "/")
  if (x$directory_from != "given") {
    x$directory <- written
    x$directory_from <- "file"
  }
  invisible(x)
}

#' @rdname mantra_dsl
#' @export
as.character.mantra_dsl <- function(x, ...) x$text

#' @rdname mantra_dsl
#' @export
print.mantra_dsl <- function(x, ...) {
  lines <- text_lines(x$text)
  cat(sprintf("<MANTRA model text> %d line%s%s\n", length(lines), if (length(lines) == 1L) "" else "s",
    if (is.null(x$origin)) "" else paste0(", from ", x$origin)))
  cat(lines, sep = "\n")
  invisible(x)
}

#' Edit or format model text
#'
#' `edit()` opens the text in an editor and returns what was saved. `format()` returns the text as
#' MANTRA formats it, with aligned columns and every comment in place, and needs the executable.
#' Neither changes a file: write the result with [mantra_dsl_write()].
#'
#' The result is one part. It no longer records the parts that the text was joined from.
#'
#' @param name,x Model text from [mantra_dsl()].
#' @param editor A function that takes a file's path, opens it and returns when it is saved. The
#'   default uses [utils::file.edit()] and waits for Enter.
#' @param trust_project For a document written with the extensions of a project: see
#'   [mantra_dsl_check()].
#' @param ... Not used.
#' @return A `mantra_dsl`.
#' @examplesIf mantralite::mantra_cli_available()
#' draft <- mantra_dsl("Model draft\nStructural parameters\nCL = 5 [L/h] positive # clearance")
#' format(draft)
#' @name edit_dsl
NULL

#' @rdname edit_dsl
#' @importFrom utils edit
#' @exportS3Method utils::edit
edit.mantra_dsl <- function(name, editor = NULL, ...) {
  path <- tempfile("model-", fileext = ".mantra")
  on.exit(unlink(path))
  writeBin(charToRaw(name$text), path)
  if (is.null(editor)) {
    if (!interactive()) dsl_stop("give an `editor`: this session is not interactive")
    utils::file.edit(path)
    readline("Save the file, then press Enter here. ")
  } else {
    editor(path)
  }
  text <- read_source(path)
  # An editor on Windows may end every line in its own way. The text keeps the line ends it had.
  if (!grepl("\r\n", name$text, fixed = TRUE)) text <- gsub("\r\n", "\n", text, fixed = TRUE)
  revised(name, text)
}

# New text in place of another, in the same directory.
revised <- function(source, text) {
  if (identical(source$text, text)) return(source)
  new_dsl(text, NULL, source$directory, source$directory_from)
}

#' Show model text in a report
#'
#' In a document made with 'knitr', model text that ends a chunk is shown as a code block.
#'
#' @param x Model text from [mantra_dsl()].
#' @param ... Not used.
#' @return The code block, as `knitr::asis_output()` makes it.
#' @exportS3Method knitr::knit_print
#' @keywords internal
knit_print.mantra_dsl <- function(x, ...) {
  knitr::asis_output(paste0("\n\n", fenced(x$text, "text"), "\n\n"))
}

# A code block whose fence is longer than any in the text.
fenced <- function(text, language = "") {
  runs <- regmatches(text, gregexpr("`{3,}", text))[[1]]
  fence <- strrep("`", max(3L, nchar(runs) + 1L))
  paste0(fence, language, "\n", sub("\n$", "", text), "\n", fence)
}
