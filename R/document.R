# Copied from mantra-r `R/document.R` by tools/sync-upstream.R; do not edit. Change it in mantra-r
# and run `just sync`. `tools/UPSTREAM` names the commit.

# Building MANTRA documents from R (issue #384): the values an R user writes, encoded as the typed
# operations of `mantra document`, so a document built in R is the document the CLI builds from
# the same answers. Every command here runs through `mantra_run()`: R and the CLI share the one
# service, and nothing here checks a schema itself.

document_edit_schema <- "mantra.document-edit/v1alpha1"

#' Values a document draft takes, written as their JSON kind
#'
#' R's own types say most kinds: a character string is a JSON string however numeric it looks, a
#' logical is a boolean, an integer an integer, a double a number. These constructors say the
#' rest: `mantra_null()` the JSON `null` (`NULL` in R means "leave the field out"),
#' `mantra_integer()` an integer beyond R's 32 bits written exactly from its digits,
#' `mantra_array()` an array (a length-one vector is a value, not an array; an empty
#' `mantra_array()` is the empty array), `mantra_object()` an object (empty: the empty object),
#' and `mantra_choice()` the alternative of a union with its fields.
#'
#' @param text The integer's digits, such as `"18446744073709551615"`.
#' @param alternative The union's alternative, as `mantra_document_show()` names it.
#' @param ... Elements of an array, or named fields of an object or a choice.
#' @return A value [mantra_document_put()] and [mantra_document_fill()] write.
#' @name mantra_document_values
#' @export
mantra_null <- function() structure(list(), class = "mantra_null")

#' @rdname mantra_document_values
#' @export
mantra_integer <- function(text) {
  if (!is.character(text) || length(text) != 1L || !grepl("^-?[0-9]+$", text)) {
    stop("`mantra_integer()` takes the integer's digits as one string", call. = FALSE)
  }
  structure(list(text = text), class = "mantra_integer")
}

#' @rdname mantra_document_values
#' @export
mantra_array <- function(...) structure(list(...), class = "mantra_array")

#' @rdname mantra_document_values
#' @export
mantra_object <- function(...) {
  fields <- list(...)
  if (length(fields) && (is.null(names(fields)) || any(!nzchar(names(fields))))) {
    stop("every field of `mantra_object()` is named", call. = FALSE)
  }
  structure(fields, class = "mantra_object")
}

#' @rdname mantra_document_values
#' @export
mantra_choice <- function(alternative, ...) {
  fields <- list(...)
  if (length(fields) && (is.null(names(fields)) || any(!nzchar(names(fields))))) {
    stop("every field of `mantra_choice()` is named", call. = FALSE)
  }
  structure(fields, alternative = alternative, class = "mantra_choice")
}

# A JSON pointer token: `~` as `~0`, `/` as `~1` (RFC 6901).
pointer_child <- function(pointer, token) {
  token <- gsub("~", "~0", as.character(token), fixed = TRUE)
  paste0(pointer, "/", gsub("/", "~1", token, fixed = TRUE))
}

json_string <- function(text) as.character(jsonlite::toJSON(text, auto_unbox = TRUE))

# A double as 17 significant digits, which name it exactly: the draft reads the text with a
# correctly rounded parser and writes the shortest form, so R and the CLI write the same bytes. (R's
# own parser is not correctly rounded, so R cannot test a shorter text.) A whole number within 2^53
# is written as its digits.
document_number_text <- function(x, at) {
  if (!is.finite(x)) {
    stop(sprintf("%s: %s is not a JSON number", at, format(x)), call. = FALSE)
  }
  if (x == round(x)) {
    if (abs(x) > 2^53) {
      stop(sprintf(
        "%s: %s is beyond the integers a double holds exactly; give it with mantra_integer(\"...\")",
        at, format(x, digits = 17)
      ), call. = FALSE)
    }
    return(sprintf("%.0f", x))
  }
  sprintf("%.17g", x)
}

# The draft literal (`mantra.document-draft`'s adjacently tagged value) of an R scalar, as JSON.
document_literal <- function(value, at) {
  if (inherits(value, "mantra_null")) return('{"type": "null"}')
  if (inherits(value, "mantra_integer")) {
    return(sprintf('{"type": "integer", "value": %s}', value$text))
  }
  if (length(value) == 1L && is.na(value)) {
    stop(sprintf("%s: NA is not a JSON value; give mantra_null() or leave the field out", at),
      call. = FALSE)
  }
  if (is.character(value)) {
    return(sprintf('{"type": "string", "value": %s}', json_string(value)))
  }
  if (is.logical(value)) {
    return(sprintf('{"type": "boolean", "value": %s}', if (value) "true" else "false"))
  }
  if (is.integer(value)) return(sprintf('{"type": "integer", "value": %d}', value))
  if (is.double(value)) {
    text <- document_number_text(value, at)
    kind <- if (grepl("^-?[0-9]+$", text)) "integer" else "number"
    return(sprintf('{"type": "%s", "value": %s}', kind, text))
  }
  stop(sprintf("%s: a %s is not a document value", at, class(value)[[1]]), call. = FALSE)
}

document_op <- function(op, path, value = NULL, alternative = NULL) {
  fields <- c(sprintf('"op": "%s"', op), sprintf('"path": %s', json_string(path)))
  if (!is.null(value)) fields <- c(fields, sprintf('"value": %s', value))
  if (!is.null(alternative)) fields <- c(fields, sprintf('"alternative": %s', json_string(alternative)))
  paste0("{", paste(fields, collapse = ", "), "}")
}

# The length of the array at `pointer` in the draft's document, or 0 where there is none yet.
draft_array_length <- function(instance, pointer) {
  if (!nzchar(pointer)) return(length(instance))
  tokens <- strsplit(sub("^/", "", pointer), "/", fixed = TRUE)[[1]]
  tokens <- gsub("~0", "~", gsub("~1", "/", tokens, fixed = TRUE), fixed = TRUE)
  node <- instance
  for (token in tokens) {
    if (is.null(names(node))) {
      index <- suppressWarnings(as.integer(token))
      if (is.na(index) || index + 1L > length(node)) return(0L)
      node <- node[[index + 1L]]
    } else {
      if (!token %in% names(node)) return(0L)
      node <- node[[token]]
    }
  }
  if (is.list(node) && is.null(names(node))) length(node) else 0L
}

is_array_value <- function(value) {
  inherits(value, "mantra_array") ||
    (is.atomic(value) && length(value) > 1L) ||
    (is.list(value) && !inherits(value, c("mantra_object", "mantra_choice", "mantra_null",
      "mantra_integer")) && is.null(names(value)) && length(value) > 0L)
}

# The operations that write `value` at `pointer`.
document_operations <- function(value, pointer, instance) {
  at <- if (nzchar(pointer)) pointer else "(document)"
  if (is.null(value)) return(character())
  if (inherits(value, "mantra_choice")) {
    alternative <- attr(value, "alternative")
    fields <- unclass(value)
    attr(fields, "alternative") <- NULL
    ops <- document_op("choose", pointer, alternative = alternative)
    for (name in names(fields)) {
      ops <- c(ops, document_operations(fields[[name]], pointer_child(pointer, name), instance))
    }
    return(ops)
  }
  if (is_array_value(value)) {
    items <- if (is.atomic(value)) as.list(value) else unclass(value)
    start <- draft_array_length(instance, pointer)
    # An array the draft does not hold yet is said first, so it is an array even where the schema
    # declares nothing (a theme patch).
    ops <- if (start == 0L) document_op("set", pointer, '{"type": "array"}') else character()
    for (k in seq_along(items)) {
      item <- items[[k]]
      here <- pointer_child(pointer, start + k - 1L)
      if (inherits(item, "mantra_choice")) {
        ops <- c(ops, document_operations(item, here, instance))
      } else if (is.list(item) && !inherits(item, c("mantra_null", "mantra_integer", "mantra_array"))) {
        ops <- c(ops, document_op("insert", pointer_child(pointer, "-"), '{"type": "object"}'))
        for (name in names(item)) {
          ops <- c(ops, document_operations(item[[name]], pointer_child(here, name), instance))
        }
      } else if (inherits(item, "mantra_array")) {
        ops <- c(ops, document_op("insert", pointer_child(pointer, "-"), '{"type": "array"}'),
          document_operations(item, here, instance))
      } else {
        ops <- c(ops, document_op("insert", pointer_child(pointer, "-"), document_literal(item, here)))
      }
    }
    return(ops)
  }
  if (inherits(value, "mantra_array")) {
    return(document_op("set", pointer, '{"type": "array"}'))
  }
  if (is.list(value) && !inherits(value, c("mantra_null", "mantra_integer"))) {
    fields <- unclass(value)
    if (!length(fields)) return(document_op("set", pointer, '{"type": "object"}'))
    if (is.null(names(fields)) || any(!nzchar(names(fields)))) {
      stop(sprintf("%s: a list is an object only when every element is named; wrap an array in mantra_array()", at),
        call. = FALSE)
    }
    ops <- character()
    for (name in names(fields)) {
      ops <- c(ops, document_operations(fields[[name]], pointer_child(pointer, name), instance))
    }
    return(ops)
  }
  document_op("set", pointer, document_literal(value, at))
}

draft_path <- function(draft) {
  if (inherits(draft, "mantra_document")) return(draft$draft)
  if (is.character(draft) && length(draft) == 1L) return(draft)
  stop("`draft` is a draft path or a `mantra_document`", call. = FALSE)
}

#' Write R values into a document draft
#'
#' `mantra_document_fill()` writes a named list of fields, nested as the document nests them;
#' `mantra_document_put()` writes one value at a pointer. Both become `mantra document`
#' operations applied all or none (`mantra_document_apply()`), so a refusal changes nothing and
#' names the field, the value and the repair. Kinds follow [mantra_document_values]: a string
#' stays a string, `NULL` leaves a field out, `NA` is refused, a whole double is written as an
#' integer.
#'
#' @param draft A draft path or the result of a `mantra_document_*` edit.
#' @param values A named list of fields.
#' @param pointer An RFC 6901 pointer (`"/binning/grid_points"`); `""` is the document.
#' @param value The value to write.
#' @param at Where `values` go; `""` is the document.
#' @return The edit report, a `mantra_document`.
#' @export
mantra_document_fill <- function(draft, values, at = "") {
  path <- draft_path(draft)
  instance <- jsonlite::fromJSON(read_text(path), simplifyVector = FALSE)$instance
  ops <- document_operations(values, at, instance)
  apply_operations(path, ops)
}

#' @rdname mantra_document_fill
#' @export
mantra_document_put <- function(draft, pointer, value) {
  path <- draft_path(draft)
  instance <- jsonlite::fromJSON(read_text(path), simplifyVector = FALSE)$instance
  apply_operations(path, document_operations(value, pointer, instance))
}

apply_operations <- function(path, ops) {
  if (!length(ops)) stop("there is nothing to write", call. = FALSE)
  file <- tempfile(fileext = ".json")
  on.exit(unlink(file), add = TRUE)
  writeLines(paste0("[\n  ", paste(ops, collapse = ",\n  "), "\n]"), file, useBytes = TRUE)
  mantra_run("document apply", list(draft = path, ops = file), call = sys.call(-1))
}

#' Guided entry at the R console
#'
#' Asks for each field of a draft in turn, as `mantra document build --interactive` does at a
#' terminal, through `mantra_document_prompt()`: plain answers (`3.5`, `square` or its number,
#' `yes`) and the same words (`:skip`, `:back`, `:done`, `:help`, `:include /field`, `:quit`).
#' `:done` with nothing left to ask ends the session; export the draft with
#' [mantra_document_export()]. No browser and no Shiny: `input` and `output` are functions, so a
#' script or a test can answer.
#'
#' @param draft A draft path or a `mantra_document`.
#' @param input A function of the prompt text returning the answer, or `NULL` at the end of input.
#' @param output A function that shows a line of text.
#' @return The draft's last guided step (`mantra.document-prompt/v1alpha1`), invisibly.
#' @export
mantra_document_guided <- function(draft, input = function(prompt) readline(prompt),
                                   output = function(text) cat(text, "\n", sep = "")) {
  path <- draft_path(draft)
  step <- mantra_run("document prompt", list(draft = path))
  repeat {
    if (!is.null(step$reply$message)) output(step$reply$message)
    outcome <- step$reply$outcome
    if (identical(outcome, "done") || identical(outcome, "quit")) return(invisible(step))
    if (identical(step$state, "ask")) {
      output(step$question$text)
    } else if (identical(step$state, "review")) {
      output(paste(c(paste0(step$key, ": nothing left to ask, but not complete:"),
        paste0("  ", unlist(step$problems))), collapse = "\n"))
    } else {
      output(paste0(step$key, ": complete; :done ends the session"))
    }
    answer <- input("> ")
    if (is.null(answer) || !length(answer)) return(invisible(step))
    step <- mantra_run("document prompt", list(draft = path, answer = answer))
  }
}

#' @export
print.mantra_document <- function(x, ...) {
  status <- x$status
  cat(sprintf("<mantra document draft> %s at %s\n", x$key, x$draft))
  missing <- length(status$missing)
  unresolved <- length(status$unresolved)
  cat(sprintf("  %s: %d required field(s) missing, %d choice(s) unresolved\n",
    if (isTRUE(status$complete)) "complete" else "incomplete", missing, unresolved))
  for (u in utils::head(status$unresolved, 3)) {
    cat(sprintf("  choose at %s: %s\n", u$pointer, paste(unlist(u$candidates), collapse = ", ")))
  }
  layers <- vapply(status$check$layers, function(l) sprintf("%s %s", l$layer, l$state), "")
  cat(sprintf("  check: %s\n", paste(layers, collapse = ", ")))
  if (length(status[["next"]])) cat(sprintf("  next: %s\n", status[["next"]][[1]]))
  invisible(x)
}

# A draft passed where a command reads a document (`mantra_vpc(request = draft)`) is exported
# through the check gate to a scratch file, and that file is passed.
export_document <- function(draft, scratch) {
  path <- tempfile(fileext = ".json")
  scratch$paths <- c(scratch$paths, path)
  report <- suppressWarnings(mantra_run("document export", list(draft = draft$draft, output = path)))
  if (!isTRUE(report$written)) {
    stop(sprintf("the draft %s does not pass its check; see mantra_document_status()", draft$draft),
      call. = FALSE)
  }
  path
}
