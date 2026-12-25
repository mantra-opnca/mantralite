# Copied from mantra-r `R/invoke.R` by tools/sync-upstream.R; do not edit. Change it in mantra-r
# and run `just sync`. `tools/UPSTREAM` names the commit.

# How every generated `mantra_*` function runs its command (issue #43): R arguments become the
# argv of the `mantra` CLI, which runs in process through the same parser and command arms as the
# binary. A report is read from the file the CLI writes for `--output`, so it is byte for byte
# the report `mantra <command> --output` writes, and a run bundle is the one `--bundle` writes.

# Arguments that name a file or directory the command writes; every other path argument is an
# input and accepts an R object in place of a path.
output_arguments <- c(
  "output", "report_output", "record", "uncertainty_output", "bundle", "out_dir",
  "output_dir", "solver_telemetry", "progress_file"
)

spec_cache <- new.env(parent = emptyenv())

#' The `mantra` CLI's subcommands and flags
#'
#' Read from the CLI's own parser: the global flags, and per subcommand its positionals and flags
#' with their action, arity, defaults, accepted values, value type and help. Every `mantra_*`
#' command function is generated from it.
#' @return A list with `version`, `global` and `commands`.
#' @export
mantra_command_spec <- function() {
  if (is.null(spec_cache$spec)) {
    spec_cache$spec <- jsonlite::fromJSON(rust_command_spec(), simplifyVector = FALSE)
  }
  spec_cache$spec
}

# A command group's leaf (`project init`) is two argv words.
command_words <- function(command) {
  if (is.null(command)) NULL else strsplit(command, " ", fixed = TRUE)[[1]]
}

command_entry <- function(command) {
  for (entry in mantra_command_spec()$commands) {
    if (identical(entry$name, command)) {
      return(entry)
    }
  }
  stop(sprintf("mantra has no command `%s`", command), call. = FALSE)
}

command_arguments <- function(command) command_entry(command)$arguments

# What a command's stdout is (issue #59): `report`, one JSON document; `model`, the report of an
# editing arm of `mantra model`, which names the package it wrote; `text`, `model show`'s
# rendering unless `--format json` was asked for; `file`, a command that writes the file it is
# given with `--output` (`plot render`'s image) and prints its record; `artifact`, a stored file's
# exact bytes, which are JSON or not.
command_result_kind <- function(command) {
  kind <- command_entry(command)$result
  if (is.null(kind)) "report" else kind
}

#' Print the `mantra` CLI's help for a command
#'
#' @param command A subcommand name such as `"fit"`, or `NULL` for the command list.
#' @return The help text, invisibly.
#' @export
mantra_cli_help <- function(command = NULL) {
  result <- jsonlite::fromJSON(
    rust_run(c("mantra", command_words(command), "--help"), package_version(), "mantra_cli_help()"),
    simplifyVector = FALSE
  )
  text <- if (is.null(result$error)) "" else result$error
  cat(text)
  invisible(text)
}

package_version <- function() as.character(utils::packageVersion("mantralite"))

# A number written as the CLI parses it: an integer flag takes an integer written without an
# exponent, a real flag the shortest text that reads back to the same double.
format_value <- function(value, type, id) {
  if (type == "integer") {
    if (!is.numeric(value) || value != round(value) || value < 0) {
      stop(sprintf("`%s` must be a non-negative whole number", id), call. = FALSE)
    }
    return(sprintf("%.0f", value))
  }
  if (type == "number") {
    if (!is.numeric(value)) stop(sprintf("`%s` must be a number", id), call. = FALSE)
    return(sprintf("%.17g", value))
  }
  as.character(value)
}

# The bytes a MANTRA result was read from, unless the list was changed since.
result_json <- function(x) {
  text <- attr(x, "json", exact = TRUE)
  if (is.null(text)) {
    return(NULL)
  }
  stripped <- x
  attributes(stripped) <- attributes(x)[intersect(names(attributes(x)), "names")]
  if (identical(stripped, jsonlite::fromJSON(text, simplifyVector = FALSE))) text else NULL
}

# An input path argument: a path is passed through; a `mantra_model` is its file; a MANTRA result
# is written back as the exact bytes it was read from; a data frame (a `bind_data` source) is
# written as CSV; any other list is written as JSON.
materialize <- function(value, id, scratch) {
  if (is.character(value) && length(value) == 1L) {
    return(value)
  }
  if (inherits(value, "mantra_model")) {
    return(value$path)
  }
  # A document draft (issue #384) is its path where a draft is read, and elsewhere the document
  # exported through the check gate.
  if (inherits(value, "mantra_document")) {
    if (identical(id, "draft")) return(value$draft)
    return(export_document(value, scratch))
  }
  if (is.data.frame(value)) {
    path <- tempfile(fileext = ".csv")
    utils::write.csv(value, path, row.names = FALSE, na = "")
    scratch$paths <- c(scratch$paths, path)
    return(path)
  }
  if (is.list(value)) {
    text <- if (inherits(value, "mantra_result")) result_json(value) else NULL
    if (is.null(text)) {
      text <- jsonlite::toJSON(
        unclass(value), auto_unbox = TRUE, digits = NA, null = "null", pretty = TRUE
      )
    }
    path <- tempfile(fileext = ".json")
    writeLines(text, path, useBytes = TRUE)
    scratch$paths <- c(scratch$paths, path)
    return(path)
  }
  stop(sprintf("`%s` must be a path or an R object", id), call. = FALSE)
}

flag_values <- function(arg, value, scratch) {
  id <- arg$id
  long <- paste0("--", arg$long)
  type <- arg$value_type
  if (identical(arg$action, "set_true")) {
    if (!is.logical(value) || length(value) != 1L || is.na(value)) {
      stop(sprintf("`%s` must be TRUE or FALSE", id), call. = FALSE)
    }
    return(if (value) long else character())
  }
  if (identical(type, "logical")) {
    return(c(long, if (isTRUE(value)) "true" else "false"))
  }
  # A flag that may stand alone (`--draws`): TRUE is the bare flag, FALSE omits it.
  if (identical(arg$min_values, 0L) && is.logical(value)) {
    return(if (isTRUE(value)) long else character())
  }
  values <- if (is.list(value) && !is.data.frame(value) && identical(arg$action, "append")) {
    value
  } else if (identical(arg$action, "append")) {
    as.list(value)
  } else {
    list(value)
  }
  keyed <- !is.null(arg$value_name) && grepl("=", arg$value_name, fixed = TRUE)
  keys <- names(values)
  out <- character()
  for (index in seq_along(values)) {
    item <- values[[index]]
    key <- if (keyed && !is.null(keys) && nzchar(keys[[index]])) keys[[index]] else NULL
    # A keyed value (`NAMESPACE=PATH`, `STATE=ATOL`) is a number or a document.
    text <- if (!is.null(key) && is.numeric(item)) {
      format_value(item, "number", id)
    } else if (type == "path" || !is.null(key)) {
      materialize(item, id, scratch)
    } else {
      format_value(item, type, id)
    }
    if (!is.null(key)) text <- paste0(key, "=", text)
    out <- c(out, long, text)
  }
  out
}

command_argv <- function(command, arguments, values, scratch) {
  positional <- Filter(function(arg) !is.null(arg$positional), arguments)
  positional <- positional[order(vapply(positional, function(arg) arg$positional, numeric(1)))]
  # A trailing positional that takes the rest of the line (`project new-step`'s ARGS, which may
  # themselves start with `--`) goes after every flag, so the flags are read as this command's.
  trailing <- vapply(positional, function(arg) is.null(arg$max_values) || arg$max_values > 1, logical(1))
  positional_values <- function(arg) {
    value <- values[[arg$id]]
    if (is.null(value)) {
      if (trailing[[match(arg$id, vapply(positional, function(a) a$id, ""))]]) return(character())
      # A positional the parser does not require is left out.
      if (identical(arg$required, FALSE)) return(character())
      stop(sprintf("`%s` is required", arg$id), call. = FALSE)
    }
    if (arg$value_type == "path") {
      materialize(value, arg$id, scratch)
    } else {
      format_value(value, arg$value_type, arg$id)
    }
  }
  argv <- command_words(command)
  for (arg in positional[!trailing]) {
    argv <- c(argv, positional_values(arg))
  }
  for (arg in Filter(function(arg) is.null(arg$positional), arguments)) {
    value <- values[[arg$id]]
    if (is.null(value)) {
      if (isTRUE(arg$required)) stop(sprintf("`%s` is required", arg$id), call. = FALSE)
      next
    }
    argv <- c(argv, flag_values(arg, value, scratch))
  }
  for (arg in positional[trailing]) {
    argv <- c(argv, positional_values(arg))
  }
  argv
}

global_argv <- function(solver, telemetry, scratch, progress = list()) {
  globals <- mantra_command_spec()$global
  values <- if (is.null(solver)) list() else unclass(solver)
  solver_ids <- setdiff(vapply(globals, function(arg) arg$id, ""), progress_flags)
  unknown <- setdiff(names(values), solver_ids)
  if (length(unknown)) {
    stop(sprintf("unknown solver setting `%s`", unknown[[1]]), call. = FALSE)
  }
  values$solver_telemetry <- telemetry
  values[names(progress)] <- progress
  argv <- character()
  for (arg in globals) {
    value <- values[[arg$id]]
    if (!is.null(value)) argv <- c(argv, flag_values(arg, value, scratch))
  }
  argv
}

# The file's exact bytes as one UTF-8 string.
read_text <- function(path) {
  text <- readChar(path, file.size(path), useBytes = TRUE)
  Encoding(text) <- "UTF-8"
  text
}

#' Run a `mantra` CLI command with R arguments
#'
#' The engine of every `mantra_*` command function, exported for scripting: `values` holds the
#' command's arguments by their R names (see [mantra_command_spec()]); `NULL` leaves a flag at its
#' CLI default.
#' @param command The subcommand, such as `"fit"`.
#' @param values A named list of argument values.
#' @param solver Generic ODE solver settings from [mantra_solver()].
#' @param solver_telemetry Optional path for the CLI's `--solver-telemetry` output.
#' @param progress Live status settings from [mantra_progress()], `TRUE` or `FALSE`; `NULL`
#'   (default) is `getOption("mantra.progress")`, else status drawn in an interactive session.
#' @param call The R call recorded in a run bundle's environment.
#' @return A `mantra_result`: the command's report read from the JSON the CLI writes, with
#'   attributes `json` (the exact text), `command`, `argv` (the equivalent CLI arguments) and,
#'   when a bundle was written, `bundle` (its manifest). A run on a device
#'   (`mantra_solver(device = "cuda")`) also has `device`: its `name`, `items_on_device`, the
#'   `items_on_host` by reason, and the seconds it took to start and to solve.
#' @export
mantra_run <- function(command, values = list(), solver = NULL, solver_telemetry = NULL,
                       progress = NULL, call = sys.call()) {
  arguments <- command_arguments(command)
  ids <- vapply(arguments, function(arg) arg$id, "")
  values <- values[!vapply(values, is.null, logical(1))]
  unknown <- setdiff(names(values), ids)
  if (length(unknown)) {
    stop(sprintf("`mantra %s` has no argument `%s`", command, unknown[[1]]), call. = FALSE)
  }
  scratch <- new.env(parent = emptyenv())
  scratch$paths <- character()
  on.exit(unlink(scratch$paths), add = TRUE)

  # The report goes to `--output`, so it is the file the CLI writes. `compose`, `compose-stage`
  # and `qsp compile` write to the places they are given, and an editing arm of `mantra model`
  # writes the package there (in place when absent) and prints its report.
  # `[[` matches names exactly: `values$output` would read `output_dir` where there is no `output`.
  kind <- command_result_kind(command)
  written <- kind %in% c("report", "artifact")
  report_path <- if (written) values[["output"]] else NULL
  if ("output" %in% ids && is.null(report_path) && written && command != "compose") {
    report_path <- tempfile(fileext = ".json")
    scratch$paths <- c(scratch$paths, report_path)
    values[["output"]] <- report_path
  }
  if (command == "compose-stage") report_path <- file.path(values[["out_dir"]], "stage.json")
  if (command == "qsp compile") report_path <- file.path(values[["out_dir"]], "compilation.json")

  status <- progress_plan(progress)
  # The global flags go before the subcommand: a trailing positional that takes the rest of the
  # line (`project new-step`'s ARGS) would read them as its own.
  args <- c(
    "mantra",
    global_argv(solver, solver_telemetry, scratch, status$values),
    command_argv(command, arguments, values, scratch)
  )
  call_text <- paste(deparse(call, width.cutoff = 500L), collapse = " ")
  result <- jsonlite::fromJSON(
    rust_run(args, package_version(), call_text, status$callback),
    simplifyVector = FALSE
  )
  for (message in result$warnings) warning(message, call. = FALSE)
  if (identical(result$status, "error")) {
    stop(structure(
      class = c("mantra_error", "error", "condition"),
      list(message = result$error, call = call, command = command)
    ))
  }
  if (identical(result$status, "failure")) {
    warning(sprintf("`mantra %s` reported failure (the CLI exits with status 1)", command),
      call. = FALSE
    )
  }

  class_name <- paste0("mantra_", gsub("[- ]", "_", command))
  if (identical(kind, "text") && !identical(values[["format"]], "json")) {
    text <- paste(result$stdout, collapse = "\n")
    return(structure(text, class = c(class_name, "mantra_text"), json = text, command = command,
      argv = args[-1], device = result$device))
  }
  text <- if (!is.null(report_path) && file.exists(report_path)) {
    read_text(report_path)
  } else if (length(result$stdout)) {
    result$stdout[[length(result$stdout)]]
  } else {
    NULL
  }
  # A stored file that is not one JSON document (NDJSON draws, a CSV) is its text.
  if (identical(kind, "artifact") && !is.null(text) && !jsonlite::validate(text)) {
    return(structure(text, class = c(class_name, "mantra_text"), json = text, command = command,
      argv = args[-1], device = result$device))
  }
  report <- if (is.null(text)) list() else jsonlite::fromJSON(text, simplifyVector = FALSE)
  if (!is.list(report)) report <- list(report)
  report <- structure(
    report,
    class = c(class_name, "mantra_result"),
    json = text,
    command = command,
    argv = args[-1],
    device = result$device
  )
  # A document edit (issue #384) is the draft it wrote: it passes on to the next edit as
  # `draft`, and to a command that reads the document, exported through the gate.
  if (identical(report$schema_version, document_edit_schema)) {
    class(report) <- c("mantra_document", class(report))
  }
  # An edit that wrote a package is the package: it passes as `model` to every command and on
  # to the next edit (`mantra_model_new(...) |> mantra_model_add_parameter(...)`).
  if (identical(kind, "model") && !is.null(report$output)) {
    report$path <- normalizePath(report$output)
    class(report) <- c("mantra_model", class(report))
  }
  if (!is.null(values[["bundle"]])) {
    manifest <- file.path(values[["bundle"]], "manifest.json")
    if (file.exists(manifest)) {
      attr(report, "bundle") <- structure(
        jsonlite::fromJSON(read_text(manifest), simplifyVector = FALSE),
        class = "mantra_bundle_manifest",
        dir = normalizePath(values[["bundle"]])
      )
    }
  }
  report
}

#' Read a MANTRA JSON document as a result
#'
#' A report, fit result or evaluation a command wrote to a file, read so that passing it to
#' another command passes its exact bytes, as passing the file's path would.
#' @param path Path to a JSON document.
#' @param command The command that wrote it, which names the result's class; `NULL` for a
#'   plain `mantra_result`.
#' @return A `mantra_result`.
#' @export
mantra_read_result <- function(path, command = NULL) {
  text <- read_text(path)
  report <- jsonlite::fromJSON(text, simplifyVector = FALSE)
  if (!is.list(report)) report <- list(report)
  classes <- c(if (!is.null(command)) paste0("mantra_", gsub("[- ]", "_", command)), "mantra_result")
  structure(report, class = classes, json = text, command = command)
}

#' @export
print.mantra_result <- function(x, ...) {
  cat(sprintf("<mantra %s result>\n", attr(x, "command")))
  if (!is.null(x$schema_version)) cat("  schema:", x$schema_version, "\n")
  if (!is.null(names(x))) {
    fields <- names(x)
    shown <- utils::head(fields, 12L)
    cat("  fields:", paste(shown, collapse = ", "))
    if (length(fields) > length(shown)) cat(sprintf(", ... (%d more)", length(fields) - length(shown)))
    cat("\n")
  } else {
    cat("  entries:", length(x), "\n")
  }
  device <- device_line(attr(x, "device"))
  if (!is.null(device)) cat("  device:", device, "\n")
  bundle <- attr(x, "bundle")
  if (!is.null(bundle)) cat("  bundle:", attr(bundle, "dir"), sprintf("(%s)", bundle$status), "\n")
  invisible(x)
}

#' @export
print.mantra_bundle_manifest <- function(x, ...) {
  cat("<mantra run bundle>", attr(x, "dir"), "\n")
  cat("  command:", x$command, " status:", x$status, "\n")
  invisible(x)
}

#' The exact JSON a MANTRA result was read from
#' @param x A `mantra_result`.
#' @param ... Unused.
#' @export
as.character.mantra_result <- function(x, ...) {
  attr(x, "json", exact = TRUE)
}

#' A MANTRA result that is a table, as a data frame
#'
#' For a report whose JSON is an array of records (such as `mantra_simulate()`'s eta-zero
#' predictions), the rows simplified by `jsonlite`.
#' @param x A `mantra_result`.
#' @param ... Unused.
#' @export
as.data.frame.mantra_result <- function(x, ...) {
  table <- jsonlite::fromJSON(attr(x, "json", exact = TRUE), simplifyVector = TRUE)
  if (!is.data.frame(table)) {
    stop("this result is not an array of records", call. = FALSE)
  }
  table
}

#' Read a MANTRA model package
#'
#' Runs `mantra inspect-model` and keeps the path, so the object can be passed as `model` to
#' every command.
#' @param path Path to a model-package JSON file.
#' @return An object of class `mantra_model` retaining the source and semantic hash.
#' @export
mantra_model <- function(path) {
  stopifnot(length(path) == 1L, file.exists(path))
  result <- mantra_inspect_model(normalizePath(path))
  result$path <- normalizePath(path)
  class(result) <- c("mantra_model", class(result))
  result
}

#' @export
print.mantra_model <- function(x, ...) {
  cat("<mantra_model>", x$scientific_model, "\n")
  cat("  schema:", x$schema_version, "\n")
  cat("  hash:  ", x$semantic_hash, "\n")
  if (!is.null(x$compiles) && !isTRUE(x$compiles)) {
    cat("  compiles: no,", x$compile_error, "\n")
  }
  invisible(x)
}

#' @export
print.mantra_text <- function(x, ...) {
  cat(x, "\n")
  invisible(x)
}
