# Finding the installed `mantra` executable and checking that it is one this package can drive.
# Nothing here runs at install or load: a command's first run resolves and probes the executable,
# and the answer is kept for as long as the same file stays at the same path.

cli_cache <- new.env(parent = emptyenv())

# The first `mantra` release whose command catalog this package reads.
minimum_cli_version <- "0.1.0"

executable_name <- function() if (.Platform$OS.type == "windows") "mantra.exe" else "mantra"

# Where the executable is and which setting named it. An explicit setting that names no file is
# an error: falling through to another `mantra` would run a build the user did not ask for.
resolve_executable <- function() {
  explicit <- function(value, source) {
    path <- path.expand(value)
    if (!file.exists(path) || dir.exists(path)) {
      stop(cli_condition(
        "mantra_cli_missing",
        sprintf("%s names `%s`, which is not a file", source, value)
      ))
    }
    list(path = normalizePath(path), source = source)
  }
  option <- getOption("mantralite.executable")
  if (!is.null(option) && nzchar(option)) {
    return(explicit(option, "options(mantralite.executable = )"))
  }
  environment <- Sys.getenv("MANTRA_CLI", unset = "")
  if (nzchar(environment)) {
    return(explicit(environment, "the environment variable MANTRA_CLI"))
  }
  found <- unname(Sys.which("mantra"))
  if (nzchar(found)) {
    return(list(path = normalizePath(found), source = "PATH"))
  }
  stop(cli_condition(
    "mantra_cli_missing",
    paste0(
      "the MANTRA command line (`", executable_name(), "`) was not found. Install MANTRA and ",
      "put it on the PATH, or name the executable with ",
      "`options(mantralite.executable = \"/path/to/", executable_name(), "\")` or the ",
      "environment variable MANTRA_CLI. An IDE may have another PATH than a terminal."
    )
  ))
}

cli_condition <- function(class, message) {
  structure(
    class = c(class, "mantra_cli_error", "error", "condition"),
    list(message = message, call = NULL)
  )
}

snapshot_text <- function() {
  if (is.null(cli_cache$snapshot)) {
    path <- system.file("catalog", "commands.json.xz", package = "mantralite", mustWork = TRUE)
    connection <- xzfile(path, "rb")
    on.exit(close(connection))
    lines <- readLines(connection, warn = FALSE, encoding = "UTF-8")
    cli_cache$snapshot <- paste(lines, collapse = "\n")
  }
  cli_cache$snapshot
}

# The commands of a catalog with the ids of their arguments, as one string per command.
catalog_signature <- function(catalog) {
  signature <- vapply(catalog$commands, function(entry) {
    paste(sort(vapply(entry$arguments, function(arg) arg$id, "")), collapse = ",")
  }, "")
  names(signature) <- vapply(catalog$commands, function(entry) entry$name, "")
  signature
}

# How an executable's catalog differs from the one the functions were generated from.
catalog_differences <- function(live, snapshot) {
  ours <- catalog_signature(snapshot)
  theirs <- catalog_signature(live)
  shared <- intersect(names(ours), names(theirs))
  list(
    only_in_cli = setdiff(names(theirs), names(ours)),
    only_in_package = setdiff(names(ours), names(theirs)),
    changed = shared[ours[shared] != theirs[shared]]
  )
}

# Runs `mantra commands` and judges the answer. Returns the facts; raises nothing.
probe_executable <- function(path) {
  output <- tempfile("mantralite-probe-")
  on.exit(unlink(output), add = TRUE)
  run <- tryCatch(
    processx::run(path, "commands", stdout = output, stderr = "|", error_on_status = FALSE,
      timeout = 60, env = child_environment()),
    error = function(error) error
  )
  if (inherits(run, "error")) {
    return(list(compatible = FALSE, reason = sprintf("could not be run: %s", conditionMessage(run))))
  }
  if (!identical(run$status, 0L)) {
    return(list(compatible = FALSE, reason = paste0(
      "does not answer `mantra commands` (exit status ", run$status,
      "); it is older than MANTRA ", minimum_cli_version, " or is not MANTRA"
    )))
  }
  live <- tryCatch(
    jsonlite::fromJSON(read_text(output), simplifyVector = FALSE),
    error = function(error) NULL
  )
  if (is.null(live$schema_version) || is.null(live$commands)) {
    return(list(compatible = FALSE, reason = "`mantra commands` did not print a command catalog"))
  }
  snapshot <- jsonlite::fromJSON(snapshot_text(), simplifyVector = FALSE)
  facts <- list(
    version = live$version, catalog_schema = live$schema_version,
    differences = catalog_differences(live, snapshot)
  )
  if (!identical(live$schema_version, snapshot$schema_version)) {
    facts$compatible <- FALSE
    facts$reason <- sprintf(
      "its command catalog is `%s`; this mantralite reads `%s`",
      live$schema_version, snapshot$schema_version
    )
    return(facts)
  }
  if (utils::compareVersion(live$version, minimum_cli_version) < 0) {
    facts$compatible <- FALSE
    facts$reason <- sprintf("it is MANTRA %s; mantralite needs at least %s", live$version,
      minimum_cli_version)
    return(facts)
  }
  facts$compatible <- TRUE
  facts
}

# The resolved executable with its probe, kept until the file at that path changes.
cli_facts <- function() {
  found <- resolve_executable()
  info <- file.info(found$path)
  key <- paste(found$path, info$size, as.numeric(info$mtime), sep = "|")
  if (!identical(cli_cache$key, key)) {
    cli_cache$facts <- probe_executable(found$path)
    cli_cache$key <- key
    cli_cache$warned <- FALSE
  }
  c(found, cli_cache$facts)
}

# The executable a command runs: an incompatible one is an error, and one whose commands differ
# from the generated functions' is named once per session.
cli_executable <- function() {
  facts <- cli_facts()
  if (!isTRUE(facts$compatible)) {
    stop(cli_condition(
      "mantra_cli_incompatible",
      sprintf("`%s` (from %s) cannot be used: %s", facts$path, facts$source, facts$reason)
    ))
  }
  differing <- unlist(facts$differences)
  if (length(differing) && !isTRUE(cli_cache$warned)) {
    cli_cache$warned <- TRUE
    shown <- utils::head(differing, 6L)
    warning(sprintf(
      paste0(
        "MANTRA %s at `%s` has other commands or flags than this mantralite was generated ",
        "from (%s%s). Functions for the commands that differ may fail; see mantra_cli_info()."
      ),
      facts$version, facts$path, paste(shown, collapse = ", "),
      if (length(differing) > length(shown)) sprintf(", and %d more", length(differing) - length(shown)) else ""
    ), call. = FALSE)
  }
  facts$path
}

#' The MANTRA command line this session runs
#'
#' `mantra_cli_info()` reports the executable every `mantra_*` command function would run and
#' whether this package can drive it. `mantra_cli_available()` is `TRUE` when it can, for
#' guarding examples and scripts.
#'
#' The executable is looked for in `options(mantralite.executable = )`, then the environment
#' variable `MANTRA_CLI`, then as `mantra` (`mantra.exe` on Windows) on the `PATH`. A setting
#' that names a missing file is reported and nothing else is tried. An IDE started from a
#' desktop may have another `PATH` than a terminal: set the option in `.Rprofile` or the variable
#' in `.Renviron`. A path with spaces needs no quoting.
#'
#' The executable is run once, as `mantra commands`, to read its version and command catalog.
#' The answer is kept until the file changes.
#'
#' @return `mantra_cli_info()` returns a list of class `mantra_cli_info`:
#'   - `available`: whether commands can run;
#'   - `path` and `source`: the executable and the setting that named it;
#'   - `version` and `catalog_schema`: what the executable reports;
#'   - `differences`: commands the executable has and this package does not (`only_in_cli`),
#'     the reverse (`only_in_package`), and commands whose flags differ (`changed`);
#'   - `reason`: why it is not available, otherwise `NULL`.
#'
#'   `mantra_cli_available()` returns `TRUE` or `FALSE`.
#' @examples
#' mantra_cli_available()
#' mantra_cli_info()
#' @export
mantra_cli_info <- function() {
  facts <- tryCatch(cli_facts(), mantra_cli_error = function(error) {
    list(compatible = FALSE, reason = conditionMessage(error))
  })
  structure(
    list(
      available = isTRUE(facts$compatible),
      path = facts$path, source = facts$source,
      version = facts$version, catalog_schema = facts$catalog_schema,
      differences = facts$differences,
      reason = if (isTRUE(facts$compatible)) NULL else facts$reason
    ),
    class = "mantra_cli_info"
  )
}

#' @rdname mantra_cli_info
#' @export
mantra_cli_available <- function() {
  isTRUE(mantra_cli_info()$available)
}

#' @export
print.mantra_cli_info <- function(x, ...) {
  if (x$available) {
    cat(sprintf("<MANTRA command line %s>\n", x$version))
  } else {
    cat("<MANTRA command line: not available>\n")
  }
  if (!is.null(x$path)) cat("  executable:", x$path, sprintf("(from %s)\n", x$source))
  if (!is.null(x$catalog_schema)) cat("  catalog:   ", x$catalog_schema, "\n")
  if (!is.null(x$reason)) cat("  reason:    ", x$reason, "\n")
  for (kind in names(x$differences)) {
    names <- x$differences[[kind]]
    if (length(names)) {
      label <- c(
        only_in_cli = "commands without a function",
        only_in_package = "functions without a command",
        changed = "commands with other flags"
      )[[kind]]
      cat(sprintf("  %s: %s\n", label, paste(names, collapse = ", ")))
    }
  }
  invisible(x)
}
