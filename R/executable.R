# Finding the installed `mantra` executable and checking that it is one this package can drive.
# Nothing here runs at install or load: a command's first run resolves and probes the executable,
# and the answer is kept for as long as the same file stays at the same path.

cli_cache <- new.env(parent = emptyenv())

# Commands the executable has and the native package does not: `mantra dsl` is a part of the
# command line that mantra-r is built without. tools/sync-upstream.R leaves them out of the catalog
# snapshot and writes them to one of their own, which R/dsl-run.R reads. An executable that has them
# is not a different one.
omitted_commands <- c("dsl build", "dsl builds", "dsl check", "dsl expand", "dsl export",
  "dsl extensions", "dsl fit", "dsl fmt", "dsl lock", "dsl reference", "dsl restore")

# Arguments of a shared command that mantra-r is built without, for the same reason.
omitted_arguments <- list(fit = c("build_record", "keep_source"))

# The arguments of a catalog entry that the functions are generated from.
shared_arguments <- function(entry) {
  Filter(function(arg) !arg$id %in% omitted_arguments[[entry$name]], entry$arguments)
}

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
  installed <- download_destination()
  if (file.exists(installed)) {
    return(list(path = normalizePath(installed), source = "mantra_download()"))
  }
  stop(cli_condition(
    "mantra_cli_missing",
    paste0(
      "the MANTRA command line (`", executable_name(), "`) was not found. `mantra_download()` ",
      "installs a released one. Or put yours on the PATH, or name the executable with ",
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

# A catalog snapshot by name: `commands`, or `dsl` for the commands mantra-r does not have.
snapshot_text <- function(name = "commands") {
  key <- paste0("snapshot_", name)
  if (is.null(cli_cache[[key]])) {
    path <- system.file("catalog", paste0(name, ".json.xz"), package = "mantralite", mustWork = TRUE)
    connection <- xzfile(path, "rb")
    on.exit(close(connection))
    lines <- readLines(connection, warn = FALSE, encoding = "UTF-8")
    cli_cache[[key]] <- paste(lines, collapse = "\n")
  }
  cli_cache[[key]]
}

# What a caller can pass to each command and what it gets back, as one string per command, and
# the global flags' under `(global flags)`: the parts of a catalog its `surface` digest reads.
catalog_signature <- function(catalog) {
  read <- c("id", "long", "positional", "required", "action", "min_values", "max_values",
    "value_type", "default_values", "possible_values")
  sign <- function(entry) {
    arguments <- vapply(shared_arguments(entry), function(arg) {
      as.character(jsonlite::toJSON(unname(arg[read]), auto_unbox = TRUE, null = "null"))
    }, "")
    paste(c(as.character(entry$interactive), as.character(entry$result), sort(arguments)),
      collapse = "\n")
  }
  entries <- c(catalog$commands, list(list(name = "(global flags)", arguments = catalog$global)))
  signature <- vapply(entries, sign, "")
  names(signature) <- vapply(entries, function(entry) entry$name, "")
  signature
}

# How an executable's catalog differs from the one the functions were generated from.
catalog_differences <- function(live, snapshot) {
  ours <- catalog_signature(snapshot)
  theirs <- catalog_signature(live)
  shared <- intersect(names(ours), names(theirs))
  list(
    only_in_cli = setdiff(names(theirs), c(names(ours), omitted_commands)),
    only_in_package = setdiff(names(ours), names(theirs)),
    changed = shared[ours[shared] != theirs[shared]]
  )
}

# Why a program did not run to its end, in the system's own words, or `NULL` if it did. `run` is the
# value of `processx::run()` or the error it raised.
start_problem <- function(run) {
  if (inherits(run, "error")) return(conditionMessage(run))
  if (identical(run$status, 0L)) return(NULL)
  if (isTRUE(run$timeout)) return("it did not answer in time")
  said <- trimws(strsplit(paste0(run$stderr, ""), "\n", fixed = TRUE)[[1]])
  said <- said[nzchar(said)]
  # The dynamic linker of Linux names every version of the C library that it does not find.
  glibc <- regmatches(said, regexpr("GLIBC_[0-9]+([.][0-9]+)+(?=' not found)", said, perl = TRUE))
  if (length(glibc)) {
    return(sprintf(
      "it needs version %s or later of the C library (glibc), which this Linux system does not have",
      max(numeric_version(sub("GLIBC_", "", glibc, fixed = TRUE)))
    ))
  }
  paste(c(sprintf("exit status %s", run$status), utils::head(said, 1L)), collapse = ": ")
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
  problem <- start_problem(run)
  if (!is.null(problem)) {
    what <- if (inherits(run, "error")) "could not be run:" else "it does not answer `mantra commands`:"
    return(list(compatible = FALSE, reason = paste(what, problem)))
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
    version = live$version, catalog_schema = live$schema_version, build = live$build,
    surface = live$surface,
    omitted = intersect(omitted_commands, vapply(live$commands, function(entry) entry$name, ""))
  )
  if (!identical(live$schema_version, snapshot$schema_version)) {
    facts$compatible <- FALSE
    facts$reason <- sprintf(
      "its command catalog is `%s`; this mantralite reads `%s`",
      live$schema_version, snapshot$schema_version
    )
    return(facts)
  }
  # A build that names no surface also writes no outcome record, which R/transport.R reads.
  if (is.null(live$surface)) {
    facts$compatible <- FALSE
    facts$reason <- sprintf(
      "this build of MANTRA %s names no command surface; mantralite needs a later one", live$version
    )
    return(facts)
  }
  facts$differences <- if (identical(live$surface, snapshot$surface)) {
    list(only_in_cli = character(), only_in_package = character(), changed = character())
  } else {
    catalog_differences(live, snapshot)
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
        "MANTRA %s at `%s` has other commands or arguments than this mantralite was generated ",
        "from (%s%s). Functions for the commands that differ may fail; see mantra_cli_info()."
      ),
      facts$version, facts$path, paste(shown, collapse = ", "),
      if (length(differing) > length(shown)) sprintf(", and %d more", length(differing) - length(shown)) else ""
    ), call. = FALSE)
  }
  facts$path
}

# A build on one line: its commit, the state of its sources, its features.
build_label <- function(build) {
  if (is.null(build)) return(NULL)
  paste(c(substr(build$commit, 1L, 12L), paste(build$tree, "tree"), unlist(build$features)),
    collapse = ", ")
}

#' The MANTRA command line this session runs
#'
#' `mantra_cli_info()` reports the executable every `mantra_*` command function would run and
#' whether this package can drive it. `mantra_cli_available()` is `TRUE` when it can, for
#' guarding examples and scripts.
#'
#' The executable is looked for in `options(mantralite.executable = )`, then the environment
#' variable `MANTRA_CLI`, then as `mantra` (`mantra.exe` on Windows) on the `PATH`, then where
#' [mantra_download()] installs it. A setting
#' that names a missing file is reported and nothing else is tried. An IDE started from a
#' desktop may have another `PATH` than a terminal: set the option in `.Rprofile` or the variable
#' in `.Renviron`. A path with spaces needs no quoting. On Windows write it with forward slashes
#' or doubled backslashes, such as `"C:/Program Files/MANTRA/mantra.exe"`.
#'
#' The executable is run once, as `mantra commands`, to read its build and command catalog.
#' The answer is kept until the file changes.
#'
#' @return `mantra_cli_info()` returns a list of class `mantra_cli_info`:
#'   - `available`: whether commands can run;
#'   - `path` and `source`: the executable and the setting that named it;
#'   - `version` and `catalog_schema`: what the executable reports;
#'   - `build`: the commit it was built from, whether its sources were that commit's own
#'     (`tree`), and its enabled `features`;
#'   - `surface`: the digest of its commands and their arguments. An executable with the digest
#'     this package was generated from takes every call the package makes;
#'   - `differences`: with another digest, the commands the executable has and this package does
#'     not (`only_in_cli`), the reverse (`only_in_package`), and the commands whose arguments,
#'     their types, defaults or accepted values, or result kind differ (`changed`);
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
      build = facts$build, surface = facts$surface,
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
  if (!is.null(x$build)) cat("  build:     ", build_label(x$build), "\n")
  if (!is.null(x$reason)) cat("  reason:    ", x$reason, "\n")
  for (kind in names(x$differences)) {
    names <- x$differences[[kind]]
    if (length(names)) {
      label <- c(
        only_in_cli = "commands without a function",
        only_in_package = "functions without a command",
        changed = "commands with other arguments"
      )[[kind]]
      cat(sprintf("  %s: %s\n", label, paste(names, collapse = ", ")))
    }
  }
  invisible(x)
}
