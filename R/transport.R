# The transport: one `mantra` process per command. The R code copied from the native package
# (R/invoke.R) calls `rust_run()` and `rust_command_spec()`, which there enter the command line's
# library in process. Here they keep their names and their answers and run the installed
# executable, so everything above them is the same code in both packages.

# The catalog the command functions were generated from. An installed executable's own catalog
# is compared with it when the executable is probed (R/executable.R).
rust_command_spec <- function() snapshot_text()

# The environment of a `mantra` process. A language binding keeps no status snapshot unless
# asked (the binary alone keeps one by default, in a directory under the temporary folder), as
# the native package does not.
child_environment <- function() {
  environment <- "current"
  if (!nzchar(Sys.getenv("MANTRA_STATUS_SNAPSHOT"))) {
    environment <- c(environment, MANTRA_STATUS_SNAPSHOT = "off")
  }
  environment
}

# How long R waits between looks at a running command, in milliseconds.
poll_interval <- 100L

# New complete lines of a growing file, from a byte offset. Returns the lines and the offset
# after the last newline read, so a line still being written is left for the next look.
read_new_lines <- function(path, offset) {
  size <- file.size(path)
  if (is.na(size) || size <= offset) {
    return(list(lines = character(), offset = offset))
  }
  connection <- file(path, "rb")
  on.exit(close(connection))
  seek(connection, offset)
  bytes <- readBin(connection, "raw", size - offset)
  ends <- which(bytes == as.raw(10L))
  if (!length(ends)) {
    return(list(lines = character(), offset = offset))
  }
  last <- ends[[length(ends)]]
  text <- rawToChar(bytes[seq_len(last - 1L)])
  Encoding(text) <- "UTF-8"
  list(lines = strsplit(text, "\n", fixed = TRUE)[[1]], offset = offset + last)
}

# A captured stream's lines, without the carriage returns of a Windows build.
stream_lines <- function(path) {
  if (!file.exists(path) || file.size(path) == 0) {
    return(character())
  }
  sub("\r$", "", strsplit(read_text(path), "\n", fixed = TRUE)[[1]])
}

# What a finished process means. The binary gives a failure report (a command that ran and
# reports that its subject failed, such as a bundle that does not verify) and a hard error the
# same exit status 1, so the two are told apart by the error chain the binary prints for a hard
# error. This function is the only place that reads it.
#
# Returns `status` (`success`, `failure` or `error`), the `warnings` the command gave and the
# `error` message, written as the in-process library renders it: the chain on one line.
classify_outcome <- function(exit_status, stderr) {
  warning_at <- grepl("^warning: ", stderr)
  warnings <- sub("^warning: ", "", stderr[warning_at])
  rest <- stderr[!warning_at]
  if (identical(exit_status, 0L)) {
    return(list(status = "success", warnings = warnings, error = NULL))
  }
  start <- grep("^Error: ", rest)
  if (length(start)) {
    chain <- rest[seq(start[[1]], length(rest))]
    message <- sub("^Error: ", "", chain[[1]])
    caused <- grep("^Caused by:", chain)
    if (length(caused)) {
      causes <- chain[seq(caused[[1]] + 1L, length(chain))]
      causes <- sub("^\\s+([0-9]+: )?", "", causes[nzchar(trimws(causes))])
      message <- paste(c(message, causes), collapse = ": ")
    } else if (length(chain) > 1L) {
      message <- paste(c(message, chain[-1][nzchar(chain[-1])]), collapse = "\n")
    }
    return(list(status = "error", warnings = warnings, error = message))
  }
  # The argument parser's own refusal: exit status 2 and its rendering.
  if (identical(exit_status, 1L) && !any(grepl("^error: ", rest))) {
    return(list(status = "failure", warnings = warnings, error = NULL))
  }
  message <- paste(rest, collapse = "\n")
  if (!nzchar(message)) {
    message <- if (is.na(exit_status)) {
      "the mantra process ended without an exit status"
    } else {
      sprintf("the mantra process ended with status %d", exit_status)
    }
  }
  list(status = "error", warnings = warnings, error = message)
}

# Runs `args` (`mantra` first) with the installed executable and returns, as JSON, the outcome,
# what was printed, the warnings and the error message. `progress`, when a function, receives
# each `mantra.progress-event/v1alpha1` line of a run that asked for status.
#
# `version` and `call` name this frontend in a run bundle when the command line runs in process.
# The executable has no way to take them yet, so a bundle written here records its arguments and
# no frontend.
# `mantra project new-step NAME [ARGS]...` takes everything after NAME as the step's own
# arguments, and mantra_run() writes the global flags (`--progress`, the solver settings) last:
# given step arguments, MANTRA reads the global flags as more of them and refuses the step.
# The global flags the call ends with are moved to the front, where they mean the same.
globals_first <- function(argv) {
  if (length(argv) < 3L || !identical(argv[1:2], c("project", "new-step"))) return(argv)
  globals <- mantra_command_spec()$global
  takes_value <- vapply(globals, function(arg) !identical(arg$action, "set_true"), logical(1))
  names(takes_value) <- paste0("--", vapply(globals, function(arg) arg$long, ""))
  end <- length(argv)
  repeat {
    if (end >= 1L && isFALSE(unname(takes_value[argv[end]]))) {
      end <- end - 1L
    } else if (end >= 2L && isTRUE(unname(takes_value[argv[end - 1L]]))) {
      end <- end - 2L
    } else {
      break
    }
  }
  if (end == length(argv)) return(argv)
  c(argv[seq(end + 1L, length(argv))], argv[seq_len(end)])
}

rust_run <- function(args, version, call, progress = NULL) {
  executable <- cli_executable()
  argv <- globals_first(args[-1])
  scratch <- tempfile("mantralite-run-")
  dir.create(scratch)
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  stdout_path <- file.path(scratch, "stdout")
  stderr_path <- file.path(scratch, "stderr")

  # Status lines go to a file R reads while the command works; never to the result's stream.
  progress_path <- NULL
  if (is.function(progress)) {
    progress_path <- file.path(scratch, "progress.jsonl")
    argv <- c("--progress-format", "jsonl", "--progress-file", progress_path, argv)
  }
  process <- tryCatch(
    processx::process$new(
      executable, argv,
      stdout = stdout_path, stderr = stderr_path, env = child_environment(),
      cleanup = TRUE, cleanup_tree = FALSE, windows_hide_window = TRUE
    ),
    error = function(error) {
      stop(cli_condition(
        "mantra_launch_error",
        sprintf("`%s` could not be started: %s", executable, conditionMessage(error))
      ))
    }
  )
  # An interrupt or an error in R ends the command. A job's supervisor is its own detached
  # process and outlives the `mantra job submit` that started it, so only this child is ended
  # there; any other command's children end with it.
  detached <- identical(args[-1][1], "job")
  on.exit({
    if (process$is_alive()) {
      if (detached) process$kill() else process$kill_tree()
      process$wait(2000)
    }
  }, add = TRUE, after = FALSE)

  offset <- 0
  deliver <- function() {
    if (is.null(progress_path) || is.null(progress)) return(invisible())
    new <- read_new_lines(progress_path, offset)
    offset <<- new$offset
    for (line in new$lines) {
      if (!nzchar(line)) next
      # A callback that fails stops receiving; the command goes on.
      ok <- tryCatch({
        progress(line)
        TRUE
      }, error = function(error) FALSE)
      if (!ok) {
        progress <<- NULL
        break
      }
    }
  }
  while (process$is_alive()) {
    process$wait(poll_interval)
    deliver()
  }
  deliver()

  exit_status <- process$get_exit_status()
  outcome <- classify_outcome(exit_status, stream_lines(stderr_path))
  stdout <- if (file.exists(stdout_path) && file.size(stdout_path) > 0) {
    sub("\r?\n$", "", read_text(stdout_path))
  } else {
    NULL
  }
  # `--help` is an answer on stdout from the binary and the parser's "error" in process, where
  # `mantra_cli_help()` reads it.
  if ("--help" %in% argv && identical(outcome$status, "success")) {
    outcome$error <- stdout
  }
  as.character(jsonlite::toJSON(
    list(
      status = outcome$status,
      stdout = if (is.null(stdout)) list() else list(stdout),
      warnings = as.list(outcome$warnings),
      error = outcome$error
    ),
    auto_unbox = TRUE, null = "null"
  ))
}
