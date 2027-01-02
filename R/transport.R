# The transport: one `mantra` process per command. The R code copied from the native package
# (R/invoke.R) calls `rust_run()` and `rust_command_spec()`, which there enter the command line's
# library in process. Here they keep their names and their answers and run the installed
# executable, so everything above them is the same code in both packages.

# The catalog the command functions were generated from. An installed executable's own catalog
# is compared with it when the executable is probed (R/executable.R).
rust_command_spec <- function() snapshot_text()

# The environment of a `mantra` process. A language binding keeps no status snapshot unless
# asked (the binary alone keeps one by default, in a directory under the temporary folder), as
# the native package does not. `...` names further variables for this one process.
child_environment <- function(...) {
  environment <- c("current", ...)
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

# What a finished process means, from the record it wrote (`MANTRA_OUTCOME`, a
# `mantra.command-outcome/v1alpha1` document). Its stderr is not read. A process that left no
# record was ended from outside.
#
# Returns `status` as the in-process library gives it: `error`, `failure` (the command ran and
# exits with status 1, such as a bundle that does not verify) or `success`; the `warnings`; and
# the `error` message, its causes on one line; and `device`, what a device computed of the run,
# when one was asked for and opened.
read_outcome <- function(path, exit_status) {
  if (!file.exists(path)) {
    how <- if (is.na(exit_status)) {
      "ended without an exit status"
    } else if (exit_status < 0L) {
      sprintf("was ended by signal %d", -exit_status)
    } else {
      sprintf("ended with status %d", exit_status)
    }
    return(list(status = "error", warnings = list(),
      error = paste("the mantra process", how, "and left no record of its outcome")))
  }
  record <- jsonlite::fromJSON(read_text(path), simplifyVector = FALSE)
  if (identical(record$status, "error")) {
    return(list(status = "error", warnings = record$warnings,
      error = paste(unlist(record$error), collapse = ": ")))
  }
  list(status = if (identical(exit_status, 0L)) "success" else "failure",
    warnings = record$warnings, error = NULL, device = record$device)
}

# What a device computed, on one line: how many of the items, and why the others were not.
device_line <- function(device) {
  if (is.null(device)) return(NULL)
  host <- unlist(device$items_on_host)
  line <- sprintf("%s, %d of %d items", device$name, device$items_on_device,
    device$items_on_device + sum(host))
  if (length(host)) {
    line <- paste0(line, "; on the host: ", paste0(host, " (", names(host), ")", collapse = ", "))
  }
  line
}

# The command an argument line runs: the first word after the global flags.
command_word <- function(argv) {
  alone <- c("-q", "--quiet", "-v", "--verbose")
  at <- 1L
  while (at <= length(argv) && startsWith(argv[[at]], "-")) at <- at + if (argv[[at]] %in% alone) 1L else 2L
  if (at <= length(argv)) argv[[at]] else ""
}

# The commands that take over a terminal, which the catalog marks.
interactive_commands <- function() {
  catalog <- jsonlite::fromJSON(snapshot_text(), simplifyVector = FALSE)
  vapply(Filter(function(entry) isTRUE(entry$interactive), catalog$commands), function(entry) entry$name, "")
}

# Runs `args` (`mantra` first) with the installed executable and returns, as JSON, the outcome,
# what was printed, the warnings and the error message. `progress`, when a function, receives
# each `mantra.progress-event/v1alpha1` line of a run that asked for status.
#
# `version` and `call` name this frontend in a run bundle (`MANTRA_FRONTEND`). `input` is text for
# the command's standard input, `directory` the one it runs in, and `notes` asks for what it said on
# standard error: R/dsl-run.R gives them.
rust_run <- function(args, version, call, progress = NULL, input = NULL, directory = NULL, notes = FALSE) {
  argv <- args[-1]
  # As the native package does: R has no terminal to give one.
  if (command_word(argv) %in% interactive_commands()) {
    return(as.character(jsonlite::toJSON(list(status = "error", stdout = list(), warnings = list(),
      error = sprintf("`mantra %s` is interactive: run it in a terminal", command_word(argv))),
      auto_unbox = TRUE, null = "null")))
  }
  executable <- cli_executable()
  scratch <- tempfile("mantralite-run-")
  dir.create(scratch)
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  stdout_path <- file.path(scratch, "stdout")
  stderr_path <- file.path(scratch, "stderr")
  outcome_path <- file.path(scratch, "outcome.json")
  frontend <- jsonlite::toJSON(
    list(name = "mantralite", version = version, call = call), auto_unbox = TRUE
  )

  # Status lines go to a file R reads while the command works; never to the result's stream.
  progress_path <- NULL
  if (is.function(progress)) {
    progress_path <- file.path(scratch, "progress.jsonl")
    argv <- c("--progress-format", "jsonl", "--progress-file", progress_path, argv)
  }
  input_path <- NULL
  if (!is.null(input)) {
    input_path <- file.path(scratch, "stdin")
    writeBin(charToRaw(enc2utf8(input)), input_path)
  }
  process <- tryCatch(
    processx::process$new(
      executable, argv,
      stdin = input_path, stdout = stdout_path, stderr = stderr_path, wd = directory,
      env = child_environment(MANTRA_OUTCOME = outcome_path, MANTRA_FRONTEND = as.character(frontend)),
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
    for (line in sub("\r$", "", new$lines)) {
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

  outcome <- read_outcome(outcome_path, process$get_exit_status())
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
  said <- if (isTRUE(notes) && file.exists(stderr_path) && file.size(stderr_path) > 0) read_text(stderr_path)
  as.character(jsonlite::toJSON(
    list(
      status = outcome$status,
      stdout = if (is.null(stdout)) list() else list(stdout),
      warnings = as.list(outcome$warnings),
      error = outcome$error,
      device = outcome$device,
      notes = said
    )[c(rep(TRUE, 5L), !is.null(said))],
    auto_unbox = TRUE, null = "null", digits = NA
  ))
}
