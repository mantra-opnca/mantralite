# Copied from mantra-r `R/progress.R` by tools/sync-upstream.R; do not edit. Change it in mantra-r
# and run `just sync`. `tools/UPSTREAM` names the commit.

# Live status of a long command (issue #76). The CLI decides what to say and when: it rate-limits
# and coalesces its status and sends `mantra.progress-event/v1alpha1` JSON lines, which arrive here
# on R's own thread while the command runs. This file only draws them, with cli.

# The CLI's global flags that are status presentation, not solver settings.
progress_flags <- c(
  "progress", "verbosity", "quiet", "verbose", "progress_interval", "progress_format",
  "progress_destination", "progress_file", "color"
)

#' Live status of a long command
#'
#' Settings for the `progress` argument of every `mantra_*` command function, or for
#' `options(mantra.progress = )`. Status is presentation only: a result, a report and a run bundle
#' are the same with it on or off. In an interactive session it is drawn with cli by default; in
#' `Rscript` and other non-interactive sessions it is off unless asked for.
#'
#' @param show `TRUE` to draw status, `FALSE` for none, `NULL` (default) for `interactive()`.
#' @param verbosity `"quiet"`, `"normal"` (the CLI's default) or `"verbose"`: execution choices,
#'   every outer-iteration summary (still rate limited) and the artifacts written.
#' @param interval Least time between two periodic snapshots, such as `"500ms"` or `"2s"` (the
#'   CLI's default), from 250ms to 60s.
#' @param file A path to write the CLI's `mantra.progress-event/v1alpha1` JSON lines to instead,
#'   for monitoring from another program; nothing is drawn.
#' @param on_event A function given each event as a list, in place of the cli drawing.
#' @return A `mantra_progress` list.
#' @examples
#' # Draw every outer iteration of long fits for the rest of the session:
#' # options(mantra.progress = mantra_progress(verbosity = "verbose"))
#' @export
mantra_progress <- function(show = NULL, verbosity = NULL, interval = NULL, file = NULL,
                            on_event = NULL) {
  if (!is.null(show) && !(is.logical(show) && length(show) == 1L && !is.na(show))) {
    stop("`show` must be TRUE, FALSE or NULL", call. = FALSE)
  }
  if (!is.null(verbosity)) verbosity <- match.arg(verbosity, c("quiet", "normal", "verbose"))
  if (!is.null(on_event) && !is.function(on_event)) {
    stop("`on_event` must be a function", call. = FALSE)
  }
  structure(
    list(show = show, verbosity = verbosity, interval = interval, file = file, on_event = on_event),
    class = "mantra_progress"
  )
}

# The status flags and the callback of one run: `NULL` settings are `getOption("mantra.progress")`,
# and a logical is `mantra_progress(show = )`.
progress_plan <- function(progress) {
  if (is.null(progress)) progress <- getOption("mantra.progress", mantra_progress())
  if (is.logical(progress)) progress <- mantra_progress(show = progress)
  if (!inherits(progress, "mantra_progress")) {
    stop("`progress` must come from mantra_progress(), or be TRUE or FALSE", call. = FALSE)
  }
  show <- if (is.null(progress$show)) interactive() else progress$show
  values <- list(verbosity = progress$verbosity, progress_interval = progress$interval)
  callback <- NULL
  if (!is.null(progress$file)) {
    values$progress <- "on"
    values$progress_file <- progress$file
    values$progress_format <- "jsonl"
  } else if (show) {
    values$progress <- "on"
    handler <- if (is.null(progress$on_event)) progress_renderer() else progress$on_event
    callback <- function(line) handler(jsonlite::fromJSON(line, simplifyVector = FALSE))
  } else if (!is.null(progress$show)) {
    values$progress <- "off"
  }
  # Without status, a verbosity or interval says nothing; it is not passed.
  if (is.null(values$progress) || identical(values$progress, "off")) {
    values$verbosity <- NULL
    values$progress_interval <- NULL
  }
  list(values = values[!vapply(values, is.null, logical(1))], callback = callback)
}

or_default <- function(value, default) if (is.null(value)) default else value

seconds <- function(milliseconds) sprintf("%.1fs", or_default(milliseconds, 0) / 1000)

number <- function(value) format(signif(value, 6), scientific = abs(value) >= 1e6 || (abs(value) < 1e-3 && value != 0))

# A function drawing one run's events with cli: phases as alerts, counts as a progress bar, an
# optimizer's iterations as a status line, and the end as a success, partial or failure alert.
progress_renderer <- function() {
  state <- new.env(parent = emptyenv())
  state$envir <- new.env()
  state$bar <- NULL
  state$key <- NULL
  close_bar <- function() {
    if (!is.null(state$bar)) {
      cli::cli_progress_done(id = state$bar, .envir = state$envir)
      state$bar <- NULL
      state$key <- NULL
    }
  }
  bar <- function(key, name, total) {
    if (!identical(state$key, key)) {
      close_bar()
      # The CLI already waits before its first snapshot; cli need not wait again.
      old <- options(cli.progress_show_after = 0)
      on.exit(options(old), add = TRUE)
      format <- if (is.na(total)) {
        "{cli::pb_spin} {cli::pb_name} {cli::pb_current} {cli::pb_status}"
      } else {
        "{cli::pb_name} {cli::pb_bar} {cli::pb_current}/{cli::pb_total} {cli::pb_status}"
      }
      state$bar <- cli::cli_progress_bar(
        name = name, total = total, format = format, clear = TRUE,
        .auto_close = FALSE, .envir = state$envir
      )
      state$key <- key
    }
    state$bar
  }
  function(event) {
    command <- event$command
    phase <- or_default(event$phase, command)
    switch(event$event,
      run_started = cli::cli_alert_info("Running {.code mantra {command}}"),
      phase_started = {
        close_bar()
        kind <- event$information_kind
        if (is.null(kind)) cli::cli_alert("{phase}") else cli::cli_alert("{phase} ({.val {kind}})")
      },
      phase_completed = {
        close_bar()
        elapsed <- or_default(event$message, "")
        cli::cli_alert_success("{phase} {.timestamp {elapsed}}")
      },
      progress = {
        unit <- or_default(event$unit, "")
        total <- or_default(event$total, NA)
        id <- bar(paste(phase, unit), sprintf("%s (%s)", phase, gsub("_", " ", unit)), total)
        cli::cli_progress_update(id = id, set = event$completed, force = TRUE, .envir = state$envir)
      },
      fit_iteration = {
        metrics <- or_default(event$metrics, list())
        parts <- character()
        for (name in c("objective", "gradient_norm", "step")) {
          if (!is.null(metrics[[name]])) {
            parts <- c(parts, sprintf("%s %s", sub("_norm", "", name), number(metrics[[name]])))
          }
        }
        if (!is.null(event$rejection)) parts <- c(parts, sprintf("rejected: %s", event$rejection))
        id <- bar(paste(phase, event$unit), sprintf("%s %s", phase, gsub("_", " ", event$unit)), NA)
        cli::cli_progress_update(
          id = id, set = event$completed, status = paste(parts, collapse = ", "),
          force = TRUE, .envir = state$envir
        )
      },
      warning_summary = {
        close_bar()
        warnings <- or_default(event$counts$warnings, 0)
        cli::cli_alert_warning("{warnings} warning{?s}; R raises {?it/them} when the command returns")
      },
      artifact_written = {
        path <- event$path
        cli::cli_alert_info("Wrote {.file {path}}")
      },
      run_completed = {
        close_bar()
        elapsed <- seconds(event$elapsed_ms)
        cli::cli_alert_success("{.code mantra {command}} completed in {elapsed}")
      },
      run_partial = {
        close_bar()
        elapsed <- seconds(event$elapsed_ms)
        counts <- or_default(event$counts, list())
        failures <- paste(
          vapply(names(counts), function(kind) sprintf("%s %s", counts[[kind]], gsub("_", " ", kind)), ""),
          collapse = ", "
        )
        cli::cli_alert_warning(
          "{.code mantra {command}} finished with captured failures in {elapsed}: {failures}"
        )
      },
      run_failed = {
        close_bar()
        message <- or_default(event$message, "")
        cli::cli_alert_danger("{.code mantra {command}} failed: {message}")
      },
      invisible(NULL)
    )
    invisible(NULL)
  }
}
