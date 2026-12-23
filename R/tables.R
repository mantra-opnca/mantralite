# Result tables: a fit's or an uncertainty report's parameters as a data frame, and as a
# formatted flextable. Nothing is estimated here: every number is one the report holds.

#' Parameter estimates of a MANTRA result, as a data frame
#'
#' One row per estimated parameter of a fit (`mantra_fit()`, `mantra_fit_pipeline()`), a
#' parameter-uncertainty report (`mantra_uncertainty()`) or a SIR report (`mantra_sir()`): the
#' fixed effects, the residual scales and the random-effect variances and covariances, on their
#' natural scale. Every value is read from the report; nothing is computed.
#'
#' A fit whose uncertainty step did not run or was not asked for gives its estimates alone, with
#' `se` and `rse_percent` missing. The relative standard error is given where the report gives
#' it: MANTRA omits it for a quantity that is not on a ratio scale, such as a covariance.
#'
#' @param x A `mantra_result`, such as the value of `mantra_fit()` or
#'   `mantra_read_result()`.
#' @param ... Unused.
#' @return A data frame of class `mantra_parameters` with columns
#'   - `parameter`: the parameter's name in the report;
#'   - `kind`: `fixed_positive`, `residual_scale`, `omega_variance`, `omega_covariance`, ...;
#'   - `unit`: the unit the model declares, or `NA`;
#'   - `estimate`, `se`: the estimate and its standard error on the natural scale;
#'   - `rse_percent`: the relative standard error the report gives, or `NA`;
#'   - `lower`, `upper`: the outermost quantiles of the report's draws, when it has draws;
#'   - `shrinkage_percent`: for a random-effect variance of a fit, the standard-deviation
#'     shrinkage of its random effect.
#'
#'   The attribute `interval` holds the two quantile probabilities, and `source` what the
#'   table was read from.
#' @examples
#' fit <- mantra_read_result(
#'   system.file("extdata", "simple.fit.json", package = "mantralite"), "fit"
#' )
#' mantra_parameters(fit)
#' @export
mantra_parameters <- function(x, ...) UseMethod("mantra_parameters")

#' @export
mantra_parameters.default <- function(x, ...) {
  stop("`mantra_parameters()` reads a MANTRA fit, uncertainty or SIR result", call. = FALSE)
}

or_na <- function(value, na = NA_real_) if (is.null(value)) na else value

# The parameter-uncertainty report a result is or holds.
uncertainty_report <- function(x) {
  if (!is.null(x[["parameter_summaries"]])) {
    return(x)
  }
  inner <- x[["uncertainty"]]
  if (is.list(inner) && !is.null(inner[["parameter_summaries"]])) inner else NULL
}

# Rows of a fitted model with no uncertainty: its parameters and its random-effect blocks.
model_rows <- function(model) {
  rows <- lapply(model$parameters, function(parameter) {
    data.frame(
      parameter = parameter$id, kind = or_na(parameter$role, NA_character_),
      estimate = or_na(parameter$value), stringsAsFactors = FALSE
    )
  })
  for (block in model$random_effects) {
    effects <- unlist(block$effects)
    for (row in seq_along(effects)) {
      for (column in seq_len(row)) {
        diagonal <- row == column
        rows[[length(rows) + 1L]] <- data.frame(
          parameter = if (diagonal) {
            sprintf("omega_variance[%s]", effects[[row]])
          } else {
            sprintf("omega_covariance[%s,%s]", effects[[row]], effects[[column]])
          },
          kind = if (diagonal) "omega_variance" else "omega_covariance",
          estimate = or_na(block$covariance[[row]][[column]]), stringsAsFactors = FALSE
        )
      }
    }
  }
  table <- do.call(rbind, rows)
  table$se <- NA_real_
  table$rse_percent <- NA_real_
  table$lower <- NA_real_
  table$upper <- NA_real_
  table
}

uncertainty_rows <- function(report) {
  interval <- NULL
  rows <- lapply(report$parameter_summaries, function(summary) {
    natural <- summary$natural
    lower <- NA_real_
    upper <- NA_real_
    if (length(natural$quantiles) >= 2L) {
      probabilities <- vapply(natural$quantiles, function(q) q$probability, numeric(1))
      values <- vapply(natural$quantiles, function(q) or_na(q$value), numeric(1))
      lower <- values[[which.min(probabilities)]]
      upper <- values[[which.max(probabilities)]]
      interval <<- range(probabilities)
    }
    data.frame(
      parameter = summary$descriptor$parameter,
      kind = or_na(summary$descriptor$kind, NA_character_),
      estimate = or_na(natural$estimate),
      se = or_na(natural$standard_deviation),
      rse_percent = or_na(summary$relative_standard_error_percent),
      lower = lower, upper = upper, stringsAsFactors = FALSE
    )
  })
  structure(do.call(rbind, rows), interval = interval)
}

#' @export
mantra_parameters.mantra_result <- function(x, ...) {
  report <- uncertainty_report(x)
  model <- x[["model"]]
  if (!is.null(report)) {
    table <- uncertainty_rows(report)
  } else if (is.list(model) && !is.null(model$parameters)) {
    table <- model_rows(model)
  } else {
    stop("this result has no parameter estimates: it is not a fit, uncertainty or SIR result",
      call. = FALSE)
  }
  interval <- attr(table, "interval")

  units <- character()
  if (is.list(model)) {
    for (parameter in model$parameters) {
      units[[parameter$id]] <- or_na(parameter$unit$symbol, NA_character_)
    }
  }
  table$unit <- unname(units[table$parameter])
  table$unit[is.na(match(table$parameter, names(units)))] <- NA_character_

  # A random-effect variance of a fit beside its random effect's shrinkage.
  table$shrinkage_percent <- NA_real_
  for (entry in x[["diagnostics"]][["eta_shrinkage"]]) {
    row <- match(sprintf("omega_variance[%s]", entry$name), table$parameter)
    if (!is.na(row)) table$shrinkage_percent[[row]] <- or_na(entry$sd_shrinkage_percent)
  }

  table <- table[c("parameter", "kind", "unit", "estimate", "se", "rse_percent", "lower",
    "upper", "shrinkage_percent")]
  rownames(table) <- NULL
  structure(
    table,
    class = c("mantra_parameters", "data.frame"),
    interval = interval,
    source = or_na(attr(x, "command"), NA_character_),
    objective = if (is.numeric(x[["objective"]])) x[["objective"]] else NULL
  )
}

#' @export
print.mantra_parameters <- function(x, ...) {
  shown <- as.data.frame(x)
  empty <- vapply(shown, function(column) all(is.na(column)), logical(1))
  print(shown[!empty], ...)
  invisible(x)
}

kind_labels <- c(
  structural = "Fixed effect", fixed_positive = "Fixed effect", fixed_real = "Fixed effect",
  fixed_bounded = "Fixed effect", fixed_unit_interval = "Fixed effect",
  residual_scale = "Residual error", residual = "Residual error",
  omega_variance = "Random-effect variance", omega_covariance = "Random-effect covariance"
)

# Significant digits, without scientific notation for the magnitudes a parameter table holds.
format_significant <- function(values, digits) {
  vapply(values, function(value) {
    if (is.na(value)) return("")
    rounded <- signif(value, digits)
    if (rounded != 0 && (abs(rounded) >= 1e6 || abs(rounded) < 1e-4)) {
      return(format(rounded, scientific = TRUE, digits = digits))
    }
    decimals <- if (rounded == 0) 0 else max(0, digits - 1L - floor(log10(abs(rounded))))
    formatC(rounded, format = "f", digits = decimals)
  }, "")
}

require_flextable <- function() {
  if (!requireNamespace("flextable", quietly = TRUE)) {
    stop("`mantra_table()` needs the flextable package: install.packages(\"flextable\")",
      call. = FALSE)
  }
}

#' A MANTRA result as a formatted table
#'
#' Formats a result as a [flextable::flextable()], for a report or a slide. For a fit, an
#' uncertainty report or a SIR report the table is the parameter table of
#' [mantra_parameters()]: parameters grouped by kind, the estimate, its standard error, the
#' relative standard error, the interval of the report's draws and, for a fit, shrinkage. A
#' random effect's variance or covariance is named by its random effects. A
#' result that is an array of records (such as `mantra_simulate()`'s predictions) and any data
#' frame are formatted column by column.
#'
#' Formatting only: the numbers are the report's, rounded to `digits` significant digits for
#' display. Columns with no value are left out.
#'
#' The flextable package must be installed.
#'
#' @param x A `mantra_result`, a `mantra_parameters` data frame, or a data frame.
#' @param digits Significant digits shown.
#' @param labels A named character vector of display names by parameter (for a parameter table)
#'   or by column (otherwise), such as `c(CL = "Clearance")`.
#' @param caption A caption, or `NULL` for none.
#' @param footnotes Whether to say below a parameter table what its columns are.
#' @param ... Passed to the method for the table `x` becomes.
#' @return A `flextable`.
#' @examplesIf requireNamespace("flextable", quietly = TRUE)
#' fit <- mantra_read_result(
#'   system.file("extdata", "simple.fit.json", package = "mantralite"), "fit"
#' )
#' mantra_table(fit, labels = c(CL = "Clearance", V = "Volume"))
#' @export
mantra_table <- function(x, ...) UseMethod("mantra_table")

#' @export
mantra_table.default <- function(x, ...) {
  stop("`mantra_table()` formats a MANTRA result or a data frame", call. = FALSE)
}

#' @rdname mantra_table
#' @export
mantra_table.mantra_result <- function(x, ...) {
  has_parameters <- !is.null(uncertainty_report(x)) ||
    (is.list(x[["model"]]) && !is.null(x[["model"]]$parameters))
  if (has_parameters) {
    return(mantra_table(mantra_parameters(x), ...))
  }
  mantra_table(as.data.frame(x), ...)
}

#' @rdname mantra_table
#' @export
mantra_table.mantra_parameters <- function(x, digits = 3, labels = NULL, caption = NULL,
                                           footnotes = TRUE, ...) {
  require_flextable()
  interval <- attr(x, "interval")
  group <- unname(kind_labels[x$kind])
  group[is.na(group)] <- x$kind[is.na(group)]
  # A random effect's variance or covariance is named by its effects, under its group.
  name <- sub("^omega_(variance|covariance)\\[(.*)\\]$", "\\2", x$parameter)
  name <- gsub(",", ", ", name, fixed = TRUE)
  if (!is.null(labels)) {
    renamed <- match(x$parameter, names(labels))
    name[!is.na(renamed)] <- unname(labels)[renamed[!is.na(renamed)]]
  }
  if (!is.null(labels)) {
    renamed <- match(name, names(labels))
    name[!is.na(renamed)] <- unname(labels)[renamed[!is.na(renamed)]]
  }
  has_interval <- !is.na(x$lower) & !is.na(x$upper)
  body <- data.frame(
    group = group,
    parameter = name,
    unit = ifelse(is.na(x$unit), "", x$unit),
    estimate = format_significant(x$estimate, digits),
    se = format_significant(x$se, digits),
    rse = format_significant(x$rse_percent, digits),
    interval = ifelse(
      has_interval,
      paste0(format_significant(x$lower, digits), ", ", format_significant(x$upper, digits)),
      ""
    ),
    shrinkage = format_significant(x$shrinkage_percent, digits),
    stringsAsFactors = FALSE
  )
  header <- c(
    group = "", parameter = "Parameter", unit = "Unit", estimate = "Estimate", se = "SE",
    rse = "RSE (%)",
    interval = if (is.null(interval)) {
      "Interval"
    } else {
      sprintf("%s%% interval", format(100 * (interval[[2]] - interval[[1]])))
    },
    shrinkage = "Shrinkage (%)"
  )
  # Groups together, in the order each first appears; rows keep the report's order within one.
  body <- body[order(match(body$group, unique(body$group))), , drop = FALSE]
  rownames(body) <- NULL
  keep <- vapply(body, function(column) any(nzchar(column)), logical(1))
  keep[c("parameter", "estimate")] <- TRUE
  body <- body[keep]
  table <- flextable::flextable(body)
  table <- flextable::set_header_labels(table, values = as.list(header[names(body)]))
  if ("group" %in% names(body)) {
    table <- flextable::merge_v(table, j = "group")
    table <- flextable::valign(table, j = "group", valign = "top")
  }
  numeric_columns <- intersect(c("estimate", "se", "rse", "interval", "shrinkage"), names(body))
  table <- flextable::align(table, j = numeric_columns, align = "right", part = "all")
  if (isTRUE(footnotes)) {
    notes <- "Estimates are on each parameter's natural scale."
    if ("se" %in% names(body)) {
      notes <- c(notes, paste(
        "SE: standard error. RSE: relative standard error, given where MANTRA reports it",
        "(not for a covariance)."
      ))
    }
    if ("interval" %in% names(body) && !is.null(interval)) {
      notes <- c(notes, sprintf(
        "Interval: the %s and %s quantiles of the report's draws.",
        format(interval[[1]]), format(interval[[2]])
      ))
    }
    if ("shrinkage" %in% names(body)) {
      notes <- c(notes, "Shrinkage: standard-deviation shrinkage of the random effect.")
    }
    table <- flextable::add_footer_lines(table, values = notes)
  }
  if (!is.null(caption)) table <- flextable::set_caption(table, caption = caption)
  flextable::autofit(flextable::theme_booktabs(table))
}

#' @rdname mantra_table
#' @export
mantra_table.data.frame <- function(x, digits = 3, labels = NULL, caption = NULL, ...) {
  require_flextable()
  body <- as.data.frame(x, stringsAsFactors = FALSE)
  numeric_columns <- names(body)[vapply(body, is.double, logical(1))]
  for (column in names(body)) {
    if (is.list(body[[column]])) {
      body[[column]] <- vapply(body[[column]], function(cell) {
        paste(format(unlist(cell)), collapse = ", ")
      }, "")
    }
  }
  for (column in numeric_columns) body[[column]] <- format_significant(body[[column]], digits)
  table <- flextable::flextable(body)
  if (!is.null(labels)) {
    labels <- labels[intersect(names(labels), names(body))]
    table <- flextable::set_header_labels(table, values = as.list(labels))
  }
  if (length(numeric_columns)) {
    table <- flextable::align(table, j = numeric_columns, align = "right", part = "all")
  }
  if (!is.null(caption)) table <- flextable::set_caption(table, caption = caption)
  flextable::autofit(flextable::theme_booktabs(table))
}
