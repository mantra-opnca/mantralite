# Figures written and edited in R (`mantra.plot-spec/v1alpha2`, issue #32). A `mantra_figure` is the
# document as nested lists, what it was started from, and the edits made since, each as the call
# that made it. A field no function here writes (a scene, a frame axis, a vector's semantics, an
# extension) is carried as it came. Nothing here runs MANTRA: R/figure-check.R does.
#
# A table's cells are one atomic vector per column, so a dense table costs no more than its data.
# An axis, a colour scale or a facet may be partly said: `finish_figure()` fills in the rest from
# the columns that are mapped.

figure_schema <- "mantra.plot-spec/v1alpha2"

figure_roles <- c("observed", "predicted", "population_predicted", "censored", "excluded", "missing", "aggregate", "dose",
  "reset", "event", "covariate_measurement", "iteration", "rejected_iteration", "failed", "eigenvalue", "estimate",
  "simulated", "observed_statistic", "simulated_statistic", "reference", "distribution", "other")
figure_column_roles <- c("value", "subject", "source_row", "replicate", "endpoint", "label")
figure_aesthetics <- c("x", "y", "xmin", "xmax", "ymin", "ymax", "xend", "yend", "group", "label", "fill", "x_offset", "y_offset")

# The columns each geometry reads. A field, a vector and a surface come from a builder.
figure_geoms <- list(point = c("x", "y"), line = c("x", "y"), step = c("x", "y"), bar = c("x", "y"), tick = c("x", "y"),
  area = c("x", "y"), ribbon = c("x", "ymin", "ymax"), error_bar = character(), rect = c("xmin", "xmax", "ymin", "ymax"),
  segment = c("x", "y", "xend", "yend"), text = c("x", "y", "label"), polygon = c("x", "y"))
figure_built_geoms <- c("field", "vector", "surface")
figure_geom_settings <- list(step = "direction", bar = c("width", "baseline"), area = "baseline")

figure_stop <- function(...) {
  stop(structure(class = c("mantra_figure_error", "error", "condition"), list(message = sprintf(...), call = NULL)))
}

check_figure <- function(figure) {
  if (!inherits(figure, "mantra_figure")) figure_stop("the first argument is a figure from `mantra_figure()`")
  invisible(figure)
}

figure_one <- function(value, label, allowed = NULL) {
  if (!is.character(value) || length(value) != 1L || is.na(value) || !nzchar(value)) figure_stop("`%s` is one string", label)
  if (!is.null(allowed) && !value %in% allowed) figure_stop("`%s` is one of %s, not %s", label, quoted(allowed), quoted(value))
  enc2utf8(value)
}
figure_number <- function(value, label, low = -Inf, high = Inf) {
  if (!is.numeric(value) || length(value) != 1L || !is.finite(value)) figure_stop("`%s` is one number", label)
  if (value < low || value > high) figure_stop("`%s` is between %s and %s", label, format(low), format(high))
  as.numeric(value)
}
figure_flag <- function(value, label) {
  if (!is.logical(value) || length(value) != 1L || is.na(value)) figure_stop("`%s` is TRUE or FALSE", label)
  value
}
figure_numbers <- function(value, label, count = NULL) {
  if (!is.numeric(value) || !length(value) || !all(is.finite(value))) figure_stop("`%s` holds numbers", label)
  if (!is.null(count) && length(value) != count) figure_stop("`%s` is %d numbers", label, count)
  do.call(mantra_array, as.list(as.numeric(value)))
}
text_array <- function(values) do.call(mantra_array, as.list(enc2utf8(as.character(unlist(values)))))
array_text <- function(value) as.character(unlist(unclass(value)))

# ---- cells --------------------------------------------------------------------------------------

as_cells <- function(x) structure(x, class = "mantra_cells_of")
bare <- function(x) {
  attributes(x) <- NULL
  x
}

# Numbers as the shortest text that is read as the same double. JSON's own reader is asked, which
# rounds correctly where R's does not.
number_text <- function(x) {
  out <- rep("null", length(x))
  kept <- is.finite(x)
  values <- as.numeric(x[kept])
  if (length(values)) {
    read <- function(text) as.numeric(jsonlite::fromJSON(paste0("[", paste(text, collapse = ","), "]")))
    text <- sprintf("%.15g", values)
    for (digits in c("%.16g", "%.17g")) {
      off <- read(text) != values
      if (!any(off)) break
      text[off] <- sprintf(digits, values[off])
    }
    out[kept] <- text
  }
  out
}

cells_json <- function(cells) {
  values <- bare(cells)
  if (!length(values)) return("[]")
  text <- if (is.character(values)) {
    said <- as.character(jsonlite::toJSON(enc2utf8(values), na = "null"))
    return(said)
  } else if (is.integer(values)) {
    ifelse(is.na(values), "null", as.character(values))
  } else {
    number_text(values)
  }
  paste0("[", paste(text, collapse = ", "), "]")
}

# ---- tables from data ---------------------------------------------------------------------------

# A CSV as typed columns. A column is a number only where every cell is one and none is an
# identifier with a leading zero, or has more digits than a number here keeps.
figure_csv <- function(path) {
  cells <- tryCatch(binding_cells(path), mantra_binding_error = function(error) figure_stop("%s", conditionMessage(error)))
  out <- lapply(cells, function(text) {
    text <- trimws(text)
    text[text %in% c("", "NA")] <- NA
    given <- text[!is.na(text)]
    number <- "^[+-]?([0-9]+[.]?[0-9]*|[.][0-9]+)([eE][+-]?[0-9]+)?$"
    if (!all(grepl(number, given)) || any(grepl("^[+-]?0[0-9]", given)) || any(grepl("^[+-]?[0-9]{16,}$", given))) return(text)
    values <- rep(NA_real_, length(text))
    values[!is.na(text)] <- exact_number(given)
    values
  })
  names(out) <- names(cells)
  attr(out, "row.names") <- .set_row_names(nrow(cells))
  class(out) <- "data.frame"
  out
}

# Decimal text as the double nearest to it.
exact_number <- function(text) {
  plain <- sub("^[+]", "", text)
  plain <- sub("^(-?)[.]", "\\10.", plain)
  plain <- sub("[.]([eE]|$)", "\\1", plain)
  as.numeric(jsonlite::fromJSON(paste0("[", paste(plain, collapse = ","), "]")))
}

figure_column <- function(values, name, table) {
  refuse <- function(what, advice) figure_stop("the column `%s` of `%s` is %s: %s", name, table, what, advice)
  if (inherits(values, c("Date", "POSIXt"))) {
    refuse("a date", "a figure's axis is a number, so give the time since a start, as in `as.numeric(difftime(time, start, units = \"hours\"))`")
  }
  if (inherits(values, "difftime")) refuse("a time difference", "give it as a number, as in `as.numeric(x, units = \"hours\")`")
  if (inherits(values, "integer64")) refuse("a 64-bit integer", "give it as text or as a number")
  if (is.list(values) || !is.null(dim(values))) refuse("a list or a matrix", "give one value for each row")
  if (is.factor(values)) {
    return(list(kind = "category", levels = as_cells(enc2utf8(levels(values))), codes = as_cells(bare(as.integer(values)) - 1L)))
  }
  if (is.logical(values) && !all(is.na(values))) {
    return(list(kind = "category", levels = as_cells(c("FALSE", "TRUE")), codes = as_cells(as.integer(bare(values)))))
  }
  if (is.numeric(values) || is.logical(values)) {
    numbers <- as.numeric(bare(values))
    endless <- sum(is.infinite(numbers))
    if (endless) {
      warning(sprintf("%d infinite value%s of `%s` cannot be drawn and %s kept as missing", endless, if (endless > 1L) "s" else "",
        name, if (endless > 1L) "are" else "is"), call. = FALSE)
    }
    numbers[!is.finite(numbers)] <- NA
    return(list(kind = "number", data = as_cells(numbers)))
  }
  if (is.character(values)) return(list(kind = "text", data = as_cells(enc2utf8(bare(values)))))
  refuse(sprintf("of class `%s`", class(values)[[1]]), "give numbers, text or a factor")
}

figure_table_from <- function(data, id, units = NULL, roles = NULL) {
  id <- figure_one(id, "the table's id")
  header <- names(data)
  if (!length(header)) figure_stop("the table `%s` has no columns", id)
  if (anyDuplicated(header)) figure_stop("the table `%s` has more than one column named %s", id, quoted(unique(header[duplicated(header)])))
  held <- attr(data, "mantra_columns")
  units <- column_words(units, header, "units", id)
  if (length(roles) && (is.null(names(roles)) || !all(names(roles) %in% figure_column_roles))) {
    figure_stop("`roles` is a named vector, as in `c(subject = \"ID\")`, with names among %s", quoted(figure_column_roles))
  }
  lost <- setdiff(unlist(roles), header)
  if (length(lost)) figure_stop("`roles`: the table `%s` has no column named %s", id, quoted(lost))
  columns <- lapply(header, function(name) {
    role <- or_default(names(roles)[match(name, unlist(roles))], NA)
    if (is.na(role)) role <- or_default(held[[name]]$role, NA)
    unit <- or_default(unname(units[name]), NA)
    if (is.na(unit)) unit <- or_default(held[[name]]$unit, NA)
    given(name = enc2utf8(name), role = if (!is.na(role)) role, unit = if (!is.na(unit)) unit,
      values = figure_column(data[[name]], name, id))
  })
  list(id = id, columns = do.call(mantra_array, columns))
}

column_words <- function(words, header, label, id) {
  if (!length(words)) return(character())
  if (is.null(names(words)) || any(!nzchar(names(words)))) figure_stop("`%s` is a named vector with the columns as names", label)
  lost <- setdiff(names(words), header)
  if (length(lost)) figure_stop("`%s`: the table `%s` has no column named %s", label, id, quoted(lost))
  unlist(words)
}

# A variable's label, as haven, Hmisc and labelled keep it.
figure_labels_of <- function(data) {
  labels <- lapply(data, function(column) attr(column, "label", exact = TRUE))
  Filter(function(label) is.character(label) && length(label) == 1L && nzchar(label), labels)
}

# ---- reading a document -------------------------------------------------------------------------

figure_array_fields <- c("tables", "layers", "annotations", "notes", "panel_notes", "sources", "limits",
  "breaks", "steps", "variables", "frames", "panel", "omitted_axes", "reference_scales", "box_aspect")

read_figure <- function(spec) {
  if (inherits(spec, "mantra_result")) spec <- or_default(result_json(spec), spec)
  parsed <- if (is.character(spec)) {
    if (!grepl("^[[:space:]]*[{]", spec)) {
      if (!file.exists(spec)) figure_stop("there is no file `%s`", spec)
      spec <- read_text(spec)
    }
    tryCatch(jsonlite::fromJSON(spec, simplifyVector = FALSE), error = function(error) {
      figure_stop("the specification is not JSON: %s", conditionMessage(error))
    })
  } else {
    unclass(spec)
  }
  version <- or_default(parsed$schema_version, "none")
  if (identical(version, "mantra.plot-spec/v1alpha1")) {
    path <- tempfile(fileext = ".json")
    on.exit(unlink(path), add = TRUE)
    writeLines(if (is.character(spec)) spec else jsonlite::toJSON(parsed, auto_unbox = TRUE, digits = NA, null = "null"), path, useBytes = TRUE)
    if (!mantra_cli_available()) figure_stop("this is a figure of an earlier version: `mantra_plot_migrate()` writes it as %s, and needs MANTRA", figure_schema)
    migrated <- mantra_plot_migrate(path)
    return(read_figure(or_default(result_json(migrated), unclass(migrated))))
  }
  if (!identical(version, figure_schema)) {
    figure_stop("this is not a figure specification: its `schema_version` is %s, not %s", quoted(as.character(version)), quoted(figure_schema))
  }
  tables <- lapply(unname(as.list(parsed$tables)), read_figure_table)
  parsed$tables <- NULL
  out <- figure_arrays(parsed)
  out$tables <- do.call(mantra_array, tables)
  if (is.null(out$layers)) out$layers <- mantra_array()
  out
}

read_figure_table <- function(table) {
  flat <- function(values, missing) {
    values <- as.list(values)
    values[vapply(values, is.null, TRUE)] <- missing
    unlist(values, use.names = FALSE)
  }
  table$columns <- do.call(mantra_array, lapply(unname(as.list(table$columns)), function(column) {
    values <- column$values
    column$values <- switch(or_default(values$kind, ""),
      number = list(kind = "number", data = as_cells(as.numeric(flat(values$data, NA_real_)))),
      text = list(kind = "text", data = as_cells(as.character(flat(values$data, NA_character_)))),
      category = list(kind = "category", levels = as_cells(as.character(flat(values$levels, NA_character_))),
        codes = as_cells(as.integer(flat(values$codes, NA_integer_)))),
      figure_stop("the column `%s` of the table `%s` has no known kind of values", or_default(column$name, "?"), or_default(table$id, "?")))
    column
  }))
  table
}

# Every array as one, also where a list made in R has a single value for it.
figure_arrays <- function(value, field = "") {
  if (field %in% c("parameters", "extensions")) return(mark_arrays(value))
  if (field %in% c(figure_array_fields, "levels") || (is.null(names(value)) && is.list(value) && !inherits(value, "mantra_null"))) {
    if (!is.null(value)) {
      if (!is.list(value)) value <- as.list(value)
      if (is.null(names(value))) return(do.call(mantra_array, lapply(unname(value), figure_arrays)))
    }
  }
  if (!is.list(value)) return(value)
  out <- lapply(rlang::set_names(seq_along(value), names(value)), function(at) figure_arrays(value[[at]], names(value)[[at]]))
  if (!length(out)) structure(list(), names = character()) else out
}

# ---- starting -----------------------------------------------------------------------------------

#' Start a figure from data, or edit an existing one
#'
#' `mantra_figure()` starts a figure from your own table, or opens one made by any `mantra_plot_*()`
#' function so that its layers can be changed. Add layers with [figure_points()], [figure_line()]
#' and the other layer functions, change them with [figure_update()], and finish with
#' [figure_spec()], which gives the specification that [mantra_plot_validate()] and
#' [mantra_plot_render()] read.
#'
#' Writing a figure does not run MANTRA. Each function returns a new figure, so an earlier one can
#' still be drawn.
#'
#' Numbers keep every digit and missing numbers keep their row. Text stays text, so the identifier
#' `001` is not read as 1. A factor keeps its levels and their order. A column's `label` attribute
#' becomes the axis label unless [figure_x()] or [figure_y()] sets one. Dates and list columns are
#' refused.
#'
#' [figure_x()], [figure_fill()] and [figure_facet()] set the axes, the colours and the panels,
#' [figure_check()] explains what is wrong, and [figure_code()] writes the figure as R code.
#'
#' The specification holds every column of its tables, including columns that no layer draws.
#' [figure_tables()] shows which are used and [figure_prune()] removes the rest.
#'
#' @param x A data frame, the path of a CSV file, or a figure specification: a file, JSON text or
#'   the result of a `mantra_plot_*()` function. `NULL` starts a figure without a table.
#' @param table The id of the table made from a data frame or a CSV file.
#' @param title,analysis The figure's title, and the name of the analysis it belongs to.
#' @param units A named vector of units, with the columns as names: `c(hour = "h")`.
#' @param roles A named vector of the columns that identify a record, with the roles as names:
#'   `c(subject = "ID", endpoint = "DVID")`. The roles are `subject`, `endpoint`, `replicate`,
#'   `source_row` and `label`.
#' @return A `mantra_figure`.
#' @examples
#' visits <- read.csv(system.file("extdata", "figure", "profile.csv", package = "mantralite"))
#' dots <- mantra_figure(visits, table = "visits", title = "P01 and the cohort") |>
#'   figure_x("Time after dose", unit = "h") |>
#'   figure_y("Concentration", unit = "mg/L") |>
#'   figure_points(fig_aes(x = hour, y = P01), id = "individual", name = "P01", role = "observed")
#' dots
#' @examplesIf mantralite::mantra_cli_available()
#' mantra_plot_render(figure_spec(dots), format = "svg", output = tempfile(fileext = ".svg"))
#' @export
mantra_figure <- function(x = NULL, table = "data", title = NULL, analysis = NULL, units = NULL, roles = NULL) {
  said <- substitute(x)
  if (inherits(x, "mantra_figure")) return(x)
  path <- is.character(x) && length(x) == 1L && !grepl("^[[:space:]]*[{]", x)
  from_csv <- path && grepl("[.]csv$", x, ignore.case = TRUE)
  if (!is.null(x) && !is.data.frame(x) && !from_csv) {
    if (!is.list(x) && !(is.character(x) && length(x) == 1L)) {
      figure_stop("`mantra_figure()` takes a data frame, a CSV file, or a figure specification")
    }
    if (!missing(table) || !is.null(units) || !is.null(roles)) {
      figure_stop("a specification has its tables: `table`, `units` and `roles` are for a data frame or a CSV file")
    }
    start <- list(kind = "spec", source = if (path) x else if (is.symbol(said)) said else as.name("spec"))
    figure <- new_figure(read_figure(x), start)
    if (!is.null(title)) figure <- figure_labels(figure, title = title)
    if (!is.null(analysis)) figure <- figure_labels(figure, analysis = analysis)
    return(figure)
  }
  if (!is.null(x)) table <- figure_one(table, "table")
  args <- given(table = if (!is.null(x)) table, title = title, analysis = analysis,
    units = if (length(units)) unlist(units), roles = if (length(roles)) unlist(roles))
  start <- list(kind = if (is.null(x)) "blank" else "data",
    source = if (from_csv) x else if (!is.null(x)) { if (is.symbol(said)) said else as.name("data") }, args = args)
  spec <- given(schema_version = figure_schema,
    title = if (is.null(title)) (if (is.null(x)) "Figure" else table) else figure_one(title, "title"),
    analysis = if (!is.null(analysis)) figure_one(analysis, "analysis"), tables = mantra_array(), layers = mantra_array())
  figure <- new_figure(spec, start)
  if (is.null(x)) return(figure)
  figure <- figure_hold_table(figure, x, table, units, roles)
  figure$base <- figure$spec
  figure$base_labels <- figure$labels
  figure
}

new_figure <- function(spec, start) {
  structure(list(spec = spec, start = start, base = spec, labels = list(), edits = list(), frames = list()), class = "mantra_figure")
}

# Puts a table in, with where it came from and its columns' labels.
figure_hold_table <- function(figure, data, id, units, roles) {
  csv <- if (!is.data.frame(data)) data
  frame <- if (is.null(csv)) data else figure_csv(figure_one(csv, "data"))
  made <- figure_table_from(frame, id, units, roles)
  tables <- unclass(figure$spec$tables)
  at <- match(id, figure_table_ids(figure))
  tables[[if (is.na(at)) length(tables) + 1L else at]] <- made
  figure$spec$tables <- do.call(mantra_array, tables)
  figure$labels[[id]] <- figure_labels_of(frame)
  source <- given(kind = if (is.null(csv)) "data_frame" else "csv", id = if (is.null(csv)) id else basename(csv),
    digest = if (!is.null(csv)) file_digest(csv))
  held <- unclass(figure$spec$provenance$sources)
  if (!any(vapply(held, identical, TRUE, source))) {
    figure$spec$provenance$sources <- do.call(mantra_array, c(held, list(source)))
  }
  figure
}

# R computes a SHA-256 from version 4.5; before that the source is named without one.
file_digest <- function(path) {
  compute <- get0("sha256sum", envir = asNamespace("tools"), inherits = FALSE)
  if (is.null(compute)) NULL else paste0("sha256:", unname(compute(path)))
}

# ---- parts --------------------------------------------------------------------------------------

figure_table_ids <- function(figure) vapply(unclass(figure$spec$tables), function(table) or_default(table$id, ""), "")
figure_layer_ids <- function(figure) vapply(unclass(figure$spec$layers), function(layer) or_default(layer$id, ""), "")
figure_find_table <- function(figure, id) {
  at <- match(id, figure_table_ids(figure))
  if (is.na(at)) NULL else figure$spec$tables[[at]]
}
table_names <- function(table) vapply(unclass(table$columns), function(column) column$name, "")
table_column <- function(table, name) {
  at <- match(name, table_names(table))
  if (is.na(at)) NULL else table$columns[[at]]
}
column_cells <- function(column) bare(if (identical(column$values$kind, "category")) column$values$codes else column$values$data)
table_rows <- function(table) if (length(table$columns)) length(column_cells(table$columns[[1]])) else 0L
# A text or category column's values as text.
column_text <- function(column) {
  cells <- column_cells(column)
  if (identical(column$values$kind, "category")) bare(column$values$levels)[cells + 1L] else as.character(cells)
}
column_levels <- function(column) {
  if (identical(column$values$kind, "category")) return(bare(column$values$levels))
  unique(stats::na.omit(column_text(column)))
}

# The one table a layer reads where none is named.
pick_table <- function(figure, table) {
  ids <- figure_table_ids(figure)
  if (is.null(table)) {
    if (length(ids) == 1L) return(ids)
    if (!length(ids)) figure_stop("the figure has no table: add one with `figure_add_table()`")
    figure_stop("the figure has %d tables, so name one with `table`: %s", length(ids), quoted(ids))
  }
  table <- figure_one(table, "table")
  if (!table %in% ids) figure_stop("there is no table %s; the tables are %s", quoted(table), if (length(ids)) quoted(ids) else "none")
  table
}

#' Choose a layer of a figure
#'
#' The functions that change a layer take its id. `fig_layer()` chooses it by what it shows
#' instead, which also works on a figure whose ids you do not know. All the conditions given must
#' hold. If no layer or more than one matches, the function that uses it lists the layers and
#' changes nothing.
#'
#' @param role What the layer's marks stand for, such as `"observed"` or `"predicted"`.
#' @param geom The layer's geometry, such as `"line"`.
#' @param name The layer's name in the legend.
#' @param table The id of the table it draws.
#' @param id The layer's id.
#' @return A selector for [figure_update()], [figure_duplicate()], [figure_move()],
#'   [figure_remove()], and the arguments `before` and `after`.
#' @examples
#' fig_layer(role = "predicted", geom = "line")
#' @export
fig_layer <- function(role = NULL, geom = NULL, name = NULL, table = NULL, id = NULL) {
  wanted <- given(role = role, geom = geom, name = name, table = table, id = id)
  if (!length(wanted)) figure_stop("`fig_layer()` needs at least one condition, such as `role = \"predicted\"`")
  for (field in names(wanted)) figure_one(wanted[[field]], field, if (identical(field, "role")) figure_roles)
  structure(wanted, class = "fig_layer")
}

#' @export
print.fig_layer <- function(x, ...) {
  cat("<layer where ", paste(names(x), "is", vapply(unclass(x), encodeString, "", quote = "\""), collapse = " and "), ">\n", sep = "")
  invisible(x)
}

# The position of the one layer a selector names.
pick_layer <- function(figure, layer, label = "layer") {
  layers <- unclass(figure$spec$layers)
  wanted <- if (inherits(layer, "fig_layer")) unclass(layer) else list(id = figure_one(layer, label))
  field <- function(item, name) if (identical(name, "geom")) item$geom$kind else item[[name]]
  hits <- which(vapply(layers, function(item) {
    all(vapply(names(wanted), function(name) identical(field(item, name), wanted[[name]]), TRUE))
  }, TRUE))
  if (length(hits) == 1L) return(hits)
  asked <- paste(names(wanted), unlist(wanted), sep = " = ", collapse = ", ")
  listed <- if (length(hits)) layers[hits] else layers
  figure_stop("`%s`: %s with %s. %s\nNothing was changed.", label,
    if (length(hits)) sprintf("there are %d layers", length(hits)) else "there is no layer", asked,
    if (length(listed)) paste0(if (length(hits)) "They are" else "The layers are", ":\n", paste0("  ", vapply(listed, layer_line, ""), collapse = "\n")) else "The figure has no layers.")
}

layer_line <- function(layer) {
  sprintf("`%s`: %s, %s%s, \"%s\"", layer$id, layer$geom$kind, layer$role,
    if (is.null(layer$table)) "" else sprintf(" from `%s`", layer$table), layer$name)
}

# Where a layer goes: before or after another, or on top.
layer_place <- function(figure, before, after) {
  if (!is.null(before) && !is.null(after)) figure_stop("give `before` or `after`, not both")
  if (!is.null(before)) return(pick_layer(figure, before, "before") - 1L)
  if (!is.null(after)) return(pick_layer(figure, after, "after"))
  length(figure$spec$layers)
}

# ---- the record of edits ------------------------------------------------------------------------

# An argument as the R that makes it.
as_code <- function(value) {
  if (is.null(value)) return(NULL)
  if (inherits(value, "fig_resolved")) return(rlang::call2("fig_aes", !!!lapply(unclass(value), function(name) if (is.na(name)) NULL else rlang::sym(name))))
  if (inherits(value, "fig_layer")) return(rlang::call2("fig_layer", !!!unclass(value)))
  if (!is.null(attr(value, "fig_call"))) return(attr(value, "fig_call"))
  if (is.symbol(value) || is.call(value)) return(value)
  if (is.list(value)) return(rlang::call2("list", !!!lapply(value, as_code)))
  if (length(value) == 1L && is.null(names(value))) return(value)
  rlang::call2("c", !!!as.list(value))
}

# `args` are the arguments as given: one that is absent was not.
record_edit <- function(figure, fn, args, frame = NULL) {
  call <- rlang::call2(fn, !!!lapply(args, as_code))
  if (!is.null(frame)) {
    # The data of an added table, kept beside the call, which names it.
    key <- paste0(".frame", length(figure$frames) + 1L)
    figure$frames[[key]] <- frame
    call <- as.call(append(as.list(call), list(as.name(key)), after = 1L))
  }
  figure$edits[[length(figure$edits) + 1L]] <- call
  figure
}

#' @export
print.mantra_figure <- function(x, ...) {
  cat("<MANTRA figure> ", x$spec$title, "\n", sep = "")
  tables <- unclass(x$spec$tables)
  if (length(tables)) {
    cat("  tables: ", paste(vapply(tables, function(table) {
      sprintf("%s (%d row%s, %d columns)", table$id, table_rows(table), if (table_rows(table) == 1L) "" else "s", length(table$columns))
    }, ""), collapse = ", "), "\n", sep = "")
  }
  layers <- unclass(x$spec$layers)
  if (!length(layers)) cat("  no layers yet: add one with `figure_points()` or `figure_line()`\n") else {
    cat("  layers, from the first drawn to the last:\n")
    cat(paste0("    ", vapply(layers, layer_line, ""), "\n"), sep = "")
  }
  if (length(x$edits)) cat(sprintf("  %d edit%s made\n", length(x$edits), if (length(x$edits) == 1L) "" else "s"))
  invisible(x)
}
