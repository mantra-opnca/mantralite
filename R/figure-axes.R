# The axes, colour scale, panels and words of a figure. What is not said is filled in from the
# mapped columns when the specification is written (`finish_figure()`).

# The arguments a call gives, NULL included.
given_args <- function(call, env, skip) {
  asked <- setdiff(names(as.list(call))[-1], skip)
  args <- list()
  for (field in asked) args[field] <- list(get(field, envir = env))
  args
}

edit_scale <- function(figure, axis, args) {
  held <- or_default(figure$spec[[axis]], list())
  numeric <- intersect(names(Filter(Negate(is.null), args)), c("transform", "limits", "breaks", "reverse"))
  wants_levels <- !is.null(args$levels)
  if (length(numeric) && (wants_levels || identical(held$kind, "discrete"))) {
    figure_stop("an axis with `levels` has no %s", quoted(numeric))
  }
  if (wants_levels && identical(held$kind, "continuous")) figure_stop("the %s axis is numeric: `levels` orders the values of a text column or a factor", axis)
  unit <- or_default(held$unit, axis_source(figure, axis)$unit)
  for (field in names(args)) {
    value <- args[[field]]
    held[[field]] <- if (!is.null(value)) {
      switch(field,
        label = , unit = figure_one(value, field),
        transform = figure_one(value, field, c("linear", "log10", "sqrt")),
        reverse = figure_flag(value, field),
        breaks = figure_numbers(value, field),
        limits = axis_limits(value),
        levels = level_order(value))
    }
  }
  if (wants_levels) held$kind <- "discrete"
  if (length(numeric)) held$kind <- "continuous"
  if ("levels" %in% names(args) && !wants_levels) held$kind <- NULL
  positive <- switch(or_default(held$transform, "linear"), log10 = function(v) v > 0, sqrt = function(v) v >= 0, function(v) TRUE)
  if (!is.null(held$limits) && !all(positive(unlist(unclass(held$limits))))) {
    figure_stop("the limits are outside what a %s axis can show", held$transform)
  }
  if (!is.null(unit) && !is.null(args$unit) && !identical(unit, args$unit)) {
    warning(sprintf("the %s axis now says %s, and its values are still in %s: a unit label converts nothing", axis, args$unit, unit), call. = FALSE)
  }
  out <- figure
  out$spec[[axis]] <- held[c(intersect(c("kind", "label", "unit"), names(held)), setdiff(names(held), c("kind", "label", "unit")))]
  hold_figure(out, figure)
}

axis_limits <- function(value) {
  limits <- figure_numbers(value, "limits", 2L)
  if (limits[[1]] >= limits[[2]]) figure_stop("`limits` goes from the lower to the higher; `reverse = TRUE` turns an axis round")
  limits
}
level_order <- function(value) {
  if (is.factor(value)) value <- levels(value)
  if (!is.character(value) || !length(value) || anyNA(value) || anyDuplicated(value)) figure_stop("`levels` holds the values in order, each once")
  text_array(value)
}

#' Set the axes and the colour scale of a figure
#'
#' `figure_x()` and `figure_y()` set an axis, and `figure_fill()` the scale of a mapped `fill`.
#' Only what you give changes. What is never set comes from the mapped columns: the label from a
#' column's `label` attribute or its name, the unit from the table, and the order of categories
#' from the levels of a factor.
#'
#' A unit is a label. Changing it converts nothing, and gives a warning if the values had another.
#'
#' @param figure A figure from [mantra_figure()].
#' @param label The title, printed with the unit in parentheses.
#' @param unit The unit. `NULL` prints none that was set here.
#' @param transform `"linear"`, `"log10"` or `"sqrt"`. MANTRA counts the values that the transform
#'   cannot place and does not draw them.
#' @param limits The two ends. Without them, the range of the data.
#' @param breaks Where the ticks stand.
#' @param reverse `TRUE` to draw the axis from high to low.
#' @param levels The order of the categories of a text column or a factor.
#' @param palette `"sequential"`, or `"diverging"` about a `midpoint`.
#' @param midpoint The value at the middle colour of a diverging palette.
#' @return The changed figure.
#' @examples
#' visits <- read.csv(system.file("extdata", "figure", "profile.csv", package = "mantralite"))
#' mantra_figure(visits) |>
#'   figure_points(fig_aes(hour, P01), role = "observed") |>
#'   figure_x("Time after dose", unit = "h", breaks = c(0, 4, 8, 12)) |>
#'   figure_y("Concentration", unit = "mg/L", transform = "log10")
#' @export
figure_x <- function(figure, label, unit, transform, limits, breaks, reverse, levels) {
  check_figure(figure)
  args <- given_args(match.call(), environment(), "figure")
  record_edit(edit_scale(figure, "x", args), "figure_x", args)
}

#' @rdname figure_x
#' @export
figure_y <- function(figure, label, unit, transform, limits, breaks, reverse, levels) {
  check_figure(figure)
  args <- given_args(match.call(), environment(), "figure")
  record_edit(edit_scale(figure, "y", args), "figure_y", args)
}

#' @rdname figure_x
#' @export
figure_fill <- function(figure, label, unit, palette, limits, midpoint, breaks, transform, levels) {
  check_figure(figure)
  args <- given_args(match.call(), environment(), "figure")
  held <- or_default(figure$spec$fill, list())
  numeric <- intersect(names(Filter(Negate(is.null), args)), c("palette", "limits", "midpoint", "breaks", "transform", "unit"))
  if (length(numeric) && (!is.null(args$levels) || identical(held$kind, "discrete"))) figure_stop("a colour scale with `levels` has no %s", quoted(numeric))
  if (!is.null(args$levels) && identical(held$kind, "continuous")) figure_stop("the colour scale is numeric: `levels` orders the values of a text column or a factor")
  for (field in names(args)) {
    value <- args[[field]]
    held[[field]] <- if (!is.null(value)) {
      switch(field, label = , unit = figure_one(value, field), palette = figure_one(value, field, c("sequential", "diverging")),
        transform = figure_one(value, field, c("linear", "log10", "sqrt")), midpoint = figure_number(value, field),
        breaks = figure_numbers(sort(value), field), limits = axis_limits(value), levels = level_order(value))
    }
  }
  if (!is.null(args$levels)) held$kind <- "discrete" else if (length(numeric)) held$kind <- "continuous"
  if (!is.null(held$midpoint) && !identical(held$palette, "diverging")) figure_stop("a `midpoint` goes with `palette = \"diverging\"`")
  out <- figure
  out$spec$fill <- held[c(intersect(c("kind", "label", "unit"), names(held)), setdiff(names(held), c("kind", "label", "unit")))]
  record_edit(hold_figure(out, figure), "figure_fill", args)
}

#' Draw a figure in panels
#'
#' One panel is drawn for each level of a text column or a factor: as columns, as rows, or wrapped
#' over several rows. A layer whose table does not have the column is drawn in every panel. That is
#' right for a shared reference, and wrong for data that belong to one panel, so a warning names it.
#'
#' @param figure A figure from [mantra_figure()].
#' @param cols,rows,wrap The column that gives the columns of panels, the rows, or the panels to wrap.
#'   `wrap` takes one or two. Without any, the panels are taken away.
#' @param columns How many columns of panels `wrap` makes.
#' @param scales `"fixed"` for the same axes in every panel, or `"free_x"`, `"free_y"` or `"free"`.
#' @param empty `"show"` to draw a panel without data, or `"drop"`.
#' @param labels A named vector of names for the variables, with the columns as names.
#' @param levels A named list of the levels of each variable in panel order, with the columns as names.
#' @return The changed figure.
#' @examples
#' results <- data.frame(ID = rep(c("001", "002"), each = 4), TIME = rep(c(0, 2), 4),
#'   DVID = rep(c("PK", "PD"), each = 2, times = 2), DV = c(3, 2, 20, 30, 4, 3, 25, 35))
#' results$SERIES <- interaction(results$ID, results$DVID)
#'
#' mantra_figure(results, roles = c(subject = "ID", endpoint = "DVID")) |>
#'   figure_line(fig_aes(TIME, DV, group = SERIES), role = "observed") |>
#'   figure_facet(cols = DVID, scales = "free_y", labels = c(DVID = "Endpoint"))
#' @export
figure_facet <- function(figure, cols = NULL, rows = NULL, wrap = NULL, columns = NULL, scales = "fixed", empty = "show",
                         labels = NULL, levels = NULL) {
  check_figure(figure)
  if (!is.null(figure$spec$scene)) figure_stop("this figure is a 3-D scene, which is one panel")
  header <- unique(unlist(lapply(unclass(figure$spec$tables), table_names)))
  choose <- function(quo, label, most = 1L) {
    if (rlang::quo_is_null(quo)) return(character())
    found <- unname(select_names(header, quo, label, figure_stop))
    if (!length(found) || length(found) > most) figure_stop("`%s` takes %s", label, if (most == 1L) "one column" else "one or two columns")
    found
  }
  chosen <- list(cols = choose(rlang::enquo(cols), "cols"), rows = choose(rlang::enquo(rows), "rows"), wrap = choose(rlang::enquo(wrap), "wrap", 2L))
  if (length(chosen$wrap) && length(c(chosen$cols, chosen$rows))) figure_stop("give `wrap`, or `cols` and `rows`")
  if (!is.null(columns) && !length(chosen$wrap)) figure_stop("`columns` goes with `wrap`")
  used <- unlist(chosen, use.names = FALSE)
  for (words in list(labels = names(labels), levels = names(levels))) {
    if (length(setdiff(words, used))) figure_stop("`labels` and `levels` are named by the columns %s", quoted(used))
  }
  variable <- function(name) {
    given(column = name, label = if (name %in% names(labels)) figure_one(labels[[name]], "labels") else name,
      levels = if (name %in% names(levels)) level_order(levels[[name]]))
  }
  out <- figure
  out$spec$facet <- if (length(used)) {
    shared <- list(scales = figure_one(scales, "scales", c("fixed", "free_x", "free_y", "free")), empty = figure_one(empty, "empty", c("show", "drop")))
    if (length(chosen$wrap)) {
      count <- if (is.null(columns)) 2 else figure_number(columns, "columns", 1, 100)
      if (count != round(count)) figure_stop("`columns` is a whole number")
      c(list(kind = "wrap", variables = do.call(mantra_array, lapply(chosen$wrap, variable)), columns = count), shared)
    } else {
      c(list(kind = "grid"), given(rows = if (length(chosen$rows)) variable(chosen$rows), cols = if (length(chosen$cols)) variable(chosen$cols)), shared)
    }
  }
  out <- hold_figure(out, figure)
  warn_marks(out, "panels")
  syms <- function(names) if (length(names) == 1L) rlang::sym(names) else if (length(names)) rlang::call2("c", !!!rlang::syms(names))
  record_edit(out, "figure_facet", given(cols = syms(chosen$cols), rows = syms(chosen$rows), wrap = syms(chosen$wrap), columns = columns,
    scales = if (!identical(scales, "fixed")) scales, empty = if (!identical(empty, "show")) empty, labels = if (length(labels)) unlist(labels), levels = levels))
}

facet_variables <- function(facet) {
  if (is.null(facet)) return(list())
  if (identical(facet$kind, "wrap")) return(unclass(facet$variables))
  Filter(Negate(is.null), list(facet$rows, facet$cols))
}
facet_columns <- function(facet) vapply(facet_variables(facet), function(variable) variable$column, "")

#' Set the title and the notes of a figure
#'
#' `figure_labels()` sets what is printed around the figure. `figure_annotate()` adds a text inside
#' it, at a position in the units of the data, or a note to the strip of a panel. To label points
#' from a table, use [figure_text()].
#'
#' @param figure A figure from [mantra_figure()].
#' @param title The title.
#' @param analysis The name of the analysis.
#' @param notes The notes below the figure, which replace the ones it has. `NULL` removes them. A
#'   figure from MANTRA states in its notes what was left out of it, such as excluded records: give
#'   those again with your own.
#' @param aspect `"equal"` to draw one unit of `x` as long as one of `y`, or `NULL`.
#' @param annotations,panel_notes `NULL` to remove the ones added by `figure_annotate()`.
#' @param text The text.
#' @param x,y Where it starts. Without them, it is a note of the panel.
#' @param panel The panel it belongs to, as a level for each facet column: `c(DVID = "PK")`. Without
#'   it, an annotation is drawn in every panel.
#' @return The changed figure.
#' @examples
#' visits <- read.csv(system.file("extdata", "figure", "profile.csv", package = "mantralite"))
#' mantra_figure(visits) |>
#'   figure_points(fig_aes(hour, P01), role = "observed") |>
#'   figure_labels(title = "P01", notes = "Times are as planned.") |>
#'   figure_annotate("last visit", x = 12, y = 0.6)
#' @export
figure_labels <- function(figure, title, analysis, notes, aspect, annotations, panel_notes) {
  check_figure(figure)
  args <- given_args(match.call(), environment(), "figure")
  out <- figure
  for (field in names(args)) {
    value <- args[[field]]
    if (field %in% c("annotations", "panel_notes") && !is.null(value)) figure_stop("`%s` can only be `NULL` here; add with `figure_annotate()`", field)
    if (identical(field, "title") && is.null(value)) figure_stop("a figure has a title")
    out$spec[[field]] <- if (!is.null(value)) {
      switch(field, aspect = figure_one(value, field, "equal"),
        notes = {
          if (!is.character(value) || anyNA(value)) figure_stop("`notes` holds strings")
          text_array(value)
        }, figure_one(value, field))
    }
  }
  if (!length(args)) return(figure)
  record_edit(hold_figure(out, figure), "figure_labels", args)
}

#' @rdname figure_labels
#' @export
figure_annotate <- function(figure, text, x = NULL, y = NULL, panel = NULL) {
  check_figure(figure)
  text <- figure_one(text, "text")
  if (is.null(x) != is.null(y)) figure_stop("give both `x` and `y`, or neither for a note of the panel")
  key <- mantra_array()
  columns <- facet_columns(figure$spec$facet)
  if (!is.null(panel)) {
    if (!length(columns)) figure_stop("the figure has no panels: `figure_facet()` makes them")
    if (!setequal(names(panel), columns)) figure_stop("`panel` names a level of each of %s, as in `c(%s = \"...\")`", quoted(columns), columns[[1]])
    variables <- facet_variables(finish_figure(figure)$facet)
    for (variable in variables) {
      if (!panel[[variable$column]] %in% array_text(variable$levels)) figure_stop("%s is no level of `%s`", quoted(panel[[variable$column]]), variable$column)
    }
    key <- do.call(mantra_array, lapply(columns, function(column) mantra_array(column, panel[[column]])))
  } else if (is.null(x) && length(columns)) {
    figure_stop("say which `panel` the note belongs to, as in `c(%s = \"...\")`", columns[[1]])
  }
  out <- figure
  if (is.null(x)) {
    out$spec$panel_notes <- do.call(mantra_array, c(unclass(out$spec$panel_notes), list(list(panel = key, text = text))))
  } else {
    one <- given(text = text, x = figure_number(x, "x"), y = figure_number(y, "y"), panel = if (!is.null(panel)) key)
    out$spec$annotations <- do.call(mantra_array, c(unclass(out$spec$annotations), list(one)))
  }
  record_edit(out, "figure_annotate", given(text, x = x, y = y, panel = if (!is.null(panel)) unlist(panel)))
}

# ---- what was not said --------------------------------------------------------------------------

axis_aesthetics <- list(x = c("x", "xmin", "xmax", "xend"), y = c("y", "ymin", "ymax", "yend"), fill = "fill")

# The columns mapped to an axis, the plain position before the bounds, in drawing order.
axis_columns <- function(figure, axis) {
  out <- list()
  for (aesthetic in axis_aesthetics[[axis]]) {
    for (layer in unclass(figure$spec$layers)) {
      name <- layer$mapping[[aesthetic]]
      table <- if (!is.null(name) && !is.null(layer$table)) figure_find_table(figure, layer$table)
      column <- if (!is.null(table)) table_column(table, name)
      if (!is.null(column)) out[[length(out) + 1L]] <- list(column = column, label = or_default(figure$labels[[table$id]][[name]], name), unit = column$unit)
    }
  }
  out
}
axis_source <- function(figure, axis) {
  found <- axis_columns(figure, axis)
  if (length(found)) found[[1]] else list()
}

finish_scale <- function(figure, axis) {
  held <- or_default(figure$spec[[axis]], list())
  # A scale read from a specification is whole.
  if (!is.null(held$kind) && !is.null(held$label) && (!identical(held$kind, "discrete") || !is.null(held$levels)) &&
      (!identical(axis, "fill") || identical(held$kind, "discrete") || !is.null(held$palette))) return(held)
  found <- axis_columns(figure, axis)
  first <- if (length(found)) found[[1]] else list(label = axis)
  kind <- or_default(held$kind, if (is.null(first$column) || identical(first$column$values$kind, "number")) "continuous" else "discrete")
  label <- or_default(held$label, first$label)
  if (identical(kind, "discrete")) {
    levels <- held$levels
    if (is.null(levels)) {
      texts <- Filter(function(one) !identical(one$column$values$kind, "number"), found)
      levels <- text_array(unique(unlist(lapply(texts, function(one) column_levels(one$column)))))
    }
    return(list(kind = kind, label = label, levels = levels))
  }
  fields <- held[setdiff(names(held), c("kind", "label", "unit", "levels"))]
  if (identical(axis, "fill") && is.null(fields$palette)) fields$palette <- "sequential"
  c(list(kind = kind, label = label), given(unit = or_default(held$unit, first$unit)), fields)
}

figure_fields <- c("schema_version", "title", "analysis", "tables", "layers", "x", "y", "z", "fill", "facet", "notes", "panel_notes",
  "annotations", "aspect", "frame", "scene", "extensions", "provenance")

# The whole specification.
finish_figure <- function(figure) {
  spec <- figure$spec
  spec$x <- finish_scale(figure, "x")
  spec$y <- finish_scale(figure, "y")
  if (length(axis_columns(figure, "fill"))) spec$fill <- finish_scale(figure, "fill") else if (is.null(spec$fill$kind) || is.null(spec$fill$label)) spec$fill <- NULL
  fill_levels <- function(variable) {
    if (is.null(variable) || !is.null(variable$levels)) return(variable)
    columns <- Filter(Negate(is.null), lapply(unclass(spec$tables), table_column, name = variable$column))
    texts <- Filter(function(column) !identical(column$values$kind, "number"), columns)
    variable$levels <- text_array(unique(unlist(lapply(texts, column_levels))))
    variable
  }
  if (!is.null(spec$facet)) {
    if (identical(spec$facet$kind, "wrap")) {
      spec$facet$variables <- do.call(mantra_array, lapply(unclass(spec$facet$variables), fill_levels))
    } else {
      for (side in intersect(c("rows", "cols"), names(spec$facet))) spec$facet[side] <- list(fill_levels(spec$facet[[side]]))
    }
  }
  spec[c(intersect(figure_fields, names(spec)), setdiff(names(spec), figure_fields))]
}
