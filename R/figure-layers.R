# The layers of a figure: what they read, and the functions that add, change, move and remove them.

# ---- what a layer is given ----------------------------------------------------------------------

#' Map columns to the positions and groups of a layer
#'
#' `fig_aes()` says which column of the layer's table gives each position. Write a name bare, in
#' backticks or as a string, or use `tidyselect::all_of()` for a name held in a variable. A
#' constant, such as an opacity, is an argument of the layer instead. A calculation is a column
#' you add to the table first.
#'
#' The columns a geometry needs:
#'
#' | Geometry | Columns |
#' |---|---|
#' | point, line, step, bar, tick, area, polygon | `x`, `y` |
#' | ribbon | `x`, `ymin`, `ymax` |
#' | error_bar | `ymin` and `ymax` with `x`, or `xmin` and `xmax` with `y` |
#' | rect | `xmin`, `xmax`, `ymin`, `ymax` |
#' | segment | `x`, `y`, `xend`, `yend` |
#' | text | `x`, `y`, `label` |
#'
#' @param ... Columns by what they give: `x`, `y`, `xmin`, `xmax`, `ymin`, `ymax`, `xend`, `yend`,
#'   `label`, `fill`, `group`, and the offsets `x_offset` and `y_offset`, which move a mark and leave
#'   the measurement as it is. The first two without a name are `x` and `y`. In [figure_update()],
#'   `NULL` removes a mapping.
#'
#'   Lines join the rows that share a `group`, in the order of the table. `fill` colours the marks
#'   and does not group them. To keep each endpoint of each participant apart, make one column of
#'   both, for example with `interaction()`, and map it to `group`.
#' @return The mapping, for a layer function.
#' @examples
#' fig_aes(x = hour, y = `Measured value`, group = "ID")
#' @export
fig_aes <- function(...) {
  columns <- rlang::enquos(...)
  names <- names(columns)
  free <- setdiff(c("x", "y"), names)
  blank <- which(!nzchar(names))
  if (length(blank) > length(free)) figure_stop("`fig_aes()`: name what each column after `x` and `y` gives")
  names[blank] <- free[seq_along(blank)]
  wrong <- setdiff(names, figure_aesthetics)
  if (length(wrong)) figure_stop("`fig_aes()`: %s is none of %s. A constant is an argument of the layer.", quoted(wrong), quoted(figure_aesthetics))
  if (anyDuplicated(names)) figure_stop("`fig_aes()` gives %s twice", quoted(unique(names[duplicated(names)])))
  structure(rlang::set_names(as.list(columns), names), class = "fig_aes")
}

#' @export
print.fig_aes <- function(x, ...) {
  cat("<mapping ", paste(names(x), vapply(unclass(x), function(quo) rlang::as_label(rlang::quo_get_expr(quo)), ""), sep = " = ", collapse = ", "), ">\n", sep = "")
  invisible(x)
}

# The mapping against a table: a column for each aesthetic, NA where it is taken away.
resolve_aes <- function(mapping, table) {
  if (inherits(mapping, "fig_resolved")) return(mapping)
  if (!inherits(mapping, "fig_aes")) figure_stop("`mapping` is made by `fig_aes()`")
  header <- table_names(table)
  refuse <- function(text, ...) figure_stop(paste0("table `%s`, ", text), table$id, ...)
  found <- lapply(rlang::set_names(names(mapping)), function(name) {
    quo <- mapping[[name]]
    expr <- rlang::quo_get_expr(quo)
    if (is.null(expr)) return(NA_character_)
    if (is.numeric(expr) || is.logical(expr)) {
      figure_stop("`%s = %s` is a constant. `fig_aes()` takes columns; a constant such as `opacity` is an argument of the layer, and a line at one value is `figure_reference()`",
        name, format(expr))
    }
    if (is.call(expr)) {
      head <- expr[[1]]
      verb <- if (is.call(head)) as.character(head[[3]]) else as.character(head)
      if (!verb %in% c("all_of", "any_of", "starts_with", "ends_with", "contains", "matches", "last_col", "$", "[[")) {
        figure_stop("`%s = %s` is a calculation: add it to the table as a column and map that", name, rlang::as_label(expr))
      }
      if (verb %in% c("$", "[[") && identical(expr[[2]], quote(.data))) {
        quo <- if (identical(verb, "$")) as.character(expr[[3]]) else rlang::eval_tidy(rlang::quo_set_expr(quo, expr[[3]]))
      }
    }
    column <- select_names(header, if (is.character(quo)) rlang::new_quosure(quo, rlang::empty_env()) else quo, name, refuse)
    if (length(column) != 1L) refuse("`%s` takes one column; this selects %s", name, if (length(column)) quoted(column) else "none")
    unname(column)
  })
  structure(found, class = "fig_resolved")
}

#' Say what an interval is
#'
#' A layer that draws an interval says what the interval means. MANTRA prints the definition on the
#' figure and draws an interval that is not qualified dashed.
#'
#' The definition describes bounds that you have already calculated. Changing `level` from 0.8 to
#' 0.9 does not turn an 80% interval into a 90% one: calculate the new bounds, here the 5th and
#' 95th percentiles, and map those columns.
#'
#' @param description What the interval holds, in words.
#' @param level The nominal level, between 0 and 1.
#' @param source Where the bounds come from.
#' @param scale The scale the interval was formed on, such as `"natural"` or `"log"`.
#' @param qualification `"qualified"`, `"unqualified"` with a `reason`, or `"not_stated"`.
#' @param reason Why an interval is not qualified.
#' @return The definition, for the argument `interval` of a layer.
#' @examples
#' fig_interval("Central 80% of concentrations measured at each visit", level = 0.8,
#'   source = "Empirical percentiles", scale = "natural")
#' @export
fig_interval <- function(description, level = NULL, source = NULL, scale = NULL, qualification = "not_stated", reason = NULL) {
  qualification <- figure_one(qualification, "qualification", c("not_stated", "qualified", "unqualified"))
  if (identical(qualification, "unqualified") && is.null(reason)) figure_stop("an interval that is `unqualified` needs a `reason`")
  if (!identical(qualification, "unqualified") && !is.null(reason)) figure_stop("`reason` goes with `qualification = \"unqualified\"`")
  if (!is.null(level)) {
    level <- figure_number(level, "level")
    if (level <= 0 || level >= 1) figure_stop("`level` is between 0 and 1, as in 0.8 for 80%%")
  }
  out <- given(description = figure_one(description, "description"), level = level,
    source = if (!is.null(source)) figure_one(source, "source"), scale = if (!is.null(scale)) figure_one(scale, "scale"),
    qualification = given(state = qualification, reason = if (!is.null(reason)) figure_one(reason, "reason")))
  attr(out, "fig_call") <- call_with("fig_interval", out$description, level = level, source = source, scale = scale,
    qualification = if (!identical(qualification, "not_stated")) qualification, reason = reason)
  structure(out, class = "fig_interval")
}

#' Record a statistic or a position adjustment
#'
#' `fig_stat()` records how a summary that you calculated in R was made, so that the figure says
#' what it shows. `fig_position()` records the adjustment behind the columns mapped to `x_offset`
#' and `y_offset`. Both only describe: nothing is calculated, and no mark is moved by the record.
#'
#' @param transform The statistic's name, such as `"median"`, `"density"` or `"ecdf"`.
#' @param algorithm How it was calculated, in words.
#' @param ... Its settings by name, such as `n = 30` or `bandwidth = 0.08`. For `fig_position()`,
#'   those of the adjustment, such as `width` and `seed`.
#' @param source_table The id of the table it was calculated from, if the figure has it.
#' @param kind The adjustment: `"jitter"`, `"dodge"`, `"stack"` or `"beeswarm"`.
#' @return The record, for the arguments `stat` and `position` of a layer.
#' @examples
#' fig_stat("median", algorithm = "stats::median() of the participants at each visit", n = 30)
#' fig_position("jitter", width = 0.1, seed = 1)
#' @export
fig_stat <- function(transform, algorithm = NULL, ..., source_table = NULL) {
  settings <- figure_settings(list(...))
  out <- given(transform = figure_one(transform, "transform"), algorithm = if (!is.null(algorithm)) figure_one(algorithm, "algorithm"),
    parameters = if (length(settings)) settings, source_table = source_table)
  attr(out, "fig_call") <- rlang::call2("fig_stat", !!!given(out$transform, algorithm = out$algorithm), !!!lapply(list(...), as_code),
    !!!given(source_table = source_table))
  structure(out, class = "fig_stat")
}

#' @rdname fig_stat
#' @export
fig_position <- function(kind, ...) {
  out <- list(kind = figure_one(kind, "kind"), parameters = figure_settings(list(...)))
  attr(out, "fig_call") <- rlang::call2("fig_position", out$kind, !!!lapply(list(...), as_code))
  structure(out, class = "fig_position")
}

figure_settings <- function(settings) {
  if (!length(settings)) return(structure(list(), names = character()))
  if (is.null(names(settings)) || any(!nzchar(names(settings)))) figure_stop("every setting has a name, as in `n = 30`")
  lapply(settings, function(value) {
    if (is.null(value) || is.list(value) || anyNA(value)) figure_stop("a setting is a number, a string, TRUE or FALSE, or several of one kind")
    if (length(value) == 1L) value else do.call(mantra_array, as.list(value))
  })
}

part_of <- function(value, class, label) {
  if (is.null(value)) return(NULL)
  if (!inherits(value, class)) figure_stop("`%s` is made by `%s()`", label, class)
  attributes(value) <- attributes(value)["names"]
  value
}

# ---- adding -------------------------------------------------------------------------------------

layer_geom <- function(geom, settings) {
  geom <- figure_one(geom, "geom")
  if (geom %in% figure_built_geoms) {
    figure_stop("a %s layer needs semantics that only a builder states: start from `mantra_plot_%s()` and edit its figure", geom,
      c(field = "slice", vector = "vectors", surface = "surface")[[geom]])
  }
  if (identical(geom, "reference")) figure_stop("a reference line is added by `figure_reference()`")
  figure_one(geom, "geom", names(figure_geoms))
  settings <- Filter(Negate(is.null), settings)
  wrong <- setdiff(names(settings), figure_geom_settings[[geom]])
  if (length(wrong)) figure_stop("%s is no setting of a %s layer", quoted(wrong), geom)
  if (identical(geom, "step")) settings$direction <- figure_one(or_default(settings$direction, "hv"), "direction", c("hv", "vh"))
  for (name in intersect(c("width", "baseline"), names(settings))) settings[[name]] <- figure_number(settings[[name]], name)
  c(list(kind = geom), settings)
}

new_layer_id <- function(figure, geom) {
  ids <- figure_layer_ids(figure)
  if (!geom %in% ids) return(geom)
  number <- 2L
  while (paste0(geom, "-", number) %in% ids) number <- number + 1L
  paste0(geom, "-", number)
}

free_layer_id <- function(figure, id, except = NULL) {
  id <- figure_one(id, "id")
  if (id %in% setdiff(figure_layer_ids(figure), except)) {
    figure_stop("there is already a layer `%s`; the layers are %s", id, quoted(figure_layer_ids(figure)))
  }
  id
}

# Puts a layer in its place and holds it to the rules; nothing is returned of a layer that breaks one.
insert_layer <- function(figure, layer, place) {
  if (!is.null(figure$spec$scene)) {
    figure_stop("this figure is a 3-D scene, whose layers are tied to its surface: none can be added here. Its names, opacity and order can be changed.")
  }
  out <- figure
  out$spec$layers <- do.call(mantra_array, append(unclass(figure$spec$layers), list(layer), after = place))
  hold_figure(out, figure)
}

add_layer <- function(figure, fn, geom, mapping, id = NULL, name = NULL, role = "other", table = NULL, before = NULL, after = NULL,
                      interval = NULL, stat = NULL, position = NULL, opacity = NULL, outline_opacity = NULL, in_legend = TRUE,
                      attached_to = NULL, direction = NULL, width = NULL, baseline = NULL) {
  check_figure(figure)
  geom_part <- layer_geom(geom, list(direction = direction, width = width, baseline = baseline))
  several <- length(figure_table_ids(figure)) > 1L
  table <- pick_table(figure, table)
  resolved <- resolve_aes(mapping, figure_find_table(figure, table))
  made <- if (is.null(id)) new_layer_id(figure, geom) else free_layer_id(figure, id)
  mapped <- Filter(Negate(is.na), unclass(resolved))
  mapped <- mapped[intersect(figure_aesthetics, names(mapped))]
  layer <- given(id = made, name = figure_one(or_default(name, or_default(mapped$y, made)), "name"),
    role = figure_one(role, "role", figure_roles), geom = geom_part, table = table, mapping = mapped,
    stat = part_of(stat, "fig_stat", "stat"), position = part_of(position, "fig_position", "position"),
    in_legend = if (!figure_flag(in_legend, "in_legend")) FALSE, interval = part_of(interval, "fig_interval", "interval"),
    attached_to = attached_to, opacity = if (!is.null(opacity)) figure_number(opacity, "opacity", 0, 1),
    outline_opacity = if (!is.null(outline_opacity)) figure_number(outline_opacity, "outline_opacity", 0, 1))
  out <- insert_layer(figure, layer, layer_place(figure, before, after))
  warn_marks(out, c("lines", "panels"), only = made)
  args <- c(if (identical(fn, "figure_layer")) list(geom), list(resolved), given(id = id, name = name,
    role = if (!identical(role, "other")) role, table = if (several) table, before = before, after = after, interval = interval,
    stat = stat, position = position, opacity = opacity, outline_opacity = outline_opacity, in_legend = if (!in_legend) FALSE,
    attached_to = attached_to, direction = direction, width = width, baseline = baseline))
  record_edit(out, fn, args)
}

#' Add a layer to a figure
#'
#' A layer draws the rows of one table as one kind of mark. Layers are drawn in order, so a layer
#' added last covers the ones before it. `before` and `after` put it elsewhere.
#'
#' `figure_layer()` adds a layer of any geometry. The other functions are the same with the geometry
#' chosen. A ribbon and an error bar need an `interval`, made by [fig_interval()].
#'
#' The id names the layer in other functions. The name is what the legend shows. The role says what
#' the marks stand for, and the theme gives every layer with the same role the same style. Changing
#' how the theme draws `predicted` therefore changes each layer with that role.
#'
#' @param figure A figure from [mantra_figure()].
#' @param geom The geometry: `"point"`, `"line"`, `"step"`, `"bar"`, `"tick"`, `"area"`, `"ribbon"`,
#'   `"error_bar"`, `"rect"`, `"segment"`, `"text"` or `"polygon"`.
#' @param mapping The columns it reads, from [fig_aes()].
#' @param interval What the interval is, from [fig_interval()].
#' @param id The layer's id. Without one, the geometry's name is used.
#' @param name The layer's name in the legend. Without one, the column mapped to `y`.
#' @param role What the marks stand for: `"observed"`, `"predicted"`, `"population_predicted"`,
#'   `"censored"`, `"excluded"`, `"missing"`, `"aggregate"`, `"dose"`, `"reset"`, `"event"`,
#'   `"covariate_measurement"`, `"iteration"`, `"rejected_iteration"`, `"failed"`, `"eigenvalue"`,
#'   `"estimate"`, `"simulated"`, `"observed_statistic"`, `"simulated_statistic"`, `"reference"`,
#'   `"distribution"` or `"other"`.
#' @param table The id of the table it draws. It can be left out while the figure has one table.
#' @param before,after The layer to draw it before or after: an id, or a choice by [fig_layer()].
#' @param stat,position Records of a statistic and of a position adjustment, from [fig_stat()] and
#'   [fig_position()].
#' @param opacity,outline_opacity Opacities from 0 to 1.
#' @param in_legend Whether the legend lists it.
#' @param attached_to The id of a layer this one belongs to, such as the line of an error bar.
#' @param direction For steps, `"hv"` (the value holds until the next `x`) or `"vh"`.
#' @param width,baseline For bars, their width and where they start. An area has a `baseline` too.
#' @param ... Any of the arguments of `figure_layer()` after `mapping`, by name.
#' @return The figure with the layer. The figure given is unchanged.
#' @seealso [figure_update()] to change a layer, and [figure_reference()] for lines that need no table.
#' @examples
#' visits <- read.csv(system.file("extdata", "figure", "profile.csv", package = "mantralite"))
#' cohort <- mantra_figure(visits, table = "visits") |>
#'   figure_points(fig_aes(x = hour, y = P01), id = "individual", name = "P01", role = "observed") |>
#'   figure_line(fig_aes(x = hour, y = median), id = "center", name = "Visit median",
#'     role = "observed_statistic", before = "individual") |>
#'   figure_ribbon(fig_aes(x = hour, ymin = p10, ymax = p90), id = "range",
#'     name = "10th to 90th percentile", role = "distribution", opacity = 0.23, before = "center",
#'     interval = fig_interval("Central 80% of concentrations measured at each visit",
#'       level = 0.8, source = "Empirical percentiles", scale = "natural"))
#' figure_layers(cohort)
#' @export
figure_layer <- function(figure, geom, mapping, id = NULL, name = NULL, role = "other", table = NULL, before = NULL, after = NULL,
                         interval = NULL, stat = NULL, position = NULL, opacity = NULL, outline_opacity = NULL, in_legend = TRUE,
                         attached_to = NULL, direction = NULL, width = NULL, baseline = NULL) {
  add_layer(figure, "figure_layer", geom, mapping, id, name, role, table, before, after, interval, stat, position, opacity,
    outline_opacity, in_legend, attached_to, direction, width, baseline)
}

#' @rdname figure_layer
#' @export
figure_points <- function(figure, mapping, ...) add_layer(figure, "figure_points", "point", mapping, ...)

#' @rdname figure_layer
#' @export
figure_line <- function(figure, mapping, ...) add_layer(figure, "figure_line", "line", mapping, ...)

#' @rdname figure_layer
#' @export
figure_step <- function(figure, mapping, ...) add_layer(figure, "figure_step", "step", mapping, ...)

#' @rdname figure_layer
#' @export
figure_ribbon <- function(figure, mapping, interval = NULL, ...) {
  add_layer(figure, "figure_ribbon", "ribbon", mapping, interval = interval, ...)
}

#' @rdname figure_layer
#' @export
figure_error_bars <- function(figure, mapping, interval = NULL, ...) {
  add_layer(figure, "figure_error_bars", "error_bar", mapping, interval = interval, ...)
}

#' @rdname figure_layer
#' @export
figure_bars <- function(figure, mapping, ...) add_layer(figure, "figure_bars", "bar", mapping, ...)

#' @rdname figure_layer
#' @export
figure_rects <- function(figure, mapping, ...) add_layer(figure, "figure_rects", "rect", mapping, ...)

#' @rdname figure_layer
#' @export
figure_segments <- function(figure, mapping, ...) add_layer(figure, "figure_segments", "segment", mapping, ...)

#' @rdname figure_layer
#' @export
figure_text <- function(figure, mapping, ...) add_layer(figure, "figure_text", "text", mapping, ...)

#' Add a reference line or band
#'
#' A reference needs no table. Give one of `x`, `y`, `band`, `identity`, or `slope` with `intercept`.
#' With facets, it is drawn in every panel.
#'
#' @inheritParams figure_layer
#' @param x,y Where a vertical or a horizontal line stands.
#' @param band The two ends of a band along `x`.
#' @param identity `TRUE` for the line of equality.
#' @param slope,intercept A sloping line.
#' @param opacity The opacity, from 0 to 1.
#' @return The figure with the reference.
#' @examples
#' visits <- read.csv(system.file("extdata", "figure", "profile.csv", package = "mantralite"))
#' mantra_figure(visits) |>
#'   figure_points(fig_aes(hour, P01), role = "observed") |>
#'   figure_reference(x = 8, id = "visit", before = "point")
#' @export
figure_reference <- function(figure, x = NULL, y = NULL, band = NULL, identity = FALSE, slope = NULL, intercept = NULL, id = NULL,
                             name = NULL, role = "reference", before = NULL, after = NULL, in_legend = TRUE, opacity = NULL) {
  check_figure(figure)
  asked <- c(x = !is.null(x), y = !is.null(y), band = !is.null(band), identity = figure_flag(identity, "identity"),
    slope = !is.null(slope) || !is.null(intercept))
  if (sum(asked) != 1L) figure_stop("give one of `x`, `y`, `band`, `identity = TRUE`, or `slope` with `intercept`")
  line <- switch(names(asked)[asked],
    x = list(kind = "vertical", x = figure_number(x, "x")), y = list(kind = "horizontal", y = figure_number(y, "y")),
    identity = list(kind = "identity"),
    slope = list(kind = "line", intercept = figure_number(or_default(intercept, 0), "intercept"), slope = figure_number(or_default(slope, 0), "slope")),
    band = {
      ends <- figure_numbers(band, "band", 2L)
      if (ends[[1]] >= ends[[2]]) figure_stop("`band` goes from the lower end to the higher")
      list(kind = "vertical_band", from = ends[[1]], to = ends[[2]])
    })
  words <- switch(line$kind, vertical = paste("x =", format(x)), horizontal = paste("y =", format(y)), identity = "Line of equality",
    line = "Reference line", vertical_band = sprintf("%s to %s", format(band[[1]]), format(band[[2]])))
  layer <- given(id = if (is.null(id)) new_layer_id(figure, "reference") else free_layer_id(figure, id),
    name = figure_one(or_default(name, words), "name"), role = figure_one(role, "role", figure_roles),
    geom = list(kind = "reference", line = line), in_legend = if (!figure_flag(in_legend, "in_legend")) FALSE,
    opacity = if (!is.null(opacity)) figure_number(opacity, "opacity", 0, 1))
  out <- insert_layer(figure, layer, layer_place(figure, before, after))
  record_edit(out, "figure_reference", given(x = x, y = y, band = band, identity = if (identity) TRUE, slope = slope, intercept = intercept,
    id = id, name = name, role = if (!identical(role, "reference")) role, before = before, after = after,
    in_legend = if (!in_legend) FALSE, opacity = opacity))
}

# ---- changing -----------------------------------------------------------------------------------

#' Change, copy, move or remove a layer
#'
#' These functions change one layer of a figure, your own or one from a `mantra_plot_*()` function.
#' Choose it by its id or with [fig_layer()]. If the choice matches no layer, or several, they are
#' listed and nothing is changed.
#'
#' * `figure_update()` changes what you give and keeps the rest. In `mapping`, only the columns
#'   named change. `NULL` takes an optional part away.
#' * `figure_duplicate()` copies a layer, with its table and its columns. It says how many rows the
#'   copy marks: a copy of a dense prediction line as points marks every point of the grid, not the
#'   visits.
#' * `figure_move()` changes the order in which layers are drawn.
#' * `figure_remove()` removes a layer and leaves its table. A layer that another belongs to is not
#'   removed.
#'
#' Mapping other bounds does not change what the `interval` says, and changing the interval's level
#' does not change the bounds. Both give a warning.
#'
#' @inheritParams figure_layer
#' @param layer The layer: its id, or a choice by [fig_layer()].
#' @param id The layer's new id. Layers attached to it follow. For a copy, the copy's id.
#' @param before,after The layer it is drawn before or after. A copy is otherwise drawn right after
#'   its original.
#' @param to `"top"` to draw the layer last, or `"bottom"` to draw it first.
#' @return The changed figure. The figure given is unchanged.
#' @examples
#' visits <- read.csv(system.file("extdata", "figure", "profile.csv", package = "mantralite"))
#' fig <- mantra_figure(visits) |>
#'   figure_line(fig_aes(hour, median), id = "center", role = "observed_statistic")
#'
#' marked <- fig |>
#'   figure_duplicate("center", id = "visits", geom = "point", name = "Median at visits") |>
#'   figure_update("visits", in_legend = FALSE)
#' figure_layers(marked)
#'
#' # The copy removed again.
#' figure_layers(figure_remove(marked, "visits"))
#' @export
figure_update <- function(figure, layer, id, name, role, geom, mapping, table, interval, stat, position, opacity, outline_opacity,
                          in_legend, attached_to, direction, width, baseline) {
  check_figure(figure)
  asked <- setdiff(names(as.list(match.call()))[-1], c("figure", "layer"))
  at <- pick_layer(figure, layer)
  if (!length(asked)) figure_stop("say what to change, such as `name = \"Visit median\"`")
  args <- list()
  for (field in asked) args[field] <- list(get(field))
  changed <- change_layer(figure, at, args)
  if ("mapping" %in% asked) args$mapping <- changed$resolved
  record_edit(changed$figure, "figure_update", c(list(layer), args))
}

change_layer <- function(figure, at, args) {
  item <- figure$spec$layers[[at]]
  before <- item
  whole <- figure
  asked <- names(args)
  needed <- intersect(asked[vapply(args, is.null, TRUE)], c("id", "name", "role", "geom", "mapping", "table", "in_legend"))
  if (length(needed)) figure_stop("%s cannot be taken away from a layer", quoted(needed))
  shape <- intersect(asked, c("geom", "mapping", "table", "direction", "width", "baseline", "interval", "stat", "position"))
  if (length(shape) && item$geom$kind %in% c(figure_built_geoms, "reference")) {
    figure_stop(if (identical(item$geom$kind, "reference")) {
      "`%s` is a reference: remove it and add another with `figure_reference()` to change its %s"
    } else {
      paste0("`%s` is a ", item$geom$kind, " layer, whose meaning its builder states: its %s cannot be changed here")
    }, item$id, paste(shape, collapse = ", "))
  }
  if (length(shape) && !is.null(item$graph_lift)) figure_stop("`%s` is drawn on a surface: its %s cannot be changed here", item$id, paste(shape, collapse = ", "))
  if ("geom" %in% asked) figure_one(args$geom, "geom")
  if (length(intersect(asked, c("geom", "direction", "width", "baseline")))) {
    kind <- or_default(args$geom, item$geom$kind)
    held <- if (identical(kind, item$geom$kind)) item$geom[setdiff(names(item$geom), "kind")] else list()
    held[intersect(asked, c("direction", "width", "baseline"))] <- args[intersect(asked, c("direction", "width", "baseline"))]
    item$geom <- layer_geom(kind, held)
  }
  if ("table" %in% asked) item$table <- pick_table(figure, args$table)
  resolved <- NULL
  if ("mapping" %in% asked) {
    resolved <- resolve_aes(args$mapping, figure_find_table(figure, item$table))
    mapped <- as.list(item$mapping)
    for (aesthetic in names(resolved)) mapped[[aesthetic]] <- if (!is.na(resolved[[aesthetic]])) resolved[[aesthetic]]
    item$mapping <- mapped
  }
  if ("name" %in% asked) item$name <- figure_one(args$name, "name")
  if ("role" %in% asked) item$role <- figure_one(args$role, "role", figure_roles)
  if ("interval" %in% asked) item$interval <- part_of(args$interval, "fig_interval", "interval")
  if ("stat" %in% asked) item$stat <- part_of(args$stat, "fig_stat", "stat")
  if ("position" %in% asked) item$position <- part_of(args$position, "fig_position", "position")
  for (field in intersect(asked, c("opacity", "outline_opacity"))) {
    item[[field]] <- if (!is.null(args[[field]])) figure_number(args[[field]], field, 0, 1)
  }
  if ("in_legend" %in% asked) item$in_legend <- if (!figure_flag(args$in_legend, "in_legend")) FALSE
  if ("attached_to" %in% asked) item$attached_to <- if (!is.null(args$attached_to)) figure$spec$layers[[pick_layer(figure, args$attached_to, "attached_to")]]$id
  if ("id" %in% asked) {
    item$id <- free_layer_id(figure, args$id, except = item$id)
    figure$spec$layers <- rename_layer(figure$spec$layers, before$id, item$id)
  }
  figure$spec$layers[[at]] <- item
  figure <- hold_figure(figure, whole)
  if (length(intersect(asked, c("geom", "mapping", "table")))) warn_marks(figure, "lines", only = item$id)
  bounds <- c("xmin", "xmax", "ymin", "ymax")
  if (!is.null(item$interval) && !"interval" %in% asked && !identical(before$mapping[bounds], item$mapping[bounds])) {
    warning(sprintf("`%s` has other bounds, and its interval still says \"%s\": give `interval` too if that changed", item$id, item$interval$description), call. = FALSE)
  }
  if (!is.null(before$interval$level) && !is.null(item$interval$level) && before$interval$level != item$interval$level &&
      identical(before$mapping[bounds], item$mapping[bounds]) && identical(before$table, item$table)) {
    warning(sprintf("the level of `%s` now says %s, and its bounds are the same columns as before: a label does not recalculate them",
      item$id, format(item$interval$level)), call. = FALSE)
  }
  list(figure = figure, resolved = resolved)
}

# What refers to a layer: one attached to it, and one drawn on it as a surface.
layer_users <- function(layers, id) {
  uses <- vapply(unclass(layers), function(item) identical(item$attached_to, id) || identical(item$graph_lift$surface, id), TRUE)
  vapply(unclass(layers)[uses], function(item) item$id, "")
}
rename_layer <- function(layers, from, to) {
  for (at in seq_along(layers)) {
    if (identical(layers[[at]]$attached_to, from)) layers[[at]]$attached_to <- to
    if (identical(layers[[at]]$graph_lift$surface, from)) layers[[at]]$graph_lift$surface <- to
  }
  layers
}

#' @rdname figure_update
#' @export
figure_duplicate <- function(figure, layer, id, geom = NULL, name = NULL, role = NULL, mapping = NULL, before = NULL, after = NULL) {
  check_figure(figure)
  at <- pick_layer(figure, layer)
  copy <- figure$spec$layers[[at]]
  source <- copy$id
  copy$id <- free_layer_id(figure, id)
  copy$name <- paste(copy$name, "(copy)")
  place <- if (is.null(before) && is.null(after)) at else layer_place(figure, before, after)
  out <- insert_layer(figure, copy, place)
  args <- given(geom = geom, name = name, role = role, mapping = mapping)
  if (length(args)) {
    changed <- change_layer(out, place + 1L, args)
    out <- changed$figure
    if (!is.null(mapping)) args$mapping <- changed$resolved
  }
  copy <- out$spec$layers[[place + 1L]]
  if (!is.null(copy$table)) {
    rows <- table_rows(figure_find_table(figure, copy$table))
    message(sprintf("`%s` marks %d row%s of the table `%s`, as `%s` does", copy$id, rows, if (rows == 1L) "" else "s", copy$table, source))
  }
  record_edit(out, "figure_duplicate", c(list(layer), list(id = id), args, given(before = before, after = after)))
}

#' @rdname figure_update
#' @export
figure_move <- function(figure, layer, before = NULL, after = NULL, to = NULL) {
  check_figure(figure)
  if (sum(!is.null(before), !is.null(after), !is.null(to)) != 1L) figure_stop("give one of `before`, `after` and `to`")
  at <- pick_layer(figure, layer)
  target <- if (!is.null(before)) pick_layer(figure, before, "before") else if (!is.null(after)) pick_layer(figure, after, "after")
  if (identical(target, at)) figure_stop("a layer cannot be moved beside itself")
  layers <- unclass(figure$spec$layers)
  moved <- layers[at]
  rest <- layers[-at]
  place <- if (!is.null(to)) {
    if (identical(figure_one(to, "to", c("top", "bottom")), "top")) length(rest) else 0L
  } else {
    target - (target > at) - !is.null(before)
  }
  figure$spec$layers <- do.call(mantra_array, append(rest, moved, after = place))
  record_edit(figure, "figure_move", c(list(layer), given(before = before, after = after, to = to)))
}

#' @rdname figure_update
#' @export
figure_remove <- function(figure, layer) {
  check_figure(figure)
  at <- pick_layer(figure, layer)
  id <- figure$spec$layers[[at]]$id
  users <- layer_users(figure$spec$layers, id)
  if (length(users)) {
    figure_stop("`%s` is not removed: %s belongs to it. Remove that first, or change its `attached_to` with `figure_update()`.", id, quoted(users))
  }
  figure$spec$layers <- do.call(mantra_array, unclass(figure$spec$layers)[-at])
  record_edit(figure, "figure_remove", list(layer))
}

# ---- looking ------------------------------------------------------------------------------------

#' Look at the layers and tables of a figure
#'
#' `figure_layers()` lists the layers in the order they are drawn. `figure_tables()` lists the
#' columns of each table, with the layers that draw them. `figure_table()` gives one table as a data
#' frame, which can be changed with any R function and put back with [figure_add_table()].
#'
#' @param figure A figure from [mantra_figure()], or a specification it can open.
#' @param table The table's id. It can be left out if the figure has one table.
#' @return A data frame. Of `figure_layers()`, one row for each layer, with its `id`, `name`, `role`,
#'   `geom`, `table`, the `rows` it draws, its `mapping`, and its `interval`. Of `figure_tables()`, one
#'   row for each column, with its `type`, `unit`, `role`, number of `missing` values, and the layers
#'   `used_by`.
#' @examples
#' visits <- read.csv(system.file("extdata", "figure", "profile.csv", package = "mantralite"))
#' fig <- mantra_figure(visits, table = "visits", units = c(hour = "h")) |>
#'   figure_points(fig_aes(hour, P01), role = "observed")
#' figure_layers(fig)
#' figure_tables(fig)
#' figure_table(fig)
#' @export
figure_layers <- function(figure) {
  figure <- mantra_figure(figure)
  layers <- unclass(figure$spec$layers)
  text <- function(get) vapply(layers, function(layer) or_default(get(layer), NA_character_), "")
  data.frame(
    order = seq_along(layers), id = text(function(layer) layer$id), name = text(function(layer) layer$name),
    role = text(function(layer) layer$role), geom = text(function(layer) layer$geom$kind), table = text(function(layer) layer$table),
    rows = vapply(layers, function(layer) {
      table <- if (!is.null(layer$table)) figure_find_table(figure, layer$table)
      if (is.null(table)) NA_integer_ else table_rows(table)
    }, 1L),
    mapping = vapply(layers, function(layer) {
      mapped <- Filter(Negate(is.null), as.list(layer$mapping))
      paste(names(mapped), unlist(mapped), sep = " = ", collapse = ", ")
    }, ""),
    in_legend = vapply(layers, function(layer) !identical(layer$in_legend, FALSE), TRUE),
    attached_to = text(function(layer) layer$attached_to),
    interval = text(function(layer) layer$interval$description)
  )
}

# The columns of a table that something in the figure names, each with the layers that do.
table_uses <- function(figure, id) {
  uses <- list()
  for (layer in unclass(figure$spec$layers)) {
    if (!identical(layer$table, id)) next
    named <- c(unlist(Filter(is.character, as.list(layer$mapping))), layer$vector$magnitude$column, layer$graph_lift$height_derivative)
    for (column in unique(named)) uses[[column]] <- c(uses[[column]], layer$id)
  }
  for (column in facet_columns(figure$spec$facet)) uses[[column]] <- c(uses[[column]], "(facet)")
  uses
}

#' @rdname figure_layers
#' @export
figure_tables <- function(figure) {
  figure <- mantra_figure(figure)
  rows <- lapply(unclass(figure$spec$tables), function(table) {
    uses <- table_uses(figure, table$id)
    columns <- unclass(table$columns)
    names <- table_names(table)
    data.frame(table = rep(table$id, length(columns)), rows = rep(table_rows(table), length(columns)), column = names,
      type = vapply(columns, function(column) column$values$kind, ""),
      unit = vapply(columns, function(column) or_default(column$unit, NA_character_), ""),
      role = vapply(columns, function(column) or_default(column$role, NA_character_), ""),
      missing = vapply(columns, function(column) sum(is.na(column_cells(column))), 1L),
      used_by = vapply(names, function(name) if (is.null(uses[[name]])) NA_character_ else paste(uses[[name]], collapse = ", "), "", USE.NAMES = FALSE))
  })
  empty <- data.frame(table = character(), rows = integer(), column = character(), type = character(), unit = character(),
    role = character(), missing = integer(), used_by = character())
  do.call(rbind, c(list(empty), rows))
}

#' @rdname figure_layers
#' @export
figure_table <- function(figure, table = NULL) {
  figure <- mantra_figure(figure)
  found <- figure_find_table(figure, pick_table(figure, table))
  columns <- unclass(found$columns)
  out <- lapply(columns, function(column) {
    cells <- column_cells(column)
    if (identical(column$values$kind, "category")) factor(bare(column$values$levels)[cells + 1L], levels = bare(column$values$levels)) else cells
  })
  names(out) <- table_names(found)
  # What a column is for, so that a table put back keeps it.
  attr(out, "mantra_columns") <- rlang::set_names(lapply(columns, function(column) given(role = column$role, unit = column$unit)), names(out))
  attr(out, "row.names") <- .set_row_names(table_rows(found))
  class(out) <- "data.frame"
  out
}

#' Add, replace or reduce the tables of a figure
#'
#' `figure_add_table()` adds a second table, which a layer then names with `table`. The tables need
#' not have the same rows: observations can be drawn over a simulation on another time grid, and
#' nothing is joined. `figure_prune()` removes what no layer draws.
#'
#' A specification holds all the values of its tables. Before sharing one, look at
#' [figure_tables()] and remove the columns that should not go with it.
#'
#' @inheritParams mantra_figure
#' @param figure A figure from [mantra_figure()].
#' @param data A data frame or the path of a CSV file.
#' @param id The table's id.
#' @param replace `TRUE` to replace the table that has this id. Every layer that draws it then draws
#'   the new one, and a message names them. The new table needs the columns they map.
#' @param columns The columns to remove, by name. Without it, those that no layer and no facet uses,
#'   except the ones that identify a record (`subject`, `endpoint`, `replicate`, `source_row`,
#'   `label`).
#' @param identity `TRUE` to remove unused columns that identify a record too.
#' @return The changed figure.
#' @examples
#' visits <- read.csv(system.file("extdata", "figure", "profile.csv", package = "mantralite"))
#' visit8 <- visits[visits$hour == 8, ]
#' visit8$caption <- sprintf("P01: %.3f mg/L", visit8$P01)
#'
#' fig <- mantra_figure(visits, table = "visits") |>
#'   figure_points(fig_aes(hour, P01), role = "observed") |>
#'   figure_add_table(visit8, id = "at-eight") |>
#'   figure_text(fig_aes(hour, P01, label = caption), table = "at-eight", in_legend = FALSE)
#' figure_tables(figure_prune(fig))
#' @export
figure_add_table <- function(figure, data, id, units = NULL, roles = NULL, replace = FALSE) {
  check_figure(figure)
  said <- substitute(data)
  id <- figure_one(id, "id")
  held <- id %in% figure_table_ids(figure)
  if (held && !isTRUE(replace)) {
    figure_stop("there is already a table `%s`, drawn by %s; give another id, or `replace = TRUE`", id, drawn_by(figure, id))
  }
  if (!is.data.frame(data) && !(is.character(data) && length(data) == 1L)) figure_stop("`data` is a data frame or the path of a CSV file")
  out <- figure_hold_table(figure, data, id, units, roles)
  if (held) {
    lost <- setdiff(names(table_uses(out, id)), c(table_names(figure_find_table(out, id)), facet_columns(out$spec$facet)))
    if (length(lost)) figure_stop("the new table `%s` has no column %s, which %s maps. Nothing was changed.", id, quoted(lost), drawn_by(figure, id))
    out <- hold_figure(out, figure)
    message(sprintf("the table `%s` is replaced for %s", id, drawn_by(figure, id)))
  }
  source <- if (is.character(data)) data else if (is.symbol(said) && !startsWith(as.character(said), ".frame")) said else as.name(make.names(id))
  args <- c(list(id = id), given(units = if (length(units)) unlist(units), roles = if (length(roles)) unlist(roles), replace = if (held) TRUE))
  record_edit(out, "figure_add_table", args, frame = list(id = id, data = data, source = source))
}

drawn_by <- function(figure, id) {
  layers <- unclass(figure$spec$layers)
  ids <- vapply(layers[vapply(layers, function(layer) identical(layer$table, id), TRUE)], function(layer) layer$id, "")
  if (length(ids)) paste0(if (length(ids) == 1L) "the layer " else "the layers ", quoted(ids)) else "no layer"
}

#' @rdname figure_add_table
#' @export
figure_prune <- function(figure, columns = NULL, table = NULL, identity = FALSE) {
  check_figure(figure)
  ids <- if (is.null(table)) figure_table_ids(figure) else pick_table(figure, table)
  if (!is.null(columns) && !is.character(columns)) figure_stop("`columns` holds column names")
  lost <- setdiff(columns, unlist(lapply(ids, function(id) table_names(figure_find_table(figure, id)))))
  if (length(lost)) figure_stop("there is no column %s in %s", quoted(lost), quoted(ids))
  named <- unlist(lapply(unclass(figure$spec$layers), function(layer) layer$stat$source_table))
  kept <- lapply(unclass(figure$spec$tables), function(item) {
    if (!item$id %in% ids) return(item)
    uses <- names(table_uses(figure, item$id))
    drawn <- any(vapply(unclass(figure$spec$layers), function(layer) identical(layer$table, item$id), TRUE))
    if (is.null(columns) && !drawn && !item$id %in% named) return(NULL)
    going <- vapply(unclass(item$columns), function(column) {
      if (!is.null(columns)) return(column$name %in% columns)
      !column$name %in% uses && (isTRUE(identity) || or_default(column$role, "value") == "value")
    }, TRUE)
    used <- intersect(table_names(item)[going], uses)
    if (length(used)) figure_stop("%s of `%s` is drawn by %s and is not removed", quoted(used), item$id, quoted(unique(unlist(table_uses(figure, item$id)[used]))))
    item$columns <- do.call(mantra_array, unclass(item$columns)[!going])
    if (!length(item$columns)) NULL else item
  })
  figure$spec$tables <- do.call(mantra_array, Filter(Negate(is.null), kept))
  record_edit(figure, "figure_prune", given(columns = columns, table = table, identity = if (isTRUE(identity)) TRUE))
}
