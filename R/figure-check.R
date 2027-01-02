# A figure checked, written, and said as R code.

ask_mantra <- function(text) {
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)
  writeLines(text, path, useBytes = TRUE)
  tryCatch(suppressWarnings(mantra_plot_validate(path)), error = function(error) error)
}

# ---- MANTRA's rules that need no executable -----------------------------------------------------

no_problems <- function() data.frame(path = character(), message = character())

# What `mantra plot validate` says of a table, a layer, a scale or a facet, by the same paths. A
# scene, a frame axis, a field and a vector are left to MANTRA.
spec_problems <- function(spec) {
  paths <- messages <- character()
  add <- function(path, ...) {
    paths[[length(paths) + 1L]] <<- path
    messages[[length(messages) + 1L]] <<- sprintf(...)
  }
  tables <- unclass(spec$tables)
  layers <- unclass(spec$layers)
  ids <- vapply(tables, function(table) or_default(table$id, ""), "")
  for (t in which(duplicated(ids))) add(sprintf("tables[%d]", t - 1L), "duplicate table id `%s`", ids[[t]])
  for (t in seq_along(tables)) {
    names <- table_names(tables[[t]])
    for (c in seq_along(names)) {
      at <- sprintf("tables[%d].columns[%d]", t - 1L, c - 1L)
      column <- tables[[t]]$columns[[c]]
      if (names[[c]] %in% names[seq_len(c - 1L)]) add(at, "duplicate column `%s`", names[[c]])
      if (length(column_cells(column)) != table_rows(tables[[t]])) {
        add(at, "column `%s` has %d rows where the table has %d", names[[c]], length(column_cells(column)), table_rows(tables[[t]]))
      }
      if (identical(column$values$kind, "category") && any(column_cells(column) >= length(column$values$levels), na.rm = TRUE)) {
        add(at, "a code of `%s` has no level (there are %d)", names[[c]], length(column$values$levels))
      }
    }
  }
  on_scale <- function(at, name, column, scale, what) {
    numeric <- identical(column$values$kind, "number")
    if (identical(scale$kind, "continuous")) {
      if (!numeric) add(at, "`%s` is a %s column on a continuous %s", name, column$values$kind, what)
    } else if (numeric) {
      add(at, "`%s` is a number column on a discrete %s", name, what)
    } else {
      lost <- setdiff(stats::na.omit(unique(column_text(column))), array_text(scale$levels))
      if (length(lost)) add(at, "`%s` is not a level of the %s", lost[[1]], what)
    }
  }
  layer_ids <- vapply(layers, function(layer) or_default(layer$id, ""), "")
  for (l in seq_along(layers)) {
    layer <- layers[[l]]
    path <- sprintf("layers[%d]", l - 1L)
    geom <- or_default(layer$geom$kind, "")
    if (layer_ids[[l]] %in% layer_ids[seq_len(l - 1L)]) add(path, "duplicate layer id `%s`", layer_ids[[l]])
    if (identical(geom, "reference")) {
      if (!is.null(layer$table)) add(path, "a reference line reads no table")
      next
    }
    if (is.null(layer$table)) {
      add(path, "a %s layer needs a table", geom)
      next
    }
    at <- match(layer$table, ids)
    if (is.na(at)) {
      add(path, "no table `%s`", layer$table)
      next
    }
    mapped <- Filter(Negate(is.null), as.list(layer$mapping))
    for (need in setdiff(figure_geoms[[geom]], names(mapped))) add(sprintf("%s.mapping.%s", path, need), "a %s layer maps `%s`", geom, need)
    for (aesthetic in names(mapped)) {
      name <- mapped[[aesthetic]]
      here <- sprintf("%s.mapping.%s", path, aesthetic)
      column <- table_column(tables[[at]], name)
      if (is.null(column)) {
        add(here, "table `%s` has no column `%s`", layer$table, name)
      } else if (aesthetic %in% c("x_offset", "y_offset")) {
        if (!identical(column$values$kind, "number")) add(here, "`%s` is a %s column; an offset is a number", name, column$values$kind)
      } else if (identical(aesthetic, "fill")) {
        if (is.null(spec$fill)) add(here, "a fill is mapped, so the figure declares its fill scale") else on_scale(here, name, column, spec$fill, "fill scale")
      } else if (aesthetic %in% axis_aesthetics$x) {
        on_scale(here, name, column, spec$x, "scale")
      } else if (aesthetic %in% axis_aesthetics$y) {
        on_scale(here, name, column, spec$y, "scale")
      }
    }
    has <- function(...) all(c(...) %in% names(mapped))
    if (identical(geom, "error_bar") && !has("xmin", "xmax") && !has("ymin", "ymax")) {
      add(paste0(path, ".mapping"), "an error bar maps `xmin` and `xmax`, or `ymin` and `ymax`")
    }
    if (!is.null(layer$attached_to) && !layer$attached_to %in% layer_ids) add(paste0(path, ".attached_to"), "no layer `%s`", layer$attached_to)
    ranged <- any(c("xmin", "xmax", "ymin", "ymax") %in% names(mapped)) && !geom %in% c("rect", "segment", "vector")
    if ((ranged || geom %in% c("ribbon", "error_bar")) && is.null(layer$interval)) {
      add(paste0(path, ".interval"), "an interval is drawn, so the layer says what it is: give `interval`, made by `fig_interval()`")
    }
    region <- geom %in% c("ribbon", "area", "bar", "rect", "polygon", "field", "surface")
    if (identical(as.numeric(layer$opacity), 0)) {
      if (!region) add(paste0(path, ".opacity"), "a mark that is not a filled region, fully transparent, draws nothing")
      if (identical(as.numeric(layer$outline_opacity), 0)) add(path, "a fill and an outline both fully transparent draw nothing")
    }
  }
  for (variable in facet_variables(spec$facet)) {
    carried <- Filter(Negate(is.null), lapply(tables, table_column, name = variable$column))
    if (!length(carried)) add("facet", "no table carries the facet column `%s`", variable$column)
    for (column in carried) {
      if (identical(column$values$kind, "number")) {
        add("facet", "the facet column `%s` is a number column: make it a factor or text", variable$column)
        next
      }
      lost <- setdiff(stats::na.omit(unique(column_text(column))), array_text(variable$levels))
      if (length(lost)) add("facet", "`%s` of `%s` is not one of the facet's levels", lost[[1]], variable$column)
    }
  }
  if (!is.null(spec$aspect) && is.null(spec$scene)) {
    kinds <- c(spec$x$kind, spec$y$kind)
    if ("discrete" %in% kinds) add("aspect", "an `equal` aspect needs continuous scales")
    if (!identical(or_default(spec$x$transform, "linear"), or_default(spec$y$transform, "linear"))) add("aspect", "an `equal` aspect needs one transform on both axes")
    if (!is.null(spec$facet) && !or_default(spec$facet$scales, "fixed") == "fixed") add("aspect", "an `equal` aspect needs one domain in every panel")
  }
  data.frame(path = paths, message = messages)
}

# A path of the specification as the layer, the table and the field it means.
explain_problems <- function(found, spec) {
  layers <- unclass(spec$layers)
  tables <- unclass(spec$tables)
  index <- function(path, what) {
    hit <- regmatches(path, regexec(sprintf("^%s\\[([0-9]+)\\]", what), path))[[1]]
    if (length(hit)) as.integer(hit[[2]]) + 1L else NA_integer_
  }
  layer <- table <- field <- rep(NA_character_, nrow(found))
  for (row in seq_len(nrow(found))) {
    path <- found$path[[row]]
    l <- index(path, "layers")
    t <- index(path, "tables")
    if (!is.na(l) && l <= length(layers)) {
      layer[[row]] <- or_default(layers[[l]]$id, NA_character_)
      table[[row]] <- or_default(layers[[l]]$table, NA_character_)
    } else if (!is.na(t) && t <= length(tables)) {
      table[[row]] <- or_default(tables[[t]]$id, NA_character_)
    }
    rest <- sub("^(layers|tables)\\[[0-9]+\\][.]?", "", path)
    rest <- sub("^mapping[.]", "", rest)
    if (nzchar(rest)) field[[row]] <- rest
  }
  data.frame(layer = layer, table = table, field = field, message = found$message, path = found$path)
}

problem_lines <- function(problems) {
  if (is.null(problems$layer)) problems <- cbind(problems, layer = NA_character_, table = NA_character_, field = NA_character_)
  vapply(seq_len(nrow(problems)), function(row) {
    one <- problems[row, ]
    place <- c(if (!is.na(one$layer)) sprintf("layer `%s`", one$layer), if (!is.na(one$table)) sprintf("table `%s`", one$table),
      if (is.na(one$layer) && is.na(one$table) && !is.na(one$field)) one$field)
    paste0(paste(place, collapse = ", "), if (length(place)) ": ", one$message)
  }, "")
}

# A figure after an edit, or an error that names what the edit broke. What was wrong before it is
# not its doing.
hold_figure <- function(figure, before) {
  told <- function(one) {
    spec <- finish_figure(one)
    explain_problems(spec_problems(spec), spec)
  }
  now <- told(figure)
  if (!nrow(now)) return(figure)
  was <- told(before)
  fresh <- now[!paste(now$layer, now$field, now$message) %in% paste(was$layer, was$field, was$message), , drop = FALSE]
  if (nrow(fresh)) {
    stop(structure(class = c("mantra_figure_error", "error", "condition"), list(
      message = paste0(paste(problem_lines(fresh), collapse = "\n"), "\nNothing was changed."), call = NULL, problems = fresh)))
  }
  figure
}

# ---- what is allowed and may not be meant -------------------------------------------------------

no_warnings <- function() data.frame(layer = character(), message = character())

# Of the layers that are not as the figure was opened: one that joins several records' owners, and
# one drawn in every panel.
mark_warnings <- function(figure, kinds = c("lines", "panels"), only = NULL) {
  out <- list(no_warnings())
  was <- unclass(figure$base$layers)
  opened <- length(figure$base$tables) > 0L
  same_facet <- identical(figure$spec$facet, figure$base$facet)
  facets <- facet_columns(figure$spec$facet)
  for (layer in unclass(figure$spec$layers)) {
    if (!is.null(only) && !layer$id %in% only) next
    table <- if (!is.null(layer$table)) figure_find_table(figure, layer$table)
    if (is.null(table)) next
    as_opened <- opened && any(vapply(was, identical, TRUE, layer))
    add <- function(...) out[[length(out) + 1L]] <<- data.frame(layer = layer$id, message = sprintf(...))
    if ("lines" %in% kinds && !as_opened && layer$geom$kind %in% c("line", "step", "area", "ribbon")) {
      joined <- line_joins(layer, table, facets)
      if (!is.null(joined)) add("%s", joined)
    }
    if ("panels" %in% kinds && length(facets) && !(as_opened && same_facet)) {
      lost <- setdiff(facets, table_names(table))
      if (length(lost)) add("its table `%s` has no column %s, so it is drawn in every panel", table$id, quoted(lost))
    }
  }
  do.call(rbind, out)
}

line_joins <- function(layer, table, facets) {
  rows <- table_rows(table)
  if (rows < 2L) return(NULL)
  text <- function(name) {
    column <- if (!is.null(name)) table_column(table, name)
    if (is.null(column)) rep("", rows) else if (identical(column$values$kind, "number")) as.character(column_cells(column)) else column_text(column)
  }
  group <- do.call(paste, c(list(text(layer$mapping$group)), lapply(facets, text), sep = "\r"))
  for (column in unclass(table$columns)) {
    if (!or_default(column$role, "value") %in% c("subject", "endpoint", "replicate")) next
    if (any(tapply(text(column$name), group, function(values) length(unique(values)) > 1L))) {
      return(sprintf("one line joins several values of `%s`: map `group` to a column that tells them apart", column$name))
    }
  }
  # Without roles, a line that starts again at an earlier x is the sign of several series in one.
  x <- if (is.null(layer$mapping$group)) table_column(table, layer$mapping$x)
  if (is.null(x) || !identical(x$values$kind, "number")) return(NULL)
  again <- any(tapply(column_cells(x), group, function(values) {
    values <- stats::na.omit(values)
    any(diff(values) < 0) && anyDuplicated(values) > 0L
  }))
  if (isTRUE(again)) "its `x` goes back and repeats values: if the table holds several participants or endpoints, map `group`"
}

warn_marks <- function(figure, kinds, only = NULL) {
  found <- mark_warnings(figure, kinds, only)
  for (row in seq_len(nrow(found))) warning(sprintf("`%s`: %s", found$layer[[row]], found$message[[row]]), call. = FALSE)
}

# ---- finishing ----------------------------------------------------------------------------------

figure_text_of <- function(figure, parent = FALSE) {
  spec <- finish_figure(figure)
  if (length(figure$edits) || !identical(figure$start$kind, "spec")) spec$provenance <- figure_provenance(figure, parent)
  for (field in c("notes", "panel_notes", "annotations", "extensions")) if (!length(spec[[field]])) spec[[field]] <- NULL
  profile_json(spec)
}

# Who wrote the figure. An edited one names the builder's figure among its sources.
figure_provenance <- function(figure, parent) {
  held <- or_default(figure$spec$provenance, list())
  if (identical(figure$start$kind, "spec")) {
    digest <- if (parent && mantra_cli_available()) {
      answer <- ask_mantra(profile_json(finish_figure(new_figure(figure$base, figure$start))))
      if (!inherits(answer, "error")) answer$digest
    }
    if (!is.null(digest) && !startsWith(digest, "sha256:")) digest <- paste0("sha256:", digest)
    held$sources <- do.call(mantra_array, c(unclass(held$sources), list(given(kind = "plot_spec", id = figure$base$provenance$builder$name, digest = digest))))
  }
  held$builder <- list(name = "mantralite", version = figure_version())
  held
}
figure_version <- function() as.character(utils::packageVersion("mantralite"))

#' Finish a figure
#'
#' `figure_spec()` gives the specification of a figure, for [mantra_plot_validate()],
#' [mantra_plot_render()] and any other function that reads one. `as.character()` gives the same
#' as JSON text, to save with `writeLines()`.
#'
#' The specification names mantralite as its builder. The sources that MANTRA recorded are kept, and
#' the figure that was edited is added to them, with its digest if the executable is installed.
#'
#' Styles are not part of a figure. A theme decides how each role is drawn: see
#' [mantra_plot_theme()].
#'
#' @param figure A figure from [mantra_figure()].
#' @return The specification, as the other `mantra_plot_*()` functions return it.
#' @examples
#' visits <- read.csv(system.file("extdata", "figure", "profile.csv", package = "mantralite"))
#' fig <- mantra_figure(visits) |> figure_points(fig_aes(hour, P01), role = "observed")
#' spec <- figure_spec(fig)
#' spec$layers[[1]]$mapping
#' @export
figure_spec <- function(figure) {
  check_figure(figure)
  spec <- finish_figure(figure)
  found <- explain_problems(spec_problems(spec), spec)
  if (nrow(found)) figure_stop("%s", paste(c("the figure is not ready:", paste0("  ", problem_lines(found))), collapse = "\n"))
  figure_result(figure_text_of(figure, parent = TRUE))
}

# With its text, so that a command is given every digit.
figure_result <- function(text) {
  structure(jsonlite::fromJSON(text, simplifyVector = FALSE), class = "mantra_result", json = text, command = "figure specification")
}

#' @export
as.character.mantra_figure <- function(x, ...) figure_text_of(x)

#' @export
as.list.mantra_figure <- function(x, ...) figure_result(figure_text_of(x))

#' Check a figure
#'
#' Checks a figure and explains each problem by the layer, table and field it is in. The rules for
#' tables, layers, axes and panels are checked in R. If the MANTRA executable is installed, it
#' checks the whole specification too, and its answer decides.
#'
#' A warning is about a figure that can be drawn and may not show what you mean: a line that joins
#' several participants, or a layer drawn in every panel because its table lacks the facet column.
#'
#' @param figure A figure from [mantra_figure()], or a specification it can open.
#' @param native Whether to ask the executable. Without a value, it is asked if it is installed.
#' @return A `mantra_figure_check`: a list with `passed`, `problems` and `warnings` as data frames,
#'   whether MANTRA checked it (`native`), and then the figure's `digest` and number of `panels`.
#' @examples
#' visits <- read.csv(system.file("extdata", "figure", "profile.csv", package = "mantralite"))
#' fig <- mantra_figure(visits) |> figure_points(fig_aes(hour, P01), role = "observed")
#' figure_check(fig, native = FALSE)
#' @export
figure_check <- function(figure, native = NULL) {
  figure <- mantra_figure(figure)
  spec <- finish_figure(figure)
  found <- spec_problems(spec)
  native <- if (is.null(native)) mantra_cli_available() else figure_flag(native, "native")
  answer <- NULL
  if (native) {
    answer <- ask_mantra(figure_text_of(figure))
    if (inherits(answer, "error")) {
      theirs <- data.frame(path = "", message = conditionMessage(answer))
    } else {
      theirs <- do.call(rbind, c(list(no_problems()), lapply(answer$problems, split_problem)))
    }
    # The same finding is said once, in the words used here.
    found <- rbind(found, theirs[!theirs$path %in% found$path, , drop = FALSE])
  }
  passed <- !nrow(found) && (!native || isTRUE(answer$valid))
  structure(list(passed = passed, problems = explain_problems(found, spec), warnings = mark_warnings(figure), native = native,
    digest = if (native && passed) answer$digest, panels = if (native && passed) answer$panels), class = "mantra_figure_check")
}

split_problem <- function(one) {
  if (is.list(one)) return(data.frame(path = or_default(one$path, ""), message = or_default(one$message, "")))
  hit <- regmatches(one, regexec("^([A-Za-z_]+[A-Za-z0-9_.]*(?:\\[[0-9]+\\][A-Za-z0-9_.]*)*): (.*)$", one, perl = TRUE))[[1]]
  if (length(hit)) data.frame(path = hit[[2]], message = hit[[3]]) else data.frame(path = "", message = one)
}

#' @export
print.mantra_figure_check <- function(x, ...) {
  cat("<figure check> ", if (x$passed) "the figure can be drawn" else "not ready", if (!x$native) " (checked without MANTRA)", "\n", sep = "")
  if (nrow(x$problems)) cat(paste0("  ", problem_lines(x$problems), "\n"), sep = "")
  if (nrow(x$warnings)) cat(sprintf("  warning, layer `%s`: %s\n", x$warnings$layer, x$warnings$message), sep = "")
  invisible(x)
}

# ---- as R code, and on another figure -----------------------------------------------------------

#' Write a figure as R code, or repeat its edits on another
#'
#' `figure_code()` returns the calls that build the figure again, as text. They are run and compared
#' with the figure before they are returned. `figure_reapply()` repeats the edits on another figure,
#' such as the same diagnostic of a new fit. If a choice of a layer no longer finds exactly one, it
#' stops and names the edit.
#'
#' A plotset that is drawn again does not include edits made here. Keep the code, or use
#' `figure_reapply()`, to make them again.
#'
#' @param figure A figure from [mantra_figure()].
#' @param source What the code starts from: a file's path, or the name of an R object given with
#'   [as.name()]. Without it, the name or path the figure was started with.
#' @param tables Names or paths for the added tables, as a list with the tables' ids as names.
#' @param to The figure to edit: a specification, the result of a `mantra_plot_*()` function, or new
#'   data if the figure was started from data.
#' @return `figure_code()` returns the code, one string. `figure_reapply()` returns a `mantra_figure`.
#' @examples
#' visits <- read.csv(system.file("extdata", "figure", "profile.csv", package = "mantralite"))
#' fig <- mantra_figure(visits, title = "P01") |>
#'   figure_line(fig_aes(hour, median), id = "center") |>
#'   figure_update("center", name = "Visit median")
#' cat(figure_code(fig))
#'
#' # The same figure of the first four visits.
#' figure_reapply(fig, to = visits[1:4, ])
#' @export
figure_code <- function(figure, source = NULL, tables = list()) {
  check_figure(figure)
  again <- run_edits(figure, start_again(figure))
  if (!identical(figure_text_of(again), figure_text_of(figure))) figure_stop("this figure cannot be written as R code; save its specification with `as.character()`")
  lost <- setdiff(names(tables), vapply(figure$frames, function(frame) frame$id, ""))
  if (length(lost)) figure_stop("`tables`: no table %s was added", quoted(lost))
  first <- rlang::call2("mantra_figure", !!!Filter(Negate(is.null), list(or_default(source, figure$start$source))), !!!lapply(figure$start$args, as_code))
  steps <- lapply(figure$edits, function(call) {
    args <- as.list(call)
    key <- if (length(args) > 1L && is.symbol(args[[2]])) as.character(args[[2]]) else ""
    if (key %in% names(figure$frames)) {
      frame <- figure$frames[[key]]
      args[[2]] <- or_default(tables[[frame$id]], frame$source)
    }
    as.call(args)
  })
  paste(c(r_text(first), vapply(steps, r_text, "", indent = "  ")), collapse = " |>\n  ")
}

start_again <- function(figure) {
  out <- figure
  out$spec <- figure$base
  out$edits <- out$frames <- list()
  out$labels <- or_default(figure$base_labels, list())
  out
}

run_edits <- function(figure, onto) {
  for (at in seq_along(figure$edits)) {
    here <- new.env(parent = topenv())
    for (key in names(figure$frames)) assign(key, figure$frames[[key]]$data, envir = here)
    here$.made <- onto
    call <- figure$edits[[at]]
    count <- length(onto$frames)
    onto <- tryCatch(
      withCallingHandlers(eval(as.call(append(as.list(call), list(quote(.made)), after = 1L)), here),
        message = function(m) invokeRestart("muffleMessage"), warning = function(w) invokeRestart("muffleWarning")),
      mantra_figure_error = function(error) figure_stop("edit %d, `%s`: %s", at, r_text(call, width = 1000L), conditionMessage(error)))
    if (length(onto$frames) > count) {
      key <- as.character(as.list(call)[[2]])
      onto$frames[[length(onto$frames)]]$source <- figure$frames[[key]]$source
    }
  }
  onto
}

#' @rdname figure_code
#' @export
figure_reapply <- function(figure, to) {
  check_figure(figure)
  said <- substitute(to)
  if (is.data.frame(to) || (is.character(to) && length(to) == 1L && grepl("[.]csv$", to, ignore.case = TRUE))) {
    if (!identical(figure$start$kind, "data")) figure_stop("this figure was started from a specification: give `to` another one")
    onto <- do.call(mantra_figure, c(list(to), figure$start$args))
  } else {
    onto <- mantra_figure(to)
  }
  onto$start$source <- if (is.character(to) && length(to) == 1L && !grepl("^[[:space:]]*[{]", to)) to else if (is.symbol(said)) said else onto$start$source
  out <- run_edits(figure, onto)
  warn_marks(out, c("lines", "panels"))
  out
}
