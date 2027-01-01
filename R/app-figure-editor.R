# The figure editor of mantra_app(). The page holds where a figure starts and the list of its edits,
# and sends both with each request; the edits are run here through the functions of R/figure*.R, so
# the page, the saved file and the copied R say one thing. Undo is a shorter list.
#
# An edit is a name and values, never code: the name is one of `app_fig_actions()`, each value is
# read by its declared type, and a column must be one of the table's.
#
# A project records the figures MANTRA's builders drew of its runs, and no others. An edited figure
# is kept beside the projects, in `.mantralite/figures/<name>/`: the specification, where it
# started, its edits and the R code that makes it. Nothing of a project is written.

app_fig_schema <- "mantralite.figure/v1"
app_fig_kinds <- c("data", "project", "spec", "saved")

# What an edit may say: the function, and its arguments by the type they are read as.
app_fig_actions <- function() {
  described <- c(name = "text", role = "text", opacity = "number", outline_opacity = "number", in_legend = "flag")
  built <- c(stat = "stat", position = "position", direction = "text", width = "number", baseline = "number", attached_to = "text", interval = "interval")
  place <- c(before = "text", after = "text")
  scale <- c(label = "text", unit = "text", transform = "text", limits = "numbers", breaks = "numbers", reverse = "flag", levels = "texts")
  list(
    add = list(fn = "figure_layer", args = c(geom = "text", mapping = "mapping", id = "text", table = "text", described, built, place)),
    reference = list(fn = "figure_reference", args = c(x = "number", y = "number", band = "numbers", identity = "flag", slope = "number", intercept = "number",
      id = "text", described[c("name", "role", "in_legend", "opacity")], place)),
    update = list(fn = "figure_update", args = c(layer = "text", id = "text", geom = "text", mapping = "mapping", table = "text", described, built)),
    duplicate = list(fn = "figure_duplicate", args = c(layer = "text", id = "text", geom = "text", name = "text", role = "text", place)),
    move = list(fn = "figure_move", args = c(layer = "text", place, to = "text")),
    remove = list(fn = "figure_remove", args = c(layer = "text")),
    table = list(fn = "figure_add_table", args = c(data = "data", id = "text", units = "named", roles = "named", replace = "flag")),
    prune = list(fn = "figure_prune", args = c(columns = "texts", table = "text", identity = "flag")),
    x = list(fn = "figure_x", args = scale), y = list(fn = "figure_y", args = scale),
    fill = list(fn = "figure_fill", args = c(scale[c("label", "unit", "limits", "breaks", "levels", "transform")], palette = "text", midpoint = "number")),
    facet = list(fn = "figure_facet", args = c(cols = "column", rows = "column", wrap = "columns", columns = "number", scales = "text", empty = "text",
      labels = "named", levels = "orders")),
    labels = list(fn = "figure_labels", args = c(title = "text", analysis = "text", notes = "texts", aspect = "text", annotations = "text", panel_notes = "text")),
    annotate = list(fn = "figure_annotate", args = c(text = "text", x = "number", y = "number", panel = "named"))
  )
}
# The helper of each geometry, so that the copied R reads as one writes it.
app_fig_helpers <- c(point = "figure_points", line = "figure_line", step = "figure_step", ribbon = "figure_ribbon", error_bar = "figure_error_bars",
  bar = "figure_bars", rect = "figure_rects", segment = "figure_segments", text = "figure_text")

app_fig_value <- function(value, type, label) {
  if (is.null(value)) return(NULL)
  bad <- function(what) app_stop(422L, "BAD_EDIT", sprintf("`%s` is %s.", label, what))
  text <- function(one) {
    if (!is.character(one) || length(one) != 1L || is.na(one) || nchar(one) > 2000L) bad("a text of at most 2000 characters")
    one
  }
  number <- function(one) {
    found <- if (is.character(one) || is.numeric(one)) suppressWarnings(as.numeric(one))
    if (length(found) != 1L || !is.finite(found)) bad("a number")
    found
  }
  many <- function(read, kind) vapply(as.list(value), read, kind, USE.NAMES = FALSE)
  named <- function() {
    if (!is.list(value) || (length(value) && is.null(names(value)))) bad("a value for each name")
    value
  }
  settings <- function(one) {
    held <- lapply(as.list(one), function(setting) if (is.list(setting)) unlist(setting) else setting)
    if (!length(held)) NULL else held
  }
  parts <- function(allowed) {
    given <- named()
    if (length(setdiff(names(given), allowed))) bad(paste("made of", quoted(allowed)))
    Filter(Negate(is.null), given)
  }
  switch(type,
    text = text(value), number = number(value),
    flag = if (is.logical(value) && length(value) == 1L && !is.na(value)) value else bad("true or false"),
    numbers = many(number, 1), texts = many(text, ""),
    named = { given <- named(); rlang::set_names(vapply(given, text, ""), names(given)) },
    orders = lapply(named(), function(one) vapply(as.list(one), text, "", USE.NAMES = FALSE)),
    column = rlang::sym(text(value)),
    columns = { names <- many(text, ""); if (length(names) == 1L) rlang::sym(names) else rlang::call2("c", !!!rlang::syms(names)) },
    mapping = {
      given <- named()
      if (length(setdiff(names(given), figure_aesthetics))) bad(paste("a column for each of", quoted(figure_aesthetics)))
      rlang::inject(fig_aes(!!!lapply(given, function(column) if (!is.null(column)) rlang::sym(text(column)))))
    },
    interval = {
      given <- parts(c("description", "level", "source", "scale", "qualification", "reason"))
      if (!is.null(given$level)) given$level <- number(given$level)
      do.call(fig_interval, c(list(description = or_default(given$description, "")), given[setdiff(names(given), "description")]))
    },
    stat = { given <- parts(c("transform", "algorithm", "parameters")); do.call(fig_stat, c(given[setdiff(names(given), "parameters")], settings(given$parameters))) },
    position = { given <- parts(c("kind", "parameters")); do.call(fig_position, c(given["kind"], settings(given$parameters))) },
    bad("not something the editor can set"))
}

# ---- where a figure starts ----------------------------------------------------------------------

# The page sends JSON text: the server would make a data frame of a list of edits.
app_fig_read <- function(text, what = "the figure, as JSON") {
  tryCatch(jsonlite::fromJSON(app_text(text, what), simplifyVector = FALSE), error = function(error) {
    app_stop(400L, "BAD_JSON", "The request is not JSON.")
  })
}

app_fig_dir <- function(workspace) {
  if (is.null(workspace$root)) app_stop(409L, "NO_WORKSPACE", "Open the application on a folder to edit figures.")
  file.path(workspace$root, ".mantralite", "figures")
}

app_fig_saved_dir <- function(workspace, id) {
  root <- app_fig_dir(workspace)
  if (!is.character(id) || length(id) != 1L || !id %in% list.files(root) || !file.exists(file.path(root, id, "edits.json"))) {
    app_stop(404L, "NO_FIGURE", "There is no such saved figure.")
  }
  file.path(root, id)
}

# The specification a recorded figure was drawn from, in the project's store.
app_figure_spec <- function(project, figure) {
  manifest <- unclass(app_quiet(mantra_project_show(figure, project$path, progress = FALSE)))
  manifest <- or_default(manifest$manifest, manifest)
  hex <- or_default(manifest$spec$hex, "")
  list(path = file.path(project$path, "objects", or_default(manifest$spec$algorithm, "sha256"), substr(hex, 1L, 2L), hex), manifest = manifest)
}

# A start as the page names it, as a figure and what is known of it. `original` is the file the
# copied R starts from.
app_fig_start <- function(workspace, source) {
  kind <- source$kind
  if (!is.character(kind) || length(kind) != 1L || !kind %in% app_fig_kinds) app_stop(400L, "BAD_SOURCE", "Choose what the figure starts from.")
  refuse <- function(error) app_stop(422L, "BAD_FIGURE", conditionMessage(error))
  if (identical(kind, "data")) {
    path <- app_data_path(workspace, source$id)
    table <- or_default(source$table, "data")
    args <- given(table = app_fig_value(table, "text", "table"), title = app_fig_value(source$title, "text", "title"),
      roles = if (length(source$roles)) app_fig_value(source$roles, "named", "roles"), units = if (length(source$units)) app_fig_value(source$units, "named", "units"))
    figure <- tryCatch(do.call(mantra_figure, c(list(path), args)), mantra_figure_error = refuse)
    name <- app_bind_data_name(workspace, source$id)
    return(list(figure = figure, label = basename(name), code = name, origin = list(kind = "data", label = basename(name)), files = stats::setNames(path, basename(name))))
  }
  if (identical(kind, "saved")) {
    dir <- app_fig_saved_dir(workspace, source$id)
    held <- read_json_file(file.path(dir, "edits.json"))
    inner <- held$start
    path <- file.path(dir, app_fig_kept(dir, inner$file))
    args <- if (identical(inner$kind, "data")) {
      given(table = inner$args$table, title = inner$args$title, roles = unlist(inner$args$roles), units = unlist(inner$args$units))
    }
    figure <- tryCatch(do.call(mantra_figure, c(list(path), args)), mantra_figure_error = refuse)
    return(list(figure = figure, label = held$name, code = inner$file, origin = held$origin, files = stats::setNames(path, inner$file),
      dir = dir, held = held))
  }
  if (identical(kind, "spec")) {
    sent <- or_default(workspace$cache[["figure:sent"]], list())
    if (!is.character(source$id) || !source$id %in% names(sent)) app_stop(404L, "NO_FIGURE", "Choose the specification again: this session does not have it.")
    one <- sent[[source$id]]
    return(list(figure = tryCatch(mantra_figure(one$path), mantra_figure_error = refuse, mantra_error = refuse), label = one$name, code = one$name,
      origin = list(kind = "spec", label = one$name), files = stats::setNames(one$path, one$name)))
  }
  project <- app_project(workspace, source$project)
  app_need_cli("Editing a copy of a figure")
  listing <- app_listing(workspace, project)
  id <- app_known(source$figure, vapply(listing$figures, function(entry) entry$figure_id, ""), "figure")
  entry <- Filter(function(entry) identical(entry$figure_id, id), listing$figures)[[1]]
  found <- app_figure_spec(project, id)
  if (!file.exists(found$path)) app_stop(404L, "NO_SPEC", "The project no longer holds this figure's specification.")
  name <- paste0(app_slug(or_default(entry$title, "figure")), ".plot.json")
  list(figure = tryCatch(mantra_figure(read_text(found$path)), mantra_figure_error = refuse), label = or_default(entry$title, "A figure"), code = name,
    origin = given(kind = "project", label = or_default(entry$title, "A figure"), project = project$id, project_name = project$name, figure = id,
      plotset = entry$plotset$plotset_name),
    files = stats::setNames(found$path, name), size = given(width = entry$render$width, height = entry$render$height), project = project, entry = entry)
}

# A file of a saved figure, by a name the file itself was given when it was saved.
app_fig_kept <- function(dir, name) {
  if (!is.character(name) || length(name) != 1L || !name %in% list.files(dir)) app_stop(404L, "NO_FIGURE", "A file of this saved figure is missing.")
  name
}

# The CSV of an added table: one of the workspace, one sent, or one kept with a saved figure.
app_fig_data <- function(workspace, start, id) {
  id <- app_fig_value(id, "text", "data")
  if (startsWith(or_default(id, ""), "kept:") && !is.null(start$dir)) {
    name <- app_fig_kept(start$dir, sub("^kept:", "", id))
    return(list(path = file.path(start$dir, name), name = name))
  }
  path <- app_data_path(workspace, id)
  list(path = path, name = app_bind_data_name(workspace, id))
}

# A specification the browser read from the person's computer.
app_fig_send <- function(workspace, name, text) {
  text <- app_text(text, "the specification")
  if (nchar(text, type = "bytes") > app_data_limit) app_stop(413L, "TOO_LARGE", "A file sent from the browser is at most 50 MB.")
  name <- app_file_name(name, "figure.json")
  path <- tempfile("figure-", fileext = ".json")
  writeBin(charToRaw(enc2utf8(text)), path)
  checked <- tryCatch(mantra_figure(path), error = function(error) {
    unlink(path)
    app_stop(422L, "BAD_FIGURE", conditionMessage(error))
  })
  id <- basename(path)
  workspace$cache[["figure:sent"]] <- c(workspace$cache[["figure:sent"]], stats::setNames(list(list(path = path, name = name)), id))
  list(kind = "spec", id = id, label = name, title = checked$spec$title)
}

# ---- the edits ----------------------------------------------------------------------------------

# One edit on a figure. What the functions say of it is kept beside the figure.
app_fig_apply <- function(workspace, start, figure, edit) {
  action <- if (is.character(edit$do) && length(edit$do) == 1L) app_fig_actions()[[edit$do]]
  if (is.null(action)) app_stop(400L, "BAD_EDIT", "There is no such edit.")
  values <- edit$values
  if (length(values) && (!is.list(values) || is.null(names(values)))) app_stop(400L, "BAD_EDIT", "An edit has named values.")
  unknown <- setdiff(names(values), names(action$args))
  if (length(unknown)) app_stop(400L, "BAD_EDIT", sprintf("This edit has no %s.", quoted(unknown)))
  fn <- action$fn
  args <- list()
  kept <- NULL
  for (name in names(values)) {
    if (identical(action$args[[name]], "data")) {
      kept <- app_fig_data(workspace, start, values[[name]])
      args$data <- kept$path
    } else {
      args[name] <- list(app_fig_value(values[[name]], action$args[[name]], name))
    }
  }
  if (identical(edit$do, "add") && args$geom %in% names(app_fig_helpers)) {
    fn <- app_fig_helpers[[args$geom]]
    args$geom <- NULL
  }
  said <- character()
  made <- withCallingHandlers(
    eval(rlang::call2(fn, quote(.figure), !!!args), list(.figure = figure), topenv()),
    warning = function(w) { said <<- c(said, conditionMessage(w)); invokeRestart("muffleWarning") },
    message = function(m) { said <<- c(said, sub("\n$", "", conditionMessage(m))); invokeRestart("muffleMessage") })
  if (!is.null(kept)) made$frames[[length(made$frames)]]$source <- kept$name
  list(figure = made, said = said)
}

# The figure a request describes. The one before is kept, so that an edit added to it runs alone.
app_fig_build <- function(workspace, request) {
  source <- request$source
  edits <- as.list(request$edits)
  if (length(edits) > 1000L) app_stop(422L, "BAD_EDIT", "A figure takes at most 1000 edits.")
  held <- workspace$cache[["figure:last"]]
  stamp <- function(start) paste(start$files, file.mtime(start$files), file.size(start$files))
  if (!is.null(held) && identical(held$source, source) && identical(held$stamp, stamp(held$start)) &&
      length(held$edits) <= length(edits) && identical(held$edits, utils::head(edits, length(held$edits)))) {
    start <- held$start
    figure <- held$figure
    done <- length(held$edits)
  } else {
    start <- app_fig_start(workspace, source)
    figure <- start$figure
    done <- 0L
  }
  said <- character()
  for (at in seq_along(edits)[seq_along(edits) > done]) {
    one <- tryCatch(app_fig_apply(workspace, start, figure, edits[[at]]), mantra_figure_error = function(error) {
      # The place of what is wrong, for the page to go to.
      error$at <- at
      stop(error)
    })
    figure <- one$figure
    said <- one$said
  }
  workspace$cache[["figure:last"]] <- list(source = source, edits = edits, stamp = stamp(start), start = start, figure = figure)
  list(start = start, figure = figure, said = said, edits = edits)
}

# ---- what the page shows ------------------------------------------------------------------------

app_fig_open <- function(workspace, source) {
  source <- app_fig_read(source, "what the figure starts from, as JSON")
  start <- app_fig_start(workspace, source)
  edits <- if (!is.null(start$held)) start$held$edits else list()
  built <- app_fig_build(workspace, list(source = source, edits = edits))
  c(app_fig_state(workspace, built, source), list(source = source, edits = edits, origin = start$origin,
    page = or_default(start$held$page, or_default(start$size, list(width = 720, height = 480))), name = or_default(start$held$name, built$figure$spec$title),
    theme = start$held$theme, forms = app_fig_forms(), themes = app_fig_themes(start), cli = mantra_cli_available()))
}

# What a form offers: the geometries with the columns they need, the roles and the settings.
app_fig_forms <- function() {
  needed <- figure_geoms
  needed$error_bar <- c("x", "ymin", "ymax")
  list(
    geoms = unname(Map(function(columns, name) list(name = name, needs = as.list(columns), settings = as.list(figure_geom_settings[[name]])), needed, names(needed))),
    roles = as.list(figure_roles), column_roles = as.list(setdiff(figure_column_roles, "value")), aesthetics = as.list(figure_aesthetics),
    positions = list("jitter", "dodge", "stack", "beeswarm"))
}

app_fig_themes <- function(start) {
  known <- !is.null(start$entry$plotset$plotset_id) || (!is.null(start$dir) && file.exists(file.path(start$dir, "theme.json")))
  c(if (known) list(list(id = "original", name = "As the original")),
    lapply(app_builtin_themes(), function(name) list(id = name, name = name)))
}

# A change to the list of edits. An edit that cannot be made is answered with its reason and its
# field, and the page keeps the list it had.
app_fig_edit <- function(workspace, request) {
  request <- app_fig_read(request)
  built <- tryCatch(app_fig_build(workspace, request), mantra_figure_error = function(error) error)
  if (inherits(built, "mantra_figure_error")) {
    problems <- built$problems
    return(list(refused = list(message = conditionMessage(built), edit = built$at, layer = if (!is.null(problems)) problems$layer[[1]],
      field = if (!is.null(problems)) problems$field[[1]])))
  }
  app_fig_state(workspace, built, request$source)
}

app_fig_state <- function(workspace, built, source) {
  figure <- built$figure
  spec <- finish_figure(figure)
  checked <- figure_check(figure, native = FALSE)
  plain <- function(value) if (is.list(value)) lapply(unclass(value), plain) else value
  tables <- figure_tables(figure)
  list(
    title = spec$title, analysis = spec$analysis, notes = as.list(array_text(spec$notes)), aspect = spec$aspect,
    layers = lapply(unclass(spec$layers), function(layer) {
      table <- if (!is.null(layer$table)) figure_find_table(figure, layer$table)
      fixed <- layer$geom$kind %in% c(figure_built_geoms, "reference") || !is.null(layer$graph_lift)
      given(id = layer$id, name = layer$name, role = layer$role, geom = layer$geom$kind, settings = app_object(plain(layer$geom[setdiff(names(layer$geom), "kind")])),
        table = layer$table, rows = if (!is.null(table)) table_rows(table), mapping = app_object(Filter(Negate(is.null), as.list(layer$mapping))),
        interval = if (!is.null(layer$interval)) c(layer$interval[setdiff(names(layer$interval), "qualification")],
          list(qualification = layer$interval$qualification$state, reason = layer$interval$qualification$reason)),
        stat = plain(layer$stat), position = plain(layer$position), opacity = layer$opacity, outline_opacity = layer$outline_opacity,
        in_legend = !identical(layer$in_legend, FALSE), attached_to = layer$attached_to, fixed = fixed)
    }),
    tables = lapply(unclass(spec$tables), function(table) {
      mine <- tables[tables$table == table$id, , drop = FALSE]
      shown <- utils::head(figure_table(figure, table$id), 5L)
      list(id = table$id, rows = table_rows(table), shown = app_fig_rows(shown),
        columns = lapply(seq_len(nrow(mine)), function(at) {
          one <- mine[at, ]
          column <- table$columns[[at]]
          given(name = one$column, type = one$type, unit = if (!is.na(one$unit)) one$unit, role = if (!is.na(one$role)) one$role, missing = one$missing,
            used_by = if (!is.na(one$used_by)) one$used_by, levels = if (!identical(one$type, "number")) as.list(utils::head(column_levels(column), 50L)))
        }))
    }),
    axes = lapply(list(x = "x", y = "y", fill = "fill"), function(axis) {
      # `set` is what was said here, and the rest what the columns give.
      list(shown = plain(spec[[axis]]), set = app_object(plain(figure$spec[[axis]])))
    }),
    facet = plain(spec$facet), annotations = length(spec$annotations), panel_notes = length(spec$panel_notes), scene = !is.null(spec$scene),
    problems = rows(checked$problems), warnings = rows(checked$warnings), said = as.list(built$said),
    unused = sum(is.na(tables$used_by)), steps = as.list(vapply(figure$edits, app_fig_step, "", figure = figure)),
    code = tryCatch(app_fig_code(built), error = function(error) NULL)
  )
}

# A few rows as text, which has every digit.
app_fig_rows <- function(table) {
  text <- lapply(table, function(column) {
    values <- if (is.numeric(column)) vapply(column, function(one) if (is.na(one)) NA_character_ else json_number(one), "") else as.character(column)
    unname(values)
  })
  lapply(seq_len(nrow(table)), function(row) as.list(unname(vapply(text, function(column) column[[row]], ""))))
}

app_fig_step <- function(call, figure) {
  args <- as.list(call)
  key <- if (length(args) > 1L && is.symbol(args[[2]])) as.character(args[[2]]) else ""
  if (key %in% names(figure$frames)) args[[2]] <- basename(figure$frames[[key]]$source)
  text <- r_text(as.call(args), width = 10000L)
  if (nchar(text) > 160L) paste0(substr(text, 1L, 157L), "...") else text
}

# The script that makes the figure. `here` leaves the directories out, for a script beside its files.
app_fig_code <- function(built, page = NULL, theme = NULL, here = FALSE) {
  figure <- built$figure
  start <- built$start
  tables <- rlang::set_names(lapply(figure$frames, function(frame) if (here) basename(frame$source) else frame$source), vapply(figure$frames, function(frame) frame$id, ""))
  tables <- tables[!duplicated(names(tables), fromLast = TRUE)]
  code <- figure_code(figure, source = if (here) basename(start$code) else start$code, tables = tables)
  first <- if (!identical(start$origin$kind, "data")) sprintf("# %s is the figure this one started from%s.", quote_r(start$code),
    if (identical(theme, "original")) ", and \"theme.json\" the theme it was drawn under" else "")
  render <- r_text(call_with("mantra_plot_render", quote(figure_spec(fig)), format = "svg", output = "figure.svg", width = page$width, height = page$height,
    theme = if (identical(theme, "original")) "theme.json" else theme, status = app_fig_status(start)))
  paste(c("library(mantralite)", "", first, paste("fig <-", code), "", "figure_check(fig)", render), collapse = "\n")
}

# ---- drawing, downloading and saving ------------------------------------------------------------

app_fig_page <- function(page) {
  size <- function(name, default, low, high) {
    value <- or_default(app_fig_value(page[[name]], "number", name), default)
    if (value < low || value > high) app_stop(422L, "BAD_SIZE", sprintf("The %s is between %d and %d.", name, low, high))
    value
  }
  list(width = size("width", 720, 100, 10000), height = size("height", 480, 100, 10000), dpi = size("dpi", 192, 36, 1200))
}

# What an edited copy of a project's figure is printed as. The review of the original was not of this one.
app_fig_status <- function(start) if (identical(start$origin$kind, "project")) "draft"

# The name of a built-in theme, or the theme the original was drawn under as a file.
app_fig_theme <- function(workspace, start, theme, scratch) {
  if (is.null(theme)) return(NULL)
  theme <- app_fig_value(theme, "text", "theme")
  if (theme %in% app_builtin_themes()) return(theme)
  if (!identical(theme, "original")) app_stop(404L, "NO_THEME", "There is no such theme.")
  if (!is.null(start$dir) && file.exists(file.path(start$dir, "theme.json"))) return(file.path(start$dir, "theme.json"))
  if (is.null(start$entry$plotset$plotset_id)) app_stop(404L, "NO_THEME", "The original has no theme of its own.")
  found <- app_figure_plot(workspace, start$project, start$entry$figure_id)
  path <- file.path(scratch, "theme.json")
  writeLines(app_plotset_json(app_plot_themes(workspace, start$project, found$plotset, found$plotset$plots[[found$at]])$drawn), path, useBytes = TRUE)
  path
}

# MANTRA's drawing of a checked figure. What is wrong is told by layer and table.
app_fig_render <- function(workspace, built, page, theme, format, output, scratch) {
  app_need_cli("Drawing a figure")
  checked <- app_quiet(figure_check(built$figure))
  if (!checked$passed) return(list(problems = rows(checked$problems)))
  drawn <- tryCatch(app_quiet(mantra_plot_render(figure_spec(built$figure), format, output, width = page$width, height = page$height,
    dpi = if (identical(format, "png")) page$dpi, theme = app_fig_theme(workspace, built$start, theme, scratch), status = app_fig_status(built$start), progress = FALSE)),
    mantra_error = function(error) error)
  if (inherits(drawn, "error")) return(list(problems = list(list(message = conditionMessage(drawn)))))
  list(problems = list(), digest = checked$digest, panels = checked$panels)
}

app_fig_scratch <- function(env = parent.frame()) {
  path <- tempfile("mantralite-figure-")
  dir.create(path)
  do.call(on.exit, list(substitute(unlink(path, recursive = TRUE), list(path = path)), add = TRUE), envir = env)
  path
}

app_fig_draw <- function(workspace, request) {
  request <- app_fig_read(request)
  built <- app_fig_built(workspace, request)
  scratch <- app_fig_scratch()
  output <- file.path(scratch, "figure.svg")
  drawn <- app_fig_render(workspace, built, app_fig_page(request$page), request$theme, "svg", output, scratch)
  if (!length(drawn$problems)) drawn$svg <- read_text(output)
  drawn
}

# For a request that the page makes of a list it already has: an edit that fails is a refusal.
app_fig_built <- function(workspace, request) {
  tryCatch(app_fig_build(workspace, request), mantra_figure_error = function(error) app_stop(422L, "BAD_EDIT", conditionMessage(error)))
}

# The row a mark was drawn from.
app_fig_row <- function(workspace, request) {
  request <- app_fig_read(request)
  built <- app_fig_built(workspace, request)
  table <- tryCatch(figure_table(built$figure, app_fig_value(request$table, "text", "table")), mantra_figure_error = function(error) app_stop(404L, "NO_TABLE", conditionMessage(error)))
  row <- or_default(app_fig_value(request$row, "number", "row"), -1)
  if (row < 0 || row >= nrow(table) || row != round(row)) app_stop(404L, "NO_ROW", "The table has no such row.")
  list(table = request$table, row = row + 1, columns = as.list(names(table)), values = app_fig_rows(table[row + 1, , drop = FALSE])[[1]])
}

# A file to download, as text or, for a PNG, as a file of the session.
app_fig_export <- function(workspace, request) {
  request <- app_fig_read(request)
  format <- request$format
  if (!is.character(format) || length(format) != 1L || !format %in% c("svg", "png", "json", "r", "original", "theme")) app_stop(400L, "BAD_FORMAT", "Choose SVG, PNG, JSON or R.")
  built <- app_fig_built(workspace, request)
  name <- app_slug(or_default(app_fig_value(request$name, "text", "name"), built$figure$spec$title))
  page <- app_fig_page(request$page)
  if (identical(format, "original")) return(list(name = names(built$start$files)[[1]], text = read_text(built$start$files[[1]])))
  if (identical(format, "theme")) return(list(name = "theme.json", text = read_text(app_fig_theme(workspace, built$start, "original", app_fig_scratch()))))
  if (identical(format, "r")) return(list(name = paste0(name, ".R"), text = app_fig_code(built, page, request$theme)))
  if (identical(format, "json")) {
    text <- tryCatch(attr(figure_spec(built$figure), "json"), mantra_figure_error = function(error) app_stop(422L, "NOT_READY", conditionMessage(error)))
    return(list(name = paste0(name, ".plot.json"), text = text))
  }
  directory <- file.path(workspace$files, "figure-editor")
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  unlink(list.files(directory, full.names = TRUE))
  file <- paste0(name, ".", format)
  drawn <- app_fig_render(workspace, built, page, request$theme, format, file.path(directory, file), app_fig_scratch())
  if (length(drawn$problems)) app_stop(422L, "NOT_DRAWN", paste("The figure cannot be drawn:", drawn$problems[[1]]$message))
  list(name = file, url = paste("files", "figure-editor", file, sep = "/"), digest = drawn$digest)
}

# Writes the figure and all that is needed to make it again in a directory of its own. The
# directory is made whole beside its place and then moved there.
app_fig_save <- function(workspace, request) {
  request <- app_fig_read(request)
  root <- app_fig_dir(workspace)
  name <- trimws(or_default(app_fig_value(request$name, "text", "name"), ""))
  if (!nzchar(name) || !grepl("[A-Za-z0-9]", name) || nchar(name) > 80L) app_stop(422L, "BAD_NAME", "Give the figure a name of letters or digits, at most 80 characters.")
  id <- app_slug(name)
  place <- file.path(root, id)
  built <- app_fig_built(workspace, request)
  start <- built$start
  if (file.exists(place) && !isTRUE(request$replace)) app_stop(409L, "FIGURE_EXISTS", sprintf("There is already a saved figure `%s`.", id))
  page <- app_fig_page(request$page)
  theme <- app_fig_value(request$theme, "text", "theme")
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  made <- tempfile(".saving-", root)
  if (!dir.create(made, showWarnings = FALSE)) app_stop(409L, "NOT_WRITABLE", "This folder cannot be written to, so the figure is not saved.")
  on.exit(unlink(made, recursive = TRUE), add = TRUE)
  spec <- tryCatch(figure_spec(built$figure), mantra_figure_error = function(error) app_stop(422L, "NOT_READY", conditionMessage(error)))
  writeLines(attr(spec, "json"), file.path(made, "figure.json"), useBytes = TRUE)
  # The start, and each table that was added, under a name of its own.
  taken <- c("figure.json", "edits.json", "figure.R", "figure.svg", "theme.json")
  keep <- function(path, wanted) {
    wanted <- app_file_name(wanted, "table.csv")
    stem <- tools::file_path_sans_ext(wanted)
    extension <- tools::file_ext(wanted)
    file <- wanted
    number <- 1L
    while (tolower(file) %in% tolower(taken)) file <- sprintf("%s-%d.%s", stem, number <- number + 1L, extension)
    taken <<- c(taken, file)
    if (!file.copy(path, file.path(made, file))) app_stop(409L, "NOT_WRITABLE", "A file of the figure could not be copied.")
    file
  }
  first <- keep(start$files[[1]], names(start$files)[[1]])
  at <- 0L
  edits <- lapply(built$edits, function(edit) {
    if (!identical(edit$do, "table")) return(edit)
    at <<- at + 1L
    from <- app_fig_data(workspace, start, edit$values$data)
    file <- keep(from$path, basename(from$name))
    built$figure$frames[[at]]$source <<- file
    edit$values$data <- paste0("kept:", file)
    edit
  })
  built$start$code <- first
  built$start$dir <- made
  themed <- app_fig_theme(workspace, start, theme, made)
  if (identical(theme, "original") && !identical(dirname(themed), made)) file.copy(themed, file.path(made, "theme.json"))
  writeLines(app_fig_code(built, page, theme, here = TRUE), file.path(made, "figure.R"), useBytes = TRUE)
  if (mantra_cli_available()) {
    scratch <- app_fig_scratch()
    built$start <- start
    app_fig_render(workspace, built, page, theme, "svg", file.path(scratch, "figure.svg"), scratch)
    if (file.exists(file.path(scratch, "figure.svg"))) file.copy(file.path(scratch, "figure.svg"), made)
  }
  args <- built$figure$start$args
  record <- list(schema_version = app_fig_schema, name = name, saved_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), origin = start$origin,
    start = given(kind = built$figure$start$kind, file = first, args = if (length(args)) lapply(args, as.list)), page = page, theme = theme, edits = edits)
  if (length(args)) record$start$args <- given(table = args$table, title = args$title, roles = as.list(args$roles), units = as.list(args$units))
  writeLines(jsonlite::toJSON(record, auto_unbox = TRUE, null = "null", digits = NA, pretty = TRUE), file.path(made, "edits.json"), useBytes = TRUE)
  old <- NULL
  if (file.exists(place)) {
    old <- tempfile(".replaced-", root)
    if (!file.rename(place, old)) app_stop(409L, "NOT_WRITABLE", "The saved figure could not be replaced.")
  }
  if (!file.rename(made, place)) {
    if (!is.null(old)) file.rename(old, place)
    app_stop(409L, "NOT_WRITABLE", "The figure could not be saved.")
  }
  if (!is.null(old)) unlink(old, recursive = TRUE)
  workspace$cache[["figure:last"]] <- NULL
  c(app_fig_summary(workspace, id), list(code = app_fig_code_at(place)))
}

app_fig_code_at <- function(place) sprintf("# In %s\nsource(\"figure.R\", chdir = TRUE)", quote_r(place))

app_fig_summary <- function(workspace, id) {
  dir <- file.path(app_fig_dir(workspace), id)
  held <- tryCatch(read_json_file(file.path(dir, "edits.json")), error = function(error) NULL)
  if (!identical(held$schema_version, app_fig_schema)) return(NULL)
  list(id = id, name = held$name, saved_at = held$saved_at, origin = held$origin, edits = length(held$edits), width = held$page$width, height = held$page$height,
    drawn = file.exists(file.path(dir, "figure.svg")), folder = file.path(".mantralite", "figures", id))
}

# The saved figures, the latest first.
app_fig_list <- function(workspace) {
  if (is.null(workspace$root)) return(list(figures = list()))
  ids <- list.files(app_fig_dir(workspace))
  found <- Filter(Negate(is.null), lapply(ids, function(id) app_fig_summary(workspace, id)))
  found <- found[order(vapply(found, function(one) or_default(one$saved_at, ""), ""), decreasing = TRUE)]
  list(figures = found)
}

# The drawing saved with a figure, served from the session's files.
app_fig_picture <- function(workspace, id) {
  dir <- app_fig_saved_dir(workspace, id)
  from <- file.path(dir, "figure.svg")
  if (!file.exists(from)) app_stop(404L, "NO_PICTURE", "This figure was saved without a drawing: MANTRA was not installed.")
  directory <- file.path(workspace$files, "saved-figures")
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  # A figure that is saved again gets another address, so that a browser does not show the old one.
  file <- sprintf("%s-%s.svg", id, format(round(as.numeric(file.mtime(from)) * 1000), scientific = FALSE))
  file.copy(from, file.path(directory, file), overwrite = TRUE)
  list(url = paste("files", "saved-figures", file, sep = "/"))
}
