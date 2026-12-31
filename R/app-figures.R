# The plotset shelf of mantra_app(), and the drawing of plotsets. A plotset is recorded in a
# project once and drawn on any of its runs: each drawing binds the plotset's sources to the runs
# it is given (`mantra project render-plotset --bind`), and a figure records the runs it was bound
# to. A plotset is not carried from one project to another by MANTRA, so one kept for other
# projects is kept here as a template: the plotset document with its sources as named slots. Two
# shelves: the workspace's, in `.mantralite/plotsets` beside its projects, and the user's, in the
# R user data directory. Either is written only when the user collects a plotset.

template_schema <- "mantralite.plotset-template/v1"

app_shelf_dirs <- function(workspace) {
  dirs <- list(user = file.path(tools::R_user_dir("mantralite", "data"), "plotsets"))
  if (!is.null(workspace$root)) dirs$workspace <- file.path(workspace$root, ".mantralite", "plotsets")
  dirs <- dirs[c("workspace", "user")[c("workspace", "user") %in% names(dirs)]]
  # The plotsets that come with the package: read like the others, never written to.
  bundled <- system.file("plotsets", package = "mantralite")
  if (nzchar(bundled)) dirs$mantralite <- bundled
  dirs
}

app_slug <- function(text) {
  slug <- gsub("^-+|-+$", "", gsub("[^a-z0-9]+", "-", tolower(text)))
  if (nzchar(slug)) slug else "plotset"
}

# The starter plotsets, each with the inputs of its own: what `mantra project starter-kinds` says.
# `slot` is the input's argument of mantra_project_starter_plotset(), `source` the name its run
# has in the plotset.
app_starter_kinds <- function(workspace = NULL) {
  held <- if (!is.null(workspace)) workspace$cache[["starter-kinds"]]
  if (!is.null(held)) return(held)
  if (!mantra_cli_available()) return(list())
  slot <- function(flag) gsub("-", "_", sub("^--", "", flag), fixed = TRUE)
  kinds <- lapply(unclass(app_quiet(mantra_project_starter_kinds(progress = FALSE)))$kinds, function(kind) {
    inputs <- lapply(kind$inputs, function(input) {
      list(slot = slot(input$flag), source = input$source, required = isTRUE(input$required),
        description = input$description, together_with = lapply(input$together_with, slot))
    })
    runs <- Filter(function(input) !is.null(input$source), inputs)
    list(kind = kind$kind, description = kind$description, plotset_name = kind$plotset_name, inputs = runs,
      # A visual predictive check is drawn from a request, which is a document and not a run.
      vpc_request = if (length(runs) < length(inputs)) app_vpc_request_default)
  })
  names(kinds) <- vapply(kinds, function(kind) kind$kind, "")
  if (!is.null(workspace)) workspace$cache[["starter-kinds"]] <- kinds
  kinds
}

# A visual predictive check request to start from: the observed records against the simulated
# ones over time, at the 5th, 50th and 95th percentiles. The page shows it to be changed.
app_vpc_request_default <- paste(
  "{",
  '  "schema_version": "mantra.vpc-request/v1alpha1",',
  '  "x": {"kind": "time"},',
  '  "binning": {"kind": "distinct_x", "maximum": 20},',
  '  "quantiles": [0.05, 0.5, 0.95],',
  '  "quantile_type": "type7",',
  '  "interval": 0.9,',
  '  "correction": {"kind": "none"},',
  '  "minimum_records": 5,',
  '  "design_assumptions": "dosing and sampling as recorded; no dropout",',
  '  "failure_policy": "keep_in_denominator"',
  "}",
  sep = "\n"
)

app_shelf <- function(workspace) {
  items <- unname(lapply(app_starter_kinds(workspace), function(kind) {
    list(id = paste0("starter:", kind$kind), shelf = "mantra", name = kind$kind, starter = TRUE,
      description = kind$description, inputs = kind$inputs, plots = list(), vpc_request = kind$vpc_request)
  }))
  dirs <- app_shelf_dirs(workspace)
  for (shelf in names(dirs)) {
    for (path in sort(list.files(dirs[[shelf]], pattern = "[.]json$", full.names = TRUE))) {
      template <- tryCatch(read_json_file(path), error = function(error) NULL)
      if (!identical(template$schema_version, template_schema)) next
      items[[length(items) + 1L]] <- list(
        id = paste0(shelf, ":", sub("[.]json$", "", basename(path))), shelf = shelf,
        name = template$name, starter = FALSE, description = template$description,
        origin = template$origin,
        inputs = lapply(names(template$slots), function(slot) list(slot = slot, source = slot, required = FALSE)),
        plots = lapply(template$plotset$plots, function(plot) {
          list(name = plot$name, builder = plot$builder)
        })
      )
    }
  }
  list(items = items, shelves = lapply(names(dirs), function(shelf) {
    list(id = shelf, path = dirs[[shelf]])
  }))
}

app_shelf_path <- function(workspace, id) {
  parts <- strsplit(or_default(id, ""), ":", fixed = TRUE)[[1]]
  dirs <- app_shelf_dirs(workspace)
  if (length(parts) != 2L || !parts[[1]] %in% names(dirs) || !grepl("^[a-z0-9-]+$", parts[[2]])) {
    app_stop(404L, "NO_TEMPLATE", "The shelf has no such plotset.")
  }
  file.path(dirs[[parts[[1]]]], paste0(parts[[2]], ".json"))
}

# A recorded plotset as a template: what it draws, without the runs it was bound to and
# without what the project stamped on it.
app_collect <- function(workspace, pid, plotset, shelf = "workspace") {
  project <- app_project(workspace, pid)
  listing <- app_listing(workspace, project)
  recorded <- Filter(function(entry) identical(entry$plotset_id, plotset), listing$plotsets)
  if (!length(recorded)) app_stop(404L, "UNKNOWN_ID", "This project has no such plotset.")
  dirs <- app_shelf_dirs(workspace)
  if (!shelf %in% intersect(names(dirs), c("workspace", "user"))) app_stop(400L, "NO_SHELF", "`shelf` is workspace or user.")
  document <- recorded[[1]]
  slots <- lapply(document$sources, function(rule) list(was = rule))
  for (field in c("plotset_id", "recorded_at", "agent", "sources", "supersedes", "destination")) {
    document[[field]] <- NULL
  }
  template <- list(
    schema_version = template_schema, name = document$name, description = document$description,
    origin = list(project = project$name, project_id = project$project_id, plotset = plotset),
    slots = slots, plotset = document
  )
  dir.create(dirs[[shelf]], recursive = TRUE, showWarnings = FALSE)
  slug <- app_slug(document$name)
  writeLines(jsonlite::toJSON(template, auto_unbox = TRUE, null = "null", digits = NA, pretty = TRUE),
    file.path(dirs[[shelf]], paste0(slug, ".json")), useBytes = TRUE)
  list(id = paste0(shelf, ":", slug), shelf = shelf, name = document$name)
}

# Draws a shelf plotset on runs of a project. `bindings` names an attempt for each slot.
# The sources a plot names, in its arguments and in the checks it summarises.
app_plot_sources <- function(plot) app_plot_names(plot, "source")

app_plot_names <- function(plot, key) {
  found <- character()
  walk <- function(value) {
    if (!is.list(value)) return(invisible())
    if (is.character(value[[key]]) && length(value[[key]]) == 1L) found <<- c(found, value[[key]])
    for (entry in value) walk(entry)
  }
  walk(plot)
  unique(found)
}

# What a plotset draws, without the runs it names, its own names and what the project stamped
# on it: two plotsets with one content are one plotset.
app_plotset_content <- function(document) {
  sources <- sort(names(document$sources))
  for (field in c("schema_version", "plotset_id", "recorded_at", "agent", "sources", "supersedes", "name", "description", "destination")) {
    document[[field]] <- NULL
  }
  ordered <- function(value) {
    if (!is.list(value)) return(value)
    if (!is.null(names(value))) value <- value[order(names(value), method = "radix")]
    lapply(value, ordered)
  }
  as.character(app_plotset_json(ordered(c(document[lengths(document) > 0L], list(sources = as.list(sources))))))
}

# The plotsets of a project as they stand: the last recorded under each name.
app_current_plotsets <- function(listing) {
  recorded <- vapply(listing$plotsets, function(plotset) or_default(plotset$recorded_at, ""), "")
  current <- list()
  for (plotset in listing$plotsets[order(recorded, method = "radix")]) current[[plotset$name]] <- plotset
  current
}

# The rule of a source no run is given for yet. It names no run, so a plot that reads the source
# is drawn only where the source is bound.
app_unbound_rule <- function(source) list(kind = "ref", name = paste0("choose-", app_slug(source)))

# Records a plotset in a project, or finds it there: the name it is recorded under. A plotset
# with this content already recorded is that plotset; a name another plotset has gets a number,
# unless the person gave the name.
app_record_plotset <- function(workspace, project, document, name, given, path) {
  current <- app_current_plotsets(app_listing(workspace, project))
  content <- app_plotset_content(document)
  same <- Filter(function(plotset) identical(app_plotset_content(plotset), content), current)
  if (given) same <- same[intersect(names(same), name)]
  if (length(same)) return(list(name = names(same)[1], recorded = NULL))
  if (given) {
    # The name's plotset is replaced: its own runs stay its own, so its figures are found again.
    before <- current[[name]]$sources
    for (source in intersect(names(before), names(document$sources))) document$sources[[source]] <- before[[source]]
  } else {
    free <- name
    count <- 1L
    while (free %in% names(current)) free <- paste(name, count <- count + 1L, sep = "-")
    name <- free
  }
  document$name <- name
  writeLines(app_plotset_json(document), path, useBytes = TRUE)
  check <- unclass(app_quiet(mantra_project_validate_plotset(path, project$path, progress = FALSE)))
  if (!isTRUE(check$valid)) {
    problems <- vapply(check$problems, function(problem) {
      if (is.character(problem)) problem else paste(unlist(problem), collapse = ": ")
    }, "")
    app_stop(422L, "INVALID_PLOTSET", paste(c("MANTRA does not accept this plotset for these runs.", problems),
      collapse = " "))
  }
  list(name = name, recorded = unclass(app_quiet(mantra_project_add_plotset(path, project$path, name = name, progress = FALSE))))
}

# The coordinates a posterior sample has draws of: what a posterior trace is drawn of. A result
# lists only the sampler's labels, which `mantra plot posterior-trace` does not take, so the typed
# targets are read from `mantra model coordinates` of the sample's own model, in the same order.
app_run_coordinates <- function(workspace, pid, attempt) {
  project <- app_project(workspace, pid)
  stage <- read_json_file(app_run_artifact(workspace, project, attempt, "fit_stage_result"))
  if (!identical(stage$payload$kind, "posterior_sample")) {
    app_stop(400L, "NO_SAMPLE", "This run is not a posterior sample.")
  }
  sample <- stage$payload$result
  app_need_cli("Reading a sample's coordinates")
  # The result holds the scientific model alone; the command reads a model package.
  package <- list(schema_version = "mantra.model-package/v1alpha5", scientific_model = sample$model,
    data_bindings = list(), capability_requirements = list(),
    extensions = structure(list(), names = character()))
  listing <- mantra_model_coordinates(package, held_request = sample[["held"]], progress = FALSE)
  choices <- app_sample_coordinates(sample, lapply(listing$coordinates, function(entry) entry$target))
  list(coordinates = as.list(choices$values), labels = as.list(choices$labels),
    qualified = isTRUE(sample$qualification$qualified))
}

# A coordinate's value is its target as JSON, which `--coordinate` reads. A hyperparameter's is
# its name, for `--hyperparameter`. A listing that does not match the sample one for one is
# refused, as a target could then name another coordinate's draws.
app_sample_coordinates <- function(sample, targets) {
  if (length(targets) != length(sample$parameters)) {
    app_stop(400L, "UNMATCHED_COORDINATE",
      "The coordinates of this sample cannot be matched to the parameters of its model.")
  }
  values <- vapply(targets, function(target) {
    as.character(jsonlite::toJSON(target, auto_unbox = TRUE, digits = NA))
  }, "")
  labels <- vapply(seq_along(targets), function(i) {
    target <- targets[[i]]
    effects <- paste(unlist(target$effects), collapse = ", ")
    switch(target$kind,
      parameter = paste("Parameter", target$id),
      variance = paste("Variance of", target$effect),
      covariance_factor = paste("Factor entry for", effects),
      covariance = paste("Covariance of", effects),
      mixture_weight = paste("Weight of class", target$class),
      values[[i]])
  }, "")
  auxiliary <- app_ids(sample$auxiliary, "name")
  list(values = c(values, auxiliary), labels = c(labels, auxiliary))
}

# The flag a trace's value is given under.
app_trace_flag <- function(value) {
  if (startsWith(value, "{")) "--coordinate" else "--hyperparameter"
}

# A plotset of posterior traces: one plot for each coordinate, as a sample's names are its own
# and a plotset kept beforehand could not have them.
app_posterior_plotset <- function(attempt, coordinates, labels = coordinates) {
  slugs <- make.unique(vapply(labels, app_slug, "", USE.NAMES = FALSE), sep = "-")
  list(
    schema_version = "mantra.plotset/v1alpha1", name = "posterior-traces",
    description = "The retained draws of a posterior sample, by chain",
    theme = list(base = "light"), size = list(width = 720, height = 480, dpi = 192),
    formats = list("svg", "png"), sources = list(sample = list(kind = "attempt", attempt = attempt)),
    plots = lapply(seq_along(coordinates), function(index) {
      list(name = paste0("trace-", slugs[[index]]), builder = "posterior-trace",
        arguments = list(list(source = "sample"), app_trace_flag(coordinates[[index]]), coordinates[[index]]))
    })
  )
}

# Draws a plotset on runs of a project. `template` is a starter of MANTRA's, a plotset of the
# shelf, one the project holds (`plotset:<name>`), or `posterior-trace` with the `coordinates` to
# draw; `bindings` names an attempt for each input.
app_draw <- function(workspace, pid, template, bindings, name = NULL, vpc_request = NULL, theme = NULL,
                     coordinates = NULL) {
  project <- app_project(workspace, pid)
  app_need_cli("Drawing a plotset")
  attempts <- vapply(app_run_table(workspace, project), function(row) row$attempt_id, "")
  if (!is.list(bindings) || !length(bindings) || is.null(names(bindings))) {
    app_stop(400L, "NO_BINDINGS", "Name a run for each of the plotset's sources.")
  }
  for (slot in names(bindings)) app_known(bindings[[slot]], attempts, "run")
  template <- or_default(template, "")
  given <- is.character(name) && length(name) == 1L && nzchar(name)
  known_slots <- function(slots) {
    unknown <- setdiff(names(bindings), slots)
    if (length(unknown)) app_stop(400L, "BAD_SLOT", paste("Not a source of this plotset:", unknown[1]))
  }
  scratch <- tempfile("mantralite-plotset-")
  dir.create(scratch)
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  path <- file.path(scratch, "plotset.json")
  code <- character()
  held <- NULL
  if (startsWith(template, "starter:")) {
    kind <- app_starter_kinds(workspace)[[sub("^starter:", "", template)]]
    if (is.null(kind)) app_stop(404L, "NO_TEMPLATE", "MANTRA has no such starter plotset.")
    slots <- vapply(kind$inputs, function(input) input$slot, "")
    known_slots(slots)
    missing <- setdiff(slots[vapply(kind$inputs, function(input) input$required, TRUE)], names(bindings))
    if (length(missing)) app_stop(400L, "MISSING_SLOT", sprintf("This plotset needs a run for: %s.", paste(gsub("_", " ", missing), collapse = ", ")))
    base <- if (given) app_slug(name) else kind$plotset_name
    arguments <- c(list(project = project$path, kind = kind$kind, plotset_name = base, output = path,
      progress = FALSE), bindings)
    if (is.character(vpc_request) && length(vpc_request) == 1L && nzchar(trimws(vpc_request))) {
      tryCatch(jsonlite::fromJSON(vpc_request, simplifyVector = FALSE), error = function(error) {
        app_stop(400L, "BAD_JSON", paste("The VPC request is not JSON:", conditionMessage(error)))
      })
      arguments$vpc_request <- file.path(scratch, "vpc-request.json")
      writeLines(vpc_request, arguments$vpc_request, useBytes = TRUE)
    }
    app_quiet(do.call(mantra_project_starter_plotset, arguments))
    document <- read_json_file(path)
    # The starter's description names the run it was written from; this one serves others too.
    document$description <- kind$description
    code <- sprintf("mantra_project_starter_plotset(%s, kind = %s, %s, plotset_name = %s, output = \"plotset.json\")",
      quote_r(project$path), quote_r(kind$kind),
      paste(c(sprintf("%s = %s", names(bindings), vapply(bindings, quote_r, "")),
        if (!is.null(arguments$vpc_request)) "vpc_request = \"vpc-request.json\""), collapse = ", "),
      quote_r(base))
    # From here the runs go by the names the plotset has for them.
    names(bindings) <- vapply(names(bindings), function(slot) kind$inputs[[match(slot, slots)]]$source, "")
  } else if (identical(template, "posterior-trace")) {
    known_slots("sample")
    coordinates <- unique(as.character(unlist(coordinates)))
    if (!length(coordinates)) app_stop(400L, "MISSING", "Choose at least one coordinate.")
    found <- app_run_coordinates(workspace, pid, bindings$sample)
    at <- match(coordinates, unlist(found$coordinates))
    if (anyNA(at)) app_stop(400L, "BAD_VALUE", sprintf("This sample has no coordinate `%s`.", coordinates[is.na(at)][1]))
    labels <- unlist(found$labels)[at]
    document <- app_posterior_plotset(bindings$sample, coordinates, labels)
    base <- if (given) app_slug(name) else document$name
    code <- sprintf("# plotset.json: a posterior-trace plot of each of %s", paste(labels, collapse = ", "))
  } else if (startsWith(template, "plotset:")) {
    held <- app_current_plotsets(app_listing(workspace, project))[[sub("^plotset:", "", template)]]
    if (is.null(held)) app_stop(404L, "NO_TEMPLATE", "This project has no such plotset.")
    known_slots(names(held$sources))
    document <- held
  } else {
    kept <- read_json_file(app_shelf_path(workspace, template))
    if (!identical(kept$schema_version, template_schema)) app_stop(404L, "NO_TEMPLATE", "The shelf has no such plotset.")
    known_slots(names(kept$slots))
    document <- kept$plotset
    document$sources <- lapply(stats::setNames(names(kept$slots), names(kept$slots)), function(slot) {
      if (is.null(bindings[[slot]])) app_unbound_rule(slot) else list(kind = "attempt", attempt = bindings[[slot]])
    })
    base <- app_slug(or_default(if (given) name, kept$name))
    code <- sprintf("# plotset.json: the shelf plotset `%s`", kept$name)
  }
  # A plot is drawn when every source it names has a run; the others are left out, and said.
  unbound <- setdiff(names(document$sources), names(bindings))
  needs <- lapply(document$plots, function(plot) intersect(app_plot_sources(plot), unbound))
  left_out <- lapply(which(lengths(needs) > 0L), function(index) {
    list(name = document$plots[[index]]$name, builder = document$plots[[index]]$builder,
      reason = paste("no run was given for", paste(gsub("_", " ", needs[[index]]), collapse = ", ")))
  })
  drawable <- document$plots[lengths(needs) == 0L]
  if (!length(drawable)) {
    app_stop(400L, "MISSING_SLOT", paste("Every plot of this plotset needs a run for one of:",
      paste(gsub("_", " ", unbound), collapse = ", ")))
  }
  recorded <- NULL
  if (is.null(held)) {
    # The theme chosen for new figures, where it is not the plotset's own already.
    if (is.character(theme) && length(theme) == 1L && nzchar(theme)) {
      if (!theme %in% vapply(app_themes(workspace, pid)$themes, function(entry) entry$id, "")) {
        app_stop(404L, "NO_THEME", "This project has no such theme.")
      }
      if (!identical(or_default(document$theme$base, "light"), theme)) {
        document$theme$base <- theme
        code <- c(code, sprintf("# plotset.json: its theme's base set to %s", quote_r(theme)))
      }
    }
    entry <- app_record_plotset(workspace, project, document, base, given, path)
    recorded <- entry$recorded
    name <- entry$name
    code <- if (is.null(recorded)) sprintf("# the project already holds this plotset, as `%s`", name) else c(code,
      sprintf("mantra_project_validate_plotset(\"plotset.json\", %s)", quote_r(project$path)),
      sprintf("mantra_project_add_plotset(\"plotset.json\", %s, name = %s)", quote_r(project$path), quote_r(name)))
  } else {
    name <- held$name
  }
  read <- unique(unlist(lapply(drawable, app_plot_sources)))
  bound <- vapply(bindings[intersect(names(bindings), read)], identity, "")
  plots <- if (length(left_out)) vapply(drawable, function(plot) plot$name, "")
  drawn <- unclass(app_quiet(mantra_project_render_plotset(name, project$path, plots = plots, bindings = bound, progress = FALSE)))
  list(
    plotset = or_default(recorded$plotset_id, drawn$plotset_id), name = name, runs = as.list(bound),
    omitted = c(or_default(recorded$omitted, document$omitted), left_out), report = drawn,
    code = paste(c(code, app_render_code(name, project, plots, bound)), collapse = "\n")
  )
}

app_render_code <- function(name, project, plots, bound) {
  several <- function(values) if (length(values) == 1L) quote_r(values) else paste0("c(", paste(vapply(values, quote_r, ""), collapse = ", "), ")")
  sprintf("mantra_project_render_plotset(%s, %s%s%s)", quote_r(name), quote_r(project$path),
    if (length(plots)) paste0(", plots = ", several(unname(plots))) else "",
    if (length(bound)) paste0(", bindings = ", several(paste0(names(bound), "=", bound))) else "")
}

# ---- A figure's settings ----
#
# A recorded figure is one plot of a plotset: a builder with its arguments, a page and theme
# patches. Changing them records the plotset again under its name with that plot changed, and
# MANTRA draws only what changed; the new figure supersedes the earlier one, which stays.

# The values a flag takes, where the command catalog lists them.
app_choices <- function(argument) {
  vapply(argument$possible_values, function(value) {
    if (is.list(value)) or_default(value$name, "") else as.character(value)
  }, "")
}

# The options of a `mantra plot` builder a person sets: its flags, as the command catalog has
# them. Files (a model, an event document) are not chosen from a page, and the output is
# MANTRA's own.
app_builder_options <- function(builder) {
  arguments <- tryCatch(command_arguments(paste("plot", builder)), error = function(error) list())
  flags <- Filter(function(argument) {
    !is.null(argument$long) && !identical(argument$value_type, "path") && !identical(argument$id, "output")
  }, arguments)
  lapply(flags, function(argument) {
    list(id = argument$id, flag = paste0("--", argument$long),
      type = if (identical(argument$action, "set_true")) "flag" else or_default(argument$value_type, "string"),
      multiple = identical(argument$action, "append"),
      default = if (length(argument$default_values)) paste(unlist(argument$default_values), collapse = ", "),
      choices = as.list(app_choices(argument)),
      help = argument$help)
  })
}

# A plot's arguments read against its builder's options: what each option is set to, and the
# rest (the inputs, and whatever the catalog does not describe), kept as they are.
app_plot_settings <- function(arguments, options) {
  flags <- vapply(options, function(option) option$flag, "")
  values <- list()
  kept <- list()
  index <- 1L
  while (index <= length(arguments)) {
    item <- arguments[[index]]
    name <- if (is.character(item)) sub("=.*$", "", item) else ""
    at <- match(name, flags)
    if (is.na(at)) {
      kept[[length(kept) + 1L]] <- item
      index <- index + 1L
      next
    }
    option <- options[[at]]
    if (identical(option$type, "flag")) {
      values[[option$id]] <- TRUE
      index <- index + 1L
      next
    }
    inline <- grepl("=", item, fixed = TRUE)
    value <- if (inline) sub("^[^=]*=", "", item) else if (index < length(arguments)) arguments[[index + 1L]]
    if (!is.character(value)) {
      # An input (a source, a check's summary) given to a flag is not a setting.
      kept <- c(kept, arguments[index:min(index + 1L, length(arguments))])
    } else {
      values[[option$id]] <- c(values[[option$id]], value)
    }
    index <- index + if (inline) 1L else 2L
  }
  list(values = values, kept = kept)
}

# The figures drawn with a figure: those of its plotset that stand now and read the same run for
# every source they share with it. A plotset serves several runs, and a change to a figure drawn
# on one run is a change to the figures of that run.
app_figure_drawing <- function(figures, entry) {
  runs_of <- function(figure) {
    stats::setNames(vapply(figure$sources, function(source) or_default(source$attempt_id, source$run_id), ""),
      vapply(figure$sources, function(source) source$name, ""))
  }
  mine <- runs_of(entry)
  replaced <- unlist(lapply(figures, function(figure) figure$supersedes))
  Filter(function(figure) {
    if (identical(figure$figure_id, entry$figure_id)) return(TRUE)
    if (!identical(figure$plotset$plotset_name, entry$plotset$plotset_name)) return(FALSE)
    if (!is.null(figure$superseded_by) || figure$figure_id %in% replaced) return(FALSE)
    runs <- runs_of(figure)
    shared <- intersect(names(runs), names(mine))
    length(shared) > 0L && identical(unname(runs[shared]), unname(mine[shared]))
  }, figures)
}

app_figure_plot <- function(workspace, project, figure) {
  listing <- app_listing(workspace, project)
  app_known(figure, vapply(listing$figures, function(entry) entry$figure_id, ""), "figure")
  entry <- Filter(function(entry) identical(entry$figure_id, figure), listing$figures)[[1]]
  # The plotset as the figures of this drawing have it: the last recorded of those they were
  # drawn from. A change made to another run's figures is recorded under the same name, and is
  # not this drawing's.
  drawing <- app_figure_drawing(listing$figures, entry)
  from <- unlist(lapply(drawing, function(figure) figure$plotset$plotset_id))
  held <- Filter(function(plotset) plotset$plotset_id %in% from, listing$plotsets)
  if (!length(held)) app_stop(404L, "NO_PLOTSET", "The plotset this figure was drawn from is no longer recorded.")
  recorded <- vapply(held, function(plotset) or_default(plotset$recorded_at, ""), "")
  plotset <- held[[which.max(rank(recorded, ties.method = "first"))]]
  at <- match(entry$plotset$plot, vapply(plotset$plots, function(plot) plot$name, ""))
  if (is.na(at)) app_stop(404L, "NO_PLOT", "The plotset no longer has this plot.")
  list(entry = entry, plotset = plotset, at = at, drawing = drawing,
    current = app_current_plotsets(listing)[[plotset$name]])
}

# A figure's bindings as `render-plotset` takes them: each as it was given, so the new figure
# supersedes the one with the same.
app_figure_bindings <- function(entry) {
  vapply(entry$plotset$bindings, function(rule) as.character(or_default(rule$attempt, or_default(rule$run, rule$name))), "")
}

# The patches of a plot or a plotset as one, a `null` kept as the removal it asks for.
app_patch_compose <- function(patches) {
  named <- function(value) is.list(value) && !is.null(names(value))
  merge <- function(target, patch) {
    if (!named(patch)) return(patch)
    if (!named(target)) target <- structure(list(), names = character())
    for (name in names(patch)) {
      target[name] <- list(if (is.null(patch[[name]])) NULL else merge(target[[name]], patch[[name]]))
    }
    target
  }
  Reduce(merge, patches, structure(list(), names = character()))
}

# One member of a patch, by its path: set (a NULL is written as `null`) or taken out.
app_patch_put <- function(patch, parts, value, remove = FALSE) {
  if (!is.list(patch) || is.null(names(patch))) patch <- structure(list(), names = character())
  name <- parts[1]
  if (length(parts) == 1L) {
    if (remove) patch[[name]] <- NULL else patch[name] <- list(value)
    return(patch)
  }
  patch[[name]] <- app_patch_put(patch[[name]], parts[-1], value, remove)
  patch
}

# A patch with no member left empty.
app_patch_prune <- function(value) {
  if (!is.list(value) || is.null(names(value))) return(value)
  value <- lapply(value, app_patch_prune)
  value[!vapply(value, function(inner) is.list(inner) && !is.null(names(inner)) && !length(inner), TRUE)]
}

# The merge patch that turns the theme `from` into the theme `to`.
app_theme_diff <- function(from, to) {
  named <- function(value) is.list(value) && !is.null(names(value))
  out <- structure(list(), names = character())
  for (name in union(names(from), names(to))) {
    if (is.null(to[[name]])) {
      if (!is.null(from[[name]])) out[name] <- list(NULL)
    } else if (named(from[[name]]) && named(to[[name]])) {
      inner <- app_theme_diff(from[[name]], to[[name]])
      if (length(inner)) out[[name]] <- inner
    } else if (!isTRUE(all.equal(from[[name]], to[[name]], check.attributes = FALSE))) {
      out[[name]] <- to[[name]]
    }
  }
  out
}

# The watermark's settings a person changes on a figure.
app_watermark_fields <- function() {
  list(
    list(name = "text", kind = "text", description = "The mark's text, in every state of the figure. Left empty, the figure's status gives it: DRAFT, REVIEWED, and none once it is final."),
    list(name = "opacity", kind = "number", description = "From 0 (invisible) to 1 (solid)."),
    list(name = "angle", kind = "number", description = "Degrees, counter-clockwise."),
    list(name = "size", kind = "number", description = "The text's size, in CSS pixels.")
  )
}

# The themes a plot is drawn under, layer by layer: the plotset's base with its patches
# (`under`), the theme the plot has of its own where it has one (`own`, a theme recorded in
# the plot's patch whole, by its name), and what is drawn (`drawn`).
app_plot_themes <- function(workspace, project, plotset, plot) {
  base <- or_default(plotset$theme$base, "light")
  under <- app_theme_document(workspace, project, base)
  for (patch in plotset$theme$patches) under <- app_merge_patch(under, patch)
  patch <- app_patch_compose(plot$theme_patches)
  drawn <- app_merge_patch(under, patch)
  own <- NULL
  if (is.character(patch$name) && !identical(patch$name, under$name)) {
    whole <- tryCatch(app_theme_document(workspace, project, patch$name), error = function(error) NULL)
    if (!is.null(whole)) {
      for (one in plotset$theme$patches) whole <- app_merge_patch(whole, one)
      own <- whole
    }
  }
  list(base = base, under = under, own = own, drawn = drawn, patch = patch)
}

# Editing a trace offers the same choices as drawing it.
app_figure_options <- function(workspace, pid, found) {
  builder <- found$plotset$plots[[found$at]]$builder
  options <- app_builder_options(builder)
  if (identical(builder, "posterior-trace")) {
    attempt <- found$entry$sources[[1]]$attempt_id
    choices <- app_run_coordinates(workspace, pid, attempt)
    values <- unlist(choices$coordinates)
    flags <- vapply(values, app_trace_flag, "")
    for (i in seq_along(options)) {
      of <- flags == options[[i]]$flag
      if (any(of)) {
        options[[i]]$choices <- as.list(unname(values[of]))
        options[[i]]$labels <- as.list(unlist(choices$labels)[of])
      }
    }
  }
  options
}

app_figure_settings <- function(workspace, pid, figure) {
  project <- app_project(workspace, pid)
  app_need_cli("Reading a figure's settings")
  found <- app_figure_plot(workspace, project, figure)
  plot <- found$plotset$plots[[found$at]]
  options <- app_figure_options(workspace, pid, found)
  set <- app_plot_settings(plot$arguments, options)$values
  shape <- app_theme_shape(workspace)
  themes <- app_plot_themes(workspace, project, found$plotset, plot)
  theme <- themes$drawn
  known <- app_themes(workspace, pid)$themes
  # What the figure has beyond its theme: the plot's theme of its own, or the plotset's.
  beside <- app_theme_diff(or_default(themes$own, themes$under), theme)
  empty <- structure(list(), names = character())
  mine <- if (!is.null(themes$own)) Filter(function(entry) identical(entry$name, themes$own$name), known)
  builders <- vapply(found$plotset$plots, function(other) other$builder, "")
  plots_named <- vapply(found$plotset$plots, function(other) other$name, "")
  plots_drawn <- unique(vapply(found$drawing, function(other) other$plotset$plot, ""))
  list(
    figure = figure, plot = plot$name, builder = plot$builder, plotset = found$plotset$name,
    current = is.null(found$entry$superseded_by),
    checked = length(plot$check) > 0L || length(plot$checks) > 0L,
    options = lapply(options, function(option) {
      c(option, list(value = if (isTRUE(set[[option$id]])) TRUE else as.list(set[[option$id]])))
    }),
    size = or_default(plot$size, found$plotset$size), own_size = !is.null(plot$size),
    plots = length(plots_drawn), same_builder = sum(builders[plots_named %in% plots_drawn] == plot$builder),
    theme = list(
      base = if (length(mine)) mine[[length(mine)]]$id else themes$base,
      plotset_base = themes$base, own_base = length(mine) > 0L, bases = known,
      plots = length(plots_drawn),
      controls = lapply(shape$controls, function(control) c(control, list(value = app_theme_at(theme, control$path)))),
      footer_fields = shape$footer_fields, footer = or_default(theme$footer$fields, list()),
      fields = shape[c("typography", "colors")],
      watermark_fields = lapply(app_watermark_fields(), function(entry) {
        c(entry, list(value = theme$watermark[[entry$name]]))
      }),
      effective = list(typography = theme$typography, colors = theme$colors),
      typography = or_default(beside$typography, empty), colors = or_default(beside$colors, empty))
  )
}

# The plotset a change to a figure asks for, not yet recorded. `scope` says how far the
# page and the theme's settings reach: `figure` writes them into this plot alone; `plotset`
# writes them into the plotset and takes them out of every plot's own patch, so every figure
# of the plotset is drawn with them. A builder's options are this plot's own, or with
# `options_scope = "builder"` every plot's of the plotset that runs the same builder.
# Only what is given is changed: a setting left out of `size` and `theme` stays as it is.
app_figure_target <- function(workspace, pid, project, found, values = NULL, size = NULL, theme = NULL,
                              scope = "figure", options_scope = "figure") {
  if (!scope %in% c("figure", "plotset")) app_stop(400L, "BAD_OPTION", "A change is this figure's or the plotset's.")
  if (!options_scope %in% c("figure", "builder")) app_stop(400L, "BAD_OPTION", "A builder's options are this figure's or every figure's of the same builder.")
  all <- identical(scope, "plotset")
  empty <- structure(list(), names = character())
  document <- found$plotset
  for (field in c("plotset_id", "recorded_at", "agent", "supersedes")) document[[field]] <- NULL
  at <- found$at
  builder <- document$plots[[at]]$builder
  if (!is.null(values)) {
    options <- app_figure_options(workspace, pid, found)
    unknown <- setdiff(names(values), vapply(options, function(option) option$id, ""))
    if (length(unknown)) app_stop(400L, "BAD_OPTION", sprintf("`mantra plot %s` has no option `%s`.", builder, unknown[1]))
    set <- list()
    for (option in options) {
      value <- values[[option$id]]
      if (identical(option$type, "flag")) {
        if (isTRUE(value)) set <- c(set, list(option$flag))
        next
      }
      value <- trimws(as.character(unlist(value)))
      value <- value[nzchar(value)]
      if (!length(value)) next
      if (option$type %in% c("number", "integer") && anyNA(suppressWarnings(as.numeric(value)))) {
        app_stop(400L, "BAD_VALUE", sprintf("`%s` takes a number.", option$flag))
      }
      if (length(option$choices) && !all(value %in% unlist(option$choices))) {
        app_stop(400L, "BAD_VALUE", sprintf("`%s` is one of: %s.", option$flag, paste(unlist(option$choices), collapse = ", ")))
      }
      if (!isTRUE(option$multiple)) value <- value[1]
      for (one in value) set <- c(set, list(option$flag, one))
    }
    for (index in seq_along(document$plots)) {
      other <- document$plots[[index]]
      if (index != at && !(identical(options_scope, "builder") && identical(other$builder, builder))) next
      document$plots[[index]]$arguments <- c(app_plot_settings(other$arguments, options)$kept, set)
    }
  }
  if (!is.null(size)) {
    page <- or_default(document$plots[[at]]$size, document$size)
    for (name in intersect(names(size), c("width", "height", "dpi"))) {
      number <- suppressWarnings(as.numeric(or_default(size[[name]], NA)))
      if (length(number) != 1L || is.na(number) || number <= 0) app_stop(400L, "BAD_VALUE", sprintf("The page's %s is a positive number.", name))
      page[[name]] <- number
    }
    same <- function(one, other) isTRUE(all.equal(unname(unlist(one[c("width", "height", "dpi")])), unname(unlist(other[c("width", "height", "dpi")]))))
    if (all) {
      document$size <- page
      for (index in seq_along(document$plots)) document$plots[[index]]$size <- NULL
    } else {
      # A page the same as the plotset's is the plotset's.
      document$plots[[at]]$size <- if (same(page, document$size)) NULL else page
    }
  }
  cleared <- character()
  if (!is.null(theme)) {
    shape <- app_theme_shape(workspace)
    chosen <- if (is.character(theme$base) && length(theme$base) == 1L && nzchar(theme$base)) theme$base
    if (!is.null(chosen)) {
      known <- vapply(app_themes(workspace, pid)$themes, function(entry) entry$id, "")
      if (!chosen %in% known) app_stop(404L, "NO_THEME", "This project has no such theme.")
    }
    before <- or_default(document$theme$base, "light")
    without_colors <- function(patches) {
      patches <- lapply(patches, function(patch) { patch$colors <- NULL; patch })
      patches <- patches[lengths(patches) > 0L]
      if (length(patches)) patches
    }
    if (all) {
      if (!is.null(chosen)) {
        # Every plot is drawn under the theme: a plot's theme of its own goes, and with
        # another theme the colours a plot was given against the one before.
        for (index in seq_along(document$plots)) {
          other <- document$plots[[index]]
          held <- app_patch_compose(other$theme_patches)
          if (is.character(held$name)) {
            document$plots[[index]]$theme_patches <- NULL
          } else if (!identical(before, chosen) && !is.null(held$colors)) {
            cleared <- c(cleared, other$name)
            document$plots[[index]]$theme_patches <- without_colors(other$theme_patches)
          }
        }
        document$theme$base <- chosen
      }
      under <- app_theme_document(workspace, project, or_default(document$theme$base, "light"))
      rest <- under
      patch <- app_patch_compose(document$theme$patches)
    } else {
      themes <- app_plot_themes(workspace, project, document, document$plots[[at]])
      under <- themes$under
      rest <- or_default(themes$own, under)
      patch <- themes$patch
      if (!is.null(chosen)) {
        # The plotset's theme stays; this plot's patch becomes what turns it into the other.
        whole <- app_theme_document(workspace, project, chosen)
        for (one in document$theme$patches) whole <- app_merge_patch(whole, one)
        # What the figure had beside its theme it keeps, but for the colours, which were
        # chosen against the theme before.
        beside <- app_theme_diff(rest, themes$drawn)
        if (!is.null(beside$colors)) cleared <- document$plots[[at]]$name
        beside$colors <- NULL
        patch <- app_patch_compose(list(app_theme_diff(under, whole), beside))
        rest <- whole
      }
    }
    touched <- character()
    # A setting the same as what is under the patch is not written into it. `NULL` is "as
    # the theme has it".
    put <- function(path, value) {
      if (is.null(value)) value <- app_theme_at(rest, path)
      same <- isTRUE(all.equal(value, app_theme_at(under, path), check.attributes = FALSE))
      patch <<- app_patch_put(patch, strsplit(path, ".", fixed = TRUE)[[1]], value, remove = same)
      touched <<- c(touched, path)
    }
    paths <- vapply(shape$controls, function(control) control$path, "")
    unknown <- setdiff(names(theme$show), paths)
    if (length(unknown)) app_stop(400L, "BAD_OPTION", sprintf("A theme has no `%s` to keep or leave out.", unknown[1]))
    for (control in shape$controls) {
      value <- theme$show[[control$path]]
      if (is.null(value)) next
      if (identical(control$kind, "toggle")) {
        if (!is.logical(value) || length(value) != 1L || is.na(value)) app_stop(400L, "BAD_VALUE", sprintf("`%s` is kept or not.", control$path))
      } else if (!is.character(value) || length(value) != 1L || !value %in% unlist(control$choices)) {
        app_stop(400L, "BAD_VALUE", sprintf("`%s` is one of: %s.", control$path, paste(unlist(control$choices), collapse = ", ")))
      }
      put(control$path, value)
    }
    if (!is.null(theme$footer)) {
      kept <- as.character(unlist(theme$footer))
      if (!all(kept %in% unlist(shape$footer_fields))) app_stop(400L, "BAD_VALUE", "The footer prints only the fields MANTRA names.")
      # In the theme's own order, so ticking a field back puts it where it was.
      put("footer.fields", as.list(intersect(unlist(shape$footer_fields), kept)))
    }
    for (part in c("typography", "colors")) {
      given <- theme[[part]]
      unknown <- setdiff(names(given), vapply(shape[[part]], function(field) field$name, ""))
      if (length(unknown)) app_stop(400L, "BAD_OPTION", sprintf("A theme has no %s `%s`.", part, unknown[1]))
      for (name in names(given)) {
        value <- given[[name]]
        if (is.null(value) || identical(value, "")) {
          value <- NULL
        } else if (identical(part, "typography")) {
          value <- suppressWarnings(as.numeric(value))
          if (is.na(value) || value <= 0) app_stop(400L, "BAD_VALUE", sprintf("The size of `%s` is a positive number; leave it out with its checkbox, not with 0.", name))
        } else if (!grepl("^#[0-9a-fA-F]{6}$", value)) {
          app_stop(400L, "BAD_VALUE", sprintf("The colour of `%s` is written `#rrggbb`.", name))
        }
        put(paste(part, name, sep = "."), value)
      }
    }
    marks <- app_watermark_fields()
    unknown <- setdiff(names(theme$watermark), vapply(marks, function(entry) entry$name, ""))
    if (length(unknown)) app_stop(400L, "BAD_OPTION", sprintf("A watermark has no `%s`.", unknown[1]))
    for (entry in marks) {
      if (!entry$name %in% names(theme$watermark)) next
      value <- theme$watermark[[entry$name]]
      path <- paste("watermark", entry$name, sep = ".")
      if (is.null(value) || identical(trimws(as.character(value)), "")) {
        put(path, NULL)
      } else if (identical(entry$kind, "text")) {
        put(path, trimws(as.character(value)))
      } else {
        number <- suppressWarnings(as.numeric(value))
        bad <- is.na(number) || (identical(entry$name, "opacity") && (number < 0 || number > 1)) || (identical(entry$name, "size") && number <= 0)
        if (bad) app_stop(400L, "BAD_VALUE", switch(entry$name, opacity = "The watermark's opacity is from 0 to 1.",
          size = "The watermark's size is a positive number.", "The watermark's angle is a number of degrees."))
        put(path, number)
      }
    }
    patch <- app_patch_prune(patch)
    if (all) {
      document$theme$patches <- if (length(patch)) list(patch)
      # What the plotset now says, no plot says otherwise.
      for (index in seq_along(document$plots)) {
        held <- app_patch_compose(document$plots[[index]]$theme_patches)
        for (path in touched) held <- app_patch_put(held, strsplit(path, ".", fixed = TRUE)[[1]], NULL, remove = TRUE)
        held <- app_patch_prune(held)
        document$plots[[index]]$theme_patches <- if (length(held)) list(held)
      }
    } else {
      document$plots[[at]]$theme_patches <- if (length(patch)) list(patch)
    }
  }
  list(document = document, at = at, cleared = cleared)
}

app_plotset_json <- function(document) {
  jsonlite::toJSON(document, auto_unbox = TRUE, null = "null", digits = NA)
}

app_figure_edit <- function(workspace, pid, figure, values = NULL, size = NULL, theme = NULL,
                            scope = "figure", options_scope = "figure") {
  project <- app_project(workspace, pid)
  app_need_cli("Changing a figure")
  found <- app_figure_plot(workspace, project, figure)
  target <- app_figure_target(workspace, pid, project, found, values, size, theme,
    or_default(scope, "figure"), or_default(options_scope, "figure"))
  document <- target$document
  plot <- document$plots[[target$at]]
  scratch <- tempfile("mantralite-plotset-")
  dir.create(scratch)
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  path <- file.path(scratch, "plotset.json")
  writeLines(app_plotset_json(document), path, useBytes = TRUE)
  check <- unclass(app_quiet(mantra_project_validate_plotset(path, project$path, progress = FALSE)))
  if (!isTRUE(check$valid)) {
    problems <- vapply(check$problems, function(problem) if (is.character(problem)) problem else paste(unlist(problem), collapse = ": "), "")
    app_stop(422L, "INVALID_PLOTSET", paste(c("MANTRA does not accept these settings.", problems), collapse = " "))
  }
  # The settings are tried before they are recorded: a plotset whose plot cannot be drawn
  # would stay recorded that way.
  app_quiet(mantra_project_add_plotset(path, project$path, name = document$name, progress = FALSE))
  # Each figure is drawn again with its own bindings, and only the figures the change reaches:
  # this one, or those drawn with it.
  wide <- identical(scope, "plotset") || identical(options_scope, "builder")
  reached <- if (wide) found$drawing else list(found$entry)
  by_runs <- split(reached, vapply(reached, function(entry) paste(c(names(app_figure_bindings(entry)), app_figure_bindings(entry)), collapse = " "), ""))
  drawn <- list(plots = list())
  rendered <- character()
  for (group in by_runs) {
    bound <- app_figure_bindings(group[[1]])
    plots <- unique(vapply(group, function(entry) entry$plotset$plot, ""))
    said <- unclass(app_quiet(mantra_project_render_plotset(document$name, project$path, plots = plots,
      bindings = if (length(bound)) bound, progress = FALSE)))
    drawn$plots <- c(drawn$plots, said$plots)
    rendered <- c(rendered, app_render_code(document$name, project, plots, bound))
  }
  mine <- Filter(function(entry) identical(entry$plot, plot$name), drawn$plots)
  if (!length(mine) || !or_default(mine[[1]]$outcome, "") %in% c("written", "unchanged")) {
    said <- if (length(mine)) mine[[1]][setdiff(names(mine[[1]]), c("plot", "outcome", "sources"))]
    reason <- if (length(said)) unlist(said) else "MANTRA gave no reason."
    # Put back what was recorded under the name, so the plotset still draws.
    writeLines(app_plotset_json(local({
      before <- found$current
      for (field in c("plotset_id", "recorded_at", "agent", "supersedes")) before[[field]] <- NULL
      before
    })), path, useBytes = TRUE)
    app_quiet(mantra_project_add_plotset(path, project$path, name = document$name, progress = FALSE))
    app_stop(422L, "NOT_DRAWN", paste("MANTRA could not draw the figure with these settings:", paste(unlist(reason), collapse = " ")))
  }
  others <- Filter(function(entry) !identical(entry$plot, plot$name) && identical(entry$outcome, "written"), drawn$plots)
  list(
    figure = mine[[1]]$figure_id, outcome = mine[[1]]$outcome, supersedes = mine[[1]]$supersedes, plot = plot$name,
    cleared = as.list(target$cleared),
    also = as.list(vapply(others, function(entry) entry$plot, "")),
    failed = as.list(vapply(Filter(function(entry) identical(entry$outcome, "failed"), drawn$plots), function(entry) entry$plot, "")),
    code = paste(
      sprintf("# plotset.json: the plotset `%s` with the plot `%s` as: mantra plot %s %s", document$name, plot$name, plot$builder,
        paste(vapply(plot$arguments, function(item) if (is.character(item)) item else paste0("<", names(item)[1], ">"), ""), collapse = " ")),
      sprintf("mantra_project_add_plotset(\"plotset.json\", %s, name = %s)", quote_r(project$path), quote_r(document$name)),
      paste(rendered, collapse = "\n"), sep = "\n")
  )
}

# A run written out as a bundle, once: what a builder reads when it is given a source.
app_run_bundle_dir <- function(workspace, project, run) {
  directory <- file.path(app_project_file_dir(workspace, project), paste0("bundle-", gsub("[^A-Za-z0-9_-]", "-", run)))
  if (!file.exists(file.path(directory, "manifest.json"))) {
    unlink(directory, recursive = TRUE)
    app_quiet(mantra_project_materialize(run, project$path, directory, progress = FALSE))
  }
  directory
}

# The figure as its settings would draw it, with nothing recorded: no plotset, no figure, so
# no figure id in its footer. The theme and the page are drawn on the specification the
# recorded figure holds; where a builder's options changed the specification is built again
# from the figure's own runs. A plot that runs a check first is not built again here (the
# check is the long part), and the answer says so.
app_figure_preview <- function(workspace, pid, figure, values = NULL, size = NULL, theme = NULL,
                               scope = "figure", options_scope = "figure") {
  project <- app_project(workspace, pid)
  app_need_cli("Previewing a figure")
  found <- app_figure_plot(workspace, project, figure)
  target <- app_figure_target(workspace, pid, project, found, values, size, theme,
    or_default(scope, "figure"), or_default(options_scope, "figure"))
  document <- target$document
  plot <- document$plots[[target$at]]
  recorded <- found$plotset$plots[[found$at]]
  manifest <- unclass(app_quiet(mantra_project_show(figure, project$path, progress = FALSE)))
  manifest <- or_default(manifest$manifest, manifest)
  scratch <- tempfile("mantralite-preview-")
  dir.create(scratch)
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  hex <- or_default(manifest$spec$hex, "")
  spec <- file.path(project$path, "objects", or_default(manifest$spec$algorithm, "sha256"), substr(hex, 1L, 2L), hex)
  note <- NULL
  changed <- !identical(as.character(app_plotset_json(plot$arguments)), as.character(app_plotset_json(recorded$arguments)))
  if (changed && (length(plot$check) || length(plot$checks))) {
    note <- "This plot runs a check before it is drawn, so the preview shows the page and the theme on the recorded data; the builder's options show when it is drawn again."
  } else if (changed || !file.exists(spec)) {
    runs <- stats::setNames(lapply(manifest$sources, function(source) source$run_id), vapply(manifest$sources, function(source) source$name, ""))
    arguments <- vapply(plot$arguments, function(item) {
      if (is.character(item)) return(item)
      if (!is.null(item$source)) {
        run <- runs[[item$source]]
        if (is.null(run)) app_stop(422L, "NO_PREVIEW", sprintf("The figure records no run for its source `%s`.", item$source))
        directory <- app_run_bundle_dir(workspace, project, run)
        part <- or_default(item$part, "bundle")
        if (identical(part, "bundle")) return(directory)
        return(file.path(directory, read_json_file(file.path(directory, "manifest.json"))[[part]]$path))
      }
      if (!is.null(item$document)) {
        path <- file.path(scratch, paste0(app_slug(item$document), ".json"))
        writeLines(app_plotset_json(document$documents[[item$document]]), path, useBytes = TRUE)
        return(path)
      }
      app_stop(422L, "NO_PREVIEW", "This plot reads a check's summary, which a preview does not run.")
    }, "")
    spec <- file.path(scratch, "figure.json")
    built <- tryCatch(jsonlite::fromJSON(rust_run(c("mantra", "plot", plot$builder, arguments, "--output", spec),
      package_version(), "app_figure_preview()"), simplifyVector = FALSE), error = function(error) error)
    if (inherits(built, "error") || !file.exists(spec)) {
      said <- if (inherits(built, "error")) conditionMessage(built) else or_default(built$error, "it wrote no figure.")
      # A reason names the inputs, never a path of the bundle a run was written out to.
      said <- gsub(app_project_file_dir(workspace, project), "", paste(unlist(said), collapse = " "), fixed = TRUE)
      app_stop(422L, "NOT_DRAWN", paste("MANTRA could not draw the figure with these settings:", said))
    }
  }
  whole <- app_plot_themes(workspace, project, document, plot)$drawn
  themed <- file.path(scratch, "theme.json")
  writeLines(app_plotset_json(whole), themed, useBytes = TRUE)
  page <- or_default(plot$size, document$size)
  file <- paste0("preview-", substr(gsub("[^A-Za-z0-9]", "", figure), 4L, 15L), "-", format(round(as.numeric(Sys.time()) * 1000), scientific = FALSE), ".svg")
  directory <- app_project_file_dir(workspace, project)
  unlink(list.files(directory, pattern = "^preview-.*\\.svg$", full.names = TRUE))
  drawn <- tryCatch(app_quiet(mantra_plot_render(spec, "svg", file.path(directory, file), width = page$width, height = page$height,
    theme = themed, status = or_default(manifest$lifecycle, "draft"), progress = FALSE)), error = function(error) error)
  if (inherits(drawn, "error")) app_stop(422L, "NOT_DRAWN", paste("MANTRA could not draw the figure with these settings:", conditionMessage(drawn)))
  list(url = paste("files", project$id, file, sep = "/"), note = note, rebuilt = changed && is.null(note),
    cleared = as.list(target$cleared))
}
