# What mantra_app() shows of one project: its models with their lineage, its runs, comparisons,
# decisions, plotsets and figures. `R/app-lineage.R` says how the models are related. Every value is one a `mantra project` report holds; this
# file arranges them for the page and computes nothing.

app_short <- function(id) {
  if (is.null(id)) return(NULL)
  parts <- strsplit(id, ":", fixed = TRUE)[[1]]
  if (length(parts) == 2L) paste0(parts[[1]], ":", substr(parts[[2]], 1L, 12L)) else id
}

# The names `refs.json` gives, by the id each names.
app_ref_names <- function(listing) {
  refs <- listing$refs$refs
  names_of <- list()
  for (name in names(refs)) {
    id <- refs[[name]]$id
    names_of[[id]] <- c(names_of[[id]], name)
  }
  names_of
}

# The revisions a derivation names, each with the field that named it. Lineage is a graph: a
# composed revision has several, and an initialized one has its base and the attempt whose
# estimates it carries.
app_derivation_sources <- function(derivation) {
  sources <- list()
  for (field in setdiff(names(derivation), "kind")) {
    values <- unlist(derivation[[field]], use.names = FALSE)
    for (value in values[is.character(values) & startsWith(as.character(values), "rev:")]) {
      sources[[length(sources) + 1L]] <- list(source = value, role = field)
    }
  }
  sources
}

app_run_row <- function(row, selected) {
  # A run that failed has no result.
  result <- if (is.list(row$result)) row$result else list()
  list(
    attempt_id = row$attempt_id, run_id = row$run_id, command = row$command,
    names = as.list(unlist(row$attempt_names)), revision_id = row$revision_id, view_id = row$view_id,
    execution_state = row$execution_state, scientific_status = row$scientific_status,
    objective_name = result$objective_name, objective = result$objective,
    converged = result$converged, warnings_count = row$warnings_count,
    failures_count = row$failures_count, selected_by = as.list(selected[[row$attempt_id]])
  )
}

# The symbols of the parameters a comparison lists, each run's read from the model it fitted. A
# parameter that is not the same thing in every run keeps its name.
app_comparison_symbols <- function(comparison, model_of) {
  maps <- lapply(comparison$results, function(result) {
    ids <- vapply(result$parameters, function(parameter) parameter$id, "")
    # An occasion's variance is called an omega there, so the model is asked, not the kind.
    model <- if (!is.null(result$attempt_id)) model_of(result$attempt_id)
    kinds <- vapply(result$parameters, function(parameter) or_default(parameter$kind, NA_character_), "")
    cells <- unique(rbind(model_cells(model), model_cells(model, comparison = TRUE)))
    list(ids = ids, map = app_symbols(ids, kinds, model,
      targets = lapply(result$parameters, function(parameter) parameter[["target"]]), cells = cells))
  })
  shared <- structure(list(), names = character())
  for (id in unique(unlist(lapply(maps, function(entry) entry$ids)))) {
    said <- unique(lapply(Filter(function(entry) id %in% entry$ids, maps), function(entry) entry$map[[id]]))
    if (length(said) == 1L && !is.null(said[[1]])) shared[[id]] <- said[[1]]
  }
  # Different parameters of different models may still read alike side by side.
  read <- vapply(shared, function(entry) paste(entry$base, entry$sub), "")
  shared[!read %in% read[duplicated(read)]]
}

app_comparison_summary <- function(comparison, names_of, model_of = function(attempt) NULL) {
  list(
    symbols = app_comparison_symbols(comparison, model_of),
    id = comparison$comparison_id, names = as.list(names_of[[comparison$comparison_id]]),
    recorded_at = comparison$recorded_at, reference = comparison$reference,
    candidates = lapply(comparison$candidates, function(candidate) {
      list(attempt_id = candidate$attempt_id, revision_id = candidate$revision_id,
        standing = candidate$standing$kind)
    }),
    counts = comparison$counts, ranking = comparison$ranking$verdict,
    uncertainty = comparison$uncertainty$verdict,
    checks = lapply(comparison$checks, function(check) {
      list(rule = check$rule, holds = check$holds, gates = check$gates,
        reference = check$reference, candidates = check$candidates)
    }),
    results = lapply(comparison$results, function(result) {
      list(attempt_id = result$attempt_id, objective = result$objective,
        objective_name = result$objective_name, converged = result$converged,
        parameters = result$parameters)
    })
  )
}

app_figure_summary <- function(figure) {
  list(
    id = figure$figure_id, short_id = app_short(figure$figure_id), title = figure$title,
    builder = figure$builder, plotset = figure$plotset$plotset_name,
    plotset_id = figure$plotset$plotset_id, plot = figure$plotset$plot,
    lifecycle = figure$lifecycle, recorded_at = figure$recorded_at,
    formats = lapply(figure$exports, function(export) export$format),
    width = figure$render$width, height = figure$render$height,
    sources = lapply(figure$sources, function(source) {
      list(name = source$name, attempt_id = source$attempt_id, command = source$command)
    }),
    supersedes = figure$supersedes, superseded = !is.null(figure$superseded_by)
  )
}

# MANTRA lists figures by id, which says nothing to a reader. Here the plotsets come as they were
# first recorded, the figures of each as the plotset lists its plots, and those of one plot, which
# are of several runs or earlier states, as they were recorded.
app_figures_in_order <- function(figures, plotsets) {
  if (length(figures) < 2L) return(figures)
  text <- function(entries, field) vapply(entries, function(entry) or_default(entry[[field]], ""), "")
  first <- text(plotsets, "name")[order(text(plotsets, "recorded_at"), text(plotsets, "name"), method = "radix")]
  plots <- stats::setNames(lapply(plotsets, function(plotset) text(plotset$plots, "name")), text(plotsets, "plotset_id"))
  drawn <- lapply(figures, function(figure) figure$plotset)
  place <- vapply(drawn, function(from) match(or_default(from$plot, ""), plots[[or_default(from$plotset_id, "")]]), 1L)
  names <- text(drawn, "plotset_name")
  figures[order(match(names, first), names, place, text(figures, "recorded_at"), text(figures, "figure_id"), method = "radix")]
}

# A figure another figure supersedes is an earlier state of it: listed, and marked.
app_figure_summaries <- function(figures, plotsets = list()) {
  summaries <- lapply(app_figures_in_order(figures, plotsets), app_figure_summary)
  earlier <- unlist(lapply(summaries, function(figure) figure$supersedes))
  lapply(summaries, function(figure) {
    figure$superseded <- isTRUE(figure$superseded) || figure$id %in% earlier
    figure
  })
}

app_plotset_summary <- function(plotset, names_of) {
  list(
    id = plotset$plotset_id, name = plotset$name, names = as.list(names_of[[plotset$plotset_id]]),
    description = plotset$description, recorded_at = plotset$recorded_at,
    sources = plotset$sources, inputs = lapply(names(plotset$sources), function(source) list(slot = source, source = source, required = FALSE)),
    plots = lapply(plotset$plots, function(plot) list(name = plot$name, builder = plot$builder)),
    omitted = plotset$omitted
  )
}

# The project as the page reads it.
app_project_payload <- function(workspace, pid) {
  project <- app_project(workspace, pid)
  listing <- app_listing(workspace, project)
  rows <- app_run_table(workspace, project)
  app_cached(workspace, project, "payload", function() {
    names_of <- app_ref_names(listing)
    # The attempts a decision selected, by the decision's name.
    # A decision a later one supersedes no longer stands: it selects nothing.
    replaced <- unlist(lapply(listing$decisions, function(decision) decision$supersedes))
    selected <- list()
    for (decision in listing$decisions) {
      if (identical(decision$outcome$kind, "selected") && !decision$decision_id %in% replaced) {
        label <- or_default(names_of[[decision$decision_id]][1], app_short(decision$decision_id))
        selected[[decision$outcome$attempt_id]] <- c(selected[[decision$outcome$attempt_id]], label)
      }
    }
    # The reports each run kept, so the page offers only the views a run can fill.
    kept <- list()
    for (run in listing$runs) {
      kept[[run$attempt_id]] <- as.list(vapply(run$artifacts, function(artifact) or_default(artifact$kind, ""), ""))
    }
    reads <- app_run_reads(listing)
    runs <- lapply(rows, function(row) {
      c(app_run_row(row, selected), list(artifacts = or_default(kept[[row$attempt_id]], list()), reads = reads[[row$attempt_id]]))
    })
    by_revision <- split(runs, vapply(runs, function(run) or_default(run$revision_id, ""), ""))
    edges <- list()
    nodes <- lapply(listing$revisions, function(revision) {
      id <- revision$revision_id
      sources <- app_derivation_sources(revision$derivation)
      for (source in sources) {
        edges[[length(edges) + 1L]] <<- list(from = source$source, to = id,
          relation = revision$derivation$kind, role = source$role, capture = revision$capture)
      }
      mine <- unname(by_revision[[id]])
      run_names <- unlist(lapply(mine, function(run) run$names))
      revision_names <- names_of[[id]]
      list(
        id = id, short_id = app_short(id),
        label = or_default(c(revision_names, run_names)[1], app_short(id)),
        names = as.list(revision_names), model_id = revision$model$model_id,
        semantic_hash = revision$model$semantic_hash, relation = revision$derivation$kind,
        capture = revision$capture, note = revision$note, recorded_at = revision$recorded_at,
        parents = lapply(sources, function(source) source$source),
        runs = or_default(mine, list()),
        selected = any(vapply(mine, function(run) length(run$selected_by) > 0L, logical(1)))
      )
    })
    revision_of <- stats::setNames(lapply(rows, function(row) row$revision_id),
      vapply(rows, function(row) row$attempt_id, ""))
    models <- new.env(parent = emptyenv())
    model_of <- function(attempt) {
      revision <- revision_of[[attempt]]
      if (is.null(revision)) return(NULL)
      if (!exists(revision, envir = models, inherits = FALSE)) {
        assign(revision, tryCatch(app_model_object(project, listing, revision)$model, error = function(error) NULL), envir = models)
      }
      get(revision, envir = models, inherits = FALSE)
    }
    list(
      id = project$id, name = project$name, relative = project$relative,
      project_id = project$project_id, created_at = project$created_at,
      generation = listing$refs$generation,
      models = nodes, edges = edges, runs = runs, tree = app_models(listing, runs, names_of),
      comparisons = lapply(listing$comparisons, app_comparison_summary, names_of = names_of, model_of = model_of),
      decisions = lapply(listing$decisions, function(decision) {
        list(id = decision$decision_id, names = as.list(names_of[[decision$decision_id]]),
          comparison = decision$comparison, outcome = decision$outcome,
          rationale = decision$rationale, criteria = decision$criteria,
          counts = decision$counts, recorded_at = decision$recorded_at,
          supersedes = decision$supersedes, superseded = decision$decision_id %in% replaced)
      }),
      plotsets = lapply(listing$plotsets, app_plotset_summary, names_of = names_of),
      figures = app_figure_summaries(listing$figures, listing$plotsets),
      views = lapply(listing$views, function(view) {
        list(id = view$view_id, names = as.list(names_of[[view$view_id]]),
          subjects = view$effective$subject_count, records = view$effective$record_count,
          origin = app_view_origin(app_view_data(listing, view)))
      })
    )
  })
}

# An id the page sends is checked against what the project lists before it reaches a command.
app_known <- function(value, known, what) {
  if (!is.character(value) || length(value) != 1L || !value %in% known) {
    app_stop(404L, "UNKNOWN_ID", sprintf("This project has no such %s.", what))
  }
  value
}

app_project_file_dir <- function(workspace, project) {
  directory <- file.path(workspace$files, project$id)
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  directory
}

# One artifact of a run, written once: a run and its artifacts never change.
app_run_artifact <- function(workspace, project, attempt, kind) {
  app_need_cli("Reading a run")
  rows <- app_run_table(workspace, project)
  app_known(attempt, vapply(rows, function(row) row$attempt_id, ""), "run")
  path <- file.path(app_project_file_dir(workspace, project),
    paste0(gsub("[^A-Za-z0-9_-]", "-", attempt), ".", kind, ".json"))
  if (!file.exists(path)) {
    written <- tryCatch(
      app_quiet(mantra_project_artifact(attempt, project$path, kind, output = path, progress = FALSE)),
      error = function(error) error
    )
    if (inherits(written, "error") || !file.exists(path)) {
      app_stop(404L, "NO_ARTIFACT", if (inherits(written, "error")) conditionMessage(written) else
        sprintf("This run holds no `%s`.", kind))
    }
  }
  path
}

# A run's estimates, as the parameter table reads any fit.
app_run_parameters <- function(workspace, pid, attempt) {
  project <- app_project(workspace, pid)
  path <- app_run_artifact(workspace, project, attempt, "fit_estimates")
  subject <- new.env(parent = emptyenv())
  subject$result <- mantra_read_result(path, "fit")
  payload <- app_parameters_payload(subject)
  if (is.null(payload)) app_stop(404L, "NO_PARAMETERS", "This run has no parameter estimates.")
  payload$code <- paste(
    sprintf("mantra_project_artifact(%s, %s, \"fit_estimates\", output = \"fit.json\")",
      quote_r(attempt), quote_r(project$path)),
    "fit <- mantra_read_result(\"fit.json\", \"fit\")",
    "mantra_parameters(fit)", sep = "\n")
  payload
}

# A VPC request to start from for each endpoint of the model a run fitted: MANTRA wants the
# endpoint named when there are several, and a categorical check for a discrete one.
app_run_vpc_requests <- function(workspace, pid, attempt) {
  project <- app_project(workspace, pid)
  rows <- Filter(function(row) identical(row$attempt_id, attempt), app_run_table(workspace, project))
  if (!length(rows)) app_stop(404L, "UNKNOWN_ID", "This project has no such run.")
  model <- app_revision_model(workspace, pid, rows[[1]]$revision_id)
  several <- length(model$endpoints) > 1L
  list(endpoints = lapply(model$endpoints, function(endpoint) {
    likelihood <- or_default(endpoint$likelihood, "")
    request <- app_vpc_request_default
    if (grepl("bernoulli", likelihood)) {
      request <- sub("mantra.vpc-request", "mantra.categorical-vpc-request", request, fixed = TRUE)
      request <- sub('  "quantiles": [0.05, 0.5, 0.95],\n', '  "categories": {"kind": "levels", "levels": [0, 1]},\n', request, fixed = TRUE)
      request <- sub('  "correction": {"kind": "none"},\n', '  "statistic": "at_least",\n', request, fixed = TRUE)
    }
    if (several) request <- sub('  "x":', sprintf('  "endpoint": "%s",\n  "x":', endpoint$id), request, fixed = TRUE)
    list(id = endpoint$id, likelihood = likelihood, request = request)
  }))
}

app_run_uncertainty <- function(workspace, pid, attempt) {
  project <- app_project(workspace, pid)
  path <- app_run_artifact(workspace, project, attempt, "parameter_uncertainty_report")
  row <- Filter(function(row) identical(row$attempt_id, attempt), app_run_table(workspace, project))[[1]]
  model <- tryCatch(app_model_object(project, app_listing(workspace, project), row$revision_id)$model, error = function(error) NULL)
  payload <- app_uncertainty_payload(read_json_file(path), model)
  if (is.null(payload)) app_stop(404L, "NO_UNCERTAINTY", "This run has no uncertainty report.")
  payload$code <- paste(
    sprintf("mantra_project_artifact(%s, %s, \"parameter_uncertainty_report\", output = \"uncertainty.json\")",
      quote_r(attempt), quote_r(project$path)),
    "mantra_read_result(\"uncertainty.json\", \"uncertainty\")", sep = "\n")
  payload
}

# A revision's model package is an object of the store, named by the digest the revision
# records. It is read as the session's model is, and inspected when the command line is there.
app_revision_model <- function(workspace, pid, revision) {
  project <- app_project(workspace, pid)
  app_model(app_model_object(project, app_listing(workspace, project), revision))
}

app_model_object <- function(project, listing, revision) {
  recorded <- Filter(function(entry) identical(entry$revision_id, revision), listing$revisions)
  if (!length(recorded)) app_stop(404L, "UNKNOWN_ID", "This project has no such model.")
  hex <- recorded[[1]]$model$digest$hex
  if (!is.character(hex) || !grepl("^[0-9a-f]{64}$", hex)) app_stop(404L, "NO_MODEL", "This revision names no model object.")
  path <- file.path(project$path, "objects", "sha256", substr(hex, 1L, 2L), hex)
  if (!file.exists(path)) app_stop(404L, "NO_MODEL", "The store does not hold this revision's model object.")
  subject <- new.env(parent = emptyenv())
  subject$model_path <- path
  package <- read_json_file(path)
  subject$model <- if (is.list(package$scientific_model)) package$scientific_model else package
  subject$model$schema_version <- package$schema_version
  subject
}

# A recorded figure as MANTRA exports it, written once under the session's files and served
# from there: a figure is immutable, so its file is too.
app_figure_file <- function(workspace, pid, figure, format = "svg") {
  project <- app_project(workspace, pid)
  listing <- app_listing(workspace, project)
  app_known(figure, vapply(listing$figures, function(entry) entry$figure_id, ""), "figure")
  if (!format %in% c("svg", "png")) app_stop(400L, "BAD_FORMAT", "`format` is svg or png.")
  name <- paste0(sub("^fig:", "", figure), ".", format)
  path <- file.path(app_project_file_dir(workspace, project), name)
  if (!file.exists(path)) {
    app_quiet(mantra_project_export_figure(figure, project$path, format, path, progress = FALSE))
  }
  list(url = paste("files", project$id, name, sep = "/"), format = format,
    code = sprintf("mantra_project_export_figure(%s, %s, %s, %s)", quote_r(figure),
      quote_r(project$path), quote_r(format), quote_r(name)))
}
