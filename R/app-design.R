# Dose and intervention decisions: `mantra design` chooses an intervention (a dose amount, an
# interval, one dose per covariate band) against declared criteria, for a model at its values on
# a scenario population. It is not a project step, so MANTRA records nothing of it in the
# project: the report is kept beside the plotset shelf, under the workspace, named for the
# project and the model it was made for, and is listed from there.

app_design_dir <- function(workspace, project) {
  file.path(workspace$root, ".mantralite", "designs", project$id)
}

# An object of the project's store by its digest.
app_object_path <- function(project, hex, what) {
  if (!is.character(hex) || length(hex) != 1L || !grepl("^[0-9a-f]{64}$", hex)) {
    app_stop(404L, "NO_OBJECT", sprintf("This %s names no object.", what))
  }
  path <- file.path(project$path, "objects", "sha256", substr(hex, 1L, 2L), hex)
  if (!file.exists(path)) app_stop(404L, "NO_OBJECT", sprintf("The store does not hold this %s's object.", what))
  path
}

app_revision_entry <- function(workspace, project, revision) {
  found <- Filter(function(entry) identical(entry$revision_id, revision), app_listing(workspace, project)$revisions)
  if (!length(found)) app_stop(404L, "UNKNOWN_ID", "This project has no such model.")
  found[[1]]
}

app_view_entry <- function(workspace, project, view) {
  found <- Filter(function(entry) identical(entry$view_id, view), app_listing(workspace, project)$views)
  if (!length(found)) app_stop(404L, "UNKNOWN_ID", "This project has no such data view.")
  found[[1]]
}

# A decision request to start from: one dose for everyone from a short list, chosen so the
# exposure of the model's first endpoint over a day is nearest a target. Every value is to be
# changed; MANTRA checks the request it is given.
app_design_request_default <- function(endpoint) {
  as.character(jsonlite::toJSON(list(
    schema_version = "mantra.decision-request/v1alpha1",
    decisions = list(list(id = "dose", kind = "event_amount", selector = list(kind = "all_doses"),
      domain = list(kind = "discrete", values = c(50, 100, 150, 200)), unit = "mg")),
    criteria = list(list(id = "exposure_on_target", role = "objective", statistic = list(
      kind = "target_loss",
      metric = list(target = list(endpoint = endpoint),
        trajectory = list(kind = "continuous_prediction", window = list(start = 0, end = 24), event_side = "after"),
        metric = list(kind = "integral")),
      error = "log_ratio", target = 25, reduction = "rmse"))),
    population = list(kind = "population", draws = 1L, seed = 1L),
    strategy = list(kind = "enumerate")
  ), auto_unbox = TRUE, pretty = TRUE, digits = NA))
}

app_design_start <- function(workspace, pid, revision) {
  project <- app_project(workspace, pid)
  model <- app_revision_model(workspace, pid, revision)
  endpoint <- or_default(model$endpoints[[1]]$id, "DV")
  # A request this model's decisions already used is the better place to start from.
  kept <- app_designs(workspace, pid, revision)$designs
  list(
    request = if (length(kept)) kept[[1]]$request_text else app_design_request_default(endpoint),
    endpoints = lapply(model$endpoints, function(entry) entry$id),
    from = if (length(kept)) kept[[1]]$name
  )
}

app_band_labels <- function(bands, unit = NULL) {
  cuts <- unlist(bands$cutpoints)
  if (!length(cuts)) return("everyone")
  covariate <- or_default(bands$covariate, "covariate")
  c(sprintf("%s < %s", covariate, format(cuts[1])),
    if (length(cuts) > 1L) sprintf("%s %s to %s", covariate, format(cuts[-length(cuts)]), format(cuts[-1])),
    sprintf("%s \u2265 %s", covariate, format(cuts[length(cuts)])))
}

# What a decision report chose, in its own numbers: the selected assignment for each decision
# (by band where it is banded), each criterion's value there, and, for each band, what every
# other value of the domain cost with the rest of the assignment held: read from the
# candidates the report lists, none recomputed.
app_design_summary <- function(report) {
  selection <- report$selection
  chosen <- if (!is.null(selection$selected)) {
    Filter(function(candidate) identical(as.integer(candidate$index), as.integer(selection$selected)), report$candidates)
  }
  chosen <- if (length(chosen)) chosen[[1]]
  key <- function(assignment) paste(vapply(names(assignment), function(id) {
    paste(id, paste(format(unlist(assignment[[id]]), digits = 15), collapse = ","))
  }, ""), collapse = ";")
  costs <- new.env(parent = emptyenv())
  for (candidate in report$candidates) {
    if (!is.null(candidate$cost)) assign(key(candidate$assignment), candidate, envir = costs)
  }
  decisions <- lapply(report$request$decisions, function(decision) {
    values <- unlist(chosen$assignment[[decision$id]])
    labels <- app_band_labels(decision$bands)
    domain <- unlist(decision$domain$values)
    list(
      id = decision$id, kind = decision$kind, unit = decision$unit, domain = as.list(domain),
      covariate = decision$bands$covariate,
      bands = lapply(seq_along(values), function(index) {
        list(label = or_default(labels[index], paste("band", index)), value = values[[index]],
          alternatives = lapply(domain, function(value) {
            assignment <- chosen$assignment
            assignment[[decision$id]][[index]] <- value
            other <- costs[[key(assignment)]]
            list(value = value, cost = other$cost, feasible = other$feasible)
          }))
      })
    )
  })
  list(
    status = selection$status, rule = selection$rule, model_id = report$model_id,
    cost = chosen$cost, feasible = chosen$feasible, decisions = decisions,
    criteria = lapply(chosen$criteria, function(criterion) {
      list(id = criterion$id, role = criterion$role, value = criterion$value,
        evaluated = criterion$denominators$evaluated, requested = criterion$denominators$requested,
        failed = criterion$denominators$failed)
    }),
    candidates = report$provenance$candidates_attempted, failed = report$provenance$candidates_failed,
    strategy = report$provenance$strategy, treatment = report$provenance$parameter_treatment,
    note = report$provenance$note
  )
}

# The decisions kept for a project, newest first; with `revision`, those made for that model.
app_designs <- function(workspace, pid, revision = NULL) {
  project <- app_project(workspace, pid)
  directory <- app_design_dir(workspace, project)
  paths <- list.files(directory, pattern = "[.]json$", full.names = TRUE)
  kept <- lapply(paths[order(file.mtime(paths), decreasing = TRUE)], function(path) {
    held <- tryCatch(read_json_file(path), error = function(error) NULL)
    if (!identical(held$schema_version, "mantralite.design/v1")) return(NULL)
    if (!is.null(revision) && !identical(held$revision, revision)) return(NULL)
    c(held[c("name", "revision", "view", "made_at", "code", "request_text")],
      list(summary = app_design_summary(held$report)))
  })
  list(designs = Filter(Negate(is.null), kept))
}

app_design <- function(workspace, pid, revision, view, request, name) {
  project <- app_project(workspace, pid)
  app_need_cli("Choosing a dose")
  model <- app_object_path(project, app_revision_entry(workspace, project, revision)$model$digest$hex, "model")
  events <- app_object_path(project, app_view_entry(workspace, project, view)$effective$digest$hex, "data view")
  name <- app_ref_name(app_text(name, "a name for the decision"), "A decision's name")
  request <- app_text(request, "the decision request, as JSON")
  tryCatch(jsonlite::fromJSON(request, simplifyVector = FALSE), error = function(error) {
    app_stop(400L, "BAD_JSON", paste("The decision request is not JSON:", conditionMessage(error)))
  })
  directory <- app_design_dir(workspace, project)
  kept <- file.path(directory, paste0(name, ".json"))
  if (file.exists(kept)) app_stop(409L, "DESIGN_EXISTS", sprintf("A decision named `%s` is already kept for this project.", name))
  scratch <- tempfile("mantralite-design-")
  dir.create(scratch)
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  request_path <- file.path(scratch, "request.json")
  writeLines(request, request_path, useBytes = TRUE)
  output <- file.path(scratch, "decision.json")
  app_quiet(mantra_design(model, events, request_path, output = output, progress = FALSE))
  report <- read_json_file(output)
  code <- paste(
    sprintf("mantra_project_extract(%s, %s, model_file = \"model.json\")", quote_r(project$path), quote_r(revision)),
    "# events.json: the data view's events; request.json: the decision request shown here",
    "mantra_design(\"model.json\", \"events.json\", \"request.json\", output = \"decision.json\")", sep = "\n")
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  writeLines(jsonlite::toJSON(list(
    schema_version = "mantralite.design/v1", name = name, project = project$id, revision = revision, view = view,
    made_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), code = code, request_text = request, report = report
  ), auto_unbox = TRUE, null = "null", digits = NA), kept, useBytes = TRUE)
  list(name = name, summary = app_design_summary(report), code = code)
}

# ---- Sampling designs ----
# `design-sampling` is a project step: its report is an artifact of the run. What it found, in
# its own numbers: each sample's time before and after, the criterion at both, and how the
# starts of the search agreed.
app_run_sampling <- function(workspace, pid, attempt) {
  project <- app_project(workspace, pid)
  report <- read_json_file(app_run_artifact(workspace, project, attempt, "experimental_design_report"))
  request <- tryCatch(
    paste(readLines(app_run_artifact(workspace, project, attempt, "experimental_design_request"), warn = FALSE), collapse = "\n"),
    error = function(error) NULL)
  times <- function(evaluation, group) {
    found <- Filter(function(entry) identical(entry$group, group), evaluation$design$groups)
    if (length(found)) found[[1]]$times else list()
  }
  branch <- Filter(function(entry) identical(entry$branch$id, report$search$selected_branch), report$search$branches)
  branch <- if (length(branch)) branch[[1]]
  list(
    attempt = attempt, request_text = request,
    criterion = report$criterion$name, direction = report$criterion$direction, chart = report$criterion$chart,
    treatment = report$criterion$treatment, operator = report$information$operator,
    parameters = as.list(unlist(report$criterion$chart_labels)),
    horizon = report$design_space$horizon,
    baseline = list(value = report$baseline$value, status = report$baseline$status),
    selected = list(value = report$selected$value, status = report$selected$status),
    efficiency = report$baseline_efficiency,
    starts = length(branch$starts), agreeing = branch$agreeing_starts,
    groups = lapply(report$design_space$groups, function(group) {
      before <- times(report$baseline, group$id)
      after <- times(report$selected, group$id)
      list(id = group$id, size = group$size, samples = lapply(group$samples, function(sample) {
        list(id = sample$id, role = sample$role, baseline = before[[sample$id]], selected = after[[sample$id]])
      }))
    }),
    notes = report$notes
  )
}
