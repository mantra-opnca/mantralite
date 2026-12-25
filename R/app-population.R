# Virtual populations: events no dataset drives, drawn by `mantra generate-events` from a request
# (arms, doses, samples and a source for each covariate) and added to the project with the request
# and the report they came from. MANTRA draws every value; nothing is sampled here.

# The covariates a model reads, by the ways a model file names one: an expression whose operation
# is one of a covariate (`covariate`, `categorical_covariate_equals`), a `covariate` member, and a
# list of `covariates`. By id, each with the levels it is compared with where it is categorical. A
# guide to a first request only: MANTRA's check against the model says what is missing.
app_model_covariates <- function(model) {
  found <- list()
  note <- function(id, level = NULL) found[[id]] <<- unique(c(found[[id]], list(), level))
  walk <- function(value) {
    if (!is.list(value)) return(invisible())
    if (is.character(value$op) && grepl("covariate", value$op, fixed = TRUE) && is.character(value$id)) {
      note(value$id, if (is.character(value$value)) value$value)
    }
    if (is.character(value$covariate) && length(value$covariate) == 1L) note(value$covariate)
    for (entry in value$covariates) if (is.character(entry)) note(entry)
    for (entry in value) walk(entry)
  }
  walk(model)
  found
}

# Where a data view's events came from: drawn from a request, bound from a file, or given as
# they are.
app_view_origin <- function(data) {
  if (!is.null(data$generated_from)) return("generated")
  if (!is.null(app_data_member(data, "binding"))) return("bound")
  "given"
}

app_data_member <- function(data, name) {
  if (!is.null(data[[name]])) return(data[[name]])
  for (entry in data) if (is.list(entry) && !is.null(names(entry)) && !is.null(entry[[name]])) return(entry[[name]])
  NULL
}

app_view_data <- function(listing, view) {
  found <- Filter(function(entry) identical(entry$data_id, view$source), listing$data)
  if (length(found)) found[[1]]
}

# A request to start from. What the project's data say is taken from them: the units, each
# covariate's declaration, and the first subject's first dose and sampling times. A covariate the
# data have is resampled from them; for one they do not have, the law is left for the person to
# give, since no value of it is known here.
app_population_start <- function(workspace, pid, revision) {
  project <- app_project(workspace, pid)
  package <- read_json_file(app_object_path(project, app_revision_entry(workspace, project, revision)$model$digest$hex, "model"))
  model <- or_default(package$scientific_model, package)
  payload <- app_project_payload(workspace, pid)
  listing <- app_listing(workspace, project)
  same <- app_same_model(workspace, project, revision)
  used <- unlist(lapply(Filter(function(run) run$revision_id %in% same, payload$runs), function(run) run$view_id))
  drawn <- vapply(payload$views, function(view) identical(view$origin, "generated"), TRUE)
  views <- vapply(payload$views, function(view) view$id, "")
  # The data this model was run on, then any other; a population drawn before comes last.
  view <- c(intersect(used, views[!drawn]), views[!drawn], views[drawn])[1]
  events <- if (length(view) && !is.na(view)) {
    read_json_file(app_object_path(project, app_view_entry(workspace, project, view)$effective$digest$hex, "data view"))
  }
  declared <- or_default(events$covariates, list())
  names(declared) <- vapply(declared, function(entry) entry$id, "")
  resampled <- FALSE
  read <- app_model_covariates(model)
  covariates <- lapply(names(read), function(id) {
    if (!is.null(declared[[id]])) {
      resampled <<- TRUE
      return(list(declaration = declared[[id]], source = list(kind = "resampled")))
    }
    categorical <- length(read[[id]]) > 0L
    list(declaration = list(id = id, missingness = list(policy = "forbidden"),
      value = if (categorical) list(type = "categorical", levels = read[[id]]) else list(type = "numeric")),
      source = list(kind = if (categorical) "categorical" else "normal"))
  })
  subject <- if (length(events$records)) events$records[[1]]$subject
  records <- Filter(function(record) identical(record$subject, subject), events$records)
  doses <- Filter(function(record) identical(record$kind, "dose"), records)
  extravascular <- any(vapply(model$components, function(component) {
    startsWith(or_default(as.character(unlist(component$administration))[1], ""), "extravascular")
  }, TRUE))
  dose <- if (length(doses)) doses[[1]][intersect(names(doses[[1]]), c("administration", "amount", "rate", "duration"))]
    else list(administration = if (extravascular) "extravascular" else "iv", amount = 100)
  # Of an infusion's amount, rate and duration any two are enough.
  if (!is.null(dose$amount) && !is.null(dose$rate)) dose$duration <- NULL
  start <- if (length(doses)) doses[[1]]$time else 0
  endpoints <- unlist(lapply(model$endpoints, function(endpoint) endpoint$id))
  sampling <- lapply(endpoints, function(endpoint) {
    seen <- Filter(function(record) identical(record$kind, "observation") &&
      identical(or_default(record$endpoint, endpoints[1]), endpoint), records)
    times <- sort(unique(vapply(seen, function(record) as.numeric(record$time), 0)))
    times <- times[times > start]
    c(if (length(endpoints) > 1L) list(endpoint = endpoint),
      list(times = if (length(times)) list(kind = "listed", times = as.list(times))
        else list(kind = "grid", start = start + 1, end = start + 24, step = 1)))
  })
  root <- app_document_view(workspace, "virtual-population-request")
  version <- Filter(function(field) identical(field$name, "schema_version"), root$fields)[[1]]$constant
  request <- list(schema_version = version, seed = 1L,
    units = or_default(events$units, list(time = "h", amount = "mg", concentration = "mg/L")),
    arms = list(list(id = "arm", subjects = 100L, dosing = list(c(dose, list(start = start, doses = 1L))), sampling = sampling)))
  if (length(covariates)) request$covariates <- covariates
  list(request = as.character(jsonlite::toJSON(request, auto_unbox = TRUE, pretty = TRUE, digits = NA)),
    resample_from = if (resampled) view, data = if (!is.null(events)) view)
}

# The rows of mantra_population_covariates() as the page reads them.
app_population_summary <- function(report) {
  rows <- mantra_population_covariates(report)
  list(seed = report$seed, subjects = report$subjects, records = report$records,
    arms = lapply(report$arms, function(arm) arm[c("id", "subjects")]),
    covariates = lapply(seq_len(NROW(rows)), function(index) {
      row <- as.list(rows[index, , drop = FALSE])
      row[!vapply(row, function(value) is.na(value), TRUE)]
    }))
}

app_population <- function(workspace, pid, revision, request, name, resample = NULL) {
  project <- app_project(workspace, pid)
  app_need_cli("Drawing a virtual population")
  model <- app_object_path(project, app_revision_entry(workspace, project, revision)$model$digest$hex, "model")
  name <- app_ref_name(app_text(name, "a name for the population"), "A population's name")
  request <- app_text(request, "the population request, as JSON")
  read <- tryCatch(jsonlite::fromJSON(request, simplifyVector = FALSE), error = function(error) {
    app_stop(400L, "BAD_JSON", paste("The population request is not JSON:", conditionMessage(error)))
  })
  if (name %in% unlist(lapply(app_project_payload(workspace, pid)$views, function(view) view$names))) {
    app_stop(409L, "VIEW_EXISTS", sprintf("This project already has data named `%s`.", name))
  }
  # MANTRA refuses a source where nothing is resampled, so one left chosen in the form is not sent.
  resamples <- any(vapply(read$covariates, function(entry) identical(entry$source$kind, "resampled"), TRUE))
  source <- if (resamples && is.character(resample) && nzchar(resample)) {
    app_object_path(project, app_view_entry(workspace, project, resample)$effective$digest$hex, "data view")
  }
  scratch <- tempfile("mantralite-population-")
  dir.create(scratch)
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  request_path <- file.path(scratch, "request.json")
  events <- file.path(scratch, "events.json")
  report_path <- file.path(scratch, "report.json")
  writeLines(request, request_path, useBytes = TRUE)
  drawn <- tryCatch(app_quiet(mantra_generate_events(request_path, model = model, resample_from = source,
    output = events, report_output = report_path, progress = FALSE)), error = function(error) error)
  if (inherits(drawn, "error") || !file.exists(events) || !file.exists(report_path)) {
    said <- if (inherits(drawn, "error")) conditionMessage(drawn) else "It wrote no events."
    app_stop(422L, "POPULATION_FAILED", paste("MANTRA could not draw this population:", gsub(paste0(scratch, "/"), "", said, fixed = TRUE)))
  }
  report <- read_json_file(report_path)
  added <- unclass(app_quiet(mantra_project_add_data(events, project$path, request = request_path, report = report_path,
    name = name, progress = FALSE)))
  c(list(name = name, view = added$view$view_id), app_population_summary(report), list(code = paste(c(
    r_call("mantra_project_extract", revision, project$path, model_file = "model.json"),
    if (!is.null(source)) sprintf("# source.json: the events of the data view %s", quote_r(resample)),
    sprintf("mantra_generate_events(\"request.json\", model = \"model.json\"%s, output = \"events.json\", report_output = \"report.json\")",
      if (is.null(source)) "" else ", resample_from = \"source.json\""),
    r_call("mantra_project_add_data", "events.json", project$path, request = "request.json", report = "report.json", name = name)),
    collapse = "\n")))
}

# A drawn population as it is recorded: its request, to be read or to start another from, and
# what was drawn.
app_population_recorded <- function(workspace, pid, view) {
  project <- app_project(workspace, pid)
  data <- app_view_data(app_listing(workspace, project), app_view_entry(workspace, project, view))
  if (!identical(app_view_origin(data), "generated")) app_stop(404L, "NOT_GENERATED", "This data was not drawn from a request.")
  # The data names both as artifacts of the project's own.
  object <- function(name) {
    kept <- app_view_data(app_listing(workspace, project), list(source = data$generated_from[[name]]))
    app_object_path(project, kept$payload$hex, name)
  }
  c(list(view = view, request = paste(readLines(object("request"), warn = FALSE), collapse = "\n")),
    app_population_summary(read_json_file(object("report"))))
}
