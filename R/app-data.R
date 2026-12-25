# Data for a project: a CSV bound to MANTRA's events by a data-binding profile, and registered
# in the project with the CSV, the profile and the binding report it came from
# (`mantra bind-data`, then `mantra project add-data`).
#
# The page never names a file by its path. A CSV is one found under the workspace, named by
# its place there, or one the browser sent, kept for the session.

app_data_limit <- 50 * 1024^2

# CSV files under the workspace, not looking inside projects' stores or hidden directories.
app_data_files <- function(root, depth = 4L, limit = 200L) {
  found <- character()
  walk <- function(directory, level) {
    if (length(found) >= limit) return(invisible())
    entries <- list.files(directory, full.names = TRUE, no.. = TRUE)
    is_dir <- dir.exists(entries)
    found <<- c(found, entries[!is_dir & grepl("[.]csv$", entries, ignore.case = TRUE)])
    if (level >= depth) return(invisible())
    for (child in entries[is_dir]) {
      name <- basename(child)
      if (startsWith(name, ".") || name %in% app_skipped_directories) next
      walk(child, level + 1L)
    }
  }
  walk(root, 1L)
  utils::head(sort(found), limit)
}

app_data_uploads <- function(workspace) or_default(workspace$cache[["data:uploads"]], list())

app_data_sources <- function(workspace) {
  root <- normalizePath(workspace$root, winslash = "/", mustWork = TRUE)
  files <- normalizePath(app_data_files(root), winslash = "/", mustWork = FALSE)
  listed <- lapply(files, function(path) {
    list(id = paste0("file:", substring(path, nchar(root) + 2L)), name = substring(path, nchar(root) + 2L),
      size = file.size(path), kind = "workspace")
  })
  sent <- app_data_uploads(workspace)
  list(sources = c(listed, lapply(names(sent), function(id) {
    list(id = id, name = sent[[id]]$name, size = file.size(sent[[id]]$path), kind = "sent")
  })))
}

# The file a source id stands for: one of those listed, and nothing else.
app_data_path <- function(workspace, id) {
  if (!is.character(id) || length(id) != 1L || is.na(id)) app_stop(404L, "NO_DATA", "Choose the data to bind.")
  sent <- app_data_uploads(workspace)
  if (id %in% names(sent)) return(sent[[id]]$path)
  known <- vapply(app_data_sources(workspace)$sources, function(source) source$id, "")
  if (!id %in% known) app_stop(404L, "NO_DATA", "The workspace has no such data file.")
  file.path(workspace$root, sub("^file:", "", id))
}

# A CSV the browser read from the person's computer, kept until the session ends.
app_data_upload <- function(workspace, name, text) {
  text <- app_text(text, "the file's contents")
  if (nchar(text, type = "bytes") > app_data_limit) app_stop(413L, "TOO_LARGE", "A file sent from the browser is at most 50 MB; put a larger one in the workspace.")
  name <- basename(or_default(app_text(name, "the file's name", required = FALSE), "data.csv"))
  directory <- file.path(tempdir(), "mantralite-data")
  dir.create(directory, showWarnings = FALSE)
  path <- tempfile("sent-", directory, ".csv")
  writeBin(charToRaw(enc2utf8(text)), path)
  id <- paste0("sent:", sub("[.]csv$", "", basename(path)))
  sent <- app_data_uploads(workspace)
  sent[[id]] <- list(path = path, name = name)
  workspace$cache[["data:uploads"]] <- sent
  list(id = id, name = name, size = file.size(path), kind = "sent")
}

# The columns and the first rows, as the file has them: nothing is read as a number.
app_data_preview <- function(workspace, id, rows = 6L) {
  path <- app_data_path(workspace, id)
  head <- tryCatch(
    utils::read.csv(path, nrows = rows, colClasses = "character", check.names = FALSE, na.strings = character()),
    error = function(error) app_stop(422L, "BAD_CSV", paste("This file does not read as CSV:", conditionMessage(error)))
  )
  list(id = id, columns = as.list(names(head)), size = file.size(path),
    rows = lapply(seq_len(nrow(head)), function(index) as.list(unname(unlist(head[index, ])))))
}

# A binding profile to start from. The contract says which columns a profile names (`id`,
# `time`, `evid`, `amt`, `dv`, ...); a column of the file with that very name, in any case, is
# filled in. Everything else is the person's to say.
app_bind_start <- function(workspace, id) {
  preview <- app_data_preview(workspace, id)
  header <- unlist(preview$columns)
  root <- app_document_view(workspace, "data-binding")
  version <- Filter(function(field) identical(field$name, "schema_version"), root$fields)[[1]]$constant
  roles <- vapply(app_document_view(workspace, "data-binding", "/columns")$fields, function(field) field$name, "")
  columns <- list()
  for (role in roles) {
    match <- header[tolower(header) == tolower(role)]
    if (length(match)) columns[[role]] <- match[[1]]
  }
  name <- sub("[.]csv$", "", basename(sub("^[a-z]+:", "", preview$id)), ignore.case = TRUE)
  sent <- app_data_uploads(workspace)[[id]]
  if (!is.null(sent)) name <- sub("[.]csv$", "", sent$name, ignore.case = TRUE)
  list(preview = preview, name = app_slug(name), binding = as.character(jsonlite::toJSON(
    list(schema_version = version, id = app_slug(name), columns = if (length(columns)) columns else structure(list(), names = character())),
    auto_unbox = TRUE, pretty = TRUE)))
}

app_bind <- function(workspace, pid, source, binding, name) {
  project <- app_project(workspace, pid)
  app_need_cli("Binding data")
  csv <- app_data_path(workspace, source)
  name <- app_ref_name(app_text(name, "a name for the data view"), "A data view's name")
  binding <- app_text(binding, "the binding profile, as JSON")
  tryCatch(jsonlite::fromJSON(binding, simplifyVector = FALSE), error = function(error) {
    app_stop(400L, "BAD_JSON", paste("The binding profile is not JSON:", conditionMessage(error)))
  })
  if (name %in% unlist(lapply(app_project_payload(workspace, pid)$views, function(view) view$names))) {
    app_stop(409L, "VIEW_EXISTS", sprintf("This project already has data named `%s`.", name))
  }
  scratch <- tempfile("mantralite-bind-")
  dir.create(scratch)
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  profile <- file.path(scratch, "binding.json")
  writeLines(binding, profile, useBytes = TRUE)
  events <- file.path(scratch, "events.json")
  report_path <- file.path(scratch, "binding-report.json")
  bound <- tryCatch(app_quiet(mantra_bind_data(csv, binding = profile, output = events, report_output = report_path,
    progress = FALSE)), error = function(error) error)
  report <- if (file.exists(report_path)) read_json_file(report_path)
  if (inherits(bound, "error") || !identical(report$status, "success") || !file.exists(events)) {
    said <- vapply(report$diagnostics, function(finding) or_default(finding$message, ""), "")
    if (!length(said) && inherits(bound, "error")) said <- conditionMessage(bound)
    app_stop(422L, "BIND_FAILED", paste(c("MANTRA could not bind this data.", said), collapse = " "))
  }
  added <- unclass(app_quiet(mantra_project_add_data(events, project$path, source = csv, binding = profile,
    report = report_path, name = name, progress = FALSE)))
  list(
    name = name, view = added$view$view_id, subjects = added$data$events$subject_count,
    source_rows = report$source_record_count, records = report$canonical_record_count,
    states = report$state_counts,
    conversions = lapply(report$conversions, function(entry) entry[c("quantity", "source_unit", "canonical_unit", "factor", "values_converted")]),
    code = paste(
      "mantra_bind_data(\"data.csv\", binding = \"binding.json\", output = \"events.json\", report_output = \"binding-report.json\")",
      sprintf("mantra_project_add_data(\"events.json\", %s, source = \"data.csv\", binding = \"binding.json\", report = \"binding-report.json\", name = %s)",
        quote_r(project$path), quote_r(name)), sep = "\n")
  )
}

# The runs of a model that hold a parameter uncertainty report, with the draws each kept: a
# simulation over parameter uncertainty takes one replicate from each draw.
app_uncertainty_sources <- function(workspace, pid, revision) {
  project <- app_project(workspace, pid)
  same <- app_same_model(workspace, project, revision)
  runs <- Filter(function(run) run$revision_id %in% same && "parameter_uncertainty_report" %in% unlist(run$artifacts),
    app_project_payload(workspace, pid)$runs)
  list(sources = lapply(runs, function(run) {
    report <- tryCatch(read_json_file(app_run_artifact(workspace, project, run$attempt_id, "parameter_uncertainty_report")),
      error = function(error) NULL)
    list(attempt = run$attempt_id, command = run$command, draws = length(report$draws),
      qualified = isTRUE(report$qualification$qualified))
  }))
}

# Figures of a simulation over parameter uncertainty. MANTRA's plot builders read a simulation
# report, and a project's figure cannot yet name this run's report, which holds the simulation
# inside it. Until it can, the simulation is taken out of the report and drawn as it would be
# from a file: a preview, not a figure recorded in the project.
app_run_preview <- function(workspace, pid, attempt) {
  project <- app_project(workspace, pid)
  report <- app_run_artifact(workspace, project, attempt, "parameter_uncertainty_simulation_report")
  directory <- app_project_file_dir(workspace, project)
  stem <- gsub("[^A-Za-z0-9_-]", "-", attempt)
  inner <- file.path(directory, paste0(stem, ".simulation.json"))
  read <- NULL
  if (!file.exists(inner)) {
    read <- read_json_file(report)
    jsonlite::write_json(read$simulation, inner, auto_unbox = TRUE, digits = NA, null = "null")
  }
  builders <- list(envelope = function(spec) mantra_plot_envelope(inner, output = spec, progress = FALSE),
    trajectories = function(spec) mantra_plot_trajectories(inner, limit = 60L, output = spec, progress = FALSE),
    records = function(spec) mantra_plot_simulation(inner, output = spec, progress = FALSE))
  figures <- lapply(names(builders), function(name) {
    file <- paste0(stem, ".preview-", name, ".svg")
    drawn <- tryCatch({
      if (!file.exists(file.path(directory, file))) {
        spec <- tempfile("spec-", fileext = ".json")
        on.exit(unlink(spec), add = TRUE)
        app_quiet(builders[[name]](spec))
        app_quiet(mantra_plot_render(spec, "svg", file.path(directory, file), progress = FALSE))
      }
      NULL
    }, error = function(error) conditionMessage(error))
    list(name = name, url = if (is.null(drawn)) paste("files", project$id, file, sep = "/"), error = drawn)
  })
  list(attempt = attempt, figures = figures,
    code = paste(
      sprintf("report <- mantra_project_artifact(%s, %s, \"parameter_uncertainty_simulation_report\")", quote_r(attempt), quote_r(project$path)),
      "jsonlite::write_json(report$simulation, \"simulation.json\", auto_unbox = TRUE, digits = NA, null = \"null\")",
      "mantra_plot_envelope(\"simulation.json\", output = \"envelope.json\")",
      "mantra_plot_render(\"envelope.json\", \"svg\", \"envelope.svg\")", sep = "\n"))
}
