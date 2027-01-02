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

# The name of a file the browser sent, without a directory or a character that a file system refuses.
app_file_name <- function(name, default) {
  name <- or_default(app_text(name, "the file's name", required = FALSE), default)
  name <- gsub("[[:cntrl:]<>:\"|?*]", "_", basename(gsub("\\", "/", name, fixed = TRUE)))
  if (!nzchar(gsub("[. ]", "", name)) || nchar(name) > 200L) default else name
}

# A CSV the browser read from the person's computer, kept until the session ends.
app_data_upload <- function(workspace, name, text) {
  text <- app_text(text, "the file's contents")
  if (nchar(text, type = "bytes") > app_data_limit) app_stop(413L, "TOO_LARGE", "A file sent from the browser is at most 50 MB; put a larger one in the workspace.")
  name <- app_file_name(name, "data.csv")
  # Under its own name, which a figure's sources give.
  directory <- tempfile("sent-", file.path(tempdir(), "mantralite-data"))
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(directory, name)
  writeBin(charToRaw(enc2utf8(text)), path)
  id <- paste0("sent:", basename(directory))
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
