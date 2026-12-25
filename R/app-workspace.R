# The workspace of mantra_app(): a directory, and the MANTRA projects `mantra project find` lists
# under it. The page names a project by the id this file issues and never by a path.

# Directories a search for data files does not enter: a project's own, and those of other tools.
app_skipped_directories <- c(
  "objects", "manifests", "jobs", "steps", "index", "cache", "node_modules", "renv", "packrat",
  "target", "_check", "__pycache__"
)

# The projects under a directory, with what each holds. None without the executable, which is
# what reads them. MANTRA reports every `project.json` it meets with whether it opens: one that
# does not open is listed with the reason where it is MANTRA's, and left out where it is another
# tool's file.
app_find_projects <- function(root, max_depth = 4L) {
  if (!mantra_cli_available()) return(list())
  root <- normalizePath(root, mustWork = TRUE)
  found <- unclass(app_quiet(mantra_project_find(root, max_depth = max_depth, progress = FALSE)))$projects
  found <- Filter(function(entry) isTRUE(entry$opens) || app_is_project(entry$path), found)
  found <- found[order(vapply(found, function(entry) entry$path, ""))]
  ids <- character()
  lapply(found, function(entry) {
    path <- normalizePath(entry$path, mustWork = FALSE)
    id <- gsub("[^A-Za-z0-9_-]", "-", or_default(entry$project_id, basename(path)))
    # A copied project keeps its id: the second and later take a suffix, in path order.
    while (id %in% ids) id <- paste0(id, "-copy")
    ids <<- c(ids, id)
    list(id = id, path = path, relative = if (identical(path, root)) "." else substring(path, nchar(root) + 2L),
      name = or_default(entry$name, basename(path)), project_id = entry$project_id,
      opens = isTRUE(entry$opens), reason = entry$reason, counts = entry$manifests)
  })
}

app_is_project <- function(directory) {
  document <- tryCatch(read_json_file(file.path(directory, "project.json")), error = function(error) NULL)
  is.list(document) && grepl("^mantra[.]project/", or_default(document$schema_version, ""))
}

app_workspace <- function(root = NULL, scratch = tempfile("mantralite-files-")) {
  workspace <- new.env(parent = emptyenv())
  workspace$root <- if (is.null(root)) NULL else normalizePath(root, mustWork = TRUE)
  workspace$files <- scratch
  dir.create(scratch, recursive = TRUE, showWarnings = FALSE)
  workspace$cache <- new.env(parent = emptyenv())
  app_rescan(workspace)
  workspace
}

app_rescan <- function(workspace) {
  projects <- if (is.null(workspace$root)) list() else app_find_projects(workspace$root)
  names(projects) <- vapply(projects, function(project) project$id, "")
  workspace$projects <- projects
  invisible(workspace)
}

app_project <- function(workspace, pid) {
  project <- if (is.character(pid) && length(pid) == 1L) workspace$projects[[pid]]
  if (is.null(project)) app_stop(404L, "NO_PROJECT", "This workspace has no such project.")
  if (identical(project$opens, FALSE)) {
    app_stop(409L, "NOT_OPENED", paste("MANTRA does not open this project:", or_default(project$reason, "it gave no reason.")))
  }
  project
}

app_need_cli <- function(what) {
  if (!mantra_cli_available()) {
    app_stop(409L, "CLI_UNAVAILABLE", paste0(what, " needs the MANTRA command line: ",
      or_default(mantra_cli_info()$reason, "it was not found"), "."))
  }
  invisible(TRUE)
}

# A project changes when a manifest is recorded or a name moves: `refs.json` and the manifest
# directories say when.
app_project_stamp <- function(project) {
  watched <- c(file.path(project$path, "refs.json"),
    list.dirs(file.path(project$path, "manifests"), recursive = FALSE))
  info <- file.info(watched)
  paste(as.numeric(info$mtime), info$size, collapse = " ")
}

# A value computed from a project, kept until the project changes.
app_cached <- function(workspace, project, key, compute) {
  slot <- paste(project$id, key)
  stamp <- app_project_stamp(project)
  held <- workspace$cache[[slot]]
  if (!is.null(held) && identical(held$stamp, stamp)) return(held$value)
  value <- compute()
  workspace$cache[[slot]] <- list(stamp = stamp, value = value)
  value
}

app_quiet <- function(expression) suppressWarnings(expression)

# Everything the project records, in one report, and its run table.
app_listing <- function(workspace, project) {
  app_need_cli("Reading a project")
  app_cached(workspace, project, "listing", function() {
    unclass(app_quiet(mantra_project_ls(project$path, progress = FALSE)))
  })
}

app_run_table <- function(workspace, project) {
  app_need_cli("Reading a project")
  app_cached(workspace, project, "runs", function() {
    unclass(app_quiet(mantra_project_runs(project$path, progress = FALSE)))$rows
  })
}

app_workspace_payload <- function(workspace, loose = NULL) {
  cli <- mantra_cli_info()
  list(
    package_version = as.character(utils::packageVersion("mantralite")),
    root = workspace$root,
    name = if (is.null(workspace$root)) NULL else basename(workspace$root),
    projects = unname(lapply(workspace$projects, function(project) {
      list(id = project$id, name = project$name, relative = project$relative,
        opens = project$opens, reason = project$reason, counts = project$counts)
    })),
    loose = loose,
    cli = list(available = cli$available, path = cli$path, version = cli$version,
      reason = cli$reason, differences = length(unlist(cli$differences)))
  )
}
