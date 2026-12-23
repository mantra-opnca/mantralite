# The workspace of mantra_app(): a directory, and the MANTRA projects under it. A project is a
# directory holding a `project.json` of schema `mantra.project/...`. The page names a project by
# the id this file issues and never by a path. The command line has no command that finds
# projects (jprybylski/mantra#467), so the walk is here.

app_skipped_directories <- c(
  "objects", "manifests", "jobs", "steps", "index", "cache", "node_modules", "renv", "packrat",
  "target", "_check", "__pycache__"
)

app_project_file <- function(directory) {
  path <- file.path(directory, "project.json")
  if (!file.exists(path) || file.exists(file.path(directory, "archive.json"))) return(NULL)
  document <- tryCatch(read_json_file(path), error = function(error) NULL)
  if (!is.list(document) || !grepl("^mantra[.]project/", or_default(document$schema_version, ""))) {
    return(NULL)
  }
  document
}

# Breadth first, not into a project, a store's own directories or a hidden directory, and not
# past `limit` directories: a workspace opened on a home directory still answers.
app_find_projects <- function(root, max_depth = 4L, limit = 5000L) {
  root <- normalizePath(root, mustWork = TRUE)
  found <- list()
  level <- root
  visited <- 0L
  for (depth in seq_len(max_depth + 1L) - 1L) {
    following <- character()
    for (directory in level) {
      visited <- visited + 1L
      if (visited > limit) break
      document <- app_project_file(directory)
      if (!is.null(document)) {
        found[[length(found) + 1L]] <- list(path = directory, document = document)
        next
      }
      children <- list.dirs(directory, full.names = TRUE, recursive = FALSE)
      names <- basename(children)
      following <- c(following, children[!startsWith(names, ".") & !names %in% app_skipped_directories])
    }
    if (!length(following) || visited > limit) break
    level <- sort(following)
  }
  paths <- vapply(found, function(entry) entry$path, "")
  found <- found[order(paths)]
  ids <- character()
  lapply(found, function(entry) {
    id <- gsub("[^A-Za-z0-9_-]", "-", or_default(entry$document$project_id, basename(entry$path)))
    # A copied project keeps its id: the second and later take a suffix, in path order.
    while (id %in% ids) id <- paste0(id, "-copy")
    ids <<- c(ids, id)
    relative <- if (identical(entry$path, root)) "." else substring(entry$path, nchar(root) + 2L)
    list(id = id, path = entry$path, relative = relative,
      name = or_default(entry$document$name, basename(entry$path)),
      project_id = entry$document$project_id, created_at = entry$document$created_at)
  })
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

# How many manifests of each kind a project holds, read from its store without the command
# line, so the workspace lists projects where the executable is missing.
app_project_counts <- function(project) {
  kinds <- c("revisions", "runs", "attempts", "comparisons", "decisions", "plotsets", "figures")
  counts <- lapply(kinds, function(kind) {
    length(list.files(file.path(project$path, "manifests", kind), pattern = "[.]json$"))
  })
  stats::setNames(counts, kinds)
}

app_workspace_payload <- function(workspace, loose = NULL) {
  cli <- mantra_cli_info()
  list(
    package_version = as.character(utils::packageVersion("mantralite")),
    root = workspace$root,
    name = if (is.null(workspace$root)) NULL else basename(workspace$root),
    projects = unname(lapply(workspace$projects, function(project) {
      list(id = project$id, name = project$name, relative = project$relative,
        created_at = project$created_at, counts = app_project_counts(project))
    })),
    loose = loose,
    cli = list(available = cli$available, path = cli$path, version = cli$version,
      reason = cli$reason, differences = length(unlist(cli$differences)))
  )
}
