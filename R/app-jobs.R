# Work that outlasts a request. Two kinds. A short command the page waits on (drawing a
# plotset) runs in a worker R process the server starts, polls and can end: opnca's pattern.
# A run (a fit, a simulation) is MANTRA's own detached job under the project's `jobs/`: it
# outlives this application, and is found again by asking MANTRA for the project's jobs.

app_job_id <- function() paste0("job-", format(Sys.time(), "%H%M%S"), "-", paste(sample(c(0:9, letters[1:6]), 6, TRUE), collapse = ""))

# The worker process's entry: what to call is read from a file, and its value written to one.
app_job_worker <- function(path) {
  spec <- readRDS(path)
  workspace <- app_workspace(spec$root, spec$files)
  outcome <- tryCatch(
    list(ok = TRUE, value = do.call(get(spec$fn, asNamespace("mantralite")), c(list(workspace), spec$args))),
    mantra_app_refusal = function(refusal) {
      list(ok = FALSE, code = refusal$code, status = refusal$status, message = conditionMessage(refusal))
    },
    error = function(error) list(ok = FALSE, code = "ERROR", status = 500L, message = conditionMessage(error))
  )
  partial <- paste0(spec$out, ".tmp")
  saveRDS(outcome, partial)
  file.rename(partial, spec$out)
  invisible(outcome)
}

# A path as an R string for another R process's `-e`: with forward slashes and in single quotes,
# which reach R as they are on Windows too.
quote_path <- function(path) encodeString(normalizePath(path, winslash = "/", mustWork = FALSE), quote = "'")

app_job_launch <- function(spec_path) {
  expression <- paste0(
    "if (requireNamespace('mantralite', quietly = TRUE)) { library(mantralite) } ",
    "else { pkgload::load_all(", quote_path(find.package("mantralite")), ", quiet = TRUE) }; ",
    "mantralite:::app_job_worker(", quote_path(spec_path), ")"
  )
  processx::process$new(
    file.path(R.home("bin"), "Rscript"), c("--vanilla", "-e", expression),
    env = c("current", child_environment()), stdout = NULL, stderr = "|", cleanup = TRUE, cleanup_tree = TRUE
  )
}

# Starts `fn(workspace, ...)` in a worker. One job at a time: a project's store is written by
# one command at a time.
app_job_start <- function(workspace, label, fn, args, project = NULL, launch = app_job_launch) {
  if (is.null(workspace$jobs)) workspace$jobs <- new.env(parent = emptyenv())
  for (id in ls(workspace$jobs)) {
    if (identical(app_job_state(workspace, id)$state, "running")) {
      app_stop(409L, "JOB_RUNNING", "Another task is still running. Wait for it, or cancel it.")
    }
  }
  id <- app_job_id()
  directory <- file.path(workspace$files, "jobs")
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  spec_path <- file.path(directory, paste0(id, ".spec.rds"))
  out <- file.path(directory, paste0(id, ".out.rds"))
  saveRDS(list(root = workspace$root, files = workspace$files, fn = fn, args = args, out = out), spec_path)
  workspace$jobs[[id]] <- list(id = id, label = label, project = project, out = out,
    started = Sys.time(), process = launch(spec_path), cancelled = FALSE)
  app_job_state(workspace, id)
}

app_job_state <- function(workspace, id) {
  job <- if (!is.null(workspace$jobs) && is.character(id) && length(id) == 1L) workspace$jobs[[id]]
  if (is.null(job)) app_stop(404L, "NO_JOB", "There is no such task.")
  state <- list(id = job$id, label = job$label, project = job$project,
    elapsed = round(as.numeric(difftime(Sys.time(), job$started, units = "secs")), 1))
  if (isTRUE(job$cancelled)) return(c(state, list(state = "cancelled")))
  if (file.exists(job$out)) {
    outcome <- readRDS(job$out)
    if (isTRUE(outcome$ok)) return(c(state, list(state = "done", result = outcome$value)))
    return(c(state, list(state = "failed", error = list(code = outcome$code, message = outcome$message))))
  }
  alive <- !is.null(job$process) && job$process$is_alive()
  if (alive) return(c(state, list(state = "running")))
  # Ended without writing its value: what it last said is the reason.
  said <- tryCatch(utils::tail(job$process$read_all_error_lines(), 5L), error = function(error) character())
  c(state, list(state = "failed", error = list(code = "WORKER_ENDED",
    message = paste(c("The task ended without a result.", said), collapse = "\n"))))
}

app_job_cancel <- function(workspace, id) {
  state <- app_job_state(workspace, id)
  if (identical(state$state, "running")) {
    job <- workspace$jobs[[id]]
    # kill_tree() can miss a worker that has just started; kill() ends the worker itself.
    tryCatch(job$process$kill_tree(), error = function(error) NULL)
    tryCatch(job$process$kill(), error = function(error) NULL)
    job$cancelled <- TRUE
    workspace$jobs[[id]] <- job
  }
  app_job_state(workspace, id)
}

app_jobs <- function(workspace) {
  ids <- if (is.null(workspace$jobs)) character() else sort(ls(workspace$jobs))
  lapply(ids, function(id) {
    state <- app_job_state(workspace, id)
    state$result <- NULL
    state
  })
}

# ---- MANTRA's detached jobs: the project's runs in progress -----------------------------

app_project_jobs <- function(workspace, pid) {
  project <- app_project(workspace, pid)
  app_need_cli("Reading a project's jobs")
  root <- file.path(project$path, "jobs")
  if (!dir.exists(root) || !length(list.dirs(root, recursive = FALSE))) return(list(jobs = list()))
  listed <- unclass(app_quiet(mantra_job_list(jobs_root = root, progress = FALSE)))
  list(jobs = lapply(or_default(listed$jobs, list()), app_job_brief))
}

# One of MANTRA's jobs as the page shows it. A job that failed says why in what its command
# last wrote to standard error.
app_job_brief <- function(job) {
  last <- job$progress$last
  message <- NULL
  log <- file.path(job$directory, "stderr.log")
  if (identical(job$state, "failed") && file.exists(log)) {
    lines <- tryCatch(readLines(log, warn = FALSE), error = function(error) character())
    message <- paste(utils::tail(lines[nzchar(lines)], 3L), collapse = "\n")
  }
  list(
    id = basename(job$directory), state = job$state, command = job$progress$command,
    last = if (!is.null(last$event)) gsub("_", " ", last$event), iteration = last$iteration,
    elapsed_ms = job$progress$elapsed_ms, cancel_requested = job$cancel_requested,
    message = if (!is.null(message) && nzchar(message)) message
  )
}

app_project_job_cancel <- function(workspace, pid, job) {
  project <- app_project(workspace, pid)
  app_need_cli("Cancelling a run")
  root <- file.path(project$path, "jobs")
  if (!is.character(job) || length(job) != 1L || !grepl("^[A-Za-z0-9._-]+$", job) || !dir.exists(file.path(root, job))) {
    app_stop(404L, "NO_JOB", "This project has no such job.")
  }
  list(
    status = unclass(app_quiet(mantra_job_cancel(job, jobs_root = root, progress = FALSE))),
    code = sprintf("mantra_job_cancel(%s, jobs_root = %s)", quote_r(job), quote_r(root))
  )
}
