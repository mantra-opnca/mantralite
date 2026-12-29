# What mantra_app() writes to a project, each through one `mantra project` command, each
# answering with the R call that does the same. An id the page sends is checked against what
# the project lists before it reaches a command.

app_step_commands <- c(
  "fit", "fit-pipeline", "evaluate-population", "screen-models", "simulate", "design-sampling",
  "explore", "uncertainty", "sir", "classify"
)

app_ids <- function(entries, field) vapply(entries, function(entry) or_default(entry[[field]], ""), "")

app_text <- function(value, what, required = TRUE) {
  if (is.null(value) || identical(value, "")) {
    if (required) app_stop(400L, "MISSING", sprintf("Give %s.", what))
    return(NULL)
  }
  if (!is.character(value) || length(value) != 1L || is.na(value)) app_stop(400L, "BAD_VALUE", sprintf("%s must be text.", what))
  value
}

app_ref_name <- function(value, what) {
  value <- app_text(value, what, required = FALSE)
  if (!is.null(value) && !grepl("^[A-Za-z0-9][A-Za-z0-9._-]*$", value)) {
    app_stop(400L, "BAD_NAME", sprintf("%s may hold letters, digits, dots, dashes and underscores.", what))
  }
  value
}

r_call <- function(.fn, ...) {
  arguments <- Filter(Negate(is.null), list(...))
  shown <- vapply(arguments, function(value) {
    if (is.character(value) && length(value) == 1L) quote_r(value) else paste(deparse(value), collapse = " ")
  }, "")
  labels <- ifelse(nzchar(names(arguments)), paste0(names(arguments), " = "), "")
  sprintf("%s(%s)", .fn, paste0(labels, shown, collapse = ", "))
}

# What a run of an event-time model can be told beside its data: the entry law, where an endpoint
# has a delayed entry, and the endpoint whose event ends follow-up, where there are others for it
# to end. Which commands take each, and an entry law's names, are the command catalog's. MANTRA
# refuses a law that no subject needs, so neither is set unless it is asked for.
app_event_options <- function(model) {
  timed <- Filter(function(endpoint) identical(endpoint$likelihood$kind, "time_to_event"), model$endpoints)
  delayed <- any(vapply(timed, function(endpoint) !is.null(endpoint$likelihood$entry), TRUE))
  offered <- list(
    entry_law = if (delayed) character(),
    follow_up_ends_at = if (length(timed) && length(model$endpoints) > 1L) app_ids(timed, "id")
  )
  options <- lapply(names(offered), function(id) {
    if (is.null(offered[[id]])) return(NULL)
    takes <- list()
    for (command in app_step_commands) {
      found <- Filter(function(argument) identical(argument$id, id),
        tryCatch(command_arguments(command), error = function(error) list()))
      if (length(found)) takes[[command]] <- found[[1]]
    }
    if (!length(takes)) return(NULL)
    choices <- if (length(offered[[id]])) offered[[id]] else app_choices(takes[[1]])
    list(id = id, flag = paste0("--", takes[[1]]$long), commands = as.list(names(takes)), choices = as.list(choices))
  })
  Filter(Negate(is.null), options)
}

app_run_options <- function(workspace, pid, revision) {
  project <- app_project(workspace, pid)
  app_need_cli("Reading a model")
  listing <- app_listing(workspace, project)
  app_known(revision, app_ids(listing$revisions, "revision_id"), "model")
  list(options = app_event_options(app_model_object(project, listing, revision)$model))
}

# An event option among a step's arguments is one its command and model take, with a value they
# have: a step is not written for one MANTRA would only refuse when it runs.
app_check_event_arguments <- function(args, command, options) {
  for (flag in c("--entry-law", "--follow-up-ends-at")) {
    at <- which(args == flag | startsWith(args, paste0(flag, "=")))
    if (!length(at)) next
    if (length(at) > 1L) app_stop(400L, "BAD_VALUE", sprintf("`%s` is given more than once.", flag))
    option <- Filter(function(entry) identical(entry$flag, flag) && command %in% unlist(entry$commands), options)
    if (!length(option)) app_stop(400L, "BAD_VALUE", sprintf("`%s` does not apply to `mantra %s` of this model.", flag, command))
    value <- if (identical(args[at], flag)) args[at + 1L] else substring(args[at], nchar(flag) + 2L)
    if (!value %in% unlist(option[[1]]$choices)) {
      app_stop(400L, "BAD_VALUE", sprintf("`%s` is one of: %s.", flag, paste(unlist(option[[1]]$choices), collapse = ", ")))
    }
  }
}

# A step for a revision on a view, submitted as MANTRA's detached job.
app_submit <- function(workspace, pid, revision, view, command, name, args = NULL, fit = NULL, request = NULL,
                       uncertainty = NULL) {
  project <- app_project(workspace, pid)
  app_need_cli("Submitting a run")
  listing <- app_listing(workspace, project)
  app_known(revision, app_ids(listing$revisions, "revision_id"), "model")
  app_known(view, app_ids(listing$views, "view_id"), "data view")
  if (!is.character(command) || length(command) != 1L || !command %in% app_step_commands) {
    app_stop(400L, "BAD_COMMAND", paste("A run is one of:", paste(app_step_commands, collapse = ", ")))
  }
  name <- app_ref_name(app_text(name, "a name for the step"), "A step's name")
  args <- as.character(unlist(args))
  app_check_event_arguments(args, command, app_event_options(app_model_object(project, listing, revision)$model))
  step <- file.path(project$path, "steps", name)
  if (dir.exists(step)) app_stop(409L, "STEP_EXISTS", sprintf("This project already has a step named `%s`.", name))
  # A simulation of a fitted model reads the fit's estimates, and an uncertainty run reads the
  # fit it is the uncertainty of: the step keeps its own copy of them.
  rows <- app_run_table(workspace, project)
  # Revisions of the same bytes are the same model, whichever of them the run was made with.
  same <- app_same_model(workspace, project, revision)
  on_this_model <- function(attempt, what) {
    app_known(attempt, app_ids(rows, "attempt_id"), "run")
    if (!Filter(function(row) identical(row$attempt_id, attempt), rows)[[1]]$revision_id %in% same) {
      app_stop(400L, "BAD_VALUE", sprintf("%s is read on the model it was run on. Choose that model, or keep the estimates as a model first.", what))
    }
  }
  requests <- NULL
  drawn <- NULL
  if (!is.null(uncertainty) && !identical(uncertainty, "")) {
    # Over parameter uncertainty: one replicate from each draw of the report, which carries the
    # fitted point itself, so the fit's estimates are not given beside it.
    if (!identical(command, "simulate")) app_stop(400L, "BAD_VALUE", "Only a simulation reads parameter uncertainty draws.")
    on_this_model(uncertainty, "A parameter uncertainty report")
    report <- app_run_artifact(workspace, project, uncertainty, "parameter_uncertainty_report")
    drawn <- length(read_json_file(report)$draws)
    if (!drawn) {
      app_stop(400L, "NO_DRAWS", "This run's uncertainty report holds the covariance only. Run `mantra uncertainty` on the fit with `--draws` first; the simulation takes one replicate from each draw.")
    }
    keep <- rep(TRUE, length(args))
    at <- which(args == "--replicates")
    keep[c(at, at + 1L)[c(at, at + 1L) <= length(args)]] <- FALSE
    args <- c(args[keep & !startsWith(args, "--replicates=")], "--replicates", as.character(drawn))
    requests <- paste0("parameter_uncertainty_report=", report)
    fit <- NULL
  }
  role <- c(simulate = "fit", uncertainty = "fit_result")
  if (!is.null(fit) && !identical(fit, "")) {
    if (!command %in% names(role)) app_stop(400L, "BAD_VALUE", "Only a simulation or an uncertainty run reads a fit's estimates.")
    on_this_model(fit, "A fit")
    requests <- paste0(role[[command]], "=", app_run_artifact(workspace, project, fit, "fit_estimates"))
  } else {
    fit <- NULL
  }
  # A command that reads a request document (a sampling design, a screen) is given it as text;
  # the step keeps its own copy.
  if (!is.null(request) && !identical(request, "")) {
    request <- app_text(request, "the request, as JSON")
    tryCatch(jsonlite::fromJSON(request, simplifyVector = FALSE), error = function(error) {
      app_stop(400L, "BAD_JSON", paste("The request is not JSON:", conditionMessage(error)))
    })
    scratch <- tempfile("mantralite-request-")
    dir.create(scratch)
    on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
    writeLines(request, file.path(scratch, "request.json"), useBytes = TRUE)
    requests <- c(requests, paste0("request=", file.path(scratch, "request.json")))
  }
  app_quiet(mantra_project_new_step(name, if (length(args)) args, project$path, revision, view, command,
    requests = requests, progress = FALSE))
  # A step MANTRA would not take is not left behind under the name that was asked for.
  receipt <- tryCatch(unclass(app_quiet(mantra_project_submit(step, progress = FALSE))), error = function(error) {
    unlink(step, recursive = TRUE)
    stop(error)
  })
  given <- sub("=.*$", "", requests)
  held <- c(fit = "estimates.json", fit_result = "estimates.json", parameter_uncertainty_report = "uncertainty.json", request = "request.json")
  list(receipt = receipt, step = name, replicates = drawn, code = paste(c(
    if (!is.null(fit)) sprintf("mantra_project_artifact(%s, %s, \"fit_estimates\", output = \"estimates.json\")", quote_r(fit), quote_r(project$path)),
    if (!is.null(drawn)) sprintf("mantra_project_artifact(%s, %s, \"parameter_uncertainty_report\", output = \"uncertainty.json\")", quote_r(uncertainty), quote_r(project$path)),
    r_call("mantra_project_new_step", name, args = if (length(args)) args, project = project$path,
      revision = revision, view = view, command = command,
      requests = if (length(given)) paste0(given, "=", unname(held[given]))),
    r_call("mantra_project_submit", step)), collapse = "\n"))
}

# A child revision through recorded operations. MANTRA refuses a result that does not load and
# compile, and a transformation that changes nothing.
app_transform <- function(workspace, pid, revision, operations, note = NULL, name = NULL) {
  project <- app_project(workspace, pid)
  app_need_cli("Deriving a model")
  listing <- app_listing(workspace, project)
  app_known(revision, app_ids(listing$revisions, "revision_id"), "model")
  text <- app_text(operations, "the operations, as JSON")
  parsed <- tryCatch(jsonlite::fromJSON(text, simplifyVector = FALSE), error = function(error) {
    app_stop(400L, "BAD_JSON", paste("The operations are not JSON:", conditionMessage(error)))
  })
  if (!is.list(parsed) || !length(parsed)) app_stop(400L, "BAD_JSON", "Give one operation, or a list of them.")
  name <- app_ref_name(name, "A model's name")
  note <- app_text(note, "A note", required = FALSE)
  recorded <- unclass(app_quiet(mantra_project_transform(revision, project$path, text, note = note,
    name = name, progress = FALSE)))
  list(revision = recorded, code = r_call("mantra_project_transform", revision, project$path, text,
    note = note, name = name))
}

# A person's statement of the model an imported one came from. The bytes are recorded again as
# transformed from the parent, captured as asserted: MANTRA keeps the import as it was, and the
# two revisions are one model, being the same bytes.
app_set_parent <- function(workspace, pid, revision, parent, note = NULL) {
  project <- app_project(workspace, pid)
  app_need_cli("Setting a model's parent")
  revisions <- app_ids(app_listing(workspace, project)$revisions, "revision_id")
  app_known(revision, revisions, "model")
  app_known(parent, revisions, "model")
  note <- app_text(note, "A note", required = FALSE)
  tree <- app_project_payload(workspace, pid)$tree
  model_of <- function(id) Filter(function(model) id %in% unlist(model$revisions), tree$models)[[1]]
  child <- model_of(revision)
  above <- model_of(parent)
  if (!isTRUE(child$imported)) app_stop(409L, "HAS_ORIGIN", "Only an imported model with no recorded parent is given one.")
  # A model made from the child, by any link, cannot also be what the child came from.
  below <- child$id
  repeat {
    more <- unique(c(below, unlist(lapply(tree$links, function(link) if (link$from %in% below) link$to))))
    if (length(more) == length(below)) break
    below <- more
  }
  if (above$id %in% below) app_stop(400L, "BAD_PARENT", "A model cannot come from itself or from a model made from it.")
  path <- app_object_path(project, app_revision_entry(workspace, project, revision)$model$digest$hex, "model")
  recorded <- unclass(app_quiet(mantra_project_add_model(path, project$path, from = above$id, note = note, progress = FALSE)))
  list(revision = recorded$revision_id, code = paste(
    r_call("mantra_project_extract", revision, project$path, model_file = "model.json"),
    r_call("mantra_project_add_model", "model.json", project$path, from = above$id, note = note), sep = "\n"))
}

app_compare <- function(workspace, pid, reference, candidates, note = NULL, name = NULL) {
  project <- app_project(workspace, pid)
  app_need_cli("Comparing runs")
  attempts <- app_ids(app_run_table(workspace, project), "attempt_id")
  candidates <- as.character(unlist(candidates))
  app_known(reference, attempts, "run")
  if (!length(candidates)) app_stop(400L, "MISSING", "Name at least one candidate run.")
  for (candidate in candidates) app_known(candidate, attempts, "run")
  name <- app_ref_name(name, "A comparison's name")
  note <- app_text(note, "A note", required = FALSE)
  recorded <- unclass(app_quiet(mantra_project_compare(reference, candidates, project$path, note = note,
    name = name, progress = FALSE)))
  list(comparison = recorded$comparison_id, code = r_call("mantra_project_compare", reference,
    candidates, project$path, note = note, name = name))
}

app_decide <- function(workspace, pid, comparison, rationale, select = NULL, criteria = NULL, name = NULL,
                       supersedes = NULL) {
  project <- app_project(workspace, pid)
  app_need_cli("Recording a decision")
  listing <- app_listing(workspace, project)
  app_known(comparison, app_ids(listing$comparisons, "comparison_id"), "comparison")
  rationale <- app_text(rationale, "the rationale")
  if (!is.null(select)) app_known(select, app_ids(app_run_table(workspace, project), "attempt_id"), "run")
  criteria <- as.character(unlist(criteria))
  if (identical(supersedes, "")) supersedes <- NULL
  if (!is.null(supersedes)) app_known(supersedes, app_ids(listing$decisions, "decision_id"), "decision")
  name <- app_ref_name(name, "A decision's name")
  recorded <- unclass(app_quiet(mantra_project_decide(project$path, comparison, rationale, select = select,
    indeterminate = is.null(select), criteria = if (length(criteria)) criteria, supersedes = supersedes,
    name = name, progress = FALSE)))
  list(decision = recorded$decision_id, code = r_call("mantra_project_decide", project$path, comparison,
    rationale, select = select, indeterminate = if (is.null(select)) TRUE,
    criteria = if (length(criteria)) criteria, supersedes = supersedes, name = name))
}

# A fit's estimates written into a model's structure, as a new model initialised from the fit:
# what a simulation at the fitted values, or a next fit started from them, is run on.
app_transfer <- function(workspace, pid, attempt, to = NULL, name = NULL, note = NULL, allow_unconverged = FALSE) {
  project <- app_project(workspace, pid)
  app_need_cli("Keeping a fit's estimates")
  rows <- app_run_table(workspace, project)
  app_known(attempt, app_ids(rows, "attempt_id"), "run")
  row <- Filter(function(entry) identical(entry$attempt_id, attempt), rows)[[1]]
  to <- or_default(app_text(to, "A model", required = FALSE), row$revision_id)
  app_known(to, app_ids(app_listing(workspace, project)$revisions, "revision_id"), "model")
  name <- app_ref_name(name, "A model's name")
  note <- app_text(note, "A note", required = FALSE)
  recorded <- unclass(app_quiet(mantra_project_transfer(project$path, attempt, to, note = note, name = name,
    allow_unconverged = isTRUE(allow_unconverged), progress = FALSE)))
  list(revision = or_default(recorded$revision, recorded), code = r_call("mantra_project_transfer", project$path,
    from_attempt = attempt, to = to, allow_unconverged = if (isTRUE(allow_unconverged)) TRUE, note = note, name = name))
}

# A figure moves forward only: draft, reviewed, final. MANTRA draws it again under the new
# state and records that as a figure superseding it.
app_figure_status <- function(workspace, pid, figure, to, note = NULL) {
  project <- app_project(workspace, pid)
  app_need_cli("Moving a figure forward")
  listing <- app_listing(workspace, project)
  app_known(figure, app_ids(listing$figures, "figure_id"), "figure")
  if (!is.character(to) || length(to) != 1L || !to %in% c("reviewed", "final")) {
    app_stop(400L, "BAD_STATE", "A figure moves to reviewed or to final.")
  }
  note <- app_text(note, "A note", required = FALSE)
  recorded <- unclass(app_quiet(mantra_project_figure_status(figure, project$path, to, note = note, progress = FALSE)))
  list(figure = recorded, code = r_call("mantra_project_figure_status", figure, project$path, to, note = note))
}

# The operations this project's revisions already record, as starting points for a change, and
# the commands a run can be of. The operations themselves are MANTRA's `transform-operations`
# contract, which the page draws as a form.
app_transform_help <- function(workspace, pid) {
  project <- app_project(workspace, pid)
  examples <- list()
  if (mantra_cli_available()) {
    for (revision in app_listing(workspace, project)$revisions) {
      for (operation in revision$derivation$operations) {
        examples[[length(examples) + 1L]] <- list(kind = operation$kind, text = app_operation_text(operation),
          json = as.character(jsonlite::toJSON(operation, auto_unbox = TRUE, digits = NA, pretty = TRUE)))
      }
    }
  }
  list(examples = examples, commands = as.list(app_step_commands))
}
