# The `mantra dsl` commands. The native package is built without them, so they have no generated
# functions, and their catalog is a snapshot of its own (tools/sync-upstream.R). A command line is
# made from it by the code the generated functions use (R/invoke.R), and run by `rust_run()`.
#
# Text that is the file it was read from is given as that file. Any other goes to standard input,
# and the command runs in the directory of the text, so that its relative paths are found and nothing
# is written there. Every path of the caller's is made absolute for that.

dsl_entry <- function(command) {
  if (is.null(cli_cache$dsl)) {
    cli_cache$dsl <- jsonlite::fromJSON(snapshot_text("dsl"), simplifyVector = FALSE)
  }
  Find(function(entry) identical(entry$name, command), cli_cache$dsl$commands)
}

absolute_path <- function(path) {
  path <- path.expand(path)
  if (grepl("^(/|\\\\\\\\|[A-Za-z]:)", path)) path else file.path(getwd(), path)
}

# The file that has this text, if its own directory is the one relative paths start from.
source_file <- function(source) {
  path <- source$origin
  if (is.null(path) || !file.exists(path) || !identical(dirname(path), source$directory)) return(NULL)
  if (identical(read_source(path), source$text)) path
}

as_dsl <- function(source) {
  if (inherits(source, "mantra_dsl")) return(source)
  if (is.character(source) && length(source) == 1L && grepl("[.]mantra$", source) && !grepl("\n", source)) {
    return(mantra_dsl(file = source))
  }
  dsl_stop("give model text from `mantra_dsl()`, or the path of a `.mantra` file")
}

# Runs `mantra COMMAND`. Returns the status, what was printed, what the command said beside it, and
# the command line.
dsl_run <- function(command, values, source = NULL, call = sys.call(-1), solver = NULL, solver_telemetry = NULL,
                    progress = FALSE) {
  arguments <- dsl_entry(command)$arguments
  values <- values[!vapply(values, is.null, TRUE)]
  # A flag of the whole `dsl` group, which the catalog does not list.
  trust <- isTRUE(values$trust_project)
  values$trust_project <- NULL
  ids <- vapply(arguments, function(arg) arg$id, "")
  unknown <- setdiff(names(values), ids)
  if (length(unknown)) dsl_stop("`mantra %s` has no argument `%s`", command, unknown[[1]])
  facts <- cli_facts()
  if (isTRUE(facts$compatible) && !command %in% facts$omitted) {
    stop(cli_condition("mantra_cli_incompatible", sprintf(
      "MANTRA %s at `%s` has no `mantra %s`; model text needs a later one (see `mantra_download()`)",
      facts$version, facts$path, command)))
  }
  scratch <- new.env(parent = emptyenv())
  scratch$paths <- character()
  on.exit(unlink(scratch$paths), add = TRUE)
  input <- directory <- NULL
  if (!is.null(source)) {
    values$file <- source_file(source)
    if (is.null(values$file)) {
      values$file <- "-"
      input <- source$text
      directory <- source$directory
      if (!dir.exists(directory)) dsl_stop("the directory of this text, `%s`, no longer exists", directory)
    }
  }
  for (arg in arguments) {
    value <- values[[arg$id]]
    if (identical(arg$value_type, "path") && is.character(value) && arg$id != "file") {
      values[[arg$id]] <- rlang::set_names(vapply(value, absolute_path, "", USE.NAMES = FALSE), names(value))
    }
  }
  status <- progress_plan(progress)
  args <- c("mantra", global_argv(solver, solver_telemetry, scratch, status$values),
    command_argv(command, arguments, values, scratch), if (trust) "--trust-project")
  call_text <- paste(deparse(call, width.cutoff = 500L), collapse = " ")
  result <- jsonlite::fromJSON(
    rust_run(args, package_version(), call_text, status$callback, input = input, directory = directory, notes = TRUE),
    simplifyVector = FALSE
  )
  for (message in result$warnings) warning(message, call. = FALSE)
  if (identical(result$status, "error")) {
    stop(structure(class = c("mantra_error", "error", "condition"),
      list(message = result$error, call = call, command = command)))
  }
  list(good = !identical(result$status, "failure"), text = paste(unlist(result$stdout), collapse = "\n"),
    notes = or_default(result$notes, ""), argv = args[-1], device = result$device)
}

# A build or a fit that MANTRA refused because of the text: an error with the check of it.
dsl_refused <- function(source, answer, call, trust_project) {
  check <- tryCatch(mantra_dsl_check(source, trust_project = trust_project), error = function(error) NULL)
  found <- if (!is.null(check)) check_lines(check, "error")
  # An error that only a recipe meets is not in a check.
  if (!length(found)) found <- answer$notes
  stop(structure(class = c("mantra_dsl_invalid", "mantra_error", "error", "condition"), list(
    message = paste(c("nothing was built from this model text", found), collapse = "\n"), call = call, check = check)))
}

#' Check model text
#'
#' `mantra_dsl_check()` has MANTRA read a whole document and returns every finding with its line.
#' `mantra_dsl_builds()` lists the builds of a document, which are the analyses it names. Neither runs
#' a recipe or a fit, and neither writes a file.
#'
#' A check with errors returns its report like any other. Look at `status`:
#'
#' * `"compiles"`: the model compiles and nothing is wrong with the builds.
#' * `"builds_have_errors"`: the model compiles, and a build or a section beside it has an error.
#'   Builds without an error can still be made.
#' * `"builds_only"`: the document has builds and no model of its own.
#' * `"has_errors"`: there is no model until the errors are corrected.
#'
#' If the text was joined from parts, each finding also has the part and the line in that part. A
#' suggestion is shown and never applied.
#'
#' @section Code of a project:
#' A document can use extensions and macros written in Lua, which belong to a project and are listed
#' in its `mantra.lua`. MANTRA runs them only with `trust_project = TRUE`, and then only those that
#' [mantra_dsl_lock()] has pinned.
#'
#' @param source Model text from [mantra_dsl()], or the path of a `.mantra` file.
#' @param trust_project Let MANTRA run the Lua modules of the project that the document is in.
#' @param x A check.
#' @param ... Not used.
#' @return `mantra_dsl_check()` returns a `mantra_dsl_check`, which is the JSON report as a list with
#'   `status`, `semantic_hash`, `notices`, `builds` and `diagnostics`. `as.data.frame()` gives one
#'   row for each finding, with the columns `severity`, `code`, `line`, `column`, `end_line`,
#'   `end_column`, `fragment`, `fragment_line`, `message`, `related` and `suggestion`.
#'
#'   `mantra_dsl_builds()` returns a data frame with the columns `build`, `default`, `model`,
#'   `accessories` and `inputs` (lists), `settings` and `broken`. A build is `broken` if the document
#'   does not say it completely, for example if it names a section that is not there. Only a check
#'   finds a section with a wrong name in it.
#' @examplesIf mantralite::mantra_cli_available()
#' model <- system.file("extdata", "simple.model.json", package = "mantralite")
#' study <- mantra_dsl(
#'   mantra_dsl_export(model),
#'   alternatives = r"(
#' Held parameters fixed_ka
#'     Parameter = KA
#'
#' Build fixed
#'     Held parameters = fixed_ka
#' )"
#' )
#' check <- mantra_dsl_check(study)
#' check$status
#' check
#' mantra_dsl_builds(study)
#' @export
mantra_dsl_check <- function(source, trust_project = FALSE) {
  source <- as_dsl(source)
  answer <- dsl_run("dsl check", c(list(format = "json"), trusted(trust_project)), source)
  report <- jsonlite::fromJSON(answer$text, simplifyVector = FALSE)
  structure(report, class = c("mantra_dsl_check", "mantra_result"), json = answer$text, command = "dsl check",
    argv = answer$argv, source_text = source)
}

trusted <- function(trust_project) if (isTRUE(trust_project)) list(trust_project = TRUE)

#' @rdname mantra_dsl_check
#' @export
mantra_dsl_builds <- function(source, trust_project = FALSE) {
  answer <- dsl_run("dsl builds", c(list(format = "json"), trusted(trust_project)), as_dsl(source))
  listed <- jsonlite::fromJSON(answer$text, simplifyVector = FALSE)$builds
  text <- function(name) vapply(listed, function(one) as.character(or_default(one[[name]], NA)), "")
  flag <- function(name) vapply(listed, function(one) isTRUE(one[[name]]), TRUE)
  out <- data.frame(build = text("build"), default = flag("default"), model = text("model"))
  out$accessories <- lapply(listed, function(one) as.character(unlist(one$accessories)))
  out$inputs <- lapply(listed, function(one) as.character(unlist(one$inputs)))
  out$settings <- text("settings")
  out$broken <- flag("broken")
  out
}

#' @rdname mantra_dsl_check
#' @export
as.data.frame.mantra_dsl_check <- function(x, ...) {
  found <- x$diagnostics
  source <- attr(x, "source_text")
  text <- function(read) vapply(found, function(one) as.character(or_default(read(one), NA)), "")
  whole <- function(read) vapply(found, function(one) as.integer(or_default(read(one), NA)), 0L)
  line <- whole(function(one) one$place$start$line)
  parts <- lapply(line, function(at) if (!is.null(source) && !is.na(at)) locate_line(source, at))
  data.frame(
    severity = text(function(one) one$severity), code = text(function(one) one$code), line = line,
    column = whole(function(one) one$place$start$column), end_line = whole(function(one) one$place$end$line),
    end_column = whole(function(one) one$place$end$column),
    fragment = vapply(parts, function(part) or_default(part$fragment, NA_character_), ""),
    fragment_line = vapply(parts, function(part) as.integer(or_default(part$line, NA)), 0L),
    message = text(function(one) one$message),
    related = text(function(one) {
      if (length(one$related)) {
        paste(vapply(one$related, function(near) sprintf("line %s: %s", near$place$start$line, near$message), ""), collapse = "; ")
      }
    }),
    suggestion = text(function(one) {
      if (length(one$suggestions)) paste(vapply(one$suggestions, function(way) way$replacement, ""), collapse = ", ")
    })
  )
}

# The findings of a check as a person reads them: where, what, the line, and what goes with it.
check_lines <- function(check, severities = NULL) {
  found <- as.data.frame(check)
  if (!is.null(severities)) found <- found[found$severity %in% severities, , drop = FALSE]
  source <- attr(check, "source_text")
  lines <- if (!is.null(source)) text_lines(source$text)
  unlist(lapply(seq_len(nrow(found)), function(index) {
    one <- found[index, ]
    where <- if (is.na(one$fragment)) sprintf("line %d", one$line) else {
      sprintf("%s, line %d (line %d of the document)", one$fragment, one$fragment_line, one$line)
    }
    shown <- if (!is.null(lines) && !is.na(one$line) && one$line <= length(lines)) lines[[one$line]]
    c(sprintf("%s at %s [%s]", one$severity, where, one$code), if (length(shown) && nzchar(shown)) paste0("    ", trimws(shown)),
      paste0("  ", strsplit(one$message, "\n", fixed = TRUE)[[1]]),
      if (!is.na(one$related)) paste0("  ", one$related),
      if (!is.na(one$suggestion)) paste0("  could be: ", one$suggestion))
  }))
}

#' @rdname mantra_dsl_check
#' @export
print.mantra_dsl_check <- function(x, ...) {
  said <- c(compiles = "the model compiles", builds_have_errors = "the model compiles, and a build has an error",
    builds_only = "no model of its own, and nothing wrong with its builds", has_errors = "no model until the errors are corrected")
  cat(sprintf("<MANTRA model text check> %s\n", if (x$status %in% names(said)) said[[x$status]] else x$status))
  if (!is.null(x$semantic_hash)) cat("  semantic hash:", x$semantic_hash, "\n")
  broken <- vapply(x$builds, function(one) isTRUE(one$broken), TRUE)
  names <- vapply(x$builds, function(one) one$build, "")
  if (length(names) > 1L) cat("  builds:", paste0(names, ifelse(broken, " (has an error)", ""), collapse = ", "), "\n")
  lines <- check_lines(x)
  if (length(lines)) cat(lines, sep = "\n")
  invisible(x)
}

# ---- builds -------------------------------------------------------------------------------------

#' Make a build of model text
#'
#' A build is the model of a document together with what the document says about one analysis:
#' parameters to hold, a prior, fit settings and recipes that add to the model. `mantra_dsl_build()`
#' makes one and writes its files to a directory.
#'
#' Use the whole build for a fit. The model alone does not have the held parameters, the prior or the
#' settings. [mantra_dsl_fit()] makes a build and fits it in one call.
#'
#' Without `build`, MANTRA makes the one that the document's `Default build` names, and otherwise
#' `base`, the model as written.
#'
#' Without `out_dir` the files go to the temporary directory of the R session, where they remain
#' until the session ends. Give a directory to keep them.
#'
#' @inheritParams mantra_dsl_check
#' @param build The name of a `Build` section, or `"base"`.
#' @param settings The name of a `Fit settings` section, or `"default"` for the unnamed one.
#' @param events Events for the fit, in place of those the document names: a path or the result of
#'   [mantra_bind_data()].
#' @param out_dir The directory to write.
#' @param overwrite Replace the files of an earlier build there.
#' @param x A build.
#' @return A `mantra_dsl_build` list:
#'   - `build`: the name of the build;
#'   - `directory`: where its files are;
#'   - `model`: the model package, a `mantra_model` for the other functions;
#'   - `held_request` and `population_prior`: paths for the arguments of [mantra_fit()] with those
#'     names, or `NULL`;
#'   - `settings`: a data frame of the fit settings and where each comes from, or `NULL`;
#'   - `files`: a data frame of the files with their `role` and `path`;
#'   - `manifest`: the manifest as a `mantra_result`, with the recipes, inputs and digests.
#'   [mantra_project_add_build()] takes the `directory`.
#' @examplesIf mantralite::mantra_cli_available()
#' model <- system.file("extdata", "simple.model.json", package = "mantralite")
#' study <- mantra_dsl(mantra_dsl_export(model), r"(
#' Held parameters fixed_ka
#'     Parameter = Ka
#'
#' Build fixed
#'     Held parameters = fixed_ka
#' )")
#' built <- mantra_dsl_build(study, build = "fixed")
#' built
#' mantra_model_review(built$model)
#' @export
mantra_dsl_build <- function(source, build = NULL, settings = NULL, events = NULL, out_dir = NULL, overwrite = FALSE,
                             trust_project = FALSE) {
  call <- sys.call()
  source <- as_dsl(source)
  if (is.null(out_dir)) out_dir <- session_directory("mantra-build-")
  values <- c(list(build = build, settings = settings, events = events, out_dir = out_dir,
    overwrite = if (isTRUE(overwrite)) TRUE), trusted(trust_project))
  answer <- dsl_run("dsl build", values, source, call)
  if (!answer$good) dsl_refused(source, answer, call, trust_project)
  read_build(out_dir)
}

# A directory for this session's results that does not exist: MANTRA makes it.
session_directory <- function(prefix) tempfile(prefix)

read_build <- function(directory) {
  directory <- normalizePath(directory, winslash = "/")
  manifest <- mantra_read_result(file.path(directory, "manifest.json"), "dsl build")
  files <- data.frame(role = vapply(manifest$artifacts, function(one) one$role, ""),
    path = file.path(directory, vapply(manifest$artifacts, function(one) one$path, "")))
  # The file that an argument of `mantra fit` takes, from the command the build gives.
  taking <- function(argument) {
    at <- match(argument, unlist(manifest$fit_command))
    if (!is.na(at)) normalizePath(unlist(manifest$fit_command)[[at + 1L]], winslash = "/")
  }
  structure(list(build = manifest$build$name, directory = directory, model = mantra_model(file.path(directory, "model.json")),
    held_request = taking("--held-request"), population_prior = taking("--population-prior"),
    settings = settings_table(manifest$settings), files = files, manifest = manifest), class = "mantra_dsl_build")
}

settings_table <- function(settings) {
  values <- settings$values
  if (!length(values)) return(NULL)
  text <- function(value) if (is.null(value)) NA_character_ else paste(unlist(value), collapse = " ")
  fields <- unique(unlist(lapply(values, names)))
  as.data.frame(rlang::set_names(lapply(fields, function(field) {
    vapply(values, function(one) text(one[[field]]), "")
  }), fields))
}

#' @rdname mantra_dsl_build
#' @export
print.mantra_dsl_build <- function(x, ...) {
  written <- x$manifest$document$path
  cat(sprintf("<MANTRA build> %s, of %s\n", x$build, if (is.null(written) || startsWith(written, "<")) "model text" else written))
  cat("  directory:    ", x$directory, "\n")
  cat("  semantic hash:", x$manifest$semantic_hash, "\n")
  if (length(x$manifest$build$sections)) cat("  sections:     ", paste(unlist(x$manifest$build$sections), collapse = ", "), "\n")
  for (one in x$manifest$created) cat(sprintf("  added:         %s (%s)\n", one$id, one$role))
  if (!is.null(x$settings)) {
    cat("  settings:\n")
    print(x$settings, row.names = FALSE)
  }
  invisible(x)
}

#' Fit model text
#'
#' `mantra_dsl_fit()` makes a build of a document and fits it. The result is an ordinary
#' `mantra_fit`, for [mantra_parameters()], [mantra_table()], [mantra_app()] and the other functions
#' that take one.
#'
#' The model, the held parameters, the prior, the settings and the events come from the document.
#' `events` replaces the events that the document names. An argument of [mantra_fit()] given in `...`,
#' such as `max_iterations = 50`, replaces the document's setting. The held parameters and the prior
#' have to be in the document.
#'
#' @section Keeping the document with a run:
#' A run bundle records the build and the settings. With `keep_source = TRUE` it also stores the
#' document itself, which [mantra_dsl_restore()] gives back. That is the whole document, including
#' comments and builds that were not fitted, so it is off unless you ask for it. The text must be a
#' file: write it with [mantra_dsl_write()] first.
#'
#' @inheritParams mantra_dsl_build
#' @param out_dir The directory for the files of the build. Without it they go to the temporary
#'   directory of the R session.
#' @param bundle The directory of a run bundle to write.
#' @param output The file for the fit report.
#' @param keep_source Store the document in the bundle.
#' @param overwrite Replace existing results.
#' @param dry_run Return the `mantra fit` command as text, and fit nothing.
#' @param ... Other arguments of [mantra_fit()].
#' @param solver,solver_telemetry,progress As for [mantra_run()].
#' @return A `mantra_fit`. Its attribute `build` is the [mantra_dsl_build()] it was fitted from, and
#'   with a `bundle`, its attribute `bundle` is the manifest.
#' @examplesIf mantralite::mantra_cli_available()
#' model <- system.file("extdata", "simple.model.json", package = "mantralite")
#' events <- system.file("extdata", "simple.events.json", package = "mantralite")
#' study <- mantra_dsl(mantra_dsl_export(model), r"(
#' Held parameters fixed_ka
#'     Parameter = Ka
#'
#' Fit settings quick
#'     Max iterations = 5
#'     Uncertainty = none
#'
#' Build fixed
#'     Held parameters = fixed_ka
#' )")
#' fit <- suppressWarnings(
#'   mantra_dsl_fit(study, events, build = "fixed", settings = "quick")
#' )
#' mantra_parameters(fit)
#' attr(fit, "build")$settings
#' @export
mantra_dsl_fit <- function(source, events = NULL, build = NULL, settings = NULL, ..., out_dir = NULL, bundle = NULL,
                           output = NULL, keep_source = FALSE, overwrite = FALSE, dry_run = FALSE, trust_project = FALSE,
                           solver = NULL, solver_telemetry = NULL, progress = NULL) {
  call <- sys.call()
  source <- as_dsl(source)
  more <- list(...)
  if (length(more) && (is.null(names(more)) || !all(nzchar(names(more))))) dsl_stop("give the other arguments of `mantra_fit()` by name")
  section <- c(held_request = "Held parameters", population_prior = "Population prior", model_source = "Expand model")
  written <- intersect(names(more), names(section))
  if (length(written)) {
    dsl_stop("`%s` is what a section `%s` of the document is for; write it there, or fit the files of `mantra_dsl_build()` with `mantra_fit()`",
      written[[1]], section[[written[[1]]]])
  }
  if (isTRUE(keep_source)) {
    if (is.null(bundle)) dsl_stop("`keep_source` stores the document in a run bundle; give a `bundle`")
    if (is.null(source_file(source))) dsl_stop("`keep_source` needs a file; write the text with `mantra_dsl_write()` and fit what it returns")
  }
  if (is.null(out_dir)) out_dir <- session_directory("mantra-build-")
  report <- output
  if (is.null(report) && !isTRUE(dry_run)) {
    report <- tempfile(fileext = ".json")
    on.exit(unlink(report), add = TRUE)
  }
  values <- c(list(events = events, build = build, settings = settings, out_dir = out_dir, bundle = bundle, output = report,
    keep_source = if (isTRUE(keep_source)) TRUE, overwrite = if (isTRUE(overwrite)) TRUE,
    dry_run = if (isTRUE(dry_run)) TRUE), trusted(trust_project), more)
  answer <- dsl_run("dsl fit", values, source, call, solver, solver_telemetry, progress)
  made <- isTRUE(dry_run) || file.exists(report)
  if (!answer$good && !made) dsl_refused(source, answer, call, trust_project)
  if (isTRUE(dry_run)) {
    return(structure(answer$text, class = c("mantra_dsl_fit", "mantra_text"), json = answer$text, command = "dsl fit",
      argv = answer$argv))
  }
  if (!answer$good) warning("`mantra dsl fit` reported failure (the CLI exits with status 1)", call. = FALSE)
  fit <- mantra_read_result(report, "fit")
  built <- read_build(out_dir)
  attr(fit, "argv") <- answer$argv
  attr(fit, "device") <- answer$device
  attr(fit, "build") <- built
  manifest <- if (!is.null(bundle)) file.path(bundle, "manifest.json")
  if (!is.null(manifest) && file.exists(manifest)) {
    attr(fit, "bundle") <- structure(jsonlite::fromJSON(read_text(manifest), simplifyVector = FALSE),
      class = "mantra_bundle_manifest", dir = normalizePath(bundle))
  }
  fit
}

# ---- from a model or a run back to text ---------------------------------------------------------

bundle_directory <- function(bundle) {
  held <- attr(attr(bundle, "bundle"), "dir")
  if (inherits(bundle, "mantra_bundle_manifest")) held <- attr(bundle, "dir")
  if (!is.null(held)) return(held)
  if (!is.character(bundle) || length(bundle) != 1L) dsl_stop("`bundle` is a directory, or a fit that wrote one")
  bundle
}

#' Write a model or a run as text
#'
#' `mantra_dsl_export()` writes an existing model as model text, or a run bundle as the text that
#' would repeat its fit. `mantra_dsl_restore()` gives back the document that a run was fitted from,
#' byte for byte, if the bundle has it.
#'
#' An export is a new document. It has the starting values of the model, no comments, and for a run
#' also the held parameters, the prior, the settings and the events. MANTRA reads it back and
#' compares it with the model before it returns it.
#'
#' A restored document has the comments and the other builds. It exists only in a bundle written with
#' `keep_source = TRUE` (see [mantra_dsl_fit()]). Files that the document names and the bundle does
#' not have are reported in a message.
#'
#' @param model A model: a path, a `mantra_model`, or a composition document.
#' @param bundle A run bundle's directory, or a fit that wrote one.
#' @param model_only With `bundle`, write the model alone.
#' @param held_request,population_prior With `model`, the files that go with it: paths or results.
#' @param children For a composition, a named vector from the name of each model to its package.
#' @param output The `.mantra` file to write. For a run its data files go to a directory beside it.
#'   Without it, nothing is written, except for a run, whose files go to the temporary directory of
#'   the session.
#' @param with_dependencies Write the models and Lua modules that the document uses too. Needs
#'   `output`.
#' @param overwrite Replace existing files.
#' @return Model text, a `mantra_dsl`.
#' @examplesIf mantralite::mantra_cli_available()
#' model <- system.file("extdata", "simple.model.json", package = "mantralite")
#' mantra_dsl_export(model)
#' @export
mantra_dsl_export <- function(model = NULL, bundle = NULL, model_only = FALSE, held_request = NULL, population_prior = NULL,
                              children = NULL, output = NULL, overwrite = FALSE) {
  call <- sys.call()
  if (is.null(model) == is.null(bundle)) dsl_stop("give a `model` or a `bundle`")
  if (!is.null(children) && is.null(output)) dsl_stop("a composition is written as several files; give an `output`")
  path <- output
  if (is.null(path)) {
    directory <- session_directory("mantra-export-")
    dir.create(directory)
    if (is.null(bundle)) on.exit(unlink(directory, recursive = TRUE), add = TRUE)
    path <- file.path(directory, "model.mantra")
  }
  values <- list(model = model, bundle = if (!is.null(bundle)) bundle_directory(bundle),
    model_only = if (isTRUE(model_only)) TRUE, held_request = held_request, population_prior = population_prior,
    children = if (!is.null(children)) paste0(names(children), "=", vapply(children, absolute_path, "")), output = path,
    overwrite = if (isTRUE(overwrite)) TRUE)
  answer <- dsl_run("dsl export", values, NULL, call)
  if (!answer$good || !file.exists(path)) {
    stop(structure(class = c("mantra_error", "error", "condition"), list(message = answer$notes, call = call, command = "dsl export")))
  }
  tell(answer$notes)
  if (is.null(output) && is.null(bundle)) new_dsl(read_source(path)) else mantra_dsl(file = path)
}

# What a command said beside its answer, without the names of files it wrote.
tell <- function(notes) {
  lines <- strsplit(notes, "\n", fixed = TRUE)[[1]]
  lines <- lines[nzchar(lines) & !grepl("^wrote ", lines)]
  if (length(lines)) message(paste(lines, collapse = "\n"))
}

#' @rdname mantra_dsl_export
#' @export
mantra_dsl_restore <- function(bundle, output = NULL, with_dependencies = FALSE, overwrite = FALSE) {
  call <- sys.call()
  if (isTRUE(with_dependencies) && is.null(output)) dsl_stop("`with_dependencies` writes files; give an `output`")
  path <- output
  if (is.null(path)) {
    path <- tempfile(fileext = ".mantra")
    on.exit(unlink(path), add = TRUE)
  }
  values <- list(bundle = bundle_directory(bundle), output = path, with_dependencies = if (isTRUE(with_dependencies)) TRUE,
    overwrite = if (isTRUE(overwrite)) TRUE)
  answer <- dsl_run("dsl restore", values, NULL, call)
  tell(answer$notes)
  if (is.null(output)) new_dsl(read_source(path)) else mantra_dsl(file = path)
}

# ---- extensions, layout and the reference -------------------------------------------------------

#' Work with extensions of model text
#'
#' An extension adds a heading to the language, and stands for rows that the language already has.
#' `mantra_dsl_extensions()` lists the extensions that a document in a directory can use.
#' `mantra_dsl_expand()` replaces each use of one by its rows, so that the text can be read without
#' the extension. `mantra_dsl_lock()` pins the Lua modules of a project by their digests.
#'
#' Three extensions come with MANTRA. Those of a project are code that MANTRA runs only with
#' `trust_project = TRUE`, and only if `mantra.lock` has the digest of the module. Read a module
#' before you lock it.
#'
#' @inheritParams mantra_dsl_check
#' @param directory The directory of the document, or for `mantra_dsl_lock()` of the project.
#' @param id The id of an extension that comes with MANTRA, to get its Lua source instead.
#' @return `mantra_dsl_extensions()` returns a data frame with the columns `id`, `version`,
#'   `description`, `headings` and `sha256`, or with `id` the source as text. `mantra_dsl_expand()` returns model text whose attribute `expansion` is a
#'   report of each use. `mantra_dsl_lock()` returns the path of `mantra.lock`, invisibly.
#' @examplesIf mantralite::mantra_cli_available()
#' mantra_dsl_extensions()[, c("id", "version", "description")]
#' @export
mantra_dsl_extensions <- function(directory = ".", id = NULL, trust_project = FALSE) {
  values <- if (is.null(id)) list(directory = directory, format = "json") else list(source = id)
  answer <- dsl_run("dsl extensions", c(values, trusted(trust_project)), NULL, sys.call())
  if (!is.null(id)) {
    return(structure(answer$text, class = c("mantra_dsl_extensions", "mantra_text"), json = answer$text,
      command = "dsl extensions", argv = answer$argv))
  }
  found <- jsonlite::fromJSON(answer$text, simplifyVector = FALSE)
  text <- function(name) vapply(found, function(one) as.character(or_default(one$extension[[name]], NA)), "")
  out <- data.frame(id = text("id"), version = text("version"), description = text("description"))
  out$headings <- lapply(found, function(one) {
    vapply(one$extension$declarations, function(two) as.character(or_default(two$heading, two$id)), "")
  })
  out$sha256 <- vapply(found, function(one) as.character(or_default(one$module$sha256, NA)), "")
  out
}

#' @rdname mantra_dsl_extensions
#' @export
mantra_dsl_expand <- function(source, trust_project = FALSE) {
  call <- sys.call()
  source <- as_dsl(source)
  paths <- c(tempfile(fileext = ".mantra"), tempfile(fileext = ".json"))
  on.exit(unlink(paths), add = TRUE)
  answer <- dsl_run("dsl expand", c(list(output = paths[[1]], report = paths[[2]]), trusted(trust_project)), source, call)
  if (!answer$good) dsl_refused(source, answer, call, trust_project)
  out <- revised(source, read_source(paths[[1]]))
  if (file.exists(paths[[2]])) attr(out, "expansion") <- mantra_read_result(paths[[2]], "dsl expand")
  out
}

#' @rdname mantra_dsl_extensions
#' @export
mantra_dsl_lock <- function(directory = ".", trust_project = FALSE) {
  if (!isTRUE(trust_project)) dsl_stop("locking runs the project's `mantra.lua`; read it, then use `trust_project = TRUE`")
  directory <- normalizePath(directory, winslash = "/")
  answer <- dsl_run("dsl lock", c(list(directory = directory), trusted(TRUE)), NULL, sys.call())
  tell(answer$notes)
  # It is beside the `mantra.lua` that is there or above.
  while (!file.exists(file.path(directory, "mantra.lock")) && dirname(directory) != directory) directory <- dirname(directory)
  invisible(file.path(directory, "mantra.lock"))
}

#' Show the reference of model text
#'
#' Returns the reference page of the installed MANTRA: every heading, every row and the code of every
#' finding.
#'
#' @param coverage Return instead where a document says each request, operation and command of MANTRA,
#'   or why it does not.
#' @return The page as text, in Markdown.
#' @examplesIf mantralite::mantra_cli_available()
#' page <- mantra_dsl_reference()
#' cat(head(strsplit(page, "\n")[[1]], 20), sep = "\n")
#' @export
mantra_dsl_reference <- function(coverage = FALSE) {
  answer <- dsl_run("dsl reference", list(coverage = if (isTRUE(coverage)) TRUE), NULL, sys.call())
  structure(answer$text, class = c("mantra_dsl_reference", "mantra_text"), json = answer$text, command = "dsl reference",
    argv = answer$argv)
}

#' @rdname edit_dsl
#' @export
format.mantra_dsl <- function(x, trust_project = FALSE, ...) {
  answer <- dsl_run("dsl fmt", trusted(trust_project), x, sys.call())
  tell(answer$notes)
  revised(x, paste0(answer$text, "\n"))
}
