# The API of mantra_app(): what the server holds and the routes that read it. Every route
# answers from a report already written, or runs one `mantra_*` function; none computes.

read_json_file <- function(path) {
  if (is.null(path) || !file.exists(path)) return(NULL)
  jsonlite::fromJSON(read_text(path), simplifyVector = FALSE)
}

# What a session holds, from the paths mantra_app() was given. A bundle supplies whatever was
# not given by name: its model, its events, its fit and its diagnostics.
app_state <- function(inputs) {
  state <- new.env(parent = emptyenv())
  state$inputs <- inputs
  bundle <- inputs$bundle
  if (!is.null(bundle)) {
    state$manifest <- read_json_file(file.path(bundle, "manifest.json"))
    inside <- function(name) {
      path <- file.path(bundle, name)
      if (file.exists(path)) path else NULL
    }
    state$model_path <- or_default(inputs$model, inside(file.path("model", "package.json")))
    state$events_path <- or_default(inputs$events, inside("events.json"))
    estimates <- inside("estimates.json")
    if (is.null(inputs$result) && !is.null(estimates)) {
      state$result <- mantra_read_result(estimates, state$manifest$command)
      state$result_path <- estimates
    }
    state$bundle_diagnostics <- read_json_file(inside("diagnostics.json"))
  } else {
    state$model_path <- inputs$model
    state$events_path <- inputs$events
  }
  if (!is.null(inputs$result)) {
    state$result <- mantra_read_result(inputs$result, inputs$result_command)
    state$result_path <- inputs$result
  }
  # A model package holds its scientific model beside its bindings and requirements.
  package <- read_json_file(state$model_path)
  state$model <- package
  if (is.list(package$scientific_model)) {
    state$model <- package$scientific_model
    state$model$schema_version <- package$schema_version
  }
  # A fit report carries the model it fitted, with the estimates in place.
  if (is.null(state$model) && is.list(state$result[["model"]])) state$model <- state$result[["model"]]
  state
}

rows <- function(table) {
  if (is.null(table) || !nrow(table)) return(list())
  lapply(seq_len(nrow(table)), function(index) {
    row <- as.list(table[index, , drop = FALSE])
    lapply(row, function(value) if (length(value) == 1L && is.na(value)) NULL else value)
  })
}

app_status <- function(state) {
  cli <- mantra_cli_info()
  inputs <- state$inputs
  list(
    package_version = as.character(utils::packageVersion("mantralite")),
    cli = list(
      available = cli$available, path = cli$path, source = cli$source, version = cli$version,
      build = build_label(cli$build), reason = cli$reason,
      differences = length(unlist(cli$differences))
    ),
    demo = isTRUE(inputs$demo),
    has = list(
      model = !is.null(state$model), result = !is.null(state$result),
      parameters = !is.null(app_parameters(state)),
      trace = length(state$result[["iterations"]]) > 0L,
      diagnostics = !is.null(app_diagnostics_report(state)),
      bundle = !is.null(state$manifest)
    ),
    sources = list(
      result = or_default(inputs$result_label, state$result_path), model = state$model_path,
      events = state$events_path, bundle = inputs$bundle
    ),
    command = attr(state$result, "command")
  )
}

app_model <- function(state) {
  model <- state$model
  if (is.null(model)) return(NULL)
  text <- function(value) if (is.null(value)) NULL else as.character(value)
  roles <- vapply(model$parameters, function(parameter) or_default(parameter$role, ""), "")
  cells <- model_cells(model, transfer = TRUE)
  summary <- list(
    id = model$id, schema_version = model$schema_version,
    symbols = app_symbols(c(vapply(model$parameters, function(parameter) parameter$id, ""), cells$parameter),
      c(roles, cells$kind), model, cells = cells),
    parameters = lapply(model$parameters, function(parameter) {
      list(id = parameter$id, value = parameter$value, unit = parameter$unit$symbol,
        domain = text(parameter$domain), role = text(parameter$role))
    }),
    random_effects = lapply(model$random_effects, function(block) {
      list(id = block$id, level = text(block$level), effects = as.list(unlist(block$effects)))
    }),
    individual_parameters = lapply(model$individual_parameters, function(parameter) {
      list(id = parameter$id, unit = parameter$unit$symbol)
    }),
    components = lapply(model$components, function(component) {
      list(id = component$id, kind = component$kind, administration = text(component$administration))
    }),
    endpoints = lapply(model$endpoints, function(endpoint) {
      list(id = endpoint$id, component = text(endpoint$component),
        prediction = text(endpoint$prediction),
        # A declared distribution is named by its family.
        likelihood = text(or_default(endpoint$likelihood$family, endpoint$likelihood$kind)))
    })
  )
  # What compilation resolved, when the command line can be asked.
  if (!is.null(state$model_path) && mantra_cli_available()) {
    inspected <- tryCatch(
      suppressWarnings(mantra_inspect_model(state$model_path, progress = FALSE)),
      error = function(error) list(compile_error = conditionMessage(error))
    )
    summary$inspection <- list(
      scientific_model = inspected$scientific_model, semantic_hash = inspected$semantic_hash,
      schema_version = inspected$schema_version, compiles = inspected$compiles,
      compile_error = inspected$compile_error
    )
  }
  summary
}

app_parameters <- function(state) {
  if (is.null(state$result)) return(NULL)
  model <- if (!is.null(uncertainty_report(state$result))) state$model
  tryCatch(mantra_parameters(state$result, model = model), error = function(error) NULL)
}

app_parameters_payload <- function(state) {
  table <- app_parameters(state)
  if (is.null(table)) return(NULL)
  result <- state$result
  list(
    rows = rows(data.frame(as.data.frame(table), display = unname(attr(table, "display")[table$parameter]))),
    symbols = app_symbol_map(written_symbols(attr(table, "symbols"))),
    interval = attr(table, "interval"),
    objective = attr(table, "objective"),
    converged = result[["converged"]],
    optimizer = result[["optimizer"]],
    uncertainty_status = or_default(result[["uncertainty"]][["status"]], result[["status"]]),
    uncertainty_unavailable = result[["uncertainty_unavailable"]]
  )
}

# What an uncertainty report says of itself: whether it qualifies and why, the metric's
# spectrum, the correlation of the estimates, and how the covariance was approximated. Nothing
# is computed; a direction's loadings are listed largest first.
app_uncertainty_payload <- function(report, model = NULL) {
  if (!is.list(report) || is.null(report$qualification) && is.null(report$metric_spectrum)) return(NULL)
  spectrum <- report$metric_spectrum
  parameters <- unlist(spectrum$parameters)
  descriptors <- lapply(report$parameter_summaries, function(summary) summary$descriptor)
  list(
    symbols = app_symbols(vapply(descriptors, function(entry) entry$parameter, ""),
      vapply(descriptors, function(entry) or_default(entry$kind, NA_character_), ""), model,
      targets = lapply(descriptors, function(entry) entry[["target"]])),
    status = report$status, diagnostics = report$diagnostics, qualification = report$qualification,
    spectrum = if (!is.null(spectrum)) list(
      operator = spectrum$operator, outcome = spectrum$outcome, positive = spectrum$positive,
      negative = spectrum$negative, numerically_zero = spectrum$numerically_zero,
      numerical_rank = spectrum$numerical_rank, rank_tolerance = spectrum$rank_tolerance,
      condition_number = spectrum$condition_number, attempts = spectrum$attempts,
      effective_relative_ridge = spectrum$effective_relative_ridge,
      directions = lapply(spectrum$directions, function(direction) {
        vector <- unlist(direction$vector)
        largest <- utils::head(order(abs(vector), decreasing = TRUE), 3L)
        list(eigenvalue = direction$eigenvalue, sign = direction$sign,
          loadings = lapply(largest, function(index) list(parameter = parameters[[index]], value = vector[[index]])))
      })
    ),
    correlation = if (!is.null(report$natural_matrix_summary$correlation)) list(
      parameters = report$natural_matrix_summary$parameters,
      method = report$natural_matrix_summary$method,
      matrix = report$natural_matrix_summary$correlation
    ),
    provenance = report$provenance
  )
}

# The uncertainty report a session opened on one result holds: the result itself, the fit's
# own, or the bundle's.
app_uncertainty <- function(state) {
  candidates <- list(state$result, state$result[["uncertainty"]],
    if (!is.null(state$inputs$bundle)) read_json_file(file.path(state$inputs$bundle, "parameter-uncertainty.json")))
  for (candidate in candidates) {
    payload <- app_uncertainty_payload(candidate, or_default(state$result[["model"]], state$model))
    if (!is.null(payload)) return(payload)
  }
  NULL
}

app_trace <- function(state) {
  iterations <- state$result[["iterations"]]
  if (!length(iterations)) return(NULL)
  pick <- function(name) lapply(iterations, function(entry) entry[[name]])
  list(
    iteration = pick("iteration"), objective = pick("objective"),
    gradient_norm = pick("gradient_norm"), step = pick("step"),
    converged = state$result[["converged"]], optimizer = state$result[["optimizer"]],
    final_objective = state$result[["objective"]]
  )
}

# The diagnostics report a session has: a fit carries one, a bundle stores one, and a
# diagnostics result is one.
app_diagnostics_report <- function(state) {
  candidates <- list(state$result[["diagnostics"]], state$bundle_diagnostics, state$result)
  for (candidate in candidates) {
    if (is.list(candidate) && length(candidate[["residuals"]])) return(candidate)
  }
  NULL
}

app_diagnostics <- function(state) {
  report <- app_diagnostics_report(state)
  if (is.null(report)) return(NULL)
  columns <- c("subject", "time", "observation", "pred", "ipred", "cwres", "iwres", "wres", "npde")
  residuals <- lapply(columns, function(name) {
    lapply(report$residuals, function(row) row[[name]])
  })
  names(residuals) <- columns
  # A residual no row has is left out.
  present <- vapply(residuals, function(column) any(!vapply(column, is.null, logical(1))), logical(1))
  list(
    residuals = residuals[present],
    count = length(report$residuals),
    eta_shrinkage = lapply(report$eta_shrinkage, function(entry) {
      list(name = entry$name, sd_shrinkage_percent = entry$sd_shrinkage_percent,
        var_shrinkage_percent = entry$var_shrinkage_percent, population_sd = entry$population_sd,
        empirical_sd = entry$empirical_sd)
    }),
    epsilon_shrinkage_percent = report$epsilon_shrinkage$sd_shrinkage_percent,
    provenance = report$provenance
  )
}

app_bundle <- function(state) {
  manifest <- state$manifest
  if (is.null(manifest)) return(NULL)
  list(
    directory = state$inputs$bundle,
    bundle_id = manifest$bundle_id, command = manifest$command, status = manifest$status,
    created_at = manifest$created_at, schema_version = manifest$schema_version,
    environment = manifest$environment,
    engine_version = manifest$engine_version,
    inputs = Filter(Negate(is.null), lapply(c("model", "events", "runtime_policy"), function(name) {
      entry <- manifest[[name]]
      if (is.null(entry)) return(NULL)
      list(name = name, path = entry$path, kind = "input", sha256 = entry$sha256,
        size_bytes = entry$size_bytes)
    })),
    artifacts = lapply(manifest$artifacts, function(artifact) {
      list(name = artifact$name, path = artifact$path, kind = artifact$kind,
        sha256 = artifact$sha256, size_bytes = artifact$size_bytes)
    })
  )
}

app_verify <- function(state, response) {
  if (is.null(state$manifest)) return(app_error(response, 404L, "No run bundle is open."))
  if (!mantra_cli_available()) {
    return(app_error(response, 409L, paste("Verifying needs the MANTRA command line:",
      mantra_cli_info()$reason)))
  }
  messages <- character()
  verified <- tryCatch(
    withCallingHandlers(
      mantra_verify_bundle(state$inputs$bundle, progress = FALSE),
      warning = function(warning) {
        messages <<- c(messages, conditionMessage(warning))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(error) error
  )
  if (inherits(verified, "error")) return(app_error(response, 422L, conditionMessage(verified)))
  list(valid = isTRUE(verified$valid), report = unclass(verified), warnings = as.list(messages),
    argv = as.list(attr(verified, "argv")))
}

quote_r <- function(text) encodeString(text, quote = "\"")

# Arguments as a shell line reads them: quoted only where a shell would split or expand them.
shell_words <- function(words) {
  plain <- grepl("^[A-Za-z0-9_./:=@%+,-]+$", words)
  ifelse(plain, words, shQuote(words, type = "sh"))
}

# The mantralite calls that read what the session shows.
app_code <- function(state) {
  inputs <- state$inputs
  lines <- "library(mantralite)"
  demo <- isTRUE(inputs$demo)
  file_call <- function(path) {
    if (demo) {
      relative <- sub(paste0("^", gsub("([.\\\\+*?^$(){}|\\[\\]])", "\\\\\\1",
        system.file("extdata", package = "mantralite")), "/?"), "", path)
      sprintf("system.file(\"extdata\", %s, package = \"mantralite\")", quote_r(relative))
    } else {
      quote_r(path)
    }
  }
  if (!is.null(state$model_path)) {
    lines <- c(lines, "", sprintf("model <- mantra_model(%s)", file_call(state$model_path)))
  }
  if (!is.null(state$events_path)) {
    lines <- c(lines, sprintf("events <- %s", file_call(state$events_path)))
  }
  command <- attr(state$result, "command")
  if (!is.null(state$result_path)) {
    path <- if (grepl("^a mantra_", or_default(inputs$result_label, ""))) NULL else state$result_path
    reader <- if (is.null(path)) {
      "# `result` is the object given to mantra_app()"
    } else if (is.null(command)) {
      sprintf("result <- mantra_read_result(%s)", file_call(path))
    } else {
      sprintf("result <- mantra_read_result(%s, %s)", file_call(path), quote_r(command))
    }
    lines <- c(lines, "", reader)
    if (!is.null(app_parameters(state))) {
      if (!is.null(state$model_path) && is.null(state$result[["model"]])) {
        lines <- c(lines, "estimates <- mantra_parameters(result, model = model)",
          "mantra_table(estimates)     # formatted, as a flextable")
      } else {
        lines <- c(lines, "mantra_parameters(result)   # the parameter table, as a data frame",
          "mantra_table(result)        # formatted, as a flextable")
      }
    }
  }
  arguments <- unlist(state$manifest$environment$cli_args)
  if (length(arguments) > 1L) {
    lines <- c(lines, "", "# The bundle records the command that wrote it:",
      paste("#   mantra", paste(shell_words(arguments[-1]), collapse = " ")))
  }
  if (!is.null(state$manifest)) {
    lines <- c(lines, "", sprintf("mantra_verify_bundle(%s)", file_call(inputs$bundle)))
  }
  list(code = paste(lines, collapse = "\n"))
}

# The parameter table as a file, base64 in JSON so the page can offer it as a download.
app_export <- function(state, response, format, digits, symbols = FALSE) {
  table <- app_parameters(state)
  if (is.null(table)) return(app_error(response, 404L, "This result has no parameter table."))
  digits <- suppressWarnings(as.integer(digits))
  if (length(digits) != 1L || is.na(digits) || digits < 1L || digits > 10L) digits <- 3L
  path <- tempfile()
  on.exit(unlink(path), add = TRUE)
  if (identical(format, "csv")) {
    utils::write.csv(as.data.frame(table), path, row.names = FALSE, na = "")
    type <- "text/csv"
    name <- "parameters.csv"
  } else if (identical(format, "docx")) {
    if (!requireNamespace("flextable", quietly = TRUE)) {
      return(app_error(response, 409L, "A Word table needs the flextable package."))
    }
    path <- paste0(path, ".docx")
    flextable::save_as_docx(mantra_table(table, digits = digits, symbols = isTRUE(symbols)), path = path)
    type <- "application/vnd.openxmlformats-officedocument.wordprocessingml.document"
    name <- "parameters.docx"
  } else {
    return(app_error(response, 400L, "`format` is csv or docx."))
  }
  list(filename = name, type = type,
    base64 = jsonlite::base64_enc(readBin(path, "raw", file.size(path))))
}

app_routes <- function(state, workspace = app_workspace()) {
  absent <- function(value, response, what) {
    if (is.null(value)) app_error(response, 404L, sprintf("This session has no %s.", what)) else value
  }
  field <- function(body, name) if (is.list(body)) body[[name]] else NULL
  # The routes of a session opened on one report or bundle: each answers with its payload.
  loose <- list(
    list("get", "api/v1/health", function(request, response) list(ok = TRUE)),
    list("get", "api/v1/status", function(request, response) app_status(state)),
    list("get", "api/v1/model", function(request, response) absent(app_model(state), response, "model")),
    list("get", "api/v1/parameters", function(request, response) {
      absent(app_parameters_payload(state), response, "parameter estimates")
    }),
    list("get", "api/v1/trace", function(request, response) absent(app_trace(state), response, "fit trace")),
    list("get", "api/v1/diagnostics", function(request, response) {
      absent(app_diagnostics(state), response, "diagnostics report")
    }),
    list("get", "api/v1/bundle", function(request, response) absent(app_bundle(state), response, "run bundle")),
    list("post", "api/v1/bundle/verify", function(request, response) app_verify(state, response)),
    list("get", "api/v1/uncertainty", function(request, response) {
      absent(app_uncertainty(state), response, "uncertainty report")
    }),
    list("get", "api/v1/code", function(request, response) app_code(state)),
    list("get", "api/v1/export/parameters", function(request, response) {
      query <- request$query
      app_export(state, response, or_default(query$format, "csv"), or_default(query$digits, 3L),
        symbols = identical(as.character(or_default(query$symbols, "")), "true"))
    })
  )
  # The routes of the workspace: each answers `{ok, data}` or `{ok, error: {code, message}}`.
  enveloped <- list(
    list("get", "api/v1/workspace", function(request, response) {
      app_workspace_payload(workspace, if (length(state$inputs)) app_status(state))
    }),
    list("post", "api/v1/workspace/rescan", function(request, response) {
      app_workspace_payload(app_rescan(workspace), if (length(state$inputs)) app_status(state))
    }),
    list("get", "api/v1/p/<pid>", function(request, response, pid) app_project_payload(workspace, pid)),
    list("get", "api/v1/p/<pid>/run/<attempt>/parameters", function(request, response, pid, attempt) {
      app_run_parameters(workspace, pid, utils::URLdecode(attempt))
    }),
    list("get", "api/v1/p/<pid>/figure/<figure>", function(request, response, pid, figure) {
      # An id's colon arrives percent-encoded in a path.
      app_figure_file(workspace, pid, utils::URLdecode(figure), or_default(request$query$format, "svg"))
    }),
    list("get", "api/v1/p/<pid>/run/<attempt>/uncertainty", function(request, response, pid, attempt) {
      app_run_uncertainty(workspace, pid, utils::URLdecode(attempt))
    }),
    list("get", "api/v1/p/<pid>/run/<attempt>/vpc-requests", function(request, response, pid, attempt) {
      app_run_vpc_requests(workspace, pid, utils::URLdecode(attempt))
    }),
    list("get", "api/v1/p/<pid>/rev/<revision>/model", function(request, response, pid, revision) {
      app_revision_model(workspace, pid, utils::URLdecode(revision))
    }),
    list("get", "api/v1/data", function(request, response) app_data_sources(workspace)),
    list("post", "api/v1/data", function(request, response, body) app_data_upload(workspace, field(body, "name"), field(body, "text"))),
    list("post", "api/v1/data/start", function(request, response, body) {
      app_bind_start(workspace, field(body, "source"), field(body, "kind"))
    }),
    list("post", "api/v1/data/guide", function(request, response, body) {
      app_bind_guide(workspace, field(body, "source"), field(body, "kind"), field(body, "text"), field(body, "edit"))
    }),
    list("post", "api/v1/data/preview", function(request, response, body) {
      app_bind_preview(workspace, field(body, "source"), field(body, "kind"), field(body, "text"))
    }),
    list("get", "api/v1/data/result/<id>/<name>", function(request, response, id, name) app_bind_result(workspace, id, name)),
    list("post", "api/v1/p/<pid>/bind", function(request, response, pid, body) {
      app_bind(workspace, pid, field(body, "source"), field(body, "binding"), field(body, "name"), field(body, "kind"))
    }),
    list("get", "api/v1/p/<pid>/rev/<revision>/population", function(request, response, pid, revision) {
      app_population_start(workspace, pid, utils::URLdecode(revision))
    }),
    list("get", "api/v1/p/<pid>/view/<view>/population", function(request, response, pid, view) {
      app_population_recorded(workspace, pid, utils::URLdecode(view))
    }),
    list("post", "api/v1/p/<pid>/population", function(request, response, pid, body) {
      project <- app_project(workspace, pid)
      app_need_cli("Drawing a virtual population")
      app_job_start(workspace, "Drawing a virtual population", "app_population",
        list(pid, field(body, "revision"), field(body, "request"), field(body, "name"), field(body, "resample")), project = project$id)
    }),
    list("get", "api/v1/p/<pid>/rev/<revision>/uncertainty-sources", function(request, response, pid, revision) {
      app_uncertainty_sources(workspace, pid, utils::URLdecode(revision))
    }),
    list("get", "api/v1/p/<pid>/rev/<revision>/run-options", function(request, response, pid, revision) {
      app_run_options(workspace, pid, utils::URLdecode(revision))
    }),
    list("get", "api/v1/p/<pid>/run/<attempt>/coordinates", function(request, response, pid, attempt) {
      app_run_coordinates(workspace, pid, utils::URLdecode(attempt))
    }),
    list("get", "api/v1/documents", function(request, response) app_document_catalog(workspace)),
    list("post", "api/v1/document/<key>/view", function(request, response, key, body) {
      app_document_view(workspace, key, field(body, "at"), field(body, "choose"))
    }),
    list("post", "api/v1/document/<key>/check", function(request, response, key, body) {
      app_document_check(workspace, key, field(body, "text"), field(body, "project"), field(body, "revision"), field(body, "source"))
    }),
    list("get", "api/v1/p/<pid>/designs", function(request, response, pid) app_designs(workspace, pid)),
    list("get", "api/v1/p/<pid>/rev/<revision>/design", function(request, response, pid, revision) {
      app_design_start(workspace, pid, utils::URLdecode(revision))
    }),
    list("post", "api/v1/p/<pid>/design", function(request, response, pid, body) {
      project <- app_project(workspace, pid)
      app_need_cli("Choosing a dose")
      app_job_start(workspace, "Choosing a dose", "app_design",
        list(pid, field(body, "revision"), field(body, "view"), field(body, "request"), field(body, "name")), project = project$id)
    }),
    list("get", "api/v1/p/<pid>/jobs", function(request, response, pid) app_project_jobs(workspace, pid)),
    list("post", "api/v1/p/<pid>/jobs/<job>/cancel", function(request, response, pid, job) {
      app_project_job_cancel(workspace, pid, job)
    }),
    list("get", "api/v1/p/<pid>/transform", function(request, response, pid) app_transform_help(workspace, pid)),
    list("post", "api/v1/p/<pid>/transform", function(request, response, pid, body) {
      app_transform(workspace, pid, field(body, "revision"), field(body, "operations"), field(body, "note"), field(body, "name"))
    }),
    list("post", "api/v1/p/<pid>/parent", function(request, response, pid, body) {
      app_set_parent(workspace, pid, field(body, "revision"), field(body, "parent"), field(body, "note"))
    }),
    list("post", "api/v1/p/<pid>/submit", function(request, response, pid, body) {
      app_submit(workspace, pid, field(body, "revision"), field(body, "view"), field(body, "command"),
        field(body, "name"), field(body, "args"), field(body, "fit"), field(body, "request"), field(body, "uncertainty"))
    }),
    list("get", "api/v1/p/<pid>/run/<attempt>/sampling", function(request, response, pid, attempt) {
      app_run_sampling(workspace, pid, attempt)
    }),
    list("post", "api/v1/p/<pid>/transfer", function(request, response, pid, body) {
      app_transfer(workspace, pid, field(body, "attempt"), field(body, "to"), field(body, "name"),
        field(body, "note"), isTRUE(field(body, "allow_unconverged")))
    }),
    list("post", "api/v1/p/<pid>/compare", function(request, response, pid, body) {
      app_compare(workspace, pid, field(body, "reference"), field(body, "candidates"), field(body, "note"), field(body, "name"))
    }),
    list("post", "api/v1/p/<pid>/decide", function(request, response, pid, body) {
      app_decide(workspace, pid, field(body, "comparison"), field(body, "rationale"), field(body, "select"),
        field(body, "criteria"), field(body, "name"), field(body, "supersedes"))
    }),
    list("get", "api/v1/p/<pid>/themes", function(request, response, pid) app_themes(workspace, pid)),
    list("post", "api/v1/p/<pid>/theme/start", function(request, response, pid, body) {
      app_theme_start(workspace, pid, or_default(field(body, "base"), "light"))
    }),
    list("post", "api/v1/p/<pid>/theme", function(request, response, pid, body) {
      app_theme_add(workspace, pid, field(body, "text"), field(body, "name"))
    }),
    list("get", "api/v1/p/<pid>/figure/<figure>/settings", function(request, response, pid, figure) {
      app_figure_settings(workspace, pid, utils::URLdecode(figure))
    }),
    list("post", "api/v1/p/<pid>/figure-edit", function(request, response, pid, body) {
      project <- app_project(workspace, pid)
      app_job_start(workspace, "Drawing the figure again", "app_figure_edit",
        list(pid, field(body, "figure"), field(body, "values"), field(body, "size"), field(body, "theme"),
          field(body, "scope"), field(body, "options_scope")), project = project$id)
    }),
    list("post", "api/v1/p/<pid>/figure-preview", function(request, response, pid, body) {
      project <- app_project(workspace, pid)
      app_job_start(workspace, "Previewing the figure", "app_figure_preview",
        list(pid, field(body, "figure"), field(body, "values"), field(body, "size"), field(body, "theme"),
          field(body, "scope"), field(body, "options_scope")), project = project$id)
    }),
    list("post", "api/v1/p/<pid>/figure-status", function(request, response, pid, body) {
      app_figure_status(workspace, pid, field(body, "figure"), field(body, "to"), field(body, "note"))
    }),
    # The figure editor. The page sends a figure's start and its edits as JSON text.
    list("get", "api/v1/figures", function(request, response) app_fig_list(workspace)),
    list("get", "api/v1/figures/<id>/picture", function(request, response, id) app_fig_picture(workspace, id)),
    list("post", "api/v1/figures/send", function(request, response, body) app_fig_send(workspace, field(body, "name"), field(body, "text"))),
    list("post", "api/v1/figures/open", function(request, response, body) app_fig_open(workspace, field(body, "source"))),
    list("post", "api/v1/figures/edit", function(request, response, body) app_fig_edit(workspace, field(body, "figure"))),
    list("post", "api/v1/figures/draw", function(request, response, body) app_fig_draw(workspace, field(body, "figure"))),
    list("post", "api/v1/figures/row", function(request, response, body) app_fig_row(workspace, field(body, "figure"))),
    list("post", "api/v1/figures/export", function(request, response, body) app_fig_export(workspace, field(body, "figure"))),
    list("post", "api/v1/figures/save", function(request, response, body) app_fig_save(workspace, field(body, "figure"))),
    list("get", "api/v1/jobs", function(request, response) app_jobs(workspace)),
    list("get", "api/v1/jobs/<id>", function(request, response, id) app_job_state(workspace, id)),
    list("post", "api/v1/jobs/<id>/cancel", function(request, response, id) app_job_cancel(workspace, id)),
    list("get", "api/v1/shelf", function(request, response) app_shelf(workspace)),
    list("post", "api/v1/p/<pid>/collect", function(request, response, pid, body) {
      app_collect(workspace, pid, field(body, "plotset"), or_default(field(body, "shelf"), "workspace"))
    }),
    list("post", "api/v1/p/<pid>/draw", function(request, response, pid, body) {
      # Drawing takes as long as MANTRA takes: it runs as a task the page polls.
      project <- app_project(workspace, pid)
      app_need_cli("Drawing a plotset")
      app_job_start(workspace, "Drawing a plotset", "app_draw",
        list(pid, field(body, "template"), field(body, "bindings"), field(body, "name"), field(body, "vpc_request"), field(body, "theme"),
          field(body, "coordinates")), project = project$id)
    })
  )
  c(lapply(loose, function(route) c(route, list(FALSE))), lapply(enveloped, function(route) c(route, list(TRUE))))
}

app_build_api <- function(state, port, www = system.file("www", package = "mantralite"),
                          workspace = app_workspace(), config = list()) {
  plumber2::register_serializer(
    "json",
    function(...) reqres::format_json(..., auto_unbox = TRUE, null = "null", na = "null", digits = NA),
    mime_type = "application/json",
    default = TRUE
  )
  base_path <- app_base_path(config$base_path)
  allowed <- or_default(config$allowed_hosts, character())
  www <- app_prepare_www(www, base_path)
  api <- plumber2::api(host = "127.0.0.1")
  # The app answers at the root, where a prefix-stripping proxy delivers requests, and under the
  # base path when one is set, for a proxy that forwards the whole path.
  for (prefix in unique(c("/", base_path))) {
    api <- plumber2::api_statics(api, at = paste0(prefix, "files"), path = workspace$files,
      fallthrough = TRUE, headers = list(`X-Content-Type-Options` = "nosniff"))
    api <- plumber2::api_statics(api, at = prefix, path = www, fallthrough = TRUE, except = "api",
      headers = app_page_headers())
    for (route in app_routes(state, workspace)) {
      add <- if (identical(route[[1]], "get")) plumber2::api_get else plumber2::api_post
      api <- add(api, paste0(prefix, route[[2]]), app_guard_handler(route[[3]], port, allowed, route[[4]]))
    }
  }
  api
}
