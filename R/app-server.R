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

app_error <- function(response, status, message) {
  response$status <- as.integer(status)
  list(error = message)
}

# The loopback addresses a request to this server names.
app_host_allowed <- function(header, port) {
  is.character(header) && length(header) == 1L &&
    header %in% c(paste0("127.0.0.1:", port), paste0("localhost:", port))
}

# What runs before every route: the request names this server by its loopback address (a page
# of another site that resolves its own name here is refused), and a state-changing request a
# browser labels cross-site is refused.
app_guard <- function(request, response, port) {
  if (!app_host_allowed(request$get_header("Host"), port)) {
    return(app_error(response, 403L, "This application answers on its loopback address only."))
  }
  method <- toupper(as.character(or_default(request$method, "GET")))
  site <- request$get_header("Sec-Fetch-Site")
  if (!method %in% c("GET", "HEAD", "OPTIONS") && is.character(site) && length(site) == 1L &&
    identical(tolower(trimws(site)), "cross-site")) {
    return(app_error(response, 403L, "Cross-site requests are not accepted."))
  }
  NULL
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
      reason = cli$reason, differences = length(unlist(cli$differences))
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
  summary <- list(
    id = model$id, schema_version = model$schema_version,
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
        prediction = text(endpoint$prediction), likelihood = text(endpoint$likelihood$kind))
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
  tryCatch(mantra_parameters(state$result), error = function(error) NULL)
}

app_parameters_payload <- function(state) {
  table <- app_parameters(state)
  if (is.null(table)) return(NULL)
  result <- state$result
  list(
    rows = rows(as.data.frame(table)),
    interval = attr(table, "interval"),
    objective = attr(table, "objective"),
    converged = result[["converged"]],
    optimizer = result[["optimizer"]],
    uncertainty_status = or_default(result[["uncertainty"]][["status"]], result[["status"]]),
    uncertainty_unavailable = result[["uncertainty_unavailable"]]
  )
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
      lines <- c(lines, "mantra_parameters(result)   # the parameter table, as a data frame",
        "mantra_table(result)        # formatted, as a flextable")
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
app_export <- function(state, response, format, digits) {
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
    flextable::save_as_docx(mantra_table(table, digits = digits), path = path)
    type <- "application/vnd.openxmlformats-officedocument.wordprocessingml.document"
    name <- "parameters.docx"
  } else {
    return(app_error(response, 400L, "`format` is csv or docx."))
  }
  list(filename = name, type = type,
    base64 = jsonlite::base64_enc(readBin(path, "raw", file.size(path))))
}

app_routes <- function(state) {
  absent <- function(value, response, what) {
    if (is.null(value)) app_error(response, 404L, sprintf("This session has no %s.", what)) else value
  }
  list(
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
    list("get", "api/v1/code", function(request, response) app_code(state)),
    list("get", "api/v1/export/parameters", function(request, response) {
      query <- request$query
      app_export(state, response, or_default(query$format, "csv"), or_default(query$digits, 3L))
    })
  )
}

app_build_api <- function(state, port, www = system.file("www", package = "mantralite")) {
  plumber2::register_serializer(
    "json",
    function(...) reqres::format_json(..., auto_unbox = TRUE, null = "null", na = "null", digits = NA),
    mime_type = "application/json",
    default = TRUE
  )
  api <- plumber2::api(host = "127.0.0.1")
  api <- plumber2::api_statics(api, at = "/", path = www, fallthrough = TRUE, except = "api")
  for (route in app_routes(state)) {
    local({
      handler <- route[[3]]
      guarded <- function(request, response) {
        blocked <- app_guard(request, response, port)
        if (!is.null(blocked)) return(blocked)
        tryCatch(handler(request, response), error = function(error) {
          app_error(response, 500L, conditionMessage(error))
        })
      }
      add <- if (identical(route[[1]], "get")) plumber2::api_get else plumber2::api_post
      api <<- add(api, paste0("/", route[[2]]), guarded)
    })
  }
  api
}
