# The application's API, answered in this process. First every route of the workspace against the
# function behind it, replaced by one that records what it was given; then requests through
# plumber2, with the checks before a route and the envelope after it.

app_functions <- c("app_workspace_payload", "app_rescan", "app_project_payload", "app_run_parameters", "app_figure_file",
  "app_run_uncertainty", "app_run_vpc_requests", "app_revision_model", "app_data_sources", "app_data_upload", "app_bind_guide", "app_bind_preview", "app_bind_result",
  "app_bind_start", "app_bind", "app_population_start", "app_population_recorded", "app_uncertainty_sources",
  "app_run_options", "app_run_coordinates", "app_document_catalog", "app_document_view", "app_document_check",
  "app_designs", "app_design_start", "app_project_jobs", "app_project_job_cancel", "app_transform_help",
  "app_transform", "app_set_parent", "app_submit", "app_run_sampling", "app_transfer", "app_compare", "app_decide",
  "app_themes", "app_theme_start", "app_theme_add", "app_figure_settings", "app_figure_status", "app_jobs",
  "app_job_state", "app_job_cancel", "app_shelf", "app_collect", "app_job_start", "app_fig_list", "app_fig_picture",
  "app_fig_send", "app_fig_open", "app_fig_edit", "app_fig_draw", "app_fig_row", "app_fig_export", "app_fig_save")

# What each route calls, and which part of the request each argument is. A part named after its
# argument is written once; a task's arguments are those of the function the worker calls.
route_calls <- list(
  "get workspace" = list("app_workspace_payload"),
  "post workspace/rescan" = list("app_workspace_payload"),
  "get p/<pid>" = list("app_project_payload", "pid"),
  "get p/<pid>/run/<attempt>/parameters" = list("app_run_parameters", "pid", "attempt"),
  "get p/<pid>/figure/<figure>" = list("app_figure_file", "pid", "figure"),
  "get p/<pid>/run/<attempt>/uncertainty" = list("app_run_uncertainty", "pid", "attempt"),
  "get p/<pid>/run/<attempt>/vpc-requests" = list("app_run_vpc_requests", "pid", "attempt"),
  "get p/<pid>/rev/<revision>/model" = list("app_revision_model", "pid", "revision"),
  "get data" = list("app_data_sources"),
  "post data" = list("app_data_upload", "name", "text"),
  "post data/start" = list("app_bind_start", "source", "kind"),
  "post data/guide" = list("app_bind_guide", "source", "kind", "text", "edit"),
  "post data/preview" = list("app_bind_preview", "source", "kind", "text"),
  "get data/result/<id>/<name>" = list("app_bind_result", "id", "name"),
  "post p/<pid>/bind" = list("app_bind", "pid", "source", "binding", "name", "kind"),
  "get p/<pid>/rev/<revision>/population" = list("app_population_start", "pid", "revision"),
  "get p/<pid>/view/<view>/population" = list("app_population_recorded", "pid", "view"),
  "post p/<pid>/population" = list("app_population", "pid", "revision", "request", "name", "resample"),
  "get p/<pid>/rev/<revision>/uncertainty-sources" = list("app_uncertainty_sources", "pid", "revision"),
  "get p/<pid>/rev/<revision>/run-options" = list("app_run_options", "pid", "revision"),
  "get p/<pid>/run/<attempt>/coordinates" = list("app_run_coordinates", "pid", "attempt"),
  "get documents" = list("app_document_catalog"),
  "post document/<key>/view" = list("app_document_view", "key", "at", "choose"),
  "post document/<key>/check" = list("app_document_check", "key", "text", "project", "revision", "source"),
  "get p/<pid>/designs" = list("app_designs", "pid"),
  "get p/<pid>/rev/<revision>/design" = list("app_design_start", "pid", "revision"),
  "post p/<pid>/design" = list("app_design", "pid", "revision", "view", "request", "name"),
  "get p/<pid>/jobs" = list("app_project_jobs", "pid"),
  "post p/<pid>/jobs/<job>/cancel" = list("app_project_job_cancel", "pid", "job"),
  "get p/<pid>/transform" = list("app_transform_help", "pid"),
  "post p/<pid>/transform" = list("app_transform", "pid", "revision", "operations", "note", "name"),
  "post p/<pid>/parent" = list("app_set_parent", "pid", "revision", "parent", "note"),
  "post p/<pid>/submit" = list("app_submit", "pid", "revision", "view", "command", "name", "args", "fit", "request", "uncertainty"),
  "get p/<pid>/run/<attempt>/sampling" = list("app_run_sampling", "pid", "attempt"),
  "post p/<pid>/transfer" = list("app_transfer", "pid", "attempt", "to", "name", "note", "allow_unconverged"),
  "post p/<pid>/compare" = list("app_compare", "pid", "reference", "candidates", "note", "name"),
  "post p/<pid>/decide" = list("app_decide", "pid", "comparison", "rationale", "select", "criteria", "name", "supersedes"),
  "get p/<pid>/themes" = list("app_themes", "pid"),
  "post p/<pid>/theme/start" = list("app_theme_start", "pid", "base"),
  "post p/<pid>/theme" = list("app_theme_add", "pid", "text", "name"),
  "get p/<pid>/figure/<figure>/settings" = list("app_figure_settings", "pid", "figure"),
  "post p/<pid>/figure-edit" = list("app_figure_edit", "pid", "figure", "values", "size", "theme", "scope", "options_scope"),
  "post p/<pid>/figure-preview" = list("app_figure_preview", "pid", "figure", "values", "size", "theme", "scope", "options_scope"),
  "post p/<pid>/figure-status" = list("app_figure_status", "pid", "figure", "to", "note"),
  "get figures" = list("app_fig_list"),
  "get figures/<id>/picture" = list("app_fig_picture", "id"),
  "post figures/send" = list("app_fig_send", "name", "text"),
  "post figures/open" = list("app_fig_open", "source"),
  "post figures/edit" = list("app_fig_edit", "figure"),
  "post figures/draw" = list("app_fig_draw", "figure"),
  "post figures/row" = list("app_fig_row", "figure"),
  "post figures/export" = list("app_fig_export", "figure"),
  "post figures/save" = list("app_fig_save", "figure"),
  "get jobs" = list("app_jobs"),
  "get jobs/<id>" = list("app_job_state", "id"),
  "post jobs/<id>/cancel" = list("app_job_cancel", "id"),
  "get shelf" = list("app_shelf"),
  "post p/<pid>/collect" = list("app_collect", "pid", "plotset", "shelf"),
  "post p/<pid>/draw" = list("app_draw", "pid", "template", "bindings", "name", "vpc_request", "theme", "coordinates")
)

test_that("every route of the workspace gives its function the parts of the request it names", {
  workspace <- app_workspace(withr::local_tempdir())
  namespace <- asNamespace("mantralite")
  called <- NULL
  # The arguments are kept under the names the function itself gives them.
  originals <- lapply(stats::setNames(nm = c(app_functions, "app_population", "app_design", "app_figure_edit",
    "app_figure_preview", "app_draw")), get, envir = namespace)
  record <- function(name) function(...) {
    given <- list(...)
    if (name == "app_job_start") {
      # A task: the function and the arguments the worker will call it with.
      expect_true(is.character(given[[2]]) && nzchar(given[[2]]))
      expect_identical(given$project, "the-project")
      name <- given[[3]]
      given <- c(list(workspace), given[[4]])
    }
    called <<- list(name = name, arguments = {
      call <- match.call(originals[[name]], as.call(c(list(as.name(name)), given)))
      values <- as.list(call)[-1]
      values[setdiff(names(values), "workspace")]
    })
    "answered"
  }
  local_replaced(c(
    lapply(stats::setNames(nm = app_functions), record),
    list(app_project = function(workspace, id) list(id = "the-project"), app_need_cli = function(what) invisible())
  ))
  routes <- Filter(function(route) route[[4]], app_routes(app_state(list()), workspace))
  names(routes) <- vapply(routes, function(route) paste(route[[1]], sub("^api/v1/", "", route[[2]])), "")
  expect_setequal(names(routes), names(route_calls))

  for (name in names(routes)) {
    expected <- route_calls[[name]]
    handler <- routes[[name]][[3]]
    parts <- unlist(expected[-1])
    path_parts <- regmatches(name, gregexpr("(?<=<)[a-z]+(?=>)", name, perl = TRUE))[[1]]
    # An id's colon arrives percent-encoded in a path.
    arguments <- stats::setNames(as.list(sprintf("%s%%3A1", path_parts)), path_parts)
    body <- stats::setNames(as.list(paste("the", setdiff(parts, path_parts))), setdiff(parts, path_parts))
    if ("allow_unconverged" %in% names(body)) body$allow_unconverged <- TRUE
    arguments$request <- list(query = list())
    arguments$response <- fake_response()
    if ("body" %in% names(formals(handler))) arguments$body <- body
    called <- NULL
    expect_identical(do.call(handler, arguments), "answered", info = name)
    expect_identical(called$name, expected[[1]], info = name)
    given <- called$arguments
    if (name == "get p/<pid>/figure/<figure>") {
      expect_identical(given$format, "svg")
      given$format <- NULL
    }
    given <- given[!vapply(given, is.null, TRUE)]
    # The ids that hold a colon are decoded: a figure's, a revision's, a view's and, but for the
    # sampling design, a run's.
    decoded <- path_parts %in% c("figure", "revision", "view", if (!grepl("sampling", name)) "attempt")
    wanted <- c(stats::setNames(as.list(paste0(path_parts, ifelse(decoded, ":1", "%3A1"), recycle0 = TRUE)), path_parts), body)
    # The arguments in order: a function may name one otherwise than the page does.
    expect_identical(unname(given), unname(wanted[parts]), info = name)
  }
})

# The API as the server builds it, and a request to it.
local_api <- function(inputs = list(), port = 5000L, workspace = app_workspace(), config = list(), env = parent.frame()) {
  skip_if_not_installed("plumber2")
  skip_if_not_installed("reqres")
  skip_if_not_installed("fiery")
  api <- suppressMessages(app_build_api(app_state(inputs), port, workspace = workspace, config = config))
  function(path, method = "get", body = NULL, headers = list(), host = paste0("127.0.0.1:", port)) {
    headers <- c(list(Host = host), headers)
    content <- ""
    if (!is.null(body)) {
      headers[["Content-Type"]] <- "application/json"
      content <- if (is.character(body)) body else as.character(jsonlite::toJSON(body, auto_unbox = TRUE))
    }
    answer <- suppressMessages(api$test_request(fiery::fake_request(paste0("http://", host, "/", path), method = method,
      headers = headers, content = content)))
    list(status = answer$status, headers = answer$headers,
      body = jsonlite::fromJSON(rawToChar(as.raw(if (is.raw(answer$body)) answer$body else charToRaw(answer$body))), simplifyVector = FALSE))
  }
}

test_that("a session's routes answer with the reports it opened", {
  ask <- local_api(app_inputs(NULL, NULL, NULL, NULL, tempdir()))
  expect_identical(ask("api/v1/health")$body, list(ok = TRUE))
  expect_true(ask("api/v1/status")$body$demo)
  expect_identical(ask("api/v1/model")$body$id, demo_state()$model$id)
  expect_length(ask("api/v1/parameters")$body$rows, 11L)
  fit <- read_json_file(extdata("simple.fit.json"))
  expect_equal(ask("api/v1/trace")$body$final_objective, fit$objective)
  expect_identical(ask("api/v1/diagnostics")$body$count, length(app_diagnostics_report(demo_state())$residuals))
  expect_identical(ask("api/v1/bundle")$body$command, "fit")
  expect_false(is.null(ask("api/v1/uncertainty")$body$qualification))
  expect_match(ask("api/v1/code")$body$code, "library(mantralite)", fixed = TRUE)
  file <- ask("api/v1/export/parameters?format=csv")$body
  expect_identical(file$filename, "parameters.csv")
  expect_identical(nrow(utils::read.csv(text = rawToChar(jsonlite::base64_dec(file$base64)))), 11L)
  refused <- ask("api/v1/export/parameters?format=pdf")
  expect_identical(refused$status, 400L)
  expect_match(refused$body$error, "csv or docx")
})

test_that("a session without a report says what it does not have", {
  ask <- local_api(list(model = extdata("simple.model.json")))
  absent <- c(parameters = "parameter estimates", trace = "fit trace", diagnostics = "diagnostics report",
    bundle = "run bundle", uncertainty = "uncertainty report")
  for (path in names(absent)) {
    answer <- ask(paste0("api/v1/", path))
    expect_identical(answer$status, 404L, info = path)
    expect_identical(answer$body$error, sprintf("This session has no %s.", absent[[path]]))
  }
  expect_identical(ask("api/v1/export/parameters")$status, 404L)
  expect_identical(ask("api/v1/bundle/verify", "post")$status, 404L)
})

test_that("a workspace's answers and refusals come in the envelope, uncached", {
  root <- withr::local_tempdir()
  writeLines(c("ID,TIME,DV", "1,0,1"), file.path(root, "study.csv"))
  ask <- local_api(workspace = app_workspace(root))
  answer <- ask("api/v1/data")
  expect_true(answer$body$ok)
  expect_match(jsonlite::toJSON(answer$body$data), "study.csv", fixed = TRUE)
  expect_identical(answer$headers[["cache-control"]], "no-store")
  expect_identical(answer$headers[["x-content-type-options"]], "nosniff")
  expect_identical(ask("api/v1/jobs")$body$data, list())
  expect_true(ask("api/v1/workspace/rescan", "post")$body$ok)

  refused <- ask("api/v1/p/nothing")
  expect_identical(refused$status, 404L)
  expect_identical(refused$body$error$code, "NO_PROJECT")
  expect_identical(ask("api/v1/jobs/job-none")$body$error$code, "NO_JOB")
  sent <- ask("api/v1/data", "post", list(name = "sent.csv", text = "ID,TIME\n1,0\n"))
  expect_true(sent$body$ok)
  # A body that is not an object has no fields; an error that is not a refusal is one still.
  expect_false(ask("api/v1/data", "post", "[1]")$body$ok)
  local_mocked_bindings(app_jobs = function(workspace) stop("the disk is gone"))
  broken <- ask("api/v1/jobs")
  expect_identical(broken$status, 500L)
  expect_identical(broken$body$error, list(code = "ERROR", message = "the disk is gone"))
})

test_that("a request for another host or from another site is not answered", {
  ask <- local_api()
  expect_identical(ask("api/v1/health", host = "evil.example:5000")$status, 403L)
  expect_identical(ask("api/v1/workspace/rescan", "post", headers = list(`Sec-Fetch-Site` = "cross-site"))$status, 403L)
  expect_identical(ask("api/v1/workspace/rescan", "post", headers = list(`Sec-Fetch-Site` = "same-origin"))$status, 200L)
  expect_identical(ask("api/v1/health", host = "localhost:5000")$status, 200L)
  behind <- local_api(config = list(base_path = "p/12", allowed_hosts = "proxy.example"))
  expect_identical(behind("p/12/api/v1/health", host = "proxy.example")$status, 200L)
  expect_identical(behind("api/v1/health", host = "proxy.example")$status, 200L)
})

test_that("the page may load only its own files", {
  headers <- app_page_headers()
  expect_match(headers[["Content-Security-Policy"]], "script-src 'self';", fixed = TRUE)
  expect_match(headers[["Content-Security-Policy"]], "object-src 'none'", fixed = TRUE)
  expect_false(app_host_allowed(NULL, 5000L))
  expect_false(app_host_allowed(NA_character_, 5000L, "*"))
})
