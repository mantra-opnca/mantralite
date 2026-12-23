# The workspace routes of mantra_app(): the project walk and the request checks need no
# executable; reading a project is checked against MANTRA's own project fixture.

project_dir <- function(root, name, id = name) {
  dir <- file.path(root, name)
  dir.create(file.path(dir, "manifests", "revisions"), recursive = TRUE)
  writeLines(sprintf(
    '{"schema_version": "mantra.project/v1alpha1", "project_id": "%s", "name": "%s"}', id, name
  ), file.path(dir, "project.json"))
  writeLines('{"refs": {}}', file.path(dir, "refs.json"))
  dir
}

test_that("the projects under a directory are found, and a store's own directories are not entered", {
  root <- withr::local_tempdir()
  project_dir(root, "alpha")
  project_dir(file.path(root, "studies"), "beta")
  project_dir(file.path(root, "studies"), "beta-copy", id = "beta")
  # Not projects: an archive, a hidden directory, a store's objects, another tool's file.
  archive <- project_dir(root, "archived")
  writeLines("{}", file.path(archive, "archive.json"))
  project_dir(file.path(root, ".hidden"), "gamma")
  project_dir(file.path(root, "alpha", "objects"), "inner")
  dir.create(file.path(root, "other"))
  writeLines('{"name": "not mantra"}', file.path(root, "other", "project.json"))

  found <- mantralite:::app_find_projects(root)
  expect_identical(vapply(found, function(project) project$relative, ""),
    c("alpha", file.path("studies", "beta"), file.path("studies", "beta-copy")))
  expect_identical(vapply(found, function(project) project$id, ""), c("alpha", "beta", "beta-copy"))

  workspace <- mantralite:::app_workspace(root)
  payload <- mantralite:::app_workspace_payload(workspace)
  expect_length(payload$projects, 3L)
  expect_identical(payload$projects[[1]]$counts$revisions, 0L)
  expect_error(mantralite:::app_project(workspace, "../alpha"), class = "mantra_app_refusal")
  expect_error(mantralite:::app_project(workspace, root), class = "mantra_app_refusal")
})

test_that("a proxy's host is answered only when it was allowed", {
  allowed <- mantralite:::app_host_allowed
  expect_true(allowed("127.0.0.1:5000", 5000L))
  expect_false(allowed("workbench.example", 5000L))
  expect_true(allowed("workbench.example", 5000L, "workbench.example"))
  expect_true(allowed("workbench.example:5000", 5000L, "workbench.example"))
  expect_false(allowed("other.example", 5000L, "workbench.example"))
  expect_true(allowed("anything.example", 5000L, "*"))

  withr::local_envvar(MANTRALITE_APP_ALLOWED_HOSTS = NA, VSCODE_PROXY_URI = NA, RS_SERVER_URL = NA)
  expect_identical(mantralite:::app_allowed_hosts(), character())
  withr::local_envvar(RS_SERVER_URL = "https://workbench.example/s/abc/")
  expect_identical(mantralite:::app_allowed_hosts(), "workbench.example")
  withr::local_envvar(VSCODE_PROXY_URI = "https://{{port}}.code.example/")
  expect_identical(mantralite:::app_allowed_hosts(), "*")
  withr::local_envvar(MANTRALITE_APP_ALLOWED_HOSTS = "a.example, b.example:8443")
  expect_identical(mantralite:::app_allowed_hosts(), c("a.example", "b.example:8443"))
  expect_identical(mantralite:::app_allowed_hosts("given.example"), "given.example")
})

test_that("a base path is normalised and written into the page", {
  expect_identical(mantralite:::app_base_path(NULL), "/")
  expect_identical(mantralite:::app_base_path("p/1234"), "/p/1234/")
  expect_error(mantralite:::app_base_path("/a b/"), "base_path")
  www <- mantralite:::app_prepare_www(system.file("www", package = "mantralite"), "/p/1234/")
  expect_true(any(grepl('<base href="/p/1234/" />', readLines(file.path(www, "index.html")), fixed = TRUE)))
})

test_that("a guarded route answers in the envelope, and a refusal keeps its status and code", {
  request <- list(method = "GET", get_header = function(name) if (name == "Host") "127.0.0.1:5000")
  guard <- mantralite:::app_guard_handler
  expect_identical(guard(function(request, response, pid) list(pid = pid), 5000L)(request, fake_response(), "x"),
    list(ok = TRUE, data = list(pid = "x")))
  response <- fake_response()
  refused <- guard(function() mantralite:::app_stop(404L, "NO_PROJECT", "none"), 5000L)(request, response)
  expect_identical(refused, list(ok = FALSE, error = list(code = "NO_PROJECT", message = "none")))
  expect_identical(response$status, 404L)
  elsewhere <- list(method = "GET", get_header = function(name) if (name == "Host") "evil.example")
  response <- fake_response()
  expect_match(guard(function() stop("not reached"), 5000L)(elsewhere, response)$error, "loopback")
  expect_identical(response$status, 403L)
})

test_that("mantra_app()'s first argument is a workspace, a bundle or a report", {
  root <- withr::local_tempdir()
  project_dir(root, "alpha")
  expect_identical(mantralite:::app_open(root)$workspace, normalizePath(root))
  bundle <- extdata("bundle")
  expect_identical(mantralite:::app_open(bundle)$bundle, bundle)
  expect_identical(mantralite:::app_open(extdata("simple.fit.json"))$result, extdata("simple.fit.json"))
  expect_error(mantralite:::app_open(file.path(root, "absent")), "path")
  withr::local_dir(root)
  expect_identical(mantralite:::app_open(NULL)$workspace, normalizePath(root))
  expect_null(mantralite:::app_open(NULL, result = extdata("simple.fit.json"))$workspace)
})

test_that("a project's payload is what MANTRA's reports hold", {
  root <- fixture_store()
  workspace <- mantralite:::app_workspace(root)
  pid <- names(workspace$projects)[[1]]
  payload <- mantralite:::app_project_payload(workspace, pid)
  listing <- unclass(suppressWarnings(mantra_project_ls(workspace$projects[[pid]]$path, progress = FALSE)))
  expect_identical(payload$name, listing$project$name)
  expect_setequal(vapply(payload$models, function(model) model$id, ""),
    vapply(listing$revisions, function(revision) revision$revision_id, ""))
  # The recorded transform is an edge from its source, and the named revisions keep their names.
  transformed <- Filter(function(model) identical(model$relation, "transformed_from"), payload$models)[[1]]
  recorded <- Filter(function(revision) identical(revision$revision_id, transformed$id), listing$revisions)[[1]]
  expect_identical(transformed$parents[[1]], recorded$derivation$source)
  expect_true(any(vapply(payload$edges, function(edge) {
    identical(edge$to, transformed$id) && identical(edge$from, recorded$derivation$source)
  }, logical(1))))
  expect_identical(transformed$label, "two-compartment")
  table <- unclass(suppressWarnings(mantra_project_runs(workspace$projects[[pid]]$path, progress = FALSE)))$rows
  expect_identical(vapply(payload$runs, function(run) run$attempt_id, ""),
    vapply(table, function(row) row$attempt_id, ""))
  fits <- Filter(function(run) !is.null(run$objective), payload$runs)
  expect_identical(fits[[1]]$objective, Filter(function(row) !is.null(row$result), table)[[1]]$result$objective)
  expect_length(payload$decisions, length(listing$decisions))

  # A run's estimates are the artifact the store holds, read as any fit is.
  golden <- mantralite:::app_run_parameters(workspace, pid, "import-20261017-120000-0001")
  expect_true(length(golden$rows) > 0L)
  expect_identical(golden$objective, fits[[1]]$objective)
  expect_error(mantralite:::app_run_parameters(workspace, pid, "import-none"), class = "mantra_app_refusal")
  expect_error(mantralite:::app_figure_file(workspace, pid, "fig:none"), class = "mantra_app_refusal")
})

test_that("a starter plotset is drawn on a run, collected, and drawn on another without superseding", {
  root <- fixture_store()
  withr::local_envvar(R_USER_DATA_DIR = withr::local_tempdir())
  workspace <- mantralite:::app_workspace(root)
  pid <- names(workspace$projects)[[1]]
  project <- workspace$projects[[pid]]
  shelf <- mantralite:::app_shelf(workspace)
  expect_true("starter:fit-diagnostics" %in% vapply(shelf$items, function(item) item$id, ""))

  fits <- Filter(function(run) identical(run$command, "fit") && isTRUE(run$converged),
    mantralite:::app_project_payload(workspace, pid)$runs)
  skip_if(length(fits) < 2L, "the fixture has fewer than two converged fits")
  first <- mantralite:::app_draw(workspace, pid, "starter:fit-diagnostics", list(fit = fits[[1]]$attempt_id))
  written <- function(drawn) sum(vapply(drawn$report$plots, function(plot) identical(plot$outcome, "written"), logical(1)))
  expect_gt(written(first), 0L)

  collected <- mantralite:::app_collect(workspace, pid, first$plotset, "workspace")
  expect_true(file.exists(file.path(root, ".mantralite", "plotsets", paste0(sub("^workspace:", "", collected$id), ".json"))))
  second <- mantralite:::app_draw(workspace, pid, collected$id, list(fit = fits[[2]]$attempt_id))
  expect_false(identical(second$name, first$name))

  figures <- mantralite:::app_project_payload(workspace, pid)$figures
  by_plotset <- table(vapply(figures, function(figure) figure$plotset, ""))
  expect_true(all(c(first$name, second$name) %in% names(by_plotset)))
  expect_identical(by_plotset[[first$name]], written(first))
  # A figure the app serves is the file MANTRA exports.
  figure <- figures[[1]]
  served <- mantralite:::app_figure_file(workspace, pid, figure$id)
  direct <- withr::local_tempfile(fileext = ".svg")
  mantralite:::app_export_figure(figure$id, project$path, "svg", direct)
  expect_identical(readBin(file.path(workspace$files, sub("^files/", "", served$url)), "raw", 1e7),
    readBin(direct, "raw", 1e7))
  expect_error(mantralite:::app_draw(workspace, pid, collected$id, list(fit = "import-none")),
    class = "mantra_app_refusal")
})
