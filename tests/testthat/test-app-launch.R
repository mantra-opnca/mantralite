# mantra_app() up to the server process and that process's entry, without starting one.

fake_process <- function(alive = TRUE, said = character()) {
  state <- new.env()
  state$alive <- alive
  state$killed <- FALSE
  list(state = state, is_alive = function() state$alive, wait = function(...) NULL,
    kill_tree = function() { state$alive <- FALSE; state$killed <- TRUE },
    read_all_error = function() said, read_output_lines = function() said, read_error_lines = function() stop("closed"))
}

test_that("mantra_app() hands the server what to open, and opens the browser when asked", {
  environment <- NULL
  local_mocked_bindings(check_app_packages = function(...) TRUE, app_wait = function(...) TRUE,
    app_port_open = function(...) FALSE, app_launch = function(environment_) { environment <<- environment_; fake_process() })
  config <- function() read_json_file(environment[["MANTRALITE_APP_CONFIG"]])
  opened <- NULL
  withr::local_options(viewer = function(url) opened <<- url)

  session <- mantra_app(result = extdata("simple.fit.json"), port = 5123, browse = TRUE, base_path = "p/1", allowed_hosts = "proxy")
  expect_identical(opened, "http://127.0.0.1:5123/")
  expect_identical(environment[["MANTRALITE_APP_PORT"]], "5123")
  expect_identical(config()$result, normalizePath(extdata("simple.fit.json")))
  expect_identical(config()$base_path, "/p/1/")
  expect_identical(config()$allowed_hosts, list("proxy"))

  # A workspace opens with no report, and a result beside it is kept.
  root <- withr::local_tempdir()
  mantra_app(root, browse = FALSE)
  expect_identical(config()$workspace, normalizePath(root))
  expect_null(config()$bundle)
  mantra_app(root, model = extdata("simple.model.json"), browse = FALSE)
  expect_identical(config()$model, normalizePath(extdata("simple.model.json")))

  local_mocked_bindings(app_port_open = function(...) TRUE)
  expect_error(mantra_app(port = 5123, browse = FALSE), "port 5123 on 127.0.0.1 is already in use")
})

test_that("a session says what it is and does, and does not open once it ended", {
  process <- fake_process(said = c("one", "two"))
  session <- MantraAppSession$new(process, "127.0.0.1", 5000L)
  expect_output(print(session), "url:  http://127.0.0.1:5000/", fixed = TRUE)
  expect_identical(session$logs(1), "two")
  opened <- NULL
  withr::local_options(viewer = NULL, browser = function(url) opened <<- url)
  session$browse()
  expect_identical(opened, session$url())
  session$stop()
  expect_true(process$state$killed)
  expect_error(session$browse(), "no longer running")
})

test_that("a server that ends or never answers is an error with what it said", {
  local_mocked_bindings(app_port_open = function(...) FALSE)
  expect_error(app_wait("127.0.0.1", 1L, fake_process(FALSE, "no such package")), "ended while starting:\nno such package")
  process <- fake_process()
  expect_error(app_wait("127.0.0.1", 1L, process, timeout = 0), "not ready within 0 seconds")
  expect_true(process$state$killed)
  expect_error(app_free_port(0L), "no free port")
  expect_error(check_app_packages(c("stats", "noSuchPackage")), "needs the package(s) noSuchPackage: install.packages(c(\"noSuchPackage\"))", fixed = TRUE)
})

test_that("the server process serves what its environment names", {
  skip_if_not_installed("plumber2")
  config <- withr::local_tempfile(fileext = ".json")
  writeLines(jsonlite::toJSON(list(result = extdata("simple.fit.json"), base_path = "/", allowed_hosts = list("proxy")), auto_unbox = TRUE), config)
  withr::local_envvar(MANTRALITE_APP_HOST = "localhost", MANTRALITE_APP_PORT = "5321", MANTRALITE_APP_CONFIG = config)
  built <- served <- NULL
  local_mocked_bindings(app_build_api = function(state, port, workspace, config) {
    built <<- list(state = state, config = config)
    "the api"
  })
  local_mocked_bindings(api_run = function(api, host, port, ...) served <<- list(api, host, port), .package = "plumber2")
  app_serve()
  expect_identical(served, list("the api", "localhost", 5321L))
  expect_identical(built$state$result_path, extdata("simple.fit.json"))
  expect_identical(built$config, list(base_path = "/", allowed_hosts = "proxy"))
})

test_that("what mantra_app() is given is a path or the object that stands for one", {
  model <- extdata("simple.model.json")
  expect_identical(app_path(structure(list(path = model), class = "mantra_model"), "model"), normalizePath(model))
  bundle <- structure(list(), class = "mantra_bundle_manifest", dir = extdata("bundle"))
  expect_identical(app_path(bundle, "bundle", directory = TRUE), normalizePath(extdata("bundle")))
  expect_error(app_path(1, "model"), "`model` must be a path")
  expect_error(app_path("absent.json", "model"), "not a file")
  expect_error(app_path(model, "bundle", directory = TRUE), "not a directory")
  expect_identical(app_open(bundle)$bundle, bundle)
  fit <- mantra_read_result(extdata("simple.fit.json"), "fit")
  expect_identical(app_open(fit)$result, fit)
  # A result brings the bundle it wrote, and one edited since is written as it is now.
  attr(fit, "bundle") <- bundle
  fit$converged <- FALSE
  inputs <- app_inputs(fit, NULL, NULL, NULL, withr::local_tempdir())
  expect_identical(inputs$bundle, normalizePath(extdata("bundle")))
  expect_false(read_json_file(inputs$result)$converged)
  expect_identical(app_base_path("/"), "/")
  expect_error(app_base_path("a b"), "must be one path")
})

test_that("a path given to another R process is read back as it is", {
  path <- file.path(withr::local_tempdir(), "it's a \"d\u00e9p\u00f4t\"")
  if (.Platform$OS.type == "windows") path <- file.path(dirname(path), "it's a d\u00e9p\u00f4t")
  dir.create(path)
  quoted <- quote_path(path)
  expect_no_match(quoted, "\\\\[A-Za-z]")
  expect_identical(normalizePath(eval(parse(text = quoted))), normalizePath(path))
})

test_that("a task's worker is an R process that writes its value", {
  skip_on_cran()
  # The worker loads the installed package.
  skip_if(!nzchar(system.file("Meta", package = "mantralite")), "the package is not installed")
  workspace <- app_workspace(withr::local_tempdir())
  task <- app_job_start(workspace, "Listing", "app_workspace_payload", list(FALSE))
  deadline <- Sys.time() + 60
  while (identical(task$state, "running") && Sys.time() < deadline) {
    Sys.sleep(0.1)
    task <- app_job_state(workspace, task$id)
  }
  expect_identical(task$state, "done")
  expect_identical(task$result$root, workspace$root)
})
