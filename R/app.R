# mantra_app(): a local browser application for reading a model, a fit and a run bundle. The
# architecture is opnca's `opnca_app()`: a plumber2 API and static JavaScript, served by a
# background R process that a session object starts and stops. The packages it needs are
# suggested, not imported; R6 is imported because the session class is built when the package
# is installed.

app_packages <- c("plumber2", "httpuv", "reqres")

check_app_packages <- function(packages = app_packages) {
  missing <- Filter(function(package) !requireNamespace(package, quietly = TRUE), packages)
  if (length(missing)) {
    stop(
      "mantra_app() needs the package(s) ", paste(missing, collapse = ", "),
      ": install.packages(c(", paste0("\"", missing, "\"", collapse = ", "), "))",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

#' A running mantra_app() session
#'
#' The background server process of [mantra_app()], with its address.
#'
#' @examplesIf interactive()
#' session <- mantra_app(browse = FALSE)
#' session$is_alive()
#' session$url()
#' session$stop()
#' @importFrom R6 R6Class
#' @export
MantraAppSession <- R6::R6Class(
  "mantra_app_session",
  public = list(
    #' @description Create a session. Use [mantra_app()].
    #' @param process A live `processx::process`.
    #' @param host,port Where the server is bound.
    #' @return A new `MantraAppSession`.
    initialize = function(process, host, port) {
      private$process_ <- process
      private$host_ <- host
      private$port_ <- port
    },

    #' @description Is the server process running?
    #' @return `TRUE` or `FALSE`.
    is_alive = function() {
      private$process_$is_alive()
    },

    #' @description The session's address.
    #' @return A string.
    url = function() {
      paste0("http://", private$host_, ":", private$port_, "/")
    },

    #' @description Open the session in the RStudio or Positron Viewer when there is one, in
    #'   the system browser otherwise.
    #' @return The session, invisibly.
    browse = function() {
      if (!self$is_alive()) stop("this mantra_app() session is no longer running", call. = FALSE)
      viewer <- getOption("viewer")
      if (is.function(viewer)) viewer(self$url()) else utils::browseURL(self$url())
      invisible(self)
    },

    #' @description The server process's most recent output.
    #' @param n How many trailing lines.
    #' @return A character vector.
    logs = function(n = 100L) {
      # What has been written so far: reading to the end would wait for the server to stop.
      read <- function(reader) tryCatch(reader(), error = function(error) character())
      private$log_ <- c(
        private$log_,
        read(private$process_$read_output_lines), read(private$process_$read_error_lines)
      )
      utils::tail(private$log_, n)
    },

    #' @description Stop the server process.
    #' @return The session, invisibly.
    stop = function() {
      if (self$is_alive()) private$process_$kill_tree()
      invisible(self)
    },

    #' @description Print the session.
    #' @param ... Unused.
    #' @return The session, invisibly.
    print = function(...) {
      cat("<mantra_app_session>\n")
      cat("  url:  ", self$url(), "\n", sep = "")
      cat("  alive:", self$is_alive(), "\n")
      invisible(self)
    }
  ),
  private = list(process_ = NULL, host_ = NULL, port_ = NULL, log_ = character())
)

# A path argument of mantra_app(): a path, or the object that stands for one.
app_path <- function(value, name, directory = FALSE) {
  if (is.null(value)) return(NULL)
  if (inherits(value, "mantra_model")) value <- value$path
  if (inherits(value, "mantra_bundle_manifest")) value <- attr(value, "dir")
  if (!is.character(value) || length(value) != 1L || is.na(value)) {
    stop(sprintf("`%s` must be a path", name), call. = FALSE)
  }
  exists <- if (directory) dir.exists(value) else file.exists(value) && !dir.exists(value)
  if (!exists) {
    stop(sprintf("`%s` names `%s`, which is not %s", name, value,
      if (directory) "a directory" else "a file"), call. = FALSE)
  }
  normalizePath(value)
}

# What `path` names: a directory holding projects is the workspace, a run bundle's directory is
# a bundle, a file is a report. With nothing given at all, the working directory is the
# workspace when it holds a project.
app_open <- function(path, result = NULL, model = NULL, events = NULL, bundle = NULL) {
  opened <- list(workspace = NULL, result = result, bundle = bundle)
  if (is.null(path)) {
    nothing <- is.null(result) && is.null(model) && is.null(events) && is.null(bundle)
    if (nothing && length(app_find_projects(getwd(), max_depth = 2L))) {
      opened$workspace <- normalizePath(getwd())
    }
    return(opened)
  }
  if (inherits(path, "mantra_result") || inherits(path, "mantra_bundle_manifest")) {
    # The first argument was the result before it was the path.
    if (inherits(path, "mantra_result")) opened$result <- path else opened$bundle <- path
    return(opened)
  }
  if (!is.character(path) || length(path) != 1L || is.na(path) || !file.exists(path)) {
    stop("`path` must be a directory of MANTRA projects, a run bundle's directory or a report's file",
      call. = FALSE)
  }
  if (!dir.exists(path)) {
    opened$result <- path
  } else if (file.exists(file.path(path, "manifest.json")) && !file.exists(file.path(path, "project.json"))) {
    opened$bundle <- path
  } else {
    opened$workspace <- normalizePath(path)
  }
  opened
}

# What the server opens, as files: a result object is written as the JSON it was read from.
app_inputs <- function(result, model, events, bundle, scratch) {
  inputs <- list()
  if (!is.null(result)) {
    if (inherits(result, "mantra_result")) {
      text <- result_json(result)
      if (is.null(text)) {
        text <- jsonlite::toJSON(unclass(result), auto_unbox = TRUE, digits = NA, null = "null")
      }
      path <- file.path(scratch, "result.json")
      # As bytes: a text connection writes other line ends on Windows.
      writeBin(charToRaw(enc2utf8(paste0(text, "\n"))), path)
      inputs$result <- path
      inputs$result_command <- attr(result, "command")
      inputs$result_label <- sprintf("a mantra_%s() result", gsub("[- ]", "_", or_default(attr(result, "command"), "run")))
      manifest <- attr(result, "bundle")
      if (is.null(bundle) && !is.null(manifest)) bundle <- attr(manifest, "dir")
    } else {
      inputs$result <- app_path(result, "result")
      inputs$result_label <- inputs$result
    }
  }
  inputs$model <- app_path(model, "model")
  inputs$events <- app_path(events, "events")
  inputs$bundle <- app_path(bundle, "bundle", directory = TRUE)
  if (!length(inputs)) {
    # Nothing given: the fit bundled with the package.
    demo <- system.file("extdata", package = "mantralite")
    inputs <- list(
      bundle = file.path(demo, "bundle"),
      model = file.path(demo, "simple.model.json"),
      events = file.path(demo, "simple.events.json"),
      demo = TRUE
    )
  }
  inputs
}

#' Open MANTRA projects and results in a browser application
#'
#' Starts a local web application for a directory of MANTRA projects. For each project it shows
#' the models with their lineage, the runs, comparisons, decisions and figures, and a shelf of
#' plotsets that can be drawn on any run. A single report or run bundle opens too, with the model, the
#' parameter estimates and their uncertainty, the fit's trace, residual diagnostics and the
#' bundle's manifest. Values come from MANTRA's reports, shown with the `mantralite` calls that
#' read them.
#'
#' With no argument it opens the working directory when that is a MANTRA project (a
#' directory with a `project.json`), and otherwise the small fit shipped with the package.
#'
#' The application is served from this computer to this computer: the server binds to the
#' loopback interface only, answers only requests addressed to that loopback address or to a
#' host named in `allowed_hosts` (so a page open in another browser tab cannot reach it under
#' another name), and refuses a state-changing request a browser marks as coming from another
#' site. There is no access token, since the Viewer pane and a page behind a proxy could not keep one;
#' the two checks replace it. It is a personal viewer, not a service for several
#' users. The page names a project by an id the server issued, never by a path.
#'
#' Behind a reverse proxy (Posit Workbench, code-server) the host the proxy forwards is accepted
#' when `RS_SERVER_URL` or `VSCODE_PROXY_URI` names it; otherwise give `allowed_hosts`, or set
#' `MANTRALITE_APP_ALLOWED_HOSTS` (comma separated). `base_path` is the path the proxy exposes
#' the application under, when it forwards that path instead of stripping it.
#'
#' Reading a report needs no MANTRA command line. Reading a project, drawing figures,
#' inspecting a model and verifying a bundle run `mantra`; the application says when the
#' command line is not available (see [mantra_cli_info()]).
#'
#' The packages plumber2, httpuv and reqres must be installed.
#'
#' @param path A directory holding MANTRA projects (the workspace), a run bundle's directory,
#'   or a report's file. A `mantra_result` is taken as `result`.
#' @param result A fit, uncertainty, SIR or diagnostics result: a `mantra_result` or the path
#'   of its JSON report.
#' @param model A model package: a path or a `mantra_model`.
#' @param events An event document's path.
#' @param bundle A run bundle's directory. A `result` that wrote a bundle brings its own.
#' @param host The loopback host to bind: `"127.0.0.1"` or `"localhost"`.
#' @param port The port, or `0` for a free one.
#' @param browse Whether to open the application once it is ready.
#' @param base_path The path a reverse proxy serves the application under, such as
#'   `"/p/4c2a/"`; `NULL` for none.
#' @param allowed_hosts Hosts to answer beside the loopback address: `"host"`, `"host:port"`,
#'   or `"*"` for any.
#' @return A [MantraAppSession].
#' @examplesIf interactive()
#' session <- mantra_app()
#' session$url()
#' session$stop()
#'
#' fit <- mantra_read_result(
#'   system.file("extdata", "simple.fit.json", package = "mantralite"), "fit"
#' )
#' session <- mantra_app(fit)
#' session$stop()
#' @export
mantra_app <- function(path = NULL, result = NULL, model = NULL, events = NULL, bundle = NULL,
                       host = "127.0.0.1", port = 0L, browse = interactive(),
                       base_path = NULL, allowed_hosts = NULL) {
  check_app_packages()
  if (!identical(host, "127.0.0.1") && !identical(host, "localhost")) {
    stop("`host` must be \"127.0.0.1\" or \"localhost\": the application is local", call. = FALSE)
  }
  port <- as.integer(port)
  if (identical(port, 0L)) port <- app_free_port()
  if (app_port_open(host, port)) {
    stop(sprintf("port %d on %s is already in use", port, host), call. = FALSE)
  }
  scratch <- tempfile("mantralite-app-")
  dir.create(scratch)
  opened <- app_open(path, result, model, events, bundle)
  inputs <- if (is.null(opened$workspace) || !is.null(opened$result) || !is.null(opened$bundle) ||
    !is.null(model) || !is.null(events)) {
    app_inputs(opened$result, model, events, opened$bundle, scratch)
  } else {
    list()
  }
  inputs$workspace <- opened$workspace
  inputs$base_path <- app_base_path(base_path)
  inputs$allowed_hosts <- as.list(app_allowed_hosts(allowed_hosts))
  config <- file.path(scratch, "config.json")
  writeLines(jsonlite::toJSON(inputs, auto_unbox = TRUE, null = "null"), config)

  # The server is another R process: it finds the executable this session would.
  environment <- c(
    "current",
    MANTRALITE_APP_HOST = host, MANTRALITE_APP_PORT = as.character(port),
    MANTRALITE_APP_CONFIG = config
  )
  executable <- tryCatch(resolve_executable()$path, error = function(error) NULL)
  if (!is.null(executable)) environment <- c(environment, MANTRA_CLI = executable)

  process <- app_launch(environment)
  app_wait(host, port, process)
  session <- MantraAppSession$new(process = process, host = host, port = port)
  if (isTRUE(browse)) session$browse()
  session
}

app_port_open <- function(host, port) {
  connection <- tryCatch(
    suppressWarnings(socketConnection(host = host, port = port, timeout = 1, open = "r+")),
    error = function(error) NULL
  )
  if (is.null(connection)) return(FALSE)
  close(connection)
  TRUE
}

# Base R cannot ask the system for a free port, so candidates of the dynamic range are tried.
# `serverSocket()` listens on every address, which a program on 127.0.0.1 alone does not prevent.
app_free_port <- function(tries = 30L) {
  for (attempt in seq_len(tries)) {
    port <- sample(49152:65535, 1L)
    free <- tryCatch({
      close(serverSocket(port))
      TRUE
    }, error = function(error) FALSE)
    if (free && !app_port_open("127.0.0.1", port)) return(port)
  }
  stop("mantra_app() found no free port", call. = FALSE)
}

app_launch <- function(environment) {
  root <- find.package("mantralite")
  expression <- paste0(
    "if (requireNamespace('mantralite', quietly = TRUE)) { library(mantralite) } ",
    "else { pkgload::load_all(", quote_path(root), ", quiet = TRUE) }; ",
    "mantralite:::app_serve()"
  )
  processx::process$new(
    file.path(R.home("bin"), "Rscript"), c("--vanilla", "-e", expression),
    env = environment, stdout = "|", stderr = "|", cleanup = TRUE, cleanup_tree = TRUE
  )
}

app_wait <- function(host, port, process, timeout = 20) {
  deadline <- Sys.time() + timeout
  while (Sys.time() < deadline) {
    if (!process$is_alive()) {
      process$wait()
      stop("the mantra_app() server ended while starting:\n",
        tryCatch(process$read_all_error(), error = function(error) ""), call. = FALSE)
    }
    if (app_port_open(host, port)) return(invisible(TRUE))
    Sys.sleep(0.2)
  }
  process$kill_tree()
  stop(sprintf("the mantra_app() server was not ready within %d seconds", timeout), call. = FALSE)
}

# The server process's entry: read what to open, build the API, serve until stopped.
app_serve <- function() {
  host <- Sys.getenv("MANTRALITE_APP_HOST", "127.0.0.1")
  port <- as.integer(Sys.getenv("MANTRALITE_APP_PORT"))
  inputs <- jsonlite::fromJSON(read_text(Sys.getenv("MANTRALITE_APP_CONFIG")), simplifyVector = FALSE)
  workspace <- app_workspace(inputs$workspace)
  config <- list(base_path = inputs$base_path, allowed_hosts = unlist(inputs$allowed_hosts))
  inputs$workspace <- inputs$base_path <- inputs$allowed_hosts <- NULL
  api <- app_build_api(app_state(inputs), port, workspace = workspace, config = config)
  plumber2::api_run(api, host = host, port = port, block = TRUE, showcase = FALSE)
}
