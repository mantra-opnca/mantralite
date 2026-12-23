# The request checks of mantra_app(), as opnca's app makes them. The server binds to loopback
# only. A request is answered when its `Host` names that loopback address, or a host the launch
# allowed (a reverse proxy such as Posit Workbench or code-server forwards its own); a
# state-changing request a browser labels cross-site is refused. There is no token: the Viewer
# pane and a proxied page could not hold one, and the two checks cover what it would.

# A refusal a route raises: an HTTP status, a stable code for the page, and a sentence.
app_stop <- function(status, code, message) {
  stop(structure(
    class = c("mantra_app_refusal", "error", "condition"),
    list(message = message, call = NULL, status = as.integer(status), code = code)
  ))
}

app_error <- function(response, status, message, code = NULL) {
  response$status <- as.integer(status)
  if (is.null(code)) list(error = message) else list(ok = FALSE, error = list(code = code, message = message))
}

# The host of a URL an environment variable holds; `*` when the port is part of the host name
# (a sub-domain proxy), since the name is then not known before the port is.
app_url_host <- function(url) {
  host <- sub("/.*$", "", sub("^[A-Za-z][A-Za-z0-9+.-]*://", "", url))
  if (!nzchar(host) || grepl("[{}]", host)) "*" else host
}

# Hosts to accept beside loopback: the argument, then MANTRALITE_APP_ALLOWED_HOSTS (commas),
# then the host of the proxy this R session runs behind.
app_allowed_hosts <- function(allowed = NULL) {
  if (length(allowed)) return(as.character(allowed))
  declared <- Sys.getenv("MANTRALITE_APP_ALLOWED_HOSTS", "")
  if (nzchar(declared)) return(trimws(strsplit(declared, ",", fixed = TRUE)[[1]]))
  for (variable in c("VSCODE_PROXY_URI", "RS_SERVER_URL")) {
    url <- Sys.getenv(variable, "")
    if (nzchar(url)) return(app_url_host(url))
  }
  character()
}

app_host_allowed <- function(header, port, allowed = character()) {
  if (!is.character(header) || length(header) != 1L || is.na(header)) return(FALSE)
  if ("*" %in% allowed) return(TRUE)
  header %in% c(paste0("127.0.0.1:", port), paste0("localhost:", port), allowed, paste0(allowed, ":", port))
}

# What runs before every route.
app_guard <- function(request, response, port, allowed = character()) {
  if (!app_host_allowed(request$get_header("Host"), port, allowed)) {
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

# The page loads its own scripts, styles, fonts and images and nothing else. It may be framed:
# the RStudio and Positron Viewer panes show it in one.
app_page_headers <- function() {
  list(
    `Content-Security-Policy` = paste(
      "default-src 'self'; script-src 'self'; style-src 'self' 'unsafe-inline';",
      "img-src 'self' data: blob:; font-src 'self'; connect-src 'self'; object-src 'none'; base-uri 'self'"
    ),
    `X-Content-Type-Options` = "nosniff",
    `Referrer-Policy` = "no-referrer",
    # A page of an upgraded package is not shown with the scripts of the one before.
    `Cache-Control` = "no-cache"
  )
}

# A route with the checks before it and its refusals and errors as the API's envelope after.
# plumber2 passes a handler the arguments its formals name, so the wrapper keeps them.
app_guard_handler <- function(handler, port, allowed = character(), envelope = TRUE) {
  force(handler)
  force(port)
  force(allowed)
  force(envelope)
  inner <- names(formals(handler))
  arguments <- formals(handler)
  extra <- setdiff(c("request", "response"), inner)
  arguments <- c(arguments, stats::setNames(rep(list(quote(expr = )), length(extra)), extra))
  guarded <- function() {
    frame <- mget(c("request", "response"))
    response <- frame$response
    if (is.function(response$set_header)) {
      response$set_header("Cache-Control", "no-store")
      response$set_header("X-Content-Type-Options", "nosniff")
    }
    blocked <- app_guard(frame$request, response, port, allowed)
    if (!is.null(blocked)) return(blocked)
    call <- as.call(c(list(handler), stats::setNames(lapply(inner, as.name), inner)))
    here <- environment()
    tryCatch(
      {
        value <- eval(call, here)
        if (envelope) list(ok = TRUE, data = value) else value
      },
      mantra_app_refusal = function(refusal) {
        app_error(response, refusal$status, conditionMessage(refusal), refusal$code)
      },
      error = function(error) {
        app_error(response, 500L, conditionMessage(error), if (envelope) "ERROR")
      }
    )
  }
  formals(guarded) <- arguments
  guarded
}

# Where a reverse proxy exposes the app: "/" or "/a/prefix/".
app_base_path <- function(base_path = NULL) {
  if (is.null(base_path) || !nzchar(base_path)) return("/")
  if (!is.character(base_path) || length(base_path) != 1L || grepl("[\"<>[:space:]]", base_path)) {
    stop("`base_path` must be one path such as \"/p/1234/\"", call. = FALSE)
  }
  paste0("/", gsub("^/+|/+$", "", base_path), if (nzchar(gsub("/", "", base_path))) "/" else "")
}

# The static files as served: the shipped ones, or a copy whose page names the base path.
app_prepare_www <- function(www, base_path = "/") {
  if (identical(base_path, "/")) return(www)
  copy <- tempfile("mantralite-www-")
  dir.create(copy)
  file.copy(list.files(www, full.names = TRUE), copy, recursive = TRUE)
  index <- file.path(copy, "index.html")
  page <- readLines(index, warn = FALSE)
  head <- grep("<head>", page, fixed = TRUE)[1]
  page <- append(page, sprintf("  <base href=\"%s\" />", base_path), after = head)
  writeLines(page, index)
  copy
}
