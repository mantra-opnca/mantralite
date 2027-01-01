# The application's API, built on the files shipped with the package. The routes are called as
# functions; one test starts the server itself.
test_that("with nothing given, the session opens the fit shipped with the package", {
  inputs <- mantralite:::app_inputs(NULL, NULL, NULL, NULL, tempdir())
  expect_true(inputs$demo)
  state <- mantralite:::app_state(inputs)
  expect_s3_class(state$result, "mantra_fit")
  expect_identical(state$model$id, "simple-population-initial")
  expect_identical(state$manifest$command, "fit")
})

test_that("a result object is opened as the bytes it was read from", {
  scratch <- withr::local_tempdir()
  fit <- mantra_read_result(extdata("simple.fit.json"), "fit")
  inputs <- mantralite:::app_inputs(fit, NULL, NULL, NULL, scratch)
  expect_identical(mantralite:::read_text(inputs$result), paste0(attr(fit, "json"), "\n"))
  expect_identical(inputs$result_command, "fit")
  state <- mantralite:::app_state(inputs)
  # The fit carries its fitted model, so a model is shown without a model file.
  expect_identical(state$model$id, "simple-population-initial")
  expect_null(state$manifest)
  expect_match(mantralite:::app_code(state)$code, "object given to mantra_app")

  expect_error(mantralite:::app_inputs("no such file.json", NULL, NULL, NULL, scratch), "not a file")
  expect_error(mantralite:::app_inputs(NULL, NULL, NULL, "no such dir", scratch), "not a directory")
})

test_that("each view's payload is what the reports hold", {
  state <- demo_state()
  parameters <- mantralite:::app_parameters_payload(state)
  expect_length(parameters$rows, 11L)
  expect_identical(parameters$rows[[1]]$estimate, state$result$uncertainty$parameter_summaries[[1]]$natural$estimate)
  expect_null(parameters$rows[[1]]$lower)
  expect_true(parameters$converged)

  trace <- mantralite:::app_trace(state)
  expect_identical(length(trace$objective), length(state$result$iterations))

  diagnostics <- mantralite:::app_diagnostics(state)
  expect_identical(diagnostics$count, 64L)
  expect_true(all(c("observation", "pred", "ipred", "cwres") %in% names(diagnostics$residuals)))
  expect_false("npde" %in% names(diagnostics$residuals))

  bundle <- mantralite:::app_bundle(state)
  expect_identical(bundle$command, "fit")
  expect_true(all(nchar(vapply(bundle$artifacts, function(a) a$sha256, "")) == 64L))

  code <- mantralite:::app_code(state)$code
  expect_match(code, "mantra_parameters(result)", fixed = TRUE)
  expect_match(code, "mantra fit simple.model.json", fixed = TRUE)
  expect_silent(parse(text = code))
})

test_that("the parameter table is exported as CSV and as a Word table", {
  state <- demo_state()
  csv <- mantralite:::app_export(state, fake_response(), "csv", 3)
  table <- utils::read.csv(text = rawToChar(jsonlite::base64_dec(csv$base64)))
  expect_identical(table$parameter, mantra_parameters(state$result)$parameter)
  expect_equal(table$estimate, mantra_parameters(state$result)$estimate)
  response <- fake_response()
  expect_match(mantralite:::app_export(state, response, "pdf", 3)$error, "csv or docx")
  expect_identical(response$status, 400L)
  skip_if_not_installed("flextable")
  skip_if_not_installed("officer")
  docx <- mantralite:::app_export(state, fake_response(), "docx", "4")
  expect_identical(docx$filename, "parameters.docx")
  expect_identical(jsonlite::base64_dec(docx$base64)[1:2], charToRaw("PK"))
})

test_that("a request is answered only at the loopback address, and not across sites", {
  request <- function(host, method = "GET", site = NULL) {
    list(method = method, get_header = function(name) switch(name, Host = host, `Sec-Fetch-Site` = site))
  }
  guard <- mantralite:::app_guard
  expect_null(guard(request("127.0.0.1:5000"), fake_response(), 5000L))
  expect_null(guard(request("localhost:5000", "POST", "same-origin"), fake_response(), 5000L))
  response <- fake_response()
  expect_match(guard(request("evil.example:5000"), response, 5000L)$error, "loopback")
  expect_identical(response$status, 403L)
  expect_match(guard(request("127.0.0.1:5001"), fake_response(), 5000L)$error, "loopback")
  expect_match(guard(request("127.0.0.1:5000", "POST", "cross-site"), fake_response(), 5000L)$error, "Cross-site")
})

test_that("without the command line, reports are read and verification says what it needs", {
  withr::local_envvar(MANTRA_CLI = NA, PATH = tempdir())
  withr::local_options(mantralite.executable = NULL)
  state <- demo_state()
  status <- mantralite:::app_status(state)
  expect_false(status$cli$available)
  expect_true(status$has$parameters && status$has$bundle && status$has$diagnostics)
  expect_null(mantralite:::app_model(state)$inspection)
  response <- fake_response()
  expect_match(mantralite:::app_verify(state, response)$error, "needs the MANTRA command line")
  expect_identical(response$status, 409L)
})

test_that("mantra_app() refuses a host that is not loopback", {
  skip_if_not_installed("plumber2")
  expect_error(mantra_app(host = "0.0.0.0", browse = FALSE), "local")
})

test_that("the server starts, answers and stops", {
  skip_on_cran()
  skip_if_not_installed("plumber2")
  skip_if_not_installed("httpuv")
  skip_if_not_installed("reqres")
  session <- mantra_app(browse = FALSE)
  on.exit(session$stop(), add = TRUE)
  expect_true(session$is_alive())
  get <- function(path) {
    connection <- url(paste0(session$url(), path))
    on.exit(close(connection))
    paste(readLines(connection, warn = FALSE), collapse = "\n")
  }
  expect_identical(jsonlite::fromJSON(get("api/v1/health"))$ok, TRUE)
  status <- jsonlite::fromJSON(get("api/v1/status"))
  expect_true(status$demo)
  expect_match(get("index.html"), "<title>mantralite</title>", fixed = TRUE)
  expect_length(jsonlite::fromJSON(get("api/v1/parameters"), simplifyVector = FALSE)$rows, 11L)
  expect_output(print(session), "mantra_app_session")
  expect_type(session$logs(), "character")
  session$stop()
  Sys.sleep(0.5)
  expect_false(session$is_alive())
})

test_that("the page gets a symbol for each parameter that has one, and the Word table follows its switch", {
  state <- demo_state()
  symbols <- mantralite:::app_parameters_payload(state)$symbols
  expect_identical(symbols[["omega_variance[ETA_CL]"]], list(base = "\u03c9\u00b2", sub = "CL"))
  expect_identical(symbols[["SIGMA_PROP"]]$sub, "prop")
  expect_null(symbols[["CL"]])
  expect_identical(mantralite:::app_uncertainty(state)$symbols, symbols)
  expect_identical(mantralite:::app_model(state)$symbols[["omega(ETA_V,ETA_CL)"]], list(base = "\u03c9", sub = "V,CL"))
  expect_identical(mantralite:::app_model(state)$symbols[["omega(ETA_CL,ETA_V)"]]$sub, "CL,V")
  # Nothing to write is an object still, not an array.
  expect_identical(as.character(jsonlite::toJSON(mantralite:::app_symbols("CL"))), "{}")

  skip_if_not_installed("flextable")
  skip_if_not_installed("officer")
  words <- function(symbols) {
    path <- withr::local_tempfile(fileext = ".docx")
    file <- mantralite:::app_export(state, fake_response(), "docx", 3, symbols = symbols)
    writeBin(jsonlite::base64_dec(file$base64), path)
    officer::docx_summary(officer::read_docx(path))$text
  }
  expect_true("\u03c9\u00b2CL" %in% words(TRUE))
  expect_true("ETA_CL" %in% words(FALSE))
})

test_that("a between-occasion variance reaches the page with its kind and its symbol", {
  state <- demo_state()
  state$result$uncertainty <- NULL
  state$result$model$random_effects[[2]] <- list(id = "IOV", effects = list("KAPPA_CL"), covariance = list(list(0.02)),
    level = list(occasion = list(trigger = list(kind = "dose"))))
  payload <- mantralite:::app_parameters_payload(state)
  expect_true("pi_variance" %in% vapply(payload$rows, function(row) row$kind, ""))
  expect_identical(payload$symbols[["pi_variance[KAPPA_CL]"]]$base, "\u03c0\u00b2")
})

test_that("a comparison shows a symbol only where every run agrees on it", {
  model <- mantra_read_result(extdata("simple.fit.json"), "fit")$model
  other <- model
  other$endpoints[[1]]$likelihood <- list(kind = "power_normal", sigma_prop = "SIGMA_PROP", power = "SIGMA_ADD")
  result <- function(attempt) list(attempt_id = attempt, parameters = lapply(c("SIGMA_ADD", "SIGMA_PROP", "omega_variance[ETA_CL]"), function(id) list(id = id)))
  comparison <- list(results = list(result("a"), result("b")))
  symbols <- mantralite:::app_comparison_symbols(comparison, function(attempt) if (attempt == "a") model else other)
  expect_setequal(names(symbols), c("SIGMA_PROP", "omega_variance[ETA_CL]"))
  expect_length(mantralite:::app_comparison_symbols(comparison, function(attempt) NULL), 0L)
})

test_that("the app uses a supplied model for a standalone report and its exports", {
  state <- app_state(app_inputs(extdata("simple.uncertainty.json"), extdata("simple.model.json"),
    NULL, NULL, withr::local_tempdir()))
  payload <- app_parameters_payload(state)
  expect_identical(payload$rows[[1]]$unit, "L/h")
  expect_identical(payload$symbols[["SIGMA_ADD"]]$sub, "add")
  expect_identical(payload$symbols, app_uncertainty(state)$symbols)
  expect_match(app_code(state)$code, "mantra_parameters(result, model = model)", fixed = TRUE)
  csv <- app_export(state, fake_response(), "csv", 3)
  expect_identical(utils::read.csv(text = rawToChar(jsonlite::base64_dec(csv$base64)))$unit[1], "L/h")
  state$result <- structure(list(status = "ok"), class = "mantra_result")
  expect_null(app_parameters_payload(state))
})
