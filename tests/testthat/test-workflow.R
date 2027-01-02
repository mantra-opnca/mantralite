# The transport's proof (mantra-r issue #5): a model and data bound, simulated, fitted, the fit
# passed on, a bundle written and verified, through the installed executable.
test_that("bind, simulate, fit, uncertainty, bundle and verify run through the executable", {
  skip_without_cli()
  out <- withr::local_tempdir(pattern = "mantralite work \u00e9 ")
  model <- mantra_model(extdata("simple.model.json"))
  expect_s3_class(model, "mantra_model")
  events <- extdata("simple.events.json")

  first <- mantra_simulate(model, events, seed = 11, replicates = 2)
  second <- mantra_simulate(model, events, seed = 11, replicates = 2)
  expect_identical(attr(first, "json"), attr(second, "json"))

  bundle <- file.path(out, "bundle")
  fit <- mantra_fit(model, events, bundle = bundle)
  expect_s3_class(fit, c("mantra_fit", "mantra_result"))
  expect_true(fit$converged)
  expect_s3_class(attr(fit, "bundle"), "mantra_bundle_manifest")
  expect_identical(attr(fit, "argv")[[1]], "fit")
  # The report is the bytes the executable wrote for the same arguments.
  expect_identical(attr(fit, "json"), mantralite:::read_text(extdata("simple.fit.json")))

  # A result goes on to the next command as its exact bytes.
  uncertainty <- mantra_uncertainty(model, events, fit_result = fit)
  expect_identical(uncertainty$schema_version, "mantra.parameter-uncertainty-report/v1alpha1")
  expect_identical(attr(uncertainty, "json"), mantralite:::read_text(extdata("simple.uncertainty.json")))

  verified <- mantra_verify_bundle(bundle)
  expect_true(verified$valid)
})

test_that("a text command, a written file and a hard error keep the native package's shapes", {
  skip_without_cli()
  model <- extdata("simple.model.json")
  shown <- mantra_model_show(model)
  expect_s3_class(shown, "mantra_text")
  expect_match(shown, "simple-population-initial")

  written <- withr::local_tempfile(fileext = ".json")
  result <- mantra_inspect_model(model, output = written)
  expect_identical(attr(result, "json"), mantralite:::read_text(written))

  error <- expect_error(mantra_fit(file.path(tempdir(), "absent.json"), model), class = "mantra_error")
  expect_match(conditionMessage(error), "absent.json")
  expect_identical(error$command, "fit")

  help <- capture.output(text <- mantra_cli_help("units"))
  expect_match(text, "Usage: mantra([.]exe)? units")
})

test_that("a data frame and an edited result reach the executable as documents", {
  skip_without_cli()
  fit <- mantra_read_result(extdata("simple.fit.json"), "fit")
  expect_identical(mantralite:::result_json(fit), attr(fit, "json"))
  fit$iterations <- NULL
  expect_null(mantralite:::result_json(fit))
  units <- mantra_units("mg/L", "ug/mL")
  expect_true(units$commensurable)
})
