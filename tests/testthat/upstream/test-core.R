# Copied from mantra-r `tests/testthat/test-core.R` by tools/sync-upstream.R; do not edit. Change it in mantra-r
# and run `just sync`. `tools/UPSTREAM` names the commit.

root <- Sys.getenv("MANTRA_ROOT", unset = file.path("..", "..", ".."))
skip_if_not(file.exists(file.path(root, "fixtures", "one_compartment_oral.model.json")))
model <- file.path(root, "fixtures", "one_compartment_oral.model.json")
events <- file.path(root, "fixtures", "one_compartment_oral.events.json")

test_that("the C runtime's math symbols are libm's inside the loaded package (mantra#296)", {
  # The library defines exp, log, pow, hypot, ... over libm, so a dependency that calls them
  # through Rust's std (diffsol's step control, nalgebra's SVD) computes what MANTRA computes.
  # R has its own libm loaded first; on Linux only -Bsymbolic (configure) keeps the binding.
  expect_identical(mantralite:::rust_c_runtime_math_mismatches(), 0L)
})

test_that("model package and eta-zero simulation are available", {
  object <- mantra_model(model)
  expect_s3_class(object, "mantra_model")
  expect_match(object$semantic_hash, "^[0-9a-f]{64}$")
  simulated <- mantra_simulate(object, events)
  expect_s3_class(simulated, "mantra_simulate")
  expect_length(simulated, 12L)
  expect_identical(nrow(as.data.frame(simulated)), 12L)
})

test_that("population objective and information are typed", {
  object <- mantra_model(model)
  objective <- mantra_evaluate_population(object, events)
  expect_identical(objective$objective_name, "LaplaceContinuous")
  info <- mantra_information(object, events)
  expect_identical(info$kind, "individual_expected_fim_at_eta_zero")
  # Every information kind the CLI computes is reachable, not only the eta-zero one.
  hessian <- mantra_information(object, events, kind = "population_observed_hessian")
  expect_identical(hessian$kind, "population_observed_hessian")
})

test_that("uncertainty reports feed simulation through the CLI's own flag", {
  uncertainty_root <- file.path(root, "validation", "geometric_uncertainty")
  uncertainty_model <- file.path(uncertainty_root, "fixtures", "positive_initial.model.json")
  uncertainty_events <- file.path(uncertainty_root, "fixtures", "population.events.json")
  uncertainty_fit <- file.path(uncertainty_root, "reports", "positive_fit.json")
  skip_if_not(all(file.exists(c(uncertainty_model, uncertainty_events, uncertainty_fit))))

  report <- mantra_uncertainty(
    mantra_model(uncertainty_model), uncertainty_events,
    fit_result = uncertainty_fit
  )
  expect_identical(report$schema_version, "mantra.parameter-uncertainty-report/v1alpha1")
  expect_true(report$qualification$qualified)
  expect_identical(report$counts$requested, 0L)
  expect_null(report$qualification$d_ofv)

  # Issue #242: the simulation consumer reads the report the provider wrote.
  drawn <- mantra_uncertainty(
    uncertainty_model, uncertainty_events,
    fit_result = uncertainty_fit, draws = 20
  )
  simulation <- mantra_simulate(
    uncertainty_model, events,
    parameter_uncertainty_report = drawn, replicates = 20, seed = 20260901
  )
  expect_identical(
    simulation$schema_version,
    "mantra.simulation-report-with-parameter-uncertainty/v1alpha2"
  )
  expect_length(simulation$consumed_draws, 20L)
})

test_that("SIR returns candidate-level accounting and a resample simulation can consume", {
  uncertainty_root <- file.path(root, "validation", "geometric_uncertainty")
  uncertainty_model <- file.path(uncertainty_root, "fixtures", "positive_initial.model.json")
  uncertainty_events <- file.path(uncertainty_root, "fixtures", "population.events.json")
  uncertainty_fit <- file.path(uncertainty_root, "reports", "positive_fit.json")
  skip_if_not(all(file.exists(c(uncertainty_model, uncertainty_events, uncertainty_fit))))

  # A request written as an R list.
  request <- list(
    schema_version = "mantra.sir-request/v1alpha1",
    schedule = list(
      list(candidates = 60, resamples = 20),
      list(candidates = 60, resamples = 30)
    )
  )
  resample <- tempfile(fileext = ".json")
  on.exit(unlink(resample), add = TRUE)
  sir <- mantra_sir(
    mantra_model(uncertainty_model), uncertainty_events,
    fit_result = uncertainty_fit, request = request, uncertainty_output = resample
  )
  expect_identical(sir$schema_version, "mantra.sir-report/v1alpha1")
  expect_identical(sir$candidate_counts$requested, 120L)
  expect_identical(sir$uncertainty$request$provider, "sir")
  expect_length(sir$uncertainty$draws, 30L)

  simulation <- mantra_simulate(
    uncertainty_model, uncertainty_events,
    parameter_uncertainty_report = resample, replicates = 30, seed = 20260901,
    allow_unqualified_parameter_uncertainty = TRUE
  )
  expect_length(simulation$consumed_draws, 30L)
})

test_that("output traces read declared quantities at requested times", {
  request <- list(
    schema_version = "mantra.output-trace-request/v1alpha1",
    context = list(kind = "typical_for_subject"),
    schedule = list(kind = "times", values = list(2.0), event_side = "after"),
    row_quantities = list(list(
      id = "conc", source = list(kind = "endpoint_prediction", endpoint = "DV")
    ))
  )
  report <- mantra_outputs(model, events, request, threads = 2L)
  expect_identical(report$schema_version, "mantra.output-trace-report/v1alpha1")
  expect_identical(report$failed_rows, 0L)
  expect_identical(report$model_hash, mantra_model(model)$semantic_hash)
  single <- mantra_outputs(model, events, request, threads = 1L)
  expect_identical(report$rows, single$rows)

  # A fitted-mode context needs the evaluation, which is verified against model and events; the
  # evaluation result is passed back as the exact JSON it was read from.
  modes <- request
  modes$context <- list(kind = "conditional_modes", source = "population_evaluation")
  expect_error(mantra_outputs(model, events, modes), "conditional_modes", class = "mantra_error")
  fitted <- mantra_outputs(
    model, events, modes,
    evaluation = mantra_evaluate_population(model, events)
  )
  expect_identical(fitted$provenance$context, "conditional_modes")
})
