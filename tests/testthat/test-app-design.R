# Dose decisions (`mantra design`) and sampling designs (`design-sampling` runs).

decision_report <- function() {
  candidate <- function(index, low, high, cost, feasible = TRUE) {
    list(index = index, assignment = list(dose = list(low, high)), status = "evaluated", cost = cost, feasible = feasible,
      criteria = list(list(id = "auc", role = "objective", value = cost,
        denominators = list(requested = 10L, evaluated = 10L, failed = 0L))))
  }
  list(
    model_id = "m",
    request = list(decisions = list(list(id = "dose", kind = "event_amount", unit = "mg",
      domain = list(kind = "discrete", values = list(50, 100)),
      bands = list(covariate = "WT", cutpoints = list(70))))),
    provenance = list(strategy = "enumerate", parameter_treatment = "conditional_point_estimate",
      candidates_attempted = 4L, candidates_failed = 0L, note = "evidence"),
    candidates = list(candidate(0L, 50, 50, 0.4), candidate(1L, 50, 100, 0.1), candidate(2L, 100, 50, 0.6),
      candidate(3L, 100, 100, 0.3, feasible = FALSE)),
    selection = list(status = "selected", selected = 1L, rule = "lowest cost")
  )
}

test_that("a decision report is summarised by band, with what each other value cost", {
  summary <- app_design_summary(decision_report())
  expect_identical(summary$status, "selected")
  expect_equal(summary$cost, 0.1)
  bands <- summary$decisions[[1]]$bands
  expect_identical(vapply(bands, function(band) band$label, ""), c("WT < 70", "WT \u2265 70"))
  expect_equal(vapply(bands, function(band) band$value, 0), c(50, 100))
  # The other values of a band, with the rest of the assignment as chosen.
  expect_equal(vapply(bands[[1]]$alternatives, function(other) other$cost, 0), c(0.1, 0.3))
  expect_equal(vapply(bands[[2]]$alternatives, function(other) other$cost, 0), c(0.4, 0.1))
  expect_false(bands[[1]]$alternatives[[2]]$feasible)
  expect_identical(summary$criteria[[1]]$evaluated, 10L)
})

test_that("a decision with no bands is one choice for everyone", {
  expect_identical(app_band_labels(NULL), "everyone")
  expect_identical(app_band_labels(list(covariate = "WT", cutpoints = list(55, 70))),
    c("WT < 55", "WT 55 to 70", "WT \u2265 70"))
  request <- jsonlite::fromJSON(app_design_request_default("CP"), simplifyVector = FALSE)
  expect_identical(request$schema_version, "mantra.decision-request/v1alpha1")
  expect_identical(request$criteria[[1]]$statistic$metric$target$endpoint, "CP")
})

design_fixture <- function() {
  skip_on_cran()
  skip_without_cli()
  root <- Sys.getenv("MANTRA_ROOT", path.expand("~/mantra"))
  fixtures <- file.path(root, "validation", "design_criteria")
  testthat::skip_if_not(dir.exists(fixtures), "needs MANTRA's design fixtures (MANTRA_ROOT)")
  workspace <- withr::local_tempdir(.local_envir = parent.frame())
  project <- file.path(workspace, "design")
  mantra_project_init(project, name = "design", progress = FALSE)
  mantra_project_add_model(file.path(fixtures, "fixtures", "oral_combined.model.json"), project, name = "oral", progress = FALSE)
  mantra_project_add_data(file.path(fixtures, "fixtures", "oral_four.events.json"), project, name = "four", progress = FALSE)
  list(workspace = app_workspace(workspace), fixtures = fixtures)
}

test_that("a dose is chosen for a model on a data view and kept with the workspace", {
  fixture <- design_fixture()
  workspace <- fixture$workspace
  pid <- workspace$projects[[1]]$id
  payload <- app_project_payload(workspace, pid)
  revision <- payload$models[[1]]$id
  view <- payload$views[[1]]$id
  expect_identical(payload$views[[1]]$subjects, 1L)
  start <- app_design_start(workspace, pid, revision)
  expect_null(start$from)
  expect_error(app_design(workspace, pid, revision, view, "{not json", "bad"), class = "mantra_app_refusal")
  expect_error(app_design(workspace, pid, revision, "view:none", start$request, "bad"), class = "mantra_app_refusal")
  made <- app_design(workspace, pid, revision, view, start$request, "first-dose")
  expect_identical(made$summary$status, "selected")
  expect_true(made$summary$decisions[[1]]$bands[[1]]$value %in% c(50, 100, 150, 200))
  expect_match(made$code, "mantra_design(", fixed = TRUE)
  expect_error(app_design(workspace, pid, revision, view, start$request, "first-dose"), class = "mantra_app_refusal")
  kept <- app_designs(workspace, pid, revision)$designs
  expect_length(kept, 1L)
  expect_identical(kept[[1]]$name, "first-dose")
  expect_length(app_designs(workspace, pid, "rev:other")$designs, 0L)
  # The next decision on this model starts from the request of the last.
  expect_identical(app_design_start(workspace, pid, revision)$from, "first-dose")
  # Nothing is written into the MANTRA project.
  expect_false(dir.exists(file.path(workspace$projects[[1]]$path, ".mantralite")))
})

test_that("a sampling design is a run submitted with its request, and its report is summarised", {
  fixture <- design_fixture()
  workspace <- fixture$workspace
  pid <- workspace$projects[[1]]$id
  payload <- app_project_payload(workspace, pid)
  request <- paste(readLines(file.path(fixture$fixtures, "requests", "d_full_natural.design-request.json")), collapse = "\n")
  expect_error(app_submit(workspace, pid, payload$models[[1]]$id, payload$views[[1]]$id, "design-sampling", "bad", request = "{"),
    class = "mantra_app_refusal")
  done <- app_submit(workspace, pid, payload$models[[1]]$id, payload$views[[1]]$id, "design-sampling", "d-optimal", request = request)
  expect_match(done$code, "request=request.json", fixed = TRUE)
  attempt <- done$receipt$attempt_id
  for (wait in seq_len(100)) {
    if (!length(Filter(function(job) job$state %in% c("queued", "running"), app_project_jobs(workspace, pid)$jobs))) break
    Sys.sleep(0.2)
  }
  design <- app_run_sampling(workspace, pid, attempt)
  expect_identical(design$criterion, "d_optimality")
  samples <- design$groups[[1]]$samples
  expect_equal(vapply(samples, function(sample) sample$baseline, 0), c(0.5, 2, 6, 12))
  expect_true(design$selected$value >= design$baseline$value)
  expect_lte(design$efficiency, 1)
  expect_identical(jsonlite::fromJSON(design$request_text)$schema_version, "mantra.experimental-design-request/v1alpha2")
})
