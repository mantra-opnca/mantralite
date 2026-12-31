revision <- function(id, hex, derivation, capture = "recorded", at = id, note = NULL) {
  list(revision_id = id, model = list(digest = list(hex = hex), model_id = "m", semantic_hash = hex),
    derivation = derivation, capture = capture, recorded_at = at, note = note)
}
by_label <- function(models) stats::setNames(models, vapply(models, function(model) model$label, ""))

test_that("revisions of the same bytes are one model, and none is lost", {
  listing <- list(revisions = list(
    revision("rev:1", "a", list(kind = "imported_from"), "unknown"),
    revision("rev:2", "a", list(kind = "imported_from"), "unknown"),
    revision("rev:3", "b", list(kind = "imported_from"), "unknown"),
    # A person's statement of where the third came from is a revision of the same bytes.
    revision("rev:4", "b", list(kind = "transformed_from", source = "rev:2"), "asserted")
  ))
  related <- mantralite:::app_models(listing, list(), list(`rev:1` = "first", `rev:3` = "second"))
  models <- by_label(related$models)
  expect_named(models, c("first", "second"))
  expect_setequal(unlist(lapply(models, function(model) model$revisions)), paste0("rev:", 1:4))
  expect_true(models$first$imported)
  expect_false(models$second$imported)
  expect_identical(models$second$parent, models$first$id)
  expect_identical(models$second$link$capture, "asserted")
})

test_that("a link says whether the structure, the values or only the estimates changed", {
  set <- list(kind = "set_initial", parameter = "CL", value = 2)
  covariate <- list(kind = "add_covariate_effect", covariate = "WT", individual_parameter = "CL")
  listing <- list(revisions = list(
    revision("rev:1", "a", list(kind = "created")),
    revision("rev:2", "b", list(kind = "transformed_from", source = "rev:1", operations = list(set))),
    revision("rev:3", "c", list(kind = "transformed_from", source = "rev:1", operations = list(set, covariate))),
    revision("rev:4", "d", list(kind = "initialized_from", base = "rev:1", attempt = "fit-1",
      transfer = list(parameters = list(CL = 1.5), kept_declared = list("V"), source_status = list(converged = TRUE)))),
    # Back to the first model's bytes: the same model again, not its own ancestor.
    revision("rev:5", "a", list(kind = "transformed_from", source = "rev:2", operations = list(set)))
  ))
  models <- by_label(mantralite:::app_models(listing, list(),
    list(`rev:1` = "base", `rev:2` = "start", `rev:3` = "wt", `rev:4` = "kept"))$models)
  expect_length(models, 4L)
  expect_null(models$base$parent)
  expect_identical(models$start$link$kind, "start")
  expect_identical(models$wt$link$kind, "structure")
  expect_identical(models$wt$link$changes, list("CL = 2", "WT on CL"))
  expect_identical(models$kept$link$kind, "estimates")
  expect_identical(models$kept$carried$attempt, "fit-1")
  expect_identical(models$kept$carried$parameters, list(list(id = "CL", value = 1.5)))
  for (model in models[-1]) expect_identical(model$parent, models$base$id)
})

test_that("a run is linked to the run that wrote what it read, and to none where none did", {
  made <- function(attempt, artifacts) list(attempt_id = attempt, command = "x", created_at = attempt,
    artifacts = lapply(names(artifacts), function(kind) list(kind = kind, digest = list(hex = artifacts[[kind]]))))
  analysis <- function(attempt, command, requests = NULL) list(analysis_id = paste0("an-", attempt), command = command,
    requests = lapply(requests, function(hex) list(digest = list(hex = hex))))
  analyses <- list(
    analysis("1", "fit"), analysis("2", "uncertainty", list(fit_result = "e1")),
    analysis("3", "simulate", list(fit = "e1", parameter_uncertainty_report = "u1")),
    analysis("4", "simulate", list(fit = "gone")), analysis("5", "search-covariates"), analysis("6", "simulate")
  )
  listing <- list(analyses = analyses,
    attempts = lapply(1:6, function(i) list(attempt_id = as.character(i), analysis_id = paste0("an-", i))),
    runs = list(made("1", list(fit_estimates = "e1")), made("2", list(parameter_uncertainty_report = "u1")),
      # A simulation keeps a copy of the report it read; it did not write it.
      made("3", list(parameter_uncertainty_report = "u1")), made("4", list()),
      made("5", list(fit_estimates = "e1")), made("6", list())))
  reads <- mantralite:::app_run_reads(listing)
  expect_identical(reads[["2"]]$attempt, "1")
  expect_identical(reads[["3"]]$attempt, "2")
  expect_identical(reads[["5"]]$attempt, "1")
  expect_null(reads[["1"]])
  expect_null(reads[["4"]])
  expect_null(reads[["6"]])
})

test_that("a project's models and links are what MANTRA recorded", {
  root <- fixture_store()
  workspace <- mantralite:::app_workspace(root)
  pid <- names(workspace$projects)[[1]]
  payload <- mantralite:::app_project_payload(workspace, pid)
  listing <- mantralite:::app_listing(workspace, workspace$projects[[pid]])
  models <- payload$tree$models
  expect_setequal(unlist(lapply(models, function(model) model$revisions)), mantralite:::app_ids(listing$revisions, "revision_id"))
  expect_setequal(unlist(lapply(models, function(model) model$runs)), mantralite:::app_ids(payload$runs, "attempt_id"))
  warm <- by_label(models)[["two-compartment-warm"]]
  recorded <- Filter(function(entry) identical(entry$revision_id, warm$id), listing$revisions)[[1]]$derivation
  expect_identical(warm$link$attempt, recorded$attempt)
  expect_identical(warm$parent, recorded$base)
  expect_identical(lapply(warm$carried$parameters, function(entry) entry$value), unname(recorded$transfer$parameters))
})

test_that("an operation is said in a few words, one of an unknown kind too", {
  text <- function(...) mantralite:::app_operation_text(list(...))
  expect_identical(text(kind = "set_covariance", row = "ETA_CL", column = "ETA_CL", value = 0.123456), "omega(ETA_CL) = 0.1235")
  expect_identical(text(kind = "set_covariance", row = "ETA_CL", column = "ETA_V", value = "x"), "omega(ETA_CL, ETA_V) = x")
  expect_identical(text(kind = "set_residual_error", endpoint = "CP"), "residual error of CP")
  expect_identical(text(kind = "json_patch"), "edited as a JSON patch")
  expect_identical(text(kind = "remove_effect", effect = list(id = "ETA_KA")), "remove effect ETA_KA")
  expect_identical(text(kind = "a_later_kind"), "a later kind")
  expect_identical(text(), "edit")
})
