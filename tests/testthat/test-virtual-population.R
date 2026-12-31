# A virtual population report as a table, which is mantra-r's code (R/virtual_population.R).

test_that("each covariate has a row for all subjects and for each arm, a level a row of its own", {
  summary <- function(mean, values = 4) list(type = "continuous", values = values, missing = 0, mean = mean, sd = 1)
  counts <- function(f, m) list(type = "categorical", values = f + m, missing = 1, counts = list(F = f, M = m))
  report <- list(schema_version = "mantra.virtual-population-report/v1alpha1", arms = list(list(id = "daily"), list(id = "weekly")),
    covariates = list(
      list(id = "WT", source = "normal", summary = summary(70, 8), by_arm = list(summary(68), summary(72))),
      list(id = "SEX", source = "categorical", summary = counts(5, 3), by_arm = list(counts(2, 2), counts(3, 1)))
    ))
  path <- withr::local_tempfile(fileext = ".json")
  writeLines(jsonlite::toJSON(report, auto_unbox = TRUE), path)
  table <- mantra_population_covariates(path)
  expect_identical(table, mantra_population_covariates(mantra_read_result(path)))
  expect_identical(table$covariate, rep(c("WT", "SEX"), c(3L, 6L)))
  expect_identical(table$arm, c(NA, "daily", "weekly", rep(c(NA, "daily", "weekly"), each = 2L)))
  expect_identical(table$mean[1:3], c(70, 68, 72))
  expect_identical(table$count[4:9], c(5L, 3L, 2L, 2L, 3L, 1L))
  expect_true(all(is.na(table$mean[4:9])) && all(is.na(table$p05)))
  expect_error(mantra_population_covariates(list(schema_version = "other")), "virtual-population-report")
})
