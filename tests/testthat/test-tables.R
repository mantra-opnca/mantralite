fit <- mantra_read_result(extdata("simple.fit.json"), "fit")

test_that("a fit's parameter table holds the report's own numbers", {
  table <- mantra_parameters(fit)
  expect_s3_class(table, c("mantra_parameters", "data.frame"))
  summaries <- fit$uncertainty$parameter_summaries
  expect_identical(table$parameter, vapply(summaries, function(s) s$descriptor$parameter, ""))
  expect_identical(table$estimate, vapply(summaries, function(s) s$natural$estimate, 0))
  expect_identical(table$se, vapply(summaries, function(s) s$natural$standard_deviation, 0))
  expect_identical(table$unit[[1]], "L/h")
  # MANTRA gives no relative standard error for a covariance, and none is made up.
  expect_true(all(is.na(table$rse_percent[table$kind == "omega_covariance"])))
  expect_identical(
    table$shrinkage_percent[table$parameter == "omega_variance[ETA_CL]"],
    fit$diagnostics$eta_shrinkage[[1]]$sd_shrinkage_percent
  )
  expect_identical(attr(table, "source"), "fit")
})

test_that("an uncertainty report and a fit without uncertainty are read too", {
  uncertainty <- mantra_read_result(extdata("simple.uncertainty.json"))
  table <- mantra_parameters(uncertainty)
  expect_identical(table$estimate, mantra_parameters(fit)$estimate)
  expect_true(all(is.na(table$unit)))

  bare <- fit
  bare$uncertainty <- NULL
  table <- mantra_parameters(bare)
  expect_identical(nrow(table), 11L)
  expect_true(all(is.na(table$se)))
  expect_setequal(table$estimate, mantra_parameters(fit)$estimate)

  expect_error(mantra_parameters(mantra_read_result(extdata("simple.model.json"))), "no parameter estimates")
  expect_error(mantra_parameters(1), "reads a MANTRA")
  expect_output(print(mantra_parameters(fit)), "rse_percent")
})

test_that("a result is formatted as a flextable, with the numbers rounded for display only", {
  skip_if_not_installed("flextable")
  table <- mantra_table(fit, labels = c(CL = "Clearance"), caption = "Parameters")
  expect_s3_class(table, "flextable")
  body <- table$body$dataset
  expect_identical(body$parameter[[1]], "Clearance")
  expect_identical(body$estimate[[1]], "4.03")
  expect_false("interval" %in% names(body))
  expect_true("shrinkage" %in% names(body))
  # Groups are together.
  expect_identical(rle(body$group)$lengths, c(3L, 2L, 3L, 3L))
  expect_s3_class(mantra_table(head(mtcars), digits = 2), "flextable")
  expect_error(mantra_table(1), "formats a MANTRA result")
})

test_that("numbers keep their significant digits", {
  format <- mantralite:::format_significant
  expect_identical(format(c(4.0267, 17.93, 0.025758, 120, NA, 0, 1234567, 0.00001234), 3),
    c("4.03", "17.9", "0.0258", "120", "", "0", "1.23e+06", "1.23e-05"))
})
