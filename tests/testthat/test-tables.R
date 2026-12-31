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

test_that("an interval is the outermost quantiles of the report's draws, and is named in the table", {
  summary <- function(id, estimate) list(descriptor = list(parameter = id, kind = "structural"), relative_standard_error_percent = 5,
    natural = list(estimate = estimate, standard_deviation = 0.1, quantiles = list(
      list(probability = 0.5, value = estimate), list(probability = 0.975, value = estimate + 1), list(probability = 0.025, value = estimate - 1))))
  rows <- mantralite:::uncertainty_rows(list(parameter_summaries = list(summary("CL", 4), summary("V", 20))))
  expect_identical(rows$lower, c(3, 19))
  expect_identical(rows$upper, c(5, 21))
  expect_identical(attr(rows, "interval"), c(0.025, 0.975))

  skip_if_not_installed("flextable")
  parameters <- mantra_parameters(fit)
  parameters$lower <- parameters$estimate / 2
  parameters$upper <- parameters$estimate * 2
  attr(parameters, "interval") <- c(0.025, 0.975)
  attr(parameters, "symbols") <- NULL
  table <- mantra_table(parameters, symbols = TRUE)
  written <- flextable::information_data_chunk(table)$txt
  expect_true("95% interval" %in% written)
  expect_match(paste(written, collapse = " "), "the 0.025 and 0.975 quantiles")
})

test_that("any data frame and any result that is one are formatted, a list cell as its values", {
  skip_if_not_installed("flextable")
  data <- data.frame(id = c("a", "b"), value = c(1.23456, 2))
  data$parts <- list(1:2, "x")
  table <- mantra_table(data, labels = c(value = "Value", absent = "No"), caption = "A table")
  expect_identical(table$body$dataset$parts, c("1, 2", "x"))
  expect_identical(table$body$dataset$value, c("1.23", "2.00"))
  expect_true("Value" %in% flextable::information_data_chunk(table)$txt)
  records <- structure(list(), class = "mantra_result", json = '[{"time": 1, "value": 2}]')
  expect_identical(names(mantra_table(records)$body$dataset), c("time", "value"))
  local_mocked_bindings(requireNamespace = function(...) FALSE, .package = "base")
  expect_error(mantra_table(data), "needs the flextable package")
})

test_that("a model is read from what a person holds it as", {
  path <- extdata("simple.model.json")
  held <- structure(list(path = path), class = "mantra_model")
  expect_identical(mantralite:::model_list(held), mantralite:::model_list(path))
  expect_error(mantralite:::model_list("absent.json"), "is not a file: absent.json")
  expect_error(mantralite:::model_list(list(1)), "is a MANTRA model")
})
