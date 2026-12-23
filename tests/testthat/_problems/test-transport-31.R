# Extracted from test-transport.R:31

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "mantralite", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
path <- fake_mantra()
withr::local_options(mantralite.executable = path)
result <- expect_warning(mantra_units("kg"), "a unit warning")
expect_s3_class(result, c("mantra_units", "mantra_result"))
expect_identical(result$unit, "kg")
expect_identical(attr(result, "json"), "{\"unit\": \"kg\", \"valid\": true}")
expect_identical(attr(result, "argv"), c("units", "kg"))
