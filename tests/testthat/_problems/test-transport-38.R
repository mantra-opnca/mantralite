# Extracted from test-transport.R:38

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "mantralite", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
path <- fake_mantra()
withr::local_options(mantralite.executable = path)
failure <- expect_warning(mantra_units("fail"), "reported failure")
expect_false(failure$valid)
