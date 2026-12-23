# Extracted from test-transport.R:66

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "mantralite", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
skip_on_cran()
path <- fake_mantra()
withr::local_options(mantralite.executable = path)
pid_file <- tempfile()
before <- list.files(tempdir(), pattern = "^mantralite-run-")
worker <- callr::r_bg(function(path, pid_file) {
    options(mantralite.executable = path)
    mantralite::mantra_units("sleep", pid_file)
  }, list(path, pid_file))
deadline <- Sys.time() + 20
while (!file.exists(pid_file) && Sys.time() < deadline) Sys.sleep(0.1)
expect_true(file.exists(pid_file))
Sys.sleep(0.2)
child <- as.integer(readLines(pid_file))
