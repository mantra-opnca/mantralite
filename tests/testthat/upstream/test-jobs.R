# Copied from mantra-r `tests/testthat/test-jobs.R` by tools/sync-upstream.R; do not edit. Change it in mantra-r
# and run `just sync`. `tools/UPSTREAM` names the commit.

# Detached jobs from R (issue #289): `mantra_job_submit` starts the `mantra` executable named by
# MANTRA_CLI as a supervisor and returns at once; the job's result is the bytes the CLI writes.

root <- Sys.getenv("MANTRA_ROOT", unset = file.path("..", "..", "..", ".."))
cli <- normalizePath(Sys.getenv("MANTRA_CLI", unset = file.path(root, "target", "release", "mantra")), mustWork = FALSE)
model <- file.path(root, "fixtures", "one_compartment_oral.model.json")
events <- file.path(root, "fixtures", "one_compartment_oral.events.json")

test_that("a job submitted from R runs detached and its records say how it ended", {
  skip_if_not(file.exists(cli) && file.exists(model), "needs MANTRA_ROOT and a built MANTRA_CLI")
  jobs <- file.path(tempfile("mantra-jobs-"), "jobs")
  output <- file.path(dirname(jobs), "sim.json")
  submitted <- mantra_job_submit(
    command = c("simulate", model, events, "--output", output, "--seed", "5"),
    jobs_root = jobs
  )
  expect_true(submitted$state %in% c("submitted", "running", "completed"))
  id <- submitted$request$job_id
  expect_match(id, "^simulate-")
  expect_false(any(startsWith(unlist(submitted$request$argv), "--progress")))
  ended <- mantra_job_attach(job = id, jobs_root = jobs)
  expect_identical(ended$state, "completed")
  expect_identical(ended$exit$outcome$kind, "exited")
  expect_true(ended$result_present)
  # The same bytes as the command run directly in R. That holds on Windows too, where the package
  # (Rtools' GNU toolchain) and the CLI (MSVC) link different C runtimes: both compute their math
  # through libm (mantra#296).
  direct <- file.path(dirname(jobs), "direct.json")
  mantra_simulate(model, events, output = direct, seed = 5)
  expect_identical(readBin(output, "raw", file.size(output)), readBin(direct, "raw", file.size(direct)))
  listed <- mantra_job_list(jobs_root = jobs)
  expect_length(listed$jobs, 1L)
  expect_identical(listed$jobs[[1]]$state, "completed")
  # An ended job: cancel is reported, reconcile refused by name.
  expect_warning(
    cancelled <- mantra_job_cancel(job = id, jobs_root = jobs),
    "already ended"
  )
  expect_identical(cancelled$state, "completed")
  expect_error(mantra_job_reconcile(job = id, jobs_root = jobs, reason = "x"), "nothing to reconcile")
  expect_error(
    mantra_job_submit(command = c("simulate", model, events), jobs_root = jobs),
    "never on stdout"
  )
})

test_that("a dry run returns the request preview and creates no job (issue #189)", {
  skip_if_not(file.exists(model), "needs MANTRA_ROOT")
  jobs <- file.path(tempfile("mantra-jobs-"), "jobs")
  output <- file.path(dirname(jobs), "sim.json")
  shown <- mantra_job_submit(
    command = c("simulate", model, events, "--output", output, "--seed", "5"),
    jobs_root = jobs,
    dry_run = TRUE
  )
  expect_identical(shown$schema_version, "mantra.request-preview/v1alpha1")
  expect_identical(shown$status, "ready")
  expect_identical(shown$command, "simulate")
  seed <- Filter(function(s) identical(s$flag, "--seed"), shown$settings)[[1]]
  expect_false(seed$default)
  expect_false(dir.exists(jobs))
  expect_false(file.exists(output))
})
