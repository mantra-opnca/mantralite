# Copied from mantra-r `tests/testthat/test-virtual-population.R` by tools/sync-upstream.R; do not edit. Change it in mantra-r
# and run `just sync`. `tools/UPSTREAM` names the commit.

# mantra-r issue #8: a population generated from a declared request, its report as a table, its
# request as a document, and both kept as the provenance of a project's events.
root <- normalizePath(Sys.getenv("MANTRA_ROOT", unset = file.path("..", "..", "..")), mustWork = FALSE)
fixtures <- file.path(root, "crates", "mantra-cli", "tests", "fixtures")
request <- file.path(fixtures, "virtual_population.request.json")
model <- file.path(root, "fixtures", "neural_covariate.model.json")
skip_if_not(file.exists(request), "needs MANTRA_ROOT")

test_that("a generated population simulates, and its report reads as a table", {
  path <- tempfile(fileext = ".json")
  events <- mantra_generate_events(request, model = model, report_output = path)
  report <- mantra_read_result(path)
  table <- mantra_population_covariates(path)
  expect_identical(table, mantra_population_covariates(report))

  # The table is held to the events themselves, not to the report it was read from.
  value <- function(id) {
    mine <- Filter(function(r) identical(r$kind, "covariate_value") && identical(r$covariate, id),
      events$records)
    stats::setNames(lapply(mine, function(r) r$value), vapply(mine, function(r) r$subject, ""))
  }
  weight <- unlist(value("WT"))
  all <- table[table$covariate == "WT" & is.na(table$arm), ]
  expect_equal(c(all$mean, all$sd, all$median), c(mean(weight), stats::sd(weight), stats::median(weight)))
  daily <- table[table$covariate == "WT" & table$arm %in% "daily", ]
  expect_equal(daily$mean, mean(weight[startsWith(names(weight), "daily-")]))
  sex <- unlist(value("SEX"))
  counts <- table[table$covariate == "SEX" & is.na(table$arm), ]
  expect_identical(stats::setNames(counts$count, counts$level), c(table(sex))[counts$level])
  expect_true(all(is.na(counts$mean)))

  expect_error(mantra_population_covariates(events), "virtual-population-report")
  simulated <- mantra_simulate(model, events)
  expect_length(unique(as.data.frame(simulated)$subject), report$subjects)
})

test_that("the request is a document checked against its model, and the project keeps it", {
  checked <- mantra_document_check(file = request, context = c(model = model))
  states <- vapply(checked$layers, function(layer) layer$state, "")
  names(states) <- vapply(checked$layers, function(layer) layer$layer, "")
  expect_identical(states[["context"]], "passed")
  expect_false("failed" %in% states)

  path <- tempfile(fileext = ".json")
  events <- mantra_generate_events(request, model = model, report_output = path)
  dir <- tempfile("mantra-population-")
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  mantra_project_init(dir, name = "population")
  added <- mantra_project_add_data(events, project = dir, request = request, report = path, name = "virtual")
  recorded <- mantra_project_show(added$data$data_id, project = dir)$manifest$generated_from
  expect_identical(added$data$generated_from, recorded)
  expect_false(is.null(recorded))
})
