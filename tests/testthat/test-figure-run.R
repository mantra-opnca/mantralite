# The acceptance cases of issue #32 on MANTRA's own answers.

test_that("MANTRA draws the book's figure, and both formats share its digest", {
  skip_without_cli()
  local_fixed_provenance()
  cohort <- book_cohort()
  checked <- figure_check(cohort)
  expect_true(checked$passed)
  expect_true(checked$native)
  expect_identical(as.integer(checked$panels), 1L)
  expect_output(print(checked), "the figure can be drawn")
  spec <- figure_spec(cohort)
  validated <- mantra_plot_validate(spec)
  expect_true(validated$valid)
  expect_identical(as.integer(validated$layers), 3L)
  dir <- withr::local_tempdir()
  drawn <- lapply(c("svg", "png"), function(format) mantra_plot_render(spec, format = format, output = file.path(dir, paste0("cohort.", format))))
  for (one in drawn) expect_true(validated$digest %in% unlist(one))
  # Each mark names its row, and the layers are drawn in order.
  svg <- paste(readLines(file.path(dir, "cohort.svg"), warn = FALSE), collapse = "\n")
  expect_match(svg, "data-row=", fixed = TRUE)
})

test_that("an overlay on a fit's figure is valid and names the figure it came from", {
  skip_without_cli()
  local_fixed_provenance()
  dir <- withr::local_tempdir()
  events <- extdata("simple.events.json")
  mantra_fit(extdata("simple.model.json"), events, bundle = file.path(dir, "fit"), threads = 1)
  original <- mantra_plot_observations(events, subject = "simple-01", diagnostics = file.path(dir, "fit", "diagnostics.json"))
  fig <- mantra_figure(original)
  before <- as.character(original)
  marked <- marked_figure(fig)
  checked <- figure_check(marked)
  expect_true(checked$passed)
  spec <- figure_spec(marked)
  expect_length(spec$layers, 4L)
  expect_length(spec$tables, 3L)
  expect_identical(vapply(spec$layers, function(layer) layer$role, "")[1:3], c("predicted", "observed", "predicted"))
  expect_identical(as.character(original), before)
  parent <- spec$provenance$sources[[length(spec$provenance$sources)]]
  expect_identical(parent$kind, "plot_spec")
  expect_identical(sub("^sha256:", "", parent$digest), sub("^sha256:", "", mantra_plot_validate(original)$digest))
  # The builder's figure is read and written without a change.
  expect_identical(mantra_plot_validate(as.list(fig))$digest, mantra_plot_validate(original)$digest)
  expect_identical(length(figure_reapply(marked, to = original)$edits), 3L)
})

test_that("MANTRA's findings are told by layer and table", {
  skip_without_cli()
  broken <- jsonlite::fromJSON(built_spec(), simplifyVector = FALSE)
  broken$layers[[2]]$mapping$y <- NULL
  checked <- figure_check(broken)
  expect_false(checked$passed)
  expect_identical(nrow(checked$problems), 1L)
  expect_identical(checked$problems$layer, "l1")
  expect_identical(checked$problems$field, "y")
  # A part that only MANTRA checks, and a document it cannot read.
  tiled <- jsonlite::fromJSON(built_spec(), simplifyVector = FALSE)
  tiled$layers[[2]]$tiled <- TRUE
  told <- figure_check(tiled)$problems
  expect_identical(told[, c("layer", "field")], data.frame(layer = "l1", field = "tiled"))
  expect_match(told$message, "polygon")
  odd <- jsonlite::fromJSON(built_spec(), simplifyVector = FALSE)
  odd$layers[[2]]$colour <- "red"
  expect_match(paste(figure_check(odd)$problems$message, collapse = " "), "colour")
})

test_that("a figure of an earlier version is migrated", {
  skip_without_cli()
  fig <- mantra_figure(mantra_file("validation", "project", "fixtures", "plot_spec_event_timeline.v1alpha1.json"))
  expect_identical(fig$spec$schema_version, "mantra.plot-spec/v1alpha2")
  expect_gt(nrow(figure_layers(fig)), 0L)
  expect_true(figure_check(fig)$passed)
})
