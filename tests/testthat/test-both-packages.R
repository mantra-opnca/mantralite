# mantra-r issue #5: the native package and mantralite loaded in one session. Both define the
# same classes and methods, so a result of either prints and converts the same, and each
# package's functions are reached by its namespace.
test_that("mantralite and the native mantra package work in one session", {
  skip_on_cran()
  skip_if_not_installed("mantra")
  skip_if_not_installed("callr")
  outcome <- callr::r(function(fit_path) {
    library(mantra)
    library(mantralite)
    lite <- mantralite::mantra_read_result(fit_path, "fit")
    native <- mantra::mantra_read_result(fit_path, "fit")
    list(
      same_object = identical(lite, native),
      same_print = identical(utils::capture.output(print(lite)), utils::capture.output(print(native))),
      same_json = identical(as.character(lite), as.character(native)),
      table_from_native = nrow(mantralite::mantra_parameters(native)),
      same_catalog = identical(
        vapply(mantralite::mantra_command_spec()$commands, function(entry) entry$name, ""),
        vapply(mantra::mantra_command_spec()$commands, function(entry) entry$name, "")
      )
    )
  }, list(extdata("simple.fit.json")))
  expect_true(outcome$same_object)
  expect_true(outcome$same_print)
  expect_true(outcome$same_json)
  expect_identical(outcome$table_from_native, 11L)
  expect_true(outcome$same_catalog)
})
