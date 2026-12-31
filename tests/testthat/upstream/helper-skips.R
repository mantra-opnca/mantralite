# The tests of mantra-r that do not hold here, each with why. The files beside this one are copies
# made by tools/sync-upstream.R; a test is skipped from this list and never edited.
skipped_tests <- c(
  "the C runtime's math symbols are libm's inside the loaded package (mantra#296)" =
    "asks the compiled library which math functions it was linked with; this package compiles nothing"
)

test_that <- function(desc, code) {
  reason <- skipped_tests[desc]
  call <- if (length(reason) && !is.na(reason)) {
    substitute(testthat::test_that(desc, testthat::skip(reason)), list(desc = desc, reason = unname(reason)))
  } else {
    substitute(testthat::test_that(desc, code))
  }
  eval(call, parent.frame())
}
