# Copied from mantra-r `tests/testthat/test-document.R` by tools/sync-upstream.R; do not edit. Change it in mantra-r
# and run `just sync`. `tools/UPSTREAM` names the commit.

# `mantra document` from R (issue #384): R values written as their JSON kind, a draft built from
# R values and from scripted guided answers, and a draft passed where a command reads a document.

root <- Sys.getenv("MANTRA_ROOT", unset = file.path("..", "..", ".."))
binless <- file.path(root, "validation", "vpc", "fixtures", "requests", "binless_kernel.json")

test_that("R values become typed literals, never guessed", {
  lit <- mantralite:::document_literal
  expect_identical(lit("007", "/a"), '{"type": "string", "value": "007"}')
  expect_identical(lit(TRUE, "/a"), '{"type": "boolean", "value": true}')
  expect_identical(lit(5L, "/a"), '{"type": "integer", "value": 5}')
  # A whole double is written as its digits, as `--number 5` is.
  expect_identical(lit(5, "/a"), '{"type": "integer", "value": 5}')
  expect_identical(lit(0.1, "/a"), '{"type": "number", "value": 0.10000000000000001}')
  expect_identical(lit(mantra_null(), "/a"), '{"type": "null"}')
  expect_identical(
    lit(mantra_integer("18446744073709551615"), "/a"),
    '{"type": "integer", "value": 18446744073709551615}'
  )
  # The text names the double exactly (read by a correctly rounded parser, as the draft's is).
  for (x in c(1 / 3, 0.05, 1e-300, 2.5e15 + 0.5, pi)) {
    text <- mantralite:::document_number_text(x, "/a")
    expect_identical(jsonlite::fromJSON(text), x)
  }
  expect_error(lit(NA, "/a"), "NA is not a JSON value")
  expect_error(lit(NA_real_, "/a"), "NA is not a JSON value")
  expect_error(lit(Inf, "/a"), "not a JSON number")
  expect_error(lit(2^60, "/a"), "mantra_integer")
  expect_error(mantra_integer("1.5"), "digits")
  expect_error(mantra_object(1), "named")
})

test_that("arrays, objects and choices are said, not inferred from length", {
  ops <- mantralite:::document_operations
  # A new array is said, then each element inserted.
  expect_length(ops(c(0.05, 0.5), "/q", list()), 3L)
  expect_match(ops(0.05, "/q", list()), '"op": "set"')
  expect_match(ops(mantra_array(0.05), "/q", list())[[2]], '"op": "insert"')
  # Elements go after those the draft holds.
  expect_match(ops(mantra_array(0.05), "/q", list(q = list(1, 2)))[[1]], '"op": "insert"')
  expect_match(ops(mantra_array(), "/q", list()), '"type": "array"')
  expect_match(ops(mantra_object(), "/q", list()), '"type": "object"')
  expect_match(ops(list(), "/q", list()), '"type": "object"')
  choice <- ops(mantra_choice("binless", grid_points = 49L), "/binning", list())
  expect_match(choice[[1]], '"op": "choose"')
  expect_match(choice[[2]], '"/binning/grid_points"')
  expect_match(ops("x", "/a~b/c", list()), '"/a~b/c"', fixed = TRUE)
  expect_match(ops(list(`a/b` = 1), "", list()), '"/a~1b"', fixed = TRUE)
  expect_error(ops(list(1, b = 2), "", list()), "every element is named")
  expect_length(ops(NULL, "/a", list()), 0L)
})

# A JSON value with its objects' keys sorted: the export's order, not the fixture's.
sorted_keys <- function(x) {
  if (!is.list(x)) return(x)
  if (!is.null(names(x))) x <- x[order(names(x))]
  lapply(x, sorted_keys)
}

test_that("a VPC request built from R values is the committed request", {
  skip_if_not(file.exists(binless))
  draft <- tempfile(fileext = ".json")
  out <- tempfile(fileext = ".json")
  on.exit(unlink(c(draft, out)), add = TRUE)
  d <- mantra_document_new("vpc-request", draft)
  expect_s3_class(d, "mantra_document")
  expect_false(d$status$complete)
  d <- mantra_document_fill(d, list(
    x = mantra_choice("time"),
    binning = mantra_choice("binless",
      grid_points = 49L,
      method = mantra_choice("kernel_quantile", bandwidth = mantra_choice("silverman"))
    ),
    quantiles = c(0.05, 0.5, 0.95),
    quantile_type = "type7",
    interval = 0.9,
    correction = mantra_choice("none"),
    simulated_lloq = 0.05,
    minimum_records = 5,
    design_assumptions = "dosing and sampling as recorded; no dropout; no adaptive dosing",
    failure_policy = "keep_in_denominator"
  ))
  expect_true(d$status$complete)
  expect_output(print(d), "complete")
  report <- mantra_document_export(d, out)
  expect_true(report$written)
  expect_identical(
    sorted_keys(jsonlite::fromJSON(out, simplifyVector = FALSE)),
    sorted_keys(jsonlite::fromJSON(binless, simplifyVector = FALSE))
  )
  # A draft passed where a command reads a document is exported through the gate.
  checked <- mantra_document_check(d)
  expect_identical(checked$key, "vpc-request")
})

test_that("a refusal changes nothing and names the repair", {
  draft <- tempfile(fileext = ".json")
  on.exit(unlink(draft), add = TRUE)
  d <- mantra_document_new("vpc-request", draft)
  before <- readBin(draft, "raw", file.size(draft))
  expect_error(
    mantra_document_fill(d, list(interval = 0.9, minimum_records = "5")),
    "--number 5"
  )
  expect_identical(readBin(draft, "raw", file.size(draft)), before)
  expect_error(mantra_document_put(d, "/interval", NA), "NA is not a JSON value")
  expect_error(mantra_document_put(d, "/binning", mantra_choice("clock")), "binless")
  # An incomplete draft is not passed where a document is read.
  expect_error(mantra_document_check(d), "does not pass its check")
})

test_that("guided entry at the console takes scripted answers", {
  skip_if_not(file.exists(binless))
  draft <- tempfile(fileext = ".json")
  on.exit(unlink(draft), add = TRUE)
  mantra_document_new("vpc-request", draft)
  answers <- c("1", "binless", "kernel_quantile", "silverman", "49", "0.05", "0.5", "0.95",
    ":done", "type7", "0.9", "none", "5",
    "dosing and sampling as recorded; no dropout; no adaptive dosing", "keep_in_denominator",
    ":include /simulated_lloq", "0.05", ":done")
  given <- 0L
  shown <- character()
  step <- mantra_document_guided(draft,
    input = function(prompt) {
      given <<- given + 1L
      if (given > length(answers)) NULL else answers[[given]]
    },
    output = function(text) shown <<- c(shown, text)
  )
  expect_identical(step$reply$outcome, "done")
  expect_true(any(grepl("/binning/method", shown, fixed = TRUE)))
  instance <- jsonlite::fromJSON(draft, simplifyVector = FALSE)$instance
  expect_identical(sorted_keys(instance), sorted_keys(jsonlite::fromJSON(binless, simplifyVector = FALSE)))
})
