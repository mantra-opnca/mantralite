# R values written as a JSON document's operations, which is mantra-r's code (R/document.R). What
# MANTRA does with the operations is not tested here: `mantra_run()` is replaced where one is sent.

test_that("R values become typed literals, never guessed", {
  lit <- document_literal
  expect_identical(lit("007", "/a"), '{"type": "string", "value": "007"}')
  expect_identical(lit("a \"quote\"", "/a"), '{"type": "string", "value": "a \\"quote\\""}')
  expect_identical(lit(TRUE, "/a"), '{"type": "boolean", "value": true}')
  expect_identical(lit(5L, "/a"), '{"type": "integer", "value": 5}')
  expect_identical(lit(5, "/a"), '{"type": "integer", "value": 5}')
  expect_identical(lit(0.1, "/a"), '{"type": "number", "value": 0.10000000000000001}')
  expect_identical(lit(mantra_null(), "/a"), '{"type": "null"}')
  expect_identical(lit(mantra_integer("18446744073709551615"), "/a"), '{"type": "integer", "value": 18446744073709551615}')
  # The text names the double exactly.
  for (x in c(1 / 3, 0.05, 1e-300, 2.5e15 + 0.5, pi)) {
    expect_identical(jsonlite::fromJSON(document_number_text(x, "/a")), x)
  }
  expect_error(lit(NA, "/a"), "/a: NA is not a JSON value")
  expect_error(lit(Inf, "/a"), "not a JSON number")
  expect_error(lit(2^60, "/a"), "mantra_integer")
  expect_error(lit(1i, "/a"), "a complex is not a document value")
})

test_that("a constructor refuses what it cannot write", {
  expect_error(mantra_integer("1.5"), "digits")
  expect_error(mantra_object(1), "named")
  expect_error(mantra_choice("a", 1), "named")
})

test_that("arrays, objects and choices are said, not inferred from length", {
  ops <- function(...) lapply(document_operations(...), jsonlite::fromJSON, simplifyVector = FALSE)
  kinds <- function(x) vapply(x, function(op) paste(op$op, op$path), "")
  expect_identical(kinds(ops(c(0.05, 0.5), "/q", list())), c("set /q", "insert /q/-", "insert /q/-"))
  expect_identical(kinds(ops(0.05, "/q", list())), "set /q")
  # Elements go after those the draft holds.
  expect_identical(kinds(ops(mantra_array(0.05), "/q", list(q = list(1, 2)))), "insert /q/-")
  expect_identical(ops(mantra_array(), "/q", list())[[1]]$value$type, "array")
  expect_identical(ops(mantra_object(), "/q", list())[[1]]$value$type, "object")
  expect_identical(ops(list(), "/q", list())[[1]]$value$type, "object")
  choice <- ops(mantra_choice("binless", grid_points = 49L), "/binning", list())
  expect_identical(kinds(choice), c("choose /binning", "set /binning/grid_points"))
  expect_identical(choice[[1]]$alternative, "binless")
  # A pointer escapes what a pointer must.
  expect_identical(kinds(ops(list(`a/b~c` = 1), "", list())), "set /a~1b~0c")
  expect_length(document_operations(NULL, "/a", list()), 0L)
  expect_error(document_operations(list(1, b = 2), "", list()), "every element is named")
})

test_that("the elements of an array are written where each will be", {
  value <- mantra_array(mantra_choice("time", unit = "h"), list(id = "a"), mantra_array(1), mantra_null())
  ops <- lapply(document_operations(value, "/x", list(x = list(0))), jsonlite::fromJSON, simplifyVector = FALSE)
  expect_identical(vapply(ops, function(op) paste(op$op, op$path), ""), c(
    "choose /x/1", "set /x/1/unit", "insert /x/-", "set /x/2/id", "insert /x/-", "set /x/3", "insert /x/3/-", "insert /x/-"
  ))
  expect_identical(ops[[8]]$value$type, "null")
})

test_that("the length of a draft's array is found through objects and arrays", {
  draft <- list(plots = list(list(`a/b` = list(1, 2, 3)), list(name = "x")))
  expect_identical(draft_array_length(draft, "/plots"), 2L)
  expect_identical(draft_array_length(draft, "/plots/0/a~1b"), 3L)
  expect_identical(draft_array_length(draft, "/plots/7/a"), 0L)
  expect_identical(draft_array_length(draft, "/plots/x"), 0L)
  expect_identical(draft_array_length(draft, "/plots/1/absent"), 0L)
  expect_identical(draft_array_length(draft, "/plots/1/name"), 0L)
  expect_identical(draft_array_length(list(1, 2), ""), 2L)
})

draft_file <- function(instance = list(quantiles = list(0.5)), env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".json", .local_envir = env)
  writeLines(jsonlite::toJSON(list(instance = instance), auto_unbox = TRUE), path)
  path
}

test_that("filling and putting send one file of operations for the draft", {
  sent <- NULL
  local_mocked_bindings(mantra_run = function(command, values, ...) {
    sent <<- list(command = command, draft = values$draft, ops = jsonlite::fromJSON(values$ops, simplifyVector = FALSE), file = values$ops)
    "edited"
  })
  path <- draft_file()
  expect_identical(mantra_document_fill(path, list(interval = 0.9, quantiles = c(0.05, 0.95))), "edited")
  expect_identical(sent$command, "document apply")
  expect_identical(sent$draft, path)
  expect_identical(vapply(sent$ops, function(op) op$path, ""), c("/interval", "/quantiles/-", "/quantiles/-"))
  expect_false(file.exists(sent$file))
  mantra_document_put(structure(list(draft = path), class = "mantra_document"), "/interval", 0.5)
  expect_identical(sent$ops[[1]]$value$value, 0.5)
  expect_error(mantra_document_fill(path, list()[0], at = "/x"), NA)
  expect_error(mantra_document_fill(path, NULL), "nothing to write")
  expect_error(mantra_document_fill(1, list(a = 1)), "draft path")
})

test_that("a guided session shows each question, sends each answer and ends when told", {
  steps <- list(
    list(state = "ask", question = list(text = "Which axis?"), reply = NULL),
    list(state = "review", key = "vpc-request", problems = list("/x: missing"), reply = list(message = "Taken.", outcome = "set")),
    list(state = "complete", key = "vpc-request", reply = list(outcome = "set")),
    list(state = "complete", key = "vpc-request", reply = list(outcome = "done"))
  )
  given <- list()
  local_mocked_bindings(mantra_run = function(command, values, ...) {
    given[[length(given) + 1L]] <<- values$answer
    steps[[1L + length(given)]]
  })
  answers <- c("time", ":skip", ":done")
  asked <- 0L
  shown <- character()
  run <- function(input) mantra_document_guided("draft.json", input = input, output = function(text) shown <<- c(shown, text))
  # The first call has no answer, so `given` counts answers only.
  last <- run(function(prompt) answers[[asked <<- asked + 1L]])
  expect_identical(last$reply$outcome, "done")
  expect_identical(unlist(given), answers)
  expect_identical(shown, c("Which axis?", "Taken.", "vpc-request: nothing left to ask, but not complete:\n  /x: missing",
    "vpc-request: complete; :done ends the session"))
  # No answer leaves the draft as it is.
  given <- list()
  expect_identical(run(function(prompt) NULL)$state, "ask")
})

test_that("a draft prints what it still needs, and one that fails its check is not exported", {
  draft <- structure(list(key = "vpc-request", draft = "draft.json", status = list(complete = FALSE,
    missing = list("/x", "/interval"), unresolved = list(list(pointer = "/binning", candidates = list("bins", "binless"))),
    check = list(layers = list(list(layer = "schema", state = "failed"))), `next` = list("choose /binning"))), class = "mantra_document")
  text <- paste(capture.output(print(draft)), collapse = "\n")
  expect_match(text, "incomplete: 2 required field(s) missing, 1 choice(s) unresolved", fixed = TRUE)
  expect_match(text, "choose at /binning: bins, binless", fixed = TRUE)
  expect_match(text, "check: schema failed", fixed = TRUE)
  expect_match(text, "next: choose /binning", fixed = TRUE)

  written <- FALSE
  local_mocked_bindings(mantra_run = function(command, values, ...) list(written = written))
  scratch <- new.env()
  expect_identical(materialize(draft, "draft", scratch), "draft.json")
  expect_error(materialize(draft, "request", scratch), "does not pass its check")
  written <- TRUE
  expect_identical(materialize(draft, "request", scratch), scratch$paths[[2]])
})
