# Request documents as forms: the contract catalog, a contract's fields, and MANTRA's check.

test_that("a pointer and a contract are checked before MANTRA is asked", {
  expect_identical(app_pointer(NULL), "")
  expect_identical(app_pointer("/decisions/0/domain"), "/decisions/0/domain")
  expect_error(app_pointer("decisions"), class = "mantra_app_refusal")
  expect_error(app_pointer(c("/a", "/b")), class = "mantra_app_refusal")
})

test_that("the contracts a person writes are listed with the commands that read them", {
  skip_on_cran()
  skip_without_cli()
  workspace <- app_workspace(withr::local_tempdir())
  contracts <- app_document_catalog(workspace)$contracts
  keys <- vapply(contracts, function(entry) entry$key, "")
  expect_true(all(c("decision-request", "experimental-design-request", "vpc-request") %in% keys))
  # A contract MANTRA writes itself is not one to fill in.
  expect_false("decision-report" %in% keys)
  design <- contracts[[match("experimental-design-request", keys)]]
  expect_identical(design$consumers[[1]], list(command = "design-sampling", argument = "request"))
  expect_error(app_document_key(workspace, "decision-report"), class = "mantra_app_refusal")
})

test_that("a contract's fields are read part by part, a union resolved as chosen", {
  skip_on_cran()
  skip_without_cli()
  workspace <- app_workspace(withr::local_tempdir())
  root <- app_document_view(workspace, "decision-request")
  expect_identical(root$type, "object")
  names <- vapply(root$fields, function(field) field$name, "")
  expect_true(all(c("schema_version", "decisions", "criteria", "strategy") %in% names))
  expect_identical(root$fields[[match("schema_version", names)]]$constant, "mantra.decision-request/v1alpha1")
  domain <- app_document_view(workspace, "decision-request", "/decisions/0/domain")
  expect_identical(domain$type, "choice")
  expect_identical(domain$alternatives$tag, "kind")
  discrete <- app_document_view(workspace, "decision-request", "/decisions/0/domain", "/decisions/0/domain=discrete")
  expect_identical(discrete$type, "object")
  expect_identical(vapply(discrete$fields, function(field) field$name, ""), c("kind", "values"))
  # Read once a session.
  expect_identical(app_document_view(workspace, "decision-request"), root)
  expect_true(any(startsWith(ls(workspace$cache), "document:view")))
  expect_error(app_document_view(workspace, "decision-request", "/strategy", "no equals sign"), class = "mantra_app_refusal")
})

test_that("MANTRA's check names the field of each finding", {
  skip_on_cran()
  skip_without_cli()
  workspace <- app_workspace(withr::local_tempdir())
  good <- app_design_request_default("DV")
  passed <- app_document_check(workspace, "decision-request", good)
  expect_true(passed$passed)
  expect_identical(passed$layers[[1]]$layer, "parse_schema")
  expect_identical(passed$layers[[1]]$state, "passed")
  document <- jsonlite::fromJSON(good, simplifyVector = FALSE)
  document$decisions[[1]]$unit <- NULL
  failed <- app_document_check(workspace, "decision-request", as.character(jsonlite::toJSON(document, auto_unbox = TRUE)))
  expect_false(failed$passed)
  finding <- failed$layers[[1]]$findings[[1]]
  expect_identical(finding$pointer, "/decisions/0")
  expect_identical(finding$code, "schema_required")
  expect_match(finding$message, "unit")
  expect_error(app_document_check(workspace, "decision-request", ""), class = "mantra_app_refusal")
})
