# Copied from mantra-r `tests/testthat/test-references.R` by tools/sync-upstream.R; do not edit. Change it in mantra-r
# and run `just sync`. `tools/UPSTREAM` names the commit.

test_that("every command that credits a method has a References section (issue #427)", {
  spec <- mantra_command_spec()
  rd <- tools::Rd_db("mantralite")
  topics <- sub("\\.Rd$", "", basename(names(rd)))
  credited <- Filter(function(entry) length(entry$credits) > 0L, spec$commands)
  for (entry in credited) {
    name <- paste0("mantra_", gsub("[- ]", "_", entry$name))
    if (!(name %in% topics)) next
    text <- paste(as.character(rd[[which(topics == name)]]), collapse = "")
    expect_true(grepl("\\references{", text, fixed = TRUE), info = name)
    for (credit in entry$credits) {
      expect_true(grepl(credit$key, text, fixed = TRUE), info = paste(name, credit$key))
    }
  }
  # Every credited work is listed on `?mantra_references`.
  keys <- unique(unlist(lapply(credited, function(entry) {
    vapply(entry$credits, function(credit) credit$key, "")
  })))
  if (length(keys)) {
    text <- paste(as.character(rd[[which(topics == "mantra_references")]]), collapse = "")
    expect_true(grepl("\\references{", text, fixed = TRUE))
  }
})

test_that("mantra_references() is the CLI's own listing", {
  listed <- mantra_references(format = "json")
  expect_identical(listed$schema_version, "mantra.references/v1alpha1")
  for (method in listed$methods) {
    expect_true(all(vapply(method$credits, function(credit) identical(credit$status, "verified"), logical(1))))
  }
})
