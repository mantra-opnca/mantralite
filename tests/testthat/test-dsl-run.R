# Model text and MANTRA (issue #30).
alternatives <- function(held = "Ka") sprintf("
Held parameters fixed_ka
    Parameter = %s

Population prior weak
    Parameter = CL
    Measure = natural
    Distribution = normal
    Mean = 4
    SD = 2
    Support = truncate to parameter domain

Fit settings quick
    Max iterations = 2
    Uncertainty = none

Build fixed
    Held parameters = fixed_ka
    Population prior = weak

Build free", held)
study_text <- function(...) mantra_dsl(base = mantra_dsl_export(extdata("simple.model.json")), alternatives = alternatives(...))

test_that("a model goes to text and back to the same model", {
  skip_without_cli()
  text <- mantra_dsl_export(mantra_model(extdata("simple.model.json")))
  expect_match(as.character(text), "CL = 4.2 [L/h] positive", fixed = TRUE)
  built <- mantra_dsl_build(text)
  expect_identical(built$build, "base")
  expect_s3_class(built$model, "mantra_model")
  expect_identical(jsonlite::fromJSON(built$model$path), jsonlite::fromJSON(extdata("simple.model.json")))
  expect_null(built$held_request)
  expect_error(mantra_dsl_export(), "a `model` or a `bundle`")
  expect_error(mantra_dsl_export("x", children = c(a = "b")), "give an `output`")
})

test_that("a check names the part and keeps a model apart from its builds", {
  skip_without_cli()
  good <- mantra_dsl_check(study_text())
  expect_identical(good$status, "compiles")
  bad <- mantra_dsl_check(study_text("KA"))
  expect_identical(bad$status, "builds_have_errors")
  expect_identical(bad$semantic_hash, good$semantic_hash)
  found <- as.data.frame(bad)
  found <- found[found$severity == "error", ]
  expect_identical(found[c("code", "fragment", "fragment_line")], data.frame(code = "held", fragment = "alternatives", fragment_line = 2L),
    ignore_attr = TRUE)
  expect_match(found$related, "the build `fixed` selects it")
  expect_output(print(bad), "a build has an error.*error at alternatives, line 2 .line 44 of the document")
  builds <- mantra_dsl_builds(study_text())
  expect_identical(builds$build, c("base", "fixed", "free"))
  expect_identical(builds$accessories[[2]], c("held (Ka)", "prior (weak)"))
  expect_identical(builds$broken, c(FALSE, FALSE, FALSE))
  unread <- mantra_dsl_builds(mantra_dsl(study_text(), "Build lost\n    Held parameters = nowhere"))
  expect_identical(unread$broken[unread$build == "lost"], TRUE)
  broken <- mantra_dsl_check(mantra_dsl("Model x\nStructural parameters\n  CL = 5 [L/h] positive\nIndividual parameters\n  CL_i = CX [L/h]"))
  expect_identical(broken$status, "has_errors")
  expect_true("undeclared_name" %in% as.data.frame(broken)$code)
  expect_output(print(broken), "no model until")
})

test_that("a build has its holds, prior and settings, and a broken one is refused", {
  skip_without_cli()
  built <- mantra_dsl_build(study_text(), build = "fixed", settings = "quick")
  expect_match(mantralite:::read_text(built$held_request), "Ka")
  expect_match(mantralite:::read_text(built$population_prior), "CL")
  expect_identical(built$settings$set, c("quick", "quick"))
  expect_output(print(built), "<MANTRA build> fixed, of model text.*Held parameters fixed_ka")
  refusal <- expect_error(mantra_dsl_build(study_text("KA"), build = "fixed"), "line 44", class = "mantra_dsl_invalid")
  expect_identical(refusal$check$status, "builds_have_errors")
  expect_identical(mantra_dsl_build(study_text("KA"), build = "free")$build, "free")
  expect_error(mantra_dsl_build(study_text(), build = "none"), "there is no build `none`", class = "mantra_error")
})

test_that("a document is fitted, and equal text and file give the same fit", {
  skip_without_cli()
  events <- extdata("simple.events.json")
  dir <- withr::local_tempdir()
  file <- mantra_dsl_write(study_text(), file.path(dir, "study.mantra"))
  fit <- function(source, ...) suppressWarnings(mantra_dsl_fit(source, events, ..., settings = "quick", progress = FALSE))
  fixed <- fit(study_text(), build = "fixed")
  expect_s3_class(fixed, c("mantra_fit", "mantra_result"), exact = TRUE)
  table <- mantra_parameters(fixed)
  expect_identical(table$estimate[table$parameter == "Ka"], 1.1)
  free <- mantra_parameters(fit(study_text(), build = "free"))
  expect_false(free$estimate[free$parameter == "Ka"] == 1.1)
  expect_identical(attr(fixed, "build")$build, "fixed")
  expect_identical(mantra_parameters(fit(file$origin, build = "fixed"))$estimate, table$estimate)
  # Nothing was written beside the file.
  expect_identical(list.files(dir), "study.mantra")
  once <- fit(study_text(), build = "fixed", max_iterations = 1)
  changed <- attr(once, "build")$settings
  expect_identical(changed$from[changed$flag == "max-iterations"], "command_line")
  command <- fit(study_text(), build = "fixed", dry_run = TRUE)
  expect_match(as.character(command), "^mantra fit .*--max-iterations 2")

  expect_error(mantra_dsl_fit(study_text(), events, held_request = "x"), "section `Held parameters`")
  expect_error(mantra_dsl_fit(study_text(), events, nothing = 1), "no argument `nothing`")
  expect_error(mantra_dsl_fit(study_text(), events, "fixed", "quick", 1), "by name")
  expect_error(mantra_dsl_fit(study_text(), events, keep_source = TRUE), "give a `bundle`")
  expect_error(mantra_dsl_fit(study_text(), events, keep_source = TRUE, bundle = "x"), "needs a file")
  expect_error(fit(study_text("KA"), build = "fixed"), "nothing was built", class = "mantra_dsl_invalid")
  expect_error(mantra_dsl_fit(study_text(), progress = FALSE), "nothing says which events")
})

test_that("relative paths start from the document's directory", {
  skip_without_cli()
  dir <- withr::local_tempdir()
  file.copy(extdata("simple.events.json"), file.path(dir, "data.json"))
  source <- mantra_dsl(study_text(), "Data\n  Events = \"data.json\"", directory = dir)
  fit <- suppressWarnings(mantra_dsl_fit(source, settings = "quick", progress = FALSE))
  expect_s3_class(fit, "mantra_fit")
  expect_identical(list.files(dir), "data.json")
})

test_that("a run gives back its document", {
  skip_without_cli()
  dir <- withr::local_tempdir()
  at <- function(name) file.path(dir, name)
  source <- mantra_dsl_write(mantra_dsl("# why Ka is held", study_text(), directory = dir), at("study.mantra"))
  run <- function(bundle, ...) {
    suppressWarnings(mantra_dsl_fit(source, extdata("simple.events.json"), build = "fixed", settings = "quick", bundle = at(bundle),
      progress = FALSE, ...))
  }
  kept <- run("kept", keep_source = TRUE)
  expect_identical(suppressMessages(as.character(mantra_dsl_restore(kept))), as.character(source))
  expect_message(mantra_dsl_restore(attr(kept, "bundle"), output = at("again.mantra"), with_dependencies = TRUE), "does not keep")
  expect_error(mantra_dsl_restore(kept, with_dependencies = TRUE), "give an `output`")
  plain <- run("plain")
  expect_error(mantra_dsl_restore(plain), "does not keep the document", class = "mantra_error")
  expect_error(mantra_dsl_restore(1), "`bundle` is a directory")
  # An export is a new document of the same analysis.
  again <- suppressMessages(mantra_dsl_export(bundle = at("plain"), output = at("export.mantra")))
  expect_no_match(as.character(again), "why Ka is held")
  expect_identical(suppressMessages(mantra_dsl_check(again))$semantic_hash, mantra_dsl_check(source)$semantic_hash)
})

test_that("text is laid out, expanded and looked up", {
  skip_without_cli()
  loose <- mantra_dsl("Model x\nStructural parameters\nCL=5 [L/h] positive # clearance\nV = 50 [L] positive")
  laid <- format(loose)
  expect_match(as.character(laid), "    CL = 5  [L/h] positive  # clearance", fixed = TRUE)
  expect_identical(format(laid), laid)
  empty <- withr::local_tempdir()
  found <- mantra_dsl_extensions(empty)
  expect_true("mantra.transit" %in% found$id)
  expect_match(as.character(mantra_dsl_extensions(empty, id = "mantra.transit")), "transit")
  expanded <- mantra_dsl_expand(study_text())
  expect_identical(attr(expanded, "expansion")$schema_version, "mantra.model-text-expansion/v1alpha1")
  expect_match(as.character(mantra_dsl_reference()), "undeclared_name")
  expect_match(as.character(mantra_dsl_reference(coverage = TRUE)), "mantra fit")
})

test_that("a project's modules run and are locked only on trust", {
  expect_error(mantra_dsl_lock(tempdir()), "trust_project = TRUE", class = "mantra_dsl_error")
  skip_without_cli()
  dir <- withr::local_tempdir()
  writeLines("return {}", file.path(dir, "mantra.lua"))
  lock <- tryCatch(mantra_dsl_lock(dir, trust_project = TRUE), mantra_error = function(error) conditionMessage(error))
  expect_match(lock, "mantra.lock|mantra.lua")
})

test_that("an executable without the commands is named", {
  local_mocked_bindings(cli_facts = function() list(compatible = TRUE, version = "0.0.9", path = "/old/mantra", omitted = "dsl check"))
  expect_error(mantra_dsl_fit(mantra_dsl("Model x")), "MANTRA 0.0.9 at `/old/mantra` has no `mantra dsl fit`",
    class = "mantra_cli_incompatible")
})

test_that("model text or a path is asked for", {
  expect_error(mantra_dsl_check("Model x"), "the path of a `.mantra` file", class = "mantra_dsl_error")
  expect_error(mantra_dsl_check(1), "give model text")
})
