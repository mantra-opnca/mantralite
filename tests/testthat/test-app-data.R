# Data for a project: CSV files of the workspace, a binding profile checked against one, and
# the bound events added to the project.

data_workspace <- function(env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(root, "data"))
  writeLines(c("ID,TIME,AMT,DV,EVID,WT", "1,0,100,,1,70", "1,1,,5.1,0,70", "1,2,,3.9,0,70", "2,0,100,,1,82", "2,1,,4.4,0,82"),
    file.path(root, "data", "study.csv"))
  # A CSV inside a project's store is not offered as data.
  dir.create(file.path(root, "objects"))
  writeLines("a,b", file.path(root, "objects", "kept.csv"))
  root
}

data_binding <- function(time = "TIME") {
  unit <- function(name) list(source_unit = name, canonical_unit = name, factor = 1)
  as.character(jsonlite::toJSON(list(
    schema_version = "mantra.data-binding/v1alpha2", id = "study",
    columns = list(id = "ID", time = time, evid = "EVID", amt = "AMT", dv = "DV"),
    units = list(time = unit("h"), amount = unit("mg"), concentration = unit("mg/L"), rate = unit("mg/h")),
    event_codes = list(`0` = "observation", `1` = "dose"), default_route = "bolus"
  ), auto_unbox = TRUE))
}

test_that("the workspace's CSV files are offered by their place in it, and nothing else is read", {
  workspace <- app_workspace(data_workspace())
  sources <- app_data_sources(workspace)$sources
  expect_identical(vapply(sources, function(source) source$id, ""), "file:data/study.csv")
  expect_error(app_data_path(workspace, "file:../elsewhere.csv"), class = "mantra_app_refusal")
  expect_error(app_data_path(workspace, "file:objects/kept.csv"), class = "mantra_app_refusal")
  expect_error(app_data_path(workspace, NULL), class = "mantra_app_refusal")
  preview <- app_data_preview(workspace, "file:data/study.csv", rows = 2L)
  expect_identical(unlist(preview$columns), c("ID", "TIME", "AMT", "DV", "EVID", "WT"))
  # Cells are shown as the file has them.
  expect_identical(preview$rows[[1]], list("1", "0", "100", "", "1", "70"))
  expect_length(preview$rows, 2L)
})

test_that("a file sent from the browser is kept for the session and listed", {
  workspace <- app_workspace(data_workspace())
  sent <- app_data_upload(workspace, "../mine.csv", "ID,TIME\n1,0\n")
  expect_identical(sent$name, "mine.csv")
  expect_identical(unlist(app_data_preview(workspace, sent$id)$columns), c("ID", "TIME"))
  expect_true(sent$id %in% vapply(app_data_sources(workspace)$sources, function(source) source$id, ""))
  expect_error(app_data_upload(workspace, "x.csv", ""), class = "mantra_app_refusal")
})

test_that("a document starts from the columns the file names as the contract does", {
  workspace <- app_workspace(data_workspace())
  start <- app_bind_start(workspace, "file:data/study.csv")
  profile <- jsonlite::fromJSON(start$document, simplifyVector = FALSE)
  expect_identical(profile$schema_version, "mantra.data-binding/v1alpha2")
  expect_identical(profile$columns[c("id", "time", "evid", "amt", "dv")], list(id = "ID", time = "TIME", evid = "EVID", amt = "AMT", dv = "DV"))
  expect_identical(start$name, "study")
  expect_identical(jsonlite::fromJSON(app_bind_start(workspace, "file:data/study.csv", "adppk-import")$document)$id, "study")
  expect_error(app_bind_start(workspace, "file:data/study.csv", "other"), class = "mantra_app_refusal")
})

test_that("a profile is checked against the file, and the bound events are added to the project", {
  skip_on_cran()
  skip_without_cli()
  root <- data_workspace()
  app_quiet(mantra_project_init(file.path(root, "study"), name = "study", progress = FALSE))
  workspace <- app_workspace(root)
  pid <- workspace$projects[[1]]$id
  source <- "file:data/study.csv"
  expect_true(app_document_check(workspace, "data-binding", data_binding(), source = source)$passed)
  wrong <- app_document_check(workspace, "data-binding", data_binding("TIMEX"), source = source)
  expect_false(wrong$passed)
  said <- unlist(lapply(wrong$layers, function(layer) vapply(layer$findings, function(finding) finding$message, "")))
  expect_match(paste(said, collapse = " "), "TIMEX")
  # What MANTRA says of a profile it cannot bind is what the person reads.
  expect_error(app_bind(workspace, pid, source, data_binding("TIMEX"), "study"), "TIMEX", class = "mantra_app_refusal")
  expect_error(app_bind(workspace, pid, source, "{", "study"), class = "mantra_app_refusal")
  bound <- app_bind(workspace, pid, source, data_binding(), "study")
  expect_identical(bound$subjects, 2L)
  expect_identical(bound$source_rows, 5L)
  expect_identical(bound$states$dose, 2L)
  expect_match(bound$code, "mantra_binding\\(.*mantra_project_add_data\\(\"events.json\"")
  views <- app_project_payload(app_workspace(root), pid)$views
  expect_true("study" %in% unlist(lapply(views, function(view) view$names)))
  expect_error(app_bind(app_workspace(root), pid, source, data_binding(), "study"), class = "mantra_app_refusal")
})

test_that("the plotset that comes with the package is on the shelf and is not written to", {
  dirs <- app_shelf_dirs(app_workspace(withr::local_tempdir()))
  template <- read_json_file(file.path(dirs$mantralite, "simulation.json"))
  expect_identical(template$schema_version, template_schema)
  expect_identical(names(template$slots), "simulation")
  expect_identical(template$plotset$schema_version, "mantra.plotset/v1alpha1")
})

test_that("a virtual population is drawn by MANTRA and is a data view of the project", {
  skip_on_cran()
  root <- fixture_store()
  workspace <- app_workspace(root)
  pid <- workspace$projects[[1]]$id
  path <- workspace$projects[[1]]$path
  model_path <- mantra_file("fixtures", "neural_hybrid_ode.model.json")
  recorded <- unclass(mantra_project_add_model(model_path, path, name = "reads-covariates", progress = FALSE))
  revision <- recorded$revision_id
  code_of <- function(expr) tryCatch(expr, mantra_app_refusal = function(refusal) refusal$code)

  # The start names every covariate the model reads, and gives no law it cannot know.
  start <- app_population_start(workspace, pid, revision)
  request <- jsonlite::fromJSON(start$request, simplifyVector = FALSE)
  ids <- vapply(request$covariates, function(entry) entry$declaration$id, "")
  expect_true("RENAL" %in% ids)

  base <- Filter(function(model) identical(model$label, "base"), app_project_payload(workspace, pid)$tree$models)[[1]]
  request <- jsonlite::fromJSON(app_population_start(workspace, pid, base$id)$request, simplifyVector = FALSE)
  request$arms[[1]]$subjects <- 12L
  weight <- list(declaration = list(id = "WT", value = list(type = "numeric", unit = "kg", lower = 30, upper = 150),
    missingness = list(policy = "forbidden")), source = list(kind = "log_normal", median = 70, log_sd = 0.2))
  request$covariates <- list(weight)
  text <- function(request) as.character(jsonlite::toJSON(request, auto_unbox = TRUE, digits = NA))
  expect_true(app_document_check(workspace, "virtual-population-request", text(request), pid, base$id)$passed)

  drawn <- app_population(workspace, pid, base$id, text(request), "virtual")
  view <- Filter(function(view) identical(view$id, drawn$view), app_project_payload(workspace, pid)$views)[[1]]
  expect_equal(view$subjects, 12)
  expect_identical(view$origin, "generated")
  expect_equal(drawn$subjects, 12)
  expect_true("WT" %in% vapply(drawn$covariates, function(row) row$covariate, ""))
  expect_match(drawn$code, "mantra_generate_events(", fixed = TRUE)
  expect_identical(code_of(app_population(workspace, pid, base$id, text(request), "virtual")), "VIEW_EXISTS")

  # One seed gives the same events; another gives others.
  digest <- function(id) app_view_entry(workspace, workspace$projects[[1]], id)$effective$digest$hex
  again <- app_population(workspace, pid, base$id, text(request), "virtual-again")
  expect_identical(digest(again$view), digest(drawn$view))
  request$seed <- 99L
  other <- app_population(workspace, pid, base$id, text(request), "virtual-other")
  expect_false(identical(digest(other$view), digest(drawn$view)))
  kept <- app_population_recorded(workspace, pid, drawn$view)
  expect_equal(jsonlite::fromJSON(kept$request)$seed, 1)
  expect_identical(kept$covariates, drawn$covariates)

  # A covariate the model reads and the request does not give, in MANTRA's words.
  request$covariates <- NULL
  refusal <- tryCatch(app_population(workspace, pid, revision, text(request), "without"), mantra_app_refusal = identity)
  expect_identical(refusal$code, "POPULATION_FAILED")
  expect_match(conditionMessage(refusal), "RENAL|covariate|endpoint")

  # Resampling reads a view the project lists, and no other.
  weight$source <- list(kind = "resampled")
  request$covariates <- list(weight)
  expect_identical(code_of(app_population(workspace, pid, base$id, text(request), "resampled", resample = "view:none")), "UNKNOWN_ID")
  whole <- app_population(workspace, pid, base$id, text(request), "resampled", resample = drawn$view)
  expect_equal(whole$subjects, 12)
})

test_that("the covariates a model reads are found by every operation that names one", {
  model <- list(a = list(op = "covariate", id = "WT"),
    b = list(list(op = "categorical_covariate_equals", id = "SEX", value = "M"), list(op = "fixed", id = "CL")),
    c = list(covariate = "SITE"))
  read <- mantralite:::app_model_covariates(model)
  expect_setequal(names(read), c("WT", "SEX", "SITE"))
  expect_identical(read$SEX, list("M"))
  expect_length(read$WT, 0L)
})

test_that("the search for CSV files stops at its depth and its limit", {
  root <- withr::local_tempdir()
  dir.create(file.path(root, "a", "b"), recursive = TRUE)
  dir.create(file.path(root, ".hidden"))
  for (path in c("1.csv", "a/2.CSV", "a/b/3.csv", ".hidden/4.csv", "a/notes.txt")) writeLines("x", file.path(root, path))
  names <- function(...) basename(app_data_files(root, ...))
  expect_setequal(names(), c("1.csv", "2.CSV", "3.csv"))
  expect_setequal(names(depth = 2L), c("1.csv", "2.CSV"))
  expect_identical(names(limit = 1L), "1.csv")
})
