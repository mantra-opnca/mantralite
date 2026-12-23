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

test_that("a profile starts from the columns the file names as the contract does", {
  skip_on_cran()
  skip_without_cli()
  workspace <- app_workspace(data_workspace())
  start <- app_bind_start(workspace, "file:data/study.csv")
  profile <- jsonlite::fromJSON(start$binding, simplifyVector = FALSE)
  expect_identical(profile$schema_version, "mantra.data-binding/v1alpha2")
  expect_identical(profile$columns[c("id", "time", "evid", "amt", "dv")], list(id = "ID", time = "TIME", evid = "EVID", amt = "AMT", dv = "DV"))
  expect_identical(start$name, "study")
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
