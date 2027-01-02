# The figure editor's server side. A request holds where a figure starts and its edits, and the
# answer is compared with the same edits made with the functions; tests/e2e/figure.js drives the page.

asked <- function(...) as.character(jsonlite::toJSON(list(...), auto_unbox = TRUE, null = "null", digits = NA))
refusal_of <- function(expr) tryCatch({ expr; "none" }, mantra_app_refusal = function(refusal) refusal$code)
edit <- function(do, ...) list(do = do, values = list(...))

figure_workspace <- function(env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  file.copy(extdata("figure/profile.csv"), root)
  eight <- subset(book_visits(), hour == 8)
  eight$caption <- "P01: 1.072 mg/L"
  utils::write.csv(eight, file.path(root, "eight.csv"), row.names = FALSE)
  app_workspace(root)
}
from_csv <- list(kind = "data", id = "file:profile.csv", table = "visits", title = "P01 and the cohort")
interval_80 <- list(description = "Central 80% of concentrations measured at each visit", level = 0.8, source = "Empirical percentiles", scale = "natural")
cohort_edits <- list(
  edit("x", label = "Time after dose", unit = "h"), edit("y", label = "Concentration", unit = "mg/L"),
  edit("add", geom = "point", mapping = list(x = "hour", y = "P01"), id = "individual", name = "P01", role = "observed"),
  edit("add", geom = "line", mapping = list(x = "hour", y = "median"), id = "center", name = "Visit median", role = "observed_statistic", before = "individual"),
  edit("add", geom = "ribbon", mapping = list(x = "hour", ymin = "p10", ymax = "p90"), id = "range", name = "10th to 90th percentile",
    role = "distribution", opacity = 0.23, before = "center", interval = interval_80))

test_that("the edits of the page make the figure the functions make", {
  workspace <- figure_workspace()
  opened <- app_fig_open(workspace, asked(kind = "data", id = "file:profile.csv", table = "visits", title = "P01 and the cohort"))
  expect_identical(opened$tables[[1]]$rows, 6L)
  expect_identical(opened$tables[[1]]$shown[[1]][[1]], "0.5")
  expect_length(opened$layers, 0L)
  expect_true(all(c("point", "ribbon") %in% vapply(opened$forms$geoms, function(geom) geom$name, "")))
  state <- app_fig_edit(workspace, asked(source = from_csv, edits = cohort_edits))
  expect_identical(vapply(state$layers, function(layer) layer$id, ""), c("range", "center", "individual"))
  expect_identical(state$layers[[1]]$interval$qualification, "not_stated")
  expect_length(state$problems, 0L)
  expect_length(state$steps, 5L)
  made <- app_fig_export(workspace, asked(source = from_csv, edits = cohort_edits, format = "json"))$text
  parts <- c("title", "layers", "tables", "x", "y")
  expect_identical(jsonlite::fromJSON(made, simplifyVector = FALSE)[parts], as.list(book_cohort())[parts])
  # The copied R makes it again.
  script <- sub("figure_check\\(fig\\)[\\s\\S]*$", "", state$code, perl = TRUE)
  here <- new.env(parent = globalenv())
  eval(parse(text = sub("library(mantralite)", "", script, fixed = TRUE)), here)
  expect_identical(as.list(here$fig)[parts], as.list(book_cohort())[parts])
  # Undo is a shorter list.
  expect_length(app_fig_edit(workspace, asked(source = from_csv, edits = cohort_edits[1:3]))$layers, 1L)
})

test_that("an edit that cannot be made is answered with its layer and field", {
  workspace <- figure_workspace()
  request <- function(one) app_fig_edit(workspace, asked(source = from_csv, edits = c(cohort_edits, list(one))))$refused
  refused <- request(edit("add", geom = "ribbon", mapping = list(x = "hour", ymin = "p10"), id = "band", interval = interval_80))
  expect_identical(refused[c("edit", "layer", "field")], list(edit = 6L, layer = "band", field = "ymax"))
  expect_match(refused$message, "a ribbon layer maps `ymax`")
  expect_match(request(edit("add", geom = "line", mapping = list(x = "hour", y = "nope")))$message, "nope")
  expect_match(request(edit("update", layer = "nope", name = "x"))$message, "there is no layer")
  # A part is taken away with null.
  state <- app_fig_edit(workspace, asked(source = from_csv, edits = c(cohort_edits, list(edit("update", layer = "range", opacity = NULL)))))
  expect_null(state$layers[[1]]$opacity)
  # What a function warns of is said.
  state <- app_fig_edit(workspace, asked(source = from_csv, edits = c(cohort_edits, list(edit("update", layer = "range", mapping = list(ymax = "median"))))))
  expect_match(state$said[[1]], "its interval still says")
})

test_that("only the named edits and their declared values are taken", {
  workspace <- figure_workspace()
  refuse <- function(...) refusal_of(app_fig_edit(workspace, asked(source = from_csv, edits = list(...))))
  expect_identical(refuse(edit("system", command = "ls")), "BAD_EDIT")
  expect_identical(refuse(edit("x", label = "a", code = "b")), "BAD_EDIT")
  expect_identical(refuse(edit("x", label = list(1))), "BAD_EDIT")
  expect_identical(refuse(edit("add", geom = "point", mapping = "x")), "BAD_EDIT")
  expect_identical(refuse(list(do = "x", values = list("unnamed"))), "BAD_EDIT")
  expect_identical(refuse(edit("add", geom = "point", opacity = "much")), "BAD_EDIT")
  expect_identical(refuse(edit("x", label = "a", reverse = "yes")), "BAD_EDIT")
  add <- function(...) refuse(edit("add", geom = "ribbon", ...))
  expect_identical(add(mapping = list(x = "hour", colour = "P01")), "BAD_EDIT")
  expect_identical(add(mapping = list(x = "hour"), interval = list(description = "Bounds", bounds = "p10")), "BAD_EDIT")
  expect_identical(refusal_of(app_fig_edit(workspace, asked(source = from_csv, edits = rep(list(edit("x", label = "a")), 1001)))), "BAD_EDIT")
  expect_identical(refusal_of(app_fig_edit(workspace, "{")), "BAD_JSON")
  source <- function(...) refusal_of(app_fig_open(workspace, asked(...)))
  expect_identical(source(kind = "elsewhere"), "BAD_SOURCE")
  expect_identical(source(kind = "data", id = "file:../secret.csv"), "NO_DATA")
  expect_identical(source(kind = "saved", id = "../.."), "NO_FIGURE")
  expect_identical(source(kind = "spec", id = "/etc/passwd"), "NO_FIGURE")
  expect_identical(source(kind = "project", project = "none", figure = "fig:1"), "NO_PROJECT")
  # Words that look like R are words.
  hostile <- "\"); file.create(\"owned\"); (\""
  state <- app_fig_edit(workspace, asked(source = from_csv, edits = list(edit("labels", title = hostile),
    edit("add", geom = "point", mapping = list(x = "hour", y = "P01"), name = hostile, id = hostile))))
  expect_identical(state$title, hostile)
  parsed <- parse(text = state$code)
  expect_length(parsed, 4L)
  expect_false(file.exists("owned"))
})

test_that("a second table, groups, panels and notes are set from the page", {
  workspace <- figure_workspace()
  more <- c(cohort_edits, list(
    edit("table", data = "file:eight.csv", id = "at-eight"),
    edit("reference", x = 8, id = "visit", before = "individual"),
    edit("add", geom = "text", mapping = list(x = "hour", y = "P01", label = "caption"), table = "at-eight", id = "value", in_legend = FALSE,
      stat = list(transform = "identity", parameters = list(n = 1, of = list("a", "b"))), position = list(kind = "jitter", parameters = list(width = 0.1))),
    edit("facet", wrap = list("caption"), columns = 1, labels = list(caption = "Caption"), levels = list(caption = list("P01: 1.072 mg/L"))),
    edit("annotate", text = "here", panel = list(caption = "P01: 1.072 mg/L")),
    edit("labels", notes = list("One note")), edit("move", layer = "value", to = "bottom"), edit("duplicate", layer = "center", id = "dots", geom = "point"),
    edit("remove", layer = "dots"), edit("prune"), edit("x", breaks = list(0, 8), limits = list(0, 12))))
  state <- app_fig_edit(workspace, asked(source = from_csv, edits = more))
  expect_null(state$refused)
  expect_identical(vapply(state$layers, function(layer) layer$id, ""), c("value", "range", "center", "visit", "individual"))
  expect_true(state$layers[[4]]$fixed)
  expect_identical(state$facet$variables[[1]]$label, "Caption")
  expect_identical(state$axes$x$set$breaks, list(0, 8))
  expect_match(state$code, "figure_add_table(", fixed = TRUE)
  expect_match(state$code, "eight.csv", fixed = TRUE)
  expect_true(any(vapply(state$warnings, function(one) grepl("every panel", one$message), TRUE)))
  row <- app_fig_row(workspace, asked(source = from_csv, edits = more, table = "at-eight", row = 0))
  expect_identical(row$values[[match("caption", unlist(row$columns))]], "P01: 1.072 mg/L")
  expect_identical(refusal_of(app_fig_row(workspace, asked(source = from_csv, edits = more, table = "at-eight", row = 5))), "NO_ROW")
  expect_identical(refusal_of(app_fig_row(workspace, asked(source = from_csv, edits = more, table = "none", row = 0))), "NO_TABLE")
  coloured <- app_fig_edit(workspace, asked(source = from_csv, edits = list(edit("add", geom = "point", mapping = list(x = "hour", y = "P01", fill = "median")),
    edit("fill", label = "Median", palette = "diverging", midpoint = 1))))
  expect_identical(coloured$axes$fill$shown$label, "Median")
})

test_that("a saved figure is whole in its folder, reopens, and is replaced only on request", {
  workspace <- figure_workspace()
  local_replaced(list(mantra_cli_available = function(...) FALSE))
  edits <- c(cohort_edits, list(edit("table", data = "file:eight.csv", id = "at-eight"),
    edit("add", geom = "text", mapping = list(x = "hour", y = "P01", label = "caption"), table = "at-eight", id = "value")))
  request <- function(...) asked(source = from_csv, edits = edits, page = list(width = 600, height = 400), ...)
  expect_identical(refusal_of(app_fig_save(workspace, request(name = "  "))), "BAD_NAME")
  expect_identical(refusal_of(app_fig_save(workspace, request(name = "../.."))), "BAD_NAME")
  saved <- app_fig_save(workspace, request(name = "Cohort & P01"))
  expect_identical(saved$id, "cohort-p01")
  dir <- file.path(workspace$root, ".mantralite", "figures", "cohort-p01")
  expect_setequal(list.files(dir), c("edits.json", "eight.csv", "figure.json", "figure.R", "profile.csv"))
  expect_length(list.files(dirname(dir), all.files = TRUE, no.. = TRUE), 1L)
  expect_identical(refusal_of(app_fig_save(workspace, request(name = "cohort p01"))), "FIGURE_EXISTS")
  # The folder needs nothing outside it.
  unlink(file.path(workspace$root, c("profile.csv", "eight.csv")))
  again <- app_fig_open(workspace, asked(kind = "saved", id = "cohort-p01"))
  expect_identical(again$name, "Cohort & P01")
  expect_identical(again$page$width, 600L)
  expect_length(again$edits, 7L)
  expect_identical(again$layers[[4]]$id, "value")
  script <- parse(file.path(dir, "figure.R"))
  expect_length(script, 4L)
  made <- withr::with_dir(dir, {
    here <- new.env(parent = globalenv())
    eval(script[[2]], here)
    here$fig
  })
  parts <- c("title", "layers", "tables", "x", "y")
  expect_identical(as.list(made)[parts], jsonlite::fromJSON(file.path(dir, "figure.json"), simplifyVector = FALSE)[parts])
  # Saved again from itself, under its own name and another.
  from <- list(kind = "saved", id = "cohort-p01")
  shorter <- asked(source = from, edits = again$edits[1:6], name = "Cohort & P01", replace = TRUE)
  expect_identical(app_fig_save(workspace, shorter)$edits, 6L)
  app_fig_save(workspace, asked(source = from, edits = app_fig_open(workspace, asked(kind = "saved", id = "cohort-p01"))$edits, name = "Copy"))
  listed <- app_fig_list(workspace)$figures
  expect_setequal(vapply(listed, function(one) one$id, ""), c("cohort-p01", "copy"))
  expect_identical(listed[[1]]$origin$label, "profile.csv")
  expect_identical(refusal_of(app_fig_picture(workspace, "copy")), "NO_PICTURE")
  expect_identical(app_fig_list(app_workspace())$figures, list())
  expect_identical(refusal_of(app_fig_save(app_workspace(), request(name = "a"))), "NO_WORKSPACE")
})

test_that("a specification from the computer is read or refused, and files keep their names", {
  workspace <- figure_workspace()
  sent <- app_fig_send(workspace, "C:\\figures\\obs.plot.json", built_spec())
  expect_identical(sent$label, "obs.plot.json")
  opened <- app_fig_open(workspace, asked(kind = "spec", id = sent$id))
  expect_identical(opened$origin, list(kind = "spec", label = "obs.plot.json"))
  expect_match(opened$code, "mantra_figure(\"obs.plot.json\")", fixed = TRUE)
  expect_identical(refusal_of(app_fig_send(workspace, "a.json", "{\"a\": 1}")), "BAD_FIGURE")
  expect_identical(refusal_of(app_fig_export(workspace, asked(source = list(kind = "spec", id = sent$id), edits = list(), format = "pdf"))), "BAD_FORMAT")
  local({
    local_mocked_bindings(app_data_limit = 10)
    expect_identical(refusal_of(app_fig_send(workspace, "a.json", built_spec())), "TOO_LARGE")
  })
  marked <- list(edit("duplicate", layer = "l1", id = "marks", geom = "point"), edit("move", layer = "marks", before = "l0"))
  state <- app_fig_edit(workspace, asked(source = list(kind = "spec", id = sent$id), edits = marked[1]))
  expect_match(state$said[[1]], "`marks` marks 2 rows")
  original <- app_fig_export(workspace, asked(source = list(kind = "spec", id = sent$id), edits = marked, format = "original"))
  expect_identical(original$text, built_spec())
  expect_match(app_fig_export(workspace, asked(source = list(kind = "spec", id = sent$id), edits = marked, format = "r", name = "My figure"))$name, "my-figure.R")
  file <- app_data_upload(workspace, "../my visits.csv", "a,b\n1,2")
  expect_identical(file$name, "my visits.csv")
  expect_identical(basename(app_data_path(workspace, file$id)), "my visits.csv")
  expect_identical(app_file_name("a:b?.csv", "data.csv"), "a_b_.csv")
  expect_identical(app_file_name("..", "data.csv"), "data.csv")
})

test_that("MANTRA draws what the page shows, and a figure it cannot draw is explained", {
  skip_without_cli()
  local_fixed_provenance()
  workspace <- figure_workspace()
  drawn <- app_fig_draw(workspace, asked(source = from_csv, edits = cohort_edits, page = list(width = 600, height = 400), theme = "dark"))
  expect_match(drawn$svg, "data-layer=\"range\"", fixed = TRUE)
  expect_identical(as.integer(drawn$panels), 1L)
  png <- app_fig_export(workspace, asked(source = from_csv, edits = cohort_edits, format = "png", name = "cohort"))
  expect_identical(png$digest, drawn$digest)
  expect_true(file.exists(file.path(workspace$files, "figure-editor", "cohort.png")))
  broken <- as.list(book_cohort())
  broken$layers[[1]]$mapping$ymax <- NULL
  sent <- app_fig_send(workspace, "broken.json", as.character(jsonlite::toJSON(unclass(broken), auto_unbox = TRUE, digits = NA)))
  told <- app_fig_draw(workspace, asked(source = list(kind = "spec", id = sent$id), edits = list()))
  expect_identical(told$problems[[1]]$layer, "range")
  expect_identical(refusal_of(app_fig_export(workspace, asked(source = list(kind = "spec", id = sent$id), edits = list(), format = "json"))), "NOT_READY")
  expect_identical(refusal_of(app_fig_draw(workspace, asked(source = from_csv, edits = cohort_edits, page = list(width = 5)))), "BAD_SIZE")
  expect_identical(refusal_of(app_fig_draw(workspace, asked(source = from_csv, edits = cohort_edits, theme = "neon"))), "NO_THEME")
  app_fig_save(workspace, asked(source = from_csv, edits = cohort_edits, name = "cohort"))
  expect_match(app_fig_picture(workspace, "cohort")$url, "files/saved-figures/cohort-[0-9]+[.]svg")
})

test_that("a copy of a project's figure changes nothing in the project", {
  root <- fixture_store()
  local_fixed_provenance()
  space <- app_workspace(root)
  pid <- names(space$projects)[[1]]
  fit <- Filter(function(run) "golden" %in% run$names, app_project_payload(space, pid)$runs)[[1]]$attempt_id
  app_draw(space, pid, "starter:fit-diagnostics", list(fit = fit), name = "drawn")
  space <- app_workspace(root)
  files <- function() {
    found <- list.files(space$projects[[1]]$path, recursive = TRUE, all.files = TRUE, full.names = TRUE)
    tools::md5sum(found)
  }
  before <- files()
  figure <- Filter(function(figure) identical(figure$builder, "observations"), app_project_payload(space, pid)$figures)[[1]]
  source <- list(kind = "project", project = pid, figure = figure$id)
  opened <- app_fig_open(space, asked(kind = "project", project = pid, figure = figure$id))
  expect_identical(opened$origin$figure, figure$id)
  expect_gt(length(opened$layers), 0L)
  first <- opened$layers[[1]]$id
  edits <- list(edit("update", layer = first, name = "Renamed"))
  expect_identical(opened$themes[[1]]$id, "original")
  theme <- "original"
  drawn <- app_fig_draw(space, asked(source = source, edits = edits, theme = theme))
  expect_length(drawn$problems, 0L)
  # The original's review is not the copy's: the copy is a draft, and its R says so.
  expect_match(drawn$svg, "DRAFT|draft")
  code <- app_fig_export(space, asked(source = source, edits = edits, theme = theme, format = "r"))$text
  expect_match(code, 'theme = "theme.json"', fixed = TRUE)
  expect_match(code, 'status = "draft"', fixed = TRUE)
  expect_match(app_fig_export(space, asked(source = source, format = "theme"))$text, "typography", fixed = TRUE)
  saved <- app_fig_save(space, asked(source = source, edits = edits, theme = theme, name = "renamed"))
  expect_identical(saved$origin$figure, figure$id)
  again <- app_fig_open(space, asked(kind = "saved", id = "renamed"))
  expect_identical(again$layers[[1]]$name, "Renamed")
  expect_identical(again$theme, "original")
  expect_identical(again$themes[[1]]$id, "original")
  expect_length(app_fig_draw(space, asked(source = list(kind = "saved", id = "renamed"), edits = again$edits, theme = theme))$problems, 0L)
  expect_identical(files(), before)
  expect_identical(length(app_project_payload(space, pid)$figures), length(app_listing(space, space$projects[[1]])$figures))
  expect_identical(refusal_of(app_fig_open(space, asked(kind = "project", project = pid, figure = "fig:none"))), "UNKNOWN_ID")
})
