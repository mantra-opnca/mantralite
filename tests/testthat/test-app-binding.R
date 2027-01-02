# The guided half of Add data. Its parts are the calls of R/binding*.R, so what a form holds, the
# document and the copied R are compared with one another here; tests/e2e/data.js drives the page.

guide_workspace <- function(env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  utils::write.csv(mixed_records(), file.path(root, "mixed.csv"), row.names = FALSE, na = "")
  utils::write.csv(book_records(), file.path(root, "book.csv"), row.names = FALSE, na = "")
  file.copy(extdata("adppk/pooled.adppk.csv"), root)
  file.copy(extdata("study/study.csv"), root)
  app_workspace(root)
}
# What the browser sends back of what it was sent.
through_json <- function(x) {
  jsonlite::fromJSON(as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", digits = NA)), simplifyVector = FALSE)
}
sent <- function(...) as.character(jsonlite::toJSON(list(...), auto_unbox = TRUE, null = "null", digits = NA))
part_of <- function(state, key) Filter(function(part) identical(part$key, key), state$parts)[[1]]
refused <- function(expr) tryCatch({ expr; NULL }, mantra_app_refusal = function(refusal) refusal$code)

mixed <- "file:mixed.csv"
pool <- "file:pooled.adppk.csv"

test_that("every part read from a document writes the same document", {
  workspace <- guide_workspace()
  # The factors of the units come back with the units: none is asked for again.
  local_mocked_bindings(rust_run = function(...) stop("MANTRA was run"))
  cases <- list(list("data-binding", mixed, as.character(mixed_profile())), list("data-binding", "file:book.csv", as.character(book_profile())),
    list("data-binding", "file:study.csv", mantralite:::read_text(extdata("study/binding.json"))),
    list("adppk-import", pool, mantralite:::read_text(extdata("adppk/pooled.request.json"))))
  for (case in cases) {
    state <- app_bind_guide(workspace, case[[2]], case[[1]], case[[3]])
    expect_identical(state$document, case[[3]])
    expect_length(state$advanced, 0L)
    expect_length(state$open, 0L)
    written <- 0L
    for (part in state$parts) for (entry in part$entries) {
      again <- app_bind_guide(workspace, case[[2]], case[[1]], state$document,
        sent(part = part$key, entry = entry$entry, values = through_json(entry$values)))
      expect_true(mantralite:::same_part(mantralite:::read_profile(again$document), mantralite:::read_profile(case[[3]])), info = part$key)
      written <- written + 1L
    }
    expect_gt(written, 4L)
  }
})

test_that("a column is matched, ambiguous, unmapped or unused, with its values counted", {
  root <- withr::local_tempdir()
  writeLines(c("ID,TIME,EVID,DV,CONC,WT,NOTE", "1,0,1,,,70,", "1,1,0,5,5,71,x", "2,0,1,,,80,"), file.path(root, "a.csv"))
  workspace <- app_workspace(root)
  state <- app_bind_start(workspace, "file:a.csv")
  states <- vapply(state$columns, function(column) column$state, "")
  expect_identical(states, c("matched", "matched", "matched", "ambiguous", "ambiguous", "unused", "unused"))
  weight <- state$columns[[6]]
  expect_identical(weight[c("changes", "subjects", "blank", "distinct")], list(changes = 1L, subjects = 2L, blank = 0L, distinct = 3L))
  expect_identical(vapply(state$suggestions, function(one) one$column, ""), c("DV", "CONC"))
  expect_true("/event_codes" %in% vapply(state$open, function(one) one$field, ""))
  expect_true(part_of(state, "events")$needed)
  expect_false(part_of(state, "route")$needed)
  expect_identical(refused(app_bind_guide(workspace, "file:a.csv", "data-binding", state$document,
    sent(part = "columns", values = list(id = "ID", time = "TIME", evid = "")))), "BAD_PART")
})

test_that("a value is checked before the document changes", {
  workspace <- guide_workspace()
  text <- as.character(mixed_profile())
  edit <- function(...) app_bind_guide(workspace, mixed, "data-binding", text, sent(...))
  said <- function(...) tryCatch(edit(...), error = conditionMessage)
  expect_match(said(part = "route", values = list(column = "NOPE", codes = list())), "no column named `NOPE`")
  expect_match(said(part = "route", values = list(column = "ROUTE", codes = list(list(code = "PO", meaning = "oral")))), "`oral` is none of")
  expect_match(said(part = "route", values = list(column = "", codes = list())), "Column: this is needed")
  expect_match(said(part = "events", values = list(codes = list(list(code = "0", meaning = "observation")), default_route = "system('x')")), "one of")
  expect_match(said(part = "covariate", values = list(column = "DUR", unit = list(source = "h"), lower = "low", missing = list(policy = "forbidden"))), "give a number")
  expect_match(said(part = "flags", values = list(mdv = list(true = list("1"), false = list("1")))), "as true and as false")
  expect_match(said(part = "order", values = list(dose = 1.5)), "whole number")
  expect_match(said(part = "dose_tag", values = list(column = "FORM", levels = list(list(code = "TAB", meaning = "t")), missing = list(policy = "forbidden"))), "already declared")
  expect_identical(refused(edit(part = "nothing")), "BAD_PART")
  expect_identical(refused(edit(part = "covariate", remove = TRUE)), "BAD_PART")
  expect_identical(refused(app_bind_guide(workspace, mixed, "data-binding", text, "{")), "BAD_JSON")
  expect_identical(refused(app_bind_guide(workspace, mixed, "data-binding", text, "1")), "BAD_PART")
  expect_identical(refused(app_bind_guide(workspace, mixed, "data-binding", "{")), "BAD_JSON")
  expect_identical(refused(app_bind_guide(workspace, mixed, "data-binding", "{\"schema_version\": \"x\"}")), "BAD_DOCUMENT")
})

test_that("a column's name is a name, whatever it says", {
  root <- withr::local_tempdir()
  writeLines(c("quit(status = 1),TIME,EVID", "1,0,0"), file.path(root, "odd.csv"))
  workspace <- app_workspace(root)
  start <- app_bind_start(workspace, "file:odd.csv")
  state <- app_bind_guide(workspace, "file:odd.csv", "data-binding", start$document,
    sent(part = "columns", values = list(id = "quit(status = 1)", time = "TIME", evid = "EVID")))
  expect_identical(jsonlite::fromJSON(state$document)$columns$id, "quit(status = 1)")
  expect_match(state$code, "id = `quit(status = 1)`", fixed = TRUE)
})

test_that("entries are added, renamed and removed", {
  workspace <- guide_workspace()
  text <- as.character(mixed_profile())
  entries <- function(state, key = "dose_tag") vapply(part_of(state, key)$entries, function(one) one$entry, "")
  values <- through_json(part_of(app_bind_guide(workspace, mixed, "data-binding", text), "dose_tag")$entries[[1]]$values)
  values$id <- "product"
  renamed <- app_bind_guide(workspace, mixed, "data-binding", text, sent(part = "dose_tag", entry = "FORM", values = values))
  expect_identical(entries(renamed), "product")
  removed <- app_bind_guide(workspace, mixed, "data-binding", renamed$document, sent(part = "dose_tag", entry = "product", remove = TRUE))
  expect_length(part_of(removed, "dose_tag")$entries, 0L)
  expect_null(jsonlite::fromJSON(removed$document)$dose_tag_columns)
  without <- app_bind_guide(workspace, mixed, "data-binding", text, sent(part = "route", remove = TRUE))
  expect_identical(vapply(without$open, function(one) one$field, ""), "/default_route")

  request <- mantralite:::read_text(extdata("adppk/pooled.request.json"))
  state <- app_bind_guide(workspace, pool, "adppk-import", request, sent(part = "unit_column", entry = "time", remove = TRUE))
  expect_identical(jsonlite::fromJSON(state$document)$units$time$stated, list(by = "metadata", reference = "pool-spec"))
  state <- app_bind_guide(workspace, pool, "adppk-import", request, sent(part = "imputed", entry = "WTBLI", remove = TRUE))
  expect_length(part_of(state, "imputed")$entries, 0L)
  state <- app_bind_guide(workspace, pool, "adppk-import", request, sent(part = "units",
    values = list(time = list(source = "h"), amount_unit = list(source = "mg"), rate_unit = list(source = "mg/h"), reference = "pool-spec")))
  expect_identical(jsonlite::fromJSON(state$document)$units$time$stated$by, "column")
})

test_that("a part that says more than its form is not changed by it", {
  workspace <- guide_workspace()
  text <- as.character(binding_field(mixed_profile(), "/steady_state", list(codes = list(`0` = "none"))))
  state <- app_bind_guide(workspace, mixed, "data-binding", text)
  expect_identical(unlist(state$advanced), "steady_state")
  expect_match(part_of(state, "steady_state")$locked, "says more than this form can show")
  expect_null(part_of(state, "units")$locked)
  expect_identical(refused(app_bind_guide(workspace, mixed, "data-binding", text, sent(part = "steady_state", remove = TRUE))), "PART_LOCKED")
  kept <- app_bind_guide(workspace, mixed, "data-binding", text, sent(part = "order", values = list(dose = 1)))
  expect_identical(jsonlite::fromJSON(kept$document)$steady_state$codes, list(`0` = "none"))
  expect_match(kept$code, "binding_field")
})

test_that("a document made for another file says which columns are gone", {
  workspace <- guide_workspace()
  state <- app_bind_guide(workspace, "file:book.csv", "data-binding", as.character(mixed_profile()))
  expect_true("ROUTE" %in% unlist(state$lost))
  expect_null(state$code)
  expect_length(part_of(state, "route")$entries, 1L)
  expect_null(part_of(state, "route")$locked)
})

test_that("records are previewed, their files kept, and nothing is added", {
  skip_on_cran()
  skip_without_cli()
  workspace <- guide_workspace()
  done <- app_bind_preview(workspace, mixed, "data-binding", as.character(mixed_profile()), limit = 3L)
  expect_identical(c(done$total, length(done$records), done$source_rows), c(4L, 3L, 4L))
  expect_identical(done$records[[2]]$value, 1.25)
  expect_null(done$assessment)
  expect_match(app_bind_result(workspace, done$id, "events.json")$text, "records")
  expect_identical(refused(app_bind_result(workspace, done$id, "../events.json")), "NO_PREVIEW")
  next_one <- app_bind_preview(workspace, pool, "adppk-import", mantralite:::read_text(extdata("adppk/pooled.request.json")))
  expect_identical(next_one$assessment$adam_conformance, "not_evaluated")
  expect_identical(next_one$total, 41L)
  expect_match(app_bind_result(workspace, next_one$id, "normalized.csv")$text, "MANTRA_SUBJECT")
  expect_identical(refused(app_bind_result(workspace, done$id, "events.json")), "NO_PREVIEW")
  expect_identical(refused(app_bind_preview(workspace, "file:book.csv", "data-binding", as.character(mixed_profile()))), "BIND_FAILED")
})

test_that("an ADPPK table is added with its normalized table, and a refused one is not", {
  skip_on_cran()
  skip_without_cli()
  workspace <- guide_workspace()
  app_quiet(mantra_project_init(file.path(workspace$root, "study"), name = "study", progress = FALSE))
  workspace <- app_workspace(workspace$root)
  pid <- workspace$projects[[1]]$id
  path <- workspace$projects[[1]]$path
  request <- mantralite:::read_text(extdata("adppk/pooled.request.json"))
  files <- function() sort(list.files(path, recursive = TRUE))
  before <- files()
  wrong <- as.character(adppk_analytes(mantra_adppk(extdata("adppk/pooled.adppk.csv"), template = request), DVID,
    endpoints = c(PARENT = "PARENT"), replace = TRUE))
  refusal <- tryCatch(app_bind(workspace, pid, pool, wrong, "pool", "adppk-import"), error = identity)
  expect_s3_class(refusal, "mantra_app_refusal")
  expect_match(conditionMessage(refusal), "METABOLITE")
  expect_identical(files(), before)
  added <- app_bind(workspace, pid, pool, request, "pool", "adppk-import")
  expect_identical(c(added$subjects, added$source_rows, added$records), c(4L, 25L, 41L))
  expect_identical(added$assessment$semantic_binding, "passed")
  expect_match(added$code, "source = \"normalized.csv\", binding = \"resolved.binding.json\"", fixed = TRUE)
  stored <- vapply(list.files(path, recursive = TRUE, full.names = TRUE), function(file) any(grepl("MANTRA_SUBJECT,", readLines(file, warn = FALSE))), TRUE)
  expect_true(any(stored))
})
