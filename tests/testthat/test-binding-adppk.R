pool <- extdata("adppk/pooled.adppk.csv")
template <- extdata("adppk/pooled.request.json")

test_that("a request is written from nothing as the reference has it", {
  on <- function(true, false, ...) binding_flag(true, false, ...)
  request <- mantra_adppk(pool, request_id = "demo-pool", dataset = "ADPPKPOOL",
      metadata = c("pool-spec" = "Synthetic pooled dataset specification, version 1"), missing_tokens = c("", ".")) |>
    adppk_identity(study = STUDYID, subject = USUBJID, record_sequence = RECSEQ) |>
    adppk_time(AFRLT, origin = "first_exposure") |>
    adppk_events(EVID, codes = c("0" = "observation", "1" = "dose"), sequence = c("observation", "dose", "infusion")) |>
    adppk_analytes(DVID, endpoints = c(PARENT = "PARENT", METABOLITE = "METABOLITE"), sequence = c("PARENT", "METABOLITE")) |>
    adppk_results(DV, missing_flag = MDV, missing = on("1", "0"), dose_row_placeholders = "0") |>
    adppk_limit("below", flags = list(BLQFL = on("Y", "N", blank = "false")), limit = ALLOQ, missing_flag = "accept", placeholder = "0") |>
    adppk_limit("above", flags = list(ALQFL = on("Y", "N", blank = "false")), limit = AULOQ, missing_flag = "accept") |>
    adppk_exclusion(EXCLF, codes = on("Y", "N"), reason = EXCLFCOM) |>
    adppk_doses(AMT, on_observation_rows = "annotation", rate = RATE, duration = DOSEDUR, read = "duration", count = ADDL, interval = II) |>
    adppk_route(ROUTE, codes = c(INTRAVENOUS = "intravenous", ORAL = "extravascular")) |>
    adppk_units(time = "h", amount_unit = "mg", rate_unit = "mg/h", reference = "pool-spec") |>
    adppk_unit_column("time", RLTU, codes = "HOURS") |>
    binding_observation_units(AVALU, conversions = list("ng/mL" = binding_unit("ng/mL", "mg/L", factor = 0.001),
      "ug/mL" = binding_unit("ug/mL", "mg/L", factor = 1))) |>
    binding_covariate(WTBL, unit = "kg", missing = "forbidden") |>
    binding_covariate(STUDYID, id = "STUDY", levels = c("DEMO-201", "DEMO-202"), missing = "forbidden") |>
    binding_series(OCC, levels = c("1", "2", "3"), missing = "forbidden") |>
    binding_dose_tag(FORM, levels = c(SOLUTION = "solution", TABLET = "tablet", CAPSULE = "capsule"), missing = "forbidden") |>
    adppk_retain(DVIDN, DOSEA, ROUTEN, FORMN) |>
    adppk_imputed(WTBLI, applies_to = WTBL, codes = on("Y", "N"))
  expect_length(mantralite:::binding_unresolved(request), 0L)
  reference <- mantra_adppk(pool, template = template)
  expect_true(mantralite:::same_part(request$profile, reference$profile))
  expect_identical(unordered(profile_of(reference)), unordered(jsonlite::fromJSON(template, simplifyVector = FALSE)))
  code <- binding_code(reference, pool)
  expect_no_match(code, "binding_field")
  again <- run_copied(code, NULL)
  expect_true(mantralite:::same_part(again$profile, reference$profile))
})

test_that("a template is revised and keeps its other policies", {
  request <- mantra_adppk(pool, template = template)
  same <- adppk_identity(request, study = STUDYID, subject = USUBJID, record_sequence = RECSEQ, key = "study_and_subject", separator = "/")
  expect_identical(as.character(same), as.character(request))
  expect_error(adppk_identity(request, study = STUDYID, subject = USUBJID), "already declared")
  one <- adppk_identity(request, study = STUDYID, subject = USUBJID, key = "subject", replace = TRUE)
  expect_identical(one$profile$identity$key, list(rule = "subject"))
  expect_output(print(request), "results: DV.*below the limit: BLQFL at ALLOQ, also where the missing flag is raised")
  expect_output(print(one), "participant: USUBJID")
})

test_that("a request says what is left and what is wrong", {
  start <- mantra_adppk(pool, request_id = "p")
  expect_true(all(c("/source/dataset", "/source/metadata", "/identity", "/dosing/route") %in% names(mantralite:::binding_unresolved(start))))
  expect_error(adppk_units(start, time = "h", reference = "spec"), "none of the metadata documents")
  expect_error(adppk_unit_column(start, "time", RLTU, codes = "H"), "declare the unit of time")
  expect_error(adppk_doses(start, AMT, rate = RATE, duration = DOSEDUR), "which of `rate` and `duration`")
  expect_error(adppk_doses(start, AMT, count = ADDL), "both `count` and `interval`")
  expect_error(adppk_route(start), "one `route` for every dose")
  expect_error(adppk_events(start, EVID, codes = c("0" = "observation"), sequence = "sample"), "`sample` is no kind of record")
  expect_error(adppk_analytes(start, DVID, endpoints = c(A = "A"), sequence = "B"), "`B` is none of the endpoints")
  expect_error(adppk_limit(start, "below", flags = binding_flag("Y", "N"), limit = ALLOQ, missing_flag = "accept"), "named list")
  expect_error(adppk_limit(start, "below", flags = list(NOPE = binding_flag("Y", "N")), limit = ALLOQ, missing_flag = "accept"), "no column named `NOPE`")
  expect_error(binding_columns(start, id = USUBJID), "ADPPK request is edited with")
  expect_error(adppk_time(book_profile(), MIN, origin = "x"), "start one with `mantra_adppk")
  expect_error(adppk_time(list(), MIN, origin = "x"), "the first argument is a profile")
  expect_error(mantra_adppk(pool, template = as.character(book_profile())), "writes `mantra.adppk-import")
  expect_error(mantra_adppk(), "give the `data`")
  expect_error(mantra_adppk(data.frame(A = 1)), "request_id")
})

test_that("the other ways to say a request are written", {
  start <- mantra_adppk(pool, request_id = "p", metadata = c(spec = "One"))
  request <- start |> adppk_route(route = "extravascular") |>
    adppk_units(time = "h", observation = binding_unit("ng/mL", "mg/L", factor = 0.001), reference = "spec") |>
    adppk_time(AFRLT, origin = "first_exposure", nominal = RECSEQ, nominal_rows = "observations") |>
    adppk_results(DV, MDV, flag_01(), copy = DOSEA, tolerance = 0.01) |>
    adppk_limit("below", list(BLQFL = binding_flag("Y", "N")), ALLOQ, "refuse", placeholder = "<limit>") |>
    adppk_doses(AMT, rate = RATE) |>
    adppk_events(EVID, c("0" = "observation", "3" = "reset"), sequence = "observation", ties = "record_sequence", resets = "zero") |>
    adppk_inactive(II, codes = c("0", "."))
  profile <- profile_of(request)
  expect_identical(profile$dosing$route, list(from = "every", route = "extravascular"))
  expect_identical(profile$dosing$infusion, list(from = "rate", column = "RATE"))
  expect_identical(profile$observations$below_limit$on_flag$placeholder, list(kind = "limit"))
  expect_identical(profile$inactive_columns[[1]]$inactive_codes, list("0", "."))
  expect_error(adppk_inactive(request, II, codes = "1"), "already declared")
  expect_true(mantralite:::same_part(run_copied(binding_code(request, pool), NULL)$profile, request$profile))
  expect_output(print(request), "route: extravascular")
})
