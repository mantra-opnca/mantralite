records <- book_records()

test_that("columns are selected by name, in backticks, as strings and in bulk", {
  odd <- data.frame(`Patient no.` = "1", MIN = 0, TYPE = "S", check.names = FALSE)
  time_column <- "MIN"
  binding <- mantra_binding(odd, profile_id = "p") |>
    binding_columns(id = `Patient no.`, time = tidyselect::all_of(time_column), evid = "TYPE")
  expect_identical(binding$profile$columns, list(id = "Patient no.", time = "MIN", evid = "TYPE"))
  bulk <- mantra_binding(records, profile_id = "p") |> binding_columns(tidyselect::all_of(c(id = "PT", time = "MIN")))
  expect_identical(bulk$profile$columns, list(id = "PT", time = "MIN"))
})

test_that("an absent, a repeated and an ambiguous column are named", {
  binding <- mantra_binding(records, profile_id = "p")
  expect_error(binding_columns(binding, id = SUBJ), "`id`.*SUBJ.*`PT`", class = "mantra_binding_error")
  expect_error(binding_columns(binding, id = c(PT, MIN)), "takes one column; this selects `PT`, `MIN`")
  expect_error(binding_columns(binding, id = PT, id = MIN), "`id` is given more than one column")
  expect_error(binding_columns(binding, subject = PT), "`subject` is not a role")
  twice <- stats::setNames(data.frame("1", 0, 1), c("ID", "DV", "DV"))
  expect_error(binding_columns(mantra_binding(twice, profile_id = "p"), dv = DV), "more than one column named `DV`")
  expect_identical(binding_columns(mantra_binding(twice, profile_id = "p"), id = ID)$profile$columns$id, "ID")
})

test_that("a repeated declaration changes nothing and another needs replace", {
  once <- book_profile()
  again <- once |> binding_columns(id = PT) |> binding_covariate(WT, unit = "kg", missing = "forbidden") |>
    binding_events(c(D = "dose", S = "observation"))
  expect_identical(as.character(again), as.character(once))
  expect_error(binding_columns(once, id = TYPE), "already declared as \"PT\"; use `replace = TRUE`")
  expect_identical(binding_columns(once, id = TYPE, replace = TRUE)$profile$columns$id, "TYPE")
  expect_error(binding_covariate(once, WT, unit = "kg", lower = 30, missing = "forbidden"), "covariate `WT` is already declared")
  changed <- binding_covariate(once, WT, unit = "kg", lower = 30, missing = "forbidden", replace = TRUE)
  expect_length(changed$profile$covariate_columns, 1L)
  expect_error(binding_units(once, time = "h"), "`time` is already declared")
})

test_that("codes are text and stay arrays of one", {
  binding <- binding_flags(mantra_binding(records, profile_id = "p"), mdv = binding_flag(true = 1, false = "0", blank = "false"))
  expect_identical(profile_of(binding)$mdv_mapping, list(true_values = list("1"), false_values = list("0"), blank_is_false = TRUE))
  expect_match(as.character(binding), "\"true_values\": \\[\\s+\"1\"\\s+\\]")
  expect_error(binding_flag("1", c("0", "1")), "`1` is given as true and as false")
  expect_error(binding_flag(character(), "0"), "at least one code")
  expect_error(binding_flags(binding, dv = flag_01()), "the roles are `mdv` and `cens`")
  expect_error(binding_flags(binding, cens = "1"), "is a `binding_flag")
  expect_error(binding_events(binding, c("observation")), "named vector")
  expect_error(binding_events(binding, c(A = "dose", A = "other")), "gives the code `A` twice")
  expect_error(binding_events(binding, c(A = "sample")), "`sample` is none of")
  expect_error(binding_events(binding, c(A = "dose"), default_route = "oral"), "`default_route` is one of")
})

test_that("the book's profile has the numbers of its reference", {
  profile <- profile_of(book_profile())
  expect_identical(profile$units$time$factor, 1 / 60)
  expect_identical(profile$units$concentration, list(source_unit = "ng/mL", canonical_unit = "mg/L", factor = 0.001))
  expect_match(as.character(book_profile()), "0.016666666666666666", fixed = TRUE)
  # As a list it has every digit, and the bytes it was made with.
  listed <- as.list(book_profile())
  expect_identical(listed$units$time$factor, 1 / 60)
  expect_identical(mantralite:::result_json(listed), as.character(book_profile()))
})

test_that("units are checked", {
  expect_output(print(binding_unit("min", "h", factor = 1 / 60)), "min to h, times 0.0166666")
  expect_output(print(binding_unit("mg")), "^mg$")
  expect_error(binding_unit("mg", "g", factor = -1), "positive number")
  expect_error(binding_unit(""), "UCUM")
  expect_error(binding_units(mantra_binding(records, profile_id = "p"), time = 1), "`time` is a unit")
  expect_identical(mantralite:::tidy_factor(0.0010000000000000002), 0.001)
  expect_identical(mantralite:::tidy_factor(1 / 60), 1 / 60)
  binding <- mantra_binding(mixed_records(), profile_id = "p")
  expect_error(binding_observation_units(binding, DVU, list(a = binding_unit("a", "b", factor = 1), b = "c")), "different units: `b`, `c`")
  expect_error(binding_observation_units(binding, DVU, "mg"), "named list")
})

test_that("covariates, series and dose tags say their type and their missing values", {
  visits <- data.frame(ID = "1", SEX = "F", WT = "", VISIT = "1", FORM = "T")
  binding <- mantra_binding(visits, profile_id = "p")
  expect_error(binding_covariate(binding, WT, unit = "kg"), "how `WT` treats a missing value")
  expect_error(binding_covariate(binding, WT, missing = "forbidden"), "needs a `unit`")
  expect_error(binding_covariate(binding, SEX, levels = c(F = "female"), lower = 1, missing = "forbidden"), "only a number has limits")
  expect_error(binding_dose_tag(binding, FORM, missing = "forbidden"), "needs its `levels`")
  profile <- profile_of(binding |>
    binding_covariate(WT, unit = binding_unit("g", "kg", factor = 0.001), missing = c("<blank>" = "not_measured", "-99" = "not_measured")) |>
    binding_covariate(SEX, levels = c("F", "M"), missing = "forbidden") |>
    binding_series(VISIT, occurrence = flag_01(), missing = "forbidden") |>
    binding_dose_tag(FORM, id = "product", levels = c("T", "S"), missing = c("." = "unknown")))
  weight <- profile$covariate_columns[[1]]
  expect_identical(weight$missing_codes, stats::setNames(list("not_measured", "not_measured"), c("", "-99")))
  expect_identical(weight$declaration$missingness, list(policy = "explicit_states", states = list("not_measured")))
  expect_identical(weight$declaration$value$unit, "kg")
  # An ordinary covariate needs its codes written, a tag whose codes are its levels does not.
  expect_identical(profile$covariate_columns[[2]]$level_codes, list(F = "F", M = "M"))
  expect_null(profile$dose_tag_columns[[1]]$level_codes)
  expect_identical(profile$dose_tag_columns[[1]]$declaration$id, "product")
  expect_identical(profile$series_columns[[1]]$declaration$value, list(type = "marker"))
})

test_that("doses, results, order and other fields are declared", {
  doses <- data.frame(ID = "1", CMT = "1", SS = "0", II = "12", ADDL = "2", DIR = "L", HI = "9")
  binding <- mantra_binding(doses, profile_id = "p") |>
    binding_compartment(CMT, codes = c("1" = "extravascular")) |>
    binding_repeats(count = ADDL, interval = II) |>
    binding_steady_state(SS, codes = c("0" = "none", "1" = "replace"), interval = II, history = "held_at_record") |>
    binding_censoring(DIR, codes = c(L = "left"), uloq = HI) |>
    binding_order(observation = 0, dose = 1) |>
    binding_field("/state_start/rule", "earliest_record") |>
    binding_field("/missing_tokens", c("", "."))
  profile <- profile_of(binding)
  expect_identical(profile$columns, list(compartment = "CMT", addl = "ADDL", ii = "II", ss = "SS", cens_direction = "DIR", uloq = "HI"))
  expect_identical(profile$event_priorities, list(dose = 1L, observation = 0L))
  expect_identical(profile$missing_tokens, list("", "."))
  expect_identical(profile$state_start, list(rule = "earliest_record"))
  expect_identical(profile$steady_state$history, "held_at_record")
  expect_error(binding_order(binding, dose = 1.5), "whole number")
  expect_error(binding_field(binding, "state_start", 1), "JSON pointer")
  expect_error(binding_field(binding, "/covariate_columns/0/column", "X"), "inside an array")
  route <- binding_route(mantra_binding(doses, profile_id = "p"), CMT, codes = c("1" = "bolus"), default = "infusion")
  expect_identical(route$profile$default_route, "infusion")
})

test_that("a declaration is cleared with what belongs to it", {
  cleared <- binding_clear(mixed_profile(), "route", "FORM", "mdv")
  expect_null(cleared$profile$columns$route)
  expect_null(cleared$profile$route_mappings)
  expect_null(cleared$profile$dose_tag_columns)
  expect_null(cleared$profile$mdv_mapping)
  expect_null(binding_clear(mixed_profile(), "/units/time")$profile$units$time)
  expect_null(binding_clear(book_profile(), "default_route")$profile$default_route)
  expect_error(binding_clear(cleared, "route"), "nothing named `route`")
  both <- binding_series(book_profile(), WT, unit = "kg", missing = "forbidden")
  expect_error(binding_clear(both, "WT"), "more than one declaration")
  expect_null(binding_clear(both, "/series_columns")$profile$series_columns)
})

test_that("what is left to declare is listed", {
  start <- mantra_binding(records, profile_id = "p")
  expect_named(mantralite:::binding_unresolved(start), c("/columns/id", "/columns/time", "/columns/evid", "/event_codes",
    "/units/time", "/units/amount", "/units/concentration", "/units/rate"))
  open <- mantralite:::binding_unresolved(binding_events(start, c(S = "observation", D = "dose", R = "reset")))
  expect_true(all(c("/columns/dv", "/columns/amt", "/default_route", "/resets") %in% names(open)))
  expect_named(mantralite:::binding_unresolved(binding_clear(book_profile(), "lloq")), "/columns/lloq")
  expect_length(mantralite:::binding_unresolved(book_profile()), 0L)
  expect_output(print(start), "still to declare:.*the column for `id`")
  expect_output(print(book_profile()), "nothing left to declare")
  expect_output(print(mixed_profile()), "FORM: tablet, solution; no missing values")
  expect_error(binding_preview(start, records), "does not yet declare")
})

test_that("an unfinished check lists codes and lost columns without MANTRA", {
  withr::local_options(mantralite.executable = NULL)
  local_replaced(list(rust_run = function(...) stop("MANTRA was run")))
  start <- mantra_binding(records, profile_id = "p") |> binding_columns(evid = TYPE) |> binding_events(c(S = "observation"))
  checked <- binding_check(start, records)
  expect_false(checked$passed)
  expect_identical(checked$unmapped$code, "D")
  expect_output(print(checked), "D in TYPE \\(1 rows\\)")
  lost <- binding_check(book_profile(), records[setdiff(names(records), "MISS")])
  expect_identical(lost$findings$code, "missing_column")
  expect_match(lost$findings$message, "`MISS`")
})

test_that("codes are counted on the rows where they are read", {
  codes <- binding_codes(mixed_profile(), mixed_records())
  expect_identical(codes$code[codes$field == "endpoint"], c("1", "2"))
  expect_identical(codes$meaning[codes$field == "FORM"], c("solution", "tablet"))
  expect_false(anyNA(codes$meaning))
  other <- mixed_records()
  other$FORM[[4]] <- "CAP"
  expect_identical(subset(binding_codes(mixed_profile(), other), is.na(meaning))$code, "CAP")
  expect_error(binding_codes(mixed_profile(), other["ID"]), "no column named")
})

test_that("a profile becomes R code that makes it again", {
  for (case in list(list(book_profile(), records), list(mixed_profile(), mixed_records()))) {
    code <- binding_code(case[[1]], as.name("d"))
    expect_no_match(code, "binding_field")
    expect_identical(unordered(profile_of(run_copied(code, case[[2]]))), unordered(profile_of(case[[1]])))
  }
  expect_match(binding_code(book_profile(), "my \"data\".csv"), "mantra_binding(\"my \\\"data\\\".csv\"", fixed = TRUE)
  expect_match(binding_code(book_profile()), "factor = 1 / 60", fixed = TRUE)
  # A field without a function of its own is written by its pointer, and a name that is code is a name.
  odd <- data.frame(`system("x")` = 1, MIN = 0, check.names = FALSE)
  extra <- mantra_binding(odd, profile_id = "p") |> binding_columns(id = tidyselect::all_of("system(\"x\")")) |>
    binding_field("/conventions", list(set = "nonmem", codes = mantra_array("a"), none = mantra_object(), missing = mantra_null()))
  code <- binding_code(extra, as.name("d"))
  expect_match(code, "id = `system(\"x\")`", fixed = TRUE)
  expect_match(code, "binding_field")
  expect_true(mantralite:::same_part(run_copied(code, odd)$profile, extra$profile))
  expect_error(binding_code(mantra_binding(profile = as.character(extra)), "x.csv"), "give the data")
})

test_that("a profile is reopened with the fields no function covers", {
  text <- as.character(binding_field(book_profile(), "/state_start", list(rule = "earliest_record")))
  path <- withr::local_tempfile(lines = text, fileext = ".json")
  for (held in list(path, text, as.list(book_profile()) |> c(list(state_start = list(rule = "earliest_record"))), jsonlite::fromJSON(text, simplifyVector = FALSE))) {
    opened <- mantra_binding(records, profile = held)
    expect_identical(unordered(profile_of(opened)), unordered(jsonlite::fromJSON(text, simplifyVector = FALSE)))
  }
  # Without the data a name is taken as written.
  blind <- binding_columns(mantra_binding(profile = path), nominal_time = NOMTIME, route = "RT")
  expect_identical(blind$profile$columns$nominal_time, "NOMTIME")
  expect_error(binding_columns(blind, dur = tidyselect::all_of("D")), "give the data")
  expect_error(mantra_binding(records, profile = "{\"schema_version\": \"other\"}"), "`other` document")
  expect_error(mantra_binding(records, profile = "nowhere.json"), "no file `nowhere.json`")
  expect_error(mantra_binding(records, profile = "{"), "not JSON")
  expect_error(mantra_binding(records, profile = 1), "is a path")
  expect_error(mantra_binding(), "give the `data`")
  expect_error(mantra_binding(records), "profile_id")
  expect_error(mantra_binding("nowhere.csv"), "no file")
  expect_error(mantra_binding(1, "p"), "file's path or a data frame")
  expect_output(print(mantra_binding(records["PT"], profile = path)), "not in the data: MIN")
})

test_that("a profile holds no rows of the data", {
  secret <- records
  secret$PT <- "PARTICIPANT-NAME"
  expect_no_match(paste(utils::capture.output(str(unclass(book_profile(secret)))), collapse = ""), "PARTICIPANT-NAME")
})

test_that("a dictionary describes a table with its labels", {
  trial <- data.frame(SUBJ = c("001", "002", "002"), AGE = c(40, NA, 50), ARM = factor(c("b", "a", "a")), DV = c(" 1", "", "2"))
  attr(trial$SUBJ, "label") <- "Subject identifier"
  attr(trial$AGE, "units") <- "a"
  attr(trial$AGE, "labels") <- c(Forty = 40)
  found <- binding_dictionary(trial, dictionary = data.frame(column = "DV", label = "Result", units = NA))
  expect_identical(found$role, c("id", NA, NA, "dv"))
  expect_identical(found$basis, c("label", NA, NA, "name"))
  expect_identical(found$blank, c(0L, 1L, 0L, 1L))
  expect_identical(found$units, c(NA, "a", NA, NA))
  expect_identical(found$label[[4]], "Result")
  expect_identical(found$values[[1]], c("002" = 2L, "001" = 1L))
  expect_match(found$note[[2]], "stored values, not the labels")
  expect_match(found$note[[3]], "written as the labels")
  expect_match(found$note[[4]], "begin or end with a space")
  expect_error(binding_dictionary(trial, data.frame(column = "X")), "`X`, which the data do not have")
  expect_error(binding_dictionary(trial, "x"), "data frame with the column")
  path <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(data.frame(ID = c("001", "002"), N = 1:2, E = NA), path, row.names = FALSE, na = "")
  expect_identical(binding_dictionary(path)$class, c("character", "numeric", "blank"))
})

test_that("special missing values are noticed", {
  skip_if_not_installed("haven")
  tagged <- data.frame(WT = c(70, haven::tagged_na("a"), haven::tagged_na("b")), HT = c(1, NA, NA))
  found <- binding_dictionary(tagged)
  expect_match(found$note[[1]], "special missing values are written as blank cells")
  expect_true(is.na(found$note[[2]]))
})

test_that("suggestions are reviewed before they are accepted", {
  trial <- data.frame(ID = 1, TIME = 0, EVID = 0, DV = 1, CONC = 2, MDV = 0)
  start <- mantra_binding(trial, profile_id = "p") |> binding_columns(time = TIME)
  found <- binding_suggest(start, trial)
  expect_identical(found$role, c("id", "evid", "dv", "dv", "mdv"))
  expect_identical(found$conflict[found$role == "dv"], c("also CONC", "also DV"))
  expect_null(start$profile$columns$id)
  expect_error(binding_accept(start, found), "more than one column is suggested for `dv`")
  kept <- binding_accept(start, found[found$column != "CONC", ])
  expect_identical(kept$profile$columns, list(time = "TIME", id = "ID", evid = "EVID", dv = "DV", mdv = "MDV"))
  expect_identical(binding_accept(start, found[0, ]), start)
  expect_error(binding_accept(start, "ID"), "rows of `binding_suggest")
})
