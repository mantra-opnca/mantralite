# The acceptance cases of issue #29 on MANTRA's own answers.
states <- function(records) c(table(records$state))

test_that("the book's nine rows give its twelve records", {
  skip_without_cli()
  records <- book_records()
  profile <- book_profile()
  expect_true(binding_check(profile, records)$passed)
  found <- binding_preview(profile, records, kinds = NULL)
  expect_identical(states(found), c(censored_observation = 1L, covariate_value = 1L, dose = 1L, excluded_observation = 1L,
    missing_observation = 1L, observation = 5L, series_event = 2L))
  expect_identical(found$value[found$state == "observation" & found$time == 8], 1.072)
  expect_identical(found$lloq[found$state == "censored_observation"], 0.1)
  expect_identical(found$reason[found$state == "excluded_observation"], "damaged tube")
  expect_identical(found$source_row[found$state == "dose"], 2L)
  # The list passes through the existing wrapper with every digit.
  as_list <- mantra_bind_data(records, binding = as.list(profile), progress = FALSE)
  path <- file.path(withr::local_tempdir(), "binding.json")
  binding_write(profile, path, data = records)
  as_file <- mantra_bind_data(records, binding = path, progress = FALSE)
  expect_identical(as.character(as_list), as.character(as_file))
  expect_error(binding_write(profile, path, data = records), "overwrite = TRUE")
})

test_that("two records in one place are refused and nothing is written", {
  skip_without_cli()
  tied <- book_records()
  tied$SEQ[[2]] <- "0"
  checked <- binding_check(book_profile(), tied)
  expect_false(checked$passed)
  expect_match(checked$findings$message, "duplicate explicit event order at time 0")
  path <- file.path(withr::local_tempdir(), "binding.json")
  writeLines("before", path)
  refusal <- expect_error(binding_write(book_profile(), path, data = tied, overwrite = TRUE), "was not written", class = "mantra_binding_error")
  expect_false(refusal$check$passed)
  expect_identical(readLines(path), "before")
  expect_error(binding_preview(book_profile(), tied), "duplicate explicit event order", class = "mantra_binding_refused")
})

test_that("the package's study is the same from its file and a data frame", {
  skip_without_cli()
  path <- extdata("study/study.csv")
  study <- utils::read.csv(path, colClasses = c(ID = "character"))
  build <- function(data) {
    mantra_binding(data, profile_id = "study") |>
      binding_columns(id = ID, time = TIME, evid = EVID, amt = AMT, dv = DV, mdv = MDV, cens = CENS, lloq = LLOQ) |>
      binding_events(c("0" = "observation", "1" = "dose"), default_route = "extravascular") |>
      binding_flags(mdv = flag_01(), cens = flag_01()) |>
      binding_units(time = "h", amount = "mg", concentration = "mg/L", rate = "mg/h") |>
      binding_covariate(WT, unit = "kg", lower = 30, upper = 200, missing = "forbidden")
  }
  shipped <- mantra_binding(path, profile = extdata("study/binding.json"))
  expect_true(mantralite:::same_part(build(path)$profile, shipped$profile))
  from_file <- binding_preview(build(path), path, kinds = NULL)
  expect_identical(states(from_file), c(censored_observation = 20L, covariate_value = 48L, dose = 48L, observation = 412L))
  expect_identical(binding_preview(build(study), study, kinds = NULL), from_file)

  # What goes wrong is said at its field or its row.
  failing <- function(change, profile = build(study)) {
    other <- study
    other <- change(other)
    found <- binding_check(profile, other)
    expect_false(found$passed)
    paste(found$findings$message, collapse = "\n")
  }
  expect_match(failing(function(x) stats::setNames(x, sub("^CENS$", "BLQ", names(x)))), "no column named `CENS`")
  expect_match(failing(function(x) { x$CENS[[2]] <- 2; x }), "CENS|cens")
  expect_match(failing(function(x) { x$WT[[2]] <- 99; x }), "WT")
  expect_match(failing(function(x) { x$DV[x$EVID == 0 & x$CENS == 0][[1]] <- NA; x }), "DV|dv|missing")
  wrong <- build(study) |> binding_field("/units/concentration", binding_unit("ng/mL", "mg/L", factor = 2), replace = TRUE)
  expect_match(failing(identity, wrong), "factor|unit")
})

test_that("mixed doses and two assays give the four records", {
  skip_without_cli()
  found <- binding_preview(mixed_profile(), mixed_records())
  expect_identical(found$state, c("dose", "observation", "censored_observation", "dose"))
  expect_identical(found$order, 0:2 |> append(0L, 0L))
  expect_identical(found$route, c("extravascular", NA, NA, "iv"))
  expect_identical(found$endpoint, c(NA, "PARENT", "METABOLITE", NA))
  expect_identical(c(found$value[[2]], found$lloq[[3]], found$duration[[4]]), c(1.25, 0.002, 2))
  expect_identical(found$tags, c("FORM = tablet", NA, NA, "FORM = solution"))

  failing <- function(column, row, value, profile = mixed_profile()) {
    other <- mixed_records()
    other[[column]][[row]] <- value
    found <- binding_check(profile, other)
    expect_false(found$passed)
    found
  }
  expect_identical(failing("FORM", 4L, "CAP")$unmapped$code, "CAP")
  expect_identical(failing("DVID", 3L, 7)$unmapped$code, "7")
  expect_match(failing("DUR", 4L, 5)$findings$message, "dur|rate|infusion", ignore.case = TRUE)
  expect_match(failing("LLOQ", 3L, NA)$findings$message, "lloq|limit", ignore.case = TRUE)
  both <- mixed_records()
  both$CMT <- c("1", "", "", "1")
  two <- mixed_profile(both) |> binding_compartment(CMT, codes = c("1" = "extravascular"))
  expect_match(binding_check(two, both)$findings$message, "route|compartment", ignore.case = TRUE)
})

test_that("wide results are reshaped without another dose", {
  skip_without_cli()
  skip_if_not_installed("tidyr")
  wide <- data.frame(ID = "001", TIME = c(0, 2), EVID = c(1, 0), AMT = c(100, NA), DV_1 = c(NA, 1.2), DV_2 = c(NA, 0.3))
  doses <- cbind(wide[wide$EVID == 1, c("ID", "TIME", "EVID", "AMT")], DVID = NA, DV = NA, MDV = 1, SEQ = 0)
  results <- tidyr::pivot_longer(wide[wide$EVID == 0, ], c("DV_1", "DV_2"), names_to = "DVID", names_prefix = "DV_", values_to = "DV")
  results$MDV <- 0
  results$SEQ <- as.integer(results$DVID)
  long <- rbind(doses, as.data.frame(results)[names(doses)])
  profile <- mantra_binding(long, profile_id = "long") |>
    binding_columns(id = ID, time = TIME, evid = EVID, amt = AMT, dv = DV, mdv = MDV, order = SEQ) |>
    binding_events(c("0" = "observation", "1" = "dose"), default_route = "extravascular") |>
    binding_flags(mdv = flag_01()) |> binding_units("h", "mg", "mg/L", "mg/h") |>
    binding_endpoint(DVID, codes = c("1" = "PARENT", "2" = "METABOLITE"))
  expect_identical(states(binding_preview(profile, long)), c(dose = 1L, observation = 2L))
})

test_that("the pooled ADPPK table gives the reference events, and its resolved profile gives them again", {
  skip_without_cli()
  expected <- mantra_file("validation", "adppk_binding", "fixtures", "pooled.expected-events.json")
  pool <- extdata("adppk/pooled.adppk.csv")
  request <- mantra_adppk(pool, template = extdata("adppk/pooled.request.json"))
  expect_true(binding_check(request, pool)$passed)
  found <- binding_preview(request, pool, kinds = NULL)
  expect_identical(c(nrow(found), length(unique(found$subject))), c(41L, 4L))
  doses <- found[found$state == "dose", ]
  expect_identical(c(nrow(doses), length(unique(doses$source_row))), c(7L, 5L))
  observed <- found[found$state == "observation", ]
  expect_identical(c(table(observed$endpoint)), c(METABOLITE = 7L, PARENT = 6L))
  censored <- found[found$state == "censored_observation", ]
  expect_identical(c(sum(!is.na(censored$lloq)), sum(!is.na(censored$uloq))), c(4L, 1L))

  dir <- withr::local_tempdir()
  at <- function(name) file.path(dir, name)
  binding_write(request, at("request.json"), data = pool)
  mantra_bind_data(pool, adppk_request = at("request.json"), output = at("events.json"), report_output = at("report.json"),
    provenance_output = at("import.json"), normalized_output = at("normalized.csv"),
    resolved_binding_output = at("resolved.json"), progress = FALSE)
  read <- function(path) readBin(path, "raw", file.size(path))
  expect_identical(jsonlite::fromJSON(at("events.json"))$records, jsonlite::fromJSON(expected)$records)
  mantra_bind_data(at("normalized.csv"), binding = at("resolved.json"), output = at("again.json"), progress = FALSE)
  expect_identical(read(at("again.json")), read(at("events.json")))

  other <- utils::read.csv(pool, colClasses = "character")
  other$DVID[[4]] <- "OTHER"
  expect_error(binding_preview(request, other), "row 3: DVID is 'OTHER'", class = "mantra_binding_refused")
})

test_that("a unit's factor is MANTRA's where none is given", {
  skip_without_cli()
  expect_identical(binding_unit("ng/mL", "mg/L")$factor, 0.001)
  expect_identical(binding_unit("min", "h")$factor, 1 / 60)
  expect_identical(binding_unit("mg")$factor, 1)
})
