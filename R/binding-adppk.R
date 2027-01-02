# An ADPPK import request (`mantra.adppk-import/v1alpha1`), built as a binding profile is
# (R/binding.R). The request says how each column of the CDISC table is read, and MANTRA expands it
# to an ordinary profile and a normalized table.

adppk_schema <- "mantra.adppk-import/v1alpha1"
adppk_field_order <- c("schema_version", "id", "profile_revision", "source_standard", "source", "missing_tokens",
  "identity", "time", "events", "event_order", "resets", "analytes", "observations", "dosing", "units", "covariates",
  "retained_columns", "inactive_columns", "imputation_flags", "code_pairs")
adppk_route_names <- c("intravenous_bolus", "intravenous_infusion", "intravenous", "extravascular", "extravascular_infusion")

#' Start an ADPPK import request
#'
#' `mantra_adppk()` starts a request for a CSV file laid out as the CDISC ADaM structure for
#' population PK (ADPPK). The `adppk_*()` functions declare how the columns are read. Covariates,
#' series, dose tags and result units are declared with [binding_covariate()], [binding_series()],
#' [binding_dose_tag()] and [binding_observation_units()], as for an ordinary profile.
#'
#' Check and write the request with [binding_check()] and [binding_write()], then pass the file to
#' [mantra_bind_data()] as `adppk_request`. MANTRA reads no column because of its name, and refuses a
#' column that affects a record but has no declaration. An import is not a check of conformance with
#' the ADaM standard.
#'
#' @param data A CSV file's path or a data frame. Leave it out to revise a `template` without its
#'   data.
#' @param request_id A name for the request.
#' @param template An existing request to start from: a path, JSON text or a list. What you declare
#'   again needs `replace = TRUE`.
#' @param dataset The name of the dataset, for the report.
#' @param metadata A named vector of the documents that state units and code lists, from a short id
#'   to a description. At least one is needed.
#' @param missing_tokens Cell texts that mean that there is no value, such as `c("", ".")`. Without
#'   `""` a blank cell is refused.
#' @return A `mantra_adppk`, which the functions for a `mantra_binding` accept too.
#' @seealso [adppk_identity()], [adppk_results()], [adppk_doses()]
#' @examples
#' pool <- data.frame(STUDYID = "S1", USUBJID = "001", AFRLT = 0, EVID = 1)
#' mantra_adppk(pool, request_id = "pool", dataset = "ADPPK",
#'     metadata = c(spec = "Dataset specification, version 1"), missing_tokens = c("", ".")) |>
#'   adppk_identity(study = STUDYID, subject = USUBJID, key = "study_and_subject", separator = "/") |>
#'   adppk_time(AFRLT, origin = "first_exposure")
#' @export
mantra_adppk <- function(data = NULL, request_id = NULL, template = NULL, dataset = NULL, metadata = NULL,
                         missing_tokens = NULL) {
  if (is.null(data) && is.null(template)) binding_stop("give the `data`, or a `template` to revise")
  held <- if (!is.null(template)) read_profile(template) else {
    list(schema_version = adppk_schema, profile_revision = 1,
      source_standard = list(name = "ADPPK", implementation_guide = "1.0"))
  }
  if (!identical(held$schema_version, adppk_schema)) {
    binding_stop("this is a `%s` document; `mantra_adppk()` writes `%s`",
      paste(or_default(held$schema_version, "(no version)"), collapse = ""), adppk_schema)
  }
  source <- if (is.character(data)) basename(data)
  id <- or_default(request_id, or_default(held$id, if (!is.null(source)) sub("[.][^.]*$", "", source)))
  if (is.null(id)) binding_stop("name the request with `request_id`")
  held$id <- as.character(id)
  # `[[` throughout: `$source` would also find `source_standard`.
  if (!is.null(dataset)) held <- part_put(held, c("source", "dataset"), as.character(dataset))
  if (!is.null(metadata)) {
    described <- code_map(metadata, label = "metadata")
    held <- part_put(held, c("source", "metadata"), do.call(mantra_array,
      unname(Map(function(name, text) list(id = name, description = text), names(described), described))))
  }
  if (!is.null(missing_tokens)) held$missing_tokens <- do.call(mantra_array, as.list(as.character(missing_tokens)))
  new_binding("adppk-import", held, if (!is.null(data)) binding_header(data), source)
}

optional_column <- function(binding, quo, label) if (!rlang::quo_is_null(quo)) select_column(binding, quo, label)
given <- function(...) Filter(Negate(is.null), list(...))

#' Declare identity, time, events and analytes of an ADPPK table
#'
#' These functions say who each row belongs to, when it happened, what kind of row it is and which
#' analyte was measured.
#'
#' With `key = "study_and_subject"` the participant is the study and the subject joined by the
#' `separator`. With `key = "subject"` the subject identifier alone must be unique, and MANTRA refuses
#' the same identifier in two studies.
#'
#' The time is the elapsed time from `origin`. A column with the time since the previous dose
#' (`APRLT`) is refused as the event time. A nominal time is stored beside the actual time.
#'
#' MANTRA assumes no order for rows at one time. `sequence` says which kind comes first.
#'
#' @param request A request from [mantra_adppk()].
#' @param study,subject,record_sequence,subject_numeric Columns such as `STUDYID`, `USUBJID`,
#'   `RECSEQ` and `USUBJIDN`.
#' @param key,separator How the participant is identified.
#' @param column The column of times, event codes or analytes.
#' @param origin What time zero is, such as `"first_exposure"`.
#' @param nominal The column of nominal times.
#' @param nominal_rows The rows with a nominal time: `"all"` or `"observations"`. A dose row with
#'   additional doses cannot have one.
#' @param codes A named vector from source code to `"observation"`, `"dose"`, `"reset"` or
#'   `"reset_then_dose"`.
#' @param sequence For `adppk_events()`, the order at one time of `"observation"`, `"dose"`,
#'   `"infusion"` and `"reset"`. For `adppk_analytes()`, the order of the endpoints.
#' @param ties Records that `sequence` leaves tied are refused (`"refuse"`), or ordered by
#'   `record_sequence`.
#' @param resets Where a reset sets every compartment: `"zero"` or `"declared_initial"`.
#' @param endpoints A named vector from analyte code to endpoint id.
#' @param replace Change a declaration that is already made.
#' @return The request.
#' @examples
#' pool <- data.frame(STUDYID = "S1", USUBJID = "001", RECSEQ = 1, AFRLT = 0, EVID = 1, DVID = "PK")
#' mantra_adppk(pool, request_id = "pool") |>
#'   adppk_identity(study = STUDYID, subject = USUBJID, record_sequence = RECSEQ) |>
#'   adppk_time(AFRLT, origin = "first_exposure") |>
#'   adppk_events(EVID, codes = c("0" = "observation", "1" = "dose"),
#'     sequence = c("observation", "dose", "infusion")) |>
#'   adppk_analytes(DVID, endpoints = c(PK = "CP"))
#' @export
adppk_identity <- function(request, study, subject, record_sequence = NULL, subject_numeric = NULL,
                           key = c("study_and_subject", "subject"), separator = "/", replace = FALSE) {
  check_binding(request, "adppk-import")
  key <- match.arg(key)
  value <- c(
    list(study = select_column(request, rlang::enquo(study), "study"),
      subject = select_column(request, rlang::enquo(subject), "subject")),
    given(subject_numeric = optional_column(request, rlang::enquo(subject_numeric), "subject_numeric"),
      record_sequence = optional_column(request, rlang::enquo(record_sequence), "record_sequence")),
    list(key = c(list(rule = key), if (identical(key, "study_and_subject")) list(separator = separator)))
  )
  declare(request, "identity", value, replace)
}

#' @rdname adppk_identity
#' @export
adppk_time <- function(request, column, origin, nominal = NULL, nominal_rows = c("all", "observations"), replace = FALSE) {
  check_binding(request, "adppk-import")
  nominal_rows <- match.arg(nominal_rows)
  nominal <- optional_column(request, rlang::enquo(nominal), "nominal")
  value <- c(list(from = "elapsed", column = select_column(request, rlang::enquo(column), "column"),
    origin = list(name = origin)), if (!is.null(nominal)) list(nominal = list(column = nominal, rows = nominal_rows)))
  declare(request, "time", value, replace)
}

#' @rdname adppk_identity
#' @export
adppk_events <- function(request, column, codes, sequence, ties = c("refuse", "record_sequence"), resets = NULL,
                         replace = FALSE) {
  check_binding(request, "adppk-import")
  ties <- match.arg(ties)
  wrong <- setdiff(sequence, c("observation", "dose", "infusion", "reset"))
  if (length(wrong)) binding_stop("`sequence`: %s is no kind of record", quoted(wrong))
  column <- select_column(request, rlang::enquo(column), "column")
  request <- declare(request, "events", list(column = column,
    codes = code_map(codes, c("observation", "dose", "reset", "reset_then_dose"))), replace)
  request <- declare(request, "event_order", list(from = "sequence", sequence = do.call(mantra_array, as.list(sequence)),
    ties = ties), replace)
  if (is.null(resets)) return(request)
  declare(request, "resets", list(to = one_of(resets, c("zero", "declared_initial"), "resets")), replace)
}

#' @rdname adppk_identity
#' @export
adppk_analytes <- function(request, column, endpoints, sequence = NULL, replace = FALSE) {
  check_binding(request, "adppk-import")
  endpoints <- code_map(endpoints, label = "endpoints")
  wrong <- setdiff(sequence, unlist(endpoints))
  if (length(wrong)) binding_stop("`sequence`: %s is none of the endpoints %s", quoted(wrong), quoted(unique(unlist(endpoints))))
  value <- c(list(column = select_column(request, rlang::enquo(column), "column"), endpoints = endpoints),
    if (!is.null(sequence)) list(sequence = do.call(mantra_array, as.list(sequence))))
  declare(request, "analytes", value, replace)
}

#' Declare the results of an ADPPK table
#'
#' `adppk_results()` names the column of observed values and the flag for missing ones.
#' `adppk_limit()` declares the flags and the limit for results below or above quantification, and
#' `adppk_exclusion()` the flag and the reason for excluded results.
#'
#' A table often has a result that is both below the limit and flagged as missing, with `BLQFL = "Y"`
#' and `MDV = 1`. With `missing_flag = "accept"` that row contributes a censored result to the
#' likelihood and its missing flag is ignored. With `"refuse"` the import stops at that row.
#'
#' @inheritParams adppk_identity
#' @param value The column of values, `DV` or `AVAL`.
#' @param missing_flag For `adppk_results()`, the column of the missing flag, such as `MDV`. For
#'   `adppk_limit()`, `"accept"` or `"refuse"` a row that is also flagged as missing.
#' @param missing A [binding_flag()] for the codes of the missing flag.
#' @param negative_values `"refuse"` a value below zero, or read it as `"measured"`.
#' @param dose_row_placeholders Texts in the value column that mean nothing on a dose row, such as
#'   `"0"`.
#' @param copy A second column of values that must agree, if the table has both `DV` and `AVAL`.
#' @param tolerance The largest relative difference for which the two agree.
#' @param side `"below"` or `"above"`.
#' @param flags A named list from column to [binding_flag()], such as `list(BLQFL = ...)`. If there are
#'   two, they must agree on every row.
#' @param limit The column of limits, `ALLOQ` or `AULOQ`.
#' @param placeholder Values beside a raised flag to discard: texts such as `"0"`, or `"<limit>"` for
#'   the limit itself. Any other number there is refused.
#' @param flag The column of the exclusion flag.
#' @param codes A [binding_flag()] for the codes of the exclusion flag.
#' @param reason The column with the reason for the exclusion.
#' @param overlap What to do with an excluded result that is also flagged as outside a limit:
#'   `"refuse"` or `"exclude"`.
#' @return The request.
#' @examples
#' pool <- data.frame(DV = 0, MDV = 1, BLQFL = "Y", ALLOQ = 5)
#' mantra_adppk(pool, request_id = "pool") |>
#'   adppk_results(DV, missing_flag = MDV, missing = binding_flag("1", "0"),
#'     negative_values = "refuse") |>
#'   adppk_limit("below", flags = list(BLQFL = binding_flag("Y", "N", blank = "false")),
#'     limit = ALLOQ, missing_flag = "accept", placeholder = "0")
#' @export
adppk_results <- function(request, value, missing_flag, missing, negative_values = c("refuse", "measured"),
                          dose_row_placeholders = NULL, copy = NULL, tolerance = 0, replace = FALSE) {
  check_binding(request, "adppk-import")
  negative_values <- match.arg(negative_values)
  copy <- optional_column(request, rlang::enquo(copy), "copy")
  parts <- c(
    list(value = select_column(request, rlang::enquo(value), "value")),
    if (!is.null(copy)) list(copy = list(column = copy, relative_tolerance = tolerance)),
    list(negative_values = negative_values),
    if (!is.null(dose_row_placeholders)) {
      list(dose_row_placeholders = do.call(mantra_array, as.list(as.character(dose_row_placeholders))))
    },
    list(missing_flag = list(column = select_column(request, rlang::enquo(missing_flag), "missing_flag"),
      codes = as_flag(missing, "missing")))
  )
  for (name in names(parts)) request <- declare(request, c("observations", name), parts[[name]], replace)
  request
}

limit_name <- "<limit>"

#' @rdname adppk_results
#' @export
adppk_limit <- function(request, side = c("below", "above"), flags, limit, missing_flag, placeholder = NULL,
                        replace = FALSE) {
  check_binding(request, "adppk-import")
  side <- match.arg(side)
  if (!is.list(flags) || inherits(flags, "mantra_binding_flag") || !length(flags) || is.null(names(flags))) {
    binding_stop("`flags` is a named list from column to `binding_flag()`, as in `list(BLQFL = binding_flag(\"Y\", \"N\"))`")
  }
  lost <- if (!is.null(request$header)) setdiff(names(flags), request$header)
  if (length(lost)) binding_stop("`flags`: the data have no column named %s", quoted(lost))
  columns <- do.call(mantra_array, unname(Map(function(flag, name) list(column = name, codes = as_flag(flag, name)),
    flags, names(flags))))
  rule <- list(action = "censor", missing_flag = one_of(missing_flag, c("accept", "refuse"), "missing_flag"))
  if (identical(placeholder, limit_name)) {
    rule$placeholder <- list(kind = "limit")
  } else if (!is.null(placeholder)) {
    rule$placeholder <- list(kind = "tokens", tokens = do.call(mantra_array, as.list(as.character(placeholder))))
  }
  value <- list(flags = columns, limit = select_column(request, rlang::enquo(limit), "limit"), on_flag = rule)
  declare(request, c("observations", paste0(side, "_limit")), value, replace)
}

#' @rdname adppk_results
#' @export
adppk_exclusion <- function(request, flag, codes, reason, overlap = c("refuse", "exclude"), replace = FALSE) {
  check_binding(request, "adppk-import")
  overlap <- match.arg(overlap)
  value <- list(flag = list(column = select_column(request, rlang::enquo(flag), "flag"), codes = as_flag(codes, "codes")),
    reason = select_column(request, rlang::enquo(reason), "reason"), quantification_overlap = overlap)
  declare(request, c("observations", "exclusion"), value, replace)
}

#' Declare the doses and units of an ADPPK table
#'
#' `adppk_doses()` names the column with the amount received and says where the length of an infusion
#' is read. `adppk_route()` gives the route of each dose, and `adppk_units()` the unit of each
#' quantity with the place it is stated. Use [binding_observation_units()] for a unit column beside the
#' results.
#'
#' Use the actual amount, `AMT`. MANTRA refuses a planned or daily dose as the amount. Some tables
#' repeat the amount on sample rows, which `on_observation_rows = "annotation"` ignores.
#'
#' The route `"intravenous"` becomes a bolus or an infusion for each dose, by whether the row has a
#' rate or a duration.
#'
#' @inheritParams adppk_identity
#' @param amount The column of amounts.
#' @param on_observation_rows What an amount on a sample row is: an error (`"refuse"`) or an
#'   `"annotation"`.
#' @param rate,duration The infusion columns, `RATE` and `DOSEDUR`.
#' @param read If both are given, the one that is read. The other is compared with it.
#' @param tolerance The largest relative difference in that comparison.
#' @param count,interval The columns with the number of additional doses and the interval between
#'   them.
#' @param column The column of route or unit codes.
#' @param codes For `adppk_route()`, a named vector from code to `"intravenous_bolus"`,
#'   `"intravenous_infusion"`, `"intravenous"`, `"extravascular"` or `"extravascular_infusion"`. For
#'   `adppk_unit_column()`, the codes that the column may contain.
#' @param route One route for every dose, in place of a column.
#' @param time,rate_unit,amount_unit,observation A unit or a [binding_unit()].
#' @param reference The id of the `metadata` document of [mantra_adppk()] that states the units.
#' @param quantity `"time"`, `"amount"` or `"rate"`, whose unit the column states.
#' @return The request.
#' @examples
#' pool <- data.frame(AMT = 100, RATE = 50, DOSEDUR = 2, ROUTE = "ORAL", RLTU = "HOURS")
#' mantra_adppk(pool, request_id = "pool", metadata = c(spec = "Specification, version 1")) |>
#'   adppk_doses(AMT, on_observation_rows = "annotation", rate = RATE, duration = DOSEDUR,
#'     read = "duration") |>
#'   adppk_route(ROUTE, codes = c(ORAL = "extravascular", INTRAVENOUS = "intravenous")) |>
#'   adppk_units(time = "h", amount_unit = "mg", rate_unit = "mg/h", reference = "spec") |>
#'   adppk_unit_column("time", RLTU, codes = "HOURS")
#' @export
adppk_doses <- function(request, amount, on_observation_rows = c("refuse", "annotation"), rate = NULL, duration = NULL,
                        read = NULL, tolerance = 1e-9, count = NULL, interval = NULL, replace = FALSE) {
  check_binding(request, "adppk-import")
  on_observation_rows <- match.arg(on_observation_rows)
  columns <- given(rate = optional_column(request, rlang::enquo(rate), "rate"),
    duration = optional_column(request, rlang::enquo(duration), "duration"))
  count <- optional_column(request, rlang::enquo(count), "count")
  interval <- optional_column(request, rlang::enquo(interval), "interval")
  if (is.null(count) != is.null(interval)) binding_stop("additional doses need both `count` and `interval`")
  if (length(columns) == 2L && is.null(read)) binding_stop("say which of `rate` and `duration` to read, with `read`")
  request <- declare(request, c("dosing", "amount"), select_column(request, rlang::enquo(amount), "amount"), replace)
  request <- declare(request, c("dosing", "on_observation_rows"), on_observation_rows, replace)
  if (length(columns)) {
    read <- one_of(or_default(read, names(columns)), names(columns), "read")
    other <- setdiff(names(columns), read)
    infusion <- c(list(from = read, column = columns[[read]]),
      if (length(other)) list(check = list(column = columns[[other]], relative_tolerance = tolerance)))
    request <- declare(request, c("dosing", "infusion"), infusion, replace)
  }
  if (is.null(count)) return(request)
  declare(request, c("dosing", "additional"), list(count = count, interval = interval), replace)
}

#' @rdname adppk_doses
#' @export
adppk_route <- function(request, column = NULL, codes = NULL, route = NULL, replace = FALSE) {
  check_binding(request, "adppk-import")
  column <- optional_column(request, rlang::enquo(column), "column")
  if (is.null(column) == is.null(route)) binding_stop("give a `column` with its `codes`, or one `route` for every dose")
  value <- if (is.null(column)) {
    list(from = "every", route = one_of(route, adppk_route_names, "route"))
  } else {
    list(from = "column", column = column, codes = code_map(codes, adppk_route_names))
  }
  declare(request, c("dosing", "route"), value, replace)
}

#' @rdname adppk_doses
#' @export
adppk_units <- function(request, time = NULL, amount_unit = NULL, rate_unit = NULL, observation = NULL, reference,
                        replace = FALSE) {
  check_binding(request, "adppk-import")
  known <- vapply(unclass(request$profile[["source"]]$metadata), function(entry) entry$id, "")
  if (!reference %in% known) {
    binding_stop("`%s` is none of the metadata documents of this request (%s)", reference,
      if (length(known)) quoted(known) else "it names none")
  }
  units <- given(time = time, amount = amount_unit, rate = rate_unit)
  for (quantity in names(units)) {
    value <- list(conversion = as_unit(units[[quantity]], quantity), stated = list(by = "metadata", reference = reference))
    request <- declare(request, c("units", quantity), value, replace)
  }
  if (is.null(observation)) return(request)
  declare(request, c("units", "observation"), list(by = "metadata", conversion = as_unit(observation, "observation"),
    reference = reference), replace)
}

#' @rdname adppk_doses
#' @export
adppk_unit_column <- function(request, quantity, column, codes) {
  check_binding(request, "adppk-import")
  quantity <- one_of(quantity, c("time", "amount", "rate"), "quantity")
  if (is.null(request$profile$units[[quantity]])) binding_stop("declare the unit of %s with `adppk_units()` first", quantity)
  request$profile$units[[quantity]]$stated <- list(by = "column",
    column = select_column(request, rlang::enquo(column), "column"), codes = do.call(mantra_array, as.list(codes)))
  request
}

#' Account for the other columns of an ADPPK table
#'
#' MANTRA refuses a column that could affect a record and has no declaration. `adppk_retain()` lists
#' columns that are copied to the import report and read by nothing. `adppk_inactive()` names a
#' structural column, such as `SS`, that says nothing on any row. `adppk_imputed()` names a flag for
#' imputed values, which the report lists by row.
#'
#' @inheritParams adppk_identity
#' @param ... Columns, selected as in `dplyr::select()`.
#' @param column The column.
#' @param codes The codes that mean the column does nothing, or for `adppk_imputed()` a
#'   [binding_flag()].
#' @param applies_to The column whose value was imputed.
#' @return The request.
#' @examples
#' pool <- data.frame(WTBL = 70, WTBLI = "N", DOSEA = 100, SS = 0)
#' mantra_adppk(pool, request_id = "pool") |>
#'   adppk_retain(DOSEA) |>
#'   adppk_inactive(SS, codes = c("0", ".")) |>
#'   adppk_imputed(WTBLI, applies_to = WTBL, codes = binding_flag("Y", "N"))
#' @export
adppk_retain <- function(request, ...) {
  check_binding(request, "adppk-import")
  columns <- unname(select_columns(request, rlang::quo(c(...)), "..."))
  for (column in columns) request <- column_entry(request, "retained_columns", list(column = column), FALSE)
  request
}

#' @rdname adppk_retain
#' @export
adppk_inactive <- function(request, column, codes, replace = FALSE) {
  check_binding(request, "adppk-import")
  column <- select_column(request, rlang::enquo(column), "column")
  column_entry(request, "inactive_columns", list(column = column,
    inactive_codes = do.call(mantra_array, as.list(as.character(codes)))), replace)
}

#' @rdname adppk_retain
#' @export
adppk_imputed <- function(request, column, applies_to, codes, replace = FALSE) {
  check_binding(request, "adppk-import")
  column_entry(request, "imputation_flags", list(column = select_column(request, rlang::enquo(column), "column"),
    applies_to = select_column(request, rlang::enquo(applies_to), "applies_to"), codes = as_flag(codes, "codes")), replace)
}

# One entry for a column in a list of columns.
column_entry <- function(request, field, entry, replace) {
  held <- unclass(or_default(request$profile[[field]], mantra_array()))
  at <- match(entry$column, vapply(held, function(item) item$column, ""))
  if (is.na(at)) {
    at <- length(held) + 1L
  } else if (same_part(held[[at]], entry)) {
    return(request)
  } else if (!isTRUE(replace)) {
    binding_stop("`%s` is already declared; use `replace = TRUE` to change it", entry$column)
  }
  held[[at]] <- entry
  request$profile[[field]] <- do.call(mantra_array, unname(held))
  request
}

# ---- what R/binding.R and R/binding-check.R ask of a request ------------------------------------

adppk_unresolved <- function(binding) {
  profile <- binding$profile
  said <- character()
  need <- function(value, field, text) if (is.null(value)) said[[field]] <<- text
  need(profile[["source"]]$dataset, "/source/dataset", "the name of the `dataset`: `mantra_adppk()`")
  if (!length(profile[["source"]]$metadata)) said[["/source/metadata"]] <- "a `metadata` document that states the units: `mantra_adppk()`"
  need(profile$missing_tokens, "/missing_tokens", "the `missing_tokens`: `mantra_adppk()`")
  need(profile$identity, "/identity", "who each row belongs to: `adppk_identity()`")
  need(profile$time, "/time", "the time of each row: `adppk_time()`")
  need(profile$events, "/events", "what each row is: `adppk_events()`")
  need(profile$event_order, "/event_order", "the order of rows at one time: `sequence` in `adppk_events()`")
  need(profile$observations$value, "/observations/value", "the results: `adppk_results()`")
  need(profile$observations$missing_flag, "/observations/missing_flag", "the flag for missing results: `adppk_results()`")
  need(profile$dosing$amount, "/dosing/amount", "the doses: `adppk_doses()`")
  need(profile$dosing$route, "/dosing/route", "the route of the doses: `adppk_route()`")
  for (quantity in c("time", "amount", if (!is.null(profile$dosing$infusion)) "rate")) {
    need(profile$units[[quantity]], paste0("/units/", quantity), sprintf("the unit of %s: `adppk_units()`", quantity))
  }
  need(profile$units$observation, "/units/observation", "the unit of the results: `adppk_units()` or `binding_observation_units()`")
  said
}

# The source columns named by a field that is not called `column`.
adppk_used <- function(profile) {
  unlist(c(profile$identity[c("study", "subject", "record_sequence", "subject_numeric")], profile$observations$value,
    profile$observations$below_limit$limit, profile$observations$above_limit$limit, profile$observations$exclusion$reason,
    profile$dosing$amount, profile$dosing$additional, profile$dosing$steady_state$interval,
    lapply(unclass(profile$code_pairs), function(pair) pair[c("character", "numeric")])), use.names = FALSE)
}

adppk_coded <- function(profile) {
  part <- function(field, declared, codes, rows, blank = NULL) {
    if (is.null(declared$column) || is.null(codes)) return(NULL)
    list(field = field, column = declared$column, codes = codes, rows = rows, blank = blank)
  }
  flag <- function(field, declared, rows = "observation") {
    part(field, declared, flag_codes(declared$codes), rows, if (isTRUE(declared$codes$blank_is_false)) "false")
  }
  observations <- profile$observations
  c(
    list(part("evid", profile$events, profile$events$codes, "all"), flag("missing flag", observations$missing_flag),
      part("endpoint", profile$analytes, profile$analytes$endpoints, "observation"),
      part("observation_unit", profile$units$observation,
        lapply(profile$units$observation$conversions, function(unit) unit$source_unit), "observation", "no value"),
      flag("exclusion", observations$exclusion$flag), part("route", profile$dosing$route, profile$dosing$route$codes, "dose")),
    lapply(unclass(observations$below_limit$flags), function(one) flag("below limit", one)),
    lapply(unclass(observations$above_limit$flags), function(one) flag("above limit", one)),
    entry_coded(profile$covariates$invariant, "all"), entry_coded(profile$covariates$series, "all"),
    entry_coded(profile$covariates$dose_tags, "dose")
  )
}

print_adppk <- function(profile) {
  line <- function(title, ...) {
    text <- paste0(...)
    if (length(text) && nzchar(text[[1]])) cat("  ", title, ": ", text, "\n", sep = "")
  }
  identity <- profile$identity
  if (!is.null(profile[["source"]]$dataset)) line("dataset", profile[["source"]]$dataset)
  if (!is.null(profile$missing_tokens)) line("no value", paste(shown_code(unlist(profile$missing_tokens)), collapse = ", "))
  if (!is.null(identity)) {
    line("participant", if (identical(identity$key$rule, "subject")) identity$subject else
      paste0(identity$study, identity$key$separator, identity$subject))
  }
  if (!is.null(profile$time)) line("time", profile$time$column, " from ", profile$time$origin$name)
  if (!is.null(profile$events)) line("rows", profile$events$column, ": ", code_line(profile$events$codes))
  if (!is.null(profile$event_order$sequence)) line("order at one time", paste(unlist(profile$event_order$sequence), collapse = ", "))
  if (!is.null(profile$analytes)) line("endpoints", profile$analytes$column, ": ", code_line(profile$analytes$endpoints))
  observations <- profile$observations
  if (!is.null(observations$value)) line("results", observations$value)
  for (side in c("below", "above")) {
    rule <- observations[[paste0(side, "_limit")]]
    if (!is.null(rule)) {
      line(paste(side, "the limit"), paste(vapply(unclass(rule$flags), function(one) one$column, ""), collapse = ", "),
        if (!is.null(rule$limit)) paste(" at", rule$limit),
        if (identical(rule$on_flag$missing_flag, "accept")) ", also where the missing flag is raised")
    }
  }
  if (!is.null(observations$exclusion)) line("excluded", observations$exclusion$flag$column, ", for ", observations$exclusion$reason)
  if (!is.null(profile$dosing$amount)) line("doses", profile$dosing$amount,
    if (identical(profile$dosing$on_observation_rows, "annotation")) ", ignored on sample rows")
  route <- profile$dosing$route
  if (!is.null(route)) line("route", if (identical(route$from, "every")) route$route else paste0(route$column, ": ", code_line(route$codes)))
  for (quantity in intersect(c("time", "amount", "rate"), names(profile$units))) {
    line(paste("unit of", quantity), unit_line(profile$units[[quantity]]$conversion))
  }
  conversions <- profile$units$observation$conversions
  if (length(conversions)) line("units of results", paste(vapply(conversions, unit_line, ""), collapse = "; "))
  print_entries("covariates", profile$covariates$invariant)
  print_entries("series", profile$covariates$series)
  print_entries("dose tags", profile$covariates$dose_tags)
  retained <- vapply(unclass(profile$retained_columns), function(entry) entry$column, "")
  if (length(retained)) line("copied to the report", paste(retained, collapse = ", "))
}
