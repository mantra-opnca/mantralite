# Building a data-binding profile (`mantra.data-binding/v1alpha2`) from R. A `mantra_binding` is the
# profile as nested R lists, with the header of the data it is written for and nothing else of the
# data. Each `binding_*()` function declares one part. Nothing here runs MANTRA, except
# `binding_unit()` where a conversion factor is asked for: R/binding-check.R does.
#
# `mantra_adppk()` (R/binding-adppk.R) is the same object for an ADPPK import request, and the
# functions that declare covariates, series and dose tags write to either.

binding_schema <- "mantra.data-binding/v1alpha2"

# The order the fields of a profile are written in.
binding_field_order <- c("schema_version", "id", "columns", "missing_tokens", "event_codes", "event_priorities",
  "resets", "steady_state", "rate_codes", "mdv_mapping", "cens_mapping", "cens_direction_mapping", "default_route",
  "route_mappings", "compartment_mappings", "endpoint_mappings", "units", "observation_units", "covariate_columns",
  "series_columns", "dose_tag_columns")

binding_roles <- c("id", "time", "evid", "amt", "rate", "dur", "addl", "ii", "ss", "route", "compartment", "dv",
  "mdv", "cens", "cens_direction", "lloq", "uloq", "endpoint", "observation_unit", "order", "exclusion_reason",
  "nominal_time")
binding_classes <- c("observation", "dose", "state_start", "reset", "reset_then_dose", "other")
binding_route_names <- c("bolus", "infusion", "extravascular", "extravascular_infusion")

binding_stop <- function(...) {
  stop(structure(class = c("mantra_binding_error", "error", "condition"), list(message = sprintf(...), call = NULL)))
}

quoted <- function(x) paste0("`", x, "`", collapse = ", ")

new_binding <- function(kind, profile, header = NULL, source = NULL) {
  structure(list(kind = kind, profile = profile, header = header, source = source),
    class = c(if (identical(kind, "adppk-import")) "mantra_adppk", "mantra_binding"))
}

check_binding <- function(binding, kind = NULL) {
  if (!inherits(binding, "mantra_binding")) {
    binding_stop("the first argument is a profile from `mantra_binding()` or `mantra_adppk()`")
  }
  if (!is.null(kind) && !identical(binding$kind, kind)) {
    binding_stop(if (identical(kind, "data-binding")) {
      "this declares a part of a CSV binding profile; an ADPPK request is edited with the `adppk_*()` functions"
    } else {
      "this declares a part of an ADPPK request; start one with `mantra_adppk()`"
    })
  }
  invisible(binding)
}

# ---- the profile as JSON ------------------------------------------------------------------------

# The shortest text of a number that names the same double. (17 digits always do.)
json_number <- function(x) {
  if (!is.finite(x)) binding_stop("%s is not a number a profile can hold", format(x))
  if (x == round(x) && abs(x) < 2^53) return(sprintf("%.0f", x))
  short <- sprintf("%.15g", x)
  if (identical(as.numeric(short), as.numeric(x))) short else sprintf("%.17g", x)
}

# An array is a `mantra_array()`, so one code stays an array of one.
profile_json <- function(value, indent = "") {
  inner <- paste0(indent, "  ")
  block <- function(items, open, close) {
    if (!length(items)) return(paste0(open, close))
    paste0(open, "\n", paste0(inner, items, collapse = ",\n"), "\n", indent, close)
  }
  if (is.null(value) || inherits(value, "mantra_null")) return("null")
  if (inherits(value, "mantra_cells_of")) return(cells_json(value))
  if (inherits(value, "mantra_integer")) return(value$text)
  if (inherits(value, "mantra_array")) {
    return(block(vapply(unclass(value), profile_json, "", indent = inner), "[", "]"))
  }
  if (is.list(value)) {
    items <- vapply(value, profile_json, "", indent = inner)
    return(block(paste0(vapply(as.character(names(value)), json_string, ""), ": ", items)[seq_along(items)], "{", "}"))
  }
  if (length(value) != 1L || is.na(value)) binding_stop("a profile holds single values that are not missing")
  if (is.logical(value)) return(if (value) "true" else "false")
  if (is.numeric(value)) return(json_number(value))
  json_string(enc2utf8(as.character(value)))
}

# Parsed JSON with every array as a `mantra_array()`.
mark_arrays <- function(value) {
  if (!is.list(value)) return(value)
  marked <- lapply(value, mark_arrays)
  if (is.null(names(value)) && !identical(value, structure(list(), names = character()))) {
    return(do.call(mantra_array, marked))
  }
  marked
}

binding_text <- function(binding) {
  order <- if (identical(binding$kind, "adppk-import")) adppk_field_order else binding_field_order
  names <- names(binding$profile)
  profile_json(binding$profile[c(intersect(order, names), setdiff(names, order))])
}

# An existing profile, as a path, JSON text, a list, a result or a `mantra_binding`.
read_profile <- function(profile) {
  if (inherits(profile, "mantra_binding")) return(profile$profile)
  text <- if (is.character(profile) && length(profile) == 1L) {
    if (grepl("^[[:space:]]*[{]", profile)) profile else {
      if (!file.exists(profile)) binding_stop("there is no file `%s`", profile)
      read_text(profile)
    }
  } else if (is.list(profile)) {
    held <- result_json(profile)
    # A list made in R is taken value by value: through JSON, a factor of 1/60 would lose digits.
    if (is.null(held)) return(field_value(as.list(unclass(profile))))
    held
  } else {
    binding_stop("`profile` is a path, JSON text or a list")
  }
  parsed <- tryCatch(jsonlite::fromJSON(text, simplifyVector = FALSE),
    error = function(error) binding_stop("the profile is not JSON: %s", conditionMessage(error)))
  mark_arrays(parsed)
}

# ---- the data -----------------------------------------------------------------------------------

# The cells as MANTRA reads them: text, with a blank for a missing value. A data frame is taken
# through the CSV it is bound as, so a factor shows its labels and a labelled vector its values.
binding_cells <- function(data, rows = -1L) {
  if (inherits(data, "mantra_cells")) return(data)
  if (is.data.frame(data)) {
    path <- tempfile(fileext = ".csv")
    on.exit(unlink(path), add = TRUE)
    utils::write.csv(data, path, row.names = FALSE, na = "")
  } else if (is.character(data) && length(data) == 1L) {
    path <- data
    if (!file.exists(path)) binding_stop("there is no file `%s`", path)
  } else {
    binding_stop("the data are a CSV file's path or a data frame")
  }
  tryCatch(
    utils::read.csv(path, nrows = rows, colClasses = "character", check.names = FALSE, na.strings = character(),
      encoding = "UTF-8"),
    error = function(error) binding_stop("this file does not read as CSV: %s", conditionMessage(error))
  )
}

binding_header <- function(data) if (is.data.frame(data)) names(data) else names(binding_cells(data, rows = 1L))

# The one column a selection names. `label` says what is being mapped.
select_column <- function(binding, quo, label) {
  found <- select_columns(binding, quo, label)
  if (length(found) != 1L) {
    binding_stop("`%s` takes one column; this selects %s", label, if (length(found)) quoted(found) else "none")
  }
  unname(found)
}

select_columns <- function(binding, quo, label) {
  header <- binding$header
  if (is.null(header)) {
    # A profile revised without its data: a name is taken as written.
    expr <- rlang::quo_get_expr(quo)
    if (rlang::is_symbol(expr)) return(rlang::as_string(expr))
    if (rlang::is_string(expr)) return(expr)
    binding_stop("`%s`: give the data to `mantra_binding()` to select columns with a helper", label)
  }
  select_names(header, quo, label)
}

# The columns of a header that a selection names. `refuse` raises the caller's own error.
select_names <- function(header, quo, label, refuse = binding_stop) {
  positions <- tryCatch(
    tidyselect::eval_select(quo, as.list(rlang::set_names(seq_along(header), make.unique(header, sep = "\r")))),
    error = function(error) {
      reason <- conditionMessage(if (is.null(error$parent)) error else error$parent)
      refuse("`%s`: %s\nThe columns are %s.", label, gsub("\n", " ", reason), quoted(header))
    }
  )
  chosen <- header[positions]
  twice <- intersect(chosen, header[duplicated(header)])
  if (length(twice)) refuse("`%s`: the data have more than one column named %s", label, quoted(twice))
  rlang::set_names(chosen, names(positions))
}

# ---- writing a part -----------------------------------------------------------------------------

part_get <- function(profile, path) {
  for (name in path) {
    if (!is.list(profile) || is.null(profile[[name]])) return(NULL)
    profile <- profile[[name]]
  }
  profile
}

part_put <- function(profile, path, value) {
  if (is.null(profile)) profile <- list()
  if (length(path) == 1L) {
    profile[[path]] <- value
    return(profile)
  }
  child <- part_put(profile[[path[[1]]]], path[-1], value)
  # A group whose last field was cleared goes with it.
  profile[[path[[1]]]] <- if (length(child)) child
  profile
}

# The fields of an object have no order of their own, and one that is null or says the default is as
# good as absent. The items of an array are in order.
sorted_fields <- function(value) {
  if (!is.list(value) || inherits(value, "mantra_integer")) return(value)
  if (inherits(value, "mantra_array")) return(do.call(mantra_array, lapply(unclass(value), sorted_fields)))
  if (!length(value)) return(list())
  said <- !vapply(value, function(item) is.null(item) || inherits(item, "mantra_null"), TRUE)
  said <- said & !(names(value) %in% "blank_is_false" & vapply(value, isFALSE, TRUE))
  value <- value[said]
  lapply(value[order(names(value), method = "radix")], sorted_fields)
}

same_part <- function(a, b) identical(profile_json(sorted_fields(a)), profile_json(sorted_fields(b)))

# Declares one part. The same declaration again changes nothing, and another is an error unless the
# caller says it replaces the first.
declare <- function(binding, path, value, replace = FALSE, label = utils::tail(path, 1L)) {
  held <- part_get(binding$profile, path)
  if (!is.null(held) && same_part(held, value)) return(binding)
  if (!is.null(held) && !isTRUE(replace)) {
    binding_stop("`%s` is already declared as %s; use `replace = TRUE` to change it", label,
      gsub("\\s+", " ", profile_json(held)))
  }
  binding$profile <- part_put(binding$profile, path, value)
  binding
}

# Declares a column with the id it has in the events: one entry for an id, and for a column.
declare_entry <- function(binding, path, entry, replace, what) {
  held <- unclass(or_default(part_get(binding$profile, path), mantra_array()))
  ids <- vapply(held, function(item) item$declaration$id, "")
  at <- match(entry$declaration$id, ids)
  if (is.na(at)) {
    at <- length(held) + 1L
  } else if (same_part(held[[at]], entry)) {
    return(binding)
  } else if (!isTRUE(replace)) {
    binding_stop("the %s `%s` is already declared; use `replace = TRUE` to change it", what, entry$declaration$id)
  }
  held[[at]] <- entry
  binding$profile <- part_put(binding$profile, path, do.call(mantra_array, unname(held)))
  binding
}

# A named character vector of source codes, as the object a profile holds.
code_map <- function(codes, allowed = NULL, label = "codes") {
  values <- unlist(codes)
  keys <- names(values)
  if (!length(values) || is.null(keys) || anyNA(keys) || anyNA(values)) {
    binding_stop("`%s` is a named vector, as in `c(S = \"observation\")`, with the source's codes as names", label)
  }
  if (anyDuplicated(keys)) binding_stop("`%s` gives the code %s twice", label, quoted(keys[duplicated(keys)]))
  wrong <- if (!is.null(allowed)) setdiff(values, allowed)
  if (length(wrong)) binding_stop("`%s`: %s is none of %s", label, quoted(wrong), quoted(allowed))
  as.list(rlang::set_names(as.character(values), keys))
}

#' Start a data-binding profile
#'
#' A binding profile says what the columns and codes of a CSV file mean. `mantra_binding()` starts
#' one from the column names of your data, the `binding_*()` functions declare its parts, and
#' [binding_write()] checks the result against the data and writes the `binding.json` that
#' [mantra_bind_data()] reads.
#'
#' Printing the profile shows what is declared and what is still to be said. The profile stores
#' column names and declarations. It stores no rows of the data, so it can be saved and used for a
#' later data cut.
#'
#' @param data A CSV file's path or a data frame. Leave it out to revise a `profile` without its
#'   data.
#' @param profile_id A name for the profile. The binding report refers to the profile by its digest.
#' @param profile An existing profile to revise: a path, JSON text or a list. Fields that no
#'   `binding_*()` function covers are preserved.
#' @return A `mantra_binding`. `as.list()` gives the profile as a list that `mantra_bind_data()`
#'   accepts, and `as.character()` its JSON.
#' @seealso [binding_columns()], [binding_covariate()], [binding_check()], [mantra_adppk()]
#' @examples
#' study <- system.file("extdata", "study", "study.csv", package = "mantralite")
#' flag <- binding_flag(true = "1", false = "0")
#'
#' profile <- mantra_binding(study, profile_id = "study") |>
#'   binding_columns(id = ID, time = TIME, evid = EVID, amt = AMT,
#'     dv = DV, mdv = MDV, cens = CENS, lloq = LLOQ) |>
#'   binding_events(c("0" = "observation", "1" = "dose"),
#'     default_route = "extravascular") |>
#'   binding_flags(mdv = flag, cens = flag) |>
#'   binding_units(time = "h", amount = "mg", concentration = "mg/L", rate = "mg/h") |>
#'   binding_covariate(WT, unit = "kg", lower = 30, upper = 200, missing = "forbidden")
#' profile
#' @export
mantra_binding <- function(data = NULL, profile_id = NULL, profile = NULL) {
  if (is.null(data) && is.null(profile)) binding_stop("give the `data`, or a `profile` to revise")
  held <- if (!is.null(profile)) read_profile(profile) else list(schema_version = binding_schema)
  if (!identical(held$schema_version, binding_schema)) {
    binding_stop("this is a `%s` document; `mantra_binding()` writes `%s`",
      paste(or_default(held$schema_version, "(no version)"), collapse = ""), binding_schema)
  }
  source <- if (is.character(data)) basename(data)
  id <- or_default(profile_id, or_default(held$id, if (!is.null(source)) sub("[.][^.]*$", "", source)))
  if (is.null(id)) binding_stop("name the profile with `profile_id`")
  held$id <- as.character(id)
  new_binding("data-binding", held, if (!is.null(data)) binding_header(data), source)
}

#' Map columns to roles
#'
#' `binding_columns()` says which column holds each standard role, written `role = column` as in
#' `dplyr::rename()`.
#'
#' The roles are `id`, `time` and `evid`, which every profile needs, and `amt`, `rate`, `dur`,
#' `addl`, `ii`, `ss`, `route`, `compartment`, `dv`, `mdv`, `cens`, `cens_direction`, `lloq`,
#' `uloq`, `endpoint`, `observation_unit`, `order`, `exclusion_reason` and `nominal_time`. Roles read
#' through codes need those too: see [binding_events()] and [binding_route()].
#'
#' Each role takes one column. Mapping a role again to another column is an error unless
#' `replace = TRUE`.
#'
#' @param binding A profile from [mantra_binding()].
#' @param ... `role = column` pairs. A column is a bare name, a name in backticks, a string or a
#'   selection such as `tidyselect::all_of(column)`. An unnamed
#'   `tidyselect::all_of(c(id = "PT", time = "MIN"))` maps several roles.
#' @param replace Change a mapping that is already declared.
#' @return The profile.
#' @examples
#' records <- data.frame(PT = "P01", MIN = 0, TYPE = "S")
#' mantra_binding(records, profile_id = "records") |>
#'   binding_columns(id = PT, time = MIN) |>
#'   binding_columns(tidyselect::all_of(c(evid = "TYPE")))
#' @export
binding_columns <- function(binding, ..., replace = FALSE) {
  check_binding(binding, "data-binding")
  quos <- rlang::enquos(...)
  given <- names(quos)
  chosen <- character()
  for (index in seq_along(quos)) {
    role <- given[[index]]
    found <- if (nzchar(role)) {
      rlang::set_names(select_column(binding, quos[[index]], role), role)
    } else {
      select_columns(binding, quos[[index]], "...")
    }
    chosen <- c(chosen, found)
  }
  unknown <- setdiff(names(chosen), binding_roles)
  if (length(unknown)) {
    binding_stop("%s is not a role. The roles are %s.", quoted(unknown), quoted(binding_roles))
  }
  twice <- unique(names(chosen)[duplicated(names(chosen))])
  if (length(twice)) binding_stop("%s is given more than one column", quoted(twice))
  for (role in names(chosen)) binding <- declare(binding, c("columns", role), chosen[[role]], replace)
  binding
}

#' Say what the codes in a column mean
#'
#' `binding_events()` maps the codes of the `evid` column to kinds of row. `binding_flags()` says
#' which codes of the `mdv` and `cens` columns are true, each with a `binding_flag()`. Codes are
#' compared as text, so `"01"` and `"1"` are different codes.
#'
#' The kind of row is read first. A missing-value flag on a dose row does not make the dose missing.
#'
#' @inheritParams binding_columns
#' @param codes A named vector from source code to kind of row: `"observation"`, `"dose"`,
#'   `"state_start"`, `"reset"`, `"reset_then_dose"` or `"other"`.
#' @param default_route The route of a dose whose route and compartment cells are blank or unmapped
#'   columns: `"bolus"`, `"infusion"`, `"extravascular"` or `"extravascular_infusion"`. The model
#'   determines where the dose enters.
#' @param resets Where a reset row sets every compartment: `"zero"`, as in NONMEM, or
#'   `"declared_initial"`. Required with a reset code.
#' @param ... Flags by role: `mdv`, `cens`.
#' @param true,false Codes read as true and as false.
#' @param blank What a blank cell is: an `"error"`, or `"false"`.
#' @return The profile, or for `binding_flag()` a flag.
#' @examples
#' records <- data.frame(PT = "P01", MIN = 0, TYPE = "S", MISS = 1)
#' mantra_binding(records, profile_id = "records") |>
#'   binding_columns(id = PT, time = MIN, evid = TYPE, mdv = MISS) |>
#'   binding_events(c(S = "observation", D = "dose"), default_route = "extravascular") |>
#'   binding_flags(mdv = binding_flag(true = "1", false = "0"))
#' @export
binding_events <- function(binding, codes, default_route = NULL, resets = NULL, replace = FALSE) {
  check_binding(binding, "data-binding")
  binding <- declare(binding, "event_codes", code_map(codes, binding_classes), replace)
  if (!is.null(default_route)) {
    binding <- declare(binding, "default_route", one_of(default_route, binding_route_names, "default_route"), replace)
  }
  if (!is.null(resets)) {
    binding <- declare(binding, "resets", list(to = one_of(resets, c("zero", "declared_initial"), "resets")), replace)
  }
  binding
}

one_of <- function(value, allowed, label) {
  if (!is.character(value) || length(value) != 1L || !value %in% allowed) {
    binding_stop("`%s` is one of %s", label, quoted(allowed))
  }
  value
}

#' @rdname binding_events
#' @export
binding_flags <- function(binding, ..., replace = FALSE) {
  check_binding(binding, "data-binding")
  flags <- list(...)
  if (!length(flags) || is.null(names(flags)) || !all(names(flags) %in% c("mdv", "cens"))) {
    binding_stop("flags are given by role, as in `binding_flags(mdv = binding_flag(\"1\", \"0\"))`; the roles are `mdv` and `cens`")
  }
  for (role in names(flags)) {
    binding <- declare(binding, paste0(role, "_mapping"), as_flag(flags[[role]], role), replace)
  }
  binding
}

#' @rdname binding_events
#' @export
binding_flag <- function(true, false, blank = c("error", "false")) {
  blank <- match.arg(blank)
  true <- as.character(true)
  false <- as.character(false)
  if (!length(true) || !length(false)) binding_stop("a flag needs at least one code for true and one for false")
  both <- intersect(true, false)
  if (length(both)) binding_stop("the code %s is given as true and as false", quoted(both))
  structure(
    c(list(true_values = do.call(mantra_array, as.list(true)), false_values = do.call(mantra_array, as.list(false))),
      if (identical(blank, "false")) list(blank_is_false = TRUE)),
    class = "mantra_binding_flag"
  )
}

as_flag <- function(flag, label) {
  if (!inherits(flag, "mantra_binding_flag")) binding_stop("`%s` is a `binding_flag(true = , false = )`", label)
  unclass(flag)
}

#' Declare units and conversions
#'
#' `binding_units()` declares the units of time, amount, concentration and infusion rate. MANTRA needs
#' all four, including the rate for a study without infusions. A string such as `"mg"` is a unit that
#' needs no conversion. `binding_unit()` converts from the source's unit to the one in the events.
#'
#' The concentration conversion is also applied to the limits of quantification.
#'
#' @inheritParams binding_columns
#' @param time,amount,concentration,rate A UCUM unit, or a `binding_unit()`.
#' @param source,canonical The unit in the data and the unit in the events.
#' @param factor The number that multiplies a value in the source's unit. If it is left out,
#'   [mantra_units()] supplies it, which needs the executable.
#' @return The profile, or for `binding_unit()` a conversion.
#' @examples
#' binding_unit("min", "h", factor = 1 / 60)
#' records <- data.frame(PT = "P01", MIN = 0, TYPE = "S")
#' mantra_binding(records, profile_id = "records") |>
#'   binding_units(time = binding_unit("min", "h", factor = 1 / 60), amount = "mg",
#'     concentration = binding_unit("ng/mL", "mg/L", factor = 0.001), rate = "mg/h")
#' @export
binding_units <- function(binding, time = NULL, amount = NULL, concentration = NULL, rate = NULL, replace = FALSE) {
  check_binding(binding, "data-binding")
  given <- Filter(Negate(is.null), list(time = time, amount = amount, concentration = concentration, rate = rate))
  for (quantity in names(given)) {
    binding <- declare(binding, c("units", quantity), as_unit(given[[quantity]], quantity), replace)
  }
  binding
}

#' @rdname binding_units
#' @export
binding_unit <- function(source, canonical = source, factor = NULL) {
  for (unit in list(source, canonical)) {
    if (!is.character(unit) || length(unit) != 1L || is.na(unit) || !nzchar(unit)) {
      binding_stop("a unit is a UCUM code such as \"ng/mL\"")
    }
  }
  if (is.null(factor)) {
    factor <- if (identical(source, canonical)) 1 else {
      tidy_factor(mantra_units(source, to = canonical, progress = FALSE)$factor)
    }
  }
  if (!is.numeric(factor) || length(factor) != 1L || !is.finite(factor) || factor <= 0) {
    binding_stop("the factor from `%s` to `%s` is a positive number", source, canonical)
  }
  structure(list(source_unit = source, canonical_unit = canonical, factor = factor), class = "mantra_binding_unit")
}

# A factor that is a short decimal but for the last bit, such as 0.0010000000000000002, as that decimal.
tidy_factor <- function(factor) {
  short <- signif(factor, 12L)
  if (abs(short / factor - 1) < 4 * .Machine$double.eps) short else factor
}

#' @export
print.mantra_binding_unit <- function(x, ...) {
  cat(unit_line(x), "\n", sep = "")
  invisible(x)
}

unit_line <- function(x) {
  if (identical(x$source_unit, x$canonical_unit)) return(x$source_unit)
  sprintf("%s to %s, times %s", x$source_unit, x$canonical_unit, json_number(x$factor))
}

as_unit <- function(unit, label) {
  if (inherits(unit, "mantra_binding_unit")) return(unclass(unit))
  if (is.character(unit) && length(unit) == 1L) return(unclass(binding_unit(unit)))
  binding_stop("`%s` is a unit such as \"mg\", or a `binding_unit()`", label)
}

# ---- covariates, series and dose tags -----------------------------------------------------------

#' Declare covariates, series and dose tags
#'
#' A column that describes the participant or the dose is declared with an id, a type and a rule for
#' missing values.
#'
#' * `binding_covariate()` is for a value that is the same on every row of a participant, such as
#'   baseline weight. Binding fails if the value differs within a participant.
#' * `binding_series()` is for a value that changes during the study, such as creatinine clearance or
#'   an occasion number. A record is written at the first row and at each change.
#' * `binding_dose_tag()` is for a property of the dose, such as the formulation. The column is read on
#'   dose rows and ignored on the others.
#'
#' Give a `unit` for a number or `levels` for a category.
#'
#' @inheritParams binding_columns
#' @param column The column.
#' @param id The id in the events, which a model refers to. The default is the column's name.
#' @param unit The unit of a numeric value, or a [binding_unit()].
#' @param levels For a category, a named vector from source code to level, as in
#'   `c(TAB = "tablet")`, or the levels themselves if the codes are the levels.
#' @param lower,upper Inclusive limits in the canonical unit. Binding fails for a value outside them.
#' @param missing `"forbidden"` if every value must be present. Otherwise a named vector from
#'   source code to the name of a missing state, as in `c("." = "not_reported")`. The name of a blank
#'   cell is `"<blank>"`.
#' @param occurrence For a series that only marks that something happened, a [binding_flag()] with the
#'   codes that mark it.
#' @return The profile.
#' @examples
#' visits <- data.frame(ID = "001", WT = 70, CRCL = 95, FORM = "TAB")
#' mantra_binding(visits, profile_id = "visits") |>
#'   binding_covariate(WT, unit = "kg", lower = 30, upper = 200, missing = "forbidden") |>
#'   binding_series(CRCL, unit = "mL/min", missing = c("<blank>" = "not_measured")) |>
#'   binding_dose_tag(FORM, levels = c(TAB = "tablet", SOL = "solution"), missing = "forbidden")
#' @export
binding_covariate <- function(binding, column, id = NULL, unit = NULL, levels = NULL, lower = NULL, upper = NULL,
                              missing = NULL, replace = FALSE) {
  check_binding(binding)
  column <- select_column(binding, rlang::enquo(column), "column")
  # An ordinary profile wants the codes of a category even where they are the levels.
  if (!is.null(levels) && is.null(names(levels)) && identical(binding$kind, "data-binding")) {
    levels <- rlang::set_names(as.character(levels))
  }
  entry <- value_entry(column, id, unit, levels, lower, upper, missing, "covariate")
  declare_entry(binding, entry_path(binding, "covariate"), entry, replace, "covariate")
}

#' @rdname binding_covariate
#' @export
binding_series <- function(binding, column, id = NULL, unit = NULL, levels = NULL, lower = NULL, upper = NULL,
                           missing = NULL, occurrence = NULL, replace = FALSE) {
  check_binding(binding)
  column <- select_column(binding, rlang::enquo(column), "column")
  entry <- value_entry(column, id, unit, levels, lower, upper, missing, "series", occurrence)
  declare_entry(binding, entry_path(binding, "series"), entry, replace, "series")
}

#' @rdname binding_covariate
#' @export
binding_dose_tag <- function(binding, column, id = NULL, levels = NULL, missing = NULL, replace = FALSE) {
  check_binding(binding)
  column <- select_column(binding, rlang::enquo(column), "column")
  id <- as.character(or_default(id, column))
  if (is.null(levels)) binding_stop("the dose tag `%s` needs its `levels`", id)
  category <- level_part(levels)
  states <- missing_part(missing, id)
  entry <- c(
    list(column = column, declaration = list(id = id, levels = category$levels, missingness = states$declaration)),
    if (length(category$codes)) list(level_codes = category$codes), if (length(states$codes)) list(missing_codes = states$codes)
  )
  declare_entry(binding, entry_path(binding, "dose_tag"), entry, replace, "dose tag")
}

entry_path <- function(binding, kind) {
  if (identical(binding$kind, "adppk-import")) {
    c("covariates", c(covariate = "invariant", series = "series", dose_tag = "dose_tags")[[kind]])
  } else {
    c(covariate = "covariate_columns", series = "series_columns", dose_tag = "dose_tag_columns")[[kind]]
  }
}

blank_name <- "<blank>"
blank_codes <- function(codes) {
  names(codes)[names(codes) == blank_name] <- ""
  codes
}

level_part <- function(levels) {
  # Codes that are the levels need no map.
  if (is.null(names(levels))) return(list(codes = NULL, levels = do.call(mantra_array, as.list(as.character(levels)))))
  codes <- blank_codes(code_map(levels, label = "levels"))
  list(codes = codes, levels = do.call(mantra_array, as.list(unique(unlist(codes, use.names = FALSE)))))
}

missing_part <- function(missing, id) {
  if (is.null(missing)) {
    binding_stop("say how `%s` treats a missing value: `missing = \"forbidden\"`, or codes such as `c(\".\" = \"not_reported\")`", id)
  }
  if (identical(missing, "forbidden")) return(list(declaration = list(policy = "forbidden"), codes = NULL))
  codes <- blank_codes(code_map(missing, label = "missing"))
  states <- unique(unlist(codes, use.names = FALSE))
  list(declaration = list(policy = "explicit_states", states = do.call(mantra_array, as.list(states))), codes = codes)
}

value_entry <- function(column, id, unit, levels, lower, upper, missing, what, occurrence = NULL) {
  id <- as.character(or_default(id, column))
  if (sum(!is.null(unit), !is.null(levels), !is.null(occurrence)) != 1L) {
    binding_stop("the %s `%s` needs a `unit` for a number%s `levels` for a category%s", what, id,
      if (identical(what, "series")) "," else " or", if (identical(what, "series")) ", or an `occurrence` flag" else "")
  }
  states <- missing_part(missing, id)
  extra <- list()
  if (!is.null(unit)) {
    conversion <- as_unit(unit, "unit")
    value <- c(list(type = "numeric", unit = conversion$canonical_unit),
      if (!is.null(lower)) list(lower = lower), if (!is.null(upper)) list(upper = upper))
    extra$unit_conversion <- conversion
  } else {
    if (!is.null(lower) || !is.null(upper)) binding_stop("`%s`: only a number has limits", id)
    if (!is.null(levels)) {
      category <- level_part(levels)
      value <- list(type = "categorical", levels = category$levels)
      if (length(category$codes)) extra$level_codes <- category$codes
    } else {
      value <- list(type = "marker")
      extra$occurrence <- as_flag(occurrence, "occurrence")
    }
  }
  if (length(states$codes)) extra$missing_codes <- states$codes
  c(list(column = column, declaration = list(id = id, value = value, missingness = states$declaration)), extra)
}

# ---- doses --------------------------------------------------------------------------------------

#' Describe doses
#'
#' `binding_route()` and `binding_compartment()` read the route of each dose from a column of codes.
#' If both are declared they must agree on every dose. `binding_repeats()` declares additional doses,
#' and `binding_steady_state()` declares doses given at steady state.
#'
#' A compartment code is used here to find the route. The model determines the compartment that
#' receives the dose. Without either column, set one route for every dose with the `default_route` of
#' [binding_events()].
#'
#' @inheritParams binding_columns
#' @param column The column of codes.
#' @param codes A named vector from source code to meaning. Routes are `"bolus"`, `"infusion"`,
#'   `"extravascular"` and `"extravascular_infusion"`. Steady-state codes are `"none"`, `"replace"`,
#'   `"add"` and `"replace_from_current"`.
#' @param default The route where the cells are blank.
#' @param count,interval The columns with the number of additional doses (`ADDL`) and the interval
#'   between doses (`II`). The interval is in the unit of time.
#' @param history `"held_at_record"` to keep covariates at the values on the dose row for all earlier
#'   implied doses. Without it, a model that reads such a value refuses the events.
#' @return The profile.
#' @examples
#' doses <- data.frame(ID = "001", ROUTE = "PO", ADDL = 3, II = 24)
#' mantra_binding(doses, profile_id = "doses") |>
#'   binding_route(ROUTE, codes = c(PO = "extravascular", IVI = "infusion")) |>
#'   binding_repeats(count = ADDL, interval = II)
#' @export
binding_route <- function(binding, column, codes, default = NULL, replace = FALSE) {
  check_binding(binding, "data-binding")
  binding <- coded_column(binding, rlang::enquo(column), "route", "route_mappings", codes, binding_route_names, replace)
  if (is.null(default)) return(binding)
  declare(binding, "default_route", one_of(default, binding_route_names, "default"), replace)
}

#' @rdname binding_route
#' @export
binding_compartment <- function(binding, column, codes, replace = FALSE) {
  check_binding(binding, "data-binding")
  coded_column(binding, rlang::enquo(column), "compartment", "compartment_mappings", codes, binding_route_names, replace)
}

coded_column <- function(binding, quo, role, field, codes, allowed, replace) {
  column <- select_column(binding, quo, "column")
  codes <- code_map(codes, allowed)
  declare(declare(binding, c("columns", role), column, replace), field, codes, replace)
}

#' @rdname binding_route
#' @export
binding_repeats <- function(binding, count, interval, replace = FALSE) {
  check_binding(binding, "data-binding")
  count <- select_column(binding, rlang::enquo(count), "count")
  interval <- select_column(binding, rlang::enquo(interval), "interval")
  declare(declare(binding, c("columns", "addl"), count, replace), c("columns", "ii"), interval, replace)
}

#' @rdname binding_route
#' @export
binding_steady_state <- function(binding, column, codes, interval, history = NULL, replace = FALSE) {
  check_binding(binding, "data-binding")
  column <- select_column(binding, rlang::enquo(column), "column")
  interval <- select_column(binding, rlang::enquo(interval), "interval")
  value <- c(list(codes = code_map(codes, c("none", "replace", "add", "replace_from_current"))),
    if (!is.null(history)) list(history = one_of(history, "held_at_record", "history")))
  binding <- declare(binding, c("columns", "ss"), column, replace)
  binding <- declare(binding, c("columns", "ii"), interval, replace)
  declare(binding, "steady_state", value, replace)
}

# ---- results ------------------------------------------------------------------------------------

#' Describe measured results
#'
#' `binding_endpoint()` maps an assay or analyte code to an endpoint of the model.
#' `binding_observation_units()` converts each result by the unit on its own row.
#' `binding_censoring()` is for results that can be above a limit or between two limits. Without it,
#' every row that the `cens` flag marks is below the lower limit.
#'
#' Once an endpoint column is mapped, every observation row needs a known code, including rows for
#' missing, censored and excluded results. Dose rows do not.
#'
#' Keep one result on each row. All conversions of `binding_observation_units()` go to the one
#' concentration unit in [binding_units()], and apply to the limits too. Endpoints with other
#' dimensions, such as a symptom score beside a concentration, cannot be converted in this way.
#'
#' @inheritParams binding_columns
#' @param column The column of codes.
#' @param codes A named vector from source code to endpoint id, or for `binding_censoring()` to
#'   `"left"`, `"right"` or `"interval"`.
#' @param conversions A named list from unit code to [binding_unit()].
#' @param uloq The column with the upper limit.
#' @return The profile.
#' @examples
#' results <- data.frame(ID = "001", DVID = 1, DVU = "ng/mL")
#' mantra_binding(results, profile_id = "results") |>
#'   binding_endpoint(DVID, codes = c("1" = "PARENT", "2" = "METABOLITE")) |>
#'   binding_observation_units(DVU, conversions = list(
#'     "ng/mL" = binding_unit("ng/mL", "mg/L", factor = 0.001)
#'   ))
#' @export
binding_endpoint <- function(binding, column, codes, replace = FALSE) {
  check_binding(binding, "data-binding")
  coded_column(binding, rlang::enquo(column), "endpoint", "endpoint_mappings", codes, NULL, replace)
}

#' @rdname binding_endpoint
#' @export
binding_observation_units <- function(binding, column, conversions, replace = FALSE) {
  check_binding(binding)
  column <- select_column(binding, rlang::enquo(column), "column")
  conversions <- unit_map(conversions)
  if (identical(binding$kind, "adppk-import")) {
    return(declare(binding, c("units", "observation"), list(by = "column", column = column, conversions = conversions), replace))
  }
  declare(declare(binding, c("columns", "observation_unit"), column, replace), "observation_units", conversions, replace)
}

unit_map <- function(conversions) {
  if (!is.list(conversions) || is.null(names(conversions)) || !all(nzchar(names(conversions)))) {
    binding_stop("`conversions` is a named list from unit code to `binding_unit()`")
  }
  conversions <- Map(as_unit, conversions, names(conversions))
  canonical <- unique(vapply(conversions, function(unit) unit$canonical_unit, ""))
  if (length(canonical) > 1L) binding_stop("the conversions go to different units: %s", quoted(canonical))
  conversions
}

#' @rdname binding_endpoint
#' @export
binding_censoring <- function(binding, column, codes, uloq = NULL, replace = FALSE) {
  check_binding(binding, "data-binding")
  binding <- coded_column(binding, rlang::enquo(column), "cens_direction", "cens_direction_mapping", codes,
    c("left", "right", "interval"), replace)
  uloq <- rlang::enquo(uloq)
  if (rlang::quo_is_null(uloq)) return(binding)
  declare(binding, c("columns", "uloq"), select_column(binding, uloq, "uloq"), replace)
}

# ---- order, other fields, clearing --------------------------------------------------------------

#' Order records, set other fields and clear declarations
#'
#' `binding_order()` orders records at one time when the data have no `order` column or the cell is
#' blank. Lower numbers come first. `binding_field()` writes any field of the profile by its JSON
#' pointer, for the parts that have no function of their own. `binding_clear()` removes a
#' declaration.
#'
#' MANTRA refuses simultaneous doses and observations whose order the profile does not say.
#'
#' @inheritParams binding_columns
#' @param dose,infusion,observation,reset Whole numbers. `dose` covers bolus and extravascular doses.
#' @param pointer A JSON pointer such as `"/timeline/origin/name"`.
#' @param value The value, as for [mantra_document_put()]. Use [mantra_array()] for an array with one
#'   element.
#' @param ... For `binding_clear()`, strings: a role, the id of a covariate, series or dose tag, a
#'   field of the profile such as `"default_route"`, or a pointer.
#' @return The profile.
#' @examples
#' records <- data.frame(PT = "P01", MIN = 0, TYPE = "S", MISS = 1)
#' profile <- mantra_binding(records, profile_id = "records") |>
#'   binding_columns(id = PT, time = MIN, evid = TYPE, mdv = MISS) |>
#'   binding_order(observation = 0, dose = 1)
#' binding_clear(profile, "mdv")
#' @export
binding_order <- function(binding, dose = NULL, infusion = NULL, observation = NULL, reset = NULL, replace = FALSE) {
  check_binding(binding, "data-binding")
  given <- Filter(Negate(is.null), list(dose = dose, infusion = infusion, observation = observation, reset = reset))
  for (kind in names(given)) {
    order <- given[[kind]]
    if (!is.numeric(order) || length(order) != 1L || is.na(order) || order != round(order)) {
      binding_stop("`%s` is a whole number", kind)
    }
    binding <- declare(binding, c("event_priorities", kind), order, replace)
  }
  binding
}

pointer_path <- function(pointer) {
  if (!is.character(pointer) || length(pointer) != 1L || !startsWith(pointer, "/")) {
    binding_stop("a field is named by a JSON pointer such as \"/default_route\"")
  }
  tokens <- strsplit(substring(pointer, 2L), "/", fixed = TRUE)[[1]]
  gsub("~0", "~", gsub("~1", "/", tokens, fixed = TRUE), fixed = TRUE)
}

# R values as `mantra_document_put()` reads them: a vector of several values is an array.
field_value <- function(value) {
  if (inherits(value, "mantra_binding_unit") || inherits(value, "mantra_binding_flag")) return(unclass(value))
  if (inherits(value, c("mantra_null", "mantra_integer"))) return(value)
  if (inherits(value, "mantra_array")) return(do.call(mantra_array, lapply(unclass(value), field_value)))
  if (is.list(value)) {
    if (is.null(names(value)) && length(value)) return(do.call(mantra_array, lapply(value, field_value)))
    return(lapply(value, field_value))
  }
  if (length(value) > 1L) return(do.call(mantra_array, as.list(value)))
  value
}

#' @rdname binding_order
#' @export
binding_field <- function(binding, pointer, value, replace = FALSE) {
  check_binding(binding)
  path <- pointer_path(pointer)
  if (any(grepl("^(0|[1-9][0-9]*|-)$", path))) {
    binding_stop("`%s` is inside an array; write the whole array at the field above it", pointer)
  }
  declare(binding, path, field_value(value), replace, label = pointer)
}

# The codes each role is read through, which go with the column.
role_fields <- list(mdv = "mdv_mapping", cens = "cens_mapping", cens_direction = "cens_direction_mapping",
  route = "route_mappings", compartment = "compartment_mappings", endpoint = "endpoint_mappings",
  observation_unit = "observation_units", ss = "steady_state")

#' @rdname binding_order
#' @export
binding_clear <- function(binding, ...) {
  check_binding(binding)
  for (name in as.character(c(...))) {
    if (startsWith(name, "/")) {
      binding$profile <- part_put(binding$profile, pointer_path(name), NULL)
      next
    }
    found <- list()
    if (!is.null(part_get(binding$profile, c("columns", name)))) {
      found <- list(function(profile) {
        profile <- part_put(profile, c("columns", name), NULL)
        if (!is.null(role_fields[[name]])) profile[[role_fields[[name]]]] <- NULL
        profile
      })
    }
    for (kind in c("covariate", "series", "dose_tag")) {
      local({
        path <- entry_path(binding, kind)
        held <- unclass(part_get(binding$profile, path))
        keep <- vapply(held, function(item) !identical(item$declaration$id, name), TRUE)
        if (!all(keep)) {
          left <- if (any(keep)) do.call(mantra_array, held[keep])
          found <<- c(found, list(function(profile) part_put(profile, path, left)))
        }
      })
    }
    if (!length(found) && !is.null(binding$profile[[name]])) {
      found <- list(function(profile) part_put(profile, name, NULL))
    }
    if (!length(found)) binding_stop("nothing named `%s` is declared", name)
    if (length(found) > 1L) binding_stop("`%s` names more than one declaration; clear it by its pointer", name)
    binding$profile <- found[[1]](binding$profile)
  }
  binding
}

# ---- what is still to be said -------------------------------------------------------------------

# One line for each part a profile needs and does not have, by field.
binding_unresolved <- function(binding) {
  if (identical(binding$kind, "adppk-import")) return(adppk_unresolved(binding))
  profile <- binding$profile
  columns <- profile$columns
  said <- character()
  need <- function(condition, field, text) if (isTRUE(condition)) said[[field]] <<- text
  has <- function(role) !is.null(columns[[role]])
  for (role in c("id", "time", "evid")) need(!has(role), paste0("/columns/", role), sprintf("the column for `%s`", role))
  classes <- unlist(profile$event_codes)
  need(!length(classes), "/event_codes", "what the codes of `evid` mean: `binding_events()`")
  need("observation" %in% classes && !has("dv"), "/columns/dv", "the column for `dv`, since there are observations")
  doses <- any(c("dose", "reset_then_dose") %in% classes)
  need(doses && !has("amt") && !(has("rate") && has("dur")), "/columns/amt",
    "the column for `amt`, or both `rate` and `dur`, since there are doses")
  need(doses && is.null(profile$default_route) && !has("route") && !has("compartment"), "/default_route",
    "the route of the doses: a `default_route`, or `binding_route()`")
  need(any(c("reset", "reset_then_dose") %in% classes) && is.null(profile$resets), "/resets",
    "what a reset sets the amounts to: `resets` in `binding_events()`")
  for (role in names(role_fields)) {
    field <- role_fields[[role]]
    need(has(role) && is.null(profile[[field]]), paste0("/", field), sprintf("the codes of `%s`", role))
    need(!has(role) && !is.null(profile[[field]]), paste0("/columns/", role),
      sprintf("the column for `%s`, whose codes are declared", role))
  }
  need((has("addl") || has("ss")) && !has("ii"), "/columns/ii", "the column for `ii`, the dosing interval")
  need(has("cens") && !has("cens_direction") && !has("lloq"), "/columns/lloq",
    "the column for `lloq`, since results can be censored")
  for (quantity in c("time", "amount", "concentration", "rate")) {
    need(is.null(profile$units[[quantity]]), paste0("/units/", quantity), sprintf("the unit of %s", quantity))
  }
  said
}

#' @export
print.mantra_binding <- function(x, ...) {
  profile <- x$profile
  adppk <- identical(x$kind, "adppk-import")
  cat(sprintf("<%s> %s%s\n", if (adppk) "MANTRA ADPPK request" else "MANTRA binding profile",
    or_default(profile$id, "(no id)"), if (is.null(x$source)) "" else paste0(", for ", x$source)))
  if (adppk) print_adppk(profile) else print_profile(profile)
  used <- binding_used(x)
  unused <- setdiff(x$header, used)
  if (length(unused)) cat("  unused columns:", paste(unused, collapse = ", "), "\n")
  absent <- if (!is.null(x$header)) setdiff(used, x$header)
  if (length(absent)) cat("  not in the data:", paste(absent, collapse = ", "), "\n")
  open <- binding_unresolved(x)
  if (length(open)) {
    cat("  still to declare:\n", paste0("    ", open, "\n"), sep = "")
  } else {
    cat("  nothing left to declare; `binding_check()` binds the data with it\n")
  }
  invisible(x)
}

# Every source column a profile reads.
binding_used <- function(binding) {
  found <- character()
  walk <- function(value, name = "") {
    if (is.character(value) && name %in% c("column", "origin_column")) found <<- c(found, value)
    if (is.list(value)) {
      names <- or_default(names(value), rep("", length(value)))
      for (index in seq_along(value)) walk(value[[index]], names[[index]])
    }
  }
  walk(binding$profile)
  unique(c(unlist(binding$profile$columns, use.names = FALSE), found,
    if (identical(binding$kind, "adppk-import")) adppk_used(binding$profile)))
}

code_line <- function(codes) paste(sprintf("%s = %s", shown_code(names(codes)), unlist(codes)), collapse = ", ")
shown_code <- function(codes) ifelse(nzchar(codes), codes, "(blank)")
flag_line <- function(flag) {
  sprintf("true %s, false %s%s", paste(shown_code(unlist(flag$true_values)), collapse = " "),
    paste(shown_code(unlist(flag$false_values)), collapse = " "), if (isTRUE(flag$blank_is_false)) " or blank" else "")
}

entry_line <- function(entry) {
  declared <- entry$declaration
  value <- declared$value
  text <- if (!is.null(declared$levels)) {
    paste(unlist(declared$levels), collapse = ", ")
  } else if (identical(value$type, "numeric")) {
    limits <- c(if (!is.null(value$lower)) paste("from", json_number(value$lower)),
      if (!is.null(value$upper)) paste("to", json_number(value$upper)))
    conversion <- entry$unit_conversion
    paste(c(if (is.null(conversion)) value$unit else unit_line(conversion), limits), collapse = " ")
  } else if (identical(value$type, "categorical")) {
    paste(unlist(value$levels), collapse = ", ")
  } else {
    "marks an occurrence"
  }
  missing <- if (identical(declared$missingness$policy, "forbidden")) "no missing values" else {
    paste("missing:", if (length(entry$missing_codes)) code_line(entry$missing_codes) else
      paste(unlist(declared$missingness$states), collapse = ", "))
  }
  sprintf("%s%s: %s; %s", declared$id, if (identical(declared$id, entry$column)) "" else paste0(" from ", entry$column),
    text, missing)
}

print_entries <- function(title, entries) {
  if (length(entries)) cat("  ", title, ":\n", paste0("    ", vapply(unclass(entries), entry_line, ""), "\n"), sep = "")
}

print_profile <- function(profile) {
  columns <- unlist(profile$columns)
  if (length(columns)) {
    columns <- columns[order(match(names(columns), binding_roles))]
    cat("  columns:\n", paste0("    ", format(names(columns)), "  ", columns, "\n"), sep = "")
  }
  line <- function(title, text) if (length(text) && nzchar(text)) cat("  ", title, ": ", text, "\n", sep = "")
  if (length(profile$event_codes)) line("rows", code_line(profile$event_codes))
  line("default route", or_default(profile$default_route, ""))
  for (field in c("route_mappings", "compartment_mappings", "endpoint_mappings", "cens_direction_mapping")) {
    if (length(profile[[field]])) line(gsub("_", " ", sub("_mappings?$", "", field)), code_line(profile[[field]]))
  }
  for (role in c("mdv", "cens")) {
    flag <- profile[[paste0(role, "_mapping")]]
    if (!is.null(flag)) line(role, flag_line(flag))
  }
  if (length(profile$units)) {
    cat("  units:\n", paste0("    ", format(names(profile$units)), "  ", vapply(profile$units, unit_line, ""), "\n"), sep = "")
  }
  if (length(profile$observation_units)) {
    line("units of results", paste(vapply(profile$observation_units, unit_line, ""), collapse = "; "))
  }
  print_entries("covariates", profile$covariate_columns)
  print_entries("series", profile$series_columns)
  print_entries("dose tags", profile$dose_tag_columns)
  shown <- c("schema_version", "id", "columns", "event_codes", "default_route", "route_mappings", "compartment_mappings",
    "endpoint_mappings", "cens_direction_mapping", "mdv_mapping", "cens_mapping", "units", "observation_units",
    "covariate_columns", "series_columns", "dose_tag_columns")
  other <- setdiff(names(profile), shown)
  if (length(other)) line("also set", paste(other, collapse = ", "))
}

#' @export
as.character.mantra_binding <- function(x, ...) binding_text(x)

# With the JSON it was read from, so that passing the list on passes those bytes: every digit of a
# conversion factor, and an array of one code as an array.
#' @export
as.list.mantra_binding <- function(x, ...) {
  text <- binding_text(x)
  structure(jsonlite::fromJSON(text, simplifyVector = FALSE), class = "mantra_result", json = text,
    command = if (identical(x$kind, "adppk-import")) "ADPPK request" else "binding profile")
}
