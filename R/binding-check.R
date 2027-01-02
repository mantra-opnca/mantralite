# A profile checked against data, written, tried and turned back into R code. MANTRA does the
# checking and the binding: what is found here without it is only what has not been declared.

# The columns read through codes: what field holds the codes, and on which rows they are read.
binding_coded <- function(binding) {
  if (identical(binding$kind, "adppk-import")) return(adppk_coded(binding$profile))
  profile <- binding$profile
  columns <- profile$columns
  part <- function(field, column, codes, rows, blank = NULL) {
    if (is.null(column) || is.null(codes)) return(NULL)
    list(field = field, column = column, codes = codes, rows = rows, blank = blank)
  }
  flag <- function(field, column, mapping) {
    part(field, column, flag_codes(mapping), "observation", if (isTRUE(mapping$blank_is_false)) "false")
  }
  c(
    list(
      part("evid", columns$evid, profile$event_codes, "all"),
      flag("mdv", columns$mdv, profile$mdv_mapping), flag("cens", columns[["cens"]], profile$cens_mapping),
      part("cens_direction", columns$cens_direction, profile$cens_direction_mapping, "censored"),
      part("endpoint", columns$endpoint, profile$endpoint_mappings, "observation"),
      part("observation_unit", columns$observation_unit,
        lapply(profile$observation_units, function(unit) unit$source_unit), "observation", "no value"),
      part("route", columns$route, profile$route_mappings, "dose", or_default(profile$default_route, NULL)),
      part("compartment", columns$compartment, profile$compartment_mappings, "dose", or_default(profile$default_route, NULL)),
      part("ss", columns$ss, profile$steady_state$codes, "dose", "none")
    ),
    entry_coded(profile$covariate_columns, "all"), entry_coded(profile$series_columns, "all"),
    entry_coded(profile$dose_tag_columns, "dose")
  )
}

flag_codes <- function(mapping) {
  if (is.null(mapping)) return(NULL)
  true <- unlist(mapping$true_values)
  false <- unlist(mapping$false_values)
  as.list(c(rlang::set_names(rep("true", length(true)), true), rlang::set_names(rep("false", length(false)), false)))
}

entry_coded <- function(entries, rows) {
  lapply(unclass(entries), function(entry) {
    levels <- or_default(entry$declaration$levels, entry$declaration$value$levels)
    codes <- if (!is.null(entry$occurrence)) flag_codes(entry$occurrence) else entry$level_codes
    if (is.null(codes) && !is.null(levels)) codes <- as.list(rlang::set_names(unlist(levels), unlist(levels)))
    if (is.null(codes)) return(NULL)
    list(field = entry$declaration$id, column = entry$column, codes = c(codes, entry$missing_codes), rows = rows,
      blank = NULL)
  })
}

#' List the codes in the data and the meaning of each
#'
#' Counts the codes of every column that the profile reads through codes, on the rows where the
#' column is read. A code without a meaning has `NA`, and binding would fail on it.
#'
#' Flags and endpoints are counted on observation rows, routes and dose tags on dose rows. A missing
#' flag on a dose row is therefore not counted.
#'
#' @param binding A profile from [mantra_binding()] or [mantra_adppk()].
#' @param data The CSV file's path or the data frame.
#' @return A data frame with the columns `field`, `column`, `code`, `rows` and `meaning`.
#' @examples
#' study <- system.file("extdata", "study", package = "mantralite")
#' profile <- mantra_binding(file.path(study, "study.csv"),
#'   profile = file.path(study, "binding.json"))
#' binding_codes(profile, file.path(study, "study.csv"))
#' @export
binding_codes <- function(binding, data) {
  check_binding(binding)
  cells <- binding_cells(data)
  parts <- Filter(Negate(is.null), binding_coded(binding))
  lost <- setdiff(vapply(parts, function(part) part$column, ""), names(cells))
  if (length(lost)) binding_stop("the data have no column named %s", quoted(lost))
  events <- Filter(function(part) identical(part$field, "evid"), parts)
  class <- if (length(events)) unlist(events[[1]]$codes)[cells[[events[[1]]$column]]] else rep(NA_character_, nrow(cells))
  censored <- Filter(function(part) identical(part$field, "cens"), parts)
  raised <- if (length(censored)) unlist(censored[[1]]$codes)[cells[[censored[[1]]$column]]] %in% "true" else FALSE
  rows <- lapply(parts, function(part) {
    read <- switch(part$rows,
      all = rep(TRUE, nrow(cells)),
      observation = class %in% "observation",
      dose = class %in% c("dose", "reset_then_dose"),
      censored = class %in% "observation" & raised)
    counts <- table(cells[[part$column]][read])
    # `table()` names a blank cell "".
    codes <- names(counts)
    meaning <- unname(vapply(codes, function(code) {
      at <- match(code, names(part$codes))
      if (!is.na(at)) as.character(part$codes[[at]]) else if (!nzchar(code)) or_default(part$blank, NA_character_) else NA_character_
    }, ""))
    data.frame(field = rep(part$field, length(codes)), column = rep(part$column, length(codes)), code = codes,
      rows = as.integer(counts), meaning = as.character(meaning))
  })
  empty <- data.frame(field = character(), column = character(), code = character(), rows = integer(), meaning = character())
  do.call(rbind, c(list(empty), rows))
}

# The data as a file, for a command. A data frame is written as `mantra_bind_data()` writes it.
binding_file <- function(data, scratch) {
  if (is.character(data) && length(data) == 1L) {
    if (!file.exists(data)) binding_stop("there is no file `%s`", data)
    return(normalizePath(data))
  }
  if (!is.data.frame(data)) binding_stop("the data are a CSV file's path or a data frame")
  path <- file.path(scratch, "data.csv")
  utils::write.csv(data, path, row.names = FALSE, na = "")
  path
}

binding_scratch <- function(env = parent.frame()) {
  scratch <- tempfile("mantralite-binding-")
  dir.create(scratch)
  do.call(on.exit, list(substitute(unlink(path, recursive = TRUE), list(path = scratch)), add = TRUE), envir = env)
  scratch
}

#' Check a profile against the data
#'
#' `binding_check()` binds the data in memory with the profile and reports what MANTRA finds, with
#' the field of the profile and the rows of the data. Nothing is written.
#'
#' Until the profile is complete, the result lists the declarations that are left and MANTRA is not
#' run. Rows in MANTRA's messages are numbered from 0, so data row 2 is the third row.
#'
#' @param binding A profile from [mantra_binding()] or [mantra_adppk()].
#' @param data The CSV file's path or the data frame that will be bound.
#' @return A `mantra_binding_check` list: `passed`, the declarations left as `unresolved`, the
#'   `findings` as a data frame (`layer`, `pointer`, `severity`, `code`, `message`) and the codes
#'   without a meaning as `unmapped`, in the form of [binding_codes()].
#' @examplesIf mantralite::mantra_cli_available()
#' study <- system.file("extdata", "study", package = "mantralite")
#' profile <- mantra_binding(file.path(study, "study.csv"),
#'   profile = file.path(study, "binding.json"))
#' binding_check(profile, file.path(study, "study.csv"))
#' @export
binding_check <- function(binding, data) {
  check_binding(binding)
  open <- binding_unresolved(binding)
  result <- list(passed = FALSE, unresolved = open, findings = no_findings(), unmapped = NULL, id = binding$profile$id)
  header <- binding_header(data)
  lost <- setdiff(binding_used(binding), header)
  if (length(lost)) {
    result$findings <- data.frame(layer = "data", pointer = "", severity = "error", code = "missing_column",
      message = sprintf("the data have no column named `%s`", lost))
  } else {
    codes <- binding_codes(binding, data)
    result$unmapped <- codes[is.na(codes$meaning), , drop = FALSE]
  }
  if (!length(open) && !length(lost)) {
    scratch <- binding_scratch()
    path <- file.path(scratch, "profile.json")
    writeLines(binding_text(binding), path, useBytes = TRUE)
    report <- suppressWarnings(mantra_document_check(path, schema = binding$kind,
      context = paste0("data=", binding_file(data, scratch)), format = "json", progress = FALSE))
    result$passed <- isTRUE(report$passed)
    result$findings <- do.call(rbind, c(list(no_findings()), lapply(report$layers, function(layer) {
      do.call(rbind, lapply(layer$diagnostics, function(finding) {
        data.frame(layer = or_default(layer$layer, ""), pointer = or_default(finding$instance_pointer, ""),
          severity = or_default(finding$severity, ""), code = or_default(finding$code, ""),
          message = or_default(finding$message, ""))
      }))
    })))
  }
  structure(result, class = "mantra_binding_check")
}

no_findings <- function() {
  data.frame(layer = character(), pointer = character(), severity = character(), code = character(), message = character())
}

#' @export
print.mantra_binding_check <- function(x, ...) {
  cat(sprintf("<binding check> %s: %s\n", x$id, if (x$passed) "the data bind with this profile" else "not ready"))
  if (length(x$unresolved)) cat("  still to declare:\n", paste0("    ", x$unresolved, "\n"), sep = "")
  for (index in seq_len(nrow(x$findings))) {
    finding <- x$findings[index, ]
    cat(sprintf("  %s%s: %s\n", finding$severity, if (nzchar(finding$pointer)) paste(" at", finding$pointer) else "", finding$message))
  }
  if (!x$passed && length(x$unmapped) && nrow(x$unmapped)) {
    cat("  codes without a meaning:\n")
    with(x$unmapped, cat(sprintf("    %s in %s (%d rows)\n", shown_code(code), column, rows), sep = ""))
  }
  invisible(x)
}

#' Write a checked profile
#'
#' Checks the profile against the data, as [binding_check()] does, and writes it as JSON if the data
#' bind. A profile that fails is not written, and an existing file is then left unchanged.
#'
#' @inheritParams binding_check
#' @param path The file to write, such as `"binding.json"`.
#' @param overwrite Replace an existing file.
#' @return The path, invisibly.
#' @seealso [mantra_bind_data()], which reads the file. [mantra_document_open()] opens the file as a
#'   draft that [mantra_document_guided()] can edit.
#' @examplesIf mantralite::mantra_cli_available()
#' study <- system.file("extdata", "study", package = "mantralite")
#' data <- file.path(study, "study.csv")
#' profile <- mantra_binding(data, profile = file.path(study, "binding.json"))
#' path <- tempfile(fileext = ".json")
#' binding_write(profile, path, data = data)
#' events <- mantra_bind_data(data, binding = path)
#' @export
binding_write <- function(binding, path, data, overwrite = FALSE) {
  check_binding(binding)
  if (file.exists(path) && !isTRUE(overwrite)) binding_stop("`%s` exists; use `overwrite = TRUE` to replace it", path)
  checked <- binding_check(binding, data)
  if (!checked$passed) {
    stop(structure(class = c("mantra_binding_error", "error", "condition"), list(
      message = paste0("the profile was not written\n", paste(utils::capture.output(print(checked)), collapse = "\n")),
      call = NULL, check = checked)))
  }
  partial <- paste0(path, ".partial")
  on.exit(unlink(partial), add = TRUE)
  writeLines(binding_text(binding), partial, useBytes = TRUE)
  if (!file.rename(partial, path)) binding_stop("could not write `%s`", path)
  invisible(path)
}

# ---- what the rows become -----------------------------------------------------------------------

# Runs the binding into `scratch` and returns the paths of what it wrote. A refused binding is an
# error that says what the reports say.
binding_run <- function(binding, data, scratch, text = binding_text(binding)) {
  adppk <- identical(binding$kind, "adppk-import")
  paths <- list(source = binding_file(data, scratch), profile = file.path(scratch, "profile.json"),
    events = file.path(scratch, "events.json"), report = file.path(scratch, "binding-report.json"))
  writeLines(text, paths$profile, useBytes = TRUE)
  arguments <- list(paths$source, output = paths$events, report_output = paths$report, progress = FALSE)
  if (adppk) {
    paths[c("import", "normalized", "resolved")] <- file.path(scratch,
      c("import-report.json", "normalized.csv", "resolved.binding.json"))
    arguments <- c(arguments, list(adppk_request = paths$profile, provenance_output = paths$import,
      normalized_output = paths$normalized, resolved_binding_output = paths$resolved))
  } else {
    arguments$binding <- paths$profile
  }
  failure <- tryCatch({
    suppressWarnings(do.call(mantra_bind_data, arguments))
    NULL
  }, mantra_error = function(error) error)
  report <- if (file.exists(paths$report)) jsonlite::fromJSON(read_text(paths$report), simplifyVector = FALSE)
  if (!is.null(failure) || !file.exists(paths$events)) {
    said <- c(binding_refusals(paths$import), vapply(report$diagnostics, function(one) or_default(one$message, ""), ""))
    if (!length(said) && !is.null(failure)) said <- conditionMessage(failure)
    stop(structure(class = c("mantra_binding_refused", "mantra_binding_error", "error", "condition"), list(
      message = paste(c("MANTRA could not bind this data.", said), collapse = "\n"), call = NULL,
      report = report, said = said)))
  }
  c(paths, list(said = report))
}

# The refusals of an ADPPK import report, by row.
binding_refusals <- function(path) {
  if (is.null(path) || !file.exists(path)) return(character())
  report <- jsonlite::fromJSON(read_text(path), simplifyVector = FALSE)
  vapply(or_default(report$refusals, or_default(report$diagnostics, list())), function(one) {
    paste0(if (!is.null(one$row)) sprintf("row %s: ", one$row), or_default(one$message, ""))
  }, "")
}

#' Preview the records a profile makes
#'
#' Binds the data in a temporary directory and returns the records as a data frame, to compare with
#' the rows they came from. Values, limits, amounts, rates and durations are in the canonical units.
#'
#' @inheritParams binding_check
#' @param kinds The kinds of record to return, or `NULL` for all, which includes the covariate and
#'   series records.
#' @return A data frame with one row for each record. `source_row` counts the rows of the data from
#'   1, and is `NA` for a record that no single row gave. `state` is the kind of record.
#' @examplesIf mantralite::mantra_cli_available()
#' study <- system.file("extdata", "study", package = "mantralite")
#' data <- file.path(study, "study.csv")
#' profile <- mantra_binding(data, profile = file.path(study, "binding.json"))
#' records <- binding_preview(profile, data)
#' head(records[, c("subject", "time", "state", "value", "amount")])
#' table(records$state)
#' @export
binding_preview <- function(binding, data, kinds = c("dose", "observation", "censored_observation",
                              "missing_observation", "excluded_observation", "reset")) {
  check_binding(binding)
  open <- binding_unresolved(binding)
  if (length(open)) binding_stop("the profile does not yet declare %s", paste(open, collapse = "; "))
  scratch <- binding_scratch()
  preview_records(binding_run(binding, data, scratch), kinds)
}

preview_records <- function(run, kinds) {
  events <- jsonlite::fromJSON(read_text(run$events), simplifyVector = FALSE)
  records <- events$records
  if (!is.null(kinds)) records <- Filter(function(record) record$kind %in% kinds, records)
  text <- function(name) vapply(records, function(record) as.character(or_default(record[[name]], NA)), "")
  number <- function(name) {
    vapply(records, function(record) {
      value <- record[[name]]
      if (is.numeric(value)) as.numeric(value) else NA_real_
    }, 0)
  }
  rows <- as.integer(number("source_row"))
  # An additional dose has a row number after the last row of the data, which the report maps back.
  for (one in run$said$dose_expansion) {
    rows[rows %in% one$record_row] <- as.integer(one$source_row)
  }
  tags <- vapply(records, function(record) {
    if (!length(record$tags)) return(NA_character_)
    paste(names(record$tags), vapply(record$tags, function(tag) as.character(unlist(tag))[[1]], ""), sep = " = ", collapse = ", ")
  }, "")
  out <- data.frame(source_row = rows + 1L, subject = text("subject"), time = number("time"), order = as.integer(number("order")),
    state = text("kind"), endpoint = text("endpoint"), value = number("value"), lloq = number("lloq"), uloq = number("uloq"),
    route = text("administration"), amount = number("amount"), rate = number("rate"), duration = number("duration"),
    tags = tags, reason = text("reason"))
  # A covariate or a series has an id and a value that may be a level.
  named <- vapply(records, function(record) as.character(or_default(record$covariate, or_default(record$series, NA))), "")
  if (!all(is.na(named))) {
    out$id <- named
    out$level <- vapply(records, function(record) if (is.character(record$value)) record$value else NA_character_, "")
  }
  attr(out, "units") <- unlist(events$units)
  out
}

# ---- a profile as R code ------------------------------------------------------------------------

#' Write the R code that builds a profile
#'
#' Returns the calls that make the profile again from data with the same columns, as text. The code
#' is run and compared with the profile before it is returned.
#'
#' A part of the profile that no function covers is written with [binding_field()].
#'
#' @param binding A profile from [mantra_binding()] or [mantra_adppk()].
#' @param data The data as the code should name them: a path, or the name of a data frame given with
#'   [as.name()].
#' @return The code, one string.
#' @examples
#' study <- system.file("extdata", "study", package = "mantralite")
#' profile <- mantra_binding(file.path(study, "study.csv"),
#'   profile = file.path(study, "binding.json"))
#' cat(binding_code(profile, "study.csv"))
#' @export
binding_code <- function(binding, data = "data.csv") {
  check_binding(binding)
  if (is.null(binding$header)) binding_stop("give the data to `mantra_binding()`: the code selects the columns by name")
  lost <- setdiff(binding_used(binding), binding$header)
  if (length(lost)) binding_stop("the data have no column named %s", quoted(lost))
  said <- binding_steps(binding)
  steps <- c(list(said$first), said$steps, said$extra)
  first <- steps[[1]]
  again <- replay(first, steps[-1], binding$header)
  if (!same_part(again$profile, binding$profile)) {
    binding_stop("this profile cannot be written as R code; use `mantra_binding(profile = )` with its file")
  }
  first <- as.call(append(as.list(first), list(data), after = 1L))
  paste(c(r_text(first), vapply(steps[-1], r_text, "", indent = "  ")), collapse = " |>\n  ")
}

# The calls that make a profile: the one that starts it, one for each part, and, in `extra` by
# field, those for what the functions do not say as the profile has it, written as it stands.
binding_steps <- function(binding) {
  steps <- if (identical(binding$kind, "adppk-import")) adppk_calls(binding$profile) else profile_calls(binding$profile)
  first <- steps[[1]]
  made <- replay(first, steps[-1], binding$header)
  extra <- list()
  for (field in union(names(binding$profile), names(made$profile))) {
    want <- binding$profile[[field]]
    if (identical(field, "schema_version") || same_part(want, made$profile[[field]])) next
    extra[[field]] <- if (is.null(want)) {
      rlang::call2("binding_clear", paste0("/", field))
    } else if (is.null(made$profile[[field]])) {
      rlang::call2("binding_field", paste0("/", field), value_call(want))
    } else {
      rlang::call2("binding_field", paste0("/", field), value_call(want), replace = TRUE)
    }
  }
  list(first = first, steps = steps[-1], extra = extra)
}

# Runs the calls, in this package and on a header alone.
replay <- function(first, steps, header) {
  here <- new.env(parent = topenv())
  here$.data_header <- stats::setNames(as.data.frame(matrix(character(), 0L, length(header))), header)
  value <- eval(as.call(append(as.list(first), list(quote(.data_header)), after = 1L)), here)
  for (step in steps) {
    here$.made <- value
    value <- eval(as.call(append(as.list(step), list(quote(.made)), after = 1L)), here)
  }
  value
}

# An R expression as code, broken over lines where it is long. Numbers are written so that R reads
# the same double.
r_text <- function(expr, indent = "", width = 84L) {
  if (is.null(expr)) return("NULL")
  if (rlang::is_symbol(expr)) return(paste(deparse(expr, backtick = TRUE), collapse = ""))
  if (is.character(expr)) return(encodeString(expr, quote = "\""))
  if (is.logical(expr)) return(as.character(expr))
  if (is.numeric(expr)) return(r_number(expr))
  name <- expr[[1]]
  name <- if (is.call(name)) paste(deparse(name), collapse = "") else as.character(name)
  args <- as.list(expr)[-1]
  labels <- or_default(names(args), rep("", length(args)))
  write <- function(indent) {
    vapply(seq_along(args), function(index) {
      value <- r_text(args[[index]], indent, width)
      label <- labels[[index]]
      if (!nzchar(label)) return(value)
      if (!identical(make.names(label), label)) label <- encodeString(label, quote = "\"")
      paste(label, "=", value)
    }, "")
  }
  line <- paste0(name, "(", paste(write(indent), collapse = ", "), ")")
  if (nchar(indent) + nchar(line) <= width && !grepl("\n", line, fixed = TRUE)) return(line)
  inner <- paste0(indent, "  ")
  paste0(name, "(\n", paste0(inner, write(inner), collapse = ",\n"), "\n", indent, ")")
}

r_number <- function(x) {
  text <- json_number(x)
  over <- round(1 / x)
  if (nchar(text) > 16L && over > 1 && over < 1e6 && identical(1 / over, as.numeric(x))) return(sprintf("1 / %.0f", over))
  text
}

# A value of a profile as the R that makes it.
value_call <- function(value) {
  if (is.null(value) || inherits(value, "mantra_null")) return(rlang::call2("mantra_null"))
  if (inherits(value, "mantra_array")) return(rlang::call2("mantra_array", !!!lapply(unclass(value), value_call)))
  if (is.list(value)) {
    if (!length(value)) return(rlang::call2("mantra_object"))
    return(rlang::call2("list", !!!lapply(value, value_call)))
  }
  value
}

codes_call <- function(codes) rlang::call2("c", !!!codes)
column_sym <- function(name) if (is.null(name)) NULL else rlang::sym(name)
call_with <- function(name, ...) rlang::call2(name, !!!Filter(Negate(is.null), list(...)))
several <- function(values) {
  values <- unlist(values, use.names = FALSE)
  if (length(values) == 1L) values else if (length(values)) rlang::call2("c", !!!as.list(values))
}
flag_call <- function(flag) {
  if (is.null(flag)) return(NULL)
  call_with("binding_flag", several(flag$true_values), several(flag$false_values), blank = if (isTRUE(flag$blank_is_false)) "false")
}
unit_call <- function(unit) {
  if (is.null(unit)) return(NULL)
  if (identical(unit$source_unit, unit$canonical_unit) && identical(as.numeric(unit$factor), 1)) return(unit$source_unit)
  rlang::call2("binding_unit", unit$source_unit, unit$canonical_unit, factor = unit$factor)
}
conversions_call <- function(units) {
  rlang::call2("list", !!!lapply(units, function(unit) {
    made <- unit_call(unit)
    if (is.character(made)) rlang::call2("binding_unit", made) else made
  }))
}

entry_calls <- function(entries, name) {
  lapply(unclass(entries), function(entry) {
    declared <- entry$declaration
    value <- declared$value
    shown <- function(codes) {
      names(codes)[!nzchar(names(codes))] <- blank_name
      codes_call(codes)
    }
    levels <- if (length(entry$level_codes)) shown(entry$level_codes) else several(or_default(declared$levels, value$levels))
    call_with(name, column_sym(entry$column), id = if (!identical(declared$id, entry$column)) declared$id,
      unit = unit_call(entry$unit_conversion), levels = levels, lower = value$lower, upper = value$upper,
      occurrence = flag_call(entry$occurrence),
      missing = if (length(entry$missing_codes)) shown(entry$missing_codes) else "forbidden")
  })
}

profile_calls <- function(profile) {
  columns <- profile$columns
  coded <- list(route = "route_mappings", compartment = "compartment_mappings", endpoint = "endpoint_mappings",
    observation_unit = "observation_units", cens_direction = "cens_direction_mapping", ss = "steady_state")
  # A column is said with its codes where it has them.
  apart <- names(coded)[vapply(names(coded), function(role) {
    !is.null(columns[[role]]) && !is.null(profile[[coded[[role]]]])
  }, TRUE)]
  plain <- columns[setdiff(names(columns), c(apart, if ("ss" %in% apart) "ii"))]
  plain <- plain[order(match(names(plain), binding_roles))]
  steps <- list(rlang::call2("mantra_binding", profile_id = profile$id))
  add <- function(call) steps[[length(steps) + 1L]] <<- call
  if (length(plain)) add(rlang::call2("binding_columns", !!!lapply(plain, rlang::sym)))
  if (length(profile$event_codes)) {
    add(call_with("binding_events", codes_call(profile$event_codes), default_route = profile$default_route, resets = profile$resets$to))
  }
  flags <- given(mdv = flag_call(profile$mdv_mapping), cens = flag_call(profile$cens_mapping))
  if (length(flags)) add(rlang::call2("binding_flags", !!!flags))
  if (length(profile$units)) add(rlang::call2("binding_units", !!!lapply(profile$units, unit_call)))
  for (role in apart) {
    codes <- profile[[coded[[role]]]]
    column <- rlang::sym(columns[[role]])
    add(switch(role,
      observation_unit = rlang::call2("binding_observation_units", column, conversions = conversions_call(codes)),
      cens_direction = rlang::call2("binding_censoring", column, codes = codes_call(codes)),
      ss = call_with("binding_steady_state", column, codes = codes_call(codes$codes), interval = column_sym(columns$ii),
        history = codes$history),
      rlang::call2(paste0("binding_", role), column, codes = codes_call(codes))))
  }
  if (length(profile$event_priorities)) add(rlang::call2("binding_order", !!!profile$event_priorities))
  c(steps, entry_calls(profile$covariate_columns, "binding_covariate"), entry_calls(profile$series_columns, "binding_series"),
    entry_calls(profile$dose_tag_columns, "binding_dose_tag"))
}

adppk_calls <- function(request) {
  described <- unclass(request[["source"]]$metadata)
  metadata <- if (length(described)) {
    codes_call(rlang::set_names(lapply(described, function(one) one$description), vapply(described, function(one) one$id, "")))
  }
  steps <- list(call_with("mantra_adppk", request_id = request$id, dataset = request[["source"]]$dataset, metadata = metadata,
    missing_tokens = several(request$missing_tokens)))
  add <- function(...) steps[[length(steps) + 1L]] <<- call_with(...)
  identity <- request$identity
  if (!is.null(identity)) {
    add("adppk_identity", study = column_sym(identity$study), subject = column_sym(identity$subject),
      record_sequence = column_sym(identity$record_sequence), subject_numeric = column_sym(identity$subject_numeric),
      key = identity$key$rule, separator = identity$key$separator)
  }
  time <- request$time
  if (identical(time$from, "elapsed")) {
    add("adppk_time", column_sym(time$column), origin = time$origin$name, nominal = column_sym(time$nominal$column),
      nominal_rows = time$nominal$rows)
  }
  order <- request$event_order
  if (!is.null(request$events) && identical(order$from, "sequence")) {
    add("adppk_events", column_sym(request$events$column), codes = codes_call(request$events$codes),
      sequence = several(order$sequence), ties = if (!identical(order$ties, "refuse")) order$ties, resets = request$resets$to)
  }
  analytes <- request$analytes
  if (!is.null(analytes)) {
    add("adppk_analytes", column_sym(analytes$column), endpoints = codes_call(analytes$endpoints), sequence = several(analytes$sequence))
  }
  results <- request$observations
  if (!is.null(results$value) && !is.null(results$missing_flag)) {
    add("adppk_results", column_sym(results$value), missing_flag = column_sym(results$missing_flag$column),
      missing = flag_call(results$missing_flag$codes), negative_values = results$negative_values,
      dose_row_placeholders = several(results$dose_row_placeholders), copy = column_sym(results$copy$column),
      tolerance = results$copy$relative_tolerance)
  }
  for (side in c("below", "above")) {
    rule <- results[[paste0(side, "_limit")]]
    if (identical(rule$on_flag$action, "censor") && !is.null(rule$limit)) {
      flags <- unclass(rule$flags)
      kept <- rule$on_flag$placeholder
      add("adppk_limit", side, flags = rlang::call2("list", !!!rlang::set_names(lapply(flags, function(one) flag_call(one$codes)),
        vapply(flags, function(one) one$column, ""))), limit = column_sym(rule$limit), missing_flag = rule$on_flag$missing_flag,
      placeholder = if (identical(kept$kind, "limit")) limit_name else several(kept$tokens))
    }
  }
  excluded <- results$exclusion
  if (!is.null(excluded)) {
    add("adppk_exclusion", flag = column_sym(excluded$flag$column), codes = flag_call(excluded$flag$codes),
      reason = column_sym(excluded$reason), overlap = excluded$quantification_overlap)
  }
  dosing <- request$dosing
  if (!is.null(dosing$amount)) {
    infusion <- dosing$infusion
    other <- if (identical(infusion$from, "rate")) "duration" else "rate"
    columns <- if (!is.null(infusion)) {
      rlang::set_names(list(column_sym(infusion$column), column_sym(infusion$check$column)), c(infusion$from, other))
    }
    add("adppk_doses", column_sym(dosing$amount), on_observation_rows = dosing$on_observation_rows, rate = columns$rate,
      duration = columns$duration, read = if (!is.null(infusion$check)) infusion$from, tolerance = infusion$check$relative_tolerance,
      count = column_sym(dosing$additional$count), interval = column_sym(dosing$additional$interval))
  }
  route <- dosing$route
  if (identical(route$from, "every")) add("adppk_route", route = route$route)
  if (identical(route$from, "column")) add("adppk_route", column_sym(route$column), codes = codes_call(route$codes))
  units <- request$units
  documents <- vapply(described, function(one) one$id, "")
  quantities <- intersect(c("time", "amount", "rate"), names(units))
  if (length(quantities) && length(documents)) {
    stated <- unlist(lapply(units[quantities], function(unit) unit$stated$reference))
    add("adppk_units", time = unit_call(units$time$conversion), amount_unit = unit_call(units$amount$conversion),
      rate_unit = unit_call(units$rate$conversion),
      observation = if (identical(units$observation$by, "metadata")) unit_call(units$observation$conversion),
      reference = if (length(stated)) stated[[1]] else documents[[1]])
    for (quantity in quantities) {
      where <- units[[quantity]]$stated
      if (identical(where$by, "column")) add("adppk_unit_column", quantity, column_sym(where$column), codes = several(where$codes))
    }
  }
  if (identical(units$observation$by, "column")) {
    add("binding_observation_units", column_sym(units$observation$column), conversions = conversions_call(units$observation$conversions))
  }
  steps <- c(steps, entry_calls(request$covariates$invariant, "binding_covariate"),
    entry_calls(request$covariates$series, "binding_series"), entry_calls(request$covariates$dose_tags, "binding_dose_tag"))
  retained <- lapply(unclass(request$retained_columns), function(entry) column_sym(entry$column))
  if (length(retained)) steps[[length(steps) + 1L]] <- rlang::call2("adppk_retain", !!!retained)
  for (entry in unclass(request$inactive_columns)) add("adppk_inactive", column_sym(entry$column), codes = several(entry$inactive_codes))
  for (entry in unclass(request$imputation_flags)) {
    add("adppk_imputed", column_sym(entry$column), applies_to = column_sym(entry$applies_to), codes = flag_call(entry$codes))
  }
  steps
}
