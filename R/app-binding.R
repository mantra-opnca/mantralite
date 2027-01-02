# The guided half of the page's Add data. The document the page holds, a binding profile or an ADPPK
# request as JSON, is all there is to keep: each request sends it, and each answer is that document
# with what the functions of R/binding*.R make of it. A part shown as a form is one of the calls
# that `binding_code()` writes, so the form, the document and the copied R say one thing.
#
# A form sends names and values, never code. An argument is made here from its declared type, a
# column must be one of the file's, and only a function named in `app_bind_parts()` is called.

app_bind_kinds <- c("data-binding", "adppk-import")
app_bind_shown <- 25L

app_arg <- function(name, type, label, hint = NULL, required = FALSE, options = NULL, of = NULL) {
  list(name = name, type = type, label = label, hint = hint, required = required,
    options = if (!is.null(options)) as.list(options), of = of)
}

# `fields` are the places of the document a part writes, which are emptied before it is written
# again. `many` is the array that has an entry for each column declared.
app_bind_parts <- function(kind) {
  part <- function(fn, title, about, args, fields = NULL, many = NULL, when = NULL) {
    list(key = paste0(sub("^(binding|adppk)_", "", fn), when), fn = fn, title = title, about = about, args = args,
      fields = fields, many = many, when = when)
  }
  column <- function(name = "column", label = "Column", ...) app_arg(name, "column", label, ...)
  numbers <- list(
    app_arg("id", "text", "Name in the events", "The column's name unless given."),
    app_arg("unit", "unit", "Unit, for a number"),
    app_arg("levels", "levels", "Levels, for a category", "Each code of the file and the level it is.", of = "column"),
    app_arg("lower", "number", "Lowest allowed"), app_arg("upper", "number", "Highest allowed"),
    app_arg("missing", "missing", "Missing values", "Whether a value may be missing, and the codes that say so.", required = TRUE, of = "column")
  )
  tag <- part("binding_dose_tag", "Dose tags", "A property of each dose, such as its formulation. Cells on other rows are ignored.",
    list(column(required = TRUE), numbers[[1]],
      app_arg("levels", "levels", "Levels", "Each code of the file and the level it is.", required = TRUE, of = "column"), numbers[[6]]),
    many = if (identical(kind, "adppk-import")) "/covariates/dose_tags" else "/dose_tag_columns")
  values <- list(
    part("binding_covariate", "Baseline covariates", "A column with one value for each participant, such as weight at the start. A value that changes within a participant is refused.",
      c(list(column(required = TRUE)), numbers), many = if (identical(kind, "adppk-import")) "/covariates/invariant" else "/covariate_columns"),
    part("binding_series", "Covariates that change", "A column whose value changes over time. Each change is a record of its own.",
      c(list(column(required = TRUE)), numbers), many = if (identical(kind, "adppk-import")) "/covariates/series" else "/series_columns")
  )
  conversions <- app_arg("conversions", "conversions", "Conversions", "Each unit in the file and the unit its values become.", required = TRUE, of = "column")
  if (identical(kind, "data-binding")) {
    roles <- c(id = "Participant", time = "Time", evid = "Kind of row", dv = "Result", mdv = "Missing flag", cens = "Censoring flag",
      lloq = "Lower limit", uloq = "Upper limit", amt = "Amount", rate = "Rate", dur = "Duration", addl = "Additional doses",
      ii = "Dosing interval", order = "Order at one time", nominal_time = "Nominal time", exclusion_reason = "Reason for exclusion")
    return(c(list(
      part("binding_columns", "Columns", "The column of each role. Only the participant, the time and the kind of row are always needed.",
        unname(Map(function(role, label) column(role, label, hint = role, required = role %in% c("id", "time", "evid")), names(roles), roles)),
        fields = paste0("/columns/", names(roles))),
      part("binding_events", "Kinds of row", "What each code of the kind-of-row column is.", list(
        app_arg("codes", "codes", "Codes", required = TRUE, options = binding_classes, of = "@evid"),
        app_arg("default_route", "choice", "Route of every dose", "Leave it out where a column gives the route.", options = binding_route_names),
        app_arg("resets", "choice", "A reset sets amounts to", options = c("zero", "declared_initial"))),
        fields = c("/event_codes", "/default_route", "/resets")),
      part("binding_flags", "Flags", "Which codes raise the missing flag and the censoring flag. They are read on rows that are observations.", list(
        app_arg("mdv", "flag", "Missing flag", of = "@mdv"), app_arg("cens", "flag", "Censoring flag", of = "@cens")),
        fields = c("/mdv_mapping", "/cens_mapping")),
      part("binding_units", "Units", "The unit in the file and the unit of the events. MANTRA gives the factor between them, and converts limits as it converts results.",
        list(app_arg("time", "unit", "Time"), app_arg("amount", "unit", "Amount"), app_arg("concentration", "unit", "Concentration"),
          app_arg("rate", "unit", "Rate", "Needed without an infusion too.")), fields = "/units"),
      part("binding_route", "Route by column", "A column that says how each dose is given.", list(column(required = TRUE),
        app_arg("codes", "codes", "Codes", required = TRUE, options = binding_route_names, of = "column")),
        fields = c("/columns/route", "/route_mappings")),
      part("binding_compartment", "Route by compartment code", "A compartment code read as a route. The model says which compartment the dose enters.",
        list(column(required = TRUE), app_arg("codes", "codes", "Codes", required = TRUE, options = binding_route_names, of = "column")),
        fields = c("/columns/compartment", "/compartment_mappings"))),
      list(tag),
      list(part("binding_endpoint", "Endpoints", "Which endpoint of the model each result is for. Every observation row needs a code that is listed.",
        list(column(required = TRUE), app_arg("codes", "codes", "Codes", "The model's name for each endpoint.", required = TRUE, of = "column")),
        fields = c("/columns/endpoint", "/endpoint_mappings")),
      part("binding_observation_units", "Units of results by column", "A column that gives the unit of each result.",
        list(column(required = TRUE), conversions), fields = c("/columns/observation_unit", "/observation_units"))),
      values,
      list(part("binding_steady_state", "Steady state", "Doses given at steady state.", list(column(required = TRUE),
        app_arg("codes", "codes", "Codes", required = TRUE, options = c("none", "replace", "add", "replace_from_current"), of = "column"),
        column("interval", "Dosing interval", required = TRUE), app_arg("history", "choice", "Covariates before the dose", options = c("held_at_record", "history"))),
        fields = c("/columns/ss", "/steady_state")),
      part("binding_censoring", "Direction of censoring", "A column that says which side of its limit a censored result is on.", list(column(required = TRUE),
        app_arg("codes", "codes", "Codes", required = TRUE, options = c("left", "right", "interval"), of = "column")),
        fields = c("/columns/cens_direction", "/cens_direction_mapping")),
      part("binding_order", "Order by kind of row", "The order of records at one time, lowest first, where no column gives it.",
        lapply(c("observation", "dose", "infusion", "reset"), function(name) app_arg(name, "number", name)), fields = "/event_priorities"))))
  }
  flag <- function(name, label, of, ...) app_arg(name, "flag", label, of = of, ...)
  limit <- function(side, title, example) {
    part("adppk_limit", title, paste0("The flags of a result ", side, " its limit, such as ", example, "."), list(
      app_arg("flags", "flags", "Flag columns", required = TRUE), column("limit", "Limit", required = TRUE),
      app_arg("missing_flag", "choice", "Where the missing flag is raised too", "`accept` makes the result censored. `refuse` refuses the row.",
        required = TRUE, options = c("accept", "refuse")),
      app_arg("placeholder", "tokens", "Placeholder in the result", "What the result cell may say instead of a value. `<limit>` is the limit itself.")),
      fields = paste0("/observations/", side, "_limit"), when = paste0("-", side))
  }
  c(list(
    part("mantra_adppk", "The table", "What the table is, and the documents its units and codes come from.", list(
      app_arg("dataset", "text", "Dataset", "For example ADPPK.", required = TRUE),
      app_arg("metadata", "pairs", "Documents", "An id and a description of each.", required = TRUE),
      app_arg("missing_tokens", "tokens", "Cells without a value", "Separate them by commas. `<blank>` is an empty cell.")),
      fields = c("/source", "/missing_tokens")),
    part("adppk_identity", "Participant", "The columns that name a participant across studies.", list(
      column("study", "Study", required = TRUE), column("subject", "Participant", required = TRUE), column("record_sequence", "Record sequence"),
      column("subject_numeric", "Numeric participant"), app_arg("key", "choice", "Participants are told apart by", options = c("study_and_subject", "subject")),
      app_arg("separator", "text", "Separator")), fields = "/identity"),
    part("adppk_time", "Time", "Time since an origin that the specification states.", list(column(required = TRUE),
      app_arg("origin", "text", "Origin", "For example first_exposure.", required = TRUE), column("nominal", "Nominal time"),
      app_arg("nominal_rows", "choice", "Nominal time is on", options = c("all", "observations"))), fields = "/time"),
    part("adppk_events", "Kinds of row", "What each code is, and the order of records at one time.", list(column(required = TRUE),
      app_arg("codes", "codes", "Codes", required = TRUE, options = c("observation", "dose", "reset", "reset_then_dose"), of = "column"),
      app_arg("sequence", "tokens", "Order at one time", "From observation, dose, infusion and reset.", required = TRUE),
      app_arg("ties", "choice", "Two of one kind", options = c("refuse", "record_sequence")),
      app_arg("resets", "choice", "A reset sets amounts to", options = c("zero", "declared_initial"))), fields = c("/events", "/event_order", "/resets")),
    part("adppk_analytes", "Endpoints", "Which endpoint of the model each analyte is.", list(column(required = TRUE),
      app_arg("endpoints", "codes", "Codes", "The model's name for each endpoint.", required = TRUE, of = "column"),
      app_arg("sequence", "tokens", "Order at one time")), fields = "/analytes"),
    part("adppk_results", "Results", "The result and its missing flag.", list(column("value", "Result", required = TRUE),
      column("missing_flag", "Missing flag", required = TRUE), flag("missing", "Codes of the missing flag", "missing_flag", required = TRUE),
      app_arg("negative_values", "choice", "Negative results", options = c("refuse", "measured")),
      app_arg("dose_row_placeholders", "tokens", "Placeholders on dose rows"), column("copy", "Column that must agree"),
      app_arg("tolerance", "number", "Relative tolerance")),
      fields = paste0("/observations/", c("value", "copy", "negative_values", "dose_row_placeholders", "missing_flag"))),
    limit("below", "Below the limit", "BLQFL"), limit("above", "Above the limit", "ALQFL"),
    part("adppk_exclusion", "Excluded results", "A flag for a result that is left out, with its reason.", list(column("flag", "Flag", required = TRUE),
      flag("codes", "Codes", "flag", required = TRUE), column("reason", "Reason", required = TRUE),
      app_arg("overlap", "choice", "A result with a limit flag too", options = c("refuse", "exclude"))), fields = "/observations/exclusion"),
    part("adppk_doses", "Doses", "The amount, and the rate or the duration of an infusion.", list(column("amount", "Amount", required = TRUE),
      app_arg("on_observation_rows", "choice", "An amount on a sample row is", options = c("refuse", "annotation")),
      column("rate", "Rate"), column("duration", "Duration"), app_arg("read", "choice", "Read", "The other is checked against it.", options = c("rate", "duration")),
      app_arg("tolerance", "number", "Relative tolerance"), column("count", "Additional doses"), column("interval", "Dosing interval")),
      fields = paste0("/dosing/", c("amount", "on_observation_rows", "infusion", "additional"))),
    part("adppk_route", "Route", "One route for every dose, or a column of codes. `intravenous` is a bolus, or an infusion where a dose has a rate or a duration.",
      list(app_arg("route", "choice", "Route of every dose", options = adppk_route_names), column(),
        app_arg("codes", "codes", "Codes", options = adppk_route_names, of = "column")), fields = "/dosing/route"),
    part("adppk_units", "Units", "The unit in the table, the unit of the events and the document that states it.", list(
      app_arg("time", "unit", "Time"), app_arg("amount_unit", "unit", "Amount"), app_arg("rate_unit", "unit", "Rate"),
      app_arg("observation", "unit", "Results", "Leave it out where a column gives the unit."),
      app_arg("reference", "text", "Stated in", "The id of a document.", required = TRUE)), fields = paste0("/units/", c("time", "amount", "rate"))),
    part("adppk_unit_column", "Units stated in a column", "A column that repeats the unit of the time, the amount or the rate. Each cell must be one of the codes.", list(
      app_arg("quantity", "choice", "Quantity", required = TRUE, options = c("time", "amount", "rate")), column(required = TRUE),
      app_arg("codes", "tokens", "Codes", required = TRUE)), many = "/units"),
    part("binding_observation_units", "Units of results by column", "A column that gives the unit of each result.",
      list(column(required = TRUE), conversions), fields = "/units/observation")),
    values, list(tag,
      part("adppk_retain", "Columns copied to the report", "Columns that are not bound and are wanted beside each row in the import report.",
        list(app_arg("columns", "columns", "Columns", required = TRUE)), fields = "/retained_columns"),
      part("adppk_inactive", "Columns without content", "Columns that must have only these codes, such as a repeat count that is always zero.",
        list(column(required = TRUE), app_arg("codes", "tokens", "Codes", required = TRUE)), many = "/inactive_columns"),
      part("adppk_imputed", "Imputation flags", "A flag for a value that was imputed, copied to the report.", list(column(required = TRUE),
        column("applies_to", "Flags a value of", required = TRUE), flag("codes", "Codes", "column", required = TRUE)), many = "/imputation_flags")))
}

# ---- a call as the values of a form, and back ---------------------------------------------------

app_call_values <- function(call, part) {
  given <- as.list(call)[-1]
  if (identical(part$fn, "adppk_retain")) return(list(columns = unname(lapply(given, rlang::as_string))))
  if (!identical(part$fn, "binding_columns") && !is.null(part$args)) {
    # The first formal is the profile, which a step does not have.
    formal <- utils::tail(names(formals(get(part$fn, envir = topenv()))), -1L)
    if (!"..." %in% formal) {
      unnamed <- which(!nzchar(or_default(names(given), rep("", length(given)))))
      names(given)[unnamed] <- utils::head(setdiff(formal, names(given)), length(unnamed))
    }
  }
  types <- rlang::set_names(vapply(part$args, function(arg) arg$type, ""), vapply(part$args, function(arg) arg$name, ""))
  values <- list()
  for (name in intersect(names(given), names(types))) {
    values[[name]] <- app_form_value(given[[name]], types[[name]])
  }
  values
}

app_form_value <- function(expr, type) {
  if (rlang::is_symbol(expr)) return(rlang::as_string(expr))
  value <- eval(expr, topenv())
  flag <- function(one) list(true = as.list(unlist(one$true_values)), false = as.list(unlist(one$false_values)), blank = isTRUE(one$blank_is_false))
  unit <- function(one) {
    if (is.character(one)) one <- list(source_unit = one, canonical_unit = one, factor = 1)
    # As text, which has every digit: the server writes a number with 15.
    list(source = one$source_unit, canonical = one$canonical_unit, factor = json_number(one$factor), made = app_unit_pair(one$source_unit, one$canonical_unit))
  }
  switch(type,
    codes = , levels = , pairs = app_pairs(if (is.null(names(value))) rlang::set_names(value) else value),
    missing = if (identical(unname(value), "forbidden") && is.null(names(value))) list(policy = "forbidden") else
      list(policy = "codes", codes = app_pairs(value)),
    flag = flag(value), flags = unname(Map(function(one, name) c(list(column = name), flag(one)), value, names(value))),
    unit = unit(value), conversions = unname(Map(function(one, name) c(list(code = name), unit(one)), value, names(value))),
    tokens = as.list(ifelse(nzchar(value), as.character(value), blank_name)),
    value)
}

# The two units a factor was made for.
app_unit_pair <- function(source, canonical) paste(source, canonical, sep = " -> ")

# An object of a code and its meaning each, which keeps its order and a blank code on the way.
app_pairs <- function(codes) unname(Map(function(code, meaning) list(code = code, meaning = as.character(meaning)), names(codes), unlist(codes)))

app_call_argument <- function(value, arg, header) {
  label <- arg$label
  bad <- function(text) app_stop(422L, "BAD_PART", sprintf("%s: %s", label, text))
  text <- function(value, what = "text") {
    if (is.null(value) || identical(value, "")) return(NULL)
    if (is.numeric(value) && length(value) == 1L) value <- json_number(value)
    if (!is.character(value) || length(value) != 1L || is.na(value) || nchar(value) > 500L) bad(paste("give", what))
    value
  }
  column <- function(value) {
    name <- text(value, "a column")
    if (is.null(name)) return(NULL)
    if (!name %in% header) bad(sprintf("the file has no column named `%s`", name))
    name
  }
  tokens <- function(value) {
    found <- unlist(lapply(as.list(value), text))
    if (length(found)) ifelse(found == blank_name, "", found)
  }
  pairs <- function(value) {
    value <- Filter(function(pair) !is.null(text(pair$meaning)), as.list(value))
    if (!length(value)) return(NULL)
    rlang::set_names(vapply(value, function(pair) text(pair$meaning), ""), vapply(value, function(pair) or_default(text(pair$code), ""), ""))
  }
  flag <- function(value) {
    true <- unlist(lapply(as.list(value$true), text))
    false <- unlist(lapply(as.list(value$false), text))
    if (!length(true) && !length(false)) return(NULL)
    binding_flag(true, false, blank = if (isTRUE(value$blank)) "false" else "error")
  }
  unit <- function(value) {
    source <- text(value$source, "a unit")
    if (is.null(source)) return(NULL)
    canonical <- or_default(text(value$canonical, "a unit"), source)
    # A factor is used again only for the units it was made for.
    factor <- if (is.character(value$factor)) suppressWarnings(as.numeric(value$factor))
    made <- length(factor) == 1L && !is.na(factor) && identical(value$made, app_unit_pair(source, canonical))
    if (!made && !identical(source, canonical)) app_need_cli("Converting a unit")
    binding_unit(source, canonical, factor = if (made) factor)
  }
  keyed <- function(value, name, make) {
    value <- Filter(function(one) !is.null(text(one[[name]])), as.list(value))
    if (length(value)) rlang::set_names(lapply(value, make), vapply(value, function(one) text(one[[name]]), ""))
  }
  made <- switch(arg$type,
    column = { name <- column(value); if (!is.null(name)) rlang::sym(name) },
    columns = { names <- unlist(lapply(as.list(value), column)); if (length(names)) rlang::syms(unique(names)) },
    text = text(value),
    choice = { chosen <- text(value, "a choice"); if (!is.null(chosen)) one_of(chosen, unlist(arg$options), label) },
    number = {
      if (is.null(value) || identical(value, "")) NULL else {
        number <- suppressWarnings(as.numeric(value))
        if (length(number) != 1L || is.na(number)) bad("give a number")
        number
      }
    },
    codes = pairs(value),
    pairs = pairs(value),
    levels = { codes <- pairs(value); if (!is.null(codes) && identical(names(codes), unname(codes))) unname(codes) else codes },
    missing = if (identical(value$policy, "forbidden")) "forbidden" else {
      codes <- pairs(value$codes)
      names(codes)[!nzchar(names(codes))] <- blank_name
      codes
    },
    tokens = tokens(value), flag = flag(value), unit = unit(value),
    flags = keyed(value, "column", function(one) { column(one$column); flag(one) }),
    conversions = keyed(value, "code", unit))
  if (is.null(made) && isTRUE(arg$required)) bad("this is needed")
  made
}

# ---- the document -------------------------------------------------------------------------------

app_bind_kind <- function(kind) {
  if (is.null(kind)) return("data-binding")
  if (!is.character(kind) || length(kind) != 1L || !kind %in% app_bind_kinds) app_stop(400L, "BAD_KIND", "Choose a CSV binding or an ADPPK import.")
  kind
}

# The cells of a source, read once while the file does not change.
app_bind_cells <- function(workspace, source) {
  path <- app_data_path(workspace, source)
  stamp <- paste(path, file.size(path), as.numeric(file.mtime(path)))
  held <- workspace$cache[["data:cells"]]
  if (identical(held$stamp, stamp)) return(held$cells)
  cells <- tryCatch(binding_cells(path), error = function(error) app_stop(422L, "BAD_CSV", conditionMessage(error)))
  class(cells) <- c("mantra_cells", "data.frame")
  workspace$cache[["data:cells"]] <- list(stamp = stamp, cells = cells)
  cells
}

app_bind_document <- function(cells, kind, text) {
  text <- app_text(text, "the document, as JSON")
  tryCatch(jsonlite::fromJSON(text, simplifyVector = FALSE), error = function(error) {
    app_stop(400L, "BAD_JSON", paste("The document is not JSON:", conditionMessage(error)))
  })
  tryCatch(
    if (identical(kind, "adppk-import")) mantra_adppk(cells, template = text) else mantra_binding(cells, profile = text),
    error = function(error) app_stop(422L, "BAD_DOCUMENT", conditionMessage(error))
  )
}

app_bind_name <- function(workspace, source) {
  sent <- app_data_uploads(workspace)[[source]]
  app_slug(sub("[.]csv$", "", basename(or_default(sent$name, sub("^file:", "", source))), ignore.case = TRUE))
}

# A document to start from. Columns named as the contract names their role are filled in, where
# only one is; the codes and the units are for the person to say.
app_bind_start <- function(workspace, source, kind = NULL) {
  kind <- app_bind_kind(kind)
  cells <- app_bind_cells(workspace, source)
  name <- app_bind_name(workspace, source)
  binding <- if (identical(kind, "adppk-import")) mantra_adppk(cells, request_id = name) else {
    begun <- mantra_binding(cells, profile_id = name)
    found <- binding_suggest(begun, cells)
    plain <- vapply(app_bind_parts(kind)[[1]]$args, function(arg) arg$name, "")
    found <- found[is.na(found$conflict) & found$basis == "name" & found$role %in% plain, , drop = FALSE]
    binding_accept(begun, found[!found$column %in% names(cells)[duplicated(names(cells))], , drop = FALSE])
  }
  c(list(name = name, preview = app_data_preview(workspace, source)), app_bind_state(workspace, source, binding, cells))
}

# The document after one edit: a part written, a part or an entry removed, or nothing, which reads
# the document as it came from the other half of the form.
app_bind_guide <- function(workspace, source, kind, text, edit = NULL) {
  kind <- app_bind_kind(kind)
  cells <- app_bind_cells(workspace, source)
  binding <- app_bind_document(cells, kind, text)
  if (!length(edit)) return(app_bind_state(workspace, source, binding, cells, text))
  # An edit is JSON text too: the server would make a data frame of a list of codes.
  edit <- tryCatch(jsonlite::fromJSON(app_text(edit, "the change, as JSON"), simplifyVector = FALSE),
    error = function(error) app_stop(400L, "BAD_JSON", "The change is not JSON."))
  if (!is.list(edit)) app_stop(400L, "BAD_PART", "Name the part to change.")
  edited <- tryCatch(app_bind_edit(binding, edit, cells), mantra_binding_error = function(error) {
    app_stop(422L, "BAD_PART", conditionMessage(error))
  }, mantra_error = function(error) app_stop(422L, "BAD_PART", conditionMessage(error)))
  app_bind_state(workspace, source, edited, cells)
}

app_bind_edit <- function(binding, edit, cells) {
  parts <- app_bind_parts(binding$kind)
  part <- Filter(function(part) identical(part$key, edit$part), parts)
  if (!length(part)) app_stop(400L, "BAD_PART", "There is no such part.")
  part <- part[[1]]
  locked <- app_bind_locked(binding, part)
  if (!is.null(locked)) app_stop(409L, "PART_LOCKED", locked)
  arguments <- if (!isTRUE(edit$remove)) {
    made <- lapply(part$args, function(arg) app_call_argument(edit$values[[arg$name]], arg, names(cells)))
    Filter(Negate(is.null), rlang::set_names(made, vapply(part$args, function(arg) arg$name, "")))
  }
  # Everything is read before anything is emptied. An entry of a list is replaced in its place, and
  # goes only when it is removed or has another name.
  stated <- if (identical(part$fn, "adppk_units")) lapply(binding$profile$units, function(unit) unit$stated)
  if (is.null(part$many)) {
    for (field in part$fields) binding$profile <- part_put(binding$profile, pointer_path(field), NULL)
  } else if (!is.null(edit$entry)) {
    id <- or_default(arguments$quantity, or_default(arguments$id, if (!is.null(arguments$column)) rlang::as_string(arguments$column)))
    if (!identical(id, edit$entry)) binding <- app_drop_entry(binding, part$many, edit$entry)
  } else if (!length(arguments)) {
    app_stop(400L, "BAD_PART", "Name the entry to remove.")
  }
  if (!length(arguments)) return(binding)
  if (identical(part$fn, "mantra_adppk")) {
    return(mantra_adppk(cells, template = binding, dataset = arguments$dataset, metadata = arguments$metadata,
      missing_tokens = arguments$missing_tokens))
  }
  if (identical(part$fn, "adppk_retain")) arguments <- arguments$columns
  if (!is.null(part$when)) arguments$side <- sub("-", "", part$when)
  # An entry that is new must not take the place of another.
  if ("replace" %in% names(formals(get(part$fn, envir = topenv())))) arguments$replace <- is.null(part$many) || !is.null(edit$entry)
  binding <- eval(rlang::call2(part$fn, quote(.binding), !!!arguments), list(.binding = binding), topenv())
  # A unit that a column states stays so when the unit itself is changed.
  for (quantity in names(stated)) {
    if (identical(stated[[quantity]]$by, "column") && !is.null(binding$profile$units[[quantity]])) {
      binding$profile$units[[quantity]]$stated <- stated[[quantity]]
    }
  }
  binding
}

app_drop_entry <- function(binding, pointer, id) {
  path <- pointer_path(pointer)
  if (identical(pointer, "/units")) {
    # The unit stays, and is stated by the first document instead.
    binding$profile$units[[id]]$stated <- list(by = "metadata", reference = binding$profile[["source"]]$metadata[[1]]$id)
    return(binding)
  }
  held <- unclass(part_get(binding$profile, path))
  keep <- vapply(held, function(item) !identical(or_default(item$declaration$id, item$column), id), TRUE)
  binding$profile <- part_put(binding$profile, path, if (any(keep)) do.call(mantra_array, held[keep]))
  binding
}

# Why a part has no form here: it says something its function does not write, which a form would lose.
app_bind_locked <- function(binding, part, extra = NULL) {
  if (is.null(extra)) extra <- tryCatch(names(binding_steps(binding)$extra), error = function(error) character())
  written <- unique(vapply(c(part$fields, part$many), function(field) pointer_path(field)[[1]], ""))
  other <- setdiff(written[written %in% extra], "columns")
  if (!length(other)) return(NULL)
  sprintf("%s says more than this form can show. Change it under Form or JSON, where nothing is lost.", quoted(other))
}

app_bind_state <- function(workspace, source, binding, cells, text = binding_text(binding)) {
  kind <- binding$kind
  parts <- app_bind_parts(kind)
  lost <- setdiff(binding_used(binding), names(cells))
  # With a column gone the calls cannot run on this file, and the document itself can still be read.
  whole <- binding
  whole$header <- union(names(cells), lost)
  steps <- tryCatch(binding_steps(whole), error = function(error) error)
  broken <- if (inherits(steps, "error")) conditionMessage(steps)
  calls <- if (is.null(broken)) c(list(steps$first), steps$steps)
  extra <- if (is.null(broken)) as.character(names(steps$extra)) else character()
  open <- binding_unresolved(binding)
  waiting <- as.character(names(open))
  shown <- lapply(parts, function(part) {
    mine <- Filter(function(call) {
      identical(as.character(call[[1]]), part$fn) && (is.null(part$when) || identical(call[[2]], sub("-", "", part$when)))
    }, calls)
    entries <- lapply(mine, app_call_values, part = part)
    if (!is.null(part$many)) {
      entries <- lapply(entries, function(values) {
        list(entry = or_default(values$quantity, or_default(values$id, values$column)), values = app_object(values))
      })
    }
    list(key = part$key, title = part$title, about = part$about, many = !is.null(part$many), args = part$args,
      needed = any(vapply(part$fields, function(field) any(startsWith(waiting, field) | startsWith(field, paste0(waiting, "/", recycle0 = TRUE))), TRUE)),
      locked = if (!is.null(broken)) paste("The guide cannot read this document:", broken) else app_bind_locked(whole, part, extra),
      entries = if (!is.null(part$many)) entries else lapply(entries, function(values) list(values = app_object(values))))
  })
  codes <- if (!length(lost)) tryCatch(binding_codes(binding, cells), error = function(error) NULL)
  code <- if (length(lost)) NULL else tryCatch(app_bind_code(workspace, source, binding), error = function(error) NULL)
  list(
    kind = kind, document = text, file = app_bind_file(kind), parts = shown,
    columns = app_bind_columns(binding, cells), lost = as.list(lost),
    suggestions = if (identical(kind, "data-binding") && !length(lost)) rows(binding_suggest(binding, cells)) else list(),
    codes = rows(codes), open = unname(Map(function(field, text) list(field = field, text = text), names(open), open)),
    advanced = as.list(extra), code = code
  )
}

app_bind_file <- function(kind) if (identical(kind, "adppk-import")) "request.json" else "binding.json"
app_object <- function(values) if (length(values)) values else structure(list(), names = character())

# What the document makes of each column, with the values the whole file has in it.
app_bind_columns <- function(binding, cells) {
  described <- binding_dictionary(cells, top = app_bind_shown)
  used <- app_bind_uses(binding)
  subject <- if (identical(binding$kind, "adppk-import")) binding$profile$identity$subject else binding$profile$columns$id
  groups <- if (!is.null(subject) && subject %in% names(cells)) cells[[subject]]
  suggested <- described$role
  lapply(seq_len(nrow(described)), function(index) {
    name <- described$column[[index]]
    uses <- unique(used$use[used$column == name])
    role <- suggested[[index]]
    rivals <- sum(suggested %in% role) > 1L
    twice <- sum(described$column == name) > 1L
    state <- if (length(uses)) "matched" else if (twice || (!is.na(role) && rivals)) "ambiguous" else if (!is.na(role)) "unmapped" else "unused"
    values <- described$values[[index]]
    text <- cells[[index]]
    given <- nzchar(text)
    changes <- if (!is.null(groups)) {
      sum(vapply(split(text[given], groups[given]), function(one) length(unique(one)) > 1L, TRUE))
    }
    list(name = name, class = described$class[[index]], state = state, uses = as.list(uses),
      role = if (!is.na(role)) role, blank = described$blank[[index]], distinct = described$distinct[[index]],
      values = unname(Map(function(value, count) list(value = value, rows = count), names(values), values)),
      changes = changes, subjects = if (!is.null(groups)) length(unique(groups[nzchar(groups)])),
      note = if (!is.na(described$note[[index]])) described$note[[index]])
  })
}

# Each column the document names, with what it is for.
app_bind_uses <- function(binding) {
  found <- list()
  add <- function(column, use) found[[length(found) + 1L]] <<- data.frame(column = column, use = use)
  walk <- function(value, path) {
    for (index in seq_along(value)) {
      name <- or_default(names(value)[index], NA_character_)
      item <- value[[index]]
      if (is.list(item)) walk(item, if (is.na(name) || !nzchar(name)) path else c(path, name))
      if (is.character(item) && !is.na(name) && name %in% c("column", "origin_column")) add(item, gsub("_", " ", utils::tail(path, 1L)))
    }
  }
  walk(binding$profile[setdiff(names(binding$profile), "columns")], character())
  for (role in names(binding$profile$columns)) add(binding$profile$columns[[role]], role)
  out <- do.call(rbind, c(list(data.frame(column = character(), use = character())), found))
  rest <- setdiff(binding_used(binding), out$column)
  rbind(out, data.frame(column = rest, use = rep("named", length(rest))))
}

# ---- the R, the records and the project ---------------------------------------------------------

# The data as the copied code names them: the file's place on this computer, or for a file the
# browser sent, its name.
app_bind_data_name <- function(workspace, source) {
  sent <- app_data_uploads(workspace)[[source]]
  if (!is.null(sent)) sent$name else app_data_path(workspace, source)
}

app_bind_code <- function(workspace, source, binding) {
  data <- app_bind_data_name(workspace, source)
  adppk <- identical(binding$kind, "adppk-import")
  name <- if (adppk) "request" else "profile"
  file <- quote_r(app_bind_file(binding$kind))
  bind <- if (adppk) {
    sprintf(paste0("mantra_bind_data(data, adppk_request = %s, output = \"events.json\",\n  report_output = \"binding-report.json\", ",
      "provenance_output = \"import-report.json\",\n  normalized_output = \"normalized.csv\", resolved_binding_output = \"resolved.binding.json\")"), file)
  } else {
    sprintf("mantra_bind_data(data, binding = %s, output = \"events.json\",\n  report_output = \"binding-report.json\")", file)
  }
  paste(c("library(mantralite)", "", paste("data <-", quote_r(data)),
    paste(name, "<-", binding_code(binding, as.name("data"))), "",
    sprintf("binding_write(%s, %s, data = data)", name, file), bind), collapse = "\n")
}

app_bind_add_code <- function(kind, path, name) {
  files <- if (identical(kind, "adppk-import")) c("\"normalized.csv\"", "\"resolved.binding.json\"") else c("data", "\"binding.json\"")
  sprintf("mantra_project_add_data(\"events.json\", %s,\n  source = %s, binding = %s, report = \"binding-report.json\", name = %s)",
    quote_r(path), files[[1]], files[[2]], quote_r(name))
}

app_bind_try <- function(workspace, source, kind, text, scratch) {
  binding <- app_bind_document(app_bind_cells(workspace, source), kind, text)
  tryCatch(app_quiet(binding_run(binding, app_data_path(workspace, source), scratch, text)),
    mantra_binding_error = function(error) app_stop(422L, "BIND_FAILED", conditionMessage(error)))
}

# What an import says of itself: three judgements, which are not one.
app_bind_assessment <- function(run) {
  if (is.null(run$import)) return(NULL)
  read_json_file(run$import)$assessment
}

# The records as MANTRA binds them, in a directory of the session. Nothing of a project changes.
app_bind_preview <- function(workspace, source, kind, text, limit = 200L) {
  kind <- app_bind_kind(kind)
  app_need_cli("Binding data")
  directory <- tempfile("mantralite-preview-")
  dir.create(directory)
  run <- tryCatch(app_bind_try(workspace, source, kind, text, directory), error = function(error) {
    unlink(directory, recursive = TRUE)
    stop(error)
  })
  # One preview is kept: a form shows one.
  held <- workspace$cache[["data:preview"]]
  if (!is.null(held)) unlink(held$directory, recursive = TRUE)
  id <- basename(directory)
  files <- c(events.json = run$events, `binding-report.json` = run$report,
    if (!is.null(run$import)) c(`import-report.json` = run$import, `normalized.csv` = run$normalized, `resolved.binding.json` = run$resolved))
  workspace$cache[["data:preview"]] <- list(id = id, directory = directory, files = files)
  records <- preview_records(run, NULL)
  list(id = id, records = rows(utils::head(records, limit)), total = nrow(records), units = as.list(attr(records, "units")),
    source_rows = run$said$source_record_count, states = run$said$state_counts, assessment = app_bind_assessment(run),
    files = as.list(names(files)))
}

# A file of the preview, as text for the browser to save.
app_bind_result <- function(workspace, id, name) {
  held <- workspace$cache[["data:preview"]]
  if (is.null(held) || !identical(held$id, id) || !name %in% names(held$files)) {
    app_stop(404L, "NO_PREVIEW", "Preview the records again: this file is no longer there.")
  }
  list(name = name, text = read_text(held$files[[name]]))
}

# Binds and registers. The project is written only after MANTRA has bound every row.
app_bind <- function(workspace, pid, source, binding, name, kind = NULL) {
  kind <- app_bind_kind(kind)
  project <- app_project(workspace, pid)
  app_need_cli("Binding data")
  name <- app_ref_name(app_text(name, "a name for the data view"), "A data view's name")
  if (name %in% unlist(lapply(app_project_payload(workspace, pid)$views, function(view) view$names))) {
    app_stop(409L, "VIEW_EXISTS", sprintf("This project already has data named `%s`.", name))
  }
  scratch <- tempfile("mantralite-bind-")
  dir.create(scratch)
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  run <- app_bind_try(workspace, source, kind, binding, scratch)
  adppk <- identical(kind, "adppk-import")
  # The resolved profile is of the normalized columns, so it is the normalized file it goes with.
  added <- unclass(app_quiet(mantra_project_add_data(run$events, project$path,
    source = if (adppk) run$normalized else app_data_path(workspace, source),
    binding = if (adppk) run$resolved else run$profile, report = run$report, name = name, progress = FALSE)))
  report <- run$said
  document <- app_bind_document(app_bind_cells(workspace, source), kind, binding)
  made <- tryCatch(app_bind_code(workspace, source, document), error = function(error) NULL)
  list(
    name = name, view = added$view$view_id, subjects = added$data$events$subject_count,
    source_rows = report$source_record_count, records = report$canonical_record_count,
    states = report$state_counts, assessment = app_bind_assessment(run),
    conversions = lapply(report$conversions, function(entry) entry[c("quantity", "source_unit", "canonical_unit", "factor", "values_converted")]),
    code = paste(c(made, app_bind_add_code(kind, project$path, name)), collapse = "\n")
  )
}
