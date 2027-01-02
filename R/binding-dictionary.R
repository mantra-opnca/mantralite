# What the columns of a table say about themselves, and the roles that suggests. Nothing here is
# written to a profile until `binding_accept()` is called with the rows a person kept.

# Column names in common use for a role, the role's own name first. A name is compared in lower case.
role_names <- list(
  id = c("id", "usubjid", "subjid", "subject", "pt", "ptid"), time = c("time", "tafd", "afrlt"),
  evid = "evid", amt = c("amt", "amount", "dose"), rate = "rate", dur = c("dur", "duration", "dosedur"),
  addl = "addl", ii = "ii", ss = "ss", route = "route", compartment = c("compartment", "cmt"),
  dv = c("dv", "conc", "aval"), mdv = "mdv", cens = c("cens", "blq", "blqfl"), cens_direction = character(),
  lloq = c("lloq", "alloq"), uloq = c("uloq", "auloq"), endpoint = c("endpoint", "dvid", "paramcd"),
  observation_unit = c("dvu", "avalu"), order = "order", exclusion_reason = c("exclusion_reason", "exclfcom"),
  nominal_time = c("nominal_time", "nomtime", "nfrlt")
)

# Words of a label that suggest a role, for a column whose name says nothing.
role_labels <- c(id = "subject identifier|participant identifier|patient identifier",
  time = "^time (since|after|from)|actual (elapsed )?time", evid = "^event (identifier|id|type)",
  amt = "^(dose amount|amount of dose|dose administered)", dv = "^(dependent variable|plasma concentration|concentration)",
  mdv = "missing dependent", lloq = "lower limit of quanti", uloq = "upper limit of quanti",
  nominal_time = "^(nominal|scheduled) time")

#' Describe the columns of a table
#'
#' `binding_dictionary()` returns one row for each column with its class, label, unit, value labels,
#' number of blanks and most frequent values, and the role that the name or label suggests. The
#' result is an ordinary data frame that can be filtered.
#'
#' Labels and units are read from the attributes `label`, `units` and `labels`, as the package
#' 'haven' writes them. A CSV file has none, so they can be supplied in a separate `dictionary`.
#'
#' The `values` are those written to CSV. A factor is written as the labels and a labelled vector as
#' the stored values. For `labels = c(Sample = 0, Dose = 1)` the codes to map are therefore `"0"`
#' and `"1"`. The column `note` reports an encoding that loses information, such as the special
#' missing values of 'haven', which all become blank cells.
#'
#' @param data A CSV file's path or a data frame.
#' @param dictionary A data frame with the column `column`, and `label` or `units` or both.
#' @param top The number of values to list for each column, most frequent first.
#' @return A data frame with the columns `column`, `class`, `label`, `units`, `labels` (a list of
#'   named vectors), `blank`, `distinct`, `values` (a list of counts named by value), `role`, `basis`
#'   and `note`.
#' @examples
#' trial <- read.csv(system.file("extdata", "study", "study.csv", package = "mantralite"),
#'   colClasses = c(ID = "character"))
#' attr(trial$WT, "label") <- "Baseline body weight"
#' attr(trial$WT, "units") <- "kg"
#' binding_dictionary(trial)[, c("column", "label", "units", "blank", "role")]
#' @export
binding_dictionary <- function(data, dictionary = NULL, top = 10L) {
  cells <- binding_cells(data)
  columns <- names(cells)
  attribute <- function(name) {
    vapply(seq_along(columns), function(index) {
      text <- if (is.data.frame(data)) attr(data[[index]], name, exact = TRUE)
      if (is.character(text) && length(text) == 1L) text else NA_character_
    }, "")
  }
  label <- attribute("label")
  units <- attribute("units")
  if (!is.null(dictionary)) {
    if (!is.data.frame(dictionary) || !"column" %in% names(dictionary)) {
      binding_stop("`dictionary` is a data frame with the column `column`, and `label` or `units`")
    }
    unknown <- setdiff(dictionary$column, columns)
    if (length(unknown)) binding_stop("the dictionary describes %s, which the data do not have", quoted(unknown))
    at <- match(columns, dictionary$column)
    said <- function(name, held) {
      if (is.null(dictionary[[name]])) return(held)
      text <- as.character(dictionary[[name]])[at]
      ifelse(is.na(text) | !nzchar(text), held, text)
    }
    label <- said("label", label)
    units <- said("units", units)
  }
  counted <- lapply(seq_along(columns), function(index) {
    text <- cells[[index]]
    sort(table(text[nzchar(text)]), decreasing = TRUE)
  })
  suggested <- suggested_roles(columns, label)
  out <- data.frame(column = columns, class = vapply(seq_along(columns), function(index) {
    if (is.data.frame(data)) class(data[[index]])[[1]] else guessed_class(cells[[index]])
  }, ""), label = label, units = units)
  out$labels <- lapply(seq_along(columns), function(index) if (is.data.frame(data)) value_labels(data[[index]]))
  out$blank <- vapply(cells, function(text) sum(!nzchar(text)), 0L, USE.NAMES = FALSE)
  out$distinct <- lengths(counted)
  out$values <- lapply(counted, function(counts) {
    counts <- utils::head(counts, top)
    rlang::set_names(as.integer(counts), names(counts))
  })
  out$role <- suggested$role
  out$basis <- suggested$basis
  out$note <- vapply(seq_along(columns), function(index) {
    encoding_note(if (is.data.frame(data)) data[[index]], cells[[index]])
  }, "")
  out
}

guessed_class <- function(text) {
  text <- text[nzchar(text)]
  if (!length(text)) return("blank")
  # A code such as "001" reads as a number and is not one.
  if (any(grepl("^-?0[0-9]", text))) return("character")
  if (anyNA(suppressWarnings(as.numeric(text)))) "character" else "numeric"
}

# A named vector from label to stored value, as 'haven' has it, or a factor's levels.
value_labels <- function(column) {
  if (is.factor(column)) return(rlang::set_names(levels(column), levels(column)))
  attr(column, "labels", exact = TRUE)
}

encoding_note <- function(column, text) {
  labels <- value_labels(column)
  tagged <- is.double(column) && any(missing_tags(column) != 0L)
  notes <- c(
    if (tagged) "special missing values are written as blank cells",
    if (is.factor(column)) "written as the labels, not the integer codes",
    if (length(labels) && !is.factor(column)) "written as the stored values, not the labels",
    if (any(nzchar(text) & text != trimws(text))) "some values begin or end with a space"
  )
  if (length(notes)) paste(notes, collapse = "; ") else NA_character_
}

# The letter of a tagged missing value is the fifth byte of the double, as 'haven' stores it, which
# is 0 in R's own.
missing_tags <- function(column) {
  missing <- unclass(column)[is.na(column) & !is.nan(column)]
  vapply(missing, function(value) {
    bytes <- writeBin(as.double(value), raw(), endian = "little")
    as.integer(bytes[[5]])
  }, 0L)
}

suggested_roles <- function(columns, label) {
  role <- basis <- rep(NA_character_, length(columns))
  for (name in names(role_names)) {
    hit <- is.na(role) & tolower(columns) %in% role_names[[name]]
    role[hit] <- name
    basis[hit] <- "name"
  }
  for (name in names(role_labels)) {
    hit <- is.na(role) & !is.na(label) & grepl(role_labels[[name]], label, ignore.case = TRUE)
    role[hit] <- name
    basis[hit] <- "label"
  }
  list(role = role, basis = basis)
}

#' Suggest and accept column mappings
#'
#' `binding_suggest()` lists roles that the column names and labels suggest. Review the list, remove
#' what is wrong, and give the rest to `binding_accept()`. A profile is never changed by a suggestion
#' alone.
#'
#' A role that is already declared is not suggested again. If two columns suggest the same role, both
#' are listed with the `conflict`, and `binding_accept()` refuses them until one is removed.
#'
#' @param binding A profile from [mantra_binding()].
#' @param data The data, as for [binding_dictionary()].
#' @param dictionary Labels and units, as for [binding_dictionary()].
#' @param suggestions The rows to accept.
#' @return `binding_suggest()` returns a data frame with the columns `role`, `column`, `basis` and
#'   `conflict`. `binding_accept()` returns the profile.
#' @examples
#' study <- system.file("extdata", "study", "study.csv", package = "mantralite")
#' profile <- mantra_binding(study, profile_id = "study")
#' suggested <- binding_suggest(profile, study)
#' suggested
#' binding_accept(profile, suggested)
#' @export
binding_suggest <- function(binding, data, dictionary = NULL) {
  check_binding(binding, "data-binding")
  described <- binding_dictionary(data, dictionary)
  described <- described[!is.na(described$role), , drop = FALSE]
  declared <- names(binding$profile$columns)
  used <- binding_used(binding)
  described <- described[!described$role %in% declared & !described$column %in% used, , drop = FALSE]
  described <- described[order(match(described$role, binding_roles)), , drop = FALSE]
  conflict <- vapply(seq_len(nrow(described)), function(index) {
    others <- described$column[described$role == described$role[[index]] & described$column != described$column[[index]]]
    if (length(others)) paste("also", paste(others, collapse = ", ")) else NA_character_
  }, "")
  data.frame(role = described$role, column = described$column, basis = described$basis, conflict = conflict)
}

#' @rdname binding_suggest
#' @export
binding_accept <- function(binding, suggestions) {
  check_binding(binding, "data-binding")
  if (!is.data.frame(suggestions) || !all(c("role", "column") %in% names(suggestions))) {
    binding_stop("`suggestions` are rows of `binding_suggest()`")
  }
  twice <- unique(suggestions$role[duplicated(suggestions$role)])
  if (length(twice)) binding_stop("more than one column is suggested for %s; keep one", quoted(twice))
  if (!nrow(suggestions)) return(binding)
  binding_columns(binding, tidyselect::all_of(rlang::set_names(suggestions$column, suggestions$role)))
}
