# The symbol a parameter is conventionally written with: omega for what varies between subjects,
# pi between occasions, rho between periods, sigma for residual error. It is read from the model
# (the level a random effect is drawn at, the field of the likelihood a parameter fills), not
# from the parameter's name, so a name of any convention gets the right symbol, and a parameter
# with no conventional one keeps its name.

symbol_letters <- c(omega = "\u03c9", pi = "\u03c0", rho = "\u03c1", sigma = "\u03c3")

residual_fields <- c(sigma_add = "add", sigma_prop = "prop", sigma_log = "log")

# The level a random-effect block is drawn at. Omitted, it is the subject.
block_level <- function(block) {
  level <- block$level
  if (is.null(level)) return("subject")
  if (is.list(level)) names(level)[[1]] else as.character(level)[[1]]
}

# The matrix a level's covariance is a cell of, in the words of MANTRA's own descriptors.
level_matrix <- function(level) {
  switch(level, subject = "omega", occasion = , inferred_occasion = "pi", period = "rho",
    group = "sigma_group", NA_character_)
}

# References in the expression tree, including those inside a transformation.
expression_ids <- function(node, op) {
  if (!is.list(node)) return(character())
  own <- if (identical(node[["op"]], op)) node[["id"]]
  unique(c(own, unlist(lapply(node, expression_ids, op), use.names = FALSE)))
}

# Use a unique declared fixed reference, otherwise the individual parameter's own id.
# An effect shared by several individual parameters keeps its full effect id.
model_effects <- function(model) {
  population <- vapply(model$parameters, function(parameter) parameter$id, "")
  individual <- vapply(model$individual_parameters, function(parameter) parameter$id, "")
  subscripts <- vapply(model$individual_parameters, function(parameter) {
    fixed <- expression_ids(parameter$expression, "fixed")
    if (length(fixed) == 1L && fixed %in% population) fixed else parameter$id
  }, "")
  reads <- lapply(model$individual_parameters, function(parameter) {
    expression_ids(parameter$expression, "random_effect")
  })
  effects <- list()
  for (block in model$random_effects) {
    for (effect in unlist(block$effects)) {
      drives <- which(vapply(reads, function(read) effect %in% read, logical(1)))
      effects[[effect]] <- list(
        matrix = level_matrix(block_level(block)),
        subscript = if (length(drives) == 1L) subscripts[[drives]] else effect
      )
    }
  }
  # One effect per occasion, declared among the subject's: between-occasion variability still.
  for (lumped in model$iov_lumped) {
    at <- match(lumped$parameter, individual)
    name <- if (is.na(at)) lumped$parameter else subscripts[[at]]
    occasions <- unlist(lumped$group_etas)
    for (index in seq_along(occasions)) {
      effects[[occasions[[index]]]] <- list(matrix = "pi", subscript = paste0(name, ",", index))
    }
  }
  effects
}

# The parameters that are residual standard deviations, by the likelihood field each fills. A
# likelihood may hold another (a transformed or size-scaled one), so its whole tree is read.
model_residuals <- function(model) {
  found <- list()
  walk <- function(node, endpoint) {
    if (!is.list(node)) return(invisible())
    for (field in intersect(names(node), names(residual_fields))) {
      if (is.character(node[[field]])) {
        found[[length(found) + 1L]] <<- data.frame(id = node[[field]], part = residual_fields[[field]],
          endpoint = endpoint, stringsAsFactors = FALSE)
      }
    }
    for (child in node) walk(child, endpoint)
  }
  for (endpoint in model$endpoints) walk(endpoint$likelihood, or_na(endpoint$id, ""))
  if (!length(found)) return(NULL)
  found <- unique(do.call(rbind, found))
  # The endpoint is named where two have the same part of the error.
  several <- found$part %in% found$part[duplicated(found$part)]
  found$subscript <- ifelse(several, paste0(found$part, ",", found$endpoint), found$part)
  # A parameter that fills two different places has no one symbol.
  found[!found$id %in% found$id[duplicated(found$id)], , drop = FALSE]
}

# The report kind, never the spelling of a parameter, determines the matrix.
variance_kinds <- c(omega_variance = "omega", pi_variance = "pi", rho_variance = "rho",
  sigma_group_variance = "sigma_group")
covariance_kinds <- c(omega_covariance = "omega", pi_covariance = "pi", rho_covariance = "rho",
  sigma_group_covariance = "sigma_group")

# Older reports identify cells only by a display key. Enumerate those keys from declared
# effects, including the comparison and transfer formats. Never split a key into ids.
report_cell <- function(kind, first, second) {
  ifelse(first == second, sprintf("%s[%s]", kind, first), sprintf("%s[%s,%s]", kind, first, second))
}

model_cells <- function(model, transfer = FALSE, comparison = FALSE) {
  blocks <- model$random_effects
  if (!length(blocks)) return(NULL)
  matrices <- vapply(blocks, function(block) level_matrix(block_level(block)), "")
  # Uncertainty may include structural zeros between blocks at the same level.
  groups <- if (transfer || comparison) as.list(seq_along(blocks)) else split(seq_along(blocks), matrices)
  do.call(rbind, lapply(groups, function(group) {
    ids <- unlist(lapply(blocks[group], function(block) block$effects), use.names = FALSE)
    first <- rep(ids, each = length(ids))
    second <- rep(ids, times = length(ids))
    matrix <- if (comparison) "omega" else matrices[[group[[1]]]]
    kind <- paste0(matrix, ifelse(first == second, "_variance", "_covariance"))
    key <- if (transfer) sprintf("omega(%s,%s)", first, second) else report_cell(kind, first, second)
    data.frame(parameter = key, kind = kind, first = first, second = second)
  }))
}

# Bind natural rows to declared ids once, for units, shrinkage, plain text and symbols.
# A typed target takes precedence over any legacy key. A chart factor is not a natural cell.
parameter_ids <- function(parameter, kind, model, targets = NULL, cells = NULL) {
  matrix <- unname(c(variance_kinds, covariance_kinds)[kind])
  ids <- data.frame(parameter = parameter, id = parameter, matrix = matrix,
    first = rep(NA_character_, length(parameter)), second = rep(NA_character_, length(parameter)))
  typed <- if (is.null(targets)) rep(FALSE, length(parameter)) else lengths(targets) > 0L
  ids$id[typed | !is.na(matrix)] <- NA_character_
  for (i in which(typed)) {
    target <- targets[[i]]
    if (!is.list(target)) next
    if (identical(target$kind, "parameter") && is.na(matrix[i])) {
      ids$id[i] <- or_na(target$id, NA_character_)
    } else if (identical(target$kind, "variance") && kind[i] %in% names(variance_kinds)) {
      ids$first[i] <- ids$second[i] <- or_na(target$effect, NA_character_)
    } else if (identical(target$kind, "covariance_cell") && kind[i] %in% names(covariance_kinds) &&
               length(target$effects) == 2L) {
      ids$first[i] <- target$effects[[1]]
      ids$second[i] <- target$effects[[2]]
    }
  }
  if (is.null(cells) && any(!typed & !is.na(matrix))) cells <- model_cells(model)
  if (!is.null(cells)) {
    # A key shared by two different cells cannot identify either.
    unique_key <- !duplicated(cells$parameter) & !duplicated(cells$parameter, fromLast = TRUE)
    at <- match(parameter, cells$parameter)
    declared <- vapply(model$parameters, function(entry) entry$id, "")
    compatible <- kind == cells$kind[at] | (is.na(kind) & !parameter %in% declared)
    use <- which(!typed & !is.na(at) & unique_key[at] & compatible)
    ids$id[use] <- NA_character_
    ids$first[use] <- cells$first[at[use]]
    ids$second[use] <- cells$second[at[use]]
  }
  ids
}

parameter_symbols <- function(ids, model = NULL) {
  effects <- model_effects(model)
  residuals <- model_residuals(model)
  one <- function(i) {
    name <- ids$parameter[[i]]
    if (!is.na(ids$first[i])) {
      pair <- c(ids$first[i], ids$second[i])
      if (is.null(model)) {
        matrix <- ids$matrix[i]
        subscripts <- pair
      } else {
        known <- effects[pair]
        if (any(vapply(known, is.null, logical(1)))) return(NULL)
        matrix <- unique(vapply(known, function(effect) effect$matrix, ""))
        subscripts <- vapply(known, function(effect) effect$subscript, "")
      }
      if (length(matrix) != 1L || !matrix %in% c("omega", "pi", "rho")) return(NULL)
      variance <- pair[[1]] == pair[[2]]
      return(data.frame(parameter = name, letter = matrix, variance = variance,
        subscript = if (variance) subscripts[[1]] else
          paste(subscripts, collapse = if (any(grepl(",", subscripts, fixed = TRUE))) "; " else ","),
        stringsAsFactors = FALSE))
    }
    subscript <- residuals$subscript[match(ids$id[i], residuals$id)]
    if (!length(subscript) || is.na(subscript)) return(NULL)
    data.frame(parameter = name, letter = "sigma", variance = FALSE, subscript = subscript,
      stringsAsFactors = FALSE)
  }
  # The app's symbol map is keyed by report text. An ambiguous key stays literal.
  keep <- !ids$parameter %in% ids$parameter[duplicated(ids$parameter)]
  table <- do.call(rbind, lapply(which(keep), one))
  if (is.null(table)) {
    table <- data.frame(parameter = character(), letter = character(), variance = logical(),
      subscript = character(), stringsAsFactors = FALSE)
  }
  table
}

# The symbols as they are written. Parameters that would read alike keep their names, all of
# them, so no two rows of a table are the same.
written_symbols <- function(symbols, letters = symbol_letters) {
  symbols$base <- paste0(unname(letters[symbols$letter]), ifelse(symbols$variance, "\u00b2", ""))
  read <- paste(symbols$base, symbols$subscript, sep = "\r")
  symbols[!read %in% read[duplicated(read)], , drop = FALSE]
}

# `symbols` of `mantra_table()`: the letters to write, or `NULL` for none.
chosen_letters <- function(symbols) {
  if (isTRUE(symbols)) return(symbol_letters)
  if (is.null(symbols) || identical(symbols, FALSE)) return(NULL)
  if (!is.character(symbols) || anyNA(symbols) || is.null(names(symbols)) ||
    !all(names(symbols) %in% names(symbol_letters))) {
    stop("`symbols` is TRUE, FALSE, or letters named by ",
      paste0("`", names(symbol_letters), "`", collapse = ", "), call. = FALSE)
  }
  letters <- symbol_letters
  letters[names(symbols)] <- symbols
  letters
}

# What the symbols a table shows stand for.
symbol_notes <- function(written, letters) {
  notes <- character()
  of <- c(omega = "between subjects", pi = "between occasions", rho = "between periods")
  for (letter in names(of)) {
    used <- written[written$letter == letter, , drop = FALSE]
    if (!nrow(used)) next
    said <- c(
      if (any(used$variance)) sprintf("%s\u00b2: variance %s", letters[[letter]], of[[letter]]),
      if (any(!used$variance)) sprintf("%s: covariance %s", letters[[letter]], of[[letter]])
    )
    notes <- c(notes, said)
  }
  if (any(written$letter == "sigma")) {
    notes <- c(notes, sprintf("%s: residual standard deviation", letters[["sigma"]]))
  }
  if (length(notes)) paste0(paste(notes, collapse = ". "), ".")
}

# The page's form: by exact name, what is written and its subscript.
app_symbols <- function(parameter, kind = rep(NA_character_, length(parameter)), model = NULL,
                        targets = NULL, cells = NULL) {
  ids <- parameter_ids(parameter, kind, model, targets, cells)
  app_symbol_map(written_symbols(parameter_symbols(ids, model)))
}

app_symbol_map <- function(written) {
  map <- structure(list(), names = character())
  for (row in seq_len(nrow(written))) {
    map[[written$parameter[[row]]]] <- list(base = written$base[[row]], sub = written$subscript[[row]])
  }
  map
}
