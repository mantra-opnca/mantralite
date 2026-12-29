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

# The ids of the random effects an expression reads.
expression_effects <- function(node) {
  if (!is.list(node)) return(character())
  own <- if (identical(node$op, "random_effect")) as.character(node$id)
  unique(c(own, unlist(lapply(node, expression_effects), use.names = FALSE)))
}

# What an individual parameter is called without its index, `CL_i` as `CL`, spelled as the
# population parameter of that name is.
typical_name <- function(id, population) {
  name <- sub("(?<=.)_i$", "", id, perl = TRUE)
  match <- match(tolower(name), tolower(population))
  if (is.na(match)) name else population[[match]]
}

effect_name <- function(effect) sub("^(ETA|KAPPA)[_.](?=.)", "", effect, ignore.case = TRUE, perl = TRUE)

# Each random effect of a model: the matrix its variance is in, and what it varies.
model_effects <- function(model) {
  population <- vapply(model$parameters, function(parameter) parameter$id, "")
  individual <- vapply(model$individual_parameters, function(parameter) parameter$id, "")
  reads <- lapply(model$individual_parameters, function(parameter) expression_effects(parameter$expression))
  effects <- list()
  for (block in model$random_effects) {
    for (effect in unlist(block$effects)) {
      drives <- individual[vapply(reads, function(read) effect %in% read, logical(1))]
      effects[[effect]] <- list(
        matrix = level_matrix(block_level(block)),
        subscript = if (length(drives) == 1L) typical_name(drives, population) else effect_name(effect)
      )
    }
  }
  # One effect per occasion, declared among the subject's: between-occasion variability still.
  for (lumped in model$iov_lumped) {
    occasions <- unlist(lumped$group_etas)
    for (index in seq_along(occasions)) {
      effects[[occasions[[index]]]] <- list(matrix = "pi",
        subscript = paste0(typical_name(lumped$parameter, population), ",", index))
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

# A cell of a covariance matrix, as a report (`omega_variance[A]`) or a transfer (`omega(A,B)`)
# names it.
covariance_cell <- function(name) {
  parts <- regmatches(name, regexec("^([a-z_]+)_(?:variance|covariance)\\[(.+)\\]$", name, perl = TRUE))[[1]]
  if (!length(parts)) parts <- regmatches(name, regexec("^([a-z_]+)\\((.+)\\)$", name))[[1]]
  if (!length(parts)) return(NULL)
  effects <- trimws(strsplit(parts[[3]], ",", fixed = TRUE)[[1]])
  if (length(effects) == 1L) effects <- rep(effects, 2L)
  if (length(effects) != 2L) return(NULL)
  list(matrix = parts[[2]], effects = effects)
}

# The symbols of `parameter`, one row for each that has one: the matrix or `sigma`, whether it
# is a variance, and the subscript. Without a model, the report's own kinds decide.
parameter_symbols <- function(parameter, kind = NULL, model = NULL) {
  if (is.null(kind)) kind <- rep(NA_character_, length(parameter))
  if (!is.list(model) || is.null(model$parameters)) model <- NULL
  effects <- if (!is.null(model)) model_effects(model)
  residuals <- if (!is.null(model)) model_residuals(model)
  one <- function(name, kind) {
    cell <- covariance_cell(name)
    if (!is.null(cell)) {
      if (!is.na(kind) && !grepl("^(omega|pi|rho)_(variance|covariance)$", kind)) return(NULL)
      if (is.null(model)) {
        known <- lapply(cell$effects, function(effect) list(matrix = cell$matrix, subscript = effect_name(effect)))
      } else {
        known <- lapply(cell$effects, function(effect) effects[[effect]])
        if (any(vapply(known, is.null, logical(1)))) return(NULL)
      }
      matrix <- unique(vapply(known, function(effect) effect$matrix, ""))
      # Two effects of different levels share no matrix that has a symbol.
      if (length(matrix) != 1L || !matrix %in% c("omega", "pi", "rho")) return(NULL)
      variance <- cell$effects[[1]] == cell$effects[[2]]
      subscripts <- vapply(known, function(effect) effect$subscript, "")
      return(data.frame(parameter = name, letter = matrix, variance = variance,
        subscript = if (variance) subscripts[[1]] else
          paste(subscripts, collapse = if (any(grepl(",", subscripts, fixed = TRUE))) "; " else ","),
        stringsAsFactors = FALSE))
    }
    subscript <- if (!is.null(model)) {
      residuals$subscript[match(name, residuals$id)]
    } else if (grepl("^residual", kind) && grepl("^SIGMA[_.].", name, ignore.case = TRUE)) {
      tolower(sub("^SIGMA[_.]", "", name, ignore.case = TRUE))
    }
    if (!length(subscript) || is.na(subscript)) return(NULL)
    data.frame(parameter = name, letter = "sigma", variance = FALSE, subscript = subscript,
      stringsAsFactors = FALSE)
  }
  keep <- !duplicated(parameter)
  rows <- Map(one, parameter[keep], kind[keep])
  table <- do.call(rbind, unname(rows))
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
app_symbols <- function(parameter, kind = NULL, model = NULL) {
  app_symbol_map(written_symbols(parameter_symbols(parameter, kind, model)))
}

app_symbol_map <- function(written) {
  map <- structure(list(), names = character())
  for (row in seq_len(nrow(written))) {
    map[[written$parameter[[row]]]] <- list(base = written$base[[row]], sub = written$subscript[[row]])
  }
  map
}
