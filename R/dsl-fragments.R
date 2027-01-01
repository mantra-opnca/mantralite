# Model text from R values. Each function returns ordinary model text, to print, to edit or to pass
# to `mantra_dsl()`. What the text means is MANTRA's to say; what is checked here is what R can see is
# wrong with the value, such as a matrix that is not symmetric.

# A name as the language reads it: bare where it can be, and in quotes otherwise.
dsl_name <- function(name) {
  bad <- is.na(name) | !nzchar(name) | grepl("[\"\r\n]", name)
  if (any(bad)) dsl_stop("a name is missing, or has a quote or a line break in it")
  ifelse(grepl("^[A-Za-z_][A-Za-z0-9_.]*$", name), name, paste0("\"", name, "\""))
}

dsl_number <- function(value, label) {
  if (!is.numeric(value) || length(value) != 1L || !is.finite(value)) dsl_stop("%s is not a finite number", label)
  short <- sprintf("%.15g", value)
  if (identical(as.numeric(short), as.numeric(value))) short else sprintf("%.17g", value)
}

dsl_heading <- function(heading, label) {
  if (!is.character(heading) || length(heading) != 1L || is.na(heading) || !nzchar(heading) || grepl("[\r\n]", heading)) {
    dsl_stop("`%s` is one line of text", label)
  }
  heading
}

pad <- function(text) formatC(text, width = -max(nchar(text), 0L), flag = " ")
rows_of <- function(heading, rows) new_dsl(paste0(paste(c(heading, paste0("    ", sub(" +$", "", rows))), collapse = "\n"), "\n"))

#' Write parts of a model from R values
#'
#' `dsl_parameters()` writes a section of population parameters from a data frame, and
#' `dsl_variability()` a block of random effects from a covariance matrix. Both return ordinary model
#' text, which can be printed, edited and passed to [mantra_dsl()].
#'
#' The values are starting values. Numbers are written with every digit that they need to be read
#' back as the same number.
#'
#' The `structure` of a block says which covariances are estimated. `"dense"` estimates all of them,
#' including one that starts at zero. `"diagonal"` fixes all of them at zero. A list of groups, such
#' as `list(c("ETA_CL", "ETA_V"), "ETA_KA")`, estimates the covariances within a group and fixes
#' those between groups at zero.
#'
#' @param parameters A data frame with one row for each parameter and the columns `name`, `value`,
#'   `unit` (a UCUM code, `"1"` for none) and `domain`: `"positive"`, `"nonnegative"`, `"real"`,
#'   `"between 0 and 1"`, or a limit such as `"greater than 0"`. A column `comment` is optional.
#' @param heading The heading of the section, such as `"Residual parameters"`.
#' @param omega A covariance matrix with the names of the random effects as its column names. A
#'   matrix without row names is taken to have the same ones.
#' @param id The name of the block.
#' @param structure Which covariances are estimated: `"dense"`, `"diagonal"` or a list of groups.
#' @param level What the effects vary between, as model text says it, such as `"group SITE"`. The
#'   default is subjects.
#' @return Model text, a `mantra_dsl`.
#' @examples
#' dsl_parameters(data.frame(
#'   name = c("CL", "V"), value = c(5, 50), unit = c("L/h", "L"), domain = "positive",
#'   comment = c("clearance", NA)
#' ))
#'
#' omega <- matrix(c(0.09, 0.01, 0.01, 0.04), 2, dimnames = list(NULL, c("ETA_CL", "ETA_V")))
#' dsl_variability(omega)
#' dsl_variability(diag(diag(omega)) |> `colnames<-`(colnames(omega)), structure = "diagonal")
#' @export
dsl_parameters <- function(parameters, heading = "Structural parameters") {
  heading <- dsl_heading(heading, "heading")
  need <- c("name", "value", "unit", "domain")
  if (!is.data.frame(parameters) || !all(need %in% names(parameters))) {
    dsl_stop("`parameters` is a data frame with the columns %s", paste0("`", need, "`", collapse = ", "))
  }
  if (!nrow(parameters)) dsl_stop("`parameters` has no rows")
  names <- as.character(parameters$name)
  if (anyDuplicated(names)) dsl_stop("the parameter `%s` is given twice", names[duplicated(names)][[1]])
  written <- dsl_name(names)
  values <- vapply(seq_along(names), function(row) {
    dsl_number(parameters$value[[row]], sprintf("the value of `%s`", names[[row]]))
  }, "")
  units <- as.character(parameters$unit)
  domains <- as.character(parameters$domain)
  for (row in seq_along(names)) {
    if (is.na(units[[row]]) || !nzchar(units[[row]])) {
      dsl_stop("`%s` has no unit; write \"1\" for a number without one", names[[row]])
    }
    if (grepl("[][\r\n]", gsub("\\[[^][]*\\]", "", units[[row]]))) dsl_stop("the unit of `%s` has an open bracket or a line break", names[[row]])
    if (is.na(domains[[row]]) || !grepl(domain_pattern, domains[[row]])) {
      dsl_stop("the domain of `%s` is none of positive, nonnegative, real, \"between A and B\", \"greater than A\" and \"less than B\"",
        names[[row]])
    }
  }
  rows <- paste(pad(written), "=", pad(values), pad(paste0("[", units, "]")), domains)
  if (!is.null(parameters$comment)) {
    comments <- gsub("[\r\n]+", " ", as.character(parameters$comment))
    some <- !is.na(comments) & nzchar(comments)
    rows[some] <- paste0(pad(rows)[some], "  # ", comments[some])
  }
  rows_of(heading, rows)
}

domain_number <- "-?[0-9.]+([eE][-+]?[0-9]+)?"
domain_pattern <- sprintf("^(positive|nonnegative|real|between %s and %s|(greater|less) than %s)$", domain_number,
  domain_number, domain_number)

#' @rdname dsl_parameters
#' @export
dsl_variability <- function(omega, id = "IIV", structure = "dense", level = NULL) {
  if (is.data.frame(omega)) omega <- as.matrix(omega)
  if (!is.matrix(omega) || !is.numeric(omega) || nrow(omega) != ncol(omega) || !nrow(omega)) {
    dsl_stop("`omega` is a square matrix of numbers")
  }
  names <- or_default(colnames(omega), rownames(omega))
  if (is.null(names) || anyNA(names) || !all(nzchar(names))) dsl_stop("name the columns of `omega` after the random effects")
  if (anyDuplicated(names)) dsl_stop("the random effect `%s` is given twice", names[duplicated(names)][[1]])
  if (!is.null(rownames(omega)) && !identical(rownames(omega), names)) {
    dsl_stop("the rows and the columns of `omega` have different names, or another order")
  }
  if (!all(is.finite(omega))) dsl_stop("`omega` has a missing or infinite value")
  if (!isSymmetric(unname(omega))) dsl_stop("`omega` is not symmetric")
  if (any(diag(omega) <= 0)) dsl_stop("the variance of `%s` is not positive", names[diag(omega) <= 0][[1]])
  if (min(eigen(omega, symmetric = TRUE, only.values = TRUE)$values) <= 0) {
    dsl_stop("`omega` is not positive definite: no random effects have these variances and covariances")
  }
  groups <- variability_groups(structure, names)
  written <- dsl_name(names)
  group <- rep(seq_along(groups), lengths(groups))[match(names, unlist(groups))]
  pairs <- if (length(names) > 1L) utils::combn(length(names), 2L) else matrix(integer(), 2L, 0L)
  estimated <- group[pairs[1, ]] == group[pairs[2, ]]
  fixed <- pairs[, !estimated, drop = FALSE]
  for (index in seq_len(ncol(fixed))) {
    row <- fixed[1, index]
    column <- fixed[2, index]
    if (omega[row, column] != 0) {
      dsl_stop("`structure` fixes the covariance of `%s` and `%s` at zero, and `omega` gives it as %s", names[[row]],
        names[[column]], format(omega[row, column]))
    }
  }
  pairs <- pairs[, estimated, drop = FALSE]
  left <- c(paste("variance", written), sprintf("covariance %s, %s", written[pairs[1, ]], written[pairs[2, ]])[seq_len(ncol(pairs))])
  right <- c(vapply(diag(omega), dsl_number, "", label = "a variance"),
    vapply(seq_len(ncol(pairs)), function(index) dsl_number(omega[pairs[1, index], pairs[2, index]], "a covariance"), ""))
  rows <- c(
    if (!is.null(level)) paste("Level =", dsl_heading(level, "level")),
    if (length(names) > 1L) {
      paste("Structure =", if (length(groups) == 1L) "dense" else {
        paste("blocks", paste0("(", vapply(groups, function(one) paste(dsl_name(one), collapse = ", "), ""), ")", collapse = ", "))
      })
    },
    paste(pad(left), "=", right)
  )
  rows_of(paste(if (is.null(level)) "Subject variability" else "Variability", dsl_name(id)), rows)
}

variability_groups <- function(structure, names) {
  if (identical(structure, "dense")) return(list(names))
  if (identical(structure, "diagonal")) return(as.list(names))
  if (!is.list(structure)) dsl_stop("`structure` is \"dense\", \"diagonal\" or a list of groups of random effects")
  given <- unlist(structure)
  if (!setequal(given, names) || anyDuplicated(given)) {
    dsl_stop("`structure` names each of %s once", paste0("`", names, "`", collapse = ", "))
  }
  lapply(structure, as.character)
}

# The functions of the language that R writes in the same way, by their number of arguments.
dsl_functions <- c(
  rlang::set_names(rep(1L, 25L), c("exp", "log", "sqrt", "abs", "sin", "cos", "tan", "asin", "acos", "atan", "sinh",
    "cosh", "tanh", "asinh", "acosh", "atanh", "logit", "expit", "lgamma", "digamma", "trigamma", "log1p", "expm1",
    "erf", "softplus")),
  min = 2L, max = 2L,
  covariate = 1L, fixed = 1L, individual = 1L, random_effect = 1L, state = 1L
)
dsl_leaves <- c("covariate", "fixed", "individual", "random_effect", "state")

#' Write individual parameters from R expressions
#'
#' Writes a section `Individual parameters` from expressions such as `CL_i = CL * exp(ETA_CL)`. The
#' expressions are not evaluated. To insert a value from R, use `!!`.
#'
#' The expression can have numbers, names, `+`, `-`, `*`, `/`, `^`, parentheses, and these functions:
#' `exp`, `log`, `sqrt`, `abs`, `log1p`, `expm1`, `logit`, `expit`, `min` and `max` with two
#' arguments, the trigonometric and hyperbolic functions, `lgamma`, `digamma`, `trigamma`, `erf`,
#' `softplus`, and `covariate()`, `fixed()`, `individual()`, `random_effect()` and `state()` around a
#' name. Anything else is an error that names it. Write such a row as text with [mantra_dsl()].
#'
#' Parentheses are written as they stand in the expression.
#'
#' @param ... `name = expression` pairs.
#' @param units A named vector with the unit of each parameter. All must have one.
#' @return Model text, a `mantra_dsl`.
#' @examples
#' dsl_individual(
#'   CL_i = CL * (WT / WT_REF)^0.75 * exp(ETA_CL),
#'   V_i = V * exp(ETA_V),
#'   units = c(CL_i = "L/h", V_i = "L")
#' )
#'
#' exponent <- 0.75
#' dsl_individual(CL_i = CL * (WT / 70)^!!exponent, units = c(CL_i = "L/h"))
#' @export
dsl_individual <- function(..., units) {
  expressions <- rlang::enexprs(...)
  names <- names(expressions)
  if (!length(expressions) || !all(nzchar(names))) dsl_stop("give `name = expression` pairs")
  if (anyDuplicated(names)) dsl_stop("`%s` is given twice", names[duplicated(names)][[1]])
  missing <- setdiff(names, names(units))
  if (length(missing)) dsl_stop("`units` has no unit for %s", paste0("`", missing, "`", collapse = ", "))
  unused <- setdiff(names(units), names)
  if (length(unused)) dsl_stop("`units` has a unit for %s, which has no expression", paste0("`", unused, "`", collapse = ", "))
  units <- as.character(units[names])
  if (anyNA(units) || !all(nzchar(units))) dsl_stop("a unit is missing; write \"1\" for a number without one")
  text <- vapply(seq_along(names), function(index) dsl_expression(expressions[[index]], names[[index]])$text, "")
  rows_of("Individual parameters", paste(pad(dsl_name(names)), "=", text, paste0("[", units, "]")))
}

# An R expression as the language writes it, with how tightly it binds: a sum 1, a product 2, a minus
# sign 3, a power 4 and anything that stands alone 5. R's parentheses are in the tree, and are added
# where an expression was made without the ones it needs.
dsl_expression <- function(expression, name) {
  refuse <- function(what) {
    dsl_stop("`%s`: %s cannot be written from R; write this row as text with `mantra_dsl()`", name, what)
  }
  within <- function(part, least) {
    made <- dsl_expression(part, name)
    if (made$binds < least) paste0("(", made$text, ")") else made$text
  }
  if (is.symbol(expression)) return(list(text = dsl_name(as.character(expression)), binds = 5L))
  if (is.numeric(expression) && length(expression) == 1L) {
    return(list(text = dsl_number(expression, sprintf("a number of `%s`", name)), binds = if (expression < 0) 3L else 5L))
  }
  if (!is.call(expression)) refuse(sprintf("`%s`", paste(deparse(expression), collapse = " ")))
  if (!is.symbol(expression[[1]])) refuse(sprintf("`%s`", paste(deparse(expression), collapse = " ")))
  operator <- as.character(expression[[1]])
  arguments <- as.list(expression)[-1]
  count <- length(arguments)
  if (operator == "(") return(list(text = paste0("(", dsl_expression(arguments[[1]], name)$text, ")"), binds = 5L))
  if (operator %in% c("+", "-") && count == 1L) {
    if (operator == "+") refuse("a plus sign before a value")
    # A minus sign and a digit are one number there, which a power would then take whole.
    inner <- arguments[[1]]
    return(list(text = paste0("-", within(inner, if (is.numeric(inner)) 6L else 5L)), binds = 3L))
  }
  if (operator %in% c("+", "-", "*", "/") && count == 2L) {
    binds <- if (operator %in% c("+", "-")) 1L else 2L
    return(list(text = paste(within(arguments[[1]], binds), operator, within(arguments[[2]], binds + 1L)), binds = binds))
  }
  if (operator == "^" && count == 2L) {
    return(list(text = paste(within(arguments[[1]], 5L), "^", within(arguments[[2]], 5L)), binds = 4L))
  }
  takes <- dsl_functions[operator]
  if (is.na(takes)) refuse(sprintf("`%s()`", operator))
  if (count != takes || !is.null(names(arguments))) {
    refuse(sprintf("`%s()` with %d argument%s%s", operator, count, if (count == 1L) "" else "s",
      if (is.null(names(arguments))) "" else " given by name"))
  }
  if (operator %in% dsl_leaves && !is.symbol(arguments[[1]])) refuse(sprintf("`%s()` around anything but a name", operator))
  inner <- vapply(arguments, function(part) dsl_expression(part, name)$text, "")
  list(text = paste0(operator, "(", paste(inner, collapse = ", "), ")"), binds = 5L)
}
