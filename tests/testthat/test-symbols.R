# Which symbol a parameter gets. The names here follow no convention, or mislead, on purpose:
# only the model's structure decides.
effect <- function(id) list(op = "random_effect", id = id)
individual <- function(id, ..., fixed = "x") {
  list(id = id, expression = list(op = "multiply", args = list(list(op = "fixed", id = fixed),
    list(op = "exp", arg = list(op = "add", args = lapply(c(...), effect))))))
}
block <- function(effects, level = NULL) {
  size <- length(effects)
  covariance <- lapply(seq_len(size), function(row) lapply(seq_len(size), function(column) if (row == column) 0.1 else 0.01))
  c(list(id = "b", effects = as.list(effects), covariance = covariance), if (!is.null(level)) list(level = level))
}
endpoint <- function(id, ...) list(id = id, likelihood = list(...))
a_model <- function(parameters, blocks, individuals, endpoints, ...) {
  list(parameters = lapply(names(parameters), function(id) {
    list(id = id, value = 1, unit = list(symbol = "1"), role = parameters[[id]])
  }), random_effects = blocks, individual_parameters = individuals, endpoints = endpoints, ...)
}
# `base_subscript`, or the name itself where there is no symbol.
shown <- function(model, parameter, kind = NULL) {
  if (is.null(kind)) kind <- rep(NA_character_, length(parameter))
  cells <- unique(rbind(model_cells(model), model_cells(model, transfer = TRUE),
    model_cells(model, comparison = TRUE)))
  ids <- parameter_ids(parameter, kind, model, cells = cells)
  written <- written_symbols(parameter_symbols(ids, model))
  row <- match(parameter, written$parameter)
  ifelse(is.na(row), parameter, paste(written$base, written$subscript, sep = "_")[row])
}
occasion <- list(occasion = list(trigger = list(kind = "dose")))

test_that("a symbol comes from the model's structure, whatever the names are", {
  model <- a_model(
    c(Cl = "structural", V = "structural", RUV = "residual", SIGMA_X = "residual"),
    list(block(c("BSV1", "BSV2")), block("ETA_CL", occasion), block("P1", list(period = list()))),
    list(individual("unrelated_i", "BSV1", "ETA_CL", "P1", fixed = "Cl"), individual("size", "BSV2", fixed = "V")),
    list(endpoint("DV", kind = "power_normal", sigma_prop = "RUV", power = "SIGMA_X"))
  )
  expect_identical(
    shown(model, c("Cl", "RUV", "SIGMA_X", "omega_variance[BSV1]", "omega_covariance[BSV2,BSV1]",
      "pi_variance[ETA_CL]", "rho_variance[P1]")),
    c("Cl", "\u03c3_prop", "SIGMA_X", "\u03c9\u00b2_Cl", "\u03c9_V,Cl", "\u03c0\u00b2_Cl", "\u03c1\u00b2_Cl")
  )
  # A report that calls an occasion's variance an omega, and a transfer's name of a cell.
  expect_identical(shown(model, "omega_variance[ETA_CL]"), "\u03c0\u00b2_Cl")
  expect_identical(shown(model, c("omega(BSV1,BSV1)", "omega(BSV2,BSV1)")), c("\u03c9\u00b2_Cl", "\u03c9_V,Cl"))
})

test_that("one effect per occasion is between-occasion variability", {
  model <- a_model(c(CL = "structural", V = "structural"),
    list(block(c("ETA_V", "OCC_A", "OCC_B"))),
    list(individual("CL_i", "OCC_A", "OCC_B", fixed = "CL"), individual("V_i", "ETA_V", fixed = "V")), list(),
    iov_lumped = list(list(id = "iov", parameter = "CL_i", group_etas = list("OCC_A", "OCC_B"))))
  expect_identical(shown(model, c("omega_variance[ETA_V]", "omega_variance[OCC_A]", "omega_variance[OCC_B]",
    "omega_covariance[OCC_A,ETA_V]", "omega_covariance[OCC_B,OCC_A]")),
    c("\u03c9\u00b2_V", "\u03c0\u00b2_CL,1", "\u03c0\u00b2_CL,2", "omega_covariance[OCC_A,ETA_V]", "\u03c0_CL,2; CL,1"))
})

test_that("endpoints are told apart, and what would read alike keeps its name", {
  model <- a_model(c(A = "residual", B = "residual", C = "residual", D = "residual"),
    list(block(c("E1", "E2", "ETA_ALL", "SITE"))),
    list(individual("CL_i", "E1", "E2", "ETA_ALL"), individual("V_i", "ETA_ALL")),
    list(endpoint("CP", kind = "combined_normal", sigma_add = "A", sigma_prop = "B"),
      endpoint("CM", kind = "transform_both_sides", error = list(kind = "proportional_normal", sigma_prop = "C")),
      endpoint("E", kind = "custom", parameters = list("D"))))
  expect_identical(shown(model, c("A", "B", "C", "D")), c("\u03c3_add", "\u03c3_prop,CP", "\u03c3_prop,CM", "D"))
  # Two effects on one parameter at one level.
  expect_identical(shown(model, c("omega_variance[E1]", "omega_variance[E2]")), c("omega_variance[E1]", "omega_variance[E2]"))
  # An effect that enters several parameters is named by itself.
  expect_identical(shown(model, "omega_variance[ETA_ALL]"), "\u03c9\u00b2_ETA_ALL")
  model$random_effects <- list(block("SITE", list(group = list(covariate = "SITE"))))
  expect_identical(shown(model, "sigma_group_variance[SITE]"), "sigma_group_variance[SITE]")
})

test_that("without declared ids or likelihood fields, names stay literal", {
  expect_identical(
    shown(NULL, c("CL", "SIGMA_ADD", "GAMMA", "omega_variance[ETA_CL]", "pi_variance[KAPPA_CL]", "SIGMA_Q", "omega_covariance[A,B]"),
      c("fixed_positive", "residual_scale", "residual_scale", "omega_variance", "pi_variance", "fixed_real", "frem_covariance")),
    c("CL", "SIGMA_ADD", "GAMMA", "omega_variance[ETA_CL]", "pi_variance[KAPPA_CL]", "SIGMA_Q", "omega_covariance[A,B]")
  )
})

test_that("a fit without uncertainty names an occasion's variance as a report does", {
  model <- a_model(c(CL = "structural"), list(block("ETA_CL"), block(c("K1", "K2"), occasion)),
    list(individual("CL_i", "ETA_CL", "K1"), individual("V_i", "K2")), list())
  table <- mantra_parameters(structure(list(model = model), class = c("mantra_fit", "mantra_result")))
  expect_identical(table$kind, c("structural", "omega_variance", "pi_variance", "pi_covariance", "pi_variance"))
  expect_identical(table$parameter[[4]], "pi_covariance[K2,K1]")
})

test_that("mantra_table() writes symbols when asked", {
  skip_if_not_installed("flextable")
  fit <- mantra_read_result(extdata("simple.fit.json"), "fit")
  names_of <- function(table) table$body$dataset$parameter
  plain <- mantra_table(fit)
  expect_true(all(c("SIGMA_ADD", "ETA_CL", "ETA_V, ETA_CL") %in% names_of(plain)))
  table <- mantra_table(fit, symbols = TRUE, labels = c(CL = "Clearance", SIGMA_ADD = "Additive error"))
  expect_identical(names_of(table)[1:6],
    c("Clearance", "V", "Ka", "Additive error", "\u03c3_prop", "\u03c9\u00b2_CL"))
  # The subscript is one, not an underscore.
  cell <- table$body$content$data[[6, "parameter"]]
  expect_identical(cell$txt, c("\u03c9\u00b2", "CL"))
  expect_identical(cell$vertical.align[[2]], "subscript")
  notes <- paste(unlist(table$footer$dataset), collapse = " ")
  expect_match(notes, "\u03c9\u00b2: variance between subjects", fixed = TRUE)
  expect_no_match(notes, "\u03c0")

  gamma <- mantra_table(fit, symbols = c(omega = "\u03b3"))
  expect_true("\u03b3\u00b2_CL" %in% names_of(gamma))
  expect_error(mantra_table(fit, symbols = c(theta = "x")), "letters named by")

  # Some of the rows keep their symbols and their interval.
  estimates <- mantra_parameters(fit)
  expect_identical(names_of(mantra_table(estimates[estimates$kind == "residual_scale", ], symbols = TRUE)),
    c("\u03c3_add", "\u03c3_prop"))
})

test_that("a report without its model takes one", {
  fit <- mantra_read_result(extdata("simple.fit.json"), "fit")
  report <- mantra_read_result(extdata("simple.uncertainty.json"), "uncertainty")
  table <- mantra_parameters(report, model = fit$model)
  expect_identical(table$unit[[1]], "L/h")
  expect_identical(attr(table, "symbols"), attr(mantra_parameters(fit), "symbols"))
  expect_identical(mantra_parameters(report, model = extdata("simple.model.json"))$unit, table$unit)
  expect_error(mantra_parameters(report, model = 1), "is a MANTRA model")
  expect_identical(attr(table[1:2, ], "interval"), attr(table, "interval"))
})

test_that("renaming an effect preserves the fitted quantity and shrinkage", {
  for (effect_id in c("other", "ETA_V", "KAPPA_CL_i", "omega_log_cholesky_0_0")) {
    model <- a_model(c(CL = "structural", log_CL = "structural", V = "structural"),
      list(block(effect_id)), list(individual("V_i", effect_id, fixed = "CL")), list())
    fit <- structure(list(model = model,
      diagnostics = list(eta_shrinkage = list(list(name = effect_id, sd_shrinkage_percent = 16)))),
      class = "mantra_result")
    bare <- mantra_parameters(fit)
    expect_identical(attr(bare, "symbols")$subscript, "CL")
    expect_identical(bare$shrinkage_percent, c(NA_real_, NA_real_, NA_real_, 16))
    # A recorded report uses the display key. Its coordinate label is deliberately ambiguous.
    fit$uncertainty <- list(parameter_summaries = list(list(descriptor = list(
      kind = "omega_variance", parameter = bare$parameter[4], coordinate_parameter = "log_CL"),
      natural = list(estimate = 0.1))))
    payload <- app_parameters_payload(list(result = fit))
    expect_identical(payload$rows[[1]]$display, effect_id)
    expect_identical(payload$rows[[1]]$shrinkage_percent, 16)
    expect_identical(payload$symbols[[1]], list(base = "\u03c9\u00b2", sub = "CL"))
  }
})

test_that("an individual id stays intact without a unique fixed reference", {
  model <- a_model(c(CL = "structural", V = "structural"), list(block("ETA_V")),
    list(individual("CL_i", "ETA_V")), list())
  args <- list(list(op = "constant", value = 4), effect("ETA_V"))
  model$individual_parameters[[1]]$expression$args <- args
  expect_identical(model_effects(model)$ETA_V$subscript, "CL_i")
  model$individual_parameters[[1]]$expression$args <- c(args, list(list(op = "fixed", id = "CL"),
    list(op = "fixed", id = "V")))
  expect_identical(model_effects(model)$ETA_V$subscript, "CL_i")
})

test_that("typed natural targets take precedence over misleading display names", {
  model <- a_model(c(CL = "structural", log_CL = "structural", other = "residual"),
    list(block(c("ETA_V", "KAPPA_CL"))),
    list(individual("a", "ETA_V", fixed = "CL"), individual("b", "KAPPA_CL", fixed = "log_CL")),
    list(endpoint("DV", sigma_add = "other")))
  model$parameters[[2]]$unit$symbol <- "L"
  summary <- function(name, kind, target) list(descriptor = list(parameter = name, kind = kind,
    coordinate_parameter = "log_CL", target = target), natural = list(estimate = 4))
  report <- structure(list(qualification = list(), parameter_summaries = list(
    summary("CL", "fixed_real", list(kind = "parameter", id = "log_CL")),
    summary("SIGMA_PROP", "residual_scale", list(kind = "parameter", id = "other")),
    summary("omega_variance[KAPPA_CL]", "omega_variance", list(kind = "variance", effect = "ETA_V")),
    summary("pair", "omega_covariance", list(kind = "covariance_cell", block = "b",
      effects = list("KAPPA_CL", "ETA_V"))))), class = "mantra_result")
  report$diagnostics <- list(eta_shrinkage = list(list(name = "ETA_V", sd_shrinkage_percent = 17)))
  table <- mantra_parameters(report, model)
  expect_identical(table$unit, c("L", "1", NA_character_, NA_character_))
  expect_identical(table$shrinkage_percent, c(NA_real_, NA_real_, 17, NA_real_))
  expect_identical(attr(table, "symbols")$subscript, c("add", "CL", "log_CL,CL"))
  expect_identical(attr(mantra_parameters(report), "symbols")$subscript, c("ETA_V", "KAPPA_CL,ETA_V"))
  state <- list(result = report, model = model)
  payload <- app_parameters_payload(state)
  expect_identical(payload$symbols, app_uncertainty(state)$symbols)
  expect_identical(vapply(payload$rows, function(row) row$display, ""),
    c("log_CL", "other", "ETA_V", "KAPPA_CL, ETA_V"))
  skip_if_not_installed("flextable")
  expect_identical(mantra_table(table[4:3, ], labels = c(ETA_V = "Clearance"))$body$dataset$parameter,
    c("KAPPA_CL, ETA_V", "Clearance"))
})

test_that("a literal parameter name cannot become a cell or inherit shrinkage", {
  model <- a_model(c("omega_variance[other]" = "structural", "a,b" = "structural"),
    list(block("other")), list(), list())
  fit <- structure(list(model = model,
    diagnostics = list(eta_shrinkage = list(list(name = "other", sd_shrinkage_percent = 10)))),
    class = "mantra_result")
  table <- mantra_parameters(fit)
  expect_identical(table$unit, c("1", "1", NA_character_))
  expect_identical(table$shrinkage_percent, c(NA_real_, NA_real_, 10))
  expect_length(app_parameters_payload(list(result = fit))$symbols, 0L)
  skip_if_not_installed("flextable")
  expect_identical(mantra_table(table, symbols = TRUE)$body$dataset$parameter, table$parameter)
})
