# Which symbol a parameter gets. The names here follow no convention, or mislead, on purpose:
# only the model's structure decides.
effect <- function(id) list(op = "random_effect", id = id)
individual <- function(id, ...) {
  list(id = id, expression = list(op = "multiply", args = list(list(op = "fixed", id = "x"),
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
  written <- mantralite:::written_symbols(mantralite:::parameter_symbols(parameter, kind, model))
  row <- match(parameter, written$parameter)
  ifelse(is.na(row), parameter, paste(written$base, written$subscript, sep = "_")[row])
}
occasion <- list(occasion = list(trigger = list(kind = "dose")))

test_that("a symbol comes from the model's structure, whatever the names are", {
  model <- a_model(
    c(Cl = "structural", V = "structural", RUV = "residual", SIGMA_X = "residual"),
    list(block(c("BSV1", "BSV2")), block("ETA_CL", occasion), block("P1", list(period = list()))),
    list(individual("CL_i", "BSV1", "ETA_CL", "P1"), individual("V_i", "BSV2")),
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
    list(individual("CL_i", "OCC_A", "OCC_B"), individual("V_i", "ETA_V")), list(),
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
  expect_identical(shown(model, "omega_variance[ETA_ALL]"), "\u03c9\u00b2_ALL")
  model$random_effects <- list(block("SITE", list(group = list(covariate = "SITE"))))
  expect_identical(shown(model, "sigma_group_variance[SITE]"), "sigma_group_variance[SITE]")
})

test_that("without a model the report's kinds decide", {
  expect_identical(
    shown(NULL, c("CL", "SIGMA_ADD", "GAMMA", "omega_variance[ETA_CL]", "pi_variance[KAPPA_CL]", "SIGMA_Q", "omega_covariance[A,B]"),
      c("fixed_positive", "residual_scale", "residual_scale", "omega_variance", "pi_variance", "fixed_real", "frem_covariance")),
    c("CL", "\u03c3_add", "GAMMA", "\u03c9\u00b2_CL", "\u03c0\u00b2_CL", "SIGMA_Q", "omega_covariance[A,B]")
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
