# Writes inst/extdata/study: the synthetic trial that the articles, the application's
# walkthrough and its screenshots use. Not shipped. From the package root, with mantralite
# installed and a MANTRA executable to be found:
#
#   Rscript data-raw/study.R
#
# 48 adults in three dose groups (50, 100 and 200 mg by mouth, once), sampled nine times over 48
# hours. The truth has two compartments, and clearance rises with body weight. A concentration
# below 0.05 mg/L is recorded as below the limit of quantification.
library(mantralite)

out <- file.path("inst", "extdata", "study")
work <- tempfile("study-")
dir.create(work)
lloq <- 0.05
quiet <- function(...) invisible(suppressMessages(...))

# The truth, from MANTRA's two-compartment template.
truth <- file.path(work, "truth.model.json")
quiet(mantra_model_new(truth, id = "study-truth", template = "two_compartment_oral"))
for (value in list(c("CL", 4), c("V", 25), c("Ka", 1.1), c("Q1", 3), c("V2", 40),
  c("SIGMA_ADD", 0.01), c("SIGMA_PROP", 0.12))) {
  quiet(mantra_model_set_parameter(truth, value[[1]], value = as.numeric(value[[2]])))
}
quiet(mantra_model_set_covariance(truth, "ETA_CL", "ETA_CL", 0.06))
quiet(mantra_model_set_covariance(truth, "ETA_V", "ETA_V", 0.04))
# Absorption varies between people too, which the template leaves out.
quiet(mantra_model_add_effect(truth, "ETA_KA", block = "IIV", variance = 0.1))
quiet(mantra_model_set_expression(truth, "Ka_i", expression = "Ka * exp(ETA_KA)"))
quiet(mantra_model_add_covariate_effect(truth, "CL_i", "WT", form = "power", reference = 70,
  coefficient = "WT_CL=0.75:1:real"))

# The design, with weights drawn by MANTRA.
times <- c(0.5, 1, 2, 4, 8, 12, 24, 36, 48)
arm <- function(dose) {
  list(id = paste0("mg", dose), subjects = 16L,
    dosing = list(list(administration = "extravascular", amount = dose, start = 0, doses = 1L)),
    sampling = list(list(times = list(kind = "listed", times = as.list(times)),
      # A sample has to have a value for `simulate` to give it one with residual error.
      placeholder_value = 1)))
}
design <- file.path(work, "design.events.json")
quiet(mantra_generate_events(
  list(
    schema_version = "mantra.virtual-population-request/v1alpha1", seed = 20261227L,
    units = list(time = "h", amount = "mg", concentration = "mg/L"),
    arms = lapply(c(50, 100, 200), arm),
    covariates = list(list(
      declaration = list(id = "WT",
        value = list(type = "numeric", unit = "kg", lower = 40, upper = 140),
        missingness = list(policy = "forbidden")),
      source = list(kind = "log_normal", median = 74, log_sd = 0.22)
    ))
  ),
  model = truth, output = design, report_output = file.path(work, "design.report.json")
))
trial <- mantra_simulate(truth, design, seed = 20261228, replicates = 1)

# One CSV row for each dose and each sample, as a data management group would deliver it.
events <- jsonlite::fromJSON(design, simplifyVector = FALSE)
subjects <- unique(vapply(events$records, function(record) record$subject, ""))
weight <- list()
for (record in events$records) {
  if (identical(record$kind, "covariate_value")) weight[[record$subject]] <- record$value
}
rows <- do.call(rbind, lapply(trial$records, function(record) {
  data.frame(subject = record$subject, time = record$time, dv = record$simulated_observation)
}))
dose_of <- function(subject) as.numeric(sub("^mg([0-9]+)-.*$", "\\1", subject))
table <- do.call(rbind, lapply(seq_along(subjects), function(index) {
  id <- sprintf("%03d", index)
  mine <- rows[rows$subject == subjects[[index]], ]
  mine <- mine[order(mine$time), ]
  below <- mine$dv < lloq
  wt <- round(as.numeric(unlist(weight[[subjects[[index]]]])[[1]]), 1)
  rbind(
    data.frame(ID = id, TIME = 0, EVID = 1, AMT = dose_of(subjects[[index]]), DV = "", MDV = 1,
      CENS = 0, LLOQ = "", WT = wt),
    data.frame(ID = id, TIME = mine$time, EVID = 0, AMT = "",
      DV = ifelse(below, "", format(signif(mine$dv, 3), trim = TRUE, scientific = FALSE, drop0trailing = TRUE)),
      MDV = 0, CENS = as.integer(below), LLOQ = ifelse(below, lloq, ""), WT = wt)
  )
}))
# format() pads to common digits: write each number as its own.
table$DV[nzchar(table$DV)] <- vapply(table$DV[nzchar(table$DV)], function(x) format(as.numeric(x)), "")
utils::write.csv(table, file.path(out, "study.csv"), row.names = FALSE, quote = FALSE)

# Where the analysis starts: one compartment, with values off the truth on purpose.
base <- file.path(out, "base.model.json")
quiet(mantra_model_new(base, id = "oral-pk", template = "one_compartment_oral", force = TRUE))
for (value in list(c("CL", 3), c("V", 40), c("Ka", 0.8))) {
  quiet(mantra_model_set_parameter(base, value[[1]], value = as.numeric(value[[2]])))
}
cat(sprintf("%d rows, %d subjects, %d below the limit\n", nrow(table), length(subjects), sum(table$CENS)))
