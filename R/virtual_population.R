# Copied from mantra-r `R/virtual_population.R` by tools/sync-upstream.R; do not edit. Change it in mantra-r
# and run `just sync`. `tools/UPSTREAM` names the commit.

#' The covariates of a generated population, as a data frame
#'
#' Reads the report [mantra_generate_events()] writes to `report_output`: what each covariate's
#' values came out as, over all subjects and by arm. The seed, the generator and the hash of the
#' request are in the report itself.
#' @param report The report: its path, or the object [mantra_read_result()] gives.
#' @return A data frame with one row for a numeric covariate, and one row per level for a
#'   categorical one, in each group of subjects. `arm` is `NA` for all subjects together. `count`
#'   is the number of subjects at `level`; the statistics are `NA` for a categorical covariate.
#'   `values` and `missing` count the subjects with and without a value.
#' @export
#' @examples
#' \dontrun{
#' request <- "population.request.json"
#' events <- mantra_generate_events(request, model = "model.json", report_output = "report.json")
#' mantra_population_covariates("report.json")
#' simulated <- mantra_simulate("model.json", events)
#' }
mantra_population_covariates <- function(report) {
  if (is.character(report)) report <- mantra_read_result(report)
  schema <- "mantra.virtual-population-report/v1alpha1"
  if (!identical(report$schema_version, schema)) {
    stop(sprintf("`report` is not a `%s` document", schema), call. = FALSE)
  }
  statistics <- c("mean", "sd", "minimum", "p05", "median", "p95", "maximum")
  rows <- function(covariate, arm, summary) {
    levels <- if (identical(summary$type, "categorical")) names(summary$counts) else NA_character_
    row <- data.frame(
      covariate = covariate$id, source = covariate$source, arm = arm, level = levels,
      count = if (anyNA(levels)) NA_integer_ else as.integer(unlist(summary$counts)),
      values = as.integer(summary$values), missing = as.integer(summary$missing)
    )
    for (name in statistics) {
      row[[name]] <- if (is.null(summary[[name]])) NA_real_ else as.numeric(summary[[name]])
    }
    row
  }
  arms <- vapply(report$arms, function(arm) arm$id, "")
  parts <- lapply(report$covariates, function(covariate) {
    do.call(rbind, c(
      list(rows(covariate, NA_character_, covariate$summary)),
      Map(function(arm, summary) rows(covariate, arm, summary), arms, covariate$by_arm)
    ))
  })
  table <- do.call(rbind, parts)
  rownames(table) <- NULL
  table
}
