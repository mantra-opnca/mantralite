# The static interface gate: mantralite's public interface is the native `mantra` package's.
# Reads both source trees; runs no command and needs no installed package.
#
#   - every export of mantra-r is an export here;
#   - each shared function has the same arguments, in the same order, with the same defaults;
#   - every S3 method mantra-r registers is registered here;
#   - an export or method only mantralite has is on the list below, so an addition is a decision;
#   - a behaviour that differs under the same arguments is on the list below, with its test.
#
#   Rscript tools/check-parity.R
#
# MANTRA_R names the mantra-r checkout (default ~/mantra/bindings/r).

upstream <- Sys.getenv("MANTRA_R", unset = path.expand("~/mantra/bindings/r"))
if (!file.exists(file.path(upstream, "NAMESPACE"))) {
  cat("check-parity: no mantra-r checkout at", upstream, "(set MANTRA_R); nothing compared\n")
  quit(status = 0)
}

# What mantralite adds to the native interface.
lite_exports <- c(
  "mantra_cli_available", "mantra_cli_info",
  "mantra_parameters", "mantra_table",
  "mantra_app", "MantraAppSession",
  "mantra_download",
  # Binding profiles and ADPPK requests written from R (R/binding*.R).
  "adppk_analytes", "adppk_doses", "adppk_events", "adppk_exclusion", "adppk_identity",
  "adppk_imputed", "adppk_inactive", "adppk_limit", "adppk_results", "adppk_retain",
  "adppk_route", "adppk_time", "adppk_unit_column", "adppk_units", "binding_accept",
  "binding_censoring", "binding_check", "binding_clear", "binding_code", "binding_codes",
  "binding_columns", "binding_compartment", "binding_covariate", "binding_dictionary",
  "binding_dose_tag", "binding_endpoint", "binding_events", "binding_field", "binding_flag",
  "binding_flags", "binding_observation_units", "binding_order", "binding_preview",
  "binding_repeats", "binding_route", "binding_series", "binding_steady_state",
  "binding_suggest", "binding_unit", "binding_units", "binding_write", "mantra_adppk",
  "mantra_binding",
  # Figures from data and changed layers (R/figure*.R).
  "fig_aes", "fig_interval", "fig_layer", "fig_position", "fig_stat", "figure_add_table",
  "figure_annotate", "figure_bars", "figure_check", "figure_code", "figure_duplicate",
  "figure_error_bars", "figure_facet", "figure_fill", "figure_labels", "figure_layer",
  "figure_layers", "figure_line", "figure_move", "figure_points", "figure_prune",
  "figure_reapply", "figure_rects", "figure_reference", "figure_remove", "figure_ribbon",
  "figure_segments", "figure_spec", "figure_step", "figure_table", "figure_tables",
  "figure_text", "figure_update", "figure_x", "figure_y", "mantra_figure",
  # Model text, which mantra-r is built without (R/dsl*.R).
  "dsl_individual", "dsl_parameters", "dsl_variability", "mantra_dsl", "mantra_dsl_build",
  "mantra_dsl_builds", "mantra_dsl_check", "mantra_dsl_engine", "mantra_dsl_expand",
  "mantra_dsl_export", "mantra_dsl_extensions", "mantra_dsl_fit", "mantra_dsl_lock",
  "mantra_dsl_reference", "mantra_dsl_restore", "mantra_dsl_write"
)
lite_methods <- c(
  "print,mantra_cli_info", "print,mantra_download_result",
  "mantra_parameters,default", "mantra_parameters,mantra_result", "print,mantra_parameters",
  "[,mantra_parameters",
  "mantra_table,default", "mantra_table,mantra_result", "mantra_table,mantra_parameters",
  "mantra_table,data.frame",
  "as.character,mantra_binding", "as.list,mantra_binding", "print,mantra_binding",
  "print,mantra_binding_check", "print,mantra_binding_unit",
  "as.character,mantra_figure", "as.list,mantra_figure", "print,fig_aes", "print,fig_layer",
  "print,mantra_figure", "print,mantra_figure_check",
  "as.character,mantra_dsl", "as.data.frame,mantra_dsl_check", "format,mantra_dsl",
  "knitr::knit_print,mantra_dsl", "print,mantra_dsl", "print,mantra_dsl_build",
  "print,mantra_dsl_check", "utils::edit,mantra_dsl"
)
# Where the same call may answer differently, because the native package is MANTRA's library
# compiled into R and mantralite runs whichever executable is installed. The arguments are still
# the same. Each entry names the argument, what either package does, and the test in
# tests/testthat/test-disparities.R that holds it: an entry with no test fails this gate.
lite_behaviours <- list(
  list(
    where = c("mantra_solver", "device"),
    native = "`device = \"cuda\"` is always refused: the package has no device back end",
    lite = "`device = \"cuda\"` is passed on, and refused only when the executable refuses it; the result's `device` attribute says what the device computed",
    test = "a device is refused only by the executable"
  )
)
# Words of the command line's help that are true of the native package only. The generator's
# substitutions in tools/sync-upstream.R reword them.
native_words <- "(the R package)"

namespace <- function(dir) {
  lines <- readLines(file.path(dir, "NAMESPACE"), warn = FALSE)
  pick <- function(directive) {
    hits <- regmatches(lines, regexec(sprintf("^%s\\((.*)\\)$", directive), lines))
    gsub("\"", "", vapply(Filter(length, hits), function(hit) hit[[2]], ""))
  }
  list(exports = pick("export"), methods = pick("S3method"))
}

functions <- function(dir) {
  env <- new.env()
  for (file in list.files(file.path(dir, "R"), pattern = "[.]R$", full.names = TRUE)) {
    if (basename(file) == "extendr-wrappers.R") next
    sys.source(file, envir = env, keep.source = FALSE)
  }
  env
}

native <- namespace(upstream)
lite <- namespace(".")
native_env <- functions(upstream)
lite_env <- functions(".")

problems <- character()
note <- function(...) problems <<- c(problems, sprintf(...))

for (name in setdiff(native$exports, lite$exports)) {
  note("`%s` is exported by mantra and not by mantralite", name)
}
for (name in setdiff(lite$exports, c(native$exports, lite_exports))) {
  note("`%s` is exported only by mantralite and is not on the list in tools/check-parity.R", name)
}
for (name in setdiff(native$methods, lite$methods)) {
  note("S3 method `%s` is registered by mantra and not by mantralite", name)
}
for (name in setdiff(lite$methods, c(native$methods, lite_methods))) {
  note("S3 method `%s` is only mantralite's and is not on the list in tools/check-parity.R", name)
}

describe <- function(f) {
  arguments <- formals(f)
  paste0(names(arguments), vapply(arguments, function(default) {
    text <- paste(deparse(default), collapse = " ")
    if (identical(text, "")) "" else paste0(" = ", text)
  }, ""), collapse = ", ")
}
compared <- 0L
for (name in intersect(native$exports, lite$exports)) {
  theirs <- get0(name, native_env, inherits = FALSE)
  ours <- get0(name, lite_env, inherits = FALSE)
  if (!is.function(theirs) || !is.function(ours)) {
    if (!identical(class(theirs), class(ours))) note("`%s` is another kind of object", name)
    next
  }
  compared <- compared + 1L
  if (!identical(formals(theirs), formals(ours))) {
    note("`%s` differs:\n    mantra:     (%s)\n    mantralite: (%s)", name, describe(theirs), describe(ours))
  }
}
# A method's own arguments.
for (method in intersect(native$methods, lite$methods)) {
  name <- sub(",", ".", method, fixed = TRUE)
  theirs <- get0(name, native_env, inherits = FALSE)
  ours <- get0(name, lite_env, inherits = FALSE)
  if (is.function(theirs) && is.function(ours) && !identical(formals(theirs), formals(ours))) {
    note("method `%s` differs: (%s) against (%s)", name, describe(theirs), describe(ours))
  }
}

# The behaviours declared to differ: the argument exists in both, and a test holds the entry.
tests <- readLines(file.path("tests", "testthat", "test-disparities.R"), warn = FALSE)
for (entry in lite_behaviours) {
  for (env in list(native_env, lite_env)) {
    if (!entry$where[[2]] %in% names(formals(get0(entry$where[[1]], env, inherits = FALSE)))) {
      note("the declared disparity `%s(%s)` names no argument of both packages",
        entry$where[[1]], entry$where[[2]])
    }
  }
  if (!any(startsWith(tests, sprintf("test_that(\"%s\"", entry$test)))) {
    note("the declared disparity `%s(%s)` has no test \"%s\" in tests/testthat/test-disparities.R",
      entry$where[[1]], entry$where[[2]], entry$test)
  }
}
if (any(grepl(native_words, readLines(file.path("R", "commands.R"), warn = FALSE), fixed = TRUE))) {
  note("R/commands.R says `%s` of what only the native package does", native_words)
}

if (length(problems)) {
  cat("mantralite's interface is not mantra's:\n", paste0("  - ", problems, "\n"), sep = "")
  quit(status = 1)
}
cat(sprintf(
  "interface parity: %d exports and %d S3 methods of mantra present, %d functions with identical arguments, %d declared difference(s) in behaviour\n",
  length(native$exports), length(native$methods), compared, length(lite_behaviours)
))
