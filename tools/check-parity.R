# The static interface gate: mantralite's public interface is the native `mantra` package's.
# Reads both source trees; runs no command and needs no installed package.
#
#   - every export of mantra-r is an export here;
#   - each shared function has the same arguments, in the same order, with the same defaults;
#   - every S3 method mantra-r registers is registered here;
#   - an export or method only mantralite has is on the list below, so an addition is a decision.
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
  "mantra_app", "MantraAppSession"
)
lite_methods <- c(
  "print,mantra_cli_info",
  "mantra_parameters,default", "mantra_parameters,mantra_result", "print,mantra_parameters",
  "mantra_table,default", "mantra_table,mantra_result", "mantra_table,mantra_parameters",
  "mantra_table,data.frame"
)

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

if (length(problems)) {
  cat("mantralite's interface is not mantra's:\n", paste0("  - ", problems, "\n"), sep = "")
  quit(status = 1)
}
cat(sprintf(
  "interface parity: %d exports and %d S3 methods of mantra present, %d functions with identical arguments\n",
  length(native$exports), length(native$methods), compared
))
