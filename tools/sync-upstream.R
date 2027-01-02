# Copies the transport-agnostic R sources of the native `mantra` package (repository mantra-r)
# into this package, and refreshes the catalog snapshot from the `mantra` CLI. mantralite keeps
# the native package's interface by running the same R code over another transport: only the
# substitutions declared below are applied, and `R/transport.R` supplies `rust_run()` and
# `rust_command_spec()` under the names the copied code calls.
#
#   Rscript tools/sync-upstream.R            # write
#   Rscript tools/sync-upstream.R --check    # fail when a copy differs from its source
#
# MANTRA_R names the mantra-r checkout (default ~/mantra/bindings/r); MANTRA_CLI the executable
# the catalog is read from (default ~/mantra/target/release/mantra).

args <- commandArgs(trailingOnly = TRUE)
check <- "--check" %in% args
upstream <- Sys.getenv("MANTRA_R", unset = path.expand("~/mantra/bindings/r"))
cli <- Sys.getenv("MANTRA_CLI", unset = path.expand("~/mantra/target/release/mantra"))
if (!file.exists(file.path(upstream, "DESCRIPTION"))) {
  cat("sync-upstream: no mantra-r checkout at", upstream, "(set MANTRA_R); nothing compared\n")
  quit(status = 0)
}

# Every difference from the source text. `fixed` patterns; each must match at least once, so a
# change upstream that removes the text a substitution relies on is noticed here.
substitutions <- list(
  "R/invoke.R" = list(
    c('utils::packageVersion("mantra")', 'utils::packageVersion("mantralite")'),
    # The native package enters the command line's library; this one runs the executable.
    c("#' Each call runs the parser and command of the `mantra` command line. A report has the bytes\n#' `mantra <command> --output` writes, and a run bundle matches the one `--bundle` writes. The\n#' bundle also records the R call.",
      "#' Each call runs the installed `mantra` executable (see [mantra_cli_info()]). A report has the\n#' bytes `mantra <command> --output` writes, and a run bundle is the one `--bundle` writes, which\n#' also records the R call."),
    # What a device computed (`lite_behaviours`, check-parity.R), from the outcome record: on
    # every kind of result, and printed. The native package never has one.
    c("argv = args[-1]))", "argv = args[-1], device = result$device))"),
    c("    argv = args[-1]\n  )", "    argv = args[-1],\n    device = result$device\n  )"),
    c("#'   when a bundle was written, `bundle` (its manifest).",
      paste0(
        "#'   when a bundle was written, `bundle` (its manifest). A run on a device\n",
        "#'   (`mantra_solver(device = \"cuda\")`) also has `device`: its `name`, `items_on_device`, the\n",
        "#'   `items_on_host` by reason, and the seconds it took to start and to solve."
      )),
    c("  bundle <- attr(x, \"bundle\")\n",
      paste0(
        "  device <- device_line(attr(x, \"device\"))\n",
        "  if (!is.null(device)) cat(\"  device:\", device, \"\\n\")\n",
        "  bundle <- attr(x, \"bundle\")\n"
      ))
  ),
  "R/document.R" = list(),
  "R/model_map.R" = list(),
  "R/progress.R" = list(),
  "R/virtual_population.R" = list(),
  "tools/generate-commands.R" = list(
    c("spec <- mantra::mantra_command_spec()",
      paste0(
        "spec <- jsonlite::fromJSON(\n",
        "  paste(readLines(xzfile(file.path(\"inst\", \"catalog\", \"commands.json.xz\")), warn = FALSE),\n",
        "    collapse = \"\\n\"),\n",
        "  simplifyVector = FALSE\n",
        ")"
      )),
    c("mantra:::progress_flags",
      "local({\n    env <- new.env()\n    sys.source(file.path(\"R\", \"progress.R\"), env)\n    env$progress_flags\n  })"),
    # What the help says of the native package is not so here (`lite_behaviours`, check-parity.R).
    c("help <- if (is.null(arg$help)) \"\" else paste0(\" \", arg$help)",
      paste0(
        "help <- if (is.null(arg$help)) \"\" else paste0(\" \", arg$help)\n",
        "  help <- sub(\"a program built without a device back end (the R package)\",\n",
        "    \"an executable built without a device back end\", help, fixed = TRUE)"
      )),
    c("# own spec (issue #43): `mantra_command_spec()` of the installed package. Run from the package\n# root after installing it;",
      "# own spec: the catalog snapshot `inst/catalog/commands.json.xz`. Run from the package\n# root;")
  )
)

read_text <- function(path) paste0(paste(readLines(path, warn = FALSE), collapse = "\n"), "\n")

header <- function(file) {
  sprintf(
    "# Copied from mantra-r `%s` by tools/sync-upstream.R; do not edit. Change it in mantra-r\n# and run `just sync`. `tools/UPSTREAM` names the commit.\n\n",
    file
  )
}

render <- function(file) {
  text <- read_text(file.path(upstream, file))
  for (pair in substitutions[[file]]) {
    if (!grepl(pair[[1]], text, fixed = TRUE)) {
      stop(sprintf("%s no longer contains `%s`; update tools/sync-upstream.R", file, pair[[1]]),
        call. = FALSE)
    }
    text <- gsub(pair[[1]], pair[[2]], text, fixed = TRUE)
  }
  paste0(header(file), text)
}

failed <- character()
for (file in names(substitutions)) {
  text <- render(file)
  if (check) {
    current <- if (file.exists(file)) read_text(file) else ""
    if (!identical(current, text)) failed <- c(failed, file)
  } else {
    writeLines(text, file, sep = "")
    cat("wrote", file, "\n")
  }
}

# The catalog snapshots: what `mantra commands` prints, xz-compressed. `commands` is without the
# commands and arguments R/executable.R declares that mantra-r does not have, and `dsl` is the
# commands left out of it.
snapshots <- file.path("inst", "catalog", paste0(c("commands", "dsl"), ".json.xz"))
declared <- new.env()
sys.source(file.path("R", "executable.R"), declared)
catalog_json <- function(catalog) {
  as.character(jsonlite::toJSON(catalog, auto_unbox = TRUE, null = "null", digits = NA,
    pretty = TRUE))
}
without_omitted <- function(text) {
  catalog <- jsonlite::fromJSON(text, simplifyVector = FALSE)
  keep <- vapply(catalog$commands, function(entry) !entry$name %in% declared$omitted_commands, TRUE)
  catalog$commands <- lapply(catalog$commands[keep], function(entry) {
    entry$arguments <- declared$shared_arguments(entry)
    entry
  })
  catalog_json(catalog)
}
only_omitted <- function(text) {
  catalog <- jsonlite::fromJSON(text, simplifyVector = FALSE)
  catalog$commands <- Filter(function(entry) entry$name %in% declared$omitted_commands, catalog$commands)
  missing <- setdiff(declared$omitted_commands, vapply(catalog$commands, function(entry) entry$name, ""))
  if (length(missing)) {
    stop("the executable has no command ", paste(missing, collapse = ", "), "; update R/executable.R",
      call. = FALSE)
  }
  catalog_json(catalog[c("schema_version", "version", "build", "commands")])
}
# mantra-r's own tests, run against this package (`just test-upstream`). Copied with the package's
# name for the native one's and nothing else changed; tests that cannot hold here are listed, with
# why, in tests/testthat/upstream/helper-skips.R. test-parity.R is not copied: tests/testthat has
# the same matrix with mantralite as the R side.
tests_dir <- file.path("tests", "testthat", "upstream")
upstream_tests <- setdiff(
  list.files(file.path(upstream, "tests", "testthat"), pattern = "^test-.*[.]R$"), "test-parity.R"
)
render_test <- function(file) {
  text <- read_text(file.path(upstream, "tests", "testthat", file))
  for (pair in list(c("mantra:::", "mantralite:::"), c("mantra::", "mantralite::"),
    c("library(mantra)", "library(mantralite)"),
    c('packageVersion("mantra")', 'packageVersion("mantralite")'),
    # Left as they are, these test the native package where it is installed and fail where it is not.
    c('asNamespace("mantra")', 'asNamespace("mantralite")'),
    c('Rd_db("mantra")', 'Rd_db("mantralite")'),
    c('"mantra-r"', '"mantralite"'))) {
    text <- gsub(pair[[1]], pair[[2]], text, fixed = TRUE)
  }
  paste0(header(file.path("tests", "testthat", file)), text)
}
stale <- setdiff(list.files(tests_dir, pattern = "^test-.*[.]R$"), upstream_tests)
if (check) {
  for (file in upstream_tests) {
    path <- file.path(tests_dir, file)
    if (!file.exists(path) || !identical(read_text(path), render_test(file))) failed <- c(failed, path)
  }
  failed <- c(failed, file.path(tests_dir, stale)[length(stale) > 0L])
} else {
  dir.create(tests_dir, showWarnings = FALSE)
  unlink(file.path(tests_dir, stale))
  for (file in upstream_tests) writeLines(render_test(file), file.path(tests_dir, file), sep = "")
  cat("wrote", length(upstream_tests), "test files in", tests_dir, "\n")
}

if (file.exists(cli)) {
  printed <- paste(system2(cli, "commands", stdout = TRUE), collapse = "\n")
  live <- c(without_omitted(printed), only_omitted(printed))
  # The version and the build say which binary printed it, not what it takes.
  unbuilt <- function(text) {
    catalog <- jsonlite::fromJSON(text, simplifyVector = FALSE)
    catalog[setdiff(names(catalog), c("version", "build"))]
  }
  for (index in seq_along(snapshots)) {
    snapshot <- snapshots[[index]]
    if (check) {
      current <- if (file.exists(snapshot)) {
        paste(readLines(xzfile(snapshot), warn = FALSE), collapse = "\n")
      } else {
        ""
      }
      if (!nzchar(current) || !identical(unbuilt(current), unbuilt(live[[index]]))) {
        failed <- c(failed, snapshot)
      }
    } else {
      connection <- xzfile(snapshot, "wb", compression = 9)
      writeLines(live[[index]], connection, useBytes = TRUE)
      close(connection)
      cat("wrote", snapshot, "\n")
    }
  }
} else {
  cat("sync-upstream: no mantra executable at", cli, "(set MANTRA_CLI); catalog not compared\n")
}

git_head <- function(dir) {
  out <- suppressWarnings(system2("git", c("-C", dir, "rev-parse", "HEAD"), stdout = TRUE, stderr = FALSE))
  if (length(out)) out[[1]] else NA_character_
}

if (check) {
  if (length(failed)) {
    cat("out of step with mantra-r or the CLI:\n", paste0("  ", failed, "\n"), sep = "")
    cat("run `just sync` (and regenerate), or revert the local edit\n")
    quit(status = 1)
  }
  cat("synced sources and catalog snapshot are current\n")
} else {
  catalog <- jsonlite::fromJSON(
    paste(readLines(xzfile(snapshots[[1]]), warn = FALSE), collapse = "\n"), simplifyVector = FALSE
  )
  writeLines(c(
    sprintf("mantra-r: %s", git_head(upstream)),
    sprintf("mantra: %s", catalog$build$commit),
    sprintf("mantra-tree: %s", catalog$build$tree),
    sprintf("cli-version: %s", catalog$version),
    sprintf("catalog-schema: %s", catalog$schema_version),
    sprintf("catalog-surface: %s", catalog$surface),
    sprintf("catalog-commands: %d", length(catalog$commands))
  ), file.path("tools", "UPSTREAM"))
  cat("wrote tools/UPSTREAM\n")
}
