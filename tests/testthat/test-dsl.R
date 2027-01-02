# Model text without MANTRA: nothing in this file runs a command.
local_mocked_bindings(rust_run = function(...) stop("MANTRA was run"))
omega <- matrix(c(0.09, 0.01, 0, 0.01, 0.04, 0, 0, 0, 0.16), 3,
  dimnames = list(NULL, c("ETA_CL", "ETA_V", "ETA_KA")))

test_that("a file is kept byte for byte", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "a model.mantra")
  bytes <- charToRaw(enc2utf8("# caf\u00e9\r\n\r\nModel x  \n\tCL = 5 # note\n\n\n"))
  writeBin(bytes, path)
  source <- mantra_dsl(file = path)
  expect_identical(charToRaw(as.character(source)), bytes)
  expect_identical(source$directory, normalizePath(dir, winslash = "/"))
  again <- file.path(dir, "b.mantra")
  written <- mantra_dsl_write(source, again)
  expect_identical(readBin(again, "raw", 1000L), bytes)
  expect_identical(written$origin, normalizePath(again, winslash = "/"))
  expect_error(mantra_dsl_write(source, again), "overwrite = TRUE")
  expect_error(mantra_dsl_write(source, file.path(dir, "no", "b.mantra")), "no directory")
  expect_output(print(source), "6 lines, from .*a model.mantra")
  expect_error(mantra_dsl(file = file.path(dir, "none")), "no file")
  expect_error(mantra_dsl("x", file = path), "not both")
  writeBin(as.raw(c(0xff, 0xfe, 0x41)), again)
  expect_error(mantra_dsl(file = again), "not UTF-8")
})

test_that("parts are joined in order, and a line is found in its part", {
  structural <- mantra_dsl("\nStructural parameters\n    CL = 5 [L/h] positive\n")
  helper <- function() mantra_dsl("Inputs\n  W = covariate(WT) [kg]")
  whole <- mantra_dsl("Model x", structural, more = "A\nB", helper(), mantra_dsl("p", q = "q"))
  expect_identical(as.character(whole), paste0("Model x\n\nStructural parameters\n    CL = 5 [L/h] positive\n\nA\nB\n\n",
    "Inputs\n  W = covariate(WT) [kg]\n\np\n\nq\n"))
  expect_identical(whole$fragments$name, c("part 1", "structural", "more", "helper()", "part 5/part 1", "part 5/q"))
  lines <- mantralite:::text_lines(whole$text)
  for (index in seq_len(nrow(whole$fragments))) {
    at <- mantralite:::locate_line(whole, whole$fragments$line[[index]])
    expect_identical(at, list(fragment = whole$fragments$name[[index]], line = 1L), ignore_attr = TRUE)
  }
  expect_identical(lines[whole$fragments$line], c("Model x", "Structural parameters", "A", "Inputs", "p", "q"))
  expect_null(mantralite:::locate_line(structural, 1L))
  expect_error(mantra_dsl(), "give the text")
  expect_error(mantra_dsl("a", 1), "part 2 is not model text")
  expect_error(mantra_dsl(NA_character_), "cannot be missing")
})

test_that("the directory of relative paths is never a guess", {
  one <- withr::local_tempdir()
  two <- withr::local_tempdir()
  writeLines("Model a", file.path(one, "a.mantra"))
  writeLines("Model b", file.path(two, "b.mantra"))
  a <- mantra_dsl(file = file.path(one, "a.mantra"))
  b <- mantra_dsl(file = file.path(two, "b.mantra"))
  expect_identical(mantra_dsl("x")$directory, getwd())
  expect_identical(mantra_dsl("x", a)$directory, a$directory)
  expect_error(mantra_dsl(a, b), "different directories")
  expect_identical(mantra_dsl(a, b, directory = two)$directory, b$directory)
  expect_error(mantra_dsl("x", directory = file.path(one, "none")), "no directory")
  # A file is given to MANTRA as itself only while it has this text.
  expect_identical(mantralite:::source_file(a), a$origin)
  writeLines("Model changed", a$origin)
  expect_null(mantralite:::source_file(a))
  expect_null(mantralite:::source_file(mantra_dsl("x")))
})

test_that("text is edited into a new value", {
  before <- mantra_dsl("Model x", "Inputs")
  after <- edit(before, editor = function(path) writeLines("Model y", path))
  expect_identical(as.character(after), "Model y\n")
  expect_identical(nrow(after$fragments), 1L)
  expect_identical(edit(before, editor = function(path) NULL), before)
  # An editor that writes the line ends of Windows changes them only in text that had them.
  windows <- function(path) writeBin(charToRaw("Model y\r\nInputs\r\n"), path)
  expect_identical(as.character(edit(before, editor = windows)), "Model y\nInputs\n")
  expect_identical(as.character(edit(mantra_dsl("Model x\r\nInputs\r\n"), editor = windows)), "Model y\r\nInputs\r\n")
  expect_error(edit(before), "not interactive")
})

test_that("parameters are written from a data frame", {
  frame <- data.frame(name = c("CL", "my V"), value = c(1 / 3, 50), unit = c("L/h", "L"), domain = c("positive", "between 0 and 1e3"),
    comment = c(NA, "volume"))
  text <- mantralite:::text_lines(as.character(dsl_parameters(frame, heading = "Residual parameters")))
  expect_identical(text[[1]], "Residual parameters")
  expect_match(text[[2]], "^    CL     = 0.33333333333333331 \\[L/h\\] positive$")
  expect_match(text[[3]], "^    \"my V\" = 50 .*between 0 and 1e3  # volume$")
  bad <- function(column, value) { frame[[column]][[1]] <- value; frame }
  expect_error(dsl_parameters(bad("value", NA)), "the value of `CL` is not a finite number")
  expect_error(dsl_parameters(bad("unit", NA)), "`CL` has no unit")
  expect_error(dsl_parameters(bad("unit", "a]\nb")), "open bracket or a line break")
  expect_error(dsl_parameters(bad("domain", "positive\nX = 1")), "the domain of `CL`")
  expect_error(dsl_parameters(bad("name", "my V")), "`my V` is given twice")
  expect_error(dsl_parameters(bad("name", "a\"b")), "quote or a line break")
  expect_error(dsl_parameters(frame["name"]), "with the columns")
  expect_error(dsl_parameters(frame[0, ]), "no rows")
  expect_error(dsl_parameters(frame, heading = "a\nb"), "one line of text")
})

test_that("a block is written from a covariance matrix", {
  expect_identical(as.character(dsl_variability(omega, structure = list(c("ETA_CL", "ETA_V"), "ETA_KA"))), paste0(
    "Subject variability IIV\n    Structure = blocks (ETA_CL, ETA_V), (ETA_KA)\n    variance ETA_CL          = 0.09\n",
    "    variance ETA_V           = 0.04\n    variance ETA_KA          = 0.16\n    covariance ETA_CL, ETA_V = 0.01\n"))
  expect_match(as.character(dsl_variability(omega)), "covariance ETA_V, ETA_KA  = 0\n")
  one <- matrix(0.09, dimnames = list("KAPPA", "KAPPA"))
  expect_identical(as.character(dsl_variability(one, id = "IOG", level = "group SITE")),
    "Variability IOG\n    Level = group SITE\n    variance KAPPA = 0.09\n")
  expect_error(dsl_variability(omega, structure = "diagonal"), "fixes the covariance of `ETA_CL` and `ETA_V` at zero")
  expect_error(dsl_variability(omega, structure = list("ETA_CL")), "names each of")
  expect_error(dsl_variability(omega, structure = "full"), "is \"dense\"")
  expect_error(dsl_variability(omega[1:2, ]), "square matrix")
  expect_error(dsl_variability(unname(omega)), "name the columns")
  changed <- function(row, column, value) { omega[row, column] <- value; omega }
  expect_error(dsl_variability(changed(1, 2, 0.02)), "not symmetric")
  expect_error(dsl_variability(changed(1, 1, NA)), "missing or infinite")
  expect_error(dsl_variability(changed(3, 3, 0)), "variance of `ETA_KA` is not positive")
  both <- changed(1, 2, 0.5)
  both[2, 1] <- 0.5
  expect_error(dsl_variability(both), "not positive definite")
  named <- omega
  rownames(named) <- rev(colnames(omega))
  expect_error(dsl_variability(named), "different names")
  twice <- omega
  colnames(twice)[[2]] <- "ETA_CL"
  expect_error(dsl_variability(twice), "given twice")
})

test_that("expressions keep their grouping", {
  written <- function(...) {
    units <- stats::setNames(rep("1", ...length()), names(rlang::enexprs(...)))
    text <- mantralite:::text_lines(as.character(dsl_individual(..., units = units)))[-1]
    sub(" \\[1\\]$", "", sub("^ *[A-Za-z]+ += ", "", text))
  }
  expect_identical(written(A = CL * (WT / WT_REF)^0.75 * exp(ETA_CL), B = -2^x, C = a - (b - c), D = a^b^c, E = (-2)^x, F = -a * b),
    c("CL * (WT / WT_REF) ^ 0.75 * exp(ETA_CL)", "-(2 ^ x)", "a - (b - c)", "a ^ (b ^ c)", "(-(2)) ^ x", "-a * b"))
  # An expression put together in R has no parentheses of its own.
  sum <- quote(a + b)
  expect_identical(written(A = !!sum * c, B = c / !!quote(a * b), C = min(a, covariate(WT)), D = !!-2 * a),
    c("(a + b) * c", "c / (a * b)", "min(a, covariate(WT))", "-2 * a"))
  refused <- function(expr, what) expect_error(eval(substitute(dsl_individual(A = expr, units = c(A = "1")))), what)
  refused(ifelse(a, 1, 2), "`A`: `ifelse\\(\\)` cannot be written from R")
  refused(log(a, 2), "`log\\(\\)` with 2 arguments")
  refused(log(x = a), "given by name")
  refused(a %% b, "`%%\\(\\)`")
  refused("text", "cannot be written")
  refused(+a, "plus sign")
  refused(covariate("WT"), "anything but a name")
  refused(f$g(a), "cannot be written")
  expect_error(dsl_individual(A = a), "units")
  expect_error(dsl_individual(A = a, units = c(B = "1")), "no unit for `A`")
  expect_error(dsl_individual(A = a, units = c(A = "1", B = "1")), "`B`, which has no expression")
  expect_error(dsl_individual(A = a, units = c(A = NA)), "unit is missing")
  expect_error(dsl_individual(a, units = c(a = "1")), "name = expression")
})

test_that("a report shows model text and uses it without MANTRA", {
  skip_if_not_installed("knitr")
  local_mocked_bindings(mantra_cli_available = function() FALSE)
  shown <- knitr::knit_print(mantra_dsl("a\n````\nb"))
  expect_match(as.character(shown), "`````text\na\n````\nb\n`````", fixed = TRUE)
  before <- knitr::knit_engines$get()
  withr::defer(knitr::knit_engines$restore(before))
  expect_identical(mantra_dsl_engine(), "mantra")
  lines <- c("```{mantra, label=\"one-cmt\", check=TRUE}", "Model x", "  # a comment", "```", "```{mantra}", "Model unnamed", "```",
    "```{mantra, object=\"hidden\", echo=FALSE}", "Model hidden", "```", "```{mantra, label=\"off\", eval=FALSE}", "Model off", "```",
    "```{r}", "one_cmt$fragments$name", "as.character(hidden)", "exists(\"off\")", "```")
  out <- knitr::knit(text = lines, quiet = TRUE, envir = new.env())
  expect_match(out, "``` text\nModel x\n  # a comment\n```", fixed = TRUE)
  expect_match(out, "Not checked: the MANTRA command line is not available.", fixed = TRUE)
  expect_match(out, "Model unnamed", fixed = TRUE)
  expect_match(out, "\"Model hidden\\n\"", fixed = TRUE)
  expect_no_match(out, "``` text\nModel hidden", fixed = TRUE)
  expect_match(out, "[1] FALSE", fixed = TRUE)
  rm(list = intersect(c("one_cmt", "hidden"), ls(knitr::knit_global())), envir = knitr::knit_global())
})
