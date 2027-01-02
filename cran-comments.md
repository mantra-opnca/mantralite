## Submission

This is a new submission. Not yet submitted: the notes below are kept current for when it is.

## The external executable

mantralite is an interface to the MANTRA command line, a separately installed program, declared
in `SystemRequirements`. The package contains no compiled code and no executable. It downloads one
only when the user calls `mantra_download()`. It follows 'Writing R Extensions' on external commands:

* The executable is looked for only when a command function is called, never when the package is
  installed or loaded. Its absence is a classed error that says how to name it.
* `R CMD check` passes without the executable. Examples and tests that run a command are guarded
  by `mantra_cli_available()`. Reading results, the S3 methods, the parameter tables, the
  argument checks and the transport's handling of exit statuses are exercised from files shipped
  in `inst/extdata` and a stand-in script written to the session's temporary directory.
* Examples write only under `tempdir()` and start no more than one process.

Packages on CRAN with the same arrangement: 'beastier' (BEAST2), 'R2OpenBUGS' (OpenBUGS) and
'rcdo' (CDO).

## Checks

* Local macOS (aarch64), R 4.6.1: `R CMD check --as-cran`, once with the executable and once
  with none on the `PATH` and `MANTRA_CLI` unset. Both: 0 errors, 0 warnings, 2 notes.
* One note is "New submission".
* The other names the assignment `assign(name, source, envir = knitr::knit_global())`. It is in the
  'knitr' chunk engine that a document sets with `mantra_dsl_engine()`. The engine gives the value of a
  chunk to the later chunks of the document, as the 'sql' engine of 'knitr' does with the same call.
  Nothing else in the package assigns there.
* GitHub Actions, with the executable: the tests on Linux, macOS and Windows (`mantra.yaml`).
* GitHub Actions, without the executable: Linux, macOS and Windows with R release, Linux with R devel
  and the previous R release (`R-CMD-check.yaml`), and `--as-cran` with the PDF manual on R devel
  (`cran-check.yaml`), where a note that is not in `.github/cran-expected-notes.txt` is a failure.
* The PDF manual has not been built locally (no pdflatex on this machine).
