#' mantralite: run MANTRA analyses from R through the installed command line
#'
#' Each `mantra_*` command function runs one subcommand of the installed `mantra` executable and
#' returns the report. The functions, their arguments and
#' their results are those of the native `mantra` R package, which runs the same commands in
#' process; a script written for one runs with the other.
#'
#' MANTRA is a research tool and has not been validated for clinical, diagnostic, or regulatory use.
#'
#' The executable is found when a command first runs: `options(mantralite.executable = )`,
#' then the environment variable `MANTRA_CLI`, then `mantra` on the `PATH`, then where
#' [mantra_download()] installs it. See [mantra_cli_info()].
#'
#' @keywords internal
"_PACKAGE"
