#' mantralite: run MANTRA analyses from R through the installed command line
#'
#' Every `mantra_*` command function builds the arguments of one `mantra` subcommand, runs the
#' installed executable and returns the report it wrote. The functions, their arguments and
#' their results are those of the native `mantra` R package, which runs the same commands in
#' process; a script written for one runs with the other.
#'
#' The executable is found when a command first runs: `options(mantralite.executable = )`,
#' then the environment variable `MANTRA_CLI`, then `mantra` on the `PATH`. See
#' [mantra_cli_info()].
#'
#' @keywords internal
"_PACKAGE"
