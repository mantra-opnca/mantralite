# mantralite 0.1.0

* First version. The interface of the native `mantra` R package (one function per `mantra`
  subcommand, the document and model helpers, live status, the result classes), run against a
  separately installed MANTRA command line.
* `mantra_cli_info()` and `mantra_cli_available()` report the executable and whether it can be
  used.
* `mantra_parameters()` reads the parameter estimates of a fit, uncertainty or SIR result as a
  data frame, and `mantra_table()` formats a result with 'flextable'.
* `mantra_app()` opens a browser application for reading a model, a fit and a run bundle.
* A run bundle names `mantralite`, its version and the R call as its frontend.
* A command's status, warnings and error message come from the outcome record MANTRA writes, and
  compatibility from the build's command surface, which `mantra_cli_info()` shows with its commit.
