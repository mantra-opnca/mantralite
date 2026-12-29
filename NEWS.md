# mantralite 0.1.0

* First version. The interface of the native `mantra` R package (one function per `mantra`
  subcommand, the document and model helpers, live status, the result classes), run against a
  separately installed MANTRA command line.
* `mantra_cli_info()` and `mantra_cli_available()` report the executable and whether it can be
  used.
* `mantra_parameters()` reads the parameter estimates of a fit, uncertainty or SIR result as a
  data frame, and `mantra_table()` formats a result with 'flextable'.
* `mantra_table(symbols = TRUE)` writes variances and residual errors by their usual symbols, chosen
  from the model and not from the parameters' names; `mantra_parameters(model = )` gives an
  uncertainty report its model. The application has a switch for them. Between-occasion variances are
  under headings of their own, and the application no longer leaves them out.
* `mantra_app()` opens a browser application for a directory of MANTRA projects, and for a model,
  a fit and a run bundle.
    * A project is one tree: a run is listed under its model or under the run it read, a fit's kept
      estimates under that fit, and a changed model under the model it was made from, with what
      changed. Revisions of the same bytes are one model.
    * An imported model can be given the parent a person says it had, recorded as asserted.
    * A change to a model is a form over MANTRA's operations, checked against the model.
    * A plotset is recorded once and drawn on any run. A change to one run's figures leaves the
      others.
    * A virtual population is drawn by MANTRA from a request and added to the project as data.
    * Projects are found by `mantra project find`, so listing them needs the executable.
* `mantra_solver(device = "cuda")` asks the executable to compute on a CUDA device. Only the
  executable refuses it; the native package, built without a device back end, always does. The
  result's `device` attribute says how many items the device computed, and why any were not.
* Vignettes describe a first fit, parameter tables and launching the application. The help pages of
  the main commands have examples. A synthetic oral study and a script that builds a project from it
  are in `extdata/study`.
* A run bundle names `mantralite`, its version and the R call as its frontend.
* A command's status, warnings and error message come from the outcome record MANTRA writes, and
  compatibility from the build's command surface, which `mantra_cli_info()` shows with its commit.
