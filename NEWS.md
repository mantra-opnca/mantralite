# mantralite (development version)

* New functions write a data-binding profile from the columns of a CSV file or a data frame.
  `mantra_binding()` starts one, the `binding_*()` functions declare columns, codes, units,
  covariates, doses and results, `binding_check()` and `binding_preview()` show what MANTRA makes of
  the data, and `binding_write()` writes the profile that `mantra_bind_data()` reads.
  `binding_dictionary()` and `binding_suggest()` describe a table and suggest mappings (#29).
* `mantra_adppk()` and the `adppk_*()` functions write an ADPPK import request in the same way (#29).
* **Add data** in the application has a form for each part of a binding profile or an ADPPK request, with
  the codes of each column and their counts. It previews the records, downloads the profile and copies
  the R code that makes it, before anything is added to the project (#29).
* New functions build a figure from a data frame or a CSV file, and change the layers of a figure that a
  `mantra_plot_*()` function made. `mantra_figure()` starts one. `figure_points()`, `figure_line()`,
  `figure_ribbon()` and others add layers, and `figure_duplicate()`, `figure_update()`, `figure_move()`
  and `figure_remove()` change them. `figure_check()` explains problems by layer and table,
  `figure_spec()` gives the specification that MANTRA draws, `figure_code()` writes the R code, and
  `figure_reapply()` repeats the edits on the figure of another fit (#32).
* The **Figures** tab of the application has a figure editor. **Edit a copy** changes the layers of a project's
  figure, and **New figure** draws a CSV file. It shows MANTRA's drawing after each change, copies the R code,
  downloads the specification, SVG and PNG, and saves the figure in the workspace. The project is not changed (#32).
* The **Figures** tab of the application lists figures in the order of their plotset, not by their ids.
* In **Add data**, the suggested name of the data follows the file when another file is chosen.
* `mantra_app()` no longer chooses a port that another program is using on this computer.
* The plots in the application's view of one result change colours when the computer switches between light
  and dark while the page is open. Their titles and labels could become unreadable.
* New functions for models as text. `mantra_dsl()` makes the source of a `.mantra` document from
  strings, files and shared parts. `mantra_dsl_check()`, `mantra_dsl_build()` and `mantra_dsl_fit()`
  check, build and fit it, and `mantra_dsl_export()` and `mantra_dsl_restore()` go back from a model
  or a run to text. `mantra_dsl_engine()` adds a `mantra` chunk to R Markdown and Quarto (#30).
* `dsl_parameters()`, `dsl_variability()` and `dsl_individual()` write parts of a model from a data
  frame, a covariance matrix and R expressions (#30).
* Updated to the commands of MANTRA 0.1.0. New function: `mantra_project_add_build()`.
  `mantra_simulate()` has the argument `experiment`, and `mantra_project_record_attempt()` has
  `revision`.
* On Windows, a `progress` function no longer receives blank lines or a carriage return at the end of a line.
* `mantra_download()` and `mantra_cli_info()` say why an executable does not run on this computer, such as a
  Linux system whose C library is too old for it.
* `mantra_download()` checks the signature of a release's manifest with MANTRA's public key.
* The help leads with what each function does, and says that commands run the installed executable.
* `mantra_download()` downloads the MANTRA executable of a release, checks its SHA-256 against the
  release's manifest, and installs it where mantralite looks after the `PATH`. Nothing is downloaded
  unless it is called.
* Parameter tables and the app use declared effects and likelihood fields for symbols
  and shrinkage. Older standalone reports keep their literal names where the model is
  needed. Supply it with `mantra_parameters(report, model = fit$model)` or open the
  report and model together in `mantra_app()`.
* The application's posterior traces name each coordinate by the parameter or random effect it
  moves, read from `mantra model coordinates`, and draw a prior's hyperparameters by name. MANTRA
  no longer takes the sampler's labels, so no trace could be drawn.
* `mantra_run("ui")` is refused, as in the native package, rather than starting the terminal
  application inside R.
* New functions: `mantra_model_coordinates()` lists what a fit would estimate, and
  `mantra_update_check()` asks whether a newer MANTRA release exists.

* New functions: `mantra_geometric_residuals()` computes the shortest-distance residuals of one
  endpoint, and `mantra_model_add_iov_lumped()` adds lumped occasion effects on an individual
  parameter.
* `mantra_fit()` and `mantra_fit_pipeline()` have the argument `ode_solver`, and `mantra_qsp_fit()`
  has `no_uncertainty`.
* On Windows, the application's tasks (drawing a plotset, choosing a dose, drawing a virtual
  population) no longer end without a result.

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
* The interface includes model averaging (`mantra_average_models()`), PBPK models
  (`mantra_pbpk_compile()` and five others), Model Master File evidence (`mantra_mmf_check()`,
  `mantra_mmf_build()`, `mantra_mmf_verify()`), the posterior and the Pareto archive of a QSP
  calibration (`mantra_qsp_posterior()`, `mantra_qsp_pareto()`), model sources with Lua modules
  (`mantra_model_expand()`), and figures of posterior draws and of multi-objective decisions
  (`mantra_plot_posterior_trace()`, `mantra_plot_decision()`).
* `entry_law` declares whose random effects subjects with a delayed entry have, and
  `mantra_simulate(follow_up_ends_at = )` names the endpoint whose event ends follow-up. The
  application's form for a run has both for the event-time models they apply to.
* `mantra_plot_simulation()` and `mantra_plot_envelope()` draw predictions with
  `values = "predictions"`, and `mantra_plot_vpc(percentiles = TRUE)` draws each subject's percentile
  in the comparison of a derived-metric check.
* `mantra_fit(allow_fewer_subjects_than_omega_coordinates = TRUE)` fits a model with fewer subjects
  than the random-effect covariance has free coordinates, which MANTRA otherwise refuses.
* The commands that write a bundle take `model_source`, the source a model was expanded from.
* The application draws the traces of a posterior sample, one figure for each coordinate chosen.
* Vignettes describe a first fit, parameter tables and launching the application. The help pages of
  the main commands have examples. A synthetic oral study and a script that builds a project from it
  are in `extdata/study`.
* A run bundle names `mantralite`, its version and the R call as its frontend.
* A command's status, warnings and error message come from the outcome record MANTRA writes, and
  compatibility from the build's command surface, which `mantra_cli_info()` shows with its commit.
