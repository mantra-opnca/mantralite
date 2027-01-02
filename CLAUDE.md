# mantralite

R package: the native `mantra` R package's interface (repo mantra-r, at `~/mantra/bindings/r`),
run against the installed `mantra` executable through processx. Specified in mantra-r issue #5.

- `R/invoke.R`, `R/document.R`, `R/model_map.R`, `R/progress.R`, `R/virtual_population.R` and
  `tools/generate-commands.R` are copies made by `tools/sync-upstream.R`; `R/commands.R` is
  generated. Never edit them here:
  change mantra-r, then `just sync`. A difference this package needs is a declared substitution
  in `tools/sync-upstream.R`.
- Hand-written here: `R/transport.R` (`rust_run()`, `rust_command_spec()` under the names the
  copied code calls), `R/executable.R`, `R/tables.R`, `R/app*.R`.
- Examples of generated or copied help pages are written in `R/examples.R` (`@name` and `@rdname`
  blocks), then `just document`.
- The site: `just site` (articles in `vignettes/` ship and must build without the executable; those in
  `vignettes/articles/` run it), `just site-preview`. A new export matches a selector in
  `_pkgdown.yml`; `just site-check` says when one does not. GitHub Actions builds and deploys it with
  the executable. `just site-public` shows it without one. A site built locally is never committed or
  pushed. In an article, a chunk that needs no executable has `eval = TRUE`.
- A test that needs MANTRA calls `skip_without_cli()`, `fixture_store()` or `mantra_file()`. With no
  executable it replays the answers in `tests/testthat/_answers/`. `just answers` records them: after
  `just sync`, and when a test or the package asks MANTRA something new. Never edit `_answers/` or
  `_mantra/` by hand. Test coverage stays above 90%.
- CI: `mantra.yaml` and `pkgdown.yaml` install the release that the repository variable `MANTRA_VERSION`
  names, with `mantra-opnca/mantra-actions/setup`. The other workflows have no executable.
- A release: entries under `# mantralite (development version)` in NEWS.md, raise `VERSION`, merge.
  `release.yaml` writes `Version:` and the heading; do not write them by hand. Merging a raised
  `VERSION` publishes, and a published release is never changed.
- Reader-facing prose follows `~/mantra-book/docs/editorial/writing.md`: descriptive headings, no
  slogans.
- Add data: a part of the guided form is a call of `R/binding*.R` (`app_bind_parts()` in `R/app-binding.R`). A
  new argument there is one more entry in that table. `just browser-test` drives the page and replays its R.
- The figure editor (`inst/www/figure.js`, `R/app-figure-editor.R`): the page holds a start and a list of edits `{do, values}`, and
  the server runs them with the `figure_*()` functions. A new edit, or a new argument of one, is an entry of `app_fig_actions()`.
  An edited figure is saved in `.mantralite/figures/` and never in a project. `tests/e2e/figure.js`, in `just browser-test`, drives it.
- A plot of the result page (`inst/www/result.js`) is a function that reads the page's colours each time it is drawn:
  they change with the computer's light or dark setting. `tests/e2e/result.js`, in `just browser-test`, checks it.
- The intended-use statement ("MANTRA is a research tool and has not been validated for clinical, diagnostic, or
  regulatory use.", worded as on mantra.tools) is written out in each place, and `git grep -n "not been validated"`
  lists them: `README.md` (introduction, and the limits list), `pkgdown/index.Rmd` (home page header),
  `vignettes/mantralite.Rmd`, `R/mantralite-package.R` (then `just document`), and the footers of the application,
  `inst/www/index.html` and `inst/www/result.html`. To change or remove it, do all of them. Its styles are the
  `.intended-use` rules in `pkgdown/extra.css`, `inst/www/style.css` and `inst/www/result.css`.
- App screenshots are scenarios in `tests/e2e/shots.js`. The pre-commit hook retakes them when the app
  changes; look at them, and keep the callout texts in `vignettes/articles/app-tour.Rmd` true.
- An export or S3 method mantra-r does not have goes on the list in `tools/check-parity.R`.
- A call that may answer differently from mantra-r (mantralite runs an executable that can have
  what the native package is built without, such as `device = "cuda"`) goes on `lite_behaviours`
  there, with a test in `tests/testthat/test-disparities.R`. Do not refuse here what the
  executable may accept.
- `just parity-static` after any change under `R/` or `tools/`; `just gate` before a push.
- `~/mantra` and mantra-r are not changed from here. A gap in the CLI is filed as
  an issue on `mantra-opnca/mantra`.
- The app is plumber2 with static JavaScript, as `~/opnca/bindings/r`. No Shiny.
- CRAN: nothing may need the executable at install, load or check; examples that run a command
  use `@examplesIf mantralite::mantra_cli_available()`.
