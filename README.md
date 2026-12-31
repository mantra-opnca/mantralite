# mantralite <img src="man/figures/logo.png" align="right" height="139" alt="" />

> [!WARNING]
> **This package is under development.** mantralite runs the MANTRA command line, which has no public
> release yet. Until MANTRA is released, the functions that run a command cannot be used. Reports that were
> already saved can be read and formatted. The interface may change.

<!-- badges: start -->
[![R-CMD-check](https://github.com/mantra-opnca/mantralite/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/mantra-opnca/mantralite/actions/workflows/R-CMD-check.yaml)
[![pkgdown](https://github.com/mantra-opnca/mantralite/actions/workflows/pkgdown.yaml/badge.svg)](https://lite.mantra.tools/)
[![Codecov test coverage](https://codecov.io/gh/mantra-opnca/mantralite/graph/badge.svg)](https://app.codecov.io/gh/mantra-opnca/mantralite)
<!-- badges: end -->

An R interface to the separately installed MANTRA command line. Each `mantra` subcommand has an
R function whose arguments are its flags and whose result is the report the command line
writes. The package is plain R: it compiles nothing and does not install MANTRA.

## Installation

mantralite requires the `mantra` executable, which is a separate program. Without it, saved reports can
be read and formatted, but models cannot be fitted or simulated.

1. Obtain the executable for your operating system. MANTRA has no public release yet, and the download
   address will be added here when there is one.
2. Install the R package.

   ```r
   # install.packages("remotes")
   remotes::install_github("mantra-opnca/mantralite")
   ```

3. Check that the executable is found. If the result is `FALSE`, see [The executable](#the-executable).

   ```r
   mantralite::mantra_cli_available()
   ```

## Example

```r
library(mantralite)
mantra_cli_info()

model  <- mantra_model(system.file("extdata", "simple.model.json", package = "mantralite"))
events <- system.file("extdata", "simple.events.json", package = "mantralite")

fit <- mantra_fit(model, events, bundle = file.path(tempdir(), "fit-1"))
uncertainty <- mantra_uncertainty(model, events, fit_result = fit, draws = 200)
mantra_verify_bundle(file.path(tempdir(), "fit-1"))

mantra_parameters(fit)   # a data frame
mantra_table(fit)        # a flextable
mantra_app(fit)          # a browser application
```

`vignette("mantralite")` introduces the package. The [website](https://lite.mantra.tools/)
has an illustrated walkthrough of the application and articles on data, models, diagnostics, simulation and
projects. GitHub Actions builds the website without the executable, so until MANTRA is released the articles
show the code without its output. `just site` builds the website in `docs/`, with the output if an executable is found.

## The same interface as the native package

`mantralite` has the functions, arguments, defaults, helpers and result classes of the native
`mantra` R package, which runs the same commands in process. A script changes
`library(mantra)` to `library(mantralite)` and nothing else. With both installed, call either by
its namespace (`mantralite::mantra_fit()`).

- **One function per subcommand**: `mantra_<command>`, dashes as underscores; a group's leaf is
  `mantra_project_init()`. An argument left `NULL` keeps the command line's default.
  `mantra_cli_help("fit")` prints the command line's own help.
- **Inputs**: a document argument takes a path or an R object. A MANTRA result is passed back as
  the exact JSON it was read from, a list is written as JSON, a `mantra_model` is its file, and
  the `source` of `mantra_bind_data()` may be a data frame.
- **Results**: a `mantra_result` list with attributes `json` (the report's exact text), `argv`
  (the equivalent command-line arguments) and, when a bundle was written, `bundle`.
- **Warnings and errors**: the command line's warnings are R warnings and its errors are
  `mantra_error` conditions.
- **Status**: `mantra_progress()` and `options(mantra.progress = )`, drawn with cli.

What mantralite adds: `mantra_cli_info()` and `mantra_cli_available()`, `mantra_parameters()`
and `mantra_table()`, and `mantra_app()`.

## The executable

Found when a command first runs, in this order:

1. `options(mantralite.executable = "/path/to/mantra")`
2. the environment variable `MANTRA_CLI`
3. `mantra` (`mantra.exe` on Windows) on the `PATH`

A setting that names a missing file is an error; nothing else is tried. An IDE started from the
desktop may have another `PATH` than a terminal: set the option in `.Rprofile` or the variable
in `.Renviron`. The executable is run once as `mantra commands` to read its version and command
catalog, and the answer is kept until the file changes. An executable whose commands differ from
the ones this package was generated from is used, with one warning naming the differences.

### Differences from running in process

- A run bundle's `frontend` entry names `mantralite`, its version and the R call; the native
  package's names `mantra-r`. The recorded arguments begin with the executable's path.
- A command's status, warnings and error message are read from the outcome record the executable
  writes (`MANTRA_OUTCOME`), never from what it prints on stderr.
- `mantra_cli_info()` names the build found. A build whose commands and arguments are not the ones
  this package was generated from is used, and the commands that differ are named once per session.
- `mantra_solver(device = "cuda")` is passed to the executable, which computes on the device or
  says why it cannot. The result's `device` attribute, also printed, says how much the device
  computed. The native package has no device back end and always refuses it.

Differences in behaviour are declared in `tools/check-parity.R` (`lite_behaviours`), each held by a
test in `tests/testthat/test-disparities.R`.

## Development

`R/invoke.R`, `R/document.R`, `R/model_map.R`, `R/progress.R` and `R/virtual_population.R` are copies
of mantra-r's files and `R/commands.R` is generated from the command catalog. Do not edit them here.

```sh
git config core.hooksPath .githooks   # once per clone
just sync            # copy from mantra-r, refresh the catalog snapshot, regenerate
just parity-static   # copies current, commands current, interface equal to mantra-r's
just test            # the package's tests
just parity-live     # MANTRA's R/CLI parity matrix with mantralite as the R side
just check           # R CMD check --as-cran, with the executable and with none
just site            # the pkgdown site, into docs/; `just site-preview` serves it
just site-public     # the same without the executable, as GitHub Actions deploys it for now
just screenshots     # the application's screenshots; names take only those, to look at
just answers         # record what MANTRA answers the tests, which GitHub Actions replays
just gate            # all the checks
```

`MANTRA_R`, `MANTRA_ROOT` and `MANTRA_CLI` name the mantra-r checkout, the MANTRA checkout and
the executable (defaults under `~/mantra`). The pre-commit hook runs `just parity-static`
and, when a commit changes the application, takes its screenshots again and adds them to the commit
(`MANTRALITE_SKIP_SCREENSHOTS=1` skips that). It needs Node and, once,
`npm ci && npx playwright install chromium` in `tests/e2e`. The pre-push hook runs `just gate`. `.claude/settings.json` runs the static gate after Claude Code
edits the interface and before it ends a turn.

GitHub Actions checks each pull request and each push to `main`, without the executable. The jobs that need
MANTRA are written and commented out in `.github/workflows/mantra.yaml` until there is a release.

### Releases

`VERSION` contains the version to release. To make a release, add the changes to `NEWS.md` under the heading
`# mantralite (development version)`, raise `VERSION`, and merge to `main`. `.github/workflows/release.yaml`
then updates `DESCRIPTION` and the heading in `NEWS.md`, checks the source package, and creates the tag and the
GitHub release. A push that does not raise `VERSION` releases nothing, and a published release is never
changed. Nothing is sent to CRAN.
