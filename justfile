# Local gates for mantralite. `just gate` is everything; the git hooks call these recipes.
#
#   MANTRA_R     the mantra-r checkout       (default ~/mantra/bindings/r)
#   MANTRA_ROOT  the MANTRA checkout         (default ~/mantra)
#   MANTRA_CLI   the mantra executable       (default $MANTRA_ROOT/target/release/mantra)

export MANTRA_R := env_var_or_default("MANTRA_R", env_var("HOME") / "mantra/bindings/r")
export MANTRA_ROOT := env_var_or_default("MANTRA_ROOT", env_var("HOME") / "mantra")
export MANTRA_CLI := env_var_or_default("MANTRA_CLI", env_var("HOME") / "mantra/target/release/mantra")

default: parity-static

# Copy the shared R sources from mantra-r, refresh the catalog snapshot, regenerate.
sync:
    Rscript tools/sync-upstream.R
    Rscript tools/generate-commands.R
    Rscript -e 'roxygen2::roxygenise()'

# Regenerate man/ and NAMESPACE.
document:
    Rscript -e 'roxygen2::roxygenise()'

# Seconds, runs no command: copies current, commands.R current, interface equal to mantra-r's.
parity-static:
    Rscript tools/sync-upstream.R --check
    Rscript tools/generate-commands.R --check
    Rscript tools/check-parity.R

install:
    @R CMD INSTALL --no-test-load . > /dev/null 2>&1 || R CMD INSTALL --no-test-load .

# The package's tests against the installed executable, then mantra-r's own.
test: install test-upstream
    Rscript -e 'testthat::test_local(stop_on_failure = TRUE)'

# mantra-r's tests with mantralite in the native package's place (copied by `just sync`). They
# need MANTRA's fixtures (MANTRA_ROOT) and its executable (MANTRA_CLI).
test-upstream: install
    Rscript -e 'library(testthat); library(mantralite); test_dir("tests/testthat/upstream", package = "mantralite", load_package = "installed", stop_on_failure = TRUE)'

# MANTRA's R/CLI parity matrix with mantralite as the R side: every report, written file and
# bundle manifest equal to the binary's.
parity-live: install
    MANTRALITE_PARITY=1 Rscript -e 'testthat::test_local(filter = "parity", stop_on_failure = TRUE)'

# Records what the executable answers the tests, for the tests to replay where there is none
# (GitHub Actions). After `just sync`, and when a test asks MANTRA something new.
answers: install
    Rscript tools/record-answers.R

# The tests on the recorded answers, as they run in GitHub Actions.
answers-check: install
    Rscript tools/record-answers.R --check
    MANTRALITE_ANSWERS=replay MANTRA_CLI=/no/executable MANTRA_ROOT=/no/checkout Rscript -e 'testthat::test_local(stop_on_failure = TRUE)'

build:
    rm -rf _check && mkdir -p _check
    cd _check && R CMD build ..

# R CMD check --as-cran, with the executable and then with none to be found. The PDF manual
# is checked where pdflatex is installed.
check: build
    #!/usr/bin/env bash
    set -euo pipefail
    cd _check
    manual=""
    command -v pdflatex > /dev/null || { manual="--no-manual"; echo "check: no pdflatex, the PDF manual is not built"; }
    R CMD check --as-cran $manual mantralite_*.tar.gz
    mkdir -p nocli
    env -u MANTRA_CLI -u MANTRA_ROOT PATH="/usr/local/bin:/usr/bin:/bin:/opt/homebrew/bin" \
      R CMD check --as-cran $manual -o nocli mantralite_*.tar.gz

# The source tarball: under 5 MB and no executable in it.
size: build
    Rscript tools/check-tarball.R _check

# The pkgdown site, into docs/ (not committed). The articles run the executable if there is one, and
# the application's pictures are the committed ones (`just screenshots`).
site: document
    Rscript tools/build-site.R

# The site with no executable to be found: the articles show their code without its output.
site-public: document
    MANTRA_CLI=/no/executable Rscript tools/build-site.R

# Serves docs/ on this computer until interrupted.
site-preview port="8321":
    Rscript -e 'httpuv::runStaticServer("docs", port = {{port}}, browse = TRUE)'

# Every export is on the reference index and every article on the articles index. Builds nothing.
site-check:
    Rscript tools/build-site.R --check

# Retakes the application's screenshots, all of them or those named, about a minute for all.
# Named ones go to a temporary directory to look at; a full run replaces the committed set.
screenshots *names:
    Rscript tools/screenshots.R {{names}}

# Add data and the figure editor in a browser, and the R they copy run in sessions of their own; and the
# plots of a result in light and dark. Under a minute; needs what the screenshots need.
browser-test:
    Rscript tools/browser-test.R

# Are the committed screenshots those of this source? Seconds; takes none.
screenshots-check:
    Rscript tools/screenshots.R --check

gate: parity-static site-check screenshots-check test browser-test answers-check parity-live check size
