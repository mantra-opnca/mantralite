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

# The package's tests against the installed executable.
test: install
    Rscript -e 'testthat::test_local(stop_on_failure = TRUE)'

# MANTRA's R/CLI parity matrix with mantralite as the R side: every report, written file and
# bundle manifest equal to the binary's.
parity-live: install
    MANTRALITE_PARITY=1 Rscript -e 'testthat::test_local(filter = "parity", stop_on_failure = TRUE)'

build:
    rm -rf build && mkdir -p build
    cd build && R CMD build ..

# R CMD check --as-cran, with the executable and then with none to be found.
check: build
    cd build && R CMD check --as-cran mantralite_*.tar.gz
    cd build && env -u MANTRA_CLI -u MANTRA_ROOT PATH="/usr/local/bin:/usr/bin:/bin:/opt/homebrew/bin" R CMD check --as-cran -o nocli mantralite_*.tar.gz

# The source tarball: under 5 MB and no executable in it.
size: build
    Rscript tools/check-tarball.R build

gate: parity-static test parity-live check size
