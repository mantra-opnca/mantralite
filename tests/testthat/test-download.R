# `mantra_download()` against releases made in a temporary directory and read over file://.

# A release with one executable, a text file that is never run: what it reports is replaced.
fake_release <- function(version = "9.1.0", sha256 = NULL, env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  directory <- file.path(root, "download", paste0("v", version))
  dir.create(directory, recursive = TRUE)
  platform <- mantralite:::release_platform()
  asset <- file.path(directory, mantralite:::release_asset(platform))
  writeLines("a stand-in for mantra", asset)
  manifest <- list(schema = 1L, version = version, assets = list(list(platform = platform,
    name = basename(asset), sha256 = if (is.null(sha256)) mantralite:::file_sha256(asset) else sha256)))
  writeLines(jsonlite::toJSON(manifest, auto_unbox = TRUE), file.path(directory, "manifest.json"))
  url <- paste0(if (.Platform$OS.type == "windows") "file:///" else "file://",
    normalizePath(root, winslash = "/"))
  latest <- file.path(root, "latest.json")
  writeLines(sprintf('{"tag_name": "v%s"}', version), latest)
  withr::local_options(mantralite.release_url = url,
    mantralite.latest_release_url = paste0(url, "/latest.json"), .local_envir = env)
  local_mocked_bindings(reported_version = function(path) paste("mantra", version),
    release_keys = function() character(), .env = env)
  list(directory = directory, version = version)
}

destination <- function(env = parent.frame()) {
  file.path(withr::local_tempdir(.local_envir = env), "bin", "mantra")
}

test_that("a release is installed once its checksum and version are confirmed", {
  release <- fake_release()
  path <- destination()
  expect_output(result <- mantra_download(path = path), "signature: not checked")
  expect_true(result$downloaded)
  expect_identical(result$version, release$version)
  expect_identical(readLines(path), "a stand-in for mantra")
  expect_identical(list.files(dirname(path), all.files = TRUE, no.. = TRUE), "mantra")
  expect_error(mantra_download(path = path), "overwrite", class = "mantra_download_error")
  expect_output(mantra_download(release$version, path = path, overwrite = TRUE), "installed")
})

test_that("a file with another checksum is not installed", {
  fake_release(sha256 = strrep("0", 64))
  path <- destination()
  expect_error(mantra_download("9.1.0", path = path), "SHA-256", class = "mantra_download_error")
  expect_false(file.exists(path))
})

test_that("a file that reports another version is not installed", {
  fake_release()
  local_mocked_bindings(reported_version = function(path) "mantra 9.0.0")
  path <- destination()
  expect_error(mantra_download("9.1.0", path = path), "does not report", class = "mantra_download_error")
  expect_false(file.exists(path))
})

test_that("a file that does not run here is not installed, and the system's reason is given", {
  ours <- mantralite:::reported_version
  fake_release()
  local_mocked_bindings(reported_version = ours)
  local_mocked_bindings(run = function(...) {
    list(status = 1L, stdout = "", timeout = FALSE, stderr = paste0(
      "mantra: /lib64/libm.so.6: version `GLIBC_2.35' not found (required by mantra)\n",
      "mantra: /lib64/libc.so.6: version `GLIBC_2.4' not found (required by mantra)\n"))
  }, .package = "processx")
  path <- destination()
  expect_error(mantra_download("9.1.0", path = path), "does not run on this computer: it needs version 2.35 or later",
    class = "mantra_download_error")
  expect_false(file.exists(path))
})

test_that("the reason a program did not run is the system's own", {
  problem <- mantralite:::start_problem
  expect_null(problem(list(status = 0L, stderr = "a note")))
  expect_identical(problem(simpleError("exec format error")), "exec format error")
  expect_identical(problem(list(status = -9L, stderr = "", timeout = TRUE)), "it did not answer in time")
  expect_identical(problem(list(status = 127L, stderr = "\nlibz.so.1: cannot open\nmore\n", timeout = FALSE)),
    "exit status 127: libz.so.1: cannot open")
  expect_identical(problem(list(status = 2L, stderr = "", timeout = FALSE)), "exit status 2")
  expect_identical(problem(list(status = 2L, stderr = NULL, timeout = FALSE)), "exit status 2")
})

test_that("with a public key, only a manifest it signed is accepted", {
  skip_if_not_installed("openssl")
  release <- fake_release()
  key <- openssl::ed25519_keygen()
  public <- withr::local_tempfile(fileext = ".pem")
  openssl::write_pem(as.list(key)$pubkey, public)
  local_mocked_bindings(release_keys = function() public)
  manifest <- file.path(release$directory, "manifest.json")
  sign <- function(with) {
    signature <- openssl::signature_create(readBin(manifest, "raw", file.size(manifest)), hash = NULL, key = with)
    writeBin(as.raw(signature), paste0(manifest, ".sig"))
  }
  path <- destination()
  sign(openssl::ed25519_keygen())
  expect_error(mantra_download("9.1.0", path = path), "not signed", class = "mantra_download_error")
  expect_false(file.exists(path))
  sign(key)
  expect_output(result <- mantra_download("9.1.0", path = path), "signature: verified")
  expect_identical(result$signature, "verified")
})

test_that("an old, malformed or missing version is refused", {
  fake_release()
  path <- destination()
  expect_error(mantra_download("0.0.9", path = path), "older", class = "mantra_download_error")
  expect_error(mantra_download("../x", path = path), "exact version", class = "mantra_download_error")
  expect_error(mantra_download("9.9.9", path = path), "could not download", class = "mantra_download_error")
  expect_false(file.exists(path))
})

test_that("a release whose records are not those of the version is refused", {
  release <- fake_release()
  path <- destination()
  manifest <- file.path(release$directory, "manifest.json")
  held <- jsonlite::fromJSON(manifest, simplifyVector = FALSE)
  write <- function(version = held$version, assets = held$assets) {
    writeLines(jsonlite::toJSON(list(schema = 1L, version = version, assets = assets), auto_unbox = TRUE), manifest)
  }
  write(version = "9.0.0")
  expect_error(mantra_download("9.1.0", path = path), "not that of MANTRA 9.1.0", class = "mantra_download_error")
  write(assets = list(list(platform = "plan9-x64", name = "mantra-plan9-x64", sha256 = strrep("0", 64))))
  expect_error(mantra_download("9.1.0", path = path), "publishes no usable executable", class = "mantra_download_error")
  writeLines("not JSON", manifest)
  expect_error(mantra_download("9.1.0", path = path), "not that of MANTRA", class = "mantra_download_error")
  writeLines("{}", file.path(dirname(dirname(release$directory)), "latest.json"))
  expect_error(mantra_download(path = path), "names no version", class = "mantra_download_error")
  expect_false(file.exists(path))
})

test_that("the version is read from the program, and the key is a part of the package", {
  program <- stand_in_executable(withr::local_tempdir(), "cat('mantra 9.1.0\\n')")
  expect_identical(mantralite:::reported_version(program), "mantra 9.1.0")
  keys <- mantralite:::release_keys()
  expect_length(keys, 1L)
  expect_match(readLines(keys)[1], "BEGIN PUBLIC KEY")
})

test_that("a transfer that runs out of time says where to get the file", {
  local_mocked_bindings(fetch_file = function(url, destination, timeout) {
    stop(structure(class = c("mantra_download_timeout", "error", "condition"),
      list(message = "timed out", call = NULL)))
  })
  expect_output(result <- mantra_download("9.1.0", path = destination()), "was not downloaded")
  expect_false(result$downloaded)
  expect_match(result$url, "releases/download/v9.1.0/mantra-", fixed = TRUE)
})

test_that("each platform has the publisher's file name", {
  name <- function(sysname, arch) mantralite:::release_asset(mantralite:::release_platform(sysname, arch))
  expect_identical(name("Darwin", "aarch64"), "mantra-darwin-arm64")
  expect_identical(name("Linux", "x86_64"), "mantra-linux-x64")
  expect_identical(name("Windows", "x86_64"), "mantra-win32-x64.exe")
  expect_identical(name("Windows", "aarch64"), "mantra-win32-arm64.exe")
  expect_error(name("SunOS", "sparc"), class = "mantra_download_error")
})

test_that("a downloaded executable is found after the PATH", {
  withr::local_envvar(MANTRA_CLI = "", PATH = withr::local_tempdir(), R_USER_DATA_DIR = withr::local_tempdir())
  withr::local_options(mantralite.executable = NULL)
  expect_error(mantralite:::resolve_executable(), "mantra_download", class = "mantra_cli_missing")
  path <- mantralite:::download_destination()
  dir.create(dirname(path), recursive = TRUE)
  file.create(path)
  expect_identical(mantralite:::resolve_executable()$source, "mantra_download()")
})
