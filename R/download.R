# Fetching a released `mantra` executable, only when `mantra_download()` is called. The publisher's
# contract is mantra-actions' docs/releases.md: raw executables, `manifest.json` naming the SHA-256
# of each, and `manifest.json.sig`, a raw Ed25519 signature of the manifest's bytes.

release_url <- "https://github.com/mantra-opnca/mantra/releases"
latest_release_url <- "https://api.github.com/repos/mantra-opnca/mantra/releases/latest"
minimum_cli_version <- "0.1.0"

download_condition <- function(message) cli_condition("mantra_download_error", message)

# The publisher's public keys, as PEM files. A manifest that none of them signed is refused.
release_keys <- function() {
  list.files(system.file("release-keys", package = "mantralite"), pattern = "[.]pem$", full.names = TRUE)
}

release_platform <- function(sysname = Sys.info()[["sysname"]], arch = R.version$arch) {
  os <- switch(tolower(sysname), darwin = "darwin", linux = "linux", windows = "win32")
  cpu <- if (grepl("^(aarch64|arm64)", arch)) "arm64" else if (grepl("^(x86_64|x64|amd64)", arch)) "x64"
  if (is.null(os) || is.null(cpu)) {
    stop(download_condition(sprintf("MANTRA publishes no executable for %s on %s", sysname, arch)))
  }
  paste(os, cpu, sep = "-")
}

release_asset <- function(platform) {
  paste0("mantra-", platform, if (startsWith(platform, "win32")) ".exe" else "")
}

download_destination <- function() {
  file.path(tools::R_user_dir("mantralite", "data"), "bin", executable_name())
}

# One file. `timeout` is for the whole transfer, which `download.file` reads from the options.
fetch_file <- function(url, destination, timeout) {
  old <- options(timeout = max(1, ceiling(timeout)))
  on.exit(options(old), add = TRUE)
  messages <- character()
  status <- tryCatch(
    withCallingHandlers(
      utils::download.file(url, destination, mode = "wb", quiet = TRUE),
      warning = function(warning) {
        messages <<- c(messages, conditionMessage(warning))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(error) {
      messages <<- c(messages, conditionMessage(error))
      1L
    }
  )
  if (identical(as.integer(status), 0L)) return(invisible(destination))
  text <- paste(c(messages, "download failed"), collapse = "; ")
  class <- if (grepl("tim(e|ed) ?out", text, ignore.case = TRUE)) "mantra_download_timeout"
  stop(structure(class = c(class, class(download_condition(""))),
    list(message = sprintf("could not download %s: %s", url, text), call = NULL)))
}

latest_version <- function(timeout) {
  path <- tempfile("mantralite-release-")
  on.exit(unlink(path), add = TRUE)
  fetch_file(getOption("mantralite.latest_release_url", latest_release_url), path, timeout)
  tag <- tryCatch(jsonlite::fromJSON(path, simplifyVector = FALSE)$tag_name, error = function(error) NULL)
  if (!is.character(tag) || length(tag) != 1L) {
    stop(download_condition("the latest MANTRA release names no version"))
  }
  sub("^v", "", tag)
}

check_version <- function(version) {
  if (!is.character(version) || length(version) != 1L ||
    !grepl("^v?[0-9]+[.][0-9]+[.][0-9]+(-[A-Za-z0-9.-]+)?$", version)) {
    stop(download_condition("`version` is \"latest\" or an exact version such as \"0.1.0\""))
  }
  version <- sub("^v", "", version)
  # `package_version()` is the package's own helper here (R/invoke.R).
  if (utils::compareVersion(sub("-.*$", "", version), minimum_cli_version) < 0L) {
    stop(download_condition(sprintf(
      "MANTRA %s is older than %s, the oldest this mantralite drives", version, minimum_cli_version
    )))
  }
  version
}

need_openssl <- function(what) {
  if (!requireNamespace("openssl", quietly = TRUE)) {
    stop(download_condition(sprintf("%s needs the package 'openssl': install.packages(\"openssl\")", what)))
  }
}

file_sha256 <- function(path) {
  # In base R from 4.5.
  sha256sum <- get0("sha256sum", envir = asNamespace("tools"), inherits = FALSE)
  if (!is.null(sha256sum)) return(unname(sha256sum(path)))
  need_openssl("Checking a download before R 4.5")
  paste(format(unclass(openssl::sha256(file(path))), width = 2L), collapse = "")
}

verify_signature <- function(manifest, signature, keys) {
  need_openssl("Checking the signature of a release")
  bytes <- function(path) readBin(path, "raw", file.size(path))
  signed <- vapply(keys, function(key) {
    isTRUE(tryCatch(
      openssl::signature_verify(bytes(manifest), bytes(signature), hash = NULL,
        pubkey = openssl::read_pubkey(key)),
      error = function(error) FALSE
    ))
  }, TRUE)
  if (!any(signed)) stop(download_condition("the release manifest is not signed by MANTRA's key"))
}

# The one entry of the manifest for this platform.
manifest_entry <- function(path, version, platform) {
  manifest <- tryCatch(jsonlite::fromJSON(path, simplifyVector = FALSE), error = function(error) NULL)
  if (!identical(as.integer(manifest$schema), 1L) || !identical(manifest$version, version)) {
    stop(download_condition(sprintf("the release manifest is not that of MANTRA %s", version)))
  }
  found <- Filter(function(entry) identical(entry$platform, platform), manifest$assets)
  if (length(found) != 1L || !identical(found[[1]]$name, release_asset(platform)) ||
    !isTRUE(grepl("^[a-f0-9]{64}$", found[[1]]$sha256))) {
    stop(download_condition(sprintf("MANTRA %s publishes no usable executable for %s", version, platform)))
  }
  found[[1]]
}

reported_version <- function(path) {
  run <- tryCatch(
    processx::run(path, "--version", error_on_status = FALSE, timeout = 60, env = child_environment()),
    error = function(error) error
  )
  problem <- start_problem(run)
  if (!is.null(problem)) {
    stop(download_condition(paste(
      "the downloaded file is the published one, but it does not run on this computer:", problem
    )))
  }
  trimws(run$stdout)
}

download_result <- function(downloaded, version, platform, url, path = NULL, sha256 = NULL,
                            signature = NULL, reason = NULL) {
  structure(
    list(downloaded = downloaded, version = version, platform = platform,
      asset = release_asset(platform), url = url, path = path, sha256 = sha256,
      signature = signature, reason = reason),
    class = "mantra_download_result"
  )
}

#' Download the MANTRA executable
#'
#' Downloads the `mantra` executable of a MANTRA release for this computer and installs it where
#' mantralite looks for it. Nothing is downloaded unless you call this function.
#'
#' The file is installed only if its SHA-256 is the one in the release's `manifest.json` and it
#' reports the version asked for. The manifest must have a valid Ed25519 signature by the public key of
#' MANTRA, which is a part of this package. The checksum detects a damaged download, and the
#' signature a release that was altered where it is published. Checking the signature needs the
#' package 'openssl'.
#'
#' @param version `"latest"`, or an exact version such as `"0.1.0"`.
#' @param path Where to write the executable. The default is in the user data directory of
#'   mantralite ([tools::R_user_dir()]), which is searched after the `PATH`.
#' @param overwrite Replace a file that is already at `path`.
#' @param timeout Seconds allowed for each file.
#' @return A `mantra_download_result` list, invisibly: `downloaded`, `version`, `platform`,
#'   `asset`, `url`, `path`, `sha256`, `signature` (`"verified"` or why it was not checked) and
#'   `reason`. If a transfer runs out of time, `downloaded` is `FALSE` and `url` is where to get
#'   the file by hand. Other failures are `mantra_download_error` conditions.
#' @examples
#' \dontrun{
#' mantra_download()
#' mantra_cli_info()
#' }
#' @export
mantra_download <- function(version = "latest", path = NULL, overwrite = FALSE, timeout = 1800) {
  platform <- release_platform()
  if (is.null(path)) path <- download_destination()
  path <- path.expand(path)
  if (file.exists(path) && !isTRUE(overwrite)) {
    stop(download_condition(sprintf("`%s` exists; use overwrite = TRUE to replace it", path)))
  }
  base <- getOption("mantralite.release_url", release_url)
  url <- base
  result <- tryCatch({
    version <- if (identical(version, "latest")) latest_version(timeout) else version
    version <- check_version(version)
    root <- paste0(base, "/download/v", version, "/")
    url <- paste0(root, release_asset(platform))
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    # Beside the destination, so that the last step is a rename.
    work <- tempfile(".mantra-download-", tmpdir = dirname(path))
    dir.create(work)
    on.exit(unlink(work, recursive = TRUE), add = TRUE)
    manifest <- file.path(work, "manifest.json")
    fetch_file(paste0(root, "manifest.json"), manifest, timeout)
    keys <- release_keys()
    signature <- "not checked: this mantralite has no MANTRA public key"
    if (length(keys)) {
      fetch_file(paste0(root, "manifest.json.sig"), paste0(manifest, ".sig"), timeout)
      verify_signature(manifest, paste0(manifest, ".sig"), keys)
      signature <- "verified"
    }
    entry <- manifest_entry(manifest, version, platform)
    file <- file.path(work, executable_name())
    fetch_file(url, file, timeout)
    sha256 <- file_sha256(file)
    if (!identical(sha256, entry$sha256)) {
      stop(download_condition("the downloaded file does not have the SHA-256 the manifest names"))
    }
    Sys.chmod(file, "0755")
    reported <- reported_version(file)
    if (!identical(reported, paste("mantra", version))) {
      stop(download_condition(sprintf("the downloaded file does not report itself as mantra %s", version)))
    }
    if (!file.rename(file, path)) {
      stop(download_condition(sprintf("could not write `%s`; is it running?", path)))
    }
    download_result(TRUE, version, platform, url, path = normalizePath(path), sha256 = sha256,
      signature = signature)
  }, mantra_download_timeout = function(error) {
    download_result(FALSE, version, platform, url, reason = conditionMessage(error))
  })
  print(result)
  invisible(result)
}

#' @export
print.mantra_download_result <- function(x, ...) {
  if (x$downloaded) {
    cat(sprintf("MANTRA %s installed at %s\n", x$version, x$path))
    cat("  SHA-256:  ", x$sha256, "\n")
    cat("  signature:", x$signature, "\n")
  } else {
    cat("MANTRA was not downloaded:", x$reason, "\n")
    cat("  get", x$asset, "from", x$url, "\n")
  }
  invisible(x)
}
