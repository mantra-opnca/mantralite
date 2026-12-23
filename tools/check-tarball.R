# The source tarball's budget (mantra-r issue #5): under 5 MB compressed, and no executable or
# compiled code in it.
#
#   Rscript tools/check-tarball.R DIR

dir <- commandArgs(trailingOnly = TRUE)[[1]]
tarball <- list.files(dir, pattern = "^mantralite_.*[.]tar[.]gz$", full.names = TRUE)
if (length(tarball) != 1L) stop("expected one mantralite tarball in ", dir)
size <- file.size(tarball)
files <- utils::untar(tarball, list = TRUE)
binary <- grep("[.](so|dll|dylib|o|a|exe|rlib|rs)$|/src/|Cargo[.]|vendor[.]tar", files, value = TRUE)
cat(sprintf("%s: %.2f MB, %d files\n", basename(tarball), size / 1e6, length(files)))
if (size > 5e6) stop("the tarball is over 5 MB")
if (length(binary)) stop("compiled code or crates in the tarball: ", paste(binary, collapse = ", "))
