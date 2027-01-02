# The executable's recorded answers. A test that needs MANTRA runs the installed executable when
# there is one. Where there is none, as in GitHub Actions, it gets the answers that executable gave
# when they were recorded (`just answers`), kept in `_answers/`, one file for each test.
#
# An answer is what `rust_run()` returned and the files the command wrote. It is found by the
# command line, the contents of the files given to it and the contents of the directories given to
# it, so a change in what the package sends finds no answer and the test fails: an answer is never
# given to a question that was not asked. Paths differ from run to run and are written as names.
#
# MANTRALITE_ANSWERS=record writes them, with the executable; =replay uses them although there is one.

answers_dir <- function() testthat::test_path("_answers")
answers_mode <- function() Sys.getenv("MANTRALITE_ANSWERS", "")

# MANTRA's own files that tests read: a copy in `_mantra/`, or a MANTRA checkout's.
mantra_file <- function(...) {
  copy <- testthat::test_path("_mantra", ...)
  if (file.exists(copy)) return(normalizePath(copy))
  path <- file.path(Sys.getenv("MANTRA_ROOT", path.expand("~/mantra")), ...)
  testthat::skip_if_not(file.exists(path), "needs MANTRA's test files (MANTRA_ROOT)")
  path
}

# The description of the test that is running.
current_test <- function() {
  for (call in rev(sys.calls())) {
    if (is.call(call) && identical(utils::tail(as.character(call[[1]]), 1L), "test_that")) return(as.character(call[[2]]))
  }
  NULL
}

answers_file <- function(test) {
  slug <- gsub("[^a-z0-9]+", "-", tolower(test))
  file.path(answers_dir(), paste0(substr(slug, 1L, 60L), ".json.xz"))
}

# ---- names for the paths of one run -------------------------------------------------------------

answer_names <- function() {
  raw <- tempdir()
  names <- new.env(parent = emptyenv())
  names$temporary <- unique(c(normalizePath(raw), raw, gsub("//+", "/", raw)))
  names$places <- c(
    `<MANTRA>` = normalizePath(testthat::test_path("_mantra"), mustWork = FALSE),
    `<EXTDATA>` = system.file("extdata", package = "mantralite")
  )
  names$executable <- NULL
  names$directories <- character()
  names
}

swap <- function(text, from, to) {
  for (index in seq_along(from)) text <- gsub(from[[index]], to[[index]], text, fixed = TRUE, useBytes = TRUE)
  text
}

# The first part, under the temporary directory, of each path in a command line.
temporary_parts <- function(args, names) {
  parts <- character()
  for (arg in args) for (root in names$temporary) {
    at <- regexpr(paste0(root, "/"), arg, fixed = TRUE)
    if (at > 0L) {
      rest <- sub("^/+", "", substring(arg, at + nchar(root)))
      parts <- c(parts, sub("/.*$", "", rest))
      break
    }
  }
  unique(parts)
}

preview_name <- "preview-[0-9a-f]+-[0-9]+"

# The names of one command: a directory keeps its name through the test, a file has one for the command.
call_names <- function(args, names) {
  parts <- temporary_parts(args, names)
  is_directory <- dir.exists(file.path(tempdir(), parts))
  names$directories <- unique(c(names$directories, parts[is_directory]))
  # A file directly in the temporary directory, and a preview, whose name the application makes up.
  files <- c(setdiff(parts, names$directories), unlist(regmatches(args, gregexpr(preview_name, args))))
  c(stats::setNames(names$directories, sprintf("<D%d>", seq_along(names$directories))),
    stats::setNames(files, sprintf("<F%d>", seq_along(files))))
}

to_names <- function(text, names, parts) {
  text <- swap(text, names$executable, "<EXECUTABLE>"[seq_along(names$executable)])
  text <- swap(text, names$places, names(names$places))
  text <- swap(text, Sys.info()[["nodename"]], "host")
  parts <- parts[order(nchar(parts), decreasing = TRUE)]
  text <- swap(text, parts, names(parts))
  # The longest form of the temporary directory first: one is the end of another on macOS.
  forms <- order(nchar(names$temporary), decreasing = TRUE)
  swap(text, names$temporary[forms], sprintf("<TMP%d>", forms))
}

to_paths <- function(text, names, parts) {
  forms <- names$temporary[pmin(1:3, length(names$temporary))]
  text <- swap(text, sprintf("<TMP%d>", 1:3), forms)
  text <- swap(text, names(parts), parts)
  text <- swap(text, names(names$places), names$places)
  swap(text, "<EXECUTABLE>", "/recorded/mantra")
}

# Text as a key is made of it: one name for every form of the temporary directory, and one for
# every file directly in it, whose name R makes up.
key_text <- function(text, names) {
  directories <- names$directories
  text <- to_names(text, names, stats::setNames(directories, sprintf("<D%d>", seq_along(directories))))
  text <- gsub("<TMP[0-9]>/*", "<TMP>/", text, useBytes = TRUE)
  text <- gsub("/recorded/mantra", "<EXECUTABLE>", text, fixed = TRUE, useBytes = TRUE)
  text <- gsub(preview_name, "<F>", text, useBytes = TRUE)
  gsub("<TMP>/(?!<D)[A-Za-z0-9_.-]+", "<TMP>/<F>", text, perl = TRUE, useBytes = TRUE)
}

# ---- files --------------------------------------------------------------------------------------

file_bytes <- function(path) readBin(path, "raw", file.size(path))
is_text <- function(bytes) !any(bytes == as.raw(0L)) && validUTF8(rawToChar(bytes))
# A drawn picture is large and no test looks into one: a pixel is kept in its place.
is_picture <- function(bytes) length(bytes) > 8L && identical(bytes[1:4], as.raw(c(0x89, 0x50, 0x4e, 0x47)))
pixel <- "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg=="
text_md5 <- function(text) {
  path <- tempfile("answers-md5-")
  on.exit(unlink(path))
  writeBin(charToRaw(paste(text, collapse = "\n")), path)
  unname(tools::md5sum(path))
}

content_key <- function(path, names) {
  bytes <- file_bytes(path)
  if (is_picture(bytes)) return("a picture")
  if (is_text(bytes)) key_text(rawToChar(bytes), names) else unname(tools::md5sum(path))
}

# What a command is asked: its line, and what it was given to read, on standard input too.
question <- function(args, names, input = NULL) {
  given <- lapply(args, function(arg) {
    path <- sub("^[A-Za-z_]+=(?=/)", "", arg, perl = TRUE)
    if (!startsWith(path, "/") || !file.exists(path)) return(NULL)
    if (!dir.exists(path)) return(text_md5(content_key(path, names)))
    files <- sort(list.files(path, recursive = TRUE, all.files = TRUE), method = "radix")
    text_md5(c(files, vapply(file.path(path, files), content_key, "", names = names)))
  })
  given <- vapply(given, function(md5) if (is.null(md5)) "" else md5, "")
  list(args = key_text(args, names), given = c(given, if (!is.null(input)) text_md5(key_text(input, names))))
}

temporary_files <- function() {
  paths <- list.files(tempdir(), recursive = TRUE, all.files = TRUE, include.dirs = TRUE, no.. = TRUE)
  paths <- paths[!grepl("^(mantralite-run-|answers-md5-)", paths)]
  full <- file.path(tempdir(), paths)
  directory <- dir.exists(full)
  stats::setNames(ifelse(directory, "directory", unname(tools::md5sum(ifelse(directory, NA_character_, full)))), paths)
}

# ---- recording ----------------------------------------------------------------------------------

# A submitted run is a process of its own. Its files are part of the answer to the command that
# submitted it, so that command's answer is taken when the run has ended.
wait_for_jobs <- function(args, run) {
  if (!grepl(" project submit ", paste(args, collapse = " "), fixed = TRUE)) return(invisible())
  roots <- list.files(tempdir(), pattern = "^supervisor[.]json$|^request[.]json$", recursive = TRUE, full.names = TRUE)
  roots <- unique(dirname(dirname(roots[basename(dirname(dirname(roots))) == "jobs"])))
  for (attempt in seq_len(1200)) {
    states <- unlist(lapply(roots, function(root) {
      answer <- jsonlite::fromJSON(run(c("mantra", "job", "list", "--jobs-root", root), "0", "waiting"), simplifyVector = FALSE)
      vapply(jsonlite::fromJSON(answer$stdout[[1]], simplifyVector = FALSE)$jobs, function(job) job$state, "")
    }))
    if (!any(states %in% c("running", "queued"))) break
    Sys.sleep(0.25)
  }
  if (any(states %in% c("running", "queued"))) stop("a submitted run did not end")
  # Its supervisor writes a little longer.
  before <- NULL
  while (!identical(before, now <- temporary_files())) {
    before <- now
    Sys.sleep(0.5)
  }
}

recorder <- function(test, env) {
  run <- get("rust_run", asNamespace("mantralite"))
  names <- answer_names()
  executable <- mantra_cli_info()$path
  names$executable <- unique(c(executable, path.expand(executable)))
  answers <- list()
  withr::defer(save_answers(test, answers), envir = env)
  # A project's records name who made them.
  withr::local_envvar(USER = "user", LOGNAME = "user", USERNAME = "user", .local_envir = env)
  function(args, version, call, progress = NULL, input = NULL, directory = NULL, notes = FALSE) {
    parts <- call_names(args[-1], names)
    asked <- question(args[-1], names, input)
    before <- temporary_files()
    lines <- character()
    keep <- if (is.function(progress)) function(line) { lines <<- c(lines, line); progress(line) }
    result <- run(args, version, call, keep, input, directory, notes)
    wait_for_jobs(args, run)
    after <- temporary_files()
    changed <- names(after)[is.na(match(names(after), names(before))) | after != before[names(after)]]
    named <- function(text) to_names(text, names, parts)
    files <- lapply(changed, function(path) {
      if (identical(after[[path]], "directory")) return(list(path = named(paste0("<TMP1>/", path)), directory = TRUE))
      bytes <- file_bytes(file.path(tempdir(), path))
      if (is_text(bytes)) return(list(path = named(paste0("<TMP1>/", path)), text = named(rawToChar(bytes))))
      list(path = named(paste0("<TMP1>/", path)), base64 = if (is_picture(bytes)) pixel else jsonlite::base64_enc(bytes))
    })
    answers[[length(answers) + 1L]] <<- list(asked = asked, result = named(result), progress = as.list(named(lines)), files = files,
      removed = as.list(named(paste0("<TMP1>/", setdiff(names(before), names(after)), recycle0 = TRUE))))
    result
  }
}

save_answers <- function(test, answers) {
  if (!length(answers)) return(invisible())
  text <- as.character(jsonlite::toJSON(list(test = test, answers = answers), auto_unbox = TRUE, digits = NA))
  # Nothing of this computer is kept.
  private <- c(path.expand("~"), Sys.info()[["user"]], Sys.info()[["nodename"]], "/private/var/", "/var/folders/")
  found <- private[vapply(private, function(word) nzchar(word) && grepl(word, text, fixed = TRUE, useBytes = TRUE), TRUE)]
  if (length(found)) {
    at <- regexpr(found[[1]], text, fixed = TRUE)
    stop("an answer names something of this computer: ", substr(text, max(1L, at - 150L), at + 80L))
  }
  dir.create(answers_dir(), showWarnings = FALSE)
  connection <- xzfile(answers_file(test), "wb", compression = 9)
  on.exit(close(connection))
  writeLines(text, connection, useBytes = TRUE)
}

# ---- replaying ----------------------------------------------------------------------------------

replayer <- function(test) {
  connection <- xzfile(answers_file(test), "rb")
  on.exit(close(connection))
  answers <- jsonlite::fromJSON(paste(readLines(connection, warn = FALSE, encoding = "UTF-8"), collapse = "\n"), simplifyVector = FALSE)$answers
  names <- answer_names()
  line <- function(asked) paste(unlist(asked$args), collapse = " ")
  key <- function(asked) paste(c(line(asked), unlist(asked$given)), collapse = "\n")
  keys <- vapply(answers, function(answer) key(answer$asked), "")
  used <- integer()
  function(args, version, call, progress = NULL, input = NULL, directory = NULL, notes = FALSE) {
    parts <- call_names(args[-1], names)
    asked <- question(args[-1], names, input)
    found <- which(keys == key(asked))
    if (!length(found)) {
      same <- line(asked) %in% vapply(answers, function(answer) line(answer$asked), "")
      stop("MANTRA has no recorded answer to `mantra ", line(asked), "`",
        if (same) ", given files with these contents" else "", ". Record them again: `just answers`.", call. = FALSE)
    }
    # The same question asked again: the next answer to it, then the last one.
    index <- c(setdiff(found, used), found[[length(found)]])[[1]]
    used <<- c(used, index)
    answer <- answers[[index]]
    real <- function(text) to_paths(text, names, parts)
    for (path in unlist(answer$removed)) unlink(real(path), recursive = TRUE)
    for (file in answer$files) {
      path <- real(file$path)
      if (isTRUE(file$directory)) {
        dir.create(path, showWarnings = FALSE, recursive = TRUE)
        next
      }
      dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
      writeBin(if (is.null(file$text)) jsonlite::base64_dec(file$base64) else charToRaw(real(file$text)), path)
    }
    if (is.function(progress)) for (event in unlist(answer$progress)) progress(event)
    result <- real(answer$result)
    Encoding(result) <- "UTF-8"
    result
  }
}

# An executable that is not there, with the facts of the one the package was generated from.
recorded_facts <- function() {
  snapshot <- jsonlite::fromJSON(mantralite:::snapshot_text(), simplifyVector = FALSE)
  list(path = "/recorded/mantra", source = "recorded answers", compatible = TRUE, version = snapshot$version,
    catalog_schema = snapshot$schema_version, build = snapshot$build, surface = snapshot$surface,
    omitted = mantralite:::omitted_commands,
    differences = list(only_in_cli = character(), only_in_package = character(), changed = character()))
}

# Goes on with the executable, or with its recorded answers for the rest of the test in `env`; skips
# where there is neither. `direct` is for a test that runs the executable itself.
skip_without_cli <- function(env = parent.frame(), direct = FALSE) {
  test <- current_test()
  mode <- answers_mode()
  if (!direct && !is.null(test) && identical(env$.answers_of, test)) return(invisible())
  if (mode != "replay" && mantra_cli_available()) {
    if (mode == "record" && !direct) {
      testthat::local_mocked_bindings(rust_run = recorder(test, env), .package = "mantralite", .env = env)
      env$.answers_of <- test
    }
    return(invisible())
  }
  testthat::skip_if(direct || is.null(test) || !file.exists(answers_file(test)), "needs the MANTRA command line")
  testthat::skip_on_os("windows")
  testthat::local_mocked_bindings(rust_run = replayer(test), cli_facts = recorded_facts, .package = "mantralite", .env = env)
  env$.answers_of <- test
  invisible()
}
