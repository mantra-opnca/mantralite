# Request documents as forms. MANTRA registers every JSON contract it reads and explains each
# one field by field (`mantra document show --schema`): the type, whether it is required, the
# allowed values, the alternatives of a union by name, the description and the default. The
# page draws a form from that, by rule, so a request is filled in and not typed as JSON; the
# document the form holds is checked by `mantra document check`, which names the field of every
# finding. Nothing about a contract is written down here.

# The contracts a person writes, with the commands that read each.
app_document_catalog <- function(workspace) {
  held <- workspace$cache[["document:catalog"]]
  if (!is.null(held)) return(held)
  app_need_cli("Reading the contracts")
  entries <- unclass(app_quiet(mantra_document_schemas(format = "json", progress = FALSE)))$entries
  entries <- Filter(function(entry) {
    entry$role %in% c("input", "both") && identical(entry$authoring$kind, "generic")
  }, entries)
  catalog <- list(contracts = lapply(entries, function(entry) {
    list(key = entry$key, schema_id = entry$schema_id, title = entry$title,
      context = lapply(entry$context, function(context) context$name),
      consumers = lapply(entry$consumers, function(consumer) consumer[c("command", "argument")]))
  }))
  workspace$cache[["document:catalog"]] <- catalog
  catalog
}

app_document_key <- function(workspace, key) {
  keys <- vapply(app_document_catalog(workspace)$contracts, function(entry) entry$key, "")
  if (!is.character(key) || length(key) != 1L || !key %in% keys) {
    app_stop(404L, "UNKNOWN_CONTRACT", "MANTRA registers no such contract to write.")
  }
  key
}

# A JSON Pointer of a schema view: empty, or tokens after slashes.
app_pointer <- function(pointer) {
  pointer <- or_default(pointer, "")
  if (!is.character(pointer) || length(pointer) != 1L || is.na(pointer) || nchar(pointer) > 2000L ||
      !grepl("^(/[^/]*)*$", pointer)) {
    app_stop(400L, "BAD_VALUE", "A field is named by a JSON Pointer.")
  }
  pointer
}

# One part of a contract: the field at `at` with three levels below it, the unions on the way
# resolved as `choose` says (`POINTER=ALTERNATIVE`). A contract does not change while the
# executable does not, so a view is read once a session.
app_document_view <- function(workspace, key, at = "", choose = NULL) {
  key <- app_document_key(workspace, key)
  at <- app_pointer(at)
  choose <- as.character(unlist(choose))
  if (length(choose) > 64L || any(!grepl("^(/[^/=]*)*=[^=]+$", choose))) {
    app_stop(400L, "BAD_VALUE", "An alternative is chosen as POINTER=ALTERNATIVE.")
  }
  slot <- paste(c("document:view", key, at, choose), collapse = "\r")
  held <- workspace$cache[[slot]]
  if (!is.null(held)) return(held)
  view <- unclass(app_quiet(mantra_document_show(schema = key, at = at, depth = 3L,
    choose = if (length(choose)) choose, format = "json", progress = FALSE)))
  workspace$cache[[slot]] <- view$node
  view$node
}

# The layers of `mantra document check` on a document given as text. A model of the project,
# or a data file of the workspace, is its context where the contract is checked against one.
app_document_check <- function(workspace, key, text, pid = NULL, revision = NULL, source = NULL) {
  key <- app_document_key(workspace, key)
  text <- app_text(text, "the document, as JSON")
  scratch <- tempfile("mantralite-document-")
  dir.create(scratch)
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  path <- file.path(scratch, "document.json")
  writeLines(text, path, useBytes = TRUE)
  context <- NULL
  entry <- Filter(function(entry) identical(entry$key, key), app_document_catalog(workspace)$contracts)[[1]]
  if ("model" %in% unlist(entry$context) && !is.null(pid) && !is.null(revision) && !identical(revision, "")) {
    project <- app_project(workspace, pid)
    context <- paste0("model=", app_object_path(project, app_revision_entry(workspace, project, revision)$model$digest$hex, "model"))
  }
  # A binding profile is checked against the data it binds: bound in memory, nothing written.
  if ("data" %in% unlist(entry$context) && !is.null(source) && !identical(source, "")) {
    context <- c(context, paste0("data=", app_data_path(workspace, source)))
  }
  report <- unclass(suppressWarnings(app_quiet(mantra_document_check(path, schema = key, context = context,
    format = "json", progress = FALSE))))
  list(
    passed = isTRUE(report$passed),
    layers = lapply(report$layers, function(layer) {
      list(layer = layer$layer, state = layer$state, reason = layer$reason,
        findings = lapply(layer$diagnostics, function(finding) {
          list(pointer = or_default(finding$instance_pointer, ""), severity = finding$severity,
            code = finding$code, message = finding$message)
        }))
    })
  )
}
