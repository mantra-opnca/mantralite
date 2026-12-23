# Plot themes. MANTRA draws every figure under a theme: a built-in (light, dark, print) or one
# recorded in the project, with merge patches on top for a plotset and for a plot. The
# application reads the theme contract to know what a theme can say, shows the parts a figure
# can leave out as things to keep or not, and records a theme of one's own from a form.

# RFC 7396 as R lists: an object is merged member by member, anything else replaces.
app_merge_patch <- function(target, patch) {
  named <- function(value) is.list(value) && !is.null(names(value))
  if (!named(patch)) return(patch)
  if (!named(target)) target <- structure(list(), names = character())
  for (name in names(patch)) {
    target[[name]] <- if (is.null(patch[[name]])) NULL else app_merge_patch(target[[name]], patch[[name]])
  }
  target
}

app_builtin_themes <- function() {
  arguments <- tryCatch(command_arguments("project add-theme"), error = function(error) list())
  base <- Filter(function(argument) identical(argument$id, "base"), arguments)
  known <- if (length(base)) unlist(lapply(base[[1]]$possible_values, function(value) if (is.list(value)) value$name else value))
  if (length(known)) known else c("light", "dark", "print")
}

# The themes a plotset of this project can start from: the built-ins, then the project's own,
# the latest of each name.
app_themes <- function(workspace, pid) {
  project <- app_project(workspace, pid)
  recorded <- app_listing(workspace, project)$themes
  recorded <- recorded[order(vapply(recorded, function(entry) or_default(entry$recorded_at, ""), ""), decreasing = TRUE)]
  names_of <- vapply(recorded, function(entry) or_default(entry$theme$name, ""), "")
  recorded <- recorded[!duplicated(names_of)]
  list(themes = c(
    lapply(app_builtin_themes(), function(name) list(id = name, name = name, builtin = TRUE)),
    lapply(recorded, function(entry) {
      list(id = entry$theme_id, name = or_default(entry$theme$name, app_short(entry$theme_id)), builtin = FALSE,
        recorded_at = entry$recorded_at)
    })
  ))
}

# A whole theme, by the name of a built-in or the id of a recorded one.
app_theme_document <- function(workspace, project, base) {
  if (!is.character(base) || length(base) != 1L) app_stop(400L, "NO_THEME", "Name a theme.")
  if (base %in% app_builtin_themes()) {
    slot <- paste("theme:builtin", base)
    if (is.null(workspace$cache[[slot]])) {
      app_need_cli("Reading a theme")
      path <- tempfile("theme-", fileext = ".json")
      on.exit(unlink(path), add = TRUE)
      app_quiet(mantra_plot_theme(base, output = path, progress = FALSE))
      workspace$cache[[slot]] <- read_json_file(path)
    }
    return(workspace$cache[[slot]])
  }
  recorded <- app_listing(workspace, project)$themes
  found <- Filter(function(entry) identical(entry$theme_id, base) || identical(entry$theme$name, base), recorded)
  if (!length(found)) app_stop(404L, "NO_THEME", "This project has no such theme.")
  found[[length(found)]]$theme
}

app_theme_start <- function(workspace, pid, base = "light") {
  project <- app_project(workspace, pid)
  document <- app_theme_document(workspace, project, base)
  list(base = base, text = as.character(jsonlite::toJSON(document, auto_unbox = TRUE, null = "null", digits = NA, pretty = TRUE)))
}

app_theme_add <- function(workspace, pid, text, name) {
  project <- app_project(workspace, pid)
  app_need_cli("Recording a theme")
  name <- app_ref_name(app_text(name, "a name for the theme"), "A theme's name")
  if (name %in% app_builtin_themes()) app_stop(409L, "THEME_EXISTS", sprintf("`%s` is one of MANTRA's own themes; choose another name.", name))
  document <- tryCatch(jsonlite::fromJSON(app_text(text, "the theme, as JSON"), simplifyVector = FALSE), error = function(error) {
    app_stop(400L, "BAD_JSON", paste("The theme is not JSON:", conditionMessage(error)))
  })
  document$name <- name
  path <- tempfile("theme-", fileext = ".json")
  on.exit(unlink(path), add = TRUE)
  writeLines(jsonlite::toJSON(document, auto_unbox = TRUE, null = "null", digits = NA), path, useBytes = TRUE)
  recorded <- tryCatch(unclass(app_quiet(mantra_project_add_theme(path, project$path, name = name, progress = FALSE))),
    error = function(error) app_stop(422L, "BAD_THEME", paste("MANTRA does not accept this theme:",
      gsub(path, "it", conditionMessage(error), fixed = TRUE))))
  list(id = recorded$theme_id, name = name,
    code = sprintf("mantra_project_add_theme(\"theme.json\", %s, name = %s)", quote_r(project$path), quote_r(name)))
}

# What of a theme is kept or left out, read from the theme contract: a yes-or-no member, a
# member with a `visible` of its own, a member that is one of a few words, and the fields the
# footer prints.
app_theme_shape <- function(workspace) {
  if (!is.null(workspace$cache[["theme:shape"]])) return(workspace$cache[["theme:shape"]])
  root <- app_document_view(workspace, "plot-theme")
  words <- function(node) {
    if (length(node$allowed)) return(unlist(node$allowed))
    options <- node$alternatives$options
    consts <- lapply(options, function(option) or_default(option$node$constant, if (length(option$node$allowed)) unlist(option$node$allowed)))
    if (length(options) && !any(vapply(consts, is.null, TRUE))) unlist(consts)
  }
  controls <- list()
  for (field in root$fields) {
    if (identical(field$type, "boolean")) {
      controls[[length(controls) + 1L]] <- list(path = field$name, kind = "toggle", description = field$description)
    } else if (!is.null(words(field)) && !startsWith(or_default(field$type, ""), "const")) {
      controls[[length(controls) + 1L]] <- list(path = field$name, kind = "pick", choices = as.list(words(field)), description = field$description)
    } else if (identical(field$type, "object")) {
      visible <- Filter(function(inner) identical(inner$name, "visible") && identical(inner$type, "boolean"), field$fields)
      if (length(visible)) {
        controls[[length(controls) + 1L]] <- list(path = paste0(field$name, ".visible"), kind = "toggle", description = field$description)
      }
    }
  }
  fields <- tryCatch(words(app_document_view(workspace, "plot-theme", "/footer/fields/0")), error = function(error) NULL)
  number <- function(pointer, type) {
    inner <- tryCatch(app_document_view(workspace, "plot-theme", pointer)$fields, error = function(error) list())
    lapply(Filter(function(field) identical(field$type, type), inner), function(field) list(name = field$name, description = field$description))
  }
  workspace$cache[["theme:shape"]] <- list(controls = controls, footer_fields = as.list(fields),
    typography = number("/typography", "number"), colors = number("/colors", "string"))
  workspace$cache[["theme:shape"]]
}

app_theme_at <- function(theme, path) {
  for (name in strsplit(path, ".", fixed = TRUE)[[1]]) theme <- theme[[name]]
  theme
}

app_theme_patch_at <- function(path, value) {
  parts <- rev(strsplit(path, ".", fixed = TRUE)[[1]])
  for (name in parts) value <- stats::setNames(list(value), name)
  value
}
