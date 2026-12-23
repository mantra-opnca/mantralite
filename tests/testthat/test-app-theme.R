# Plot themes: merge patches, the themes of a project, and what a figure keeps or leaves out.

test_that("a merge patch replaces an array, merges an object and removes a member given as null", {
  theme <- list(major_grid = TRUE, footer = list(visible = TRUE, fields = list("title", "model")), legend = "right")
  merged <- app_merge_patch(theme, list(footer = list(fields = list("title")), legend = NULL, notes = "hidden"))
  expect_identical(merged, list(major_grid = TRUE, footer = list(visible = TRUE, fields = list("title")), notes = "hidden"))
  expect_identical(app_theme_patch_at("footer.visible", FALSE), list(footer = list(visible = FALSE)))
  expect_identical(app_theme_at(theme, "footer.visible"), TRUE)
})

test_that("a theme of one's own is recorded from a whole theme and offered to plotsets", {
  skip_on_cran()
  root <- fixture_store()
  workspace <- app_workspace(root)
  pid <- workspace$projects[[1]]$id
  shape <- app_theme_shape(workspace)
  paths <- vapply(shape$controls, function(control) control$path, "")
  expect_true(all(c("major_grid", "footer.visible", "watermark.visible", "legend") %in% paths))
  expect_true(all(c("title", "figure_id") %in% unlist(shape$footer_fields)))
  start <- app_theme_start(workspace, pid, "dark")
  theme <- jsonlite::fromJSON(start$text, simplifyVector = FALSE)
  theme$major_grid <- FALSE
  text <- as.character(jsonlite::toJSON(theme, auto_unbox = TRUE, digits = NA))
  code_of <- function(expr) tryCatch(expr, mantra_app_refusal = function(refusal) refusal$code)
  expect_identical(code_of(app_theme_add(workspace, pid, text, "dark")), "THEME_EXISTS")
  expect_identical(code_of(app_theme_add(workspace, pid, "{}", "empty")), "BAD_THEME")
  recorded <- app_theme_add(workspace, pid, text, "no-grid")
  workspace <- app_workspace(root)
  known <- app_themes(workspace, pid)$themes
  expect_true(recorded$id %in% vapply(known, function(entry) entry$id, ""))
  expect_false(app_theme_document(workspace, workspace$projects[[1]], recorded$id)$major_grid)

  # A figure leaves parts out by its own patch, and takes the plotset's theme.
  fit <- Filter(function(run) "golden" %in% run$names, app_project_payload(workspace, pid)$runs)[[1]]$attempt_id
  app_draw(workspace, pid, "starter:fit-diagnostics", list(fit = fit), name = "themed", theme = recorded$id)
  workspace <- app_workspace(root)
  figure <- Filter(function(figure) identical(figure$plotset, "themed") && identical(figure$builder, "observations"),
    app_project_payload(workspace, pid)$figures)[[1]]
  settings <- app_figure_settings(workspace, pid, figure$id)
  expect_identical(settings$theme$base, recorded$id)
  value <- function(settings, path) Filter(function(control) identical(control$path, path), settings$theme$controls)[[1]]$value
  expect_false(value(settings, "major_grid"))
  expect_identical(code_of(app_figure_edit(workspace, pid, figure$id, theme = list(show = list(legend = "left")))), "BAD_VALUE")
  expect_identical(code_of(app_figure_edit(workspace, pid, figure$id, theme = list(footer = list("nothing")))), "BAD_VALUE")
  drawn <- app_figure_edit(workspace, pid, figure$id,
    theme = list(show = list(watermark.visible = FALSE, major_grid = FALSE), footer = list("figure_id", "title")))
  expect_identical(drawn$outcome, "written")
  workspace <- app_workspace(root)
  after <- app_figure_settings(workspace, pid, drawn$figure)
  expect_false(value(after, "watermark.visible"))
  expect_identical(unlist(after$theme$footer), c("title", "figure_id"))

  # A colour of the figure's own overrides the theme, and goes when the plotset's theme changes.
  coloured <- app_figure_edit(workspace, pid, drawn$figure, theme = list(colors = list(panel = "#f4f1ea")))
  workspace <- app_workspace(root)
  expect_identical(app_figure_settings(workspace, pid, coloured$figure)$theme$colors$panel, "#f4f1ea")
  moved <- app_figure_edit(workspace, pid, coloured$figure, theme = list(base = "dark"))
  expect_identical(unlist(moved$cleared), figure$plot)
  workspace <- app_workspace(root)
  dark <- app_figure_settings(workspace, pid, moved$figure)
  expect_identical(dark$theme$base, "dark")
  expect_length(dark$theme$colors, 0L)
  # What the figure keeps is its own still.
  expect_false(value(dark, "watermark.visible"))
  # The theme is this figure's alone: the plotset's, and its other figures', stay.
  expect_true(dark$theme$own_base)
  expect_identical(dark$theme$plotset_base, recorded$id)
  project <- app_project(workspace, pid)
  found <- app_figure_plot(workspace, project, moved$figure)
  expect_identical(found$plotset$theme$base, recorded$id)
  others <- found$plotset$plots[-found$at]
  expect_true(length(others) > 0L)
  expect_true(all(lengths(lapply(others, function(plot) plot$theme_patches)) == 0L))

  # A watermark's text is the figure's own, and a preview of it records nothing.
  count <- length(app_listing(workspace, project)$figures)
  seen <- app_figure_preview(workspace, pid, moved$figure,
    theme = list(show = list(watermark.visible = TRUE), watermark = list(text = "PRELIMINARY")))
  svg <- paste(readLines(file.path(workspace$files, pid, basename(seen$url)), warn = FALSE), collapse = "")
  expect_match(svg, "PRELIMINARY", fixed = TRUE)
  workspace <- app_workspace(root)
  expect_length(app_listing(workspace, app_project(workspace, pid))$figures, count)
  expect_identical(code_of(app_figure_preview(workspace, pid, moved$figure, theme = list(watermark = list(opacity = "2")))), "BAD_VALUE")

  # For every figure: the plotset takes the setting and no plot says otherwise.
  target <- app_figure_target(workspace, pid, project, found, size = list(width = 800),
    theme = list(show = list(watermark.visible = TRUE), watermark = list(text = "INTERIM")), scope = "plotset")
  expect_identical(target$document$theme$patches[[1]]$watermark$text, "INTERIM")
  expect_identical(target$document$size$width, 800)
  expect_true(all(vapply(target$document$plots, function(plot) is.null(plot$size), TRUE)))
  kept <- app_patch_compose(target$document$plots[[found$at]]$theme_patches)
  expect_null(kept$watermark)
  expect_identical(kept$name, "dark")
  # Under the plotset's theme again, the figure's theme of its own goes.
  back <- app_figure_target(workspace, pid, project, found, theme = list(base = recorded$id))
  expect_null(app_patch_compose(back$document$plots[[found$at]]$theme_patches)$name)
})
