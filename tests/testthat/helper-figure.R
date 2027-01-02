# The book's cohort figure (mantra-book, chapter on plotting): six visits of a cohort and one participant.
book_visits <- function() utils::read.csv(extdata("figure/profile.csv"))

central_80 <- function() {
  fig_interval("Central 80% of concentrations measured at each visit", level = 0.8, source = "Empirical percentiles", scale = "natural")
}

book_dots <- function(visits = book_visits()) {
  mantra_figure(visits, table = "visits", title = "P01 and the cohort") |>
    figure_x("Time after dose", unit = "h") |>
    figure_y("Concentration", unit = "mg/L") |>
    figure_points(fig_aes(x = hour, y = P01), id = "individual", name = "P01", role = "observed")
}

book_cohort <- function(dots = book_dots()) {
  dots |>
    figure_line(fig_aes(x = hour, y = median), id = "center", name = "Visit median", role = "observed_statistic", before = "individual") |>
    figure_ribbon(fig_aes(x = hour, ymin = p10, ymax = p90), id = "range", name = "10th to 90th percentile", role = "distribution",
      opacity = 0.23, before = "center", interval = central_80())
}

# A figure as a builder writes it: a participant's measurements and two predictions, each in a table.
built_spec <- function() {
  table <- function(id, y) {
    sprintf('{"id": "%s", "columns": [{"name": "x", "unit": "h", "values": {"kind": "number", "data": [0.5, 8]}},
      {"name": "y", "values": {"kind": "number", "data": [%s]}},
      {"name": "subject", "role": "subject", "values": {"kind": "text", "data": ["P01", "P01"]}},
      {"name": "source_row", "role": "source_row", "values": {"kind": "number", "data": [1, 5]}}]}', id, y)
  }
  layer <- function(id, name, role, geom, table) {
    sprintf('{"id": "%s", "name": "%s", "role": "%s", "geom": {"kind": "%s"}, "table": "%s", "mapping": {"x": "x", "y": "y"}}', id, name, role, geom, table)
  }
  sprintf('{"schema_version": "mantra.plot-spec/v1alpha2", "title": "Observations (subject P01)", "analysis": "observations",
    "tables": [%s], "layers": [%s], "x": {"kind": "continuous", "label": "Time", "unit": "h"},
    "y": {"kind": "continuous", "label": "Observation", "unit": "mg/L"}, "notes": ["1 record excluded"],
    "provenance": {"builder": {"name": "a builder", "version": "0.1.0"}, "sources": [{"kind": "events", "digest": "sha256:00"}]}}',
    paste(table("t0", "1.959672, 1.071835"), table("t1", "1.9261475419774157, 1.1096356547748998"), table("t2", "1.9128851666863103, null"), sep = ", "),
    paste(layer("l0", "observed", "observed", "point", "t0"), layer("l1", "individual prediction", "predicted", "line", "t1"),
      layer("l2", "population prediction", "population_predicted", "line", "t2"), sep = ", "))
}

marked_figure <- function(fig) {
  suppressMessages(figure_duplicate(fig, fig_layer(role = "predicted", geom = "line"), id = "fitted-points", geom = "point",
    name = "Individual prediction at visits")) |>
    figure_move("fitted-points", before = fig_layer(role = "observed")) |>
    figure_update("fitted-points", in_legend = FALSE)
}

spec_of <- function(figure) as.list(figure)
layer_order <- function(figure) figure_layers(figure)$id

# A recorded answer is found by the specification that was sent. Its provenance holds the package's
# version, and a file's digest only where R computes one (4.5).
local_fixed_provenance <- function(env = parent.frame()) {
  local_replaced(list(figure_version = function() "0.0.0", file_digest = function(path) NULL), env)
}
