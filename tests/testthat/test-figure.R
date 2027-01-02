# The acceptance cases of issue #32 that need no executable.

test_that("the book's figure is three ordered layers over one table", {
  dots <- book_dots()
  cohort <- book_cohort(dots)
  expect_identical(layer_order(cohort), c("range", "center", "individual"))
  expect_identical(layer_order(dots), "individual")
  spec <- figure_spec(cohort)
  expect_s3_class(spec, "mantra_result")
  expect_length(spec$tables, 1L)
  columns <- spec$tables[[1]]$columns
  at8 <- vapply(columns, function(column) column$values$data[[5]], 1)
  names(at8) <- vapply(columns, function(column) column$name, "")
  expect_identical(at8[["P01"]], 1.071835)
  expect_identical(at8[["median"]], 0.8899885)
  expect_identical(spec$layers[[1]]$mapping, list(x = "hour", ymin = "p10", ymax = "p90"))
  expect_identical(spec$layers[[1]]$interval$qualification, list(state = "not_stated"))
  expect_identical(spec$x, list(kind = "continuous", label = "Time after dose", unit = "h"))
  expect_identical(spec$provenance$builder$name, "mantralite")
  expect_true(figure_check(cohort, native = FALSE)$passed)
})

test_that("a second table and a reference leave the first table as it was", {
  cohort <- book_cohort()
  visit8 <- subset(book_visits(), hour == 8)
  visit8$caption <- sprintf("P01: %.3f mg/L", visit8$P01)
  labelled <- cohort |>
    figure_add_table(visit8, id = "at-eight") |>
    figure_reference(x = 8, id = "visit", before = "individual") |>
    figure_text(fig_aes(x = hour, y = P01, label = caption), table = "at-eight", id = "value", role = "observed", in_legend = FALSE)
  expect_identical(layer_order(labelled), c("range", "center", "visit", "individual", "value"))
  expect_identical(spec_of(labelled)$tables[[1]], spec_of(cohort)$tables[[1]])
  # One row is still an array.
  expect_match(as.character(labelled), '"data": ["P01: 1.072 mg/L"]', fixed = TRUE)
  expect_identical(figure_table(labelled, "at-eight")$caption, "P01: 1.072 mg/L")
  expect_error(figure_points(labelled, fig_aes(hour, P01)), "the figure has 2 tables, so name one with `table`: `visits`, `at-eight`")
})

test_that("a layer of a builder's figure is copied, moved and removed without touching the original", {
  text <- built_spec()
  original <- mantra_figure(text)
  before <- as.character(original)
  expect_message(figure_duplicate(original, "l1", id = "copy"), "`copy` marks 2 rows of the table `t1`, as `l1` does")
  marked <- marked_figure(original)
  expect_identical(layer_order(marked), c("fitted-points", "l0", "l1", "l2"))
  layers <- figure_layers(marked)
  expect_length(unique(layers$table), 3L)
  expect_identical(layers$mapping[layers$id == "fitted-points"], layers$mapping[layers$id == "l1"])
  expect_identical(layers$in_legend, c(FALSE, TRUE, TRUE, TRUE))
  expect_identical(as.character(original), before)
  expect_identical(spec_of(figure_remove(marked, "fitted-points"))$layers, spec_of(original)$layers)
  # What MANTRA recorded is kept, and the figure that was edited is named.
  made <- figure_spec(marked)
  expect_identical(made$notes, list("1 record excluded"))
  expect_identical(vapply(made$provenance$sources, function(source) source$kind, ""), c("events", "plot_spec"))
  expect_identical(spec_of(original)$provenance$builder$name, "a builder")
})

test_that("a choice that does not find one layer lists the layers and changes nothing", {
  fig <- mantra_figure(built_spec())
  expect_error(figure_remove(fig, fig_layer(geom = "line")), "there are 2 layers with geom = line.*`l1`.*`l2`.*Nothing was changed", class = "mantra_figure_error")
  expect_error(figure_remove(fig, "l9"), "there is no layer with id = l9.*`l0`")
  expect_error(figure_move(fig, "l1", before = fig_layer(role = "simulated")), "`before`: there is no layer")
  expect_error(fig_layer(), "at least one condition")
  expect_error(fig_layer(role = "predictd"), "`role` is one of")
  expect_output(print(fig_layer(role = "predicted")), "layer where role is \"predicted\"")
})

test_that("an edit that breaks a rule names the layer, the table and the field", {
  dots <- book_dots()
  refusal <- expect_error(figure_ribbon(dots, fig_aes(hour, ymin = p10), id = "range", interval = central_80()),
    "layer `range`, table `visits`: a ribbon layer maps `ymax`")
  expect_identical(refusal$problems$path, "layers[1].mapping.ymax")
  expect_identical(refusal$problems$field, "ymax")
  expect_error(figure_ribbon(dots, fig_aes(hour, ymin = p10, ymax = p90)), "an interval is drawn, so the layer says what it is")
  expect_error(figure_error_bars(dots, fig_aes(hour, ymin = p10), interval = central_80()), "an error bar maps `xmin` and `xmax`, or")
  expect_error(figure_line(dots, fig_aes(hour, P01), id = "individual"), "there is already a layer `individual`")
  expect_error(figure_line(dots, fig_aes(hour, P01), role = "obs"), "`role` is one of")
  expect_error(figure_layer(dots, "surface", fig_aes(hour, P01)), "mantra_plot_surface\\(\\)")
  expect_error(figure_layer(dots, "hexagon", fig_aes(hour, P01)), "`geom` is one of")
  expect_error(figure_line(dots, fig_aes(hour, P01), width = 2), "`width` is no setting of a line layer")
  expect_error(figure_points(dots, fig_aes(hour, P01), opacity = 2), "between 0 and 1")
  expect_error(figure_points(dots, fig_aes(hour, P01), opacity = 0), "draws nothing")
  expect_error(figure_update(dots, "individual"), "say what to change")
  expect_error(figure_update(dots, "individual", name = NULL), "`name` cannot be taken away")
})

test_that("a specification with a missing bound is explained, and repaired", {
  broken <- spec_of(book_cohort())
  broken$layers[[1]]$mapping$ymax <- NULL
  checked <- figure_check(broken, native = FALSE)
  expect_false(checked$passed)
  expect_identical(checked$problems[, c("layer", "table", "field", "path")],
    data.frame(layer = "range", table = "visits", field = "ymax", path = "layers[0].mapping.ymax"))
  expect_output(print(checked), "layer `range`, table `visits`: a ribbon layer maps `ymax`")
  opened <- mantra_figure(broken)
  expect_error(figure_spec(opened), "the figure is not ready:\n  layer `range`")
  # Another edit is not refused for what was already wrong.
  expect_identical(layer_order(figure_move(opened, "range", to = "top")), c("center", "individual", "range"))
  expect_identical(figure_update(opened, "center", name = "Median")$spec$layers[[2]]$name, "Median")
  fixed <- suppressWarnings(figure_update(opened, "range", mapping = fig_aes(ymax = p90)))
  expect_true(figure_check(fixed, native = FALSE)$passed)
})

test_that("columns are mapped by name, in backticks, as strings and from a variable", {
  odd <- data.frame(`Time (h)` = 1:2, DV = 3:4, check.names = FALSE)
  fig <- mantra_figure(odd)
  held <- "DV"
  mapped <- function(mapping) spec_of(figure_points(fig, mapping))$layers[[1]]$mapping
  wanted <- list(x = "Time (h)", y = "DV")
  expect_identical(mapped(fig_aes(`Time (h)`, DV)), wanted)
  expect_identical(mapped(fig_aes(y = "DV", x = "Time (h)")), wanted)
  expect_identical(mapped(fig_aes(`Time (h)`, tidyselect::all_of(held))), wanted)
  expect_identical(mapped(fig_aes(`Time (h)`, .data$DV)), wanted)
  expect_identical(mapped(fig_aes(`Time (h)`, .data[[held]])), wanted)
  expect_error(mapped(fig_aes(`Time (h)`, CONC)), "table `data`, `y`: .*CONC.*The columns are `Time \\(h\\)`, `DV`")
  expect_error(mapped(fig_aes(`Time (h)`, DV * 2)), "is a calculation")
  expect_error(mapped(fig_aes(`Time (h)`, 1)), "is a constant")
  expect_error(mapped(fig_aes(`Time (h)`, tidyselect::everything())), "calculation")
  expect_error(fig_aes(colour = DV), "`colour` is none of")
  expect_error(fig_aes(x = DV, x = DV), "gives `x` twice")
  expect_error(fig_aes(DV, DV, DV), "name what each column")
  expect_output(print(fig_aes(x = hour, label = caption)), "<mapping x = hour, label = caption>")
})

test_that("a table keeps its numbers, text, factors, units and missing values", {
  data <- data.frame(ID = c("001", "002", NA), T = c(0.1, NA, 1 / 3), ARM = factor(c("low", "high", "low"), levels = c("low", "high", "none")),
    FLAG = c(TRUE, FALSE, NA), N = c(1L, NA, 3L))
  fig <- mantra_figure(data, units = c(T = "h"), roles = c(subject = "ID"))
  back <- figure_table(fig)
  expect_identical(back$ID, data$ID)
  expect_identical(back$T, data$T)
  expect_identical(back$ARM, data$ARM)
  expect_identical(back$FLAG, factor(c("TRUE", "FALSE", NA)))
  expect_identical(back$N, c(1, NA, 3))
  # And through a file.
  path <- withr::local_tempfile(fileext = ".json")
  writeLines(as.character(fig), path, useBytes = TRUE)
  again <- mantra_figure(path)
  expect_identical(figure_table(again), figure_table(fig))
  listed <- figure_tables(again)
  expect_identical(listed$type, c("text", "number", "category", "category", "number"))
  expect_identical(listed$missing, c(1L, 1L, 0L, 1L, 1L))
  expect_identical(listed$unit[[2]], "h")
  expect_identical(listed$role[[1]], "subject")
  # A table taken out, changed and put back keeps its units and roles.
  back$LOG <- log(back$T)
  more <- figure_add_table(fig, back, id = "log")
  expect_identical(subset(figure_tables(more), table == "log" & column == "T")$unit, "h")
  expect_identical(subset(figure_tables(more), table == "log" & column == "ID")$role, "subject")
})

test_that("numbers are written so that the same double is read", {
  hard <- c(0.1, 1 / 3, 1e-300, 123456789012345678, 0.30000000000000004, -5e-324, 1071.8350000000001, pi * 1e10, 0)
  expect_identical(as.numeric(jsonlite::fromJSON(mantralite:::cells_json(mantralite:::as_cells(hard)))), hard)
  expect_identical(mantralite:::cells_json(mantralite:::as_cells(c(1.5, NA, 2))), "[1.5, null, 2]")
})

test_that("columns that cannot be drawn are refused with advice", {
  expect_error(mantra_figure(data.frame(D = Sys.Date())), "column `D` of `data` is a date: .*difftime")
  expect_error(mantra_figure(data.frame(D = as.difftime(1, units = "hours"))), "as.numeric\\(x, units")
  nested <- data.frame(A = 1:2)
  nested$L <- list(1, 2)
  expect_error(mantra_figure(nested), "a list or a matrix")
  expect_warning(mantra_figure(data.frame(A = c(1, Inf))), "1 infinite value of `A` cannot be drawn and is kept as missing")
  expect_error(mantra_figure(stats::setNames(data.frame(1, 2), c("A", "A"))), "more than one column named `A`")
  expect_error(mantra_figure(data.frame(A = 1), units = c(B = "h")), "`units`: the table `data` has no column named `B`")
  expect_error(mantra_figure(data.frame(A = 1), roles = c(person = "A")), "`roles` is a named vector")
  expect_error(mantra_figure(3), "takes a data frame, a CSV file, or a figure specification")
  expect_error(mantra_figure("nowhere.json"), "there is no file")
  expect_error(mantra_figure("{\"a\": "), "not JSON")
  expect_error(mantra_figure(list(schema_version = "mantra.fit/v1")), "this is not a figure specification")
  expect_error(mantra_figure(built_spec(), units = c(x = "h")), "a specification has its tables")
  expect_error(figure_points(list(), fig_aes(a, b)), "is a figure from `mantra_figure\\(\\)`")
})

test_that("a CSV keeps identifiers as text", {
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("ID,TIME,DV,LONG,NOTE", "001,0.5,+1.5,1234567890123456789,", "002,.25,NA,1,x"), path)
  table <- figure_table(mantra_figure(path, table = "obs"))
  expect_identical(table$ID, c("001", "002"))
  expect_identical(table$TIME, c(0.5, 0.25))
  expect_identical(table$DV, c(1.5, NA))
  expect_identical(table$LONG, c("1234567890123456789", "1"))
  expect_identical(table$NOTE, c(NA, "x"))
  expect_identical(spec_of(mantra_figure(path))$provenance$sources[[1]]$kind, "csv")
})

test_that("two tables on different grids are drawn without joining them", {
  grid <- data.frame(t = seq(0, 12, by = 0.5), lo = 1, hi = 2)
  seen <- data.frame(time = c(1, 7.25), dv = c(1.5, 1.2))
  fig <- mantra_figure(grid, table = "simulated") |>
    figure_ribbon(fig_aes(t, ymin = lo, ymax = hi), interval = fig_interval("90% of simulations", level = 0.9), role = "simulated_statistic") |>
    figure_add_table(seen, id = "observed") |>
    figure_points(fig_aes(time, dv), table = "observed", role = "observed")
  expect_identical(figure_layers(fig)$rows, c(25L, 2L))
  expect_identical(figure_table(fig, "observed")$time, seen$time)
  expect_true(figure_check(fig, native = FALSE)$passed)
})

results <- data.frame(ID = rep(c("001", "002"), each = 4), TIME = rep(c(0, 2), 4), DVID = rep(rep(c("PK", "PD"), each = 2), 2), DV = 1:8)
results$SERIES <- paste(results$ID, results$DVID)

test_that("a line that joins participants or endpoints gives a warning", {
  fig <- mantra_figure(results, roles = c(subject = "ID", endpoint = "DVID"))
  expect_warning(figure_line(fig, fig_aes(TIME, DV)), "one line joins several values of `ID`")
  expect_warning(grouped <- figure_line(fig, fig_aes(TIME, DV, group = ID)), "joins several values of `DVID`")
  expect_no_warning(figure_line(fig, fig_aes(TIME, DV, group = SERIES)))
  # A panel for each endpoint keeps them apart too.
  expect_no_warning(apart <- figure_facet(grouped, cols = DVID))
  expect_identical(nrow(figure_check(apart, native = FALSE)$warnings), 0L)
  expect_identical(figure_check(grouped, native = FALSE)$warnings$layer, "line")
  # Without roles, a line that starts over is the sign.
  expect_warning(figure_line(mantra_figure(results), fig_aes(TIME, DV)), "its `x` goes back")
  expect_no_warning(figure_line(mantra_figure(book_visits()), fig_aes(hour, P01)))
})

test_that("panels survive JSON, and a table without the column is named", {
  fig <- mantra_figure(results, table = "results") |>
    figure_points(fig_aes(TIME, DV), role = "observed") |>
    figure_facet(cols = DVID, scales = "free_y", labels = c(DVID = "Endpoint"), levels = list(DVID = c("PD", "PK")))
  facet <- list(kind = "grid", cols = list(column = "DVID", label = "Endpoint", levels = list("PD", "PK")), scales = "free_y", empty = "show")
  expect_identical(spec_of(fig)$facet, facet)
  again <- mantra_figure(as.character(fig))
  expect_identical(spec_of(again)$facet, facet)
  expect_identical(figure_table(again)$DVID, results$DVID)
  with_line <- figure_add_table(fig, data.frame(t = c(0, 2), limit = 3), id = "limit")
  expect_warning(figure_line(with_line, fig_aes(t, limit), table = "limit"), "its table `limit` has no column `DVID`, so it is drawn in every panel")
  # A reference is meant for every panel.
  expect_no_warning(figure_reference(fig, y = 3))
  wrapped <- figure_facet(fig, wrap = c(ID, DVID), columns = 3)
  expect_identical(spec_of(wrapped)$facet$columns, 3L)
  expect_identical(spec_of(mantra_figure(as.character(wrapped)))$facet, spec_of(wrapped)$facet)
  expect_null(spec_of(figure_facet(wrapped))$facet)
  expect_error(figure_facet(fig, cols = TIME), "`TIME` is a number column: make it a factor")
  expect_error(figure_facet(fig, cols = DVID, levels = list(DVID = "PK")), "`PD` of `DVID` is not one of the facet's levels")
  expect_error(figure_facet(fig, cols = DVID, wrap = ID), "give `wrap`, or")
  expect_error(figure_facet(fig, cols = DVID, columns = 2), "`columns` goes with `wrap`")
  noted <- figure_annotate(fig, "n = 4", panel = c(DVID = "PK")) |> figure_annotate("here", x = 1, y = 2, panel = c(DVID = "PD"))
  expect_identical(spec_of(noted)$panel_notes, list(list(panel = list(list("DVID", "PK")), text = "n = 4")))
  expect_identical(spec_of(noted)$annotations[[1]]$panel, list(list("DVID", "PD")))
  expect_error(figure_annotate(fig, "x", panel = c(DVID = "ECG")), "`ECG` is no level of `DVID`")
  expect_error(figure_annotate(fig, "x"), "say which `panel`")
  expect_error(figure_annotate(fig, "x", x = 1), "give both")
  expect_null(spec_of(figure_labels(noted, panel_notes = NULL, annotations = NULL))$annotations)
})

test_that("axes take what the columns say until they are set", {
  data <- data.frame(arm = factor(c("low", "high"), levels = c("low", "high")), dv = c(1, 10))
  attr(data$dv, "label") <- "Concentration"
  fig <- mantra_figure(data, units = c(dv = "mg/L")) |> figure_points(fig_aes(arm, dv))
  expect_identical(spec_of(fig)$x, list(kind = "discrete", label = "arm", levels = list("low", "high")))
  expect_identical(spec_of(fig)$y, list(kind = "continuous", label = "Concentration", unit = "mg/L"))
  expect_identical(spec_of(figure_y(fig, "DV"))$y$label, "DV")
  expect_identical(spec_of(figure_x(fig, levels = c("high", "low")))$x$levels, list("high", "low"))
  expect_error(figure_x(fig, levels = "high"), "`low` is not a level of the scale")
  expect_error(figure_x(fig, transform = "log10"), "`arm` is a category column on a continuous scale")
  expect_warning(figure_y(fig, unit = "ng/mL"), "its values are still in mg/L|values are still in mg/L")
  log <- figure_y(fig, transform = "log10", limits = c(0.1, 100), breaks = 1, reverse = TRUE)
  expect_identical(spec_of(log)$y[c("transform", "limits", "breaks", "reverse")], list(transform = "log10", limits = list(0.1, 100L), breaks = list(1L), reverse = TRUE))
  expect_null(spec_of(figure_y(log, limits = NULL))$y$limits)
  expect_error(figure_y(log, limits = c(0, 1)), "outside what a log10 axis can show")
  expect_error(figure_y(fig, limits = c(2, 1)), "from the lower to the higher")
  expect_error(figure_y(fig, levels = "a", limits = c(0, 1)), "an axis with `levels` has no `limits`")
  # A numeric column and a text column do not share an axis.
  both <- figure_add_table(fig, data.frame(n = 1, dv = 2), id = "other")
  expect_error(figure_points(both, fig_aes(n, dv), table = "other"), "`n` is a number column on a discrete scale")
})

test_that("a mapped fill has its scale, set or not", {
  data <- data.frame(x = 1:3, y = 1:3, arm = c("a", "b", "a"), z = c(-1, 0, 2))
  fig <- mantra_figure(data)
  by_arm <- figure_points(fig, fig_aes(x, y, fill = arm))
  expect_identical(spec_of(by_arm)$fill, list(kind = "discrete", label = "arm", levels = list("a", "b")))
  expect_identical(spec_of(figure_fill(by_arm, levels = c("b", "a")))$fill$levels, list("b", "a"))
  by_z <- figure_points(fig, fig_aes(x, y, fill = z))
  expect_identical(spec_of(by_z)$fill, list(kind = "continuous", label = "z", palette = "sequential"))
  around <- figure_fill(by_z, "Change", palette = "diverging", midpoint = 0)
  expect_identical(spec_of(around)$fill, list(kind = "continuous", label = "Change", palette = "diverging", midpoint = 0L))
  expect_error(figure_fill(by_z, midpoint = 0), "goes with `palette = \"diverging\"`")
  expect_error(figure_fill(by_z, levels = c("a", "b")), "a number column on a discrete fill scale")
  expect_null(spec_of(figure_update(by_z, "point", mapping = fig_aes(fill = NULL)))$fill)
})

test_that("a layer is changed in the parts that are given", {
  cohort <- book_cohort()
  renamed <- figure_update(cohort, "range", id = "band", name = "Range", opacity = 0.5)
  expect_identical(layer_order(renamed), c("band", "center", "individual"))
  expect_identical(renamed$spec$layers[[1]]$mapping, cohort$spec$layers[[1]]$mapping)
  expect_null(figure_update(renamed, "band", opacity = NULL)$spec$layers[[1]]$opacity)
  expect_warning(figure_update(cohort, "range", mapping = fig_aes(ymax = median)), "its interval still says")
  expect_warning(figure_update(cohort, "range", interval = fig_interval("Central 90%", level = 0.9)), "a label does not recalculate them")
  stepped <- figure_update(cohort, "center", geom = "step", direction = "vh")
  expect_identical(stepped$spec$layers[[2]]$geom, list(kind = "step", direction = "vh"))
  expect_identical(figure_update(stepped, "center", geom = "line")$spec$layers[[2]]$geom, list(kind = "line"))
  expect_error(figure_update(figure_reference(cohort, y = 1), "reference", mapping = fig_aes(hour, P01)), "`reference` is a reference")
  described <- figure_update(cohort, "center", stat = fig_stat("median", algorithm = "stats::median()", n = 30), position = fig_position("jitter", width = 0.1, seed = 1))
  layer <- spec_of(described)$layers[[2]]
  expect_identical(layer$stat, list(transform = "median", algorithm = "stats::median()", parameters = list(n = 30L)))
  expect_identical(layer$position$kind, "jitter")
  expect_error(figure_update(cohort, "center", stat = "median"), "`stat` is made by `fig_stat\\(\\)`")
  expect_error(fig_stat("median", 3), "string")
  expect_error(fig_interval("x", level = 80), "between 0 and 1")
  expect_error(fig_interval("x", qualification = "unqualified"), "needs a `reason`")
  expect_identical(fig_interval("x", qualification = "unqualified", reason = "2 draws failed")$qualification$reason, "2 draws failed")
})

test_that("a layer that another belongs to is not removed, and a rename reaches both", {
  fig <- book_dots() |>
    figure_error_bars(fig_aes(hour, ymin = p10, ymax = p90), id = "bars", interval = central_80(), attached_to = "individual")
  expect_error(figure_remove(fig, "individual"), "`individual` is not removed: `bars` belongs to it")
  renamed <- figure_update(fig, "individual", id = "p01")
  expect_identical(renamed$spec$layers[[2]]$attached_to, "p01")
  expect_identical(layer_order(figure_remove(figure_update(fig, "bars", attached_to = NULL), "individual")), "bars")
})

test_that("layers move, and references stand where they are put", {
  cohort <- book_cohort()
  expect_identical(layer_order(figure_move(cohort, "range", to = "top")), c("center", "individual", "range"))
  expect_identical(layer_order(figure_move(cohort, "individual", to = "bottom")), c("individual", "range", "center"))
  expect_identical(layer_order(figure_move(cohort, "range", after = "center")), c("center", "range", "individual"))
  expect_identical(layer_order(figure_move(cohort, "individual", after = "range")), c("range", "individual", "center"))
  expect_identical(layer_order(figure_move(cohort, "range", before = "individual")), c("center", "range", "individual"))
  expect_error(figure_move(cohort, "range"), "give one of")
  expect_error(figure_move(cohort, "range", before = "range"), "beside itself")
  line <- function(...) spec_of(figure_reference(cohort, ...))$layers[[4]]$geom$line
  expect_identical(line(y = 1.5), list(kind = "horizontal", y = 1.5))
  expect_identical(line(identity = TRUE), list(kind = "identity"))
  expect_identical(line(slope = 2), list(kind = "line", intercept = 0L, slope = 2L))
  expect_identical(line(band = c(1, 2)), list(kind = "vertical_band", from = 1L, to = 2L))
  expect_error(figure_reference(cohort, band = c(2, 1)), "from the lower end")
  expect_error(figure_reference(cohort, x = 1, y = 1), "give one of")
  expect_error(figure_points(cohort, fig_aes(hour, P01), before = "range", after = "range"), "`before` or `after`")
})

test_that("a replaced table names its layers and unused columns are removed on request", {
  cohort <- book_cohort()
  visits <- book_visits()
  expect_error(figure_add_table(cohort, visits, id = "visits"), "already a table `visits`, drawn by the layers `range`, `center`, `individual`")
  expect_message(shorter <- figure_add_table(cohort, visits[1:3, ], id = "visits", replace = TRUE), "replaced for the layers")
  expect_identical(figure_layers(shorter)$rows, rep(3L, 3L))
  expect_error(figure_add_table(cohort, visits[, 1:3], id = "visits", replace = TRUE), "has no column `p90`, `P01`")

  private <- visits
  private$NOTE <- "private"
  private$WHO <- "P01"
  fig <- mantra_figure(private, roles = c(subject = "WHO")) |> figure_points(fig_aes(hour, P01))
  expect_identical(names(figure_table(figure_prune(fig))), c("hour", "P01", "WHO"))
  expect_identical(names(figure_table(figure_prune(fig, identity = TRUE))), c("hour", "P01"))
  expect_identical(names(figure_table(figure_prune(fig, columns = "NOTE"))), c("hour", "p10", "median", "p90", "P01", "WHO"))
  expect_error(figure_prune(fig, columns = "hour"), "`hour` of `data` is drawn by `point`")
  expect_error(figure_prune(fig, columns = "nope"), "there is no column `nope`")
  spare <- figure_add_table(fig, visits, id = "spare")
  expect_identical(unique(figure_tables(figure_prune(spare))$table), "data")
})

test_that("parts without a function of their own are kept", {
  spec <- jsonlite::fromJSON(built_spec(), simplifyVector = FALSE)
  spec$extensions <- list(list(capability = "x", required = FALSE, payload = list(limits = 3L, empty = structure(list(), names = character()))))
  spec$layers[[1]]$occlude <- TRUE
  spec$facet <- list(kind = "wrap", columns = 2L, variables = list(list(column = "subject", label = "Subject", levels = list("P01"))))
  text <- as.character(jsonlite::toJSON(spec, auto_unbox = TRUE, digits = NA, null = "null"))
  fig <- mantra_figure(text)
  kept <- function(figure) spec_of(figure)[c("extensions", "facet", "notes", "x", "y")]
  expect_identical(kept(fig), spec[c("extensions", "facet", "notes", "x", "y")])
  expect_identical(kept(figure_update(fig, "l1", name = "Other")), kept(fig))
  expect_true(spec_of(figure_move(fig, "l0", to = "top"))$layers[[3]]$occlude)
  # A 3-D scene takes other names and another order, and no new layer.
  spec$scene <- list(camera = list(azimuth_deg = 30L))
  spec$facet <- NULL
  scene <- mantra_figure(as.character(jsonlite::toJSON(spec, auto_unbox = TRUE, digits = NA)))
  expect_error(figure_points(scene, fig_aes(x, y), table = "t0"), "3-D scene")
  expect_error(figure_facet(scene, cols = subject), "3-D scene")
  expect_identical(spec_of(figure_update(scene, "l0", name = "Seen"))$scene, spec$scene)
  spec$layers[[1]]$geom <- list(kind = "vector")
  arrows <- mantra_figure(as.character(jsonlite::toJSON(spec, auto_unbox = TRUE, digits = NA)))
  expect_error(figure_update(arrows, "l0", mapping = fig_aes(x = y)), "whose meaning its builder states")
})

test_that("the code of a figure builds it again in a new environment", {
  visits <- book_visits()
  visit8 <- subset(visits, hour == 8)
  visit8$caption <- "here"
  dots <- mantra_figure(visits, table = "visits", title = "A \"quoted\" title", units = c(hour = "h")) |>
    figure_points(fig_aes(hour, P01), id = "p") |>
    figure_line(fig_aes(hour, median), stat = fig_stat("median", n = 30), before = fig_layer(geom = "point")) |>
    figure_ribbon(fig_aes(hour, ymin = p10, ymax = p90), interval = fig_interval("80%", level = 0.8, qualification = "unqualified", reason = "few"), before = "line") |>
    figure_add_table(visit8, id = "at-eight") |>
    figure_text(fig_aes(hour, P01, label = caption), table = "at-eight", position = fig_position("dodge", width = 1)) |>
    figure_reference(band = c(1, 2), name = "Window") |>
    figure_labels(notes = c("one", "two"), analysis = "visits") |>
    figure_annotate("first", x = 0.5, y = 1 / 3) |>
    figure_x(breaks = c(0, 6, 12)) |>
    figure_update("text", mapping = fig_aes(label = caption), opacity = 0.5) |>
    figure_prune()
  code <- figure_code(dots)
  expect_match(code, "^mantra_figure\\(\\s*visits,\\s*table = \"visits\"")
  again <- eval(parse(text = code), list2env(list(visits = visits, visit8 = visit8), parent = globalenv()))
  expect_identical(as.character(again), as.character(dots))
  # Other names for the data.
  path <- extdata("figure/profile.csv")
  named <- figure_code(book_cohort(), source = path)
  expect_identical(spec_of(eval(parse(text = named)))$tables, spec_of(book_cohort())$tables)
  expect_match(figure_code(dots, tables = list(`at-eight` = "eight.csv")), "figure_add_table(\"eight.csv\", id = \"at-eight\")", fixed = TRUE)
  expect_error(figure_code(dots, tables = list(other = "x.csv")), "no table `other` was added")
  panels <- mantra_figure(results) |> figure_points(fig_aes(TIME, DV, fill = ID)) |> figure_fill(levels = c("002", "001")) |>
    figure_facet(wrap = c(DVID, ID), columns = 2, levels = list(DVID = c("PD", "PK"))) |> figure_annotate("n", panel = c(DVID = "PK", ID = "001"))
  expect_identical(as.character(eval(parse(text = figure_code(panels)))), as.character(panels))
})

test_that("edits are repeated on another figure, or refused by name", {
  marked <- marked_figure(mantra_figure(built_spec()))
  other <- sub("1.1096356547748998", "1.2", built_spec(), fixed = TRUE)
  again <- figure_reapply(marked, to = other)
  expect_identical(layer_order(again), layer_order(marked))
  expect_identical(figure_table(again, "t1")$y[[2]], 1.2)
  expect_identical(length(again$edits), 3L)
  without <- jsonlite::fromJSON(built_spec(), simplifyVector = FALSE)
  without$layers[[2]] <- NULL
  expect_error(figure_reapply(marked, to = without), "edit 1, `figure_duplicate\\(.*there is no layer with role = predicted, geom = line")
  shorter <- figure_reapply(book_cohort(), to = book_visits()[1:4, ])
  expect_identical(figure_layers(shorter)$rows, rep(4L, 3L))
  expect_error(figure_reapply(marked, to = book_visits()), "started from a specification")
})

test_that("a figure prints what it holds", {
  expect_output(print(mantra_figure()), "no layers yet")
  expect_output(print(book_cohort()), "visits \\(6 rows, 5 columns\\).*`range`: ribbon, distribution from `visits`.*5 edits made")
  expect_identical(nrow(figure_layers(mantra_figure())), 0L)
  expect_error(figure_points(mantra_figure(), fig_aes(a, b)), "the figure has no table")
  expect_identical(mantra_figure(title = "Blank")$spec$title, "Blank")
  expect_identical(spec_of(figure_labels(mantra_figure(built_spec(), title = "Other"), aspect = "equal"))[c("title", "aspect")], list(title = "Other", aspect = "equal"))
  expect_error(figure_labels(book_dots(), title = NULL), "a figure has a title")
})

test_that("steps, bars, rectangles and segments are layers like the others", {
  spans <- data.frame(from = c(0, 2), to = c(2, 6), low = c(0, 0), high = c(3, 5), group = c("a", "b"))
  fig <- mantra_figure(spans, title = "Spans") |>
    figure_rects(fig_aes(xmin = from, xmax = to, ymin = low, ymax = high), id = "window", role = "reference") |>
    figure_segments(fig_aes(x = from, y = low, xend = to, yend = high), id = "slope", role = "reference") |>
    figure_step(fig_aes(from, high), id = "dose", role = "observed", direction = "vh") |>
    figure_bars(fig_aes(from, high), id = "height", role = "observed", width = 0.5)
  layers <- spec_of(fig)$layers
  expect_identical(vapply(layers, function(layer) layer$geom$kind, ""), c("rect", "segment", "step", "bar"))
  expect_identical(layers[[3]]$geom$direction, "vh")
  expect_identical(layers[[4]]$geom$width, 0.5)
  expect_true(figure_check(fig, native = FALSE)$passed)
  expect_error(figure_step(fig, fig_aes(from, high), direction = "up"), "`direction` is one of")
  expect_error(figure_bars(fig, fig_aes(from, high), width = "wide"), "`width` is one number")
  expect_error(figure_layer(fig, "reference", fig_aes(from, high)), "figure_reference\\(\\)")
})

test_that("each broken rule of a specification is found at its own path", {
  found <- function(change, spec = spec_of(book_dots())) {
    problems <- figure_check(change(spec), native = FALSE)$problems
    stats::setNames(problems$message, problems$path)
  }
  layer <- function(...) function(spec) { spec$layers[[1]] <- utils::modifyList(spec$layers[[1]], list(...)); spec }
  expect_match(found(function(spec) { spec$tables[[2]] <- spec$tables[[1]]; spec })[["tables[1]"]], "duplicate table id `visits`")
  expect_match(found(function(spec) { spec$tables[[1]]$columns[[2]] <- spec$tables[[1]]$columns[[1]]; spec })[["tables[0].columns[1]"]], "duplicate column `hour`")
  expect_match(found(function(spec) { spec$layers[[2]] <- spec$layers[[1]]; spec })[["layers[1]"]], "duplicate layer id `individual`")
  expect_match(found(layer(table = "elsewhere"))[["layers[0]"]], "no table `elsewhere`")
  expect_match(found(function(spec) { spec$layers[[1]]$table <- NULL; spec })[["layers[0]"]], "a point layer needs a table")
  expect_match(found(layer(geom = list(kind = "reference")))[["layers[0]"]], "a reference line reads no table")
  expect_match(found(layer(mapping = list(y = "P99")))[["layers[0].mapping.y"]], "table `visits` has no column `P99`")
  expect_match(found(layer(attached_to = "gone"))[["layers[0].attached_to"]], "no layer `gone`")
  expect_match(found(layer(opacity = 0, outline_opacity = 0))[["layers[0]"]], "both fully transparent")
  facet <- list(kind = "grid", cols = list(column = "site", label = "Site", levels = list("A")), scales = "fixed", empty = "show")
  expect_match(found(function(spec) { spec$facet <- facet; spec })[["facet"]], "no table carries the facet column `site`")

  groups <- spec_of(mantra_figure(data.frame(group = factor(c("a", "b")), value = 1:2)) |> figure_points(fig_aes(group, value), id = "values", role = "observed"))
  expect_match(found(function(spec) { spec$tables[[1]]$columns[[1]]$values$codes[[2]] <- 7L; spec }, groups)[["tables[0].columns[0]"]], "a code of `group` has no level")
  expect_match(found(layer(mapping = list(x_offset = "group")), groups)[["layers[0].mapping.x_offset"]], "an offset is a number")
  expect_match(found(function(spec) { spec$aspect <- "equal"; spec }, groups)[["aspect"]], "needs continuous scales")
  uneven <- found(function(spec) { spec$aspect <- "equal"; spec$y$transform <- "log10"; spec })
  expect_match(uneven[["aspect"]], "one transform on both axes")
})

test_that("axes, scales and panels refuse what they cannot show", {
  dots <- book_dots()
  expect_error(figure_x(figure_x(dots, limits = c(0, 12)), levels = c("a", "b")), "the x axis is numeric")
  expect_error(figure_x(dots, limits = c(0, 5, 10)), "`limits` is 2 numbers")
  expect_error(figure_x(dots, breaks = "0"), "`breaks` holds numbers")
  expect_error(figure_x(dots, reverse = "yes"), "`reverse` is TRUE or FALSE")
  groups <- data.frame(group = factor(c("a", "b")), site = c("A", "B"), value = 1:2)
  fig <- figure_points(mantra_figure(groups), fig_aes(group, value), role = "observed")
  expect_error(figure_x(fig, levels = c("a", "a")), "each once")
  ordered <- figure_x(fig, levels = factor("b", levels = c("b", "a")))
  expect_identical(unlist(spec_of(ordered)$x$levels), c("b", "a"))
  expect_null(figure_x(ordered, levels = NULL)$spec$x$levels)
  filled <- mantra_figure(groups) |> figure_bars(fig_aes(group, value, fill = site), role = "observed")
  expect_error(figure_fill(filled, levels = c("A", "B"), limits = c(0, 1)), "a colour scale with `levels` has no `limits`")
  expect_error(figure_fill(figure_fill(dots, palette = "sequential"), levels = "A"), "the colour scale is numeric")
  expect_error(figure_facet(fig, cols = c(site, group)), "`cols` takes one column")
  expect_error(figure_facet(fig, cols = site, labels = c(group = "Group")), "named by the columns `site`")
  expect_error(figure_facet(fig, wrap = site, columns = 1.5), "`columns` is a whole number")
  expect_error(figure_labels(dots, notes = 3), "`notes` holds strings")
  expect_error(figure_labels(dots, annotations = "here"), "figure_annotate\\(\\)")
  expect_identical(figure_labels(dots), dots)
  expect_error(figure_annotate(dots, "note", panel = c(site = "A")), "the figure has no panels")
  expect_error(figure_annotate(figure_facet(fig, cols = site), "note", panel = c(group = "a")), "`panel` names a level of each of `site`")
})

test_that("arguments of the wrong kind are refused by name", {
  dots <- book_dots()
  expect_error(figure_points(dots, list(x = "hour")), "`mapping` is made by `fig_aes\\(\\)`")
  expect_error(figure_points(dots, fig_aes(x = hour, y = starts_with("p"))), "`y` takes one column; this selects")
  expect_error(figure_points(dots, fig_aes(x = hour, y = starts_with("z"))), "this selects none")
  expect_error(fig_interval("An interval", reason = "few draws"), "`reason` goes with")
  expect_error(fig_stat("smooth", "loess", 30), "every setting has a name")
  expect_error(fig_stat("smooth", n = NA), "a setting is a number")
  expect_error(figure_add_table(dots, 1:3, id = "more"), "`data` is a data frame or the path")
  expect_error(figure_prune(dots, columns = 2), "`columns` holds column names")
  expect_error(mantra_figure(data.frame()), "has no columns")
  expect_error(mantra_figure(data.frame(A = 1), units = "h"), "`units` is a named vector")
  expect_error(mantra_figure(data.frame(A = 1), roles = c(subject = "B")), "`roles`: the table `data` has no column named `B`")
  expect_error(mantra_figure(data.frame(A = as.raw(1))), "of class `raw`")
})
