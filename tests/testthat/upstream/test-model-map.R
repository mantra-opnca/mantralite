# Copied from mantra-r `tests/testthat/test-model-map.R` by tools/sync-upstream.R; do not edit. Change it in mantra-r
# and run `just sync`. `tools/UPSTREAM` names the commit.

test_that("a model map's tables are data frames joined by the map's ids", {
  root <- Sys.getenv("MANTRA_ROOT", unset = file.path("..", "..", ".."))
  model <- file.path(root, "fixtures", "one_compartment_oral.model.json")
  skip_if_not(file.exists(model))
  shown <- mantra_model_show(model, view = "map", format = "tables")
  tables <- mantra_model_map_tables(shown)
  expect_s3_class(tables, "mantra_model_map_tables")
  document <- jsonlite::fromJSON(attr(shown, "json", exact = TRUE), simplifyVector = FALSE)
  # One row per row the binary wrote, in its order, and nothing else.
  for (name in names(tables)) {
    expect_s3_class(tables[[name]], "data.frame")
    expect_equal(nrow(tables[[name]]), length(document[[name]]), info = name)
  }
  expect_identical(tables$nodes$id, vapply(document$nodes, `[[`, "", "id"))
  expect_identical(tables$relations$id, vapply(document$relations, `[[`, "", "id"))
  expect_type(tables$nodes$index, "integer")
  expect_type(tables$relations$row, "integer")
  # The ids are the join keys.
  expect_true(all(c(tables$relations$source, tables$relations$target) %in% tables$nodes$id))
  expect_true(all(tables$relation_reads$relation %in% tables$relations$id))
  expect_true(all(tables$node_details$owner %in% tables$nodes$id))
  # A dose modifier is a node with its `modify` relation; a `null` is `NA`.
  modify <- tables$relations[tables$relations$kind == "modify", ]
  expect_gt(nrow(modify), 0)
  expect_true(all(modify$source %in% tables$nodes$id[tables$nodes$role == "dose_modifier"]))
  expect_true(all(is.na(modify$equation)))
  # A table with no row keeps its columns.
  expect_equal(nrow(tables$dependency_reads), 0)
  expect_identical(names(tables$dependency_reads), c("input", "consumer", "row", "column"))
  expect_identical(attr(tables, "semantic_hash"), document$semantic_hash)
  expect_identical(attr(tables, "profile"), "structural")
  # The dependency profile fills the dependency tables, joined the same way.
  dependency <- mantra_model_map_tables(
    mantra_model_show(model, view = "map", format = "tables", profile = "dependency")
  )
  expect_identical(attr(dependency, "profile"), "dependency")
  expect_gt(nrow(dependency$dependency_reads), 0)
  expect_true(all(dependency$dependency_reads$input %in% dependency$dependency_inputs$id))
  expect_true(all(dependency$dependency_via$input %in% dependency$dependency_inputs$id))
  # The package's columns are the schema's.
  schema_path <- file.path(root, "schemas", "model-map-tables.schema.json")
  if (file.exists(schema_path)) {
    schema <- jsonlite::fromJSON(schema_path, simplifyVector = FALSE)
    for (name in names(tables)) {
      ref <- sub("^#/\\$defs/", "", schema$properties[[name]]$items[["$ref"]])
      expect_setequal(names(tables[[name]]), names(schema[["$defs"]][[ref]]$properties))
    }
    expect_setequal(
      c(names(tables), mantralite:::model_map_table_header), names(schema$properties)
    )
  }
  # Anything else is refused by name.
  expect_error(
    mantra_model_map_tables(mantra_model_show(model, format = "json")),
    "model-map-tables/v1alpha2"
  )
  expect_output(print(tables), "nodes")
})
