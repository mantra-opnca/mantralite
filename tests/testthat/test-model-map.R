# A model map's tables as data frames, which is mantra-r's code (R/model_map.R).

map_document <- function(...) {
  document <- list(schema_version = "mantra.model-map-tables/v1alpha2", scientific_model = "one-compartment",
    semantic_hash = "abc", component = "pk", profile = "structural",
    nodes = list(
      list(index = 0, id = "n0", role = "state", label = "Depot", unit = "mg", equation = NULL, provenance = "declared"),
      list(index = 1, id = "n1", role = "dose_modifier", label = "F", unit = NULL, equation = "THETA_F", provenance = "declared")
    ),
    relations = list(list(id = "r0", display_id = "1", kind = "modify", source = "n1", target = "n0",
      row = 0, column = 1, equation = NULL, provenance = "declared")),
    dependency_reads = list())
  jsonlite::toJSON(utils::modifyList(document, list(...)), auto_unbox = TRUE, null = "null")
}

test_that("each table has one row for each row written, the schema's columns and its types", {
  tables <- mantra_model_map_tables(as.character(map_document()))
  expect_s3_class(tables, "mantra_model_map_tables")
  expect_named(tables, names(model_map_table_columns))
  expect_identical(tables$nodes$id, c("n0", "n1"))
  expect_identical(tables$nodes$index, 0:1)
  # A null is NA, in a column of any type.
  expect_identical(tables$nodes$unit, c("mg", NA))
  expect_identical(tables$relations$row, 0L)
  expect_true(is.na(tables$relations$equation))
  # A table with no row keeps its columns, and so does one the document leaves out.
  expect_identical(dim(tables$dependency_reads), c(0L, 4L))
  expect_identical(names(tables$omissions), c("code", "reason"))
  expect_identical(attr(tables, "semantic_hash"), "abc")
  expect_identical(attr(tables, "direction"), NA_character_)
  expect_output(print(tables), "relations +1 rows")
})

test_that("a result is read by its bytes, and another document or an unknown column is refused by name", {
  result <- structure(list(), class = c("mantra_model_show", "mantra_result"), json = as.character(map_document()))
  expect_identical(nrow(mantra_model_map_tables(result)$nodes), 2L)
  expect_error(mantra_model_map_tables(list()), "not a model map's tables")
  expect_error(mantra_model_map_tables("{}"), "not a schema-versioned document")
  expect_error(mantra_model_map_tables('{"schema_version": "mantra.model/v1"}'), "`mantra.model/v1`, not")
  expect_error(mantra_model_map_tables(as.character(map_document(omissions = list(list(code = "a", colour = "red"))))),
    "`omissions` table has columns this package does not know \\(colour\\)")
})
