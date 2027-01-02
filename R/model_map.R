# Copied from mantra-r `R/model_map.R` by tools/sync-upstream.R; do not edit. Change it in mantra-r
# and run `just sync`. `tools/UPSTREAM` names the commit.

# The columns of each table of `mantra.model-map-tables/v1alpha2`, in the order the binary writes
# them. A test holds them to the schema (`schemas/model-map-tables.schema.json`).
model_map_table_columns <- list(
  nodes = c("index", "id", "role", "label", "unit", "equation", "provenance"),
  node_details = c("owner", "ordinal", "text"),
  node_reads = c("node", "ordinal", "id"),
  relations = c(
    "id", "display_id", "kind", "source", "target", "row", "column", "equation", "provenance"
  ),
  relation_reads = c("relation", "ordinal", "id"),
  annotations = c("owner", "code", "text"),
  omissions = c("code", "reason"),
  dependency_inputs = c("index", "id", "role", "label"),
  dependency_input_details = c("owner", "ordinal", "text"),
  dependency_reads = c("input", "consumer", "row", "column"),
  dependency_via = c("input", "consumer", "ordinal", "individual_parameter")
)

model_map_table_header <- c(
  "schema_version", "map_schema_version", "scientific_model", "semantic_hash", "component",
  "component_kind", "profile", "direction"
)

#' Read the tables of a model map into data frames
#'
#' Turns the result of `mantra_model_show(model, view = "map", format = "tables")`
#' (`mantra.model-map-tables/v1alpha2`) into data frames of nodes, relations, reads, details,
#' annotations, omissions and dependencies. Join the tables by id: `relations$source` and
#' `relations$target` name `nodes$id`, and the `node` or `relation` column of a read names the
#' owner. A `null` is `NA`, and an empty table keeps its columns. The schema, model, semantic
#' hash, component, profile and direction are attributes of the list. Rows keep the order of the
#' command.
#' @param x A `mantra_result` of `mantra_model_show(..., view = "map", format = "tables")`, or
#'   the JSON text of a tables document.
#' @return A named list of data frames, of class `mantra_model_map_tables`.
#' @export
mantra_model_map_tables <- function(x) {
  text <- if (inherits(x, "mantra_result")) attr(x, "json", exact = TRUE) else x
  if (!is.character(text) || length(text) != 1L) {
    stop("`x` is not a model map's tables: give the result of ",
      "`mantra_model_show(model, view = \"map\", format = \"tables\")`",
      call. = FALSE
    )
  }
  document <- jsonlite::fromJSON(text, simplifyVector = FALSE)
  schema <- document$schema_version
  if (!identical(schema, "mantra.model-map-tables/v1alpha2")) {
    stop(sprintf(
      "`x` is %s, not `mantra.model-map-tables/v1alpha2`: give the result of %s",
      if (is.null(schema)) "not a schema-versioned document" else sprintf("`%s`", schema),
      "`mantra_model_show(model, view = \"map\", format = \"tables\")`"
    ), call. = FALSE)
  }
  tables <- lapply(names(model_map_table_columns), function(name) {
    model_map_rows(document[[name]], model_map_table_columns[[name]], name)
  })
  names(tables) <- names(model_map_table_columns)
  for (field in model_map_table_header) {
    value <- document[[field]]
    attr(tables, field) <- if (is.null(value)) NA_character_ else value
  }
  class(tables) <- "mantra_model_map_tables"
  tables
}

model_map_rows <- function(rows, columns, name) {
  unknown <- setdiff(unique(unlist(lapply(rows, names))), columns)
  if (length(unknown) > 0L) {
    stop(sprintf(
      "the `%s` table has columns this package does not know (%s): update the R package",
      name, paste(unknown, collapse = ", ")
    ), call. = FALSE)
  }
  frame <- lapply(columns, function(column) {
    values <- lapply(rows, function(row) row[[column]])
    present <- Filter(Negate(is.null), values)
    if (length(present) == 0L) {
      return(rep(NA, length(rows)))
    }
    template <- if (all(vapply(present, is.numeric, TRUE))) NA_real_ else NA_character_
    vapply(values, function(value) if (is.null(value)) template else value, template)
  })
  names(frame) <- columns
  frame <- as.data.frame(frame, stringsAsFactors = FALSE, optional = TRUE)
  # Integer-valued columns (indices, ordinals, rows and columns) are integers.
  for (column in columns) {
    values <- frame[[column]]
    if (is.numeric(values) && all(is.na(values) | values == round(values))) {
      frame[[column]] <- as.integer(values)
    }
  }
  frame
}

#' @export
print.mantra_model_map_tables <- function(x, ...) {
  cat("<mantra model map tables>", attr(x, "scientific_model"), "\n")
  cat("  profile:", attr(x, "profile"), " component:", attr(x, "component"), "\n")
  for (name in names(x)) {
    cat(sprintf("  %-24s %d rows\n", name, nrow(x[[name]])))
  }
  invisible(x)
}
