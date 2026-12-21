# Build connections read their inputs once. Retaining Parquet buffers here can
# grow RSS across otherwise streaming scans, and these caches do not spill.
.mod_configure_build <- function(con) {
  available <- DBI::dbGetQuery(con, "SELECT name FROM duckdb_settings()")$name
  for (setting in intersect(c("enable_external_file_cache", "parquet_metadata_cache"), available)) {
    DBI::dbExecute(con, paste("SET", setting, "=false"))
  }
  invisible(NULL)
}

# Infer the projected table's types from already-inspected headers, rather than
# binding the entire cohort for a LIMIT 0 scan. Zero-row UNIONs preserve DuckDB's
# widening rules for legacy files whose numeric/string types differ.
.mod_empty_calls_sql <- function(con, schema) {
  wanted <- names(.mod_ch3_types())
  if (!schema$has_read_position) wanted <- setdiff(wanted, "read_position")
  fields <- vapply(wanted, function(name) {
    types <- schema$types[[name]]
    if (!length(types)) stop("Missing required CH3 field or type: ", name)
    if (name %in% c("start", "end")) types <- "BIGINT"
    type <- types[1]
    if (length(types) > 1) {
      union_sql <- paste(sprintf("SELECT CAST(NULL AS %s) AS value", types), collapse = " UNION ALL ")
      type <- DBI::dbGetQuery(con, paste("DESCRIBE", union_sql))$column_type[1]
    }
    sprintf("CAST(NULL AS %s) AS %s", type, .mod_qi(con, name))
  }, character(1))
  paste("SELECT CAST(NULL AS VARCHAR) AS sample_name,", paste(fields, collapse = ","), "WHERE FALSE")
}

.mod_count_source_batches <- function(con, records, settings, batch_size) {
  DBI::dbExecute(con, "CREATE TEMP TABLE _modseqr_build_counts (sample_name VARCHAR,n BIGINT)")
  on.exit(DBI::dbExecute(con, "DROP TABLE _modseqr_build_counts"), add = TRUE)
  for (i in seq.int(1, nrow(records), by = batch_size)) {
    .mod_resource_guard()
    batch <- records[i:min(i + batch_size - 1, nrow(records)), , drop = FALSE]
    queries <- .mod_source_queries(con, batch, settings)
    DBI::dbExecute(con, paste0("INSERT INTO _modseqr_build_counts SELECT sample_name,COUNT(*) AS n FROM (",
                             paste(queries, collapse = " UNION ALL "), ") src GROUP BY sample_name"))
  }
  DBI::dbGetQuery(con, "SELECT sample_name,SUM(n)::BIGINT AS n FROM _modseqr_build_counts
                        GROUP BY sample_name ORDER BY sample_name")
}
