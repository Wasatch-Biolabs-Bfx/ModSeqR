# SQL-only counts and persistent recovery metadata for window analysis.
.window_num <- function(x) format(as.numeric(x), scientific = FALSE, trim = TRUE, digits = 16)
.window_integer <- function(x, name, maximum = 1e12) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x < 1 || x != floor(x) || x > maximum) {
    stop(name, " must be an integer between 1 and ", maximum, ".")
  }
  as.numeric(x)
}
.window_signature <- function(x) paste(as.character(serialize(x, NULL, version = 2)), collapse = "")
.window_init_catalog <- function(con) {
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS _modseqr_window_runs (
    run_id VARCHAR PRIMARY KEY, input_table VARCHAR, output_table VARCHAR,
    parameters VARCHAR, fingerprint VARCHAR, status VARCHAR,
    stage_schema VARCHAR, result_table VARCHAR, previous_table VARCHAR, error VARCHAR,
    coordinate_system VARCHAR DEFAULT '0-based-half-open;origin=0',
    created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP)")
  DBI::dbExecute(con, "ALTER TABLE _modseqr_window_runs ADD COLUMN IF NOT EXISTS result_signature VARCHAR")
  invisible(NULL)
}

.window_prepare_partition <- function(con, stage, src, part, raw, cnt, width, step, batch_size) {
  qi <- function(x) .mod_qi(con, x)
  qs <- function(x) .mod_qs(con, x)
  # Only an occupied-block directory is global. Cumulative counts are local to
  # each output batch, so no full-chromosome prefix sort is needed.
  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, sprintf(
      "CREATE OR REPLACE VIEW %s.source AS SELECT * FROM (%s) s WHERE sample_name=%s AND chrom=%s",
      stage, src, qs(part$sample_name), qs(part$chrom)
    ))
    if (is.null(batch_size)) {
      batch_size <- .mod_window_batch_size(con, paste0(stage, ".source"),
        as.numeric(width), as.numeric(step), length(cnt$labels_all) + 2)
    }
    # Scientific notation (e.g. 1e+05) creates a DOUBLE SQL literal, which
    # changes integer division and is invalid as a range() endpoint.
    batch_size <- .window_num(batch_size)
    DBI::dbWriteTable(con, DBI::Id(schema = gsub('"', "", stage), table = "specs"), data.frame(counts = cnt$select_counts_pos), overwrite = TRUE)
    DBI::dbExecute(con, sprintf(
      "CREATE TABLE %s.jobs AS WITH spans AS (
      SELECT DISTINCT GREATEST(0,(start::BIGINT-%s+%s)//%s)//%s AS lo,
        (start::BIGINT//%s)//%s AS hi FROM %s.source),
      limits AS (SELECT MAX(start::BIGINT)//%s AS last FROM %s.source)
      SELECT DISTINCT i*%s AS lo,LEAST((i+1)*%s-1,limits.last) AS hi,FALSE AS done
      FROM spans,LATERAL range(lo,hi+1) r(i),limits",
      stage, width, step, step, batch_size, step, batch_size, stage, step, stage, batch_size, batch_size
    ))
    DBI::dbExecute(con, sprintf("UPDATE %s.partitions SET prepared=TRUE WHERE id=%s", stage, .window_num(part$id)))
  })
}

.window_insert_batch <- function(con, stage, result, part, job, metrics, labels, width, step, minimum) {
  qi <- function(x) as.character(DBI::dbQuoteIdentifier(con, x))
  qs <- function(x) as.character(DBI::dbQuoteString(con, as.character(x)))
  lower <- job$lo * step
  upper <- job$hi * step + width
  diff <- paste(paste0("COALESCE(b.", qi(metrics), ",0) - COALESCE(a.", qi(metrics), ",0) AS ", qi(metrics)), collapse = ", ")
  fractions <- paste(paste0(qi(paste0(labels, "_counts")), " * 1.0 / num_calls AS ", qi(paste0(labels, "_frac"))), collapse = ", ")
  .mod_resource_guard()
  raw <- "call_code" %in% DBI::dbListFields(con, DBI::Id(schema = gsub('"', "", stage), table = "source"))
  count_cols <- paste0(labels, "_counts")
  # The source view contains only this sample/chromosome; selected-code counts
  # are prepared by the caller for raw input and cached counts otherwise.
  aggregate <- if (raw) paste("COUNT(*) AS num_calls,", DBI::dbReadTable(con, DBI::Id(schema = gsub('"', "", stage), table = "specs"))$counts) else paste(paste0("SUM(", qi(c("num_calls", count_cols)), ") AS ", qi(c("num_calls", count_cols))), collapse = ",")
  sums <- paste(paste0("SUM(", qi(metrics), ") OVER (ORDER BY start ROWS UNBOUNDED PRECEDING) AS ", qi(metrics)), collapse = ",")
  DBI::dbExecute(con, sprintf("CREATE OR REPLACE TABLE %s.prefix AS WITH positions AS (
    SELECT start,1::BIGINT AS num_sites,%s FROM %s.source WHERE start >= %s AND start < %s GROUP BY start)
    SELECT start,%s FROM positions ORDER BY start", stage, aggregate, stage, .window_num(lower), .window_num(upper), sums))
  sql <- sprintf(
    "INSERT INTO %s
    WITH p AS MATERIALIZED (
      (SELECT * FROM %s.prefix WHERE start < %s ORDER BY start DESC LIMIT 1)
      UNION ALL SELECT * FROM %s.prefix WHERE start >= %s AND start < %s),
    windows AS (SELECT i * %s AS lo, i * %s + %s AS hi FROM range(%s, %s) t(i)),
    counts AS (SELECT w.lo AS start, w.hi AS \"end\", %s FROM windows w
      ASOF LEFT JOIN p a ON w.lo > a.start
      ASOF LEFT JOIN p b ON w.hi > b.start)
    SELECT %s AS sample_name, %s AS chrom, start, \"end\", %s, %s
    FROM counts WHERE num_calls >= %s",
    result, stage, .window_num(lower), stage, .window_num(lower), .window_num(upper),
    .window_num(step), .window_num(step), .window_num(width), .window_num(job$lo), .window_num(job$hi + 1),
    diff, qs(part$sample_name), qs(part$chrom), paste(qi(metrics), collapse = ", "), fractions, .window_num(minimum)
  )
  DBI::dbExecute(con, sql)
  invisible(NULL)
}

# Deliberately after the batch transaction: tests can simulate an interruption
# at a durable boundary without changing the execution algorithm.
.window_batch_completed <- function(run_id, partition_id, completed) invisible(NULL)

#' Inspect window recovery and output versions
#' @param mod_db A mod_db object.
#' @param output_table Optional output name to inspect; NULL returns all runs.
#' @return A data frame of run IDs, status, result and previous table names,
#'   staging schema, coordinate convention, creation time and last error.
#' @export
get_mod_window_status <- function(mod_db, output_table = NULL) {
  mod_db <- .modhelper_connectDB(mod_db)
  con <- .get_con(mod_db)
  if (!DBI::dbExistsTable(con, "_modseqr_window_runs")) {
    return(data.frame())
  }
  where <- if (is.null(output_table)) "" else paste("WHERE output_table =", DBI::dbQuoteString(con, output_table))
  DBI::dbGetQuery(con, paste(
    "SELECT run_id, input_table, output_table, status, result_table,
    previous_table, stage_schema, coordinate_system, created_at, error FROM _modseqr_window_runs",
    where, "ORDER BY created_at, run_id"
  ))
}
