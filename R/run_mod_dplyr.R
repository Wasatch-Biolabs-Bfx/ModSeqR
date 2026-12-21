#' Execute an Expression on a DuckDB Table with Optional Materialization
#'
#' Connects to a DuckDB database, evaluates a user-supplied expression on a specified table,
#' and either collects the result into R or computes and stores it as a new table in the database.
#'
#' @param mod_db Path to the DuckDB database file (e.g., `"my_data.mod.db"`).
#' @param table_name Name of the table in the database to operate on.
#' @param expr A function taking one argument (`tbl_ref`) and returning a lazy `dplyr` expression.
#'   The table reference (`tbl_ref`) will be passed as a `tbl()` object connected to the database.
#' @param mode One of `"collect"` (default) or `"compute"`. If `"collect"`, the result is returned as
#'   a data frame in R. If `"compute"`, the result is stored as a new table in the database.
#' @param output_table Required if `mode = "compute"`. Name of the output table to create or overwrite
#'   with the result of `expr(tbl_ref)`.
#'
#' @param max_rows Maximum rows collected. Default NULL returns every row; collection
#'   still stops with an error if the result exceeds the R buffer allowance
#'   (\code{memory_mb}), so a large result is never silently truncated.
#' @param memory_mb R collection buffer allowance in MB.
#' @param allow_large Explicitly bypass the collection-memory guard.
#' @param dependencies All input table names used by expr, for lineage and validation.
#' @param resume,reuse,overwrite Resume a matching query, reuse validated results, or replace after success.
#' @return If \code{mode = "collect"}, returns a data frame directly. If \code{mode = "compute"},
#'   invisibly returns the \code{"mod_db"} object (connection closed). In compute mode,
#'   \code{last_result} is set to a tibble with columns \code{sample_name} and \code{n} if the
#'   output table contains a \code{sample_name} column, otherwise a single integer row count.
#'
#' @examples
#' \dontrun{
#' # Collect results of a filtered table into R
#' run_mod_dplyr(
#'   mod_db = "my_data.mod.db",
#'   table_name = "methylation_data",
#'   expr = function(tbl_ref) dplyr::filter(tbl_ref, score > 0.5),
#'   mode = "collect"
#' )
#'
#' # Store the filtered result in a new table inside the database
#' run_mod_dplyr(
#'   mod_db = "my_data.mod.db",
#'   table_name = "methylation_data",
#'   expr = function(tbl_ref) dplyr::filter(tbl_ref, score > 0.5),
#'   mode = "compute",
#'   output_table = "filtered_data"
#' )
#' }
#'
#' @importFrom DBI dbConnect dbDisconnect dbExecute dbListTables
#' @importFrom duckdb duckdb
#' @importFrom dplyr tbl collect compute
#'
#' @export

run_mod_dplyr <- function(
  mod_db, table_name, expr, mode = c("collect", "compute", "lazy"), output_table = NULL,
  max_rows = NULL, memory_mb = NULL, allow_large = FALSE, dependencies = table_name, resume = TRUE, reuse = TRUE, overwrite = TRUE
) {
  mode <- match.arg(mode)
  mod_db <- .modhelper_connectDB(mod_db)
  con <- .get_con(mod_db)
  if (identical(table_name, "calls")) .mod_assert_sources(con)
  result <- expr(dplyr::tbl(con, table_name))
  if (mode == "lazy") {
    return(result)
  }
  query <- as.character(dbplyr::sql_render(result))
  if (mode == "collect") {
    return(.mod_collect_query(con, query, max_rows, memory_mb, allow_large))
  }
  if (is.null(output_table)) stop("output_table must be provided when mode='compute'.")
  .mod_query(mod_db, table_name, output_table, query,
    kind = "dplyr", resume = resume, reuse = reuse,
    overwrite = overwrite, dependencies = dependencies
  )
}

#' Execute a query on a mod Database
#'
#' Connects to a DuckDB database, evaluates a user-supplied sql query and closes the database.
#'
#' @param mod_db Path to the DuckDB database file (e.g., `"my_data.mod.db"`).
#' @param query An sql query supported by the duckdb database framework.
#' @param affected_tables Changed input table names. NULL conservatively marks all managed outputs stale; character() declares no table changes.
#'
#' @return a mod_db object to allow piping
#'
#' @examples
#' \dontrun{
#' # Count the number of rows in the calls table
#' run_mod_sql(
#'   mod_db = "my_data.mod.db",
#'   query = "CREATE TABLE call_count AS SELECT COUNT(*) AS num_rows FROM calls;"
#' )
#' }
#'
#' @importFrom DBI dbExecute
#'
#' @export

run_mod_sql <- function(mod_db,
                        query, affected_tables = NULL) {
  start_time <- Sys.time()
  # Connect to the database
  mod_db <- .modhelper_connectDB(mod_db)

  dbExecute(.get_con(mod_db), query)
  con <- .get_con(mod_db)
  if (is.null(affected_tables)) {
    if (DBI::dbExistsTable(con, "_modseqr_runs")) DBI::dbExecute(con, "UPDATE _modseqr_runs SET status='stale' WHERE status='complete'")
    if (DBI::dbExistsTable(con, "_modseqr_window_runs")) DBI::dbExecute(con, "UPDATE _modseqr_window_runs SET status='stale' WHERE status='complete'")
  } else {
    for (name in affected_tables) .mod_stale_descendants(con, name)
  }

  end_time <- Sys.time()
  message("Query Finished. Time elapsed: ", end_time - start_time, "\n")

  invisible(mod_db)
}
