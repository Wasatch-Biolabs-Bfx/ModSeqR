#' Collect Table from DuckDB Database as Tibble
#'
#' This function connects to a DuckDB database and collects a specified table as a tibble.
#'
#' @param mod_db A list containing the database file path. This should be a valid "mod_db" class object.
#' @param table_name A string representing the name of the table to collect from the database.
#' @param max_rows Maximum returned rows. Default NULL returns every row; collection
#'   still stops with an error if the result exceeds the R buffer allowance
#'   (\code{memory_mb}), so a large table is never silently truncated.
#'
#' @param columns Optional column projection.
#' @param filter Optional function transforming the lazy source before projection.
#' @param mode collect (default) or lazy.
#' @param memory_mb R buffer allowance in MB; defaults to the shared resource configuration.
#' @param allow_large Explicitly bypass the estimated collection-memory guard.
#' @details
#' Collection estimates scalar/string buffer size in SQL before transfer. A row cap
#' returns the first available rows and prints a message when truncated; it is not
#' a random sample. Lazy mode does not collect. Use iterate_mod_table() for full scans.
#' @return A tibble in collect mode or a lazy database table in lazy mode. Missing
#' tables and oversized collections raise an error.
#'
#' @examples
#' \dontrun{
#' mod_db <- "my_data.mod.db"
#' positions <- get_mod_table(mod_db, "positions")
#' }
#'
#' @importFrom DBI dbConnect dbDisconnect dbListTables
#' @importFrom duckdb duckdb
#' @importFrom dplyr tbl collect slice_sample
#' @importFrom tibble tibble
#'
#' @export

get_mod_table <- function(
  mod_db, table_name, max_rows = NULL, columns = NULL, filter = NULL,
  mode = c("collect", "lazy"), memory_mb = NULL, allow_large = FALSE
) {
  mode <- match.arg(mode)
  mod_db <- .modhelper_connectDB(mod_db)
  con <- .get_con(mod_db)
  if (!DBI::dbExistsTable(con, table_name)) stop("Table does not exist: ", table_name)
  if (identical(table_name, "calls")) .mod_assert_sources(con)
  query <- dplyr::tbl(con, table_name)
  if (!is.null(filter)) query <- filter(query)
  if (!is.null(columns)) query <- dplyr::select(query, dplyr::all_of(columns))
  if (mode == "lazy") {
    return(query)
  }
  .mod_collect_query(con, as.character(dbplyr::sql_render(query)), max_rows, memory_mb, allow_large)
}
