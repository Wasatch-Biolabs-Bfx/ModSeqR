#' Remove a table from a database connection.
#'
#' This function checks if a table exists and, if so, removes it.
#' It provides messages about the outcome.
#'
#' @param mod_db A database object.
#' @param table_name A string specifying the name of the table to remove.
#'
#' @return Invisibly returns the \code{"mod_db"} object (connection closed on return).
#'   \code{last_result} is set to the name of the removed table (character).
#'
#' @importFrom DBI dbExistsTable dbRemoveTable
#' @importFrom glue glue
#'
#' @export
remove_mod_table <- function(mod_db, table_name) {
  # Open the database connection
  mod_db <- .modhelper_connectDB(mod_db)

  if (!is.character(table_name) || length(table_name) != 1 || nchar(trimws(table_name)) == 0) {
    stop("Error: 'table_name' must be a non-empty single string.")
  }

  if (dbExistsTable(.get_con(mod_db), table_name)) {
    con <- .get_con(mod_db)
    .mod_stale_descendants(con, table_name)
    relation <- if (DBI::dbGetQuery(con, paste0("SELECT COUNT(*) n FROM duckdb_views() WHERE view_name=", .mod_qs(con, table_name), " AND schema_name='main'"))$n > 0) "VIEW" else "TABLE"
    DBI::dbExecute(con, paste("DROP", relation, .mod_qi(con, table_name)))
    for (catalog in c("_modseqr_runs", "_modseqr_window_runs")) if (DBI::dbExistsTable(con, catalog)) DBI::dbExecute(con, paste0("UPDATE ", catalog, " SET status='removed' WHERE output_table=", .mod_qs(con, table_name), " AND status IN ('complete','stale')"))
    message(glue("Table '{table_name}' successfully removed from the database."))
  } else {
    message(glue("Table '{table_name}' does not exist in the database. No action taken."))
  }

  mod_db$last_result <- table_name
  mod_db <- .modhelper_cleanup(mod_db)
  invisible(mod_db)
}
