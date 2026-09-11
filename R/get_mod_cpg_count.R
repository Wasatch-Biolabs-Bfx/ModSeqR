#' Count unique CpG sites in a mod database table
#'
#' Computes the number of unique CpG sites (defined by distinct pairs of
#' \code{start} and \code{end} positions) in a table of calls within a mod
#' database. Accepts either a file path to a database or an existing mod
#' database object.
#'
#' @param mod_db Character string giving the path to a mod database file,
#'   or an object/handle accepted by \code{.modhelper_connectDB()}.
#' @param table_name Character scalar. Name of the table to query. Defaults to
#'   \code{"calls"}.
#'
#' @return An integer (length-one) giving the number of unique CpG sites,
#'   returned \emph{invisibly}. If \code{table_name} does not exist, returns
#'   \code{NULL} invisibly after printing a message. The function also prints a
#'   formatted summary to the console as a side effect.
#'
#' @section Errors:
#' If \code{mod_db} is a character path and the file does not exist, an error is
#' thrown with \code{stop()} before attempting any connection.
#'
#' @examples
#' \dontrun{
#' # Using a file path
#' n <- get_mod_cpg_count("/path/to/my.mod.db", table_name = "calls")
#' n
#'
#' # Using a pre-opened handle (package-internal)
#' dbh <- .modhelper_connectDB("/path/to/my.mod.db")
#' get_mod_cpg_count(dbh) # prints summary, returns value invisibly
#' }
#'
#' @importFrom DBI dbListTables dbGetQuery
#' @export
get_mod_cpg_count <- function(mod_db, table_name = "calls") {
  # Check if database path exists if passed as a string
  if (is.character(mod_db)) {
    if (!file.exists(mod_db)) {
      stop(paste("The database file", mod_db, "does not exist."))
    }
  }

  # Open DB connection
  mod_db <- .modhelper_connectDB(mod_db)

  # Check if table exists
  tables <- DBI::dbListTables(.get_con(mod_db))

  if (!(table_name %in% tables)) {
    cat("Table '", table_name, "' does not exist in the database.\n", sep = "")
    return(invisible(NULL))
  }

  if (identical(table_name, "calls")) .mod_assert_sources(.get_con(mod_db))
  # Query unique CpG (based on chromosome + start + end positions)
  query <- paste0(
    "SELECT COUNT(*) AS unique_cpgs FROM (",
    "SELECT DISTINCT chrom, start, \"end\" FROM ", .mod_qi(.get_con(mod_db), table_name),
    ")"
  )

  result <- DBI::dbGetQuery(.get_con(mod_db), query)

  # Close DB connection

  cat(
    "=================================================\n",
    "          Unique CpG Count in Calls Table        \n",
    "=================================================\n"
  )
  cat("Unique CpG sites (by chromosome+start+end):", result$unique_cpgs, "\n")

  invisible(result$unique_cpgs)
}
