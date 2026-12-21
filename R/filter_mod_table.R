#' Filter a DuckDB Table and Save to a New Table
#'
#' Applies filter conditions to a table in a DuckDB database and saves the result
#' to a new or replaced output table. This is done lazily using `dbplyr`, so the filtering
#' is translated to SQL and executed inside the database (not in R).
#'
#' @param mod_db Path to the DuckDB database file (e.g., `"my_data.mod.db"`).
#' @param input_table Name of the table to filter.
#' @param output_table Name of the output table to create or overwrite with the filtered results.
#' @param ... Filtering expressions (e.g., `score > 0.5`, `gene_id == "abc"`). These are unquoted expressions
#'   passed directly to `dplyr::filter()`.
#'
#' @param resume,reuse,overwrite Resume blocks, reuse validated outputs, or atomically replace an existing result.
#' @return Invisibly returns the updated \code{"mod_db"} object. \code{last_result} is set to a
#'   tibble with columns \code{sample_name} and \code{n} (row count per sample) if the output
#'   table contains a \code{sample_name} column, otherwise a single integer row count.
#'
#' @examples
#' \dontrun{
#' filter_mod_table(
#'   mod_db = train_db,
#'   input_table = "collapsed_windows",
#'   output_table = "collapsed_windows",
#'   !(chrom %in% c("chrX", "chrY"))
#' )
#' }
#'
#' @importFrom DBI dbConnect dbDisconnect dbExecute
#' @importFrom duckdb duckdb
#' @importFrom dplyr tbl filter
#' @importFrom dbplyr sql_render
#' @importFrom rlang enquos
#'
#' @export

filter_mod_table <- function(mod_db, input_table, output_table, ..., resume = TRUE, reuse = TRUE, overwrite = TRUE) {
  if (missing(output_table)) stop("Please specify an output_table name.")
  mod_db <- .modhelper_connectDB(mod_db)
  expression <- dplyr::filter(dplyr::tbl(.get_con(mod_db), input_table), !!!rlang::enquos(...))
  .mod_query(mod_db, input_table, output_table, as.character(dbplyr::sql_render(expression)),
    kind = "filter", resume = resume, reuse = reuse, overwrite = overwrite
  )
}
