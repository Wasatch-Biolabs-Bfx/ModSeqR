#' Get Methylation Statistics from the Modifications Database
#'
#' This function retrieves and calculates methylation statistics (mean methylation fractions)
#' from a specified table in the mod database. It can either return summary statistics or plot
#' a histogram of the methylation values, depending on the user's preference.
#'
#' @param mod_db A string. The path to the database containing mod files from nanopore data.
#' @param input_table A string specifying the table name to retrieve data from.
#'   Default is \code{"positions"}.
#' @param plot A logical value. If TRUE, a histogram of methylation values is plotted. Default is TRUE.
#' @param save_path Pathway to save the plot to. Usually .pdf or .png.
#' @param max_rows The maximum amount of rows wanted for calculation. This argument can help analysis run faster when there is a lot of data.
#' @param value Optional fraction-column name as a string; defaults to mh_frac
#'   when available, otherwise m_frac. Reported distributions are percentages.
#' @param cache Persist and reuse full-data distribution summaries, default TRUE.
#'   Random max_rows samples are never cached. FALSE recomputes without caching.
#' @param cache_version Optional immutable input version string. NULL (default)
#'   validates the measured column with a content scan before reuse. Supplying a
#'   version skips that scan; the caller must change it whenever input values change.
#' @param call_type Deprecated. Use \code{input_table} instead.
#'
#' @details
#' The function connects to the specified database, checks for the existence of the relevant table,
#' and retrieves methylation fraction data. If the table contains methylation data, it prioritizes
#' the `mh_frac` column over others. Depending on the input table type, it can compute statistics
#' for either per base, per window, or per region. If `plot` is set to TRUE, it generates a histogram of the
#' methylation values.
#'
#' @note Missing and nonfinite fractions are omitted from distribution summaries.
#'
#' @section Bounded distributions:
#' Counts, moments and histogram bins are aggregated in DuckDB. Quantiles are
#' approximate. With plot=FALSE, last_result contains summary, quantiles and bins;
#' with plot=TRUE, these are attached to the plot as its statistics attribute.
#' @return Invisibly returns the \code{"mod_db"} object (connection remains reusable). Prints
#'   summary statistics when \code{plot = FALSE}, or a histogram when \code{plot = TRUE}.
#'   \code{last_result} is set to the \code{ggplot} object when \code{plot = TRUE}.
#'
#' @examples
#' \dontrun{
#' # Requires an existing database with a positions table.
#' mod_db <- connect_mod_db("my_data.mod.db")
#'
#' # Get methylation statistics for the 'positions' input table without plotting
#' plot_mod_modfrac(mod_db = mod_db, input_table = "positions", plot = FALSE)
#' disconnect_mod_db(mod_db)
#' }
#'
#' @importFrom DBI dbConnect dbDisconnect dbExistsTable
#' @importFrom duckdb duckdb
#' @importFrom dplyr tbl summarise pull sql
#' @importFrom ggplot2 ggplot aes geom_histogram labs theme_minimal ggsave
#' @importFrom stats quantile
#'
#' @export

plot_mod_modfrac <- function(mod_db, input_table = "positions", plot = TRUE, save_path = NULL, max_rows = NULL, call_type = NULL, value = NULL, cache = TRUE, cache_version = NULL) {
  if (!is.null(call_type)) input_table <- call_type
  mod_db <- .modhelper_connectDB(mod_db)
  fields <- DBI::dbListFields(.get_con(mod_db), input_table)
  if (is.null(value)) value <- if ("mh_frac" %in% fields) "mh_frac" else "m_frac"
  .mod_qc_distribution(mod_db, input_table, value, plot, save_path, max_rows, "Modification fraction (%)", 100, cache = cache, cache_version = cache_version)
}
