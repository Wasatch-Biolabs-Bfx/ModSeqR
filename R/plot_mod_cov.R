#' Calculate and Plot Coverage Statistics
#'
#' This function calculates and optionally plots statistics for coverage data from
#' methylation sequencing experiments. It can handle both positional and regional
#' methylation data.
#'
#' @param mod_db A data base either linking to the file name or of class mod_db.
#' @param input_table A string specifying the table name to analyze coverage on.
#'   Default is \code{"positions"}.
#' @param plot Logical, if \code{TRUE}, the function will generate a histogram of
#' the coverage data. Default is \code{TRUE}.
#' @param save_path Pathway to save the plot to. Usually .pdf or .png.
#' @param max_rows The maximum amount of rows wanted for calculation. This argument can help analysis run faster when there is a lot of data.
#' @param cache Persist and reuse full-data distribution summaries, default TRUE.
#'   Random max_rows samples are never cached. FALSE recomputes without caching.
#' @param cache_version Optional immutable input version string. NULL (default)
#'   validates the measured column with a content scan before reuse. Supplying a
#'   version skips that scan; the caller must change it whenever input values change.
#' @param call_type Deprecated. Use \code{input_table} instead.
#' @param scale Scale on which coverage is binned and drawn: \code{"log10"} (default;
#'   most positions have a few reads and a few have thousands, so this shows both),
#'   \code{"linear"}, or \code{"sqrt"} (spreads out the low end less aggressively than
#'   log10). The axis is labeled in reads whatever the scale. Positions with zero
#'   coverage cannot be shown on the log10 scale and are reported in a message.
#' @param count_scale Scale of the observation-count axis: \code{"linear"} (default) or
#'   \code{"log10"}, which makes the sparsely populated high-coverage tail visible.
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
#' # Get coverage statistics for the 'positions' input table without plotting
#' plot_mod_cov(mod_db = mod_db, input_table = "positions", plot = FALSE)
#' disconnect_mod_db(mod_db)
#' }
#'
#' @importFrom DBI dbConnect dbDisconnect dbExistsTable
#' @importFrom duckdb duckdb
#' @importFrom dplyr tbl summarise pull sql
#' @importFrom ggplot2 ggplot aes geom_histogram labs theme_minimal ggsave
#' @importFrom stats quantile na.omit
#'
#' @export

plot_mod_cov <- function(mod_db, input_table = "positions", plot = TRUE, save_path = NULL, max_rows = NULL, call_type = NULL, cache = TRUE, cache_version = NULL,
                         scale = c("log10", "linear", "sqrt"), count_scale = c("linear", "log10")) {
  scale <- match.arg(scale)
  count_scale <- match.arg(count_scale)
  if (!is.null(call_type)) input_table <- call_type
  mod_db <- .modhelper_connectDB(mod_db)
  fields <- DBI::dbListFields(.get_con(mod_db), input_table)
  value <- if ("num_calls" %in% fields) "num_calls" else "mean_num_calls"
  .mod_qc_distribution(mod_db, input_table, value, plot, save_path, max_rows, "Call coverage", cache = cache, cache_version = cache_version,
    scale = scale, count_scale = count_scale)
}
