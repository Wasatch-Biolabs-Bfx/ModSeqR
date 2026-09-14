#' Correlation Matrix of Modified Sequence Data
#'
#' This function calculates and optionally plots a correlation matrix for methylation or other
#' modification fraction data from genomic positions. It supports position-based, region-based,
#' and window-based calls and provides visualization using ggplot2.
#'
#' @param mod_db A string. The path to the database containing ch3 files from nanopore data.
#' @param input_table A string specifying the name of the table in the database from which to
#'   pull the data. Default is \code{"positions"}. Required columns: \code{sample_name},
#'   \code{chrom}, \code{start}, \code{end}.
#' @param value Column in the table to use as the measurement (e.g., mh_frac, m_frac).
#'   Accepts a bare column name or a string. Default: mh_frac.
#' @param agg_fun Function used to aggregate when multiple rows map to the same cell during pivot
#'   (e.g., duplicates in regions or windows). Supported: mean, median, min, max, sum;
#'   aggregation occurs in SQL. Default: mean.
#' @param plot Logical. If TRUE, plot a correlation heatmap. Default: TRUE.
#' @param save_path Optional file path to save the plot.
#' @param plot_sample_order Optional character vector setting sample order in the heatmap.
#' @param plot_title Title for the heatmap.
#' @param max_rows Legacy alias for max_loci; now selects complete shared loci, not rows.
#' @param call_type Deprecated. Use \code{input_table} instead.
#'
#' @details
#' A persistent panel selects whole loci shared across samples. SQL aggregation
#' bounds transfer to at most samples times selected loci. Missing values remain NA
#' for positions, windows and regions. Pearson correlations use
#' `use = "pairwise.complete.obs"`. The `value` column controls which measurement is used.
#'
#' @param panel Optional precomputed panel returned internally by the QC wrapper.
#'   A supplied panel must match input_table and value.
#' @param max_loci Maximum shared loci in the deterministic QC panel; default 10000.
#' @param memory_mb R matrix planning allowance in MB; lowers the locus limit
#'   for large cohorts. NULL uses the configured r_mb allowance. Includes
#'   conservative buffer estimates, not a process RSS cap.
#' @param seed Finite seed for deterministic SQL locus selection; default 1.
#' @param mode Panel (default) or exact all-locus streaming sufficient statistics.
#' @return Invisibly returns the \code{"mod_db"} object with \code{last_result} set to the
#'   numeric correlation \code{matrix}. Retrieve it with \code{get_mod_result(mod_db)} or
#'   \code{mod_db$last_result}. Also prints the matrix and (optionally) a ggplot heatmap.
#'
#' @examples
#' \dontrun{
#' # Use mh_frac (default)
#' calc_mod_samplecor(mod_db = "my_data.mod.db", input_table = "positions")
#' # Use m_frac
#' calc_mod_samplecor(mod_db = "my_data.mod.db", input_table = "regions", value = m_frac)
#' # Or as a string
#' calc_mod_samplecor(mod_db = "my_data.mod.db", input_table = "windows", value = "m_frac")
#' }
#'
#' @importFrom DBI dbConnect dbDisconnect dbExistsTable dbGetQuery
#' @importFrom duckdb duckdb
#' @importFrom dplyr tbl select distinct arrange left_join mutate pull collect across where
#' @importFrom tidyr pivot_longer pivot_wider
#' @importFrom ggplot2 ggplot aes geom_tile geom_text scale_fill_gradient2 scale_y_discrete theme_minimal labs theme element_text ggsave
#' @importFrom rlang enquo quo_is_symbol as_name sym is_string
#' @importFrom stats cor
#' @export
calc_mod_samplecor <- function(
  mod_db, input_table = "positions", value = mh_frac, agg_fun = mean,
  plot = TRUE, save_path = NULL, plot_sample_order = NULL, plot_title = "Sample Correlation Matrix",
  max_rows = NULL, call_type = NULL, max_loci = 10000, memory_mb = NULL, seed = 1, panel = NULL, mode = c("panel", "exact")
) {
  if (!is.null(call_type)) input_table <- call_type
  if (!is.null(max_rows)) max_loci <- max_rows
  mod_db <- .modhelper_connectDB(mod_db)
  memory_mb <- memory_mb %||% .mod_resource_config()$r_mb
  value_col <- rlang::as_name(rlang::ensym(value))
  mode <- match.arg(mode)
  if (mode == "exact") {
    if (!identical(agg_fun, mean)) stop("Exact correlation currently requires agg_fun=mean.")
    exact <- .mod_qc_exact(mod_db, input_table, value_col, memory_mb)
    panel <- list(matrix = matrix(numeric(), 0, nrow(exact$correlation)), input_table = input_table, value = value_col, table = exact$table, seed = NA)
  }
  if (is.null(panel)) panel <- .mod_qc_matrix(mod_db, input_table, value_col, max_loci, memory_mb, seed, agg_fun)
  if (panel$input_table != input_table || panel$value != value_col) stop("QC panel input/value does not match.")
  correlation_matrix <- if (mode == "exact") exact$correlation else stats::cor(panel$matrix, use = "pairwise.complete.obs")
  .mod_samplecor_result(mod_db, correlation_matrix, panel,
    if (mode == "exact") exact$loci else nrow(panel$matrix), plot, save_path, plot_sample_order, plot_title)
}

.mod_samplecor_result <- function(mod_db, correlation_matrix, panel, loci, plot = TRUE,
                                  save_path = NULL, plot_sample_order = NULL, plot_title = "Sample Correlation Matrix") {
  print(correlation_matrix[seq_len(min(6, nrow(correlation_matrix))), seq_len(min(6, ncol(correlation_matrix))), drop = FALSE])
  if (plot) {
    data <- as.data.frame(as.table(correlation_matrix), stringsAsFactors = FALSE)
    names(data) <- c("sample1", "sample2", "correlation")
    if (!is.null(plot_sample_order)) {
      data$sample1 <- factor(data$sample1, levels = plot_sample_order)
      data$sample2 <- factor(data$sample2, levels = rev(plot_sample_order))
    }
    p <- ggplot2::ggplot(data, ggplot2::aes(sample1, sample2, fill = correlation)) +
      ggplot2::geom_tile() +
      ggplot2::scale_fill_gradient2(low = "blue", mid = "white", high = "red", limits = c(-1, 1)) +
      ggplot2::theme_minimal() +
      ggplot2::labs(title = plot_title, subtitle = paste(loci, "shared QC loci")) +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
    if (ncol(correlation_matrix) <= 30) p <- p + ggplot2::geom_text(ggplot2::aes(label = round(correlation, 2)))
    print(p)
    if (!is.null(save_path)) ggplot2::ggsave(save_path, p, width = 8, height = 6)
  }
  attr(correlation_matrix, "qc_panel") <- panel[c("table", "seed", "input_table", "value")]
  mod_db$last_result <- correlation_matrix
  invisible(mod_db)
}
