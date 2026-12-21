#' Perform PCA on Methylation Data
#'
#' This function performs Principal Component Analysis (PCA) on methylation (or other) data
#' retrieved from a DuckDB database. It aggregates the chosen value column based on the
#' specified input table and prepares it for PCA analysis.
#'
#' @param mod_db A list containing the database file path. This should be a valid "mod_db" class object.
#' @param input_table A string representing the name of the table in the database from which to pull
#'   the data. Default is \code{"positions"}. Required columns: \code{sample_name}, \code{chrom},
#'   \code{start}, \code{end}.
#' @param value Column to use as the measurement for PCA (e.g., `mh_frac`, `m_frac`). Accepts a bare column
#'   name or a single string. Default: `mh_frac`.
#' @param save_path Path to save the plot (e.g., .pdf or .png). If NULL, the plot is not saved.
#' @param max_rows Legacy alias for max_loci; now selects complete shared loci, not rows.
#' @param call_type Deprecated. Use \code{input_table} instead.
#'
#' @details
#' A persistent deterministic panel selects whole loci across samples before values
#' enter R. Duplicate cells are averaged in SQL. Mean imputation retains loci
#' observed in at least two samples and fills missing cells with the locus mean;
#' complete-case mode retains only loci observed in every sample. Sample-wise
#' standardization across loci preserves the previous implementation, followed by
#' PCA on the transposed matrix. Only the requested leading scores are retained.
#'
#' @param panel Optional precomputed panel returned internally by the QC wrapper.
#'   A supplied panel must match input_table and value.
#' @param max_loci Maximum shared loci in the deterministic QC panel; default 10000.
#' @param memory_mb R matrix planning allowance in MB; lowers the locus limit
#'   for large cohorts. NULL uses the configured r_mb allowance. Includes
#'   conservative buffer estimates, not a process RSS cap.
#' @param seed Finite seed for deterministic SQL locus selection; default 1.
#' @param plot Whether to draw the PCA plot; default TRUE.
#' @param missing Missing-value policy: mean imputation (default) or complete loci.
#' @param components Maximum principal component scores to retain; default 10.
#' @param mode Panel (default) or exact all-locus streaming Gram-matrix PCA. Exact mode returns sample scores and variances, without feature loadings.
#' @return Invisibly returns the \code{"mod_db"} object with \code{last_result} set to a named
#'   list with elements \code{pca} (a decomposition; exact mode omits feature loadings) and \code{scores} (a data frame of
#'   PC coordinates per sample). Retrieve with \code{get_mod_result(mod_db)}. Also prints the PCA
#'   panel size and imputation count. The result also records panel provenance and
#'   missing-value policy; the plot is optional.
#'
#' @examples
#' \dontrun{
#' # Default (mh_frac)
#' plot_mod_pca(mod_db)
#' # Use m_frac instead
#' plot_mod_pca(mod_db, input_table = "regions", value = m_frac)
#' # Or as a string
#' plot_mod_pca(mod_db, input_table = "windows", value = "m_frac")
#' }
#'
#' @importFrom DBI dbConnect dbDisconnect dbGetQuery
#' @importFrom duckdb duckdb
#' @importFrom dplyr tbl select mutate collect
#' @importFrom tidyr pivot_wider
#' @importFrom stats prcomp na.omit
#' @importFrom ggplot2 ggplot aes geom_point theme_minimal labs ggsave
#' @importFrom rlang ensym as_name
#' @export
plot_mod_pca <- function(
  mod_db, input_table = "positions", value = mh_frac, save_path = NULL,
  max_rows = NULL, call_type = NULL, max_loci = 10000, memory_mb = NULL, seed = 1, panel = NULL,
  plot = TRUE, missing = c("mean", "complete"), components = 10, mode = c("panel", "exact")
) {
  if (!is.null(call_type)) input_table <- call_type
  if (!is.null(max_rows)) max_loci <- max_rows
  missing <- match.arg(missing)
  components <- .window_integer(components, "components", 1000)
  mod_db <- .modhelper_connectDB(mod_db)
  memory_mb <- memory_mb %||% .mod_resource_config()$r_mb
  value_col <- rlang::as_name(rlang::ensym(value))
  mode <- match.arg(mode)
  if (mode == "exact") {
    exact <- .mod_qc_exact(mod_db, input_table, value_col, memory_mb, missing, components)
    if (is.null(exact$pca)) stop("Too few usable loci or a sample has no observations for PCA.")
    result <- exact$pca
    panel <- list(table = exact$table, seed = NA, input_table = input_table, value = value_col)
    imputed <- exact$imputed_values
    used_loci <- exact$used_loci
  } else {
    if (is.null(panel)) panel <- .mod_qc_matrix(mod_db, input_table, value_col, max_loci, memory_mb, seed)
    if (panel$input_table != input_table || panel$value != value_col) stop("QC panel input/value does not match.")
    x <- panel$matrix
    if (any(colSums(is.finite(x)) == 0)) stop("A sample has no finite values on the QC panel.")
    keep <- if (missing == "complete") rowSums(is.finite(x)) == ncol(x) else rowSums(is.finite(x)) >= 2
    x <- x[keep, , drop = FALSE]
    if (nrow(x) < 2) stop("Fewer than two usable panel loci for PCA. Adjust the panel or missing-value policy.")
    imputed <- sum(is.na(x))
    if (imputed) {
      means <- rowMeans(x, na.rm = TRUE)
      idx <- which(is.na(x), arr.ind = TRUE)
      x[idx] <- means[idx[, 1]]
    }
    # Preserve sample-wise standardization across loci used by the previous PCA.
    deviations <- apply(x, 2, stats::sd)
    deviations[!is.finite(deviations) | deviations == 0] <- 1
    x <- scale(x, center = TRUE, scale = deviations)
    result <- stats::prcomp(t(x), rank. = min(components, ncol(x) - 1, nrow(x)))
    used_loci <- nrow(x)
  }
  .mod_pca_result(mod_db, result, panel, imputed, used_loci, missing, plot, save_path)
}

.mod_pca_result <- function(mod_db, result, panel, imputed, used_loci, missing, plot = TRUE, save_path = NULL) {
  scores <- as.data.frame(result$x)
  scores$sample_name <- rownames(result$x)
  if (!"PC2" %in% names(scores)) scores$PC2 <- 0
  variance <- result$sdev^2
  fraction <- if (sum(variance) > 0) variance / sum(variance) else rep(0, length(variance))
  message("PCA: ", used_loci, " panel loci; ", imputed, " values imputed (policy: ", missing, ").")
  if (plot) {
    p <- ggplot2::ggplot(scores, ggplot2::aes(PC1, PC2, color = sample_name)) +
      ggplot2::geom_point() +
      ggplot2::theme_minimal() +
      ggplot2::labs(
        title = "PCA of shared QC loci",
        x = paste0("PC1 (", round(100 * fraction[1], 2), "%)"),
        y = paste0("PC2 (", round(100 * if (length(fraction) > 1) fraction[2] else 0, 2), "%)")
      )
    print(p)
    if (!is.null(save_path)) ggplot2::ggsave(save_path, p, width = 8, height = 6)
  }
  mod_db$last_result <- list(
    pca = result, scores = scores, panel = panel[c("table", "seed", "input_table", "value")],
    used_loci = used_loci, imputed_values = imputed, missing = missing
  )
  invisible(mod_db)
}
