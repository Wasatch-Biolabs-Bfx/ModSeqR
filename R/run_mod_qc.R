#' Quality Control Wrapper for Methylation Data
#'
#' This function serves as a wrapper for various quality control analyses on methylation data.
#' It sequentially calculates coverage statistics, modification statistics, correlation analysis,
#' and performs principal component analysis (PCA).
#'
#' @param mod_db A database connection or object containing methylation data.
#' @param call_type A character string indicating the type of call to retrieve data (e.g., "positions", "regions").
#' @param plot Logical; whether to generate plots. Defaults to TRUE.
#' @param max_rows Legacy alias for max_loci; now selects complete shared loci, not rows.
#' @param value Column to use for analyses that take a value input (e.g., correlations/PCA).
#'   Accepts a bare column name or a string. Default: m_frac.
#'
#' @param max_loci Maximum shared loci in the deterministic QC panel; default 10000.
#' @param memory_mb R matrix planning allowance in MB; lowers the locus limit
#'   for large cohorts. NULL uses the configured r_mb allowance. Includes
#'   conservative buffer estimates, not a process RSS cap.
#' @param seed Finite seed for deterministic SQL locus selection; default 1.
#' @param input_table Named source table; defaults to call_type. Raw calls use a
#'   validated position cache. Correlation and PCA share one panel.
#' @param missing PCA missing-value policy: mean (default) or complete.
#' @param mode Panel (default) or exact all-locus correlation/PCA.
#' @param distribution_cache Cache full-data coverage/modification summaries. Default TRUE.
#' @param cache_version Optional immutable version for distribution inputs; see
#'   plot_mod_cov(). NULL validates content. Does not bypass correlation/PCA validation.
#' @return Invisibly, mod_db with last_result containing coverage, modification,
#'   correlation, PCA and shared panel information. Distribution statistics use
#'   all rows by default; only correlation and PCA use the bounded locus panel.
#'
#' @examples
#' \dontrun{
#' mod_db <- system.file("my_data.mod.db", package = "ModSeqR")
#' run_mod_qc(mod_db, call_type = "positions") # uses m_frac
#' run_mod_qc(mod_db, call_type = "regions", value = mh_frac) # use mh_frac
#' }
#'
#' @importFrom rlang ensym as_name
#' @export
run_mod_qc <- function(
  mod_db, call_type = "positions", plot = TRUE, max_rows = NULL, value = m_frac,
  input_table = call_type, max_loci = 10000, memory_mb = NULL, seed = 1, missing = c("mean", "complete"), mode = c("panel", "exact"),
  distribution_cache = TRUE, cache_version = NULL
) {
  mod_db <- .modhelper_connectDB(mod_db)
  memory_mb <- memory_mb %||% .mod_resource_config()$r_mb
  value_col <- rlang::as_name(rlang::ensym(value))
  missing <- match.arg(missing)
  if (!is.null(max_rows)) max_loci <- max_rows
  if (identical(input_table, "calls")) .mod_assert_sources(.get_con(mod_db))
  if ("call_code" %in% DBI::dbListFields(.get_con(mod_db), input_table)) {
    cached <- .mod_cached_positions(mod_db, input_table, c("m", "h", "m + h"), "-", "c")
    input_table <- cached$current_table
  }
  message("QC: coverage distribution")
  coverage <- plot_mod_cov(mod_db, input_table, plot = plot, cache = distribution_cache, cache_version = cache_version)$last_result
  message("QC: modification distribution")
  modification <- plot_mod_modfrac(mod_db, input_table, plot = plot, value = value_col, cache = distribution_cache, cache_version = cache_version)$last_result
  mode <- match.arg(mode)
  if (mode == "exact") {
    exact <- .mod_qc_exact(mod_db, input_table, value_col, memory_mb, missing)
    panel <- list(table = exact$table, seed = NA, input_table = input_table, value = value_col)
    correlation <- .mod_samplecor_result(mod_db, exact$correlation, panel, exact$loci, plot)$last_result
    if (is.null(exact$pca)) stop("Too few usable loci or a sample has no observations for PCA.")
    pca <- .mod_pca_result(mod_db, exact$pca, panel, exact$imputed_values, exact$used_loci, missing, plot)$last_result
    mod_db$last_result <- list(coverage = coverage, modification = modification, correlation = correlation, pca = pca, panel = exact[c("table", "mode", "loci")])
    return(invisible(mod_db))
  }
  panel <- .mod_qc_matrix(mod_db, input_table, value_col, max_loci, memory_mb, seed)
  correlation <- do.call(calc_mod_samplecor, list(mod_db = mod_db, input_table = input_table, value = value_col, plot = plot, panel = panel))$last_result
  pca <- do.call(plot_mod_pca, list(mod_db = mod_db, input_table = input_table, value = value_col, plot = plot, panel = panel, missing = missing))$last_result
  mod_db$last_result <- list(
    coverage = coverage, modification = modification, correlation = correlation,
    pca = pca, panel = panel[c("table", "loci", "seed", "input_table", "value")]
  )
  invisible(mod_db)
}
