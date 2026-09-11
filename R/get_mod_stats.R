#' Compute Statistics for a Ch3 File
#'
#' This function computes various statistics for a given Ch3 file stored in
#' Parquet format, including total calls, total reads, mean read length,
#' CpG coverage at different read thresholds, flag distributions, and high-quality
#' call counts based on probability and base quality thresholds.
#'
#' @param ch3_file Character. Path to the Ch3 file in Parquet format.
#' @param log_file Character (optional). Path to a log file where the output
#' will be written. If NULL, results are printed to the console.
#' @param min_reads Numeric vector. A set of thresholds for reporting CpG coverage
#' at different minimum read counts. Default: \code{c(1, 5, 10, 15)}.
#' @param call_prob_threshold Numeric. The minimum modification probability
#' to consider a high-confidence call. Default: \code{0.9}.
#' @param base_qual_threshold Numeric. The minimum base quality required
#' to count as a high-quality call. Default: \code{10}.
#' @param silently Logical. If \code{TRUE}, suppresses console output.
#' Default: \code{FALSE}.
#'
#' @param memory_limit DuckDB engine memory allowance; NULL uses the package default.
#' @param temp_dir Disk-backed spill directory; defaults beside the CH3 file.
#' @param threads DuckDB threads; default 2.
#' @return Invisibly returns a list with elements:
#' \describe{
#'   \item{\code{num_calls}}{Total number of modification calls in the file.}
#'   \item{\code{num_reads}}{Total number of unique reads in the file.}
#'   \item{\code{cpg_coverage}}{A matrix with CpG coverage counts at different
#'   \code{min_reads} thresholds.}
#'   \item{\code{flag_counts}}{A data frame with the count and percentage of
#'   calls per flag value.}
#'   \item{\code{high_conf_calls}}{A data frame with the count and percentage
#'   of calls with modification probability above \code{call_prob_threshold}.}
#'   \item{\code{high_qual_calls}}{A data frame with the count and percentage
#'   of calls with base quality above \code{base_qual_threshold}.}
#'   \item{\code{avg_read_length}}{The mean read length.}
#' }
#' The list is returned invisibly so it does not auto-print; assign it to capture
#' the values programmatically: \code{stats <- get_mod_stats("file.ch3")}.
#'
#' @details
#' DuckDB scans Parquet and aggregates coverage thresholds before returning
#' scalar summaries to R; per-CpG coverage is never collected. It computes statistics
#' about the calls and reads. It also evaluates CpG coverage based on different
#' read count thresholds, distributions of flag values, and counts of high-quality
#' calls based on user-defined probability and quality thresholds.
#'
#' If a \code{log_file} is provided, the results are written to it. Otherwise,
#' they are printed to the console unless \code{silently = TRUE}.
#'
#'
#' @examples
#' \dontrun{
#' get_mod_stats("example.ch3.parquet")
#' get_mod_stats("example.ch3.parquet", log_file = "stats.log", silently = TRUE)
#' }
#'
#' @importFrom dplyr select summarise pull n_distinct count mutate collect
#' @importFrom arrow open_dataset
#'
#' @export

get_mod_stats <- function(
  ch3_file, log_file = NULL, min_reads = c(1, 5, 10, 15),
  call_prob_threshold = .9, base_qual_threshold = 10, silently = FALSE,
  memory_limit = NULL, temp_dir = NULL, threads = 2
) {
  if (any(!is.finite(min_reads)) || any(min_reads < 1)) stop("min_reads must contain positive thresholds.")
  if (!is.null(log_file)) {
    sink(log_file, split = TRUE)
    on.exit(sink(), add = TRUE)
  }
  cfg <- .resolve_duckdb_config(
    list(memory_limit = memory_limit, temp_dir = temp_dir, threads = threads),
    file.path(dirname(normalizePath(ch3_file, mustWork = TRUE)), "modseqr-qc")
  )
  con <- DBI::dbConnect(duckdb::duckdb(config = cfg))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  engine_key <- basename(tempfile("private_engine_"))
  .mod_register_engine(con, engine_key, cfg)
  on.exit(.mod_release_engine(engine_key), add = TRUE)
  src <- paste0("read_parquet(", .mod_qs(con, normalizePath(ch3_file)), ")")
  summary <- DBI::dbGetQuery(con, sprintf(
    "SELECT COUNT(*) n,
    AVG(read_length) avg_length,COUNT(*) FILTER (WHERE call_prob >= %s) confident,
    COUNT(*) FILTER (WHERE base_qual >= %s) quality FROM %s",
    .window_num(call_prob_threshold), .window_num(base_qual_threshold), src
  ))
  summary$reads <- DBI::dbGetQuery(con, paste("SELECT COUNT(*) n FROM (SELECT DISTINCT read_id FROM", src, "WHERE read_id IS NOT NULL) ids"))$n
  thresholds <- paste0("COUNT(*) FILTER (WHERE n >= ", vapply(min_reads, .window_num, character(1)), ") AS v", seq_along(min_reads))
  coverage <- DBI::dbGetQuery(con, sprintf("SELECT COUNT(*) total,%s FROM
    (SELECT chrom,start,COUNT(*) n FROM %s GROUP BY chrom,start) s", paste(thresholds, collapse = ","), src))
  covered <- as.numeric(unlist(coverage[1, -1], use.names = FALSE))
  cpg_coverage <- rbind(covered, if (coverage$total > 0) covered / coverage$total * 100 else rep(NA_real_, length(covered)))
  flag_counts <- DBI::dbGetQuery(con, paste("SELECT flag,COUNT(*) n,COUNT(*)*100.0/SUM(COUNT(*)) OVER () AS percent FROM", src, "GROUP BY flag ORDER BY flag"))
  result <- list(
    num_calls = summary$n, num_reads = summary$reads, cpg_coverage = cpg_coverage, flag_counts = flag_counts,
    high_conf_calls = data.frame(count = summary$confident, percent = 100 * summary$confident / summary$n),
    high_qual_calls = data.frame(count = summary$quality, percent = 100 * summary$quality / summary$n),
    avg_read_length = data.frame(avg_length = summary$avg_length)
  )
  if (!silently) print(result)
  invisible(result)
}
