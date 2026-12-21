.mod_qc_matrix <- function(mod_db, input_table, value, max_loci = 10000, memory_mb = 256, seed = 1, agg_fun = mean) {
  con <- .get_con(mod_db)
  fields <- DBI::dbListFields(con, input_table)
  keys <- intersect(c("chrom", "start", "end", "region_name"), fields)
  .modhelper_check_cols(con, input_table, c("sample_name", value))
  if (!length(keys)) stop("QC requires locus identifiers.")
  max_loci <- .window_integer(max_loci, "max_loci", 1e7)
  memory_mb <- min(.window_integer(memory_mb, "memory_mb", 1e6), .mod_resource_config()$r_mb)
  if (length(seed) != 1 || !is.finite(seed)) stop("seed must be finite.")
  aggregators <- list(mean = "AVG", median = "MEDIAN", min = "MIN", max = "MAX", sum = "SUM")
  functions <- list(mean = mean, median = stats::median, min = min, max = max, sum = sum)
  match_fun <- names(functions)[vapply(functions, identical, logical(1), agg_fun)]
  if (!length(match_fun)) stop("Bounded QC supports mean, median, min, max or sum aggregation.")
  qi <- function(x) .mod_qi(con, x)
  count <- DBI::dbGetQuery(con, paste("SELECT COUNT(DISTINCT sample_name) n FROM", qi(input_table)))$n
  if (count < 2) stop("QC requires at least two samples.")
  if (count^2 * 8 * 8 > memory_mb * 1e6) stop("Sample correlation matrix exceeds the QC memory allowance.")
  # Reserve sample-by-sample work buffers before sizing the locus matrix.
  limit <- min(max_loci, floor((memory_mb * 1e6 - 64 * count^2) / (64 * count)))
  if (limit < 2) stop("Too little QC memory for two complete loci.")
  params <- list(keys = keys, limit = limit, seed = seed)
  signature <- .mod_input_signature(con, input_table)
  name <- paste0("cache_qc_", .mod_key(con, list(input_table, signature, params)))
  run <- .mod_start_run(mod_db, "qc-panel", input_table, name, params, reuse = TRUE, signature = signature)
  if (!run$reused) {
    on.exit(.mod_fail_run(con, run), add = TRUE)
    cols <- paste(qi(keys), collapse = ",")
    DBI::dbExecute(con, sprintf(
      "CREATE OR REPLACE TABLE %s AS SELECT %s FROM
      (SELECT DISTINCT %s FROM %s) s ORDER BY hash(%s,%s),%s LIMIT %s",
      qi(run$result_table), cols, cols, qi(input_table), cols, .window_num(seed), cols, .window_num(limit)
    ))
    .mod_publish(con, run)
  }
  samples <- as.character(DBI::dbGetQuery(con, paste("SELECT DISTINCT sample_name::VARCHAR sample_name FROM", qi(input_table), "WHERE sample_name IS NOT NULL ORDER BY sample_name"))$sample_name)
  coords <- DBI::dbGetQuery(con, paste("SELECT *,ROW_NUMBER() OVER (ORDER BY", paste(qi(keys), collapse = ","), ") AS locus_id FROM", qi(name)))
  panelquery <- paste("SELECT *,ROW_NUMBER() OVER (ORDER BY", paste(qi(keys), collapse = ","), ") AS locus_id FROM", qi(name))
  predicate <- paste(paste0("s.", qi(keys), " IS NOT DISTINCT FROM p.", qi(keys)), collapse = " AND ")
  dat <- DBI::dbGetQuery(con, sprintf("SELECT p.locus_id,s.sample_name::VARCHAR sample_name,%s(s.%s)::DOUBLE AS measurement
    FROM %s s JOIN (%s) p ON %s WHERE s.sample_name IS NOT NULL AND isfinite(s.%s)
    GROUP BY p.locus_id,s.sample_name", aggregators[[match_fun[1]]], qi(value), qi(input_table), panelquery, predicate, qi(value)))
  matrix <- matrix(NA_real_, nrow(coords), length(samples), dimnames = list(NULL, samples))
  matrix[cbind(dat$locus_id, match(dat$sample_name, samples))] <- dat$measurement
  message("QC panel: ", nrow(coords), " loci across ", length(samples), " samples; seed ", seed)
  list(matrix = matrix, loci = coords, table = name, input_table = input_table, value = value, seed = seed, memory_mb = memory_mb)
}

.mod_qc_scales <- c("linear", "log10", "sqrt")

# SQL expression that maps a value onto the binning scale; NULL for nonpositive
# values on the log scale, which are counted separately and left out of the bins.
.mod_qc_transform_sql <- function(expr, scale) {
  switch(scale,
    linear = expr,
    log10 = sprintf("CASE WHEN %s > 0 THEN LOG10(%s) END", expr, expr),
    sqrt = sprintf("CASE WHEN %s >= 0 THEN SQRT(%s) END", expr, expr))
}

.mod_qc_distribution <- function(mod_db, input_table, value, plot, save_path, max_rows, title, multiplier = 1, bins = 80, cache = TRUE, cache_version = NULL,
                                 scale = "linear", count_scale = "linear") {
  scale <- match.arg(scale, .mod_qc_scales)
  count_scale <- match.arg(count_scale, c("linear", "log10"))
  con <- .get_con(mod_db)
  qi <- function(x) .mod_qi(con, x)
  .modhelper_check_cols(con, input_table, value)
  if (!is.logical(cache) || length(cache) != 1L || is.na(cache)) stop("cache must be TRUE or FALSE.")
  if (!is.null(cache_version) && (!is.character(cache_version) || length(cache_version) != 1L ||
      is.na(cache_version) || !nzchar(cache_version))) stop("cache_version must be NULL or a nonempty string.")
  # Random samples must be drawn anew, never silently reused.
  run <- NULL
  if (cache && is.null(max_rows)) {
    signature <- if (is.null(cache_version)) {
      .mod_fingerprint(con, paste("SELECT", qi(value), "FROM", qi(input_table)))
    } else .window_signature(list(user_version = cache_version))
    params <- list(version = 1L, value = value, multiplier = multiplier, bins = bins)
    # Linear keeps its original cache key, so caches written by 1.3.5 stay valid.
    if (scale != "linear") params$scale <- scale
    name <- paste0("cache_qc_distribution_", .mod_key(con, list(input_table, signature, params)))
    run <- .mod_start_run(mod_db, "qc-distribution", input_table, name, params,
      signature = signature, reuse = TRUE)
    if (run$reused) {
      result <- unserialize(DBI::dbReadTable(con, name)$payload[[1]])
      result$cache <- list(table = name, reused = TRUE, version = cache_version)
      return(.mod_qc_distribution_result(mod_db, result, value, title, plot, save_path, count_scale))
    }
    on.exit(.mod_fail_run(con, run), add = TRUE)
  }
  sample <- if (is.null(max_rows)) "" else paste("USING SAMPLE", .window_integer(max_rows, "max_rows"), "ROWS")
  src <- sprintf("SELECT %s*%s AS value FROM %s %s", qi(value), .window_num(multiplier), qi(input_table), sample)
  if (!is.null(max_rows)) {
    sampled <- qi(basename(tempfile("_modseqr_qc_sample_")))
    DBI::dbExecute(con, paste("CREATE TABLE", sampled, "AS", src))
    on.exit(try(DBI::dbExecute(con, paste("DROP TABLE IF EXISTS", sampled)), silent = TRUE), add = TRUE)
    src <- paste("SELECT * FROM", sampled)
  }
  probabilities <- c(seq(0, .9, .1), .95, .99, .995, .999, 1)
  summary <- DBI::dbGetQuery(con, sprintf(
    "SELECT COUNT(*) n,MIN(value) minimum,MAX(value) maximum,
    AVG(value) mean,STDDEV_SAMP(value) sd,approx_quantile(value,[%s]) quantiles FROM (%s) s WHERE isfinite(value)",
    paste(probabilities, collapse = ","), src
  ))
  if (!summary$n) stop("No finite observations to summarize.")
  # Summary statistics stay in the original units; only the histogram is binned on
  # the requested scale.
  scaled <- sprintf("SELECT %s AS value FROM (%s) s WHERE isfinite(value)", .mod_qc_transform_sql("value", scale), src)
  range <- DBI::dbGetQuery(con, sprintf("SELECT MIN(value) lo,MAX(value) hi,COUNT(*) FILTER (WHERE value IS NULL) excluded FROM (%s) s", scaled))
  if (is.na(range$lo)) stop("No observations are valid on the ", scale, " scale.")
  width <- max((range$hi - range$lo) / bins, .Machine$double.eps)
  data <- DBI::dbGetQuery(con, sprintf(
    "SELECT LEAST(%s,FLOOR((value-%s)/%s))::INTEGER bin,COUNT(*) n
    FROM (%s) s WHERE value IS NOT NULL GROUP BY bin ORDER BY bin", bins - 1,
    .window_num(range$lo), .window_num(width), scaled
  ))
  data$mid <- range$lo + (data$bin + .5) * width
  quantiles <- data.frame(probability = probabilities, value = unlist(summary$quantiles))
  summary$quantiles <- NULL
  result <- list(summary = summary, quantiles = quantiles, bins = data, approximate_quantiles = TRUE, bin_width = width,
                 scale = scale, excluded_from_bins = range$excluded)
  if (!is.null(run)) {
    DBI::dbWriteTable(con, run$result_table, data.frame(payload = I(list(serialize(result, NULL)))), overwrite = TRUE)
    .mod_publish(con, run)
    result$cache <- list(table = run$output_table, reused = FALSE, version = cache_version)
  }
  .mod_qc_distribution_result(mod_db, result, value, title, plot, save_path, count_scale)
}

.mod_qc_distribution_result <- function(mod_db, result, value, title, plot, save_path, count_scale = "linear") {
  print(result$summary)
  message("Quantiles are approximate; histogram counts are computed in SQL.")
  if (isTRUE(result$cache$reused)) message("Reusing cached QC distribution.")
  scale <- result$scale %||% "linear"
  if (isTRUE(result$excluded_from_bins > 0)) {
    message(result$excluded_from_bins, " observation(s) cannot be shown on the ", scale, " scale and are left out of the histogram.")
  }
  if (plot) {
    data <- result$bins
    width <- result$bin_width
    # Bars are drawn as rectangles so a log count axis has a finite baseline (1).
    base <- if (count_scale == "log10") 1 else 0
    data$xmin <- data$mid - width / 2
    data$xmax <- data$mid + width / 2
    p <- ggplot2::ggplot(data) +
      ggplot2::geom_rect(ggplot2::aes(xmin = xmin, xmax = xmax, ymin = base, ymax = n)) +
      ggplot2::theme_minimal() +
      ggplot2::labs(title = title, x = if (scale == "linear") value else paste0(value, " (", scale, " scale)"),
                    y = "Observations")
    # The axis is labeled in original units whatever the binning scale.
    if (scale == "log10") {
      p <- p + ggplot2::scale_x_continuous(breaks = function(l) seq(floor(l[1]), ceiling(l[2])),
                                           labels = function(b) format(10^b, big.mark = ",", scientific = FALSE, trim = TRUE))
    } else if (scale == "sqrt") {
      p <- p + ggplot2::scale_x_continuous(labels = function(b) format(b^2, big.mark = ",", scientific = FALSE, trim = TRUE))
    }
    comma <- function(b) ifelse(is.na(b), NA_character_, format(b, big.mark = ",", scientific = FALSE, trim = TRUE))
    p <- p + if (count_scale == "log10") {
      ggplot2::scale_y_log10(breaks = function(l) 10^seq(floor(log10(l[1])), ceiling(log10(l[2]))), labels = comma)
    } else {
      ggplot2::scale_y_continuous(labels = comma)
    }
    print(p)
    if (!is.null(save_path)) ggplot2::ggsave(save_path, p, width = 8, height = 6)
    attr(p, "statistics") <- result
    mod_db$last_result <- p
  } else {
    mod_db$last_result <- result
  }
  invisible(mod_db)
}
