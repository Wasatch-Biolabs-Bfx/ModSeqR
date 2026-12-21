#' Collapse Windows Based on Methylation Differences
#'
#' This function collapses significant windows in a methylation dataset by merging
#' contiguous regions that meet the specified criteria. Can only collapse windows
#' once a differential modification analysis (calc_mod_diff()) has been called.
#'
#' @param mod_db A DuckDB database connection object or path to the database.
#' @param input_table Character. Name of the database table containing
#'        differential methylation windows to be collapsed. The table must
#'        contain at least the columns \code{chrom}, \code{start}, \code{end},
#'        \code{p_adjust}, and \code{meth_diff}. Default is \code{"mod_diff_windows"}.
#' @param output_table Character. Name of the output table to store collapsed
#'        windows (default: \code{"collapsed_windows"}).
#' @param table_name Deprecated. Use \code{output_table} instead.
#' @param max_distance Numeric. The maximum allowable distance between consecutive
#'        significant windows for merging (default: 1000).
#' @param sig_cutoff Numeric. The significance threshold for adjusted p-values
#'        (default: 0.05).
#' @param min_diff Numeric. The minimum absolute methylation difference required
#'        for inclusion in the analysis (default: 0.5).
#'
#' @return Invisibly returns the updated \code{"mod_db"} object with
#'   \code{current_table} set to \code{output_table}. The collapsed results are
#'   written to \code{output_table} inside the database. \code{last_result} is set to a tibble
#'   with columns \code{sample_name} and \code{n} if the table contains a \code{sample_name}
#'   column, otherwise a single integer row count.
#'
#' @details
#' The function performs the following steps:
#' \itemize{
#'   \item Filters the `mod_diff_windows` to retain only significant windows where
#'         `p_adjust <= sig_cutoff` and `ABS(meth_diff) >= min_diff`.
#'   \item Assigns a new region identifier based on proximity (`max_distance`) and
#'         the direction of methylation differences.
#'   \item Collapses regions by grouping contiguous windows, computing the
#'         average methylation difference (`avg_meth_diff`), and counting the
#'         number of merged windows.
#' }
#'
#' @importFrom DBI dbConnect dbDisconnect dbExistsTable dbExecute
#' @importFrom duckdb duckdb
#' @importFrom glue glue
#'
#' @export

collapse_mod_windows <- function(mod_db,
                                 input_table = "mod_diff_windows",
                                 output_table = "collapsed_windows",
                                 max_distance = 1000,
                                 sig_cutoff = 0.05,
                                 min_diff = 0.5,
                                 table_name = NULL) {
  if (!is.null(table_name)) {
    warning("'table_name' is deprecated; use 'output_table' instead.", call. = FALSE)
    output_table <- table_name
  }

  start_time <- Sys.time()
  mod_db <- .modhelper_connectDB(mod_db)

  # Check required columns in input table
  .modhelper_check_cols(.get_con(mod_db), input_table, c("chrom", "start", "end", "p_adjust", "meth_diff"))

  # Quote identifiers safely for DuckDB
  qi <- function(x) as.character(DBI::dbQuoteIdentifier(.get_con(mod_db), x))

  # ---- Check input table exists ----
  if (!DBI::dbExistsTable(.get_con(mod_db), input_table)) {
    stop(glue::glue(
      "Error: Table '{input_table}' not found in the database.\n",
      "Please run 'calc_mod_diff()' (or equivalent) to generate a differential windows table first.\n"
    ))
  }

  # ---- Validate required columns exist in the chosen input table ----
  cols <- DBI::dbListFields(.get_con(mod_db), input_table)
  required <- c("chrom", "start", "end", "p_adjust", "meth_diff")
  missing <- setdiff(required, cols)
  if (length(missing) > 0) {
    stop(glue::glue(
      "Error: Input table '{input_table}' is missing required columns: ",
      paste(missing, collapse = ", "),
      ".\nThis function expects differential-window output with at least: ",
      paste(required, collapse = ", "),
      ".\n"
    ))
  }

  cat("Collapsing windows on differential analysis results from: ", input_table, "\n", sep = "")

  # --- Build AVG(...) list dynamically based on existing columns ---
  patterns <- c("_counts_control$", "_counts_case$", "_frac_control$", "_frac_case$")
  match_cols <- cols[grepl(paste(patterns, collapse = "|"), cols)]

  avg_exprs <- if (length(match_cols)) {
    paste0("AVG(", qi(match_cols), ") AS ", qi(paste0("avg_", match_cols)))
  } else {
    character(0)
  }

  avg_select_sql <- if (length(avg_exprs)) {
    paste0(",\n      ", paste(avg_exprs, collapse = ",\n      "))
  } else {
    ""
  }

  query <- glue::glue(
    "WITH FilteredWindows AS (
       SELECT *
       FROM {qi(input_table)}
       WHERE {qi('p_adjust')} <= {sig_cutoff}
         AND ABS({qi('meth_diff')}) >= {min_diff}
     ),
     DirectionChanges AS (
       SELECT *, CASE WHEN SIGN({qi('meth_diff')}) IS DISTINCT FROM
         SIGN(LAG({qi('meth_diff')}) OVER (PARTITION BY {qi('chrom')} ORDER BY {qi('start')},{qi('end')},{qi('meth_diff')})) THEN 1 ELSE 0 END direction_change
       FROM FilteredWindows
     ),
     DirectionGroups AS (
       SELECT *,SUM(direction_change) OVER(PARTITION BY {qi('chrom')} ORDER BY {qi('start')},{qi('end')},{qi('meth_diff')} ROWS UNBOUNDED PRECEDING) direction_group
       FROM DirectionChanges
     ),
     PriorEnds AS (
       SELECT *,MAX({qi('end')}) OVER(PARTITION BY {qi('chrom')},direction_group ORDER BY {qi('start')},{qi('end')},{qi('meth_diff')} ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING) previous_end
       FROM DirectionGroups
     ),
     NumberedWindows AS (
       SELECT *,
         CASE
           WHEN previous_end IS NULL OR previous_end + {max_distance} < {qi('start')} THEN 1
           ELSE 0
         END AS new_region_flag
       FROM PriorEnds
     ),
     RegionGroups AS (
       SELECT *,
         SUM(new_region_flag) OVER (
           PARTITION BY {qi('chrom')} ORDER BY {qi('start')},{qi('end')},{qi('meth_diff')}
           ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW
         ) AS region_id
       FROM NumberedWindows
     )
     SELECT
       {qi('chrom')},
       MIN({qi('start')}) AS {qi('start')},
       MAX({qi('end')})   AS {qi('end')}
       {avg_select_sql}
       , AVG({qi('meth_diff')}) AS avg_meth_diff
       , COUNT(*) AS num_windows
     FROM RegionGroups
     GROUP BY {qi('chrom')}, region_id
     ORDER BY {qi('chrom')}, {qi('start')};"
  )

  mod_db <- .mod_query(mod_db, input_table, output_table, sub(";[[:space:]]*$", "", as.character(query)), kind = "collapse")

  end_time <- Sys.time()
  total_seconds <- as.numeric(end_time - start_time, units = "secs")

  if (total_seconds > 60) {
    message(
      "Windows successfully collapsed - ", output_table, " created!",
      "\nTime elapsed: ", round(total_seconds / 60, 2), " minutes\n"
    )
  } else {
    message(
      "Windows successfully collapsed - ", output_table, " created!",
      "\nTime elapsed: ", round(total_seconds, 2), " seconds\n"
    )
  }

  cols <- DBI::dbListFields(.get_con(mod_db), output_table)
  mod_db$last_result <- if ("sample_name" %in% cols) {
    dplyr::tbl(.get_con(mod_db), output_table) |>
      dplyr::count(sample_name) |>
      dplyr::collect()
  } else {
    DBI::dbGetQuery(.get_con(mod_db), sprintf("SELECT COUNT(*) AS n FROM %s", qi(output_table)))$n
  }
  mod_db$current_table <- output_table
  mod_db <- .modhelper_cleanup(mod_db)
  invisible(mod_db)
}
