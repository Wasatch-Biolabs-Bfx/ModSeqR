#' Run Differential Analysis on Methylation Data
#'
#' This function performs a differential analysis on methylation data based on the specified input
#' table and applies the appropriate summarization method. It supports analysis of positions, regions, or windows.
#' The function handles the summarization of methylation data and performs differential modification analysis
#' based on case-control comparisons.
#'
#' @param mod_db A `mod_db` object representing the DuckDB database containing methylation data.
#'   The database should include necessary tables for the analysis, such as positions, regions, or windows.
#' @param out_path The directory in which the "Mod_Diff_Analysis_Results" directory containing result data will be written out too.
#' If the user does not provide a directory, the working directory will be used.
#' @param input_table A character string specifying the name of the table to analyze, or one of the
#'   default types: \code{"positions"}, \code{"regions"}, or \code{"windows"}. If the table already
#'   exists in the database, summarization is skipped and its type is detected automatically.
#'   If it does not exist and the value is a known default type, the appropriate summarization
#'   function is run first.
#' @param region_file A character string specifying the path to the region annotation file (required if `input_table` is `"regions"`).
#'   This file should be in a supported format (e.g., BED, CSV, TSV).
#' @param window_size An integer specifying the window size for summarizing methylation data if `input_table` is `"windows"`.
#'   The default value is 1000.
#' @param step_size An integer specifying the step size for sliding windows if `input_table` is `"windows"`.
#'   The default value is 10.
#' @param cases A character vector of sample names to be used as cases in the differential analysis.
#'   This argument is required and cannot be NULL.
#' @param controls A character vector of sample names to be used as controls in the differential analysis.
#'   This argument is required and cannot be NULL.
#' @param mod_type A character string specifying the modification type to analyze. The default is `"mh"`,
#'   which includes both methylation and hydroxymethylation.
#'   Other options are `"c"` for unmodified cytosine, `"m"` for methylation, and `"h"` for hydroxymethylation.
#' @param calc_type A character string specifying the type of statistical test to use for the differential analysis.
#'   The default is `"fast_fisher"`, but other calculation methods can be implemented.
#' @param p_val_max Adjusted p-value (FDR) cutoff for significant exports.
#' @param output_table Optional differential result name.
#' @param export_all Export all per-sample observations to CSV, default FALSE.
#' @param call_type Deprecated. Use \code{input_table} instead.
#'
#' @details
#' This function first checks whether the specified \code{input_table} already exists in the database.
#' If it does, summarization is skipped and the table type is auto-detected from its columns.
#' If it does not exist and \code{input_table} is one of \code{"positions"}, \code{"regions"}, or
#' \code{"windows"}, the appropriate \code{summarize_mod_*()} function is called first.
#' It then proceeds with a differential modification analysis between the provided case and control samples.
#'
#' @return Invisibly returns the \code{"mod_db"} object (connection closed on return).
#'   \code{last_result} is set to a named character vector of exported file paths:
#'   \code{mod_diff} (full differential results), \code{all_cpgs} (all CpG data), and
#'   \code{sig_cpgs} (significant sites only).
#'
#' @importFrom dplyr select filter matches semi_join
#' @importFrom tidyr pivot_longer pivot_wider unite
#' @importFrom utils write.csv
#' @importFrom stats setNames
#' @importFrom fs dir_create
#'
#' @export

run_mod_analysis <- function(mod_db,
                         out_path = NULL,
                         input_table,
                         region_file = NULL,
                         window_size = 1000,
                         step_size = 10,
                         cases,
                         controls,
                         mod_type = "mh",
                         calc_type = "fast_fisher",
                         p_val_max = 0.05,
                         call_type = NULL,
                         output_table = NULL,
                         export_all = FALSE) {

  if (!is.null(call_type)) {
    warning("'call_type' is deprecated; use 'input_table' instead.", call. = FALSE)
    input_table <- call_type
  }

  if (missing(input_table) || is.null(input_table)) {
    stop("Error: The 'input_table' argument is required and cannot be NULL. Please specify 'positions', 'regions', 'windows', or an existing table name.")
  }

  if (missing(cases) || is.null(cases)) {
    stop("Error: The 'cases' argument is required and cannot be NULL. Please specify which samples are to be cases for differential analysis.")
  }

  if (missing(controls) || is.null(controls)) {
    stop("Error: The 'controls' argument is required and cannot be NULL. Please specify which samples are to be controls for differential analysis.")
  }

  cat("\nRunning Analyses...\n")
  # Record the start time
  start_time <- Sys.time()

  # Check whether the table already exists in the database
  mod_db <- .modhelper_connectDB(mod_db)
  con <- .get_con(mod_db)
  qi <- function(x) as.character(DBI::dbQuoteIdentifier(con, x))
  qs <- function(x) as.character(DBI::dbQuoteString(con, x))
  table_exists <- DBI::dbExistsTable(con, input_table)

  if (table_exists) {
    # Table already exists — skip summarization, detect type
    table_type <- .modhelper_detect_table_type(con, input_table)
    cat(paste0("Table '", input_table, "' found in database (type: ", table_type, "). Skipping summarization.\n"))
  } else {
    # Table does not exist — run appropriate summarization
    if (input_table == "positions") {
      mod_db <- summarize_mod_positions(mod_db)
      table_type <- "positions"
    } else if (input_table == "regions") {
      if (is.null(region_file)) {
        stop(paste("Error: region annotation file missing.\n
                 Please include path to annotation file in the region_file argument of this function.\n"))
      }
      mod_db <- summarize_mod_regions(mod_db, region_file = region_file)
      table_type <- "regions"
    } else if (input_table == "windows") {
      mod_db <- summarize_mod_windows(mod_db, window_size = window_size, step_size = step_size)
      table_type <- "windows"
    } else {
      stop(paste0("Error: Table '", input_table, "' does not exist in the database and is not a known default type.\n",
                  "Please specify 'positions', 'regions', or 'windows', or ensure the table exists first."))
    }
  }

  diff_table_name <- output_table %||% paste0("mod_diff_", input_table)

  # Second, run differential modification analysis...
  cat("\nBeginning Differential Analysis...\n")
  mod_db <- calc_mod_diff(mod_db, input_table = input_table, output_table = diff_table_name,
                          cases = cases, controls = controls,
                          mod_type = mod_type, calc_type = calc_type)

  # Third, create directory for user with meth_diff table, all methylation data, and the significant regions/windows/positions meth data...
  if (is.null(out_path)) {
    out_path = getwd()
  }

  cat(paste0("\nWriting out differential analysis results to ", out_path, "\n"))

  new_dir <- file.path(out_path, "Mod_Diff_Analysis_Results")

  if (!dir.exists(new_dir)) {
    dir.create(new_dir, recursive = TRUE)
  }

  # Write out the mod_diff table from analysis
  mod_diff_path <- file.path(new_dir, "mod_diff.csv")
  # Write the data frame to a CSV file DIRECTLY from the database
  # Connect to the database
  mod_db <- .modhelper_connectDB(mod_db)

  DBI::dbExecute(con, sprintf("COPY %s TO %s (HEADER, DELIMITER ',')", qi(diff_table_name), qs(mod_diff_path)))
  all_CGs_path <- NULL
  if (isTRUE(export_all)) {
    all_CGs_path <- file.path(new_dir, "All_CpGs.csv")
    DBI::dbExecute(con, sprintf("COPY %s TO %s (HEADER, DELIMITER ',')", qi(input_table), qs(all_CGs_path)))
  }
  Sig_CGs_path <- file.path(new_dir, "Sig_CpGs.csv")
  if (table_type == "windows") {
    collapsed_table <- paste0("collapsed_", diff_table_name)
    mod_db <- collapse_mod_windows(mod_db, input_table = diff_table_name,
      output_table = collapsed_table, sig_cutoff = p_val_max)
    DBI::dbExecute(con, sprintf("COPY %s TO %s (HEADER, DELIMITER ',')", qi(collapsed_table), qs(Sig_CGs_path)))
  } else {
    keys <- intersect(c("chrom", "start", "end", "region_name"), DBI::dbListFields(con, input_table))
    key_sql <- paste(paste0("c.", qi(keys), " = d.", qi(keys)), collapse = " AND ")
    DBI::dbExecute(con, sprintf("COPY (SELECT c.* FROM %s c WHERE EXISTS
      (SELECT 1 FROM %s d WHERE %s AND d.p_adjust <= %s)) TO %s (HEADER, DELIMITER ',')",
      qi(input_table), qi(diff_table_name), key_sql, as.numeric(p_val_max), qs(Sig_CGs_path)))
  }

  cat("\nRun Analysis Complete!\n")

  mod_db$last_result <- c(
    mod_diff = mod_diff_path,
    all_cpgs = all_CGs_path,
    sig_cpgs = Sig_CGs_path
  )

  # Record the end time
  end_time <- Sys.time()

  total_time_difftime <- end_time - start_time

  # Convert the total_time_difftime object to numeric seconds for a reliable comparison
  total_seconds <- as.numeric(total_time_difftime, units = "secs")

  if (total_seconds > 60) {
    # If greater than 60 seconds, convert to numeric minutes for display
    total_minutes <- as.numeric(total_time_difftime, units = "mins")
    message("Time elapsed: ", round(total_minutes, 2), " minutes\n")
  } else {
    # Otherwise, display in numeric seconds
    message("Time elapsed: ", round(total_seconds, 2), " seconds\n")
  }

  invisible(mod_db)
}
