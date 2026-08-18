#' Summarize Reads in a Database
#'
#' This function summarizes reads from a database, filtering and processing
#' the data based on a provided key table (if given). It computes statistics
#' on the reads such as the number of calls, CpG positions, and fractions of
#' methylation (`m`), hemi-methylation (`h`), and total calls. The function
#' interacts with the database to generate a `reads` table.
#'
#' @param mod_db A character string specifying the path to the DuckDB database.
#' @param input_table A string specifying the name of the input calls-format table
#'   to summarize. Accepts any table with the required columns. Default is
#'   \code{"calls"}. Required columns: \code{read_id}, \code{sample_name},
#'   \code{chrom}, \code{start}, \code{end}.
#' @param output_table A string specifying what the output table should be called
#'   in the database. Default is \code{"reads"}. One row is emitted per
#'   \emph{alignment block}, keyed by \code{sample_name}, \code{read_id},
#'   \code{chrom} and (when the input table has one) \code{flag} -- not by
#'   \code{read_id} alone. \code{read_id} is truncated by \code{short_ids} and so
#'   collides across samples, and the separate alignment blocks of a chimeric read
#'   sit at unrelated loci and must not be averaged into a single row. Two
#'   supplementary blocks of the same read on the same chromosome \emph{and} the
#'   same strand are still merged; separating those would require reference-gap
#'   segmentation with a tunable threshold.
#' @param regions_table Optional path to a CSV, TSV, or BED file specifying
#'   genomic regions to filter reads by. Must include columns: \code{chrom},
#'   \code{start}, \code{end}. Regions of any width are supported, including
#'   those spanning multiple 10-kb bucket boundaries. Rows with
#'   \code{end < start} raise an error.
#' @param min_length An integer specifying the the minimum read_length.
#' @param min_CGs An integer specifying the minimum number of CG sites required for a read to be included in the summary.
#' @param input_calls_table Deprecated. Use \code{input_table} instead.
#' @param output_reads_table Deprecated. Use \code{output_table} instead.
#'
#' @return Invisibly returns the \code{"mod_db"} object with \code{current_table} set to
#'   \code{output_table}. \code{last_result} is set to a tibble with columns
#'   \code{sample_name} and \code{n} (row count per sample).
#'
#' @details
#' The function connects to the provided DuckDB database, optionally filters reads based on the key table, and then summarizes the read data. It creates a temporary table for the filtered reads (if a key table is provided) and creates a summary table called `reads` with information on the total number of calls, the positions of the first and last CG sites, and counts for different types of calls (`m`, `h`, and `-`).
#'
#' @examples
#' #Specify the path to the database
#'  mod_db <- system.file("my_data.mod.db", package = "ModSeqR")
#'  region_bed = system.file("Islands_hg38_test.csv", package = "ModSeqR")
#'
#'  # Summarize Reads
#'  summarize_mod_reads(mod_db, region_bed)
#'
#' @importFrom DBI dbConnect dbDisconnect dbExecute dbExistsTable dbRemoveTable dbWriteTable
#' @importFrom duckdb duckdb
#' @importFrom dplyr tbl select
#' @importFrom glue glue
#' @importFrom tools file_ext
#' @importFrom readr read_csv read_tsv
#' @export

# Bucket Approach
summarize_mod_reads <- function(mod_db,
                                input_table = "calls",
                                output_table = "reads",
                                regions_table = NULL,
                                min_length = 100,
                                min_CGs = 5,
                                input_calls_table = NULL,
                                output_reads_table = NULL)
{
  if (!is.null(input_calls_table)) {
    warning("'input_calls_table' is deprecated; use 'input_table' instead.", call. = FALSE)
    input_table <- input_calls_table
  }
  if (!is.null(output_reads_table)) {
    warning("'output_reads_table' is deprecated; use 'output_table' instead.", call. = FALSE)
    output_table <- output_reads_table
  }

  start_time <- Sys.time()

  # Open the database connection
  mod_db <- .modhelper_connectDB(mod_db)

  # Check required columns in input table
  .modhelper_check_cols(.get_con(mod_db), input_table, c("read_id", "sample_name", "chrom", "start", "end"))

  # Optionally read and upload regions table if provided
  if (!is.null(regions_table)) {
    file_ext <- tools::file_ext(regions_table)
    if (file_ext == "csv") {
      annotation <- readr::read_csv(regions_table, show_col_types = FALSE)
    } else if (file_ext %in% c("bed", "tsv")) {
      annotation <- readr::read_tsv(regions_table, show_col_types = FALSE)
    } else {
      stop("Invalid regions table file type. Use CSV, TSV, or BED.")
    }

    required_cols <- c("chrom", "start", "end")
    if (!all(required_cols %in% colnames(annotation))) {
      stop("Regions table must include columns: chrom, start, end")
    }

    if (any(annotation$end < annotation$start, na.rm = TRUE)) {
      stop("Regions table has row(s) with end < start")
    }

    dbExecute(.get_con(mod_db), "DROP TABLE IF EXISTS temp_regions_table;")
    # The bucket column exists only to give the join below an equality key (so
    # DuckDB can hash-join instead of nested-looping the range predicate). The
    # join keys on the *call's* bucket, so a region wider than 10 kb needs one
    # row per bucket it spans -- otherwise every call past the region's own
    # bucket silently fails the equality and is dropped. Each call still matches
    # exactly one (region, bucket) row, so this restores lost rows without
    # duplicating any.
    lo   <- as.integer(annotation$start %/% 10000)
    hi   <- as.integer(annotation$end   %/% 10000)
    reps <- hi - lo + 1L
    annotation <- annotation[rep(seq_len(nrow(annotation)), reps), , drop = FALSE]
    annotation$bucket <- sequence(reps, from = lo)
    DBI::dbWriteTable(.get_con(mod_db), "temp_regions_table", annotation, temporary = TRUE)
  }

  cat("Summarizing Reads...\n")

  if (dbExistsTable(.get_con(mod_db), output_table))
    dbRemoveTable(.get_con(mod_db), output_table)

  # read_id alone is not a read: it is truncated to 12 chars by short_ids (so it
  # collides across samples) and a chimeric read contributes several independent
  # alignment blocks that must be summarized separately rather than averaged
  # together. Key on sample + read + alignment block instead. `flag` is optional
  # because only read_id/sample_name/chrom/start/end are documented as required.
  call_cols <- DBI::dbListFields(.get_con(mod_db), input_table)
  has_flag  <- "flag" %in% call_cols
  group_key <- c("c.sample_name", "c.read_id", "c.chrom",
                 if (has_flag) "c.flag")
  group_sql <- paste(group_key, collapse = ", ")
  flag_sel  <- if (has_flag) "        c.flag,\n" else ""

  query <- glue::glue("
    CREATE TABLE {output_table} AS
    SELECT
        c.sample_name,
        c.read_id,
        c.chrom,
{flag_sel}        COUNT(*) AS total_calls,
        MIN(c.start) AS first_cpg_pos,
        MAX(c.end) AS last_cpg_pos,
        ANY_VALUE(c.read_length) AS read_length,
        SUM(CASE WHEN c.call_code = '-' THEN 1 ELSE 0 END) AS c_counts,
        SUM(CASE WHEN c.call_code = 'm' THEN 1 ELSE 0 END) AS m_counts,
        SUM(CASE WHEN c.call_code = 'h' THEN 1 ELSE 0 END) AS h_counts,
        SUM(CASE WHEN c.call_code IN ('m', 'h') THEN 1 ELSE 0 END) AS mh_counts,
        SUM(CASE WHEN c.call_code = 'm' THEN 1 ELSE 0 END) * 1.0 / COUNT(*) AS m_frac,
        SUM(CASE WHEN c.call_code = 'h' THEN 1 ELSE 0 END) * 1.0 / COUNT(*) AS h_frac,
        SUM(CASE WHEN c.call_code IN ('m', 'h') THEN 1 ELSE 0 END) * 1.0 / COUNT(*) AS mh_frac
    FROM {input_table} c
    {if (!is.null(regions_table))
        \"JOIN temp_regions_table k
        ON c.chrom = k.chrom
        AND k.bucket = FLOOR(c.start / 10000)
        AND c.start >= k.start
        AND c.start <= k.end\" else \"\"}
    GROUP BY {group_sql}
    HAVING total_calls >= {min_CGs}
       AND read_length >= {min_length}")

  dbExecute(.get_con(mod_db), query)

  cat("\n")
  end_time <- Sys.time()
  total_seconds <- as.numeric(end_time - start_time, units = "secs")

  if (total_seconds > 60) {
    message("Reads table successfully created as ", output_table, " in database!",
            "\nTime elapsed: ", round(total_seconds / 60, 2), " minutes\n")
  } else {
    message("Reads table successfully created as ", output_table, " in database!",
            "\nTime elapsed: ", round(total_seconds, 2), " seconds\n")
  }

  mod_db$last_result <- dplyr::tbl(.get_con(mod_db), output_table) |>
    dplyr::count(sample_name) |>
    dplyr::collect()
  print(head(dplyr::tbl(.get_con(mod_db), output_table)))
  mod_db$current_table = output_table
  mod_db <- .modhelper_cleanup(mod_db)
  invisible(mod_db)
}
