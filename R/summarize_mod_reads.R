#' Summarize Reads in a Database
#'
#' This function summarizes reads from a database, filtering and processing
#' the data based on a provided key table (if given). It computes statistics
#' on the reads such as the number of calls, CpG positions, and fractions of
#' methylation (`m`), hydroxymethylation (`h`), and total calls. The function
#' interacts with the database to generate a `reads` table.
#'
#' @param mod_db A character string specifying the path to the DuckDB database.
#' @param input_table A string specifying the name of the input calls-format table
#'   to summarize. Accepts any table with the required columns. Default is
#'   \code{"calls"}. Required columns: \code{read_id}, \code{sample_name},
#'   \code{chrom}, \code{start}, \code{end}, \code{read_length}, \code{call_code}.
#' @param output_table A string specifying what the output table should be called
#'   in the database. Default is \code{"reads"}.
#' @param regions_table Optional database annotation table name or path to a CSV, TSV, or BED file specifying
#'   genomic regions to filter reads by. Must include columns: \code{chrom},
#'   \code{start}, \code{end}.
#' @param min_length An integer specifying the the minimum read_length.
#' @param min_CGs An integer specifying the minimum number of CG sites required for a read to be included in the summary.
#' @param input_calls_table Deprecated. Use \code{input_table} instead.
#' @param output_reads_table Deprecated. Use \code{output_table} instead.
#'
#' @param resume,reuse,overwrite Resume read partitions, reuse validated outputs, or replace after success.
#' @param read_buckets Optional read-hash bucket count per sample; NULL plans automatically.
#' @return Invisibly returns the \code{"mod_db"} object with \code{current_table} set to
#'   \code{output_table}. \code{last_result} is set to a tibble with columns
#'   \code{sample_name} and \code{n} (row count per sample).
#'
#' @details
#' A reusable Parquet layout groups complete sample/read identities into hash
#' partitions. Each output partition and completion marker commit together.
#' Optional half-open annotation membership is a semi-join, so overlapping regions
#' do not duplicate call rows. num_sites counts unique chromosome/start anchors,
#' while total_calls counts observations.
#'
#' One output row is one alignment block, keyed by \code{sample_name},
#' \code{read_id}, \code{chrom} and, when the input has it, \code{flag}. A
#' chimeric read's primary and supplementary alignments (or opposite-strand
#' blocks on one chromosome) are summarized separately rather than averaged
#' across unrelated loci. \code{alignment_chromosomes} still reports how many
#' chromosomes the whole read touched, so multichromosome reads stay identifiable.
#'
#' @examples
#' \dontrun{
#' # Requires an existing database and annotation file.
#' mod_db <- connect_mod_db("my_data.mod.db")
#' region_bed <- "islands_hg38.bed"
#'
#' # Summarize Reads
#' summarize_mod_reads(mod_db, regions_table = region_bed)
#' disconnect_mod_db(mod_db)
#' }
#'
#' @importFrom DBI dbConnect dbDisconnect dbExecute dbExistsTable dbRemoveTable dbWriteTable
#' @importFrom duckdb duckdb
#' @importFrom dplyr tbl select
#' @importFrom glue glue
#' @importFrom tools file_ext
#' @importFrom readr read_csv read_tsv
#' @export

# Bucket Approach
summarize_mod_reads <- function(
  mod_db, input_table = "calls", output_table = "reads", regions_table = NULL,
  min_length = 100, min_CGs = 5, input_calls_table = NULL, output_reads_table = NULL,
  resume = TRUE, reuse = TRUE, overwrite = TRUE, read_buckets = NULL
) {
  if (!is.null(input_calls_table)) input_table <- input_calls_table
  if (!is.null(output_reads_table)) output_table <- output_reads_table
  min_CGs <- .window_integer(min_CGs, "min_CGs")
  if (length(min_length) != 1 || !is.finite(min_length) || min_length < 0) stop("min_length must be nonnegative.")
  mod_db <- .modhelper_connectDB(mod_db)
  con <- .get_con(mod_db)
  annotation <- if (is.null(regions_table)) NULL else .mod_annotation(mod_db, regions_table)
  deps <- c(input_table, annotation)
  sig <- .window_signature(lapply(deps, function(x) .mod_input_signature(con, x)))
  # "alignment_blocks" versions the output semantics so summaries written by the
  # older read-level grouping are never reused as if they were block-level.
  run <- .mod_start_run(mod_db, "reads", input_table, output_table, list(min_length, min_CGs, annotation, read_buckets, "alignment_blocks"),
    resume, reuse, overwrite,
    signature = sig
  )
  if (!run$reused) {
    on.exit(.mod_fail_run(con, run), add = TRUE)
    .mod_register_dependencies(con, run$run_id, deps)
    groups <- .mod_read_layout(mod_db, input_table, read_buckets)
    block_key <- c("sample_name", "read_id", "chrom", if ("flag" %in% DBI::dbListFields(con, input_table)) "flag")
    block_sql <- paste(.mod_qi(con, block_key), collapse = ",")
    for (i in seq_along(groups)) {
      unit <- as.character(i)
      if (.mod_job_done(con, run$run_id, unit)) next
      predicate <- if (is.null(annotation)) "TRUE" else paste0("EXISTS (SELECT 1 FROM ", .mod_qi(con, annotation), " a WHERE c.chrom::VARCHAR=a.chrom::VARCHAR AND c.start>=a.start AND c.start<a.\"end\")")
      # read_id is not a read on its own: it can be truncated (short_ids) and a
      # chimeric read has several independent alignment blocks. Summarize each
      # block; count the read's chromosomes separately so they stay visible.
      query <- sprintf(
        "WITH c AS (SELECT * FROM %s c WHERE %s),
        n AS (SELECT sample_name,read_id,COUNT(DISTINCT chrom) AS alignment_chromosomes FROM c GROUP BY sample_name,read_id)
        SELECT b.%s,n.alignment_chromosomes,b.* EXCLUDE (%s) FROM (
        SELECT %s,COUNT(*) total_calls,COUNT(DISTINCT start) num_sites,MIN(start) first_cpg_pos,MAX(start)+1 last_cpg_pos,
        MAX(read_length) read_length,COUNT(*) FILTER(WHERE call_code='-') c_counts,
        COUNT(*) FILTER(WHERE call_code='m') m_counts,COUNT(*) FILTER(WHERE call_code='h') h_counts,
        COUNT(*) FILTER(WHERE call_code IN ('m','h')) mh_counts,
        AVG((call_code='m')::INTEGER) m_frac,AVG((call_code='h')::INTEGER) h_frac,
        AVG((call_code IN ('m','h'))::INTEGER) mh_frac FROM c
        GROUP BY %s HAVING COUNT(DISTINCT start) >= %s AND MAX(read_length)>=%s) b
        JOIN n USING (sample_name,read_id)",
        groups[[i]], predicate, paste(.mod_qi(con, block_key), collapse = ",b."), block_sql,
        block_sql, block_sql, .window_num(min_CGs), .window_num(min_length)
      )
      DBI::dbWithTransaction(con, {
        command <- if (DBI::dbExistsTable(con, run$result_table)) "INSERT INTO" else "CREATE TABLE"
        DBI::dbExecute(con, paste(command, .mod_qi(con, run$result_table), if (command == "CREATE TABLE") "AS" else "", query))
        .mod_job_finish(con, run$run_id, unit)
      })
      .mod_batch_completed(run$run_id, unit)
      message("Read summaries: ", i, "/", length(groups), " partitions")
    }
    if (!DBI::dbExistsTable(con, run$result_table)) stop("No source reads to summarize.")
    .mod_publish(con, run)
  }
  .mod_result(mod_db, output_table)
}
