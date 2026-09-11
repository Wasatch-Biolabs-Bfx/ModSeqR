#' Classify Reads as Case or Control Based on Methylation Profiles
#'
#' Uses CpGs inside reference regions to classify complete sample/read identities
#' as case, control or unknown. Region evidence is retained and overlapping-region
#' CpG votes are deduplicated before the combined fragment label is assigned.
#'
#' @param mod_db Path to a DuckDB `.db` file created by this package (e.g., from `summarize_mod_reads()`).
#' @param input_table Raw calls table, default calls. Requires sample_name,
#'   read_id, chrom, start and call_code; query_kmer selects CG calls when present.
#' @param output_table Character. Name of the output table to store classified reads
#'   (default: \code{"classified_reads"}).
#' @param key_table Database table or CSV/TSV/BED/Parquet annotation with chrom,
#'   start, end and mh_frac_case/mh_frac_control or avg_mh_frac_case/avg_mh_frac_control.
#' @param case Character string used to label case reads (e.g., `"case"`).
#' @param control Character string used to label control reads (e.g., `"control"`).
#' @param meth_diff_threshold Numeric value specifying the maximum difference in `mh_frac` allowed
#' to match a reference fraction. Ties and distances outside this threshold do not vote.
#' @param reads_table Deprecated. Use \code{input_table} instead.
#' @param table_name Deprecated. Use \code{output_table} instead.
#'
#' @param min_cpgs Minimum inside-region CpGs for a region vote.
#' @param min_votes Minimum unique CpG votes for a fragment label.
#' @param vote_fraction Required winning vote fraction, greater than one half.
#' @param conflict Mixed evidence policy: unknown (default) or majority. Contradictory overlapping-region votes always produce unknown.
#' @param resume,reuse,overwrite Resume jobs, reuse validated results, or replace after success.
#' @param read_buckets Optional read-hash bucket count per sample; NULL plans automatically.
#' @return Invisibly returns the \code{"mod_db"} object (connection closed on return) with
#' \code{current_table} set to \code{output_table}. The output table in the database includes:
#' \itemize{
#'   \item \code{sample_name} – Sample identifier
#'   \item \code{read_id} – Unique read identifier
#'   \item \code{first_cpg_pos} – First CpG position of the read
#'   \item \code{last_cpg_pos} – Last CpG position of the read
#'   \item \code{mh_frac} – Methylation fraction of the read
#'   \item \code{classification} – \code{"case"}, \code{"control"}, or \code{"unknown"}
#' }
#'   \code{last_result} is set to a tibble with columns \code{classification} and \code{n}
#'   (read count per class).
#'
#' @details
#' This function runs entirely in SQL for scalability. It performs an interval join
#' between the `reads` table and the key table on `chrom` and CpG position range,
#' then classifies each read based on proximity of `mh_frac` to either `avg_mh_frac_control` or `avg_mh_frac_case`.
#'
#' @details
#' Input must contain raw calls. If query_kmer is present, only CG calls vote;
#' otherwise the input is assumed to contain CpGs. Only m, h and unmodified (-)
#' calls are informative. Whole-read fractions are not valid classifier inputs.
#' A durable read-hash layout keeps complete sample/read identities together.
#' The output includes one label per fragment and vote/conflict counts. A companion
#' table named output_table_evidence retains per-region inside-CpG evidence.
#' Overlapping annotations cannot multiply a CpG vote. Outside-region calls do not vote.
#'
#' @examples
#' \dontrun{
#' classify_mod_reads(
#'   mod_db = "my_data.mod.db",
#'   key_table = "key_table.csv",
#'   case = "treated",
#'   control = "untreated",
#'   meth_diff_threshold = 0.1
#' )
#' }
#'
#' @importFrom DBI dbConnect dbDisconnect dbExistsTable dbExecute dbWriteTable
#' @importFrom duckdb duckdb
#' @importFrom readr read_csv read_tsv
#' @importFrom tools file_ext
#' @importFrom dplyr tbl
#' @importFrom glue glue
#'
#' @export

classify_mod_reads <- function(
  mod_db, input_table = "calls", output_table = "classified_reads", key_table,
  case = "case", control = "control", meth_diff_threshold = .1, reads_table = NULL, table_name = NULL,
  min_cpgs = 1, min_votes = 1, vote_fraction = .6, conflict = c("unknown", "majority"),
  resume = TRUE, reuse = TRUE, overwrite = TRUE, read_buckets = NULL
) {
  if (!is.null(reads_table)) input_table <- reads_table
  if (!is.null(table_name)) output_table <- table_name
  conflict <- match.arg(conflict)
  if (length(case) != 1 || length(control) != 1 || anyNA(c(case, control)) || case == control || any(c(case, control) == "unknown")) stop("Choose distinct case/control labels other than unknown.")
  if (length(meth_diff_threshold) != 1 || !is.finite(meth_diff_threshold) || meth_diff_threshold < 0 || meth_diff_threshold > 1) stop("meth_diff_threshold must be in [0,1].")
  if (length(vote_fraction) != 1 || !is.finite(vote_fraction) || vote_fraction <= .5 || vote_fraction > 1) stop("vote_fraction must be in (.5,1].")
  min_cpgs <- .window_integer(min_cpgs, "min_cpgs")
  min_votes <- .window_integer(min_votes, "min_votes")
  mod_db <- .modhelper_connectDB(mod_db)
  con <- .get_con(mod_db)
  qi <- function(x) .mod_qi(con, x)
  qs <- function(x) .mod_qs(con, x)
  if (!"call_code" %in% DBI::dbListFields(con, input_table)) stop("Classification requires raw CpG calls; whole-read fractions cannot establish inside-region evidence.")
  ref <- .mod_annotation(mod_db, key_table)
  fields <- DBI::dbListFields(con, ref)
  case_col <- if ("mh_frac_case" %in% fields) "mh_frac_case" else "avg_mh_frac_case"
  ctrl_col <- if ("mh_frac_control" %in% fields) "mh_frac_control" else "avg_mh_frac_control"
  .modhelper_check_cols(con, ref, c(case_col, ctrl_col))
  deps <- c(input_table, ref)
  sig <- .window_signature(lapply(deps, function(x) .mod_input_signature(con, x)))
  params <- list(case, control, meth_diff_threshold, min_cpgs, min_votes, vote_fraction, conflict, read_buckets)
  groups <- .mod_read_layout(mod_db, input_table, read_buckets)
  cpg_filter <- if ("query_kmer" %in% DBI::dbListFields(con, input_table)) "query_kmer='CG' AND call_code IN ('m','h','-')" else "call_code IN ('m','h','-')"
  evidence <- paste0(output_table, "_evidence")
  run <- .mod_start_run(mod_db, "fragment-evidence", input_table, evidence, params, resume, reuse, overwrite, signature = sig)
  if (!run$reused) {
    on.exit(.mod_fail_run(con, run), add = TRUE)
    .mod_register_dependencies(con, run$run_id, deps)
    for (i in seq_along(groups)) {
      unit <- as.character(i)
      if (.mod_job_done(con, run$run_id, unit)) next
      query <- sprintf("WITH sites AS (SELECT sample_name,read_id,chrom,start,
        AVG((call_code IN ('m','h'))::INTEGER) AS value FROM (SELECT * FROM %s WHERE %s) cg GROUP BY sample_name,read_id,chrom,start),
        refs AS (SELECT DISTINCT chrom::VARCHAR AS chrom,start,\"end\",%s AS case_frac,%s AS control_frac FROM %s),
        fractions AS (SELECT s.sample_name,s.read_id,r.chrom,r.start,r.\"end\",r.case_frac,r.control_frac,
          COUNT(*) num_cpgs,AVG(s.value) mh_frac FROM sites s JOIN refs r
          ON s.chrom=r.chrom AND s.start>=r.start AND s.start<r.\"end\"
          GROUP BY s.sample_name,s.read_id,r.chrom,r.start,r.\"end\",r.case_frac,r.control_frac)
        SELECT *,%s::INTEGER partition_id,CASE WHEN num_cpgs<%s THEN 0
          WHEN ABS(mh_frac-case_frac)<=%s AND ABS(mh_frac-case_frac)<ABS(mh_frac-control_frac) THEN 1
          WHEN ABS(mh_frac-control_frac)<=%s AND ABS(mh_frac-control_frac)<ABS(mh_frac-case_frac) THEN -1
          ELSE 0 END vote FROM fractions", groups[[i]], cpg_filter, qi(case_col), qi(ctrl_col), qi(ref), i, min_cpgs, meth_diff_threshold, meth_diff_threshold)
      .mod_append_job(con, run, unit, query)
    }
    if (!DBI::dbExistsTable(con, run$result_table)) stop("No input fragments.")
    .mod_publish(con, run)
  }
  sig <- .window_signature(list(sig, .mod_input_signature(con, evidence)))
  run <- .mod_start_run(mod_db, "fragment-voting", input_table, output_table, params, resume, reuse, overwrite, signature = sig)
  if (!run$reused) {
    on.exit(.mod_fail_run(con, run), add = TRUE)
    .mod_register_dependencies(con, run$run_id, c(deps, evidence))
    for (i in seq_along(groups)) {
      unit <- as.character(i)
      if (.mod_job_done(con, run$run_id, unit)) next
      query <- sprintf("WITH sites AS (SELECT DISTINCT sample_name,read_id,chrom,start FROM %s WHERE %s),
        reads AS (SELECT sample_name,read_id,MIN(start) first_cpg_pos,MAX(start)+1 last_cpg_pos,
          COUNT(DISTINCT chrom) alignment_chromosomes FROM %s GROUP BY sample_name,read_id),
        cpg_votes AS (SELECT s.sample_name,s.read_id,s.chrom,s.start,
          MAX((e.vote=1)::INTEGER) c,MAX((e.vote=-1)::INTEGER) t FROM sites s
          JOIN (SELECT * FROM %s WHERE partition_id=%s) e
          ON s.sample_name=e.sample_name AND s.read_id=e.read_id AND s.chrom=e.chrom
            AND s.start>=e.start AND s.start<e.\"end\" GROUP BY s.sample_name,s.read_id,s.chrom,s.start),
        votes AS (SELECT sample_name,read_id,COUNT(*) informative_region_cpgs,
          COUNT(*) FILTER(WHERE c=1 AND t=0) case_votes,COUNT(*) FILTER(WHERE t=1 AND c=0) control_votes,
          COUNT(*) FILTER(WHERE c=1 AND t=1) conflicting_cpgs FROM cpg_votes GROUP BY sample_name,read_id),
        joined AS (SELECT r.*,COALESCE(v.case_votes,0) case_votes,COALESCE(v.control_votes,0) control_votes,
          COALESCE(v.conflicting_cpgs,0) conflicting_cpgs,COALESCE(v.informative_region_cpgs,0) informative_region_cpgs
          FROM reads r LEFT JOIN votes v USING(sample_name,read_id))
        SELECT *,CASE WHEN alignment_chromosomes>1 OR conflicting_cpgs>0 OR case_votes+control_votes<%s %s THEN 'unknown'
          WHEN case_votes*1.0/(case_votes+control_votes)>=%s THEN %s
          WHEN control_votes*1.0/(case_votes+control_votes)>=%s THEN %s ELSE 'unknown' END classification
        FROM joined", groups[[i]], cpg_filter, groups[[i]], qi(evidence), i, min_votes, if (conflict == "unknown") "OR (case_votes>0 AND control_votes>0)" else "", vote_fraction, qs(case), vote_fraction, qs(control))
      .mod_append_job(con, run, unit, query)
    }
    .mod_publish(con, run)
  }
  mod_db$current_table <- output_table
  mod_db$last_result <- DBI::dbGetQuery(con, paste("SELECT classification,COUNT(*) n FROM", qi(output_table), "GROUP BY classification"))
  invisible(mod_db)
}
