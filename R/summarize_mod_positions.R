#' Summarize per-position methylation calls into a DuckDB table
#'
#' Aggregates row-level mod calls (from \code{input_table}, typically \code{"calls"})
#' into a per-sample, per-genomic-position table (\code{output_table}, default \code{"positions"}).
#' Counts and fractions are created for the unmodified class and for any set of
#' user-defined modification codes and/or combinations (e.g., \code{"m"}, \code{"h"},
#' \code{"m + h"}, \code{"a"}).
#'
#' @section How modification codes work:
#' Pass \code{mod_code} as character values (single codes) or \code{"code1 + code2"} to
#' build combinations. Column labels are derived by removing spaces and \code{"+"}. For example:
#' \itemize{
#'   \item \code{mod_code = c("m", "h", "m + h")} produces columns \code{m_counts}, \code{h_counts}, \code{mh_counts}
#'   \item \code{mod_code = "a"} produces \code{a_counts}
#' }
#' The unmodified class is controlled by \code{unmod_code} (e.g., \code{"-"}), with a column
#' name prefix set by \code{unmod_label} (default \code{"c"} for \code{c_counts}, \code{c_frac}).
#'
#' @param mod_db A path to a \code{.mod.db} DuckDB file or a \code{"mod_db"} object; a connection
#'   is opened via internal helpers and closed on return.
#' @param input_table Name of the source table containing call-level records (default \code{"calls"}).
#'   Must include at least: \code{sample_name}, \code{chrom}, \code{start}, \code{call_code}.
#' @param output_table Name of the destination positions table to create (default \code{"positions"}).
#' @param chrs Optional character vector of chromosome filters. If \code{NULL} (default),
#'   all chromosomes present in the data are used.
#' @param samples Optional character vector of \code{sample_name}s to include. If \code{NULL},
#'   all samples present in \code{input_table} are processed.
#' @param mod_code Character vector of modification specifications to count. Each entry is either
#'   a single code (e.g., \code{"m"}, \code{"h"}, \code{"a"}) or a \code{"code1 + code2"} combination.
#'   Default: \code{c("m","h","m + h")}.
#' @param unmod_code The call code representing unmodified calls (default \code{"-"}).
#' @param unmod_label Label used to name unmodified columns (default \code{"c"} yielding
#'   \code{c_counts} and \code{c_frac}).
#' @param min_num_calls Minimum total calls required at a position to be written (default \code{1}).
#' @param batch_size Genomic bases per preparation/checkpoint block; NULL uses configure_mod_resources().
#' @param overwrite Permit atomic replacement of an existing output after success.
#'   Previous data are retained under a versioned name. FALSE rejects replacement.
#'
#' @param reuse Reuse a completed matching summary after validating its input and output.
#' @param resume Resume committed sample/chromosome partitions after interruption.
#' @section Recovery and reuse:
#' Matching completed summaries are reused after input/output validation.
#' Each sample/chromosome partition commits its rows and completion marker together.
#' Repeat the same call after interruption to resume. Changed input or parameters
#' require a new output name or resume=FALSE. See \code{\link{get_mod_run_status}}.
#' @details
#' The function:
#' \enumerate{
#'   \item Determines the list of samples to process (all by default, or the intersection with \code{samples}).
#'   \item For each sample, iterates chromosome by chromosome and inserts directly
#'         into a persistent recovery table using a CTE that aggregates per position
#'         (\code{num_calls}, \code{<label>_counts}, \code{<label>_frac}).
#'         Rows and completion markers commit together to the local database/WAL;
#'         DuckDB checkpoints automatically by WAL size. Unfinished blocks restart.
#'   \item Pre-creates the \code{output_table} schema with the appropriate dynamic columns.
#'         \code{end} is set to \code{start + 1}.
#' }
#' Positions with \code{num_calls < min_num_calls} are skipped. Chromosome filtering is done in SQL.
#'
#' @return (Invisibly) a \code{"mod_db"} object pointing to the same DB file with
#'   \code{current_table} set to \code{output_table}. The created table has columns:
#'   \itemize{
#'     \item \code{sample_name}, \code{chrom}, \code{start}, \code{end},
#'           \code{num_calls},
#'     \item for each label in \code{c(unmod_label, parsed(mod_code))}: \code{<label>_counts}, \code{<label>_frac}.
#'   }
#'   \code{last_result} is set to a tibble with columns \code{sample_name} and \code{n}
#'   (row count per sample in the output table).
#'
#' @examples
#' \dontrun{
#' # From a calls table, build per-position summaries for default m/h classes:
#' summarize_mod_positions(
#'   mod_db       = "my_db.mod.db",
#'   input_table  = "calls",
#'   output_table = "positions"
#' )
#'
#' # Restrict to specific samples and chromosomes, require at least 5 calls:
#' summarize_mod_positions(
#'   mod_db = "my_db.mod.db",
#'   samples = c("Cortical_Neurons", "Astrocytes"),
#'   chrs = c("chr1", "chrX"),
#'   min_num_calls = 5
#' )
#'
#' # Count a novel code "a" and an m+h combination; rename unmodified to 'u':
#' summarize_mod_positions(
#'   mod_db       = "my_db.mod.db",
#'   mod_code     = c("a", "m + h"),
#'   unmod_code   = "-",
#'   unmod_label  = "u"
#' )
#'
#' # Recompute positions while retaining the previous version:
#' summarize_mod_positions(
#'   mod_db = "my_db.mod.db",
#'   overwrite = TRUE, reuse = FALSE
#' )
#' }
#'
#' @seealso
#' \code{\link{make_mod_db}}, \code{\link{summarize_mod_regions}},
#' \code{\link{summarize_mod_windows}}, \code{\link{calc_mod_diff}}
#'
#' @importFrom DBI dbExecute dbExistsTable dbGetQuery dbQuoteIdentifier dbRemoveTable
#' @importFrom glue glue
#'
#' @section Coordinates:
#' Positions are anchored bases with 0-based half-open intervals [start, start+1).
#' Position zero is included. Rebuild legacy position tables from calls to recover
#' previously omitted observations.
#'
#' @export

summarize_mod_positions <- function(
  mod_db, input_table = "calls", output_table = "positions",
  chrs = NULL, samples = NULL, mod_code = c("m", "h", "m + h"), unmod_code = "-",
  unmod_label = "c", min_num_calls = 1, batch_size = NULL, overwrite = TRUE,
  reuse = TRUE, resume = TRUE
) {
  mod_db <- .modhelper_connectDB(mod_db)
  con <- .get_con(mod_db)
  .modhelper_check_cols(con, input_table, c("sample_name", "chrom", "start", "call_code"))
  for (nm in c("chrs", "samples")) {
    x <- get(nm)
    if (!is.null(x) && (!is.character(x) || !length(x) || anyNA(x) || any(!nzchar(x)))) {
      stop(nm, " must be NULL or a nonempty character vector.")
    }
  }
  block_bp <- .window_integer(batch_size %||% .mod_block_bp(), "batch_size")
  min_num_calls <- .window_integer(min_num_calls, "min_num_calls")
  cnt <- .build_pos_count_sql(unmod_code, unmod_label, .parse_mod_specs(mod_code))
  labels <- cnt$labels_all
  if (anyDuplicated(labels) || any(!grepl("^[A-Za-z][A-Za-z0-9_]*$", labels))) stop("Invalid modification labels.")
  run <- .mod_start_run(
    mod_db, "positions", input_table, output_table,
    list(
      chrs = sort(chrs), samples = sort(samples), mod_code = mod_code, unmod_code = unmod_code,
      unmod_label = unmod_label, min_num_calls = min_num_calls, block_bp = block_bp
    ), resume, reuse, overwrite,
    signature = .mod_scoped_signature(con, input_table, samples)
  )
  if (run$reused) {
    message("Reusing positions: ", output_table)
  } else {
    on.exit(.mod_fail_run(con, run), add = TRUE)
    qi <- function(x) .mod_qi(con, x)
    qs <- function(x) .mod_qs(con, x)
    where <- "start >= 0 AND sample_name IS NOT NULL AND chrom IS NOT NULL"
    if (!is.null(samples)) where <- paste0(where, " AND sample_name IN (", paste(qs(samples), collapse = ","), ")")
    if (!is.null(chrs)) where <- paste0(where, " AND chrom IN (", paste(qs(chrs), collapse = ","), ")")
    src <- paste("SELECT * FROM", qi(input_table), "WHERE", where)
    sample_queries <- .mod_sample_source_queries(con, input_table)
    parts <- DBI::dbGetQuery(con, paste0("SELECT DISTINCT sample_name::VARCHAR sample_name, chrom::VARCHAR chrom, FLOOR(start/", .window_num(block_bp), ") AS block FROM (", src, ") s ORDER BY 1,2,3"))
    fields <- paste(paste0(qi(paste0(labels, "_counts")), " BIGINT, ", qi(paste0(labels, "_frac")), " DOUBLE"), collapse = ",")
    DBI::dbExecute(con, paste0(
      "CREATE TABLE IF NOT EXISTS ", qi(run$result_table),
      " (sample_name VARCHAR,chrom VARCHAR,start BIGINT,\"end\" BIGINT,num_calls BIGINT,", fields, ")"
    ))
    counts <- paste(qi(paste0(labels, "_counts")), collapse = ",")
    # Explicit column names keep the schema independent of count/fraction ordering.
    outcols <- paste(qi(c("sample_name", "chrom", "start", "end", "num_calls", paste0(labels, "_counts"), paste0(labels, "_frac"))), collapse = ",")
    fractions <- paste(paste0(qi(paste0(labels, "_counts")), "*1.0/num_calls"), collapse = ",")
    for (i in seq_len(nrow(parts))) {
      unit <- .window_signature(as.list(parts[i, ]))
      if (.mod_job_done(con, run$run_id, unit)) next
      message("Positions: ", parts$sample_name[i], ", ", parts$chrom[i], " (", i, "/", nrow(parts), ")")
      .mod_resource_guard()
      sample_src <- if (is.null(sample_queries)) src else
        paste("SELECT * FROM (", sample_queries[[parts$sample_name[i]]], ") s WHERE", where)
      DBI::dbWithTransaction(con, {
        DBI::dbExecute(con, sprintf(
          "INSERT INTO %s (%s) WITH agg AS (
          SELECT sample_name,chrom,start,COUNT(*) num_calls,%s FROM (%s) s
          WHERE sample_name=%s AND chrom=%s AND start >= %s AND start < %s GROUP BY sample_name,chrom,start HAVING COUNT(*) >= %s)
          SELECT sample_name,chrom,start,start+1,num_calls,%s,%s FROM agg ORDER BY start",
          qi(run$result_table), outcols, cnt$select_counts_pos, sample_src, qs(parts$sample_name[i]), qs(parts$chrom[i]),
          .window_num(parts$block[i] * block_bp), .window_num((parts$block[i] + 1) * block_bp),
          .window_num(min_num_calls), counts, fractions
        ))
        .mod_job_finish(con, run$run_id, unit)
      })
      .mod_batch_completed(run$run_id, unit)
      # COMMIT already persists the batch and its marker in the database WAL.
      # Let DuckDB checkpoint by WAL size instead of forcing a file rewrite
      # after every small partition. The WAL lives beside the database.
    }
    .mod_publish(con, run)
  }
  mod_db$current_table <- output_table
  mod_db$last_result <- DBI::dbGetQuery(con, paste("SELECT sample_name,COUNT(*) n FROM", .mod_qi(con, output_table), "GROUP BY sample_name ORDER BY sample_name"))
  invisible(mod_db)
}

# Source manifests let unchanged samples retain their summaries after cohort additions.
.mod_scoped_signature <- function(con, input_table, samples = NULL) {
  if (identical(input_table, "calls") && !is.null(samples) && DBI::dbExistsTable(con, "_modseqr_sources") && .mod_canonical_sources(con)) {
    .mod_assert_sources(con)
    return(.window_signature(list(DBI::dbGetQuery(con, paste0("SELECT sample_name,checksum FROM _modseqr_sources WHERE sample_name IN (", paste(.mod_qs(con, samples), collapse = ","), ") ORDER BY sample_name,checksum")), DBI::dbReadTable(con, "_modseqr_source_settings")[c("storage", "projection", "filter_sql")])))
  }
  .mod_input_signature(con, input_table)
}
.mod_cached_positions <- function(mod_db, input_table, mod_code, unmod_code, unmod_label, chrs = NULL, samples = NULL) {
  con <- .get_con(mod_db)
  if (is.null(samples)) samples <- DBI::dbGetQuery(con, paste("SELECT DISTINCT sample_name FROM", .mod_qi(con, input_table), "WHERE sample_name IS NOT NULL ORDER BY sample_name"))$sample_name
  if (!length(samples)) stop("No samples to summarize.")
  tables <- vapply(samples, function(sample) {
    key <- .mod_key(con, list(input_table, .mod_scoped_signature(con, input_table, sample), mod_code, unmod_code, unmod_label, sort(chrs), sample))
    name <- paste0("cache_positions_", key)
    summarize_mod_positions(mod_db, input_table = input_table, output_table = name, chrs = chrs, samples = sample, mod_code = mod_code, unmod_code = unmod_code, unmod_label = unmod_label, reuse = TRUE)
    name
  }, character(1))
  name <- paste0("cache_position_union_", .mod_key(con, sort(tables)))
  DBI::dbExecute(con, paste("CREATE OR REPLACE VIEW", .mod_qi(con, name), "AS", paste(paste("SELECT * FROM", .mod_qi(con, tables)), collapse = " UNION ALL ")))
  DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS _modseqr_cache_views (view_name VARCHAR,input_table VARCHAR,PRIMARY KEY(view_name,input_table))")
  for (t in tables) DBI::dbExecute(con, paste0("INSERT INTO _modseqr_cache_views VALUES (", .mod_qs(con, name), ",", .mod_qs(con, t), ") ON CONFLICT DO NOTHING"))
  mod_db$current_table <- name
  invisible(mod_db)
}
