#' Summarize methylation by annotated regions
#'
#' Aggregates call-level rows from \code{input_table} (typically \code{"calls"})
#' into per-sample region summaries written to \code{output_table} (default
#' \code{"regions"}). Regions are provided via a BED/TSV/CSV file with columns
#' \code{chrom}, \code{start}, \code{end}, and optional \code{region_name}.
#' For each region the function computes:
#' number of unique positions where modification could occur (rows), total calls, per-class counts, and per-class
#' fractions.
#'
#' @section How modification codes work:
#' Pass \code{mod_code} as single codes (e.g. \code{"m"}, \code{"h"}, \code{"a"})
#' or combinations with \code{"+"} (e.g. \code{"m + h"}). Labels are created by
#' removing spaces and \code{"+"} (e.g. \code{"m + h"} → \code{"mh"}). For each
#' label the table includes \code{<label>_counts} and \code{<label>_frac}. The
#' unmodified class is defined by \code{unmod_code} (default \code{"-"}), named
#' using \code{unmod_label} (default \code{"c"} → \code{c_counts}, \code{c_frac}).
#'
#' @param mod_db Path to a \code{.mod.db} DuckDB file or a \code{"mod_db"} object.
#'   A connection is opened via internal helpers and cleaned on return.
#' @param input_table Source table containing call-level records (default \code{"calls"}).
#'   Also accepts position counts with sample_name, chrom, start, num_calls and
#'   the selected modification count columns. Overlapping windows are not position inputs.
#' @param output_table Destination table name (default \code{"regions"}).
#' @param region_file Database annotation table name or BED/TSV/CSV/Parquet path with columns \code{chrom}, \code{start}, \code{end}
#'   and optional \code{region_name}. If missing, \code{region_name} is synthesized as
#'   \code{"chrom_start_end"}.
#' @param join Join type between positions and regions: one of \code{"inner"}, \code{"left"},
#'   or \code{"right"} (default \code{"inner"}).
#' @param chrs Optional character vector of chromosome filters. If \code{NULL} (default),
#'   all chromosomes present in the data are used.
#' @param samples Optional character vector of \code{sample_name}s to include. If \code{NULL},
#'   all samples present in \code{input_table} are processed.
#' @param mod_code Character vector of modification specs to count (single codes or
#'   \code{"code1 + code2"} combinations). Default \code{c("m","h","m + h")}.
#' @param unmod_code Call code representing unmodified (default \code{"-"}).
#' @param unmod_label Label used to name unmodified columns (default \code{"c"}).
#' @param min_num_calls Minimum total calls required at the \emph{region} level to be written
#'   (default \code{1}). Regions below this threshold are skipped.
#' @param batch_size Genomic span of annotation-start blocks; NULL uses configure_mod_resources(). Long annotations may span additional bases.
#' @param overwrite Permit atomic replacement of an existing output after success.
#'   Previous data are retained under a versioned name. FALSE rejects replacement.
#'
#' @param reuse Reuse a matching completed region summary after validation.
#' @param resume Resume committed sample/chromosome partitions after interruption.
#' @param use_cache Reuse validated per-position counts for raw inputs, default TRUE.
#' @section Recovery and reuse:
#' Matching completed summaries are reused after input/output validation.
#' Each sample/chromosome partition commits its rows and completion marker together.
#' Repeat the same call after interruption to resume. Changed input or parameters
#' require a new output name or resume=FALSE. See \code{\link{get_mod_run_status}}.
#' @details
#' Annotations are read in SQL and normalized to half-open intervals. Exact duplicate
#' regions are removed. Basic chromosome-prefix harmonization is preserved.
#' Each sample and annotation-start block commits independently. Position caches are
#' reused across windows and annotations, including unchanged samples after cohort additions.
#' Counts are recomputed from inside-region positions, never summed from overlapping windows.
#'
#' @return (Invisibly) a \code{"mod_db"} object pointing to the same DB file with
#'   \code{current_table} set to \code{output_table}. The created table has columns:
#'   \itemize{
#'     \item \code{sample_name}, \code{region_name}, \code{chrom}, \code{start}, \code{end},
#'           \code{num_sites}, \code{num_calls},
#'     \item for each label in \code{c(unmod_label, parsed(mod_code))}:
#'           \code{<label>_counts}, \code{<label>_frac}.
#'   }
#'   \code{last_result} is set to a tibble with columns \code{sample_name} and \code{n}
#'   (row count per sample in the output table).
#'
#' @examples
#' \dontrun{
#' # Default m/h summary by regions
#' summarize_mod_regions(
#'   mod_db      = "my_db.mod.db",
#'   region_file = "islands_hg38.bed"
#' )
#'
#' # Novel 'a' code and m+h combination, annotation-preserving right join
#' summarize_mod_regions(
#'   mod_db = "my_db.mod.db",
#'   region_file = "islands_hg38.csv",
#'   mod_code = c("a", "m + h"),
#'   join = "right",
#'   min_num_calls = 10
#' )
#' }
#'
#' @seealso
#' \code{\link{make_mod_db}},
#' \code{\link{summarize_mod_positions}},
#' \code{\link{summarize_mod_windows}},
#' \code{\link{calc_mod_diff}}
#'
#' @importFrom DBI dbExecute dbExistsTable dbGetQuery dbWriteTable dbQuoteIdentifier dbRemoveTable
#' @importFrom glue glue
#' @importFrom readr read_csv read_tsv
#' @importFrom tools file_ext
#' @section Coordinates:
#' An anchored position contributes when annotation start <= position start
#' and position start < annotation end (0-based half-open intervals).
#' Position zero is included.
#'
#' @export

summarize_mod_regions <- function(mod_db,
                                  input_table = "calls",
                                  output_table = "regions",
                                  region_file,
                                  join = c("inner", "left", "right"),
                                  chrs = NULL,
                                  samples = NULL, # NULL = all samples
                                  mod_code = c("m", "h", "m + h"),
                                  unmod_code = "-",
                                  unmod_label = "c",
                                  min_num_calls = 1,
                                  batch_size = NULL,
                                  overwrite = TRUE,
                                  use_cache = TRUE, reuse = TRUE, resume = TRUE) {
  mod_db <- .modhelper_connectDB(mod_db)
  con <- .get_con(mod_db)
  qi <- function(x) .mod_qi(con, x)
  qs <- function(x) .mod_qs(con, x)
  join <- match.arg(join)
  min_num_calls <- .window_integer(min_num_calls, "min_num_calls")
  block_bp <- .window_integer(batch_size %||% .mod_block_bp(), "batch_size")
  original_input <- input_table
  annotation <- .mod_annotation(mod_db, region_file)
  if (use_cache && "call_code" %in% DBI::dbListFields(con, input_table)) {
    cached <- .mod_cached_positions(mod_db, input_table, mod_code, unmod_code, unmod_label, chrs, samples)
    input_table <- cached$current_table
  }
  fields <- DBI::dbListFields(con, input_table)
  position_input <- !"call_code" %in% fields
  if (position_input && any(c("num_sites", "region_name") %in% fields)) stop("Region summaries need raw calls or unique positions, not windows/regions.")
  cnt <- .build_pos_count_sql(unmod_code, unmod_label, .parse_mod_specs(mod_code))
  labels <- cnt$labels_all
  if (anyDuplicated(labels) || any(!grepl("^[A-Za-z][A-Za-z0-9_]*$", labels))) stop("Invalid modification labels.")
  if (position_input) .modhelper_check_cols(con, input_table, c("num_calls", paste0(labels, "_counts")))
  signature <- .window_signature(list(.mod_input_signature(con, input_table), .mod_input_signature(con, annotation)))
  run <- .mod_start_run(mod_db, "regions", original_input, output_table, list(annotation = annotation, join = join, chrs = sort(chrs), samples = sort(samples), mod_code = mod_code, unmod_code = unmod_code, unmod_label = unmod_label, min_num_calls = min_num_calls, block_bp = block_bp), resume, reuse, overwrite, signature = signature)
  if (run$reused) {
    return(.mod_result(mod_db, output_table))
  }
  on.exit(.mod_fail_run(con, run), add = TRUE)
  .mod_register_dependencies(con, run$run_id, c(original_input, input_table, annotation))
  af <- DBI::dbListFields(con, annotation)
  region_name <- if ("region_name" %in% af) "COALESCE(NULLIF(region_name::VARCHAR,''),chrom||'_'||start||'_'||\"end\")" else "chrom||'_'||start||'_'||\"end\""
  # Keep the established prefix harmonization, without collecting annotations.
  has_src <- DBI::dbGetQuery(con, paste("SELECT COUNT(*) FILTER(WHERE chrom::VARCHAR LIKE 'chr%')>0 v FROM", qi(input_table)))$v
  has_ann <- DBI::dbGetQuery(con, paste("SELECT COUNT(*) FILTER(WHERE chrom::VARCHAR LIKE 'chr%')>0 v FROM", qi(annotation)))$v
  chrom_expr <- if (has_src && !has_ann) "'chr'||chrom" else if (!has_src && has_ann) "regexp_replace(chrom,'^chr','')" else "chrom"
  ann <- paste0("SELECT DISTINCT ", chrom_expr, '::VARCHAR chrom,start::BIGINT AS start,"end"::BIGINT "end",', region_name, " region_name FROM ", qi(annotation))
  parts <- DBI::dbGetQuery(con, paste0("SELECT DISTINCT chrom,FLOOR(start/", block_bp, ") block FROM (", ann, ") a ORDER BY 1,2"))
  if (!is.null(chrs)) parts <- parts[parts$chrom %in% chrs, , drop = FALSE]
  all_samples <- DBI::dbGetQuery(con, paste("SELECT DISTINCT sample_name FROM", qi(input_table), "WHERE sample_name IS NOT NULL ORDER BY sample_name"))$sample_name
  if (!is.null(samples)) all_samples <- intersect(all_samples, samples)
  if (!length(all_samples)) stop("No samples found.")
  counts <- paste0("SUM(p.", qi(paste0(labels, "_counts")), ")::BIGINT AS ", qi(paste0(labels, "_counts")))
  fractions <- paste0("SUM(p.", qi(paste0(labels, "_counts")), ")*1.0/NULLIF(SUM(p.num_calls),0) AS ", qi(paste0(labels, "_frac")))
  for (sample in all_samples) {
    for (i in seq_len(nrow(parts))) {
      unit <- .window_signature(list(sample, as.list(parts[i, ])))
      if (.mod_job_done(con, run$run_id, unit)) next
      a <- paste0("SELECT * FROM (", ann, ") a WHERE chrom=", qs(parts$chrom[i]), " AND start>=", .window_num(parts$block[i] * block_bp), " AND start<", .window_num((parts$block[i] + 1) * block_bp))
      bounds <- DBI::dbGetQuery(con, paste0('SELECT MIN(start) lo,MAX("end") hi FROM (', a, ") a"))
      source <- paste0("SELECT * FROM ", qi(input_table), " WHERE sample_name=", qs(sample), " AND chrom=", qs(parts$chrom[i]), " AND start>=", .window_num(bounds$lo), " AND start<", .window_num(bounds$hi))
      p <- if (position_input) source else paste0("SELECT chrom,start,COUNT(*) num_calls,", cnt$select_counts_pos, " FROM (", source, ") s GROUP BY chrom,start")
      query <- paste0("SELECT ", qs(sample), ' sample_name,a.region_name,a.chrom,a.start,a."end",COUNT(DISTINCT p.start)::BIGINT num_sites,COALESCE(SUM(p.num_calls),0)::BIGINT num_calls,', paste(c(counts, fractions), collapse = ","), " FROM (", a, ") a ", if (join == "right") "LEFT JOIN" else "JOIN", " (", p, ') p ON p.chrom=a.chrom AND p.start>=a.start AND p.start<a."end" GROUP BY a.region_name,a.chrom,a.start,a."end" HAVING COALESCE(SUM(p.num_calls),0)>=', min_num_calls)
      .mod_resource_guard()
      .mod_append_job(con, run, unit, query)
      message("Regions: ", sample, ", ", parts$chrom[i], ", ", i, "/", nrow(parts), " annotation blocks")
    }
  }
  if (!DBI::dbExistsTable(con, run$result_table)) stop("No annotation blocks matched the requested chromosomes.")
  .mod_publish(con, run)
  .mod_result(mod_db, output_table)
}
