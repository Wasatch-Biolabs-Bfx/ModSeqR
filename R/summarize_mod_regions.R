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
#' @param region_file BED/TSV/CSV path with columns \code{chrom}, \code{start}, \code{end}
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
#' @param batch_size Ignored. Kept for backward compatibility. The function now
#'   processes one chromosome at a time (positions and annotation), issuing a
#'   \code{CHECKPOINT} after each sample, so manual batching is unnecessary.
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
#' The function:
#' \enumerate{
#'   \item Reads \code{region_file} (CSV/TSV/BED) and normalizes columns. If \code{region_name}
#'         is absent, it is synthesized. Basic chromosome-prefix harmonization is performed when
#'         DB positions and annotation disagree on presence of a \code{"chr"} prefix.
#'   \item For each sample, iterates chromosome by chromosome: aggregates positions into a
#'         persistent staging table (not a temporary table, so DuckDB can page it to disk),
#'         then immediately joins to the annotation for that chromosome and inserts results
#'         into a recovery table. Results replace the public output only after success.
#' }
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
#'   mod_db      = "my_db.mod.db",
#'   region_file = "islands_hg38.csv",
#'   mod_code    = c("a","m + h"),
#'   join        = "right",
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
                                  input_table  = "calls",
                                  output_table = "regions",
                                  region_file,
                                  join = c("inner","left","right"),
                                  chrs = NULL,
                                  samples = NULL,             # NULL = all samples
                                  mod_code    = c("m", "h", "m + h"),
                                  unmod_code  = "-",
                                  unmod_label = "c",
                                  min_num_calls = 1,
                                  batch_size = NULL,
                                  overwrite = TRUE,
                                  use_cache = TRUE, reuse = TRUE, resume = TRUE)
{
  start_time <- Sys.time()
  join <- match.arg(join)
  min_num_calls <- .window_integer(min_num_calls,"min_num_calls")
  
  # ---- Read annotation (CSV/TSV/BED) ------------------------------------------
  ext <- tools::file_ext(region_file)
  if (tolower(ext) == "csv") {
    annotation <- readr::read_csv(
      region_file,
      col_names = FALSE, col_types = readr::cols(.default=readr::col_character()),
      show_col_types = FALSE
    )
  } else if (tolower(ext) %in% c("tsv","bed")) {
    annotation <- readr::read_tsv(
      region_file,
      col_names = FALSE, col_types = readr::cols(.default=readr::col_character()),
      show_col_types = FALSE
    )
  } else {
    stop("Invalid file type: ", ext, ". Only CSV, TSV, or BED are supported.")
  }
  
  if (ncol(annotation)<3) stop("Region annotation needs at least chrom, start and end.")
  annotation <- annotation[,seq_len(min(4,ncol(annotation))),drop=FALSE]
  names(annotation) <- c("chrom","start","end","region_name")[seq_len(ncol(annotation))]

  # If file has a header row that duplicates colnames, drop it
  if (nrow(annotation) > 0 && tolower(annotation$chrom[1]) %in% c("chr","chrom")) {
    annotation <- annotation[-1, , drop = FALSE]
  }
  
  annotation$start <- suppressWarnings(as.numeric(annotation$start))
  annotation$end <- suppressWarnings(as.numeric(annotation$end))
  if (anyNA(annotation$chrom) || any(!nzchar(annotation$chrom)) ||
      any(!is.finite(annotation$start)) || any(!is.finite(annotation$end)) ||
      any(annotation$start<0 | annotation$end<=annotation$start) ||
      any(annotation$start!=floor(annotation$start) | annotation$end!=floor(annotation$end)))
    stop("Region coordinates must be finite, nonempty 0-based half-open intervals.")
  if (!"region_name" %in% names(annotation)) annotation$region_name <- NA_character_
  unnamed <- is.na(annotation$region_name) | !nzchar(annotation$region_name)
  annotation$region_name[unnamed] <- paste(annotation$chrom[unnamed],annotation$start[unnamed],annotation$end[unnamed],sep="_")

  mod_db <- ModSeqR:::.modhelper_connectDB(mod_db)

  if (identical(input_table,"calls")) .mod_assert_sources(.get_con(mod_db))
  if (use_cache && "call_code" %in% DBI::dbListFields(.get_con(mod_db),input_table)) {
    cached <- .mod_cached_positions(mod_db,input_table,mod_code,unmod_code,unmod_label,chrs,samples)
    input_table <- cached$current_table
  }
  position_input <- !"call_code" %in% DBI::dbListFields(.get_con(mod_db),input_table)
  if (position_input && any(c("num_sites","region_name") %in% DBI::dbListFields(.get_con(mod_db),input_table)))
    stop("Region summaries require raw calls or per-position counts, not window/region input.")
  in_id  <- as.character(DBI::dbQuoteIdentifier(.get_con(mod_db), input_table))
  con <- .get_con(mod_db)
  run <- .mod_start_run(mod_db,"regions",input_table,output_table,
    list(annotation=unname(tools::md5sum(region_file)),join=join,chrs=sort(chrs),
      samples=sort(samples),mod_code=mod_code,unmod_code=unmod_code,
      unmod_label=unmod_label,min_num_calls=min_num_calls),resume,reuse,overwrite)
  if (run$reused) {
    message("Reusing regions: ",output_table)
    mod_db$current_table <- output_table
    mod_db$last_result <- DBI::dbGetQuery(con,paste("SELECT sample_name,COUNT(*) n FROM",
      .mod_qi(con,output_table),"GROUP BY sample_name ORDER BY sample_name"))
    return(invisible(mod_db))
  }
  on.exit(.mod_fail_run(con,run),add=TRUE)
  out_id <- .mod_qi(con,run$result_table)
  staging <- .mod_qi(con,paste0("_modseqr_region_positions_",run$run_id))
  on.exit(try(DBI::dbExecute(con,paste("DROP TABLE IF EXISTS",staging)),silent=TRUE),add=TRUE)

  # ---- Determine sample list ---------------------------------------------------
  samp_query <- sprintf("SELECT DISTINCT sample_name FROM %s WHERE sample_name IS NOT NULL", in_id)
  all_samps <- DBI::dbGetQuery(.get_con(mod_db), samp_query)[,1]
  if (!is.null(samples)) {
    all_samps <- intersect(all_samps, samples)
  }
  if (length(all_samps) == 0) stop("No samples found.")
  
  # ---- Build dynamic count SQL like positions/windows --------------------------
  specs   <- .parse_mod_specs(mod_code)
  cntsql  <- .build_pos_count_sql(unmod_code, unmod_label, specs)
  countsS <- cntsql$select_counts_pos
  labels  <- cntsql$labels_all
  if(anyDuplicated(labels)||any(!grepl("^[A-Za-z][A-Za-z0-9_]*$",labels))) stop("Invalid modification labels.")
  
  cat("Summarizing Regions...\n")
  
  # ---- Prepare output schema with dynamic columns ------------------------------
  count_nulls <- paste(sprintf("CAST(NULL AS BIGINT) AS %s_counts", labels), collapse = ",\n      ")
  frac_nulls  <- paste(sprintf("CAST(NULL AS DOUBLE) AS %s_frac",  labels), collapse = ",\n      ")
  schema_sql <- glue::glue("
    CREATE TABLE IF NOT EXISTS {out_id} AS
    SELECT
      CAST(NULL AS VARCHAR) AS sample_name,
      CAST(NULL AS VARCHAR) AS region_name,
      CAST(NULL AS VARCHAR) AS chrom,
      CAST(NULL AS BIGINT)  AS start,
      CAST(NULL AS BIGINT)  AS \"end\",
      CAST(NULL AS BIGINT)  AS num_sites,
      CAST(NULL AS BIGINT)  AS num_calls,
      {count_nulls},
      {frac_nulls}
    WHERE 1=0;
  ")
  DBI::dbExecute(.get_con(mod_db), schema_sql)
  
  # ---- Upload annotation to temp table -----------------------------------------
  DBI::dbExecute(.get_con(mod_db), "DROP TABLE IF EXISTS temp_annotation;")
  DBI::dbWriteTable(.get_con(mod_db), "temp_annotation", annotation, temporary = TRUE)
  on.exit(try(DBI::dbExecute(.get_con(mod_db), "DROP TABLE IF EXISTS temp_annotation"), silent = TRUE), add = TRUE)
  
  # If no chromosomes specified, use all unique chroms in the data
  if (is.null(chrs)) {
    chrs <- DBI::dbGetQuery(
      .get_con(mod_db),
      sprintf("SELECT DISTINCT chrom FROM %s ORDER BY chrom", in_id)
    )[, 1]
  }
  
  # ---- Chromosome filter clause ------------------------------------------------
  chr_clause <- .chrom_filter_sql(chrs)
  
  # ---- Harmonize 'chr' prefix if needed (simple heuristic) ---------------------
  # Check whether positions have 'chr' prefix
  has_chr_positions <- DBI::dbGetQuery(.get_con(mod_db), sprintf("
    SELECT CASE WHEN EXISTS (
      SELECT 1 FROM %s WHERE chrom LIKE 'chr%%' LIMIT 1
    ) THEN 1 ELSE 0 END AS v
  ", in_id))$v[1] == 1
  
  has_chr_annot <- any(grepl("^chr", annotation$chrom))
  
  if (has_chr_positions && !has_chr_annot) {
    # add 'chr' to annotation
    DBI::dbExecute(.get_con(mod_db), "UPDATE temp_annotation SET chrom = 'chr' || CAST(chrom AS VARCHAR);")
  } else if (!has_chr_positions && has_chr_annot) {
    # strip 'chr' from annotation
    DBI::dbExecute(.get_con(mod_db), "UPDATE temp_annotation SET chrom = REGEXP_REPLACE(chrom, '^chr', '');")
  }

  DBI::dbExecute(.get_con(mod_db), "DROP TABLE IF EXISTS temp_annotation_batched;")
  # Validate annotation was loaded
  total_regions <- DBI::dbGetQuery(.get_con(mod_db),
                                   "SELECT COUNT(*) AS n FROM temp_annotation")$n[1]
  if (!is.finite(total_regions) || total_regions == 0) {
    stop("No regions found in region_file after parsing.")
  }

  # Build dynamic SUMs and fractions at region level (computed once, reused per chr)
  sum_counts <- paste(sprintf("COALESCE(SUM(p.%s_counts), 0) AS %s_counts", labels, labels),
                      collapse = ",\n          ")
  frac_cols  <- paste(sprintf(
    "CASE WHEN COALESCE(SUM(p.num_calls),0) = 0 THEN NULL ELSE COALESCE(SUM(p.%s_counts),0) * 1.0 / COALESCE(SUM(p.num_calls),0) END AS %s_frac",
    labels, labels), collapse = ",\n          ")
  join_kw <- switch(join, inner = "JOIN", left = "LEFT JOIN", right = "RIGHT JOIN")

  # ---- Process per sample, one chromosome at a time ----------------------------
  # Persistent staging table (not TEMP) lets DuckDB page positions to disk.
  # Annotation is filtered per-chromosome in SQL, avoiding a batching loop.
  # CHECKPOINT after each sample releases memory before moving on.
  for (samp in all_samps) {
    samp_esc <- gsub("'", "''", samp)

    chrom_q <- glue::glue("\
      SELECT DISTINCT chrom
      FROM {in_id}
      WHERE sample_name = '{samp_esc}' AND start >= 0{chr_clause}
      ORDER BY chrom
    ")
    sample_chroms <- DBI::dbGetQuery(.get_con(mod_db), chrom_q)[, 1]
    if (join == "right") sample_chroms <- union(sample_chroms,
      DBI::dbGetQuery(con,paste0("SELECT DISTINCT chrom FROM temp_annotation WHERE TRUE",chr_clause))$chrom)
    if (length(sample_chroms) == 0) next

    for (chr in sample_chroms) {
      unit <- .window_signature(list(sample=samp,chrom=chr))
      if (.mod_job_done(con,run$run_id,unit)) next
      chr_esc <- gsub("'", "''", chr)

      DBI::dbWithTransaction(con, {
        if (position_input) {
          DBI::dbExecute(con,sprintf("CREATE OR REPLACE TABLE %s AS SELECT * FROM %s
            WHERE sample_name='%s' AND chrom='%s' AND start >= 0",staging,in_id,samp_esc,chr_esc))
        } else {
          DBI::dbExecute(con,sprintf("CREATE OR REPLACE TABLE %s AS
            SELECT sample_name,chrom,start,COUNT(*) num_calls,%s FROM %s
            WHERE sample_name='%s' AND chrom='%s' AND start >= 0
            GROUP BY sample_name,chrom,start",staging,countsS,in_id,samp_esc,chr_esc))
        }
        DBI::dbExecute(con,sprintf(
          "INSERT INTO %s SELECT %s AS sample_name,a.region_name,a.chrom,a.start,a.\"end\",
            COUNT(p.start) AS num_sites,COALESCE(SUM(p.num_calls),0) AS num_calls,%s,%s
           FROM %s p %s (SELECT * FROM temp_annotation WHERE chrom='%s') a
             ON p.chrom=a.chrom AND p.start >= a.start AND p.start < a.\"end\"
           WHERE a.chrom='%s'
           GROUP BY a.region_name,a.chrom,a.start,a.\"end\"
           HAVING COALESCE(SUM(p.num_calls),0) >= %s",
          out_id,.mod_qs(con,samp),sum_counts,frac_cols,staging,join_kw,chr_esc,chr_esc,
          .window_num(min_num_calls)))
        DBI::dbExecute(con,paste("DROP TABLE",staging))
        .mod_job_finish(con,run$run_id,unit)
      })
      .mod_batch_completed(run$run_id,unit)
      message("Regions: ",samp,", ",chr," complete")
    }

    DBI::dbExecute(.get_con(mod_db), "CHECKPOINT")
    message("  Sample '", samp, "' done")
  }
  
  .mod_publish(con,run)

  # ---- Finish ------------------------------------------------------------------
  message("Regions table created as ", output_table,
          " (", round(as.numeric(Sys.time() - start_time, "secs"), 1), "s).")
  
  mod_db$last_result <- dplyr::tbl(.get_con(mod_db), output_table) |>
    dplyr::count(sample_name) |>
    dplyr::collect()
  mod_db$current_table <- output_table
  mod_db <- ModSeqR:::.modhelper_cleanup(mod_db)
  invisible(mod_db)
}
