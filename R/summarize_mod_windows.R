#' Summarize modification calls in bounded, restartable windows
#'
#' Computes window counts using cumulative position counts and endpoint lookups.
#' No position-by-offset cross product or locus data frame is created in R.
#'
#' @param mod_db A mod_db object from make_mod_db() or connect_mod_db().
#' @param input_table Raw calls, or a position-count table with num_calls and the
#'   requested count columns. Position inputs are anchored at start.
#' @param output_table Name of the completed window table.
#' @param window_size Positive integer window width, default 1000 bases.
#' @param step_size Positive integer distance between window starts, default 10.
#' @param chrs Optional chromosome names; NULL selects all chromosomes.
#' @param samples Optional sample names; NULL selects all samples.
#' @param mod_code Modification codes or combinations, e.g. c("m", "h", "m + h").
#' @param unmod_code Unmodified call code, default "-".
#' @param unmod_label Output label for unmodified counts, default "c".
#' @param min_num_calls Minimum calls per emitted window, at least one.
#' @param batch_size Maximum windows per SQL batch. NULL plans each partition
#'   from engine memory, count-column width and peak local input density.
#'   Also capped by the configured genomic span divided by step_size.
#'   This controls window output size, not the raw input or the DuckDB memory cap.
#' @param overwrite Allow replacement of an existing output. Its previous contents
#'   are retained under a version name recorded by get_mod_window_status().
#' @param resume Resume an unfinished matching run, default TRUE. Parameters and
#'   an input content fingerprint must match. FALSE starts a new run and retains
#'   the old run's intermediate data for inspection.
#' @param progress Display progress; interactive sessions show a progress bar,
#'   non-interactive sessions report partitions and periodic batch progress.
#'
#' @param reuse Reuse a matching completed window summary after validating input
#'   and output contents. Default TRUE; reuse=FALSE forces recomputation.
#' @param use_cache Reuse a validated position-count cache for raw input, default TRUE.
#' @details
#' Windows use a zero-origin grid and 0-based half-open coordinates:
#' [k * step_size, k * step_size + window_size). Only windows containing calls
#' are considered. Empty genomic gaps are skipped. Width need not be divisible
#' by step, and step may exceed width. Calls at position zero are retained.
#' Window ends are not clipped because contig lengths are not required.
#'
#' These coordinates correct the legacy offset implementation. Existing tables
#' are not relabeled or automatically migrated. Recompute summaries from calls
#' to adopt the new coordinates; legacy position tables may have lost position
#' zero and must first be rebuilt from calls.
#'
#' Persistent per-sample/chromosome prefix tables and batch checkpoints live in
#' the database, independently of disposable scratch. Building each prefix is
#' a SQL aggregation/sort that can spill under the connection memory limit; it
#' is subdivided into local prefix preparations covering each output block plus its window width.
#' For cohorts with at least 32 samples and one million input rows, a reusable
#' sample-partitioned Parquet layout stores only the needed input columns beside
#' the database. This avoids repeated cohort scans for long shared-prefix sample
#' names. Writer groups are bounded by engine memory; completed file chunks are
#' reused after size/mtime validation and travel with packed projects.
#' No raw cohort data enters R. An initial fingerprint scan detects changed
#' inputs on restart. Completed output is published by a transactional rename.
#'
#' @return Invisibly, mod_db with current_table and per-sample output row counts
#'   in last_result. Use get_mod_window_status() to inspect recovery/version state.
#' @export
summarize_mod_windows <- function(mod_db, input_table = "calls", output_table = "windows",
                                  window_size = 1000, step_size = 10, chrs = NULL,
                                  samples = NULL, mod_code = c("m", "h", "m + h"),
                                  unmod_code = "-", unmod_label = "c", min_num_calls = 1,
                                  batch_size = NULL, overwrite = TRUE, resume = TRUE,
                                  progress = TRUE, use_cache = TRUE, reuse = TRUE) {
  mod_db <- .modhelper_connectDB(mod_db)
  con <- .get_con(mod_db)
  qi <- function(x) as.character(DBI::dbQuoteIdentifier(con, x))
  qs <- function(x) as.character(DBI::dbQuoteString(con, as.character(x)))
  for (nm in c("input_table", "output_table")) {
    x <- get(nm)
    if (!is.character(x) || length(x) != 1L || is.na(x) || !nzchar(x) ||
      startsWith(x, "_modseqr_")) {
      stop(nm, " must be a non-reserved table name.")
    }
  }
  if (input_table == output_table) stop("input_table and output_table must differ.")
  for (nm in c("overwrite", "resume", "progress", "use_cache", "reuse")) {
    x <- get(nm)
    if (!is.logical(x) || length(x) != 1L || is.na(x)) stop(nm, " must be TRUE or FALSE.")
  }
  window_size <- .window_integer(window_size, "window_size")
  step_size <- .window_integer(step_size, "step_size")
  min_num_calls <- .window_integer(min_num_calls, "min_num_calls")
  if (!is.null(batch_size)) batch_size <- min(.window_integer(batch_size, "batch_size", 1000000), max(1, floor(.mod_block_bp() / step_size)))
  for (nm in c("chrs", "samples")) {
    x <- get(nm)
    if (!is.null(x) && (!is.character(x) || !length(x) || anyNA(x) || any(!nzchar(x)))) {
      stop(nm, " must be NULL or a nonempty character vector.")
    }
  }
  .modhelper_check_cols(con, input_table, c("sample_name", "chrom", "start"))
  specs <- .parse_mod_specs(mod_code)
  cnt <- .build_pos_count_sql(unmod_code, unmod_label, specs)
  labels <- cnt$labels_all
  if (anyDuplicated(labels) || any(!grepl("^[A-Za-z][A-Za-z0-9_]*$", labels))) {
    stop("Modification labels must be unique SQL-safe names beginning with a letter.")
  }
  if (identical(input_table, "calls")) .mod_assert_sources(con)
  fields <- DBI::dbListFields(con, input_table)
  if (use_cache && "call_code" %in% fields) {
    cached <- .mod_cached_positions(mod_db, input_table, mod_code, unmod_code, unmod_label, chrs, samples)
    input_table <- cached$current_table
    fields <- DBI::dbListFields(con, input_table)
  }
  raw <- "call_code" %in% fields
  count_cols <- paste0(labels, "_counts")
  if (!raw) {
    .modhelper_check_cols(con, input_table, c("num_calls", count_cols))
    if (any(c("num_sites", "region_name") %in% fields)) {
      stop("Expected raw calls or position counts, not windows or regions.")
    }
  }
  where <- "start >= 0 AND sample_name IS NOT NULL AND chrom IS NOT NULL"
  if (!is.null(chrs)) where <- paste(where, "AND chrom IN (", paste(qs(chrs), collapse = ","), ")")
  if (!is.null(samples)) where <- paste(where, "AND sample_name IN (", paste(qs(samples), collapse = ","), ")")
  src <- sprintf("SELECT * FROM %s WHERE %s", qi(input_table), where)
  if (progress) message("Checking window inputs and recovery state...")
  hash_cols <- c("sample_name", "chrom", "start", if (raw) "call_code" else c("num_calls", count_cols))
  h <- paste0("hash(", paste(qi(hash_cols), collapse = ","), ")")
  fingerprint <- DBI::dbGetQuery(con, sprintf(
    "SELECT COUNT(*)::VARCHAR AS n, BIT_XOR(%s)::VARCHAR AS xor_hash,
       SUM(%s::HUGEINT)::VARCHAR AS sum_hash,
       COUNT(*) FILTER (WHERE start != FLOOR(start) OR start > 9007199254740991 - %s) AS bad
     FROM (%s) s", h, h, .window_num(window_size), src
  ))
  if (fingerprint$bad > 0) stop("Positions must be integer coordinates within the exact numeric range.")
  input_rows <- as.numeric(fingerprint$n)
  fingerprint$bad <- NULL
  fingerprint <- .window_signature(fingerprint)
  signature <- .window_signature(list(
    version = 2L, input_table, window_size, step_size,
    sort(unique(chrs)), sort(unique(samples)), mod_code, unmod_code, unmod_label,
    min_num_calls, batch_size, raw, fields
  ))
  .window_init_catalog(con)
  pending <- DBI::dbGetQuery(con, paste0(
    "SELECT * FROM _modseqr_window_runs WHERE output_table = ",
    qs(output_table), " AND status IN ('running', 'failed') ORDER BY created_at DESC LIMIT 1"
  ))
  complete <- DBI::dbGetQuery(con, paste0(
    "SELECT * FROM _modseqr_window_runs WHERE output_table=",
    qs(output_table), " AND status='complete' ORDER BY created_at DESC LIMIT 1"
  ))
  if (reuse && !(resume && nrow(pending)) && nrow(complete) &&
    complete$parameters == signature && complete$fingerprint == fingerprint &&
    !is.na(complete$result_signature) && DBI::dbExistsTable(con, output_table) &&
    complete$result_signature == .mod_input_signature(con, output_table)) {
    if (progress) message("Reusing windows: ", output_table)
    mod_db$current_table <- output_table
    mod_db$last_result <- DBI::dbGetQuery(con, sprintf("SELECT sample_name,COUNT(*) n FROM %s GROUP BY sample_name ORDER BY sample_name", qi(output_table)))
    return(invisible(mod_db))
  }
  if (DBI::dbExistsTable(con, output_table) && !overwrite) {
    stop("Output table exists. Choose another name or set overwrite = TRUE.")
  }
  if (resume && nrow(pending)) {
    if (pending$parameters != signature || pending$fingerprint != fingerprint) {
      stop("Cannot resume: window parameters or input contents changed. Use a new output name or resume = FALSE.")
    }
    run <- pending
  } else {
    id <- basename(tempfile("w"))
    run <- data.frame(
      run_id = id, input_table = input_table, output_table = output_table,
      parameters = signature, fingerprint = fingerprint, status = "running",
      stage_schema = paste0("_modseqr_", id), result_table = paste0("_modseqr_windows_", id),
      previous_table = NA_character_, error = NA_character_, stringsAsFactors = FALSE
    )
    DBI::dbWithTransaction(con, {
      if (nrow(pending)) DBI::dbExecute(con, paste0("UPDATE _modseqr_window_runs SET status = 'abandoned' WHERE run_id = ", qs(pending$run_id)))
      DBI::dbExecute(con, paste("CREATE SCHEMA", qi(run$stage_schema)))
      DBI::dbWriteTable(con, "_modseqr_window_runs", run, append = TRUE)
      counts_schema <- paste(paste0(qi(c("num_sites", "num_calls", count_cols)), " BIGINT"), collapse = ", ")
      frac_schema <- paste(paste0(qi(paste0(labels, "_frac")), " DOUBLE"), collapse = ", ")
      DBI::dbExecute(con, sprintf(
        "CREATE TABLE %s (sample_name VARCHAR, chrom VARCHAR, start BIGINT, \"end\" BIGINT, %s, %s)",
        qi(run$result_table), counts_schema, frac_schema
      ))
      DBI::dbExecute(con, sprintf("CREATE TABLE %s.partitions AS SELECT
        ROW_NUMBER() OVER (ORDER BY sample_name, chrom) AS id, sample_name, chrom,
        FALSE AS prepared, FALSE AS done FROM (%s) s GROUP BY sample_name, chrom", qi(run$stage_schema), src))
    })
  }
  stage <- qi(run$stage_schema)
  rid <- qs(run$run_id)
  DBI::dbExecute(con, paste0("UPDATE _modseqr_window_runs SET status = 'running', error = NULL WHERE run_id = ", rid))
  success <- FALSE
  on.exit(if (!success) {
    try(DBI::dbExecute(con, paste0(
      "UPDATE _modseqr_window_runs SET status = 'failed' WHERE run_id = ", rid
    )), silent = TRUE)
  }, add = TRUE)
  metrics <- c("num_sites", "num_calls", count_cols)
  width <- .window_num(window_size)
  step <- .window_num(step_size)
  total_parts <- DBI::dbGetQuery(con, paste0("SELECT COUNT(*) AS n FROM ", stage, ".partitions"))$n
  layout_sources <- NULL
  layout_samples <- DBI::dbGetQuery(con, paste0("SELECT DISTINCT sample_name::VARCHAR sample_name FROM ", stage, ".partitions ORDER BY sample_name"))$sample_name
  if (length(layout_samples) >= 32 && input_rows >= 1e6) {
    layout_sources <- .mod_window_layout(mod_db, input_table, src, fingerprint, hash_cols, layout_samples)
  }
  started <- Sys.time()
  tryCatch(
    {
      repeat {
        part <- DBI::dbGetQuery(con, paste0("SELECT * FROM ", stage, ".partitions WHERE NOT done ORDER BY id LIMIT 1"))
        if (!nrow(part)) break
        if (progress) message("Sample ", part$sample_name, ", ", part$chrom, " (", part$id, "/", total_parts, ")")
        if (!part$prepared) {
          part_src <- if (is.null(layout_sources)) src else layout_sources[[part$sample_name]]
          .window_prepare_partition(con, stage, part_src, part, raw, cnt, width, step, batch_size)
        }
        if (!is.null(layout_sources)) DBI::dbExecute(con, sprintf(
          "CREATE OR REPLACE VIEW %s.source AS SELECT * FROM (%s) s WHERE sample_name=%s AND chrom=%s",
          stage, layout_sources[[part$sample_name]], qs(part$sample_name), qs(part$chrom)))
        counts <- DBI::dbGetQuery(con, paste0("SELECT COUNT(*) AS total, COUNT(*) FILTER (WHERE done) AS completed FROM ", stage, ".jobs"))
        pb <- if (progress && interactive() && counts$total > 0) utils::txtProgressBar(min = 0, max = counts$total, initial = counts$completed, style = 3) else NULL
        last_message <- Sys.time()
        tryCatch(
          {
            repeat {
              job <- DBI::dbGetQuery(con, paste0("SELECT lo, hi FROM ", stage, ".jobs WHERE NOT done ORDER BY lo LIMIT 1"))
              if (!nrow(job)) break
              DBI::dbWithTransaction(con, {
                .window_insert_batch(
                  con, stage, qi(run$result_table), part, job, metrics, labels,
                  window_size, step_size, min_num_calls
                )
                DBI::dbExecute(con, sprintf("UPDATE %s.jobs SET done = TRUE WHERE lo = %s", stage, .window_num(job$lo)))
              })
              counts$completed <- counts$completed + 1
              if (!is.null(pb)) utils::setTxtProgressBar(pb, counts$completed)
              if (progress && is.null(pb) && (counts$completed == counts$total ||
                as.numeric(difftime(Sys.time(), last_message, units = "secs")) >= 30)) {
                message("  Windows: ", counts$completed, "/", counts$total, " batches complete")
                last_message <- Sys.time()
              }
              .window_batch_completed(run$run_id, part$id, counts$completed)
            }
          },
          finally = if (!is.null(pb)) close(pb)
        )
        DBI::dbWithTransaction(con, {
          DBI::dbExecute(con, sprintf("UPDATE %s.partitions SET done = TRUE WHERE id = %s", stage, .window_num(part$id)))
          DBI::dbExecute(con, paste0("DROP TABLE IF EXISTS ", stage, ".prefix"))
          DBI::dbExecute(con, paste0("DROP VIEW IF EXISTS ", stage, ".source"))
          DBI::dbExecute(con, paste0("DROP TABLE IF EXISTS ", stage, ".specs"))
          DBI::dbExecute(con, paste0("DROP TABLE ", stage, ".jobs"))
        })
        # Rows and progress markers are already durable in the local WAL.
        # Let the configured WAL threshold trigger checkpoints, as positions do.
      }
      result_signature <- .mod_input_signature(con, run$result_table)
      DBI::dbWithTransaction(con, {
        if (DBI::dbExistsTable(con, output_table)) {
          .mod_stale_descendants(con, output_table)
          backup <- paste0("_modseqr_previous_", run$run_id)
          DBI::dbExecute(con, sprintf("ALTER TABLE %s RENAME TO %s", qi(output_table), qi(backup)))
          DBI::dbExecute(con, paste0(
            "UPDATE _modseqr_window_runs SET status = 'superseded', result_table = ", qs(backup),
            " WHERE result_table = ", qs(output_table), " AND status IN ('complete','stale')"
          ))
          if (DBI::dbExistsTable(con, "_modseqr_runs")) {
            DBI::dbExecute(con, paste0(
              "UPDATE _modseqr_runs SET status='superseded',result_table=", qs(backup),
              " WHERE output_table=", qs(output_table), " AND status IN ('complete','stale')"
            ))
          }
          DBI::dbExecute(con, paste0("UPDATE _modseqr_window_runs SET previous_table = ", qs(backup), " WHERE run_id = ", rid))
        }
        DBI::dbExecute(con, sprintf("ALTER TABLE %s RENAME TO %s", qi(run$result_table), qi(output_table)))
        DBI::dbExecute(con, paste0("UPDATE _modseqr_window_runs SET status = 'complete', result_table = ", qs(output_table), ",result_signature=", qs(result_signature), " WHERE run_id = ", rid))
        DBI::dbExecute(con, paste("DROP SCHEMA", stage, "CASCADE"))
      })
      success <- TRUE
    },
    error = function(e) {
      try(DBI::dbExecute(con, paste0("UPDATE _modseqr_window_runs SET error = ", qs(conditionMessage(e)), " WHERE run_id = ", rid)), silent = TRUE)
      stop(e)
    }
  )
  mod_db$current_table <- output_table
  mod_db$last_result <- DBI::dbGetQuery(con, sprintf("SELECT sample_name, COUNT(*) AS n FROM %s GROUP BY sample_name ORDER BY sample_name", qi(output_table)))
  if (progress) message("Windows ready in '", output_table, "' (", round(as.numeric(difftime(Sys.time(), started, units = "secs")), 1), "s).")
  invisible(mod_db)
}
