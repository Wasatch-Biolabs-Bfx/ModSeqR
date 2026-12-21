# Each numerical batch contains complete loci across all selected samples.
.diff_r_method <- function(calc_type) {
  fun <- switch(calc_type,
    fast_fisher = function(s, gv) .calc_diff_fisher(s, gv, "fast_fisher"),
    r_fisher = function(s, gv) .calc_diff_fisher(s, gv, "r_fisher"),
    beta_bin = function(s, gv) .calc_diff_betabin(s, gv),
    log_reg = function(s, gv) .calc_diff_logreg(s, gv),
    eb_beta_bin = function(s, gv) .calc_diff_eb_betabin(s, gv),
    stop("Unknown calc_type: ", calc_type)
  )
  attr(fun, "modseqr_batch_kind") <- calc_type
  fun
}

.mod_diff_batch_loci <- function(con, data_table, group_vars, kind, maximum,
                                 checkpoint, partition, legacy, columns) {
  if (!is.null(checkpoint)) {
    saved <- DBI::dbGetQuery(con, paste0("SELECT loci FROM _modseqr_batch_plans WHERE run_id=",
      .mod_qs(con, checkpoint), " AND partition=", .mod_qs(con, partition)))
    if (nrow(saved)) return(as.numeric(saved$loci))
  }
  if (legacy) {
    n <- DBI::dbGetQuery(con, paste("SELECT COUNT(DISTINCT sample_name) n FROM", data_table))$n
    size <- min(maximum %||% 1000, max(1, floor(min(250000, .mod_buffer_rows(columns)) / max(1, n))))
  } else {
    n <- DBI::dbGetQuery(con, paste("SELECT MAX(n) n FROM (SELECT COUNT(*) n FROM", data_table, "GROUP BY _batch_id) t"))$n
    sample <- DBI::dbGetQuery(con, paste("SELECT * EXCLUDE (_batch_id) FROM", data_table, "LIMIT 512"))
    key_bytes <- .mod_row_bytes(sample[group_vars], con, data_table)
    plan <- if (kind == "beta_bin") {
      .mod_batch_plan(kind, n, 96, max(256, 4 * key_bytes), maximum = maximum)
    } else if (.mod_pooled_kind(kind)) {
      fixed <- if (kind %in% c("fast_fisher", "r_fisher")) 4096 else 768
      .mod_batch_plan(kind, 1, 0, fixed + 4 * key_bytes, maximum = maximum)
    } else if (kind == "sql") {
      .mod_batch_plan(kind, 1, 0, 64 + key_bytes, maximum = maximum)
    } else {
      .mod_batch_plan(kind, n, 6 * .mod_row_bytes(sample, con, data_table), 4096 + 4 * key_bytes,
        maximum = maximum %||% 1000)
    }
    size <- plan$loci_per_batch
  }
  if (!is.null(checkpoint)) DBI::dbExecute(con, paste0(
    "INSERT INTO _modseqr_batch_plans VALUES (", .mod_qs(con, checkpoint), ",",
    .mod_qs(con, partition), ",", .window_num(size), ")"))
  size
}

.calc_diff_stream_by_chrom <- function(in_dat, con, out_table, mod_type, per_chrom_fun,
                                       loci_per_batch = NULL, allow_empty = FALSE, checkpoint = NULL) {
  in_dat <- dplyr::mutate(in_dat, dplyr::across(
    dplyr::any_of(c("sample_name", "chrom", "region_name", "exp_group")), as.character
  ))
  # Coverage is a filtering helper, never part of the genomic locus identity.
  in_dat <- dplyr::select(in_dat, -dplyr::any_of("cov_per_site"))
  group_vars <- .mod_diff_locus_vars(in_dat)
  qi <- function(x) as.character(DBI::dbQuoteIdentifier(con, x))
  has_chrom <- "chrom" %in% group_vars
  chroms <- if (has_chrom) dplyr::pull(dplyr::distinct(in_dat, chrom), chrom) else NA_character_
  temporary_id <- if (is.null(checkpoint)) basename(tempfile()) else .mod_key(con, checkpoint)
  # A killed process cannot run on.exit(). Stable owned names let its successor
  # replace the same preparation tables, rather than leaking an entire block.
  keys <- qi(paste0("_modseqr_diff_keys_", temporary_id))
  on.exit(try(DBI::dbExecute(con, paste("DROP TABLE IF EXISTS", keys)), silent = TRUE), add = TRUE)
  data_table <- qi(paste0("_modseqr_diff_data_", temporary_id))
  on.exit(try(DBI::dbExecute(con, paste("DROP TABLE IF EXISTS", data_table)), silent = TRUE), add = TRUE)
  kind <- attr(per_chrom_fun, "modseqr_batch_kind") %||% "generic"
  legacy <- FALSE
  if (!is.null(checkpoint)) {
    .mod_catalog(con)
    DBI::dbExecute(con, "CREATE TABLE IF NOT EXISTS _modseqr_batch_plans (run_id VARCHAR,partition VARCHAR,loci BIGINT,PRIMARY KEY(run_id,partition))")
    # Upgrade safety: old jobs encoded their former fixed batch width. Continue
    # that scheme if a run already has jobs but predates persisted plans.
    legacy <- DBI::dbGetQuery(con, paste0("SELECT EXISTS(SELECT 1 FROM _modseqr_batch_plans WHERE partition='legacy' AND run_id=",
      .mod_qs(con, checkpoint), ") OR (EXISTS(SELECT 1 FROM _modseqr_jobs WHERE run_id=",
      .mod_qs(con, checkpoint), ") AND NOT EXISTS(SELECT 1 FROM _modseqr_batch_plans WHERE run_id=",
      .mod_qs(con, checkpoint), ")) AS legacy"))$legacy
    if (legacy) DBI::dbExecute(con, paste0("INSERT OR IGNORE INTO _modseqr_batch_plans VALUES (",
      .mod_qs(con, checkpoint), ",'legacy',0)"))
  }
  wrote_any <- DBI::dbExistsTable(con, out_table)
  for (chr in chroms) {
    partition <- .window_signature(list(chrom = chr))
    if (.mod_job_done(con, checkpoint, partition)) next
    slice <- if (!has_chrom) in_dat else if (is.na(chr)) dplyr::filter(in_dat, is.na(chrom)) else dplyr::filter(in_dat, chrom == chr)
    chromosome_slice <- slice
    block_bp <- .mod_block_bp()
    has_start <- "start" %in% group_vars
    blocks <- if (has_start) DBI::dbGetQuery(con, paste0("SELECT DISTINCT FLOOR(start/", .window_num(block_bp), ") block FROM (", dbplyr::sql_render(slice), ") s ORDER BY block"))$block else NA_real_
    last_message <- Sys.time()
    completed_loci <- 0
    block_number <- 0L
    for (block in blocks) {
      block_number <- block_number + 1L
      block_unit <- .window_signature(list(chrom = chr, block = block, complete = TRUE))
      if (.mod_job_done(con, checkpoint, block_unit)) next
      slice <- if (!has_start) {
        chromosome_slice
      } else if (is.na(block)) {
        dplyr::filter(chromosome_slice, is.na(start))
      } else {
        dplyr::filter(chromosome_slice, start >= !!(block * block_bp), start < !!((block + 1) * block_bp))
      }
      src <- as.character(dbplyr::sql_render(slice))
      gv <- paste(qi(group_vars), collapse = ", ")
      if (.mod_pooled_kind(kind) && !legacy) {
        pooled <- .mod_pooled_prepare(slice, group_vars, kind)
        # One compact row per locus before sorting or disk staging. Keep all
        # loci in the numbering, including those later rejected by Fisher.
        DBI::dbExecute(con, sprintf("CREATE OR REPLACE TABLE %s AS SELECT *,
          ROW_NUMBER() OVER (ORDER BY %s) AS _batch_id FROM (%s) s ORDER BY _batch_id",
          data_table, gv, as.character(dbplyr::sql_render(pooled))))
        total <- DBI::dbGetQuery(con, paste("SELECT COUNT(*) n FROM", data_table))$n
        if (!total) next
      } else {
        DBI::dbExecute(con, sprintf("CREATE OR REPLACE TABLE %s AS SELECT *, ROW_NUMBER() OVER (ORDER BY %s) AS _batch_id
        FROM (SELECT DISTINCT %s FROM (%s) s) k", keys, gv, gv, src))
        total <- DBI::dbGetQuery(con, paste("SELECT COUNT(*) AS n FROM", keys))$n
        if (!total) next
        predicate <- paste(paste0("s.", qi(group_vars), " IS NOT DISTINCT FROM k.", qi(group_vars)), collapse = " AND ")
        # Cluster a disk-backed chromosome input once. Re-evaluating the source
        # for each small batch would otherwise rescan a large cohort repeatedly.
        DBI::dbExecute(con, sprintf("CREATE OR REPLACE TABLE %s AS SELECT s.*, k._batch_id
        FROM (%s) s JOIN %s k ON %s ORDER BY k._batch_id", data_table, src, keys, predicate))
      }
      batch_loci <- .mod_diff_batch_loci(con, data_table, group_vars, kind, loci_per_batch,
        checkpoint, .window_signature(list(chrom = chr, block = block)), legacy, length(colnames(in_dat)))
      for (lo in seq(1, total, by = batch_loci)) {
        unit <- .window_signature(list(chrom = chr, block = block, lo = lo, batch_loci = batch_loci))
        if (.mod_job_done(con, checkpoint, unit)) next
        query <- sprintf(
          "SELECT * EXCLUDE (_batch_id) FROM %s WHERE _batch_id >= %s AND _batch_id < %s",
          data_table, .window_num(lo), .window_num(lo + batch_loci)
        )
        .mod_resource_guard()
        res <- per_chrom_fun(dplyr::tbl(con, dplyr::sql(query)), group_vars)
        DBI::dbWithTransaction(con, {
          if (inherits(res, "tbl_lazy")) {
            res <- dplyr::rename_with(res, ~ gsub("^mod", mod_type, .x))
            select <- as.character(dbplyr::sql_render(res))
            sql <- if (wrote_any) sprintf("INSERT INTO %s %s", qi(out_table), select) else sprintf("CREATE TABLE %s AS %s", qi(out_table), select)
            DBI::dbExecute(con, sql)
          } else {
            if (is.null(res) || !nrow(res)) {
              .mod_job_finish(con, checkpoint, unit)
            } else {
              res <- dplyr::rename_with(res, ~ gsub("^mod", mod_type, .x))
              DBI::dbWriteTable(con, out_table, as.data.frame(res), append = wrote_any)
            }
          }
          .mod_job_finish(con, checkpoint, unit)
        })
        wrote_any <- DBI::dbExistsTable(con, out_table)
        .mod_batch_completed(checkpoint, unit)
        if (as.numeric(difftime(Sys.time(), last_message, units = "secs")) >= 30) {
          message("  Differential tests: ", if (is.na(chr)) "loci" else chr,
            ", block ", block_number, "/", length(blocks),
            "; ", completed_loci + min(lo + batch_loci - 1, total), " loci processed")
          last_message <- Sys.time()
        }
      }
      .mod_job_finish(con, checkpoint, block_unit)
      completed_loci <- completed_loci + total
    }
    .mod_job_finish(con, checkpoint, partition)
    message("  Differential tests: ", if (is.na(chr)) "loci" else chr, ", ", completed_loci, " loci complete")
  }
  if (!wrote_any && !allow_empty) stop("calc_mod_diff(): no loci had calls in both groups (or all were removed by filtering).")
  invisible(out_table)
}

.mod_memory_bytes <- function(value) {
  value <- toupper(gsub("\\s+", "", value))
  match <- regmatches(value, regexec("^([0-9]+(?:\\.[0-9]+)?)(B|KB|KIB|MB|MIB|GB|GIB|TB|TIB)$", value))[[1]]
  if (!length(match)) stop("Unsupported memory size: ", value)
  factors <- c(B = 1, KB = 1e3, KIB = 1024, MB = 1e6, MIB = 1024^2, GB = 1e9, GIB = 1024^3, TB = 1e12, TIB = 1024^4)
  as.numeric(match[2]) * factors[[match[3]]]
}

.calc_diff_stream_parallel <- function(mod_db, input_table, mod_counts_col, cases, controls,
                                       min_sites, min_cov_sample, min_cov_group, con, out_table,
                                       mod_type, calc_type, n_cores, loci_per_batch = NULL, checkpoint = NULL, model_spec = NULL,
                                       in_dat = NULL) {
  n_cores <- .window_integer(n_cores, "n_cores", 1024)
  # Methods that augment the input on the parent connection (eb_beta_bin) pass
  # it in; workers then receive those extra columns through the exported Parquet.
  if (is.null(in_dat)) in_dat <- .build_diff_in_dat(
    con, input_table, mod_counts_col, cases, controls,
    min_sites, min_cov_sample, min_cov_group
  )
  model_fun <- if (is.null(model_spec)) .diff_r_method(calc_type) else function(s, gv) .mod_model_batch(s, gv, model_spec)
  if (!"chrom" %in% colnames(in_dat)) {
    .calc_diff_stream_by_chrom(in_dat, con, out_table, mod_type, model_fun, loci_per_batch, checkpoint = if (is.null(checkpoint)) NULL else checkpoint$run_id)
    return(invisible(con))
  }
  chroms <- sort(as.character(dplyr::pull(dplyr::distinct(in_dat, chrom), chrom)))
  if (!length(chroms)) stop("No chromosomes to test.")
  resource <- .mod_resource_config()
  runtime_workers <- max(1, floor(resource$total_bytes * (1 - resource$engine_fraction) / (resource$r_mb * 1e6 + 256e6)) - 1)
  workers <- min(n_cores, length(chroms), runtime_workers)
  settings <- DBI::dbGetQuery(con, "SELECT current_setting('memory_limit') AS memory, current_setting('temp_directory') AS scratch")
  # Split the existing engine allowance across parent and workers. R buffers
  # are separate; they are constrained by loci_per_batch and sample count.
  budget <- .mod_memory_bytes(settings$memory)
  worker_mb <- floor(budget / 2 / workers / 1e6)
  if (worker_mb < 64) stop("Too little memory per worker. Reduce n_cores or raise memory_limit.")
  qs <- function(x) as.character(DBI::dbQuoteString(con, x))
  qi <- function(x) as.character(DBI::dbQuoteIdentifier(con, x))
  DBI::dbExecute(con, paste("SET memory_limit =", qs(paste0(floor(budget / 2 / 1e6), "MB"))))
  on.exit(try(DBI::dbExecute(con, paste("SET memory_limit =", qs(settings$memory))), silent = TRUE), add = TRUE)
  base <- settings$scratch
  if (!nzchar(base)) stop("Parallel tests require a configured disk scratch directory.")
  export_dir <- if (is.null(checkpoint)) tempfile("modseqr_diff_", tmpdir = base) else checkpoint$work_dir
  dir.create(file.path(export_dir, "input"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(export_dir, "results"), showWarnings = FALSE)
  if (is.null(checkpoint)) on.exit(unlink(export_dir, recursive = TRUE), add = TRUE)
  # Persist transfer format before writing any partitions. Older unfinished
  # runs keep sample rows; new pooled runs transfer compact sufficient counts.
  format_file <- file.path(export_dir, "preparation.txt")
  if (file.exists(format_file)) {
    export_kind <- readLines(format_file, warn = FALSE)
  } else {
    existing <- list.files(file.path(export_dir, "input"), pattern = "\\.parquet$", recursive = TRUE)
    export_kind <- if (!length(existing) && is.null(model_spec) && .mod_pooled_kind(calc_type)) calc_type else "sample"
    pending_format <- paste0(format_file, ".partial")
    writeLines(export_kind, pending_format)
    if (!file.rename(pending_format, format_file)) stop("Could not publish statistical transfer format.")
  }
  if (length(export_kind) != 1L || !export_kind %in% c("sample", calc_type)) stop("Invalid statistical transfer format.")
  .mod_export_worker_input(con, in_dat, export_dir, chroms,
    prepare_kind = if (export_kind == "sample") NULL else export_kind)
  cl <- parallel::makeCluster(workers, outfile = "")
  on.exit(parallel::stopCluster(cl), add = TRUE, after = FALSE)
  previous_pids <- .mod_resource_config()$worker_pids
  worker_pids <- as.integer(unlist(parallel::clusterCall(cl, Sys.getpid)))
  .mod_resources$config$worker_pids <- unique(c(previous_pids, worker_pids))
  on.exit({.mod_resources$config$worker_pids <- previous_pids}, add = TRUE)
  # A namespace-scoped initialization closure can load the worker's default
  # installation during deserialization, before its library paths are set.
  initialize <- function(libs) {
    .libPaths(libs)
    loadNamespace("ModSeqR")
    NULL
  }
  environment(initialize) <- baseenv()
  parallel::clusterCall(cl, initialize, .libPaths())
  parallel::clusterCall(cl, function(cfg) {
    env <- get(".mod_resources", asNamespace("ModSeqR"))
    env$config <- cfg
    NULL
  }, .mod_resource_config())
  results <- parallel::parLapply(cl, chroms, .calc_diff_parallel_worker,
    export_dir = export_dir, mod_type = mod_type, calc_type = calc_type,
    memory_limit = paste0(worker_mb, "MB"), loci_per_batch = loci_per_batch,
    input_columns = if (export_kind == "sample") colnames(in_dat) else NULL, durable = !is.null(checkpoint), model_spec = model_spec,
    worker_ids = setNames(vapply(chroms, function(chr) .mod_key(con, chr), character(1)), chroms)
  )
  wrote <- DBI::dbExistsTable(con, out_table)
  for (i in seq_along(results)) {
    path <- results[[i]]
    unit <- .window_signature(list(worker = chroms[i]))
    id <- if (is.null(checkpoint)) NULL else checkpoint$run_id
    if (.mod_job_done(con, id, unit)) next
    if (is.null(path)) next
    select <- paste0("SELECT * FROM read_parquet(", qs(path), ")")
    sql <- if (wrote) paste("INSERT INTO", qi(out_table), select) else paste("CREATE TABLE", qi(out_table), "AS", select)
    DBI::dbWithTransaction(con, {
      DBI::dbExecute(con, sql)
      .mod_job_finish(con, id, unit)
    })
    .mod_batch_completed(id, unit)
    wrote <- TRUE
  }
  if (!wrote) stop("No loci had calls in both groups.")
  invisible(con)
}

.calc_diff_parallel_worker <- function(chrom, export_dir, mod_type, calc_type,
                                       memory_limit = "256MB", loci_per_batch = NULL,
                                       input_columns = NULL, durable = FALSE, worker_ids = NULL, model_spec = NULL) {
  scratch <- tempfile("worker_", tmpdir = export_dir)
  dir.create(scratch)
  worker_file <- if (durable) file.path(export_dir, paste0("worker_", worker_ids[[chrom]], ".duckdb")) else ":memory:"
  wcon <- DBI::dbConnect(duckdb::duckdb(worker_file, config = list(
    memory_limit = memory_limit,
    threads = "1", temp_directory = scratch, max_temp_directory_size = .mod_resource_config()$spill_limit, preserve_insertion_order = "false"
  )))
  on.exit(DBI::dbDisconnect(wcon, shutdown = TRUE), add = TRUE)
  glob <- file.path(export_dir, "input", "**", "*.parquet")
  sql <- sprintf(
    "SELECT * FROM read_parquet(%s, hive_partitioning = true) WHERE chrom = %s",
    DBI::dbQuoteString(wcon, glob), DBI::dbQuoteString(wcon, chrom)
  )
  input <- dplyr::tbl(wcon, dplyr::sql(sql))
  # Hive partition columns are appended when reading Parquet; preserve the
  # serial input ordering so both execution modes publish the same schema.
  if (!is.null(input_columns)) input <- dplyr::select(input, dplyr::all_of(input_columns))
  .calc_diff_stream_by_chrom(input, wcon, "result", mod_type,
    if (is.null(model_spec)) .diff_r_method(calc_type) else function(s, gv) .mod_model_batch(s, gv, model_spec), loci_per_batch,
    allow_empty = TRUE, checkpoint = if (durable) "worker" else NULL
  )
  if (!DBI::dbExistsTable(wcon, "result")) {
    return(NULL)
  }
  path <- tempfile("result_", tmpdir = file.path(export_dir, "results"), fileext = ".parquet")
  DBI::dbExecute(wcon, sprintf("COPY result TO %s (FORMAT parquet)", DBI::dbQuoteString(wcon, path)))
  path
}

# Durable per-chromosome/block transfer, shared by all workers. Every Parquet
# contains its chromosome column, so moving directories does not change labels.
.mod_export_worker_input <- function(con, input, export_dir, chroms, prepare_kind = NULL) {
  base <- file.path(export_dir, "input")
  dir.create(base, recursive = TRUE, showWarnings = FALSE)
  bp <- .mod_block_bp()
  has_start <- "start" %in% colnames(input)
  for (chr in chroms) {
    slice <- dplyr::filter(input, chrom == chr)
    blocks <- if (has_start) DBI::dbGetQuery(con, paste0("SELECT DISTINCT FLOOR(start/", bp, ") block FROM (", dbplyr::sql_render(slice), ") s ORDER BY block"))$block else NA_real_
    directory <- file.path(base, .mod_key(con, chr))
    dir.create(directory, showWarnings = FALSE)
    for (block in blocks) {
      data <- if (!has_start) slice else if (is.na(block)) dplyr::filter(slice, is.na(start)) else dplyr::filter(slice, start >= !!(block * bp), start < !!((block + 1) * bp))
      path <- file.path(directory, paste0(if (is.na(block)) "missing" else .window_num(block), ".parquet"))
      marker <- paste0(path, ".ready")
      if (file.exists(marker) && file.exists(path) && identical(readLines(marker, warn = FALSE), unname(tools::md5sum(path)))) next
      if (file.exists(path)) unlink(path)
      .mod_resource_guard()
      if (!is.null(prepare_kind)) {
        data <- dplyr::select(data, -dplyr::any_of("cov_per_site"))
        data <- .mod_pooled_prepare(data, .mod_diff_locus_vars(data), prepare_kind)
      }
      DBI::dbExecute(con, paste0("COPY (", dbplyr::sql_render(data), if (has_start) " ORDER BY start" else "", ") TO ", .mod_qs(con, path), " (FORMAT parquet,ROW_GROUP_SIZE 32768)"))
      writeLines(unname(tools::md5sum(path)), marker)
      message("Statistical input: ", chr, ", block ", if (is.na(block)) "all" else block, " ready")
    }
  }
}
