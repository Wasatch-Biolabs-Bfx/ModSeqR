# Each numerical batch contains complete loci across all selected samples.
.diff_r_method <- function(calc_type) switch(calc_type,
  fast_fisher = function(s, gv) .calc_diff_fisher(s, gv, "fast_fisher"),
  r_fisher = function(s, gv) .calc_diff_fisher(s, gv, "r_fisher"),
  beta_bin = function(s, gv) .calc_diff_betabin(s, gv),
  log_reg = function(s, gv) .calc_diff_logreg(s, gv),
  stop("Unknown calc_type: ", calc_type))

.calc_diff_stream_by_chrom <- function(in_dat, con, out_table, mod_type, per_chrom_fun,
                                       loci_per_batch = 1000L, allow_empty = FALSE) {
  in_dat <- dplyr::mutate(in_dat, dplyr::across(
    dplyr::any_of(c("sample_name", "chrom", "region_name", "exp_group")), as.character))
  group_vars <- setdiff(colnames(in_dat), c("sample_name", "exp_group", "num_calls", "mod_counts", "num_sites"))
  qi <- function(x) as.character(DBI::dbQuoteIdentifier(con, x))
  has_chrom <- "chrom" %in% group_vars
  chroms <- if (has_chrom) dplyr::pull(dplyr::distinct(in_dat, chrom), chrom) else NA_character_
  keys <- qi(basename(tempfile("_modseqr_diff_keys_")))
  on.exit(try(DBI::dbExecute(con, paste("DROP TABLE IF EXISTS", keys)), silent = TRUE), add = TRUE)
  data_table <- qi(basename(tempfile("_modseqr_diff_data_")))
  on.exit(try(DBI::dbExecute(con, paste("DROP TABLE IF EXISTS", data_table)), silent = TRUE), add = TRUE)
  wrote_any <- FALSE
  for (chr in chroms) {
    slice <- if (!has_chrom) in_dat else if (is.na(chr)) dplyr::filter(in_dat, is.na(chrom)) else dplyr::filter(in_dat, chrom == chr)
    src <- as.character(dbplyr::sql_render(slice))
    gv <- paste(qi(group_vars), collapse = ", ")
    DBI::dbExecute(con, sprintf("CREATE OR REPLACE TABLE %s AS SELECT *, ROW_NUMBER() OVER (ORDER BY %s) AS _batch_id
      FROM (SELECT DISTINCT %s FROM (%s) s) k", keys, gv, gv, src))
    total <- DBI::dbGetQuery(con, paste("SELECT COUNT(*) AS n FROM", keys))$n
    if (!total) next
    predicate <- paste(paste0("s.", qi(group_vars), " IS NOT DISTINCT FROM k.", qi(group_vars)), collapse = " AND ")
    # Cluster a disk-backed chromosome input once. Re-evaluating the source
    # for each small batch would otherwise rescan a large cohort repeatedly.
    DBI::dbExecute(con, sprintf("CREATE OR REPLACE TABLE %s AS SELECT s.*, k._batch_id
      FROM (%s) s JOIN %s k ON %s ORDER BY k._batch_id", data_table, src, keys, predicate))
    n_samples <- DBI::dbGetQuery(con, paste("SELECT COUNT(DISTINCT sample_name) AS n FROM", data_table))$n
    batch_loci <- min(loci_per_batch, max(1, floor(250000 / max(1, n_samples))))
    last_message <- Sys.time()
    for (lo in seq(1, total, by = batch_loci)) {
      query <- sprintf("SELECT * EXCLUDE (_batch_id) FROM %s WHERE _batch_id >= %s AND _batch_id < %s",
        data_table, .window_num(lo), .window_num(lo + batch_loci))
      res <- per_chrom_fun(dplyr::tbl(con, dplyr::sql(query)), group_vars)
      if (inherits(res, "tbl_lazy")) {
        res <- dplyr::rename_with(res, ~ gsub("^mod", mod_type, .x))
        select <- as.character(dbplyr::sql_render(res))
        sql <- if (wrote_any) sprintf("INSERT INTO %s %s", qi(out_table), select) else sprintf("CREATE TABLE %s AS %s", qi(out_table), select)
        DBI::dbExecute(con, sql)
      } else {
        if (is.null(res) || !nrow(res)) next
        res <- dplyr::rename_with(res, ~ gsub("^mod", mod_type, .x))
        DBI::dbWriteTable(con, out_table, as.data.frame(res), append = wrote_any)
      }
      wrote_any <- TRUE
      if (as.numeric(difftime(Sys.time(), last_message, units = "secs")) >= 30) {
        message("  Differential tests: ", chr, ", ", min(lo + batch_loci - 1, total), "/", total, " loci")
        last_message <- Sys.time()
      }
    }
    message("  Differential tests: ", if (is.na(chr)) "loci" else chr, ", ", total, " loci complete")
  }
  if (!wrote_any && !allow_empty) stop("calc_mod_diff(): no loci had calls in both groups (or all were removed by filtering).")
  invisible(out_table)
}

.mod_memory_bytes <- function(value) {
  value <- toupper(gsub("\\s+", "", value))
  match <- regmatches(value, regexec("^([0-9]+(?:\\.[0-9]+)?)(B|KB|KIB|MB|MIB|GB|GIB|TB|TIB)$", value))[[1]]
  if (!length(match)) stop("Unsupported memory size: ", value)
  factors <- c(B=1, KB=1e3, KIB=1024, MB=1e6, MIB=1024^2, GB=1e9, GIB=1024^3, TB=1e12, TIB=1024^4)
  as.numeric(match[2]) * factors[[match[3]]]
}

.calc_diff_stream_parallel <- function(mod_db, input_table, mod_counts_col, cases, controls,
                                       min_sites, min_cov_sample, min_cov_group, con, out_table,
                                       mod_type, calc_type, n_cores, loci_per_batch = 1000L) {
  n_cores <- .window_integer(n_cores, "n_cores", 1024)
  in_dat <- .build_diff_in_dat(con, input_table, mod_counts_col, cases, controls,
                               min_sites, min_cov_sample, min_cov_group)
  if (!"chrom" %in% colnames(in_dat)) {
    .calc_diff_stream_by_chrom(in_dat, con, out_table, mod_type, .diff_r_method(calc_type), loci_per_batch)
    return(invisible(con))
  }
  chroms <- sort(as.character(dplyr::pull(dplyr::distinct(in_dat, chrom), chrom)))
  if (!length(chroms)) stop("No chromosomes to test.")
  workers <- min(n_cores, length(chroms))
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
  export_dir <- tempfile("modseqr_diff_", tmpdir = base)
  dir.create(file.path(export_dir, "input"), recursive = TRUE)
  dir.create(file.path(export_dir, "results"))
  on.exit(unlink(export_dir, recursive = TRUE), add = TRUE)
  DBI::dbExecute(con, sprintf("COPY (%s) TO %s (FORMAT parquet, PARTITION_BY (chrom))",
    as.character(dbplyr::sql_render(in_dat)), qs(file.path(export_dir, "input"))))
  cl <- parallel::makeCluster(workers)
  on.exit(parallel::stopCluster(cl), add = TRUE, after = FALSE)
  # A namespace-scoped initialization closure can load the worker's default
  # installation during deserialization, before its library paths are set.
  initialize <- function(libs) { .libPaths(libs); loadNamespace("ModSeqR"); NULL }
  environment(initialize) <- baseenv()
  parallel::clusterCall(cl, initialize, .libPaths())
  results <- parallel::parLapply(cl, chroms, .calc_diff_parallel_worker,
    export_dir = export_dir, mod_type = mod_type, calc_type = calc_type,
    memory_limit = paste0(worker_mb, "MB"), loci_per_batch = loci_per_batch,
    input_columns = colnames(in_dat))
  wrote <- FALSE
  for (path in results) {
    if (is.null(path)) next
    select <- paste0("SELECT * FROM read_parquet(", qs(path), ")")
    sql <- if (wrote) paste("INSERT INTO", qi(out_table), select) else paste("CREATE TABLE", qi(out_table), "AS", select)
    DBI::dbExecute(con, sql)
    wrote <- TRUE
  }
  if (!wrote) stop("No loci had calls in both groups.")
  invisible(con)
}

.calc_diff_parallel_worker <- function(chrom, export_dir, mod_type, calc_type,
                                       memory_limit = "256MB", loci_per_batch = 1000L,
                                       input_columns = NULL) {
  scratch <- tempfile("worker_", tmpdir = export_dir)
  dir.create(scratch)
  wcon <- DBI::dbConnect(duckdb::duckdb(config = list(memory_limit = memory_limit,
    threads = "1", temp_directory = scratch, preserve_insertion_order = "false")))
  on.exit(DBI::dbDisconnect(wcon, shutdown = TRUE), add = TRUE)
  glob <- file.path(export_dir, "input", "**", "*.parquet")
  sql <- sprintf("SELECT * FROM read_parquet(%s, hive_partitioning = true) WHERE chrom = %s",
    DBI::dbQuoteString(wcon, glob), DBI::dbQuoteString(wcon, chrom))
  input <- dplyr::tbl(wcon, dplyr::sql(sql))
  # Hive partition columns are appended when reading Parquet; preserve the
  # serial input ordering so both execution modes publish the same schema.
  if (!is.null(input_columns)) input <- dplyr::select(input, dplyr::all_of(input_columns))
  .calc_diff_stream_by_chrom(input, wcon, "result", mod_type,
    .diff_r_method(calc_type), loci_per_batch, allow_empty = TRUE)
  if (!DBI::dbExistsTable(wcon, "result")) return(NULL)
  path <- tempfile("result_", tmpdir = file.path(export_dir, "results"), fileext = ".parquet")
  DBI::dbExecute(wcon, sprintf("COPY result TO %s (FORMAT parquet)", DBI::dbQuoteString(wcon, path)))
  path
}
