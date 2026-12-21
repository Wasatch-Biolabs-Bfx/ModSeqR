test_that("external CH3 views survive reconnect and match materialized imports", {
  td <- withr::local_tempdir()
  db <- .storage_fixture(td)
  on.exit(disconnect_mod_db(db))
  con <- .get_con(.modhelper_connectDB(db))
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM duckdb_tables() WHERE table_name='calls'")$n, 0)
  expect_equal(sum(db$last_result$n), 40)
  sources <- get_mod_sources(db, TRUE)
  expect_true(all(sources$available))
  calls <- DBI::dbReadTable(con, "calls")
  disconnect_mod_db(db)
  db <- connect_mod_db(file.path(td, "external.mod.db"), memory_limit = "256MB", threads = 1)
  expect_equal(nrow(DBI::dbReadTable(.get_con(db), "calls")), 40)
  other <- make_mod_db(setNames(sources$path, c("A", "B")), file.path(td, "materialized"), storage = "materialized", memory_limit = "256MB", threads = 1)
  on.exit(disconnect_mod_db(other), add = TRUE)
  other <- .modhelper_connectDB(other)
  order_calls <- function(x) x[order(x$sample_name, x$start), ]
  expect_equal(order_calls(calls), order_calls(DBI::dbReadTable(.get_con(other), "calls")), ignore_attr = TRUE)
})

test_that("source relocation preserves checksums and changed files invalidate managed results", {
  td <- withr::local_tempdir()
  db <- .storage_fixture(td)
  on.exit(disconnect_mod_db(db))
  db <- summarize_mod_positions(db)
  sources <- get_mod_sources(db)
  moved <- file.path(td, c("moved-a.ch3", "moved-b.ch3"))
  expect_true(all(file.rename(sources$path, moved)))
  db <- refresh_mod_sources(db, moved)
  before <- get_mod_run_status(db)
  db <- summarize_mod_positions(db)
  expect_equal(nrow(get_mod_run_status(db)), nrow(before))
  unlink(moved[1])
  .write_test_ch3(moved[1], 1)
  expect_error(summarize_mod_positions(db), "External CH3")
  expect_equal(get_mod_run_status(db)$status, "stale")
  expect_error(refresh_mod_sources(db), "contents differ")
  db <- refresh_mod_sources(db, accept_changes = TRUE)
  db <- summarize_mod_positions(db)
  status <- get_mod_run_status(db)
  expect_true(any(status$status == "complete"))
  previous <- status$previous_table[status$status == "complete"]
  expect_true(DBI::dbExistsTable(.get_con(db), previous))
})

test_that("windows and annotations reuse the same position cache", {
  td <- withr::local_tempdir()
  db <- .storage_fixture(td)
  on.exit(disconnect_mod_db(db))
  db <- summarize_mod_windows(db, window_size = 10, step_size = 5, progress = FALSE)
  db <- summarize_mod_windows(db, output_table = "wide", window_size = 20, step_size = 10, progress = FALSE)
  annotation <- file.path(td, "r.bed")
  writeLines("chr1\t0\t20\tr", annotation)
  db <- summarize_mod_regions(db, region_file = annotation)
  runs <- get_mod_run_status(db)
  expect_equal(sum(runs$kind == "positions"), 2) # one reusable cache per sample
  regions <- DBI::dbReadTable(.get_con(db), "regions")
  expect_equal(regions$num_calls, c(20, 20))
  expect_equal(regions$num_sites, c(20, 20))
})

test_that("position and differential checkpoints survive interrupted publication and reconnect", {
  td <- withr::local_tempdir()
  path <- file.path(td, "stats.mod.db")
  .stat_fixture(path)
  db <- connect_mod_db(path, memory_limit = "256MB", threads = 1)
  on.exit(disconnect_mod_db(db))
  DBI::dbWriteTable(.get_con(db), "answer", data.frame(previous = 42L))
  call <- function() {
    calc_mod_diff(db,
      input_table = "p", output_table = "answer", cases = c("A", "B"),
      controls = c("C", "D"), calc_type = "log_reg", loci_per_batch = 2
    )
  }
  count <- 0
  expect_error(with_mocked_bindings(.package = "ModSeqR", .mod_batch_completed = function(...) {
    count <<- count + 1
    if (count == 2) stop("interrupted")
  }, call()), "interrupted")
  expect_equal(DBI::dbReadTable(.get_con(db), "answer")$previous, 42L)
  status <- get_mod_run_status(db)
  expect_equal(status$completed_jobs, 2)
  expect_equal(nrow(DBI::dbReadTable(.get_con(db), status$result_table)), 4)
  disconnect_mod_db(db)
  db <- connect_mod_db(path, memory_limit = "256MB", threads = 1)
  first <- NULL
  orig <- .calc_diff_logreg
  with_mocked_bindings(.package = "ModSeqR", .calc_diff_logreg = function(input, keys) {
    if (is.null(first)) first <<- min(dplyr::collect(input)$start)
    orig(input, keys)
  }, call())
  expect_equal(first, 5)
  expect_equal(nrow(DBI::dbReadTable(.get_con(db), "answer")), 15)
  result <- DBI::dbReadTable(.get_con(db), "answer")
  expect_equal(result$p_adjust, stats::p.adjust(result$p_val, "BH"))
  expect_equal(get_mod_run_status(db)$status, "complete")
  # A ready-to-publish run must skip both fitting and adjustment on restart.
  expect_error(with_mocked_bindings(.package = "ModSeqR", .mod_batch_completed = function(id, unit) {
    if (unit == "ready") stop("publish interruption")
  }, call()), "publish interruption")
  with_mocked_bindings(.package = "ModSeqR", .calc_diff_logreg = function(...) stop("refitted"), call())
  expect_equal(nrow(DBI::dbReadTable(.get_con(db), "answer")), 15)
})

test_that("shared QC loci preserve sample alignment and bound collected observations", {
  td <- withr::local_tempdir()
  path <- file.path(td, "qc.mod.db")
  .stat_fixture(path)
  db <- connect_mod_db(path, memory_limit = "256MB", threads = 1)
  on.exit(disconnect_mod_db(db))
  DBI::dbExecute(.get_con(db), "ALTER TABLE p ADD COLUMN mh_frac DOUBLE")
  DBI::dbExecute(.get_con(db), "UPDATE p SET mh_frac=(start + (CASE sample_name WHEN 'A' THEN 0 WHEN 'B' THEN 1 WHEN 'C' THEN 4 ELSE 7 END)) / 30.0")
  panel <- .mod_qc_matrix(db, "p", "mh_frac", max_loci = 5, seed = 7)
  expect_equal(dim(panel$matrix), c(5, 4))
  again <- .mod_qc_matrix(db, "p", "mh_frac", max_loci = 5, seed = 7)
  expect_equal(panel$loci, again$loci)
  cor <- calc_mod_samplecor(db, "p", value = "mh_frac", panel = panel, plot = FALSE)$last_result
  expect_equal(cor, stats::cor(panel$matrix), ignore_attr = TRUE)
  pca <- plot_mod_pca(db, "p", value = "mh_frac", panel = panel, plot = FALSE)$last_result
  reference <- stats::prcomp(t(scale(panel$matrix)), rank. = 3)
  expect_equal(abs(pca$pca$x), abs(reference$x), tolerance = 1e-9)
  qc <- run_mod_qc(db, input_table = "p", value = "mh_frac", max_loci = 5, plot = FALSE)$last_result
  expect_equal(qc$coverage$summary$n, 60)
  expect_equal(sum(qc$coverage$bins$n), 60)
  expect_equal(nrow(qc$panel$loci), 5)
  expect_error(.mod_qc_matrix(db, "p", "mh_frac", memory_mb = 0), "memory_mb")
})

test_that("position and region partitions resume without duplicate rows", {
  td <- withr::local_tempdir()
  db <- .storage_fixture(td)
  on.exit(disconnect_mod_db(db))
  con <- .get_con(.modhelper_connectDB(db))
  expect_error(with_mocked_bindings(
    .package = "ModSeqR",
    .mod_batch_completed = function(...) stop("interrupt partition"),
    summarize_mod_positions(db)
  ), "interrupt partition")
  expect_equal(get_mod_run_status(db)$completed_jobs, 1)
  db <- summarize_mod_positions(db)
  expect_equal(nrow(DBI::dbReadTable(con, "positions")), 40)
  annotation <- file.path(td, "regions.bed")
  writeLines(c("chr1\t0\t10\tone", "chr1\t10\t20\ttwo"), annotation)
  expect_error(with_mocked_bindings(
    .package = "ModSeqR",
    .mod_batch_completed = function(...) stop("interrupt region"),
    summarize_mod_regions(db, input_table = "positions", region_file = annotation)
  ), "interrupt region")
  db <- summarize_mod_regions(db, input_table = "positions", region_file = annotation)
  expect_equal(nrow(DBI::dbReadTable(con, "regions")), 4)
  runs <- get_mod_run_status(db)
  db <- summarize_mod_regions(db, input_table = "positions", region_file = annotation)
  expect_equal(nrow(get_mod_run_status(db)), nrow(runs))
  # Annotation identity participates in reuse; previous results remain available.
  writeLines("chr1\t0\t20\tcombined", annotation)
  db <- summarize_mod_regions(db, input_table = "positions", region_file = annotation)
  expect_equal(nrow(DBI::dbReadTable(con, "regions")), 2)
  expect_true(any(get_mod_run_status(db)$status == "superseded"))
})

test_that("resume refuses changed statistical input and source renaming marks descendants", {
  td <- withr::local_tempdir()
  path <- file.path(td, "stats.mod.db")
  .stat_fixture(path)
  db <- connect_mod_db(path, memory_limit = "256MB", threads = 1)
  on.exit(disconnect_mod_db(db))
  call <- function() calc_mod_diff(db, input_table = "p", output_table = "d", cases = c("A", "B"), controls = c("C", "D"), calc_type = "log_reg", loci_per_batch = 2)
  expect_error(with_mocked_bindings(.package = "ModSeqR", .mod_batch_completed = function(...) stop("interrupted"), call()), "interrupted")
  DBI::dbExecute(.get_con(db), "UPDATE p SET mh_counts=7 WHERE sample_name='A'")
  expect_error(call(), "Cannot resume")
  other <- .storage_fixture(td)
  on.exit(disconnect_mod_db(other), add = TRUE)
  other <- summarize_mod_windows(other, window_size = 10, step_size = 5, progress = FALSE)
  other <- rename_mod_samples(other, c(A = "renamed"), table_name = "calls")
  expect_true("renamed" %in% get_mod_sources(other)$sample_name)
  expect_true(all(get_mod_run_status(other)$status == "stale"))
  expect_equal(get_mod_window_status(other)$status, "stale")
})

test_that("QC preserves missingness and CH3 coverage summaries stay aggregated", {
  td <- withr::local_tempdir()
  path <- file.path(td, "qc.mod.db")
  .stat_fixture(path)
  db <- connect_mod_db(path, memory_limit = "256MB", threads = 1)
  on.exit(disconnect_mod_db(db))
  con <- .get_con(db)
  DBI::dbExecute(con, "ALTER TABLE p ADD COLUMN mh_frac DOUBLE")
  DBI::dbExecute(con, "UPDATE p SET mh_frac=start / 20.0")
  DBI::dbExecute(con, "DELETE FROM p WHERE sample_name='A' AND start=1")
  panel <- .mod_qc_matrix(db, "p", "mh_frac", max_loci = 100)
  expect_equal(sum(is.na(panel$matrix)), 1)
  pca <- plot_mod_pca(db, "p", panel = panel, plot = FALSE)$last_result
  expect_equal(pca$imputed_values, 1)
  complete <- plot_mod_pca(db, "p", panel = panel, missing = "complete", plot = FALSE)$last_result
  expect_equal(complete$used_loci, 14)
  ch3 <- file.path(td, "calls.ch3")
  .write_test_ch3(ch3)
  stats <- get_mod_stats(ch3, silently = TRUE, memory_limit = "256MB", threads = 1)
  expect_equal(as.numeric(stats$cpg_coverage[1, ]), c(20, 0, 0, 0))
  expect_equal(stats$num_calls, 20)
  expect_equal(stats$num_reads, 1)
  expect_equal(sum(stats$flag_counts$n), 20)
  # Density output is a bounded histogram and integrates to one.
  DBI::dbWriteTable(con, "diff", data.frame(mh_frac_case = c(0, .5, 1), mh_frac_control = c(1, .5, 0)))
  grDevices::pdf(file.path(td, "qc.pdf"))
  on.exit(grDevices::dev.off(), add = TRUE)
  density <- plot_mod_diff_density(db, "diff", n_kde = 10)$last_result
  expect_equal(nrow(density$data), 100)
  expect_equal(sum(density$data$z) / 100, 1)
})

test_that("external creation preserves existing analyses", {
  td <- withr::local_tempdir()
  db <- .storage_fixture(td)
  path <- db$db_file
  disconnect_mod_db(db)
  expect_error(make_mod_db(file.path(td, "a.ch3"), path, memory_limit = "256MB", threads = 1), "already contains")
  db <- connect_mod_db(path, memory_limit = "256MB", threads = 1)
  on.exit(disconnect_mod_db(db))
  expect_equal(nrow(DBI::dbReadTable(.get_con(db), "calls")), 40)
})

test_that("durable worker databases resume individual locus batches", {
  td <- withr::local_tempdir()
  path <- file.path(td, "parallel.mod.db")
  .stat_fixture(path)
  db <- connect_mod_db(path, memory_limit = "256MB", threads = 1)
  on.exit(disconnect_mod_db(db))
  con <- .get_con(db)
  input <- .build_diff_in_dat(con, "p", "mh_counts", c("A", "B"), c("C", "D"), NULL, NULL, NULL)
  dir.create(file.path(td, "results"))
  DBI::dbExecute(con, sprintf(
    "COPY (%s) TO %s (FORMAT parquet,PARTITION_BY(chrom))",
    dbplyr::sql_render(input), DBI::dbQuoteString(con, file.path(td, "input"))
  ))
  worker <- function() {
    .calc_diff_parallel_worker("chr1", td, "mh", "log_reg",
      loci_per_batch = 2,
      input_columns = colnames(input), durable = TRUE, worker_ids = c(chr1 = "test")
    )
  }
  expect_error(with_mocked_bindings(.package = "ModSeqR", .mod_batch_completed = function(...) stop("worker interruption"), worker()), "worker interruption")
  first <- NULL
  original <- .calc_diff_logreg
  result <- with_mocked_bindings(.package = "ModSeqR", .calc_diff_logreg = function(input, keys) {
    if (is.null(first)) first <<- min(dplyr::collect(input)$start)
    original(input, keys)
  }, worker())
  expect_equal(first, 3)
  expect_equal(DBI::dbGetQuery(con, paste0("SELECT COUNT(*) n FROM read_parquet(", DBI::dbQuoteString(con, result), ")"))$n, 8)
})

test_that("result writes and completion markers roll back together", {
  td <- withr::local_tempdir()
  path <- file.path(td, "rollback.mod.db")
  .stat_fixture(path)
  db <- connect_mod_db(path, memory_limit = "256MB", threads = 1)
  on.exit(disconnect_mod_db(db))
  invoke <- function() calc_mod_diff(db, input_table = "p", output_table = "d", cases = c("A", "B"), controls = c("C", "D"), calc_type = "prop_z", loci_per_batch = 2)
  expect_error(with_mocked_bindings(.package = "ModSeqR", .mod_job_finish = function(...) stop("marker failure"), invoke()), "marker failure")
  status <- get_mod_run_status(db)
  expect_equal(status$completed_jobs, 0)
  expect_false(DBI::dbExistsTable(.get_con(db), status$result_table))
  invoke()
  expect_equal(nrow(DBI::dbReadTable(.get_con(db), "d")), 15)
})

test_that("completed windows reuse validated output and interrupted replacements take precedence", {
  td <- withr::local_tempdir()
  db <- .storage_fixture(td)
  on.exit(disconnect_mod_db(db))
  invoke <- function(reuse = TRUE) summarize_mod_windows(db, window_size = 10, step_size = 5, batch_size = 1, progress = FALSE, reuse = reuse)
  db <- invoke()
  before <- get_mod_window_status(db)
  db <- invoke()
  expect_equal(nrow(get_mod_window_status(db)), nrow(before))
  expect_error(with_mocked_bindings(.package = "ModSeqR", .window_batch_completed = function(...) stop("replacement interruption"), invoke(FALSE)), "replacement interruption")
  db <- invoke()
  statuses <- get_mod_window_status(db)$status
  expect_false(any(statuses == "failed"))
  expect_true(any(statuses == "superseded"))
  # Manual output edits invalidate reuse even when input data have not changed.
  DBI::dbExecute(.get_con(db), "DELETE FROM windows WHERE sample_name='A'")
  db <- invoke()
  expect_equal(DBI::dbGetQuery(.get_con(db), "SELECT COUNT(DISTINCT sample_name) n FROM windows")$n, 2)
  source <- get_mod_sources(db)$path[1]
  unlink(source)
  expect_error(summarize_mod_positions(db), "External CH3")
  expect_equal(tail(get_mod_window_status(db)$status, 1), "stale")
})

test_that("region annotation headers and three-column BED preserve half-open membership", {
  td <- withr::local_tempdir()
  db <- .storage_fixture(td)
  on.exit(disconnect_mod_db(db))
  annotation <- file.path(td,"regions.bed")
  writeLines(c("chrom\tstart\tend", "chr1\t0\t10"),annotation)
  db <- summarize_mod_regions(db,region_file=annotation)
  result <- DBI::dbReadTable(.get_con(db),"regions")
  expect_equal(result$num_sites,c(10,10))
  expect_equal(result$region_name,c("chr1_0_10","chr1_0_10"))
})

test_that("copied databases own separate recovery directories", {
  td <- withr::local_tempdir()
  path <- file.path(td,"original.mod.db")
  .stat_fixture(path)
  db <- connect_mod_db(path,memory_limit="256MB",threads=1)
  on.exit(disconnect_mod_db(db))
  invoke <- function() calc_mod_diff(db,input_table="p",output_table="d",cases=c("A","B"),controls=c("C","D"),calc_type="log_reg",loci_per_batch=2)
  expect_error(with_mocked_bindings(.package="ModSeqR",.mod_batch_completed=function(...) stop("interrupted"),invoke()),"interrupted")
  original_work <- get_mod_run_status(db)$work_dir
  dir.create(original_work,recursive=TRUE)
  marker <- file.path(original_work,"original-owner")
  writeLines("preserve",marker)
  disconnect_mod_db(db)
  copied <- file.path(td,"copy.mod.db")
  expect_true(file.copy(path,copied))
  db <- connect_mod_db(copied,memory_limit="256MB",threads=1)
  invoke()
  expect_true(file.exists(marker))
  expect_false(identical(get_mod_run_status(db)$work_dir,original_work))
})

test_that("sample-scoped external queries preserve filters and reject altered views", {
  td <- withr::local_tempdir(); db <- .modhelper_connectDB(.storage_fixture(td))
  on.exit(disconnect_mod_db(db)); con <- .get_con(db)
  queries <- .mod_sample_source_queries(con, 'calls')
  expect_setequal(names(queries), c('A','B'))
  expect_false(grepl('UNION ALL', queries[['A']], fixed=TRUE))
  with_mocked_bindings(.package='ModSeqR',.mod_sample_source_queries=function(...) NULL,
    summarize_mod_positions(db,output_table='reference',samples='A',chrs='chr1'))
  summarize_mod_positions(db,output_table='scoped',samples='A',chrs='chr1')
  expect_equal(DBI::dbGetQuery(con,'SELECT * FROM scoped ORDER BY start'),
    DBI::dbGetQuery(con,'SELECT * FROM reference ORDER BY start'))
  # A user-defined calls view is authoritative even when a manifest exists.
  DBI::dbExecute(con,paste('CREATE OR REPLACE VIEW calls AS SELECT * FROM (',
    paste(queries,collapse=' UNION ALL '),') s WHERE start < 5'))
  expect_null(.mod_sample_source_queries(con,'calls'))
  summarize_mod_positions(db,output_table='custom')
  expect_equal(DBI::dbGetQuery(con,'SELECT COUNT(*) n FROM custom')$n,10)
  expect_null(.mod_sample_source_queries(con,'custom'))
})
