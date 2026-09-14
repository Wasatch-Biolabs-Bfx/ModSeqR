test_that('numeric plans scale with cohort size and leave room for sample matrices', {
  plans <- lapply(c(18, 200, 400), function(n)
    .mod_batch_plan('exact_qc', n, 128, 64, n^2 * 160, memory_mb = 64))
  expect_true(all(diff(vapply(plans, `[[`, numeric(1), 'loci_per_batch')) < 0))
  for (p in plans) expect_lte(p$estimated_peak_bytes, p$budget_bytes)
  expect_equal(.mod_batch_plan('beta_bin', 200, memory_mb = 64, maximum = 7)$loci_per_batch, 7)
  expect_error(.mod_batch_plan('exact_qc', 400, reserve = 400^2 * 160, memory_mb = 1), 'one complete locus')
  expect_equal(.mod_auto_r_mb(2e9, .5), 500)
  expect_equal(.mod_auto_r_mb(64e9, 2/3), 1024)
})

test_that('differential planning counts duplicate cells and large keys', {
  con <- DBI::dbConnect(duckdb::duckdb());on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  d <- data.frame(sample_name = 'A', region_name = rep(c('a', paste(rep('z', 1000), collapse = '')), each = 600),
                  num_calls = 10, mod_counts = 5, exp_group = 'case', `_batch_id` = rep(1:2, each = 600), check.names = FALSE)
  DBI::dbWriteTable(con, 'd', d)
  .mod_diff_batch_loci(con, 'd', 'region_name', 'beta_bin', NULL, NULL, 'part', FALSE, 6)
  expect_equal(.mod_resources$batch_plans$beta_bin$rows_per_locus, 600)
  expect_gte(.mod_resources$batch_plans$beta_bin$bytes_per_locus, 4 * 1072)
  expect_lte(.mod_resources$batch_plans$beta_bin$estimated_peak_bytes, .mod_resources$batch_plans$beta_bin$budget_bytes)
})

test_that('density bounds reduce batches for dense window input', {
  con <- DBI::dbConnect(duckdb::duckdb(config = list(memory_limit = '64MB')))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbExecute(con, 'CREATE TABLE sparse AS SELECT i*1000 AS start FROM range(100) t(i)')
  DBI::dbExecute(con, 'CREATE TABLE dense AS SELECT i AS start FROM range(100000) t(i)')
  a <- .mod_window_batch_size(con, 'sparse', 1000, 250, 6)
  b <- .mod_window_batch_size(con, 'dense', 1000, 250, 6)
  expect_lt(b, a)
  expect_equal(.mod_resources$batch_plans$windows$peak_rows_per_tile, 10000)
  expect_lte(.mod_resources$batch_plans$windows$estimated_peak_bytes, .mod_resources$batch_plans$windows$budget_bytes)
})

test_that('saved numerical boundaries survive planner changes and legacy restarts', {
  td <- withr::local_tempdir();path <- file.path(td, 'resume.mod.db');.stat_fixture(path)
  db <- connect_mod_db(path, memory_limit = '256MB', threads = 1);on.exit(disconnect_mod_db(db))
  con <- .get_con(db)
  invoke <- function() calc_mod_diff(db, input_table = 'p', output_table = 'd', cases = c('A','B'),
    controls = c('C','D'), calc_type = 'log_reg', loci_per_batch = 2)
  interrupt <- function(...) stop('interrupted')
  expect_error(with_mocked_bindings(.package = 'ModSeqR', .mod_batch_completed = interrupt, invoke()), 'interrupted')
  expect_true(nrow(DBI::dbReadTable(con, '_modseqr_batch_plans')) > 0)
  # Model a pre-upgrade run: old jobs are present but no persisted plans.
  DBI::dbExecute(con, 'DELETE FROM _modseqr_batch_plans')
  expect_error(with_mocked_bindings(.package = 'ModSeqR', .mod_batch_completed = interrupt, invoke()), 'interrupted')
  expect_equal(sum(DBI::dbReadTable(con, '_modseqr_batch_plans')$partition == 'legacy'), 1)
  with_mocked_bindings(.package = 'ModSeqR', .mod_batch_plan = function(...) stop('must retain legacy width'), invoke())
  expect_equal(DBI::dbGetQuery(con, 'SELECT COUNT(*) n FROM d')$n, 15)
  expect_equal(DBI::dbGetQuery(con, 'SELECT COUNT(*) n FROM (SELECT DISTINCT chrom,start,"end" FROM d)')$n, 15)
  invoke_new <- function() calc_mod_diff(db, input_table = 'p', output_table = 'new', cases = c('A','B'),
    controls = c('C','D'), calc_type = 'log_reg', loci_per_batch = 2)
  expect_error(with_mocked_bindings(.package = 'ModSeqR', .mod_batch_completed = interrupt, invoke_new()), 'interrupted')
  planner <- .mod_batch_plan
  with_mocked_bindings(.package = 'ModSeqR', .mod_batch_plan = function(...) {
    p <- planner(...);p$loci_per_batch <- 1;p
  }, invoke_new())
  expect_equal(DBI::dbGetQuery(con, 'SELECT COUNT(*) n FROM "new"')$n, 15)
  expect_equal(DBI::dbGetQuery(con, 'SELECT COUNT(*) n FROM (SELECT DISTINCT chrom,start,"end" FROM "new")')$n, 15)
})

test_that('exact QC stages duplicate cells once and preserves missing-value policies', {
  td <- withr::local_tempdir();path <- file.path(td, 'qc.mod.db');.stat_fixture(path)
  db <- connect_mod_db(path, memory_limit = '256MB', threads = 1);on.exit(disconnect_mod_db(db))
  con <- .get_con(db)
  set.seed(42);x <- matrix(runif(120), 30, 4);x[c(1, 37, 88)] <- NA
  d <- expand.grid(start = 1:30, sample_name = LETTERS[1:4]);d$chrom <- 'chr1';d$end <- d$start+1
  d$mh_frac <- as.vector(x);d$num_calls <- 20;d$mh_counts <- round(d$mh_frac*20)
  DBI::dbWriteTable(con, 'q', rbind(d, d))
  # Force several complete-locus batches without weakening the actual memory model.
  planner <- .mod_batch_plan
  with_mocked_bindings(.package = 'ModSeqR', .mod_batch_plan = function(...) {
    p <- planner(...);p$loci_per_batch <- 3;p
  }, {
    for (policy in c('mean', 'complete')) {
      a <- .mod_qc_exact(db, 'q', 'mh_frac', missing = policy)
      expect_equal(unname(a$correlation), cor(x, use = 'pairwise.complete.obs'), tolerance = 1e-10)
      expect_equal(a$loci, 30)
      expect_equal(a$used_loci, if (policy == 'mean') 30 else 27)
      expect_equal(a$imputed_values, if (policy == 'mean') 3 else 0)
    }
  })
  calls <- 0;engine <- .mod_qc_exact
  with_mocked_bindings(.package = 'ModSeqR', .mod_qc_exact = function(...) {calls <<- calls+1;engine(...)},
    run_mod_qc(db, input_table = 'q', value = mh_frac, plot = FALSE, mode = 'exact', missing = 'complete'))
  expect_equal(calls, 1)
})
