test_that('distribution caches survive reconnect and validate measured content', {
  td <- withr::local_tempdir(); path <- file.path(td, 'qc.mod.db'); .stat_fixture(path)
  db <- connect_mod_db(path, memory_limit = '256MB', threads = 1)
  on.exit(disconnect_mod_db(db)); con <- .get_con(db)
  DBI::dbExecute(con, 'ALTER TABLE p ADD COLUMN mh_frac DOUBLE')
  DBI::dbExecute(con, 'UPDATE p SET mh_frac=mh_counts*1.0/num_calls')
  first <- plot_mod_modfrac(db, 'p', plot = FALSE)$last_result
  expect_false(first$cache$reused)
  disconnect_mod_db(db)
  db <- connect_mod_db(path, memory_limit = '256MB', threads = 1); con <- .get_con(db)
  second <- plot_mod_modfrac(db, 'p', plot = FALSE)$last_result
  expect_true(second$cache$reused)
  expect_identical(first[c('summary','quantiles','bins')], second[c('summary','quantiles','bins')])
  # A change to an unrelated column cannot change this distribution.
  DBI::dbExecute(con, 'UPDATE p SET num_calls=num_calls+1')
  expect_true(plot_mod_modfrac(db, 'p', plot = FALSE)$last_result$cache$reused)
  DBI::dbExecute(con, 'UPDATE p SET mh_frac=0.123 WHERE start=1')
  changed <- plot_mod_modfrac(db, 'p', plot = FALSE)$last_result
  expect_false(changed$cache$reused)
  expect_false(identical(changed$summary, first$summary))
  fresh <- plot_mod_modfrac(db, 'p', plot = FALSE, cache = FALSE)$last_result
  expect_equal(changed[c('summary','quantiles','bins')], fresh[c('summary','quantiles','bins')])
  # Corrupt stored summaries are replaced, never silently trusted.
  DBI::dbExecute(con, paste('DELETE FROM', .mod_qi(con, changed$cache$table)))
  expect_false(plot_mod_modfrac(db, 'p', plot = FALSE)$last_result$cache$reused)
})

test_that('explicit versions avoid source scans and sampled distributions are fresh', {
  td <- withr::local_tempdir(); db <- .modhelper_connectDB(.storage_fixture(td))
  on.exit(disconnect_mod_db(db)); con <- .get_con(db)
  DBI::dbExecute(con, 'CREATE TABLE q AS SELECT i AS num_calls FROM range(100) t(i)')
  first <- plot_mod_cov(db, 'q', plot = FALSE, cache_version = 'v1')$last_result
  original <- .mod_fingerprint
  with_mocked_bindings(.package = 'ModSeqR', .mod_fingerprint = function(con, query) {
    if (grepl('FROM "q"', query, fixed = TRUE)) stop('source was scanned')
    original(con, query)
  }, {
    second <- plot_mod_cov(db, 'q', plot = FALSE, cache_version = 'v1')$last_result
    expect_true(second$cache$reused)
    expect_identical(first$bins, second$bins)
  })
  expect_false(plot_mod_cov(db, 'q', plot = FALSE, cache_version = 'v2')$last_result$cache$reused)
  before <- nrow(get_mod_run_status(db))
  sampled <- plot_mod_cov(db, 'q', plot = FALSE, max_rows = 10, cache_version = 'v1')$last_result
  expect_equal(sampled$summary$n, 10)
  expect_null(sampled$cache)
  expect_equal(nrow(get_mod_run_status(db)), before)
  DBI::dbExecute(con, 'CREATE TABLE edge AS SELECT * FROM (VALUES (NULL),(\'NaN\'::DOUBLE),(\'Infinity\'::DOUBLE),(2),(2)) t(num_calls)')
  edge <- plot_mod_cov(db, 'edge', plot = FALSE)$last_result
  expect_equal(edge$summary$n, 2)
  expect_equal(sum(edge$bins$n), 2)
  expect_equal(edge$summary$sd, 0)
  expect_error(plot_mod_cov(db, 'q', cache_version = ''), 'cache_version')
  expect_error(plot_mod_cov(db, 'q', cache = NA), 'cache')
})
