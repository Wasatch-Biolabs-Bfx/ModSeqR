# Collection must never silently truncate. 1.3.5 capped collection at 100,000 rows by
# default and only printed a message, so code written for earlier versions received
# partial results without noticing.

test_that("default collection returns every row past 100,000", {
  td <- withr::local_tempdir(); db <- .storage_fixture(td); on.exit(disconnect_mod_db(db))
  con <- .get_con(.modhelper_connectDB(db))
  DBI::dbExecute(con, "CREATE TABLE big AS SELECT i AS start, i % 24 AS sample FROM range(150000) t(i)")

  expect_equal(nrow(get_mod_table(db, "big")), 150000)
  out <- run_mod_dplyr(db, "big", function(t) dplyr::distinct(t, sample, start), mode = "collect")
  expect_equal(nrow(out), 150000)
  expect_equal(length(unique(out$sample)), 24)
})

test_that("an explicit max_rows still limits collection", {
  td <- withr::local_tempdir(); db <- .storage_fixture(td); on.exit(disconnect_mod_db(db))
  con <- .get_con(.modhelper_connectDB(db))
  DBI::dbExecute(con, "CREATE TABLE big AS SELECT i AS start FROM range(1000) t(i)")
  expect_message(d <- get_mod_table(db, "big", max_rows = 10), "at most 10 rows")
  expect_equal(nrow(d), 10)
})

test_that("results too large for R still stop with an error rather than truncate", {
  td <- withr::local_tempdir(); db <- .storage_fixture(td); on.exit(disconnect_mod_db(db))
  con <- .get_con(.modhelper_connectDB(db))
  DBI::dbExecute(con, "CREATE TABLE big AS SELECT i AS start FROM range(150000) t(i)")
  expect_error(get_mod_table(db, "big", memory_mb = 1), "buffer allowance")
  expect_error(run_mod_dplyr(db, "big", function(t) t, mode = "collect", memory_mb = 1), "buffer allowance")
})
