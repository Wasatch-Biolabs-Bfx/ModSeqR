# plot_mod_cov() bins coverage on a chosen scale; the axis stays labeled in reads.

.cov_fixture <- function(td) {
  db <- .modhelper_connectDB(.storage_fixture(td)); con <- .get_con(db)
  # Mostly 1-3 reads with a long tail and one zero, like real per-position coverage.
  DBI::dbExecute(con, "CREATE TABLE cov AS SELECT CASE WHEN i = 0 THEN 0 WHEN i % 1000 = 0 THEN 2000
    WHEN i % 100 = 0 THEN 150 ELSE 1 + i % 3 END AS num_calls FROM range(10000) t(i)")
  db
}

test_that("log10 is the default and bins on log10 coverage", {
  td <- withr::local_tempdir(); db <- .cov_fixture(td); on.exit(disconnect_mod_db(db))
  expect_message(res <- plot_mod_cov(db, "cov", plot = FALSE)$last_result, "cannot be shown on the log10 scale")
  expect_equal(res$scale, "log10")
  expect_equal(res$excluded_from_bins, 1)                  # the single zero
  expect_equal(sum(res$bins$n), 9999)
  expect_equal(range(res$bins$mid), c(0, log10(2000)), tolerance = 0.02)
  expect_equal(res$summary$maximum, 2000)                  # summary stays in reads
})

test_that("linear and sqrt scales bin every observation", {
  td <- withr::local_tempdir(); db <- .cov_fixture(td); on.exit(disconnect_mod_db(db))
  lin <- plot_mod_cov(db, "cov", plot = FALSE, scale = "linear")$last_result
  expect_equal(sum(lin$bins$n), 10000)
  expect_equal(lin$excluded_from_bins, 0)
  expect_equal(max(lin$bins$mid), 2000, tolerance = 2000 / 80)
  sq <- plot_mod_cov(db, "cov", plot = FALSE, scale = "sqrt")$last_result
  expect_equal(sum(sq$bins$n), 10000)
  expect_equal(max(sq$bins$mid), sqrt(2000), tolerance = sqrt(2000) / 80)
})

test_that("each scale has its own cache entry and plots label reads", {
  td <- withr::local_tempdir(); db <- .cov_fixture(td); on.exit(disconnect_mod_db(db))
  log_first <- suppressMessages(plot_mod_cov(db, "cov", plot = FALSE)$last_result)
  lin <- plot_mod_cov(db, "cov", plot = FALSE, scale = "linear")$last_result
  expect_false(lin$cache$reused)
  expect_true(suppressMessages(plot_mod_cov(db, "cov", plot = FALSE)$last_result)$cache$reused)

  pdf(NULL); on.exit(dev.off(), add = TRUE)
  p <- suppressMessages(plot_mod_cov(db, "cov", count_scale = "log10")$last_result)
  expect_s3_class(p, "ggplot")
  built <- ggplot2::ggplot_build(p)
  labels <- built$layout$panel_params[[1]]$x$get_labels()
  expect_true(all(c("1", "10", "100", "1,000") %in% labels))
  expect_true(all(is.finite(built$data[[1]]$ymin)))       # log count axis has a finite baseline
  expect_error(plot_mod_cov(db, "cov", scale = "cube"), "should be one of")
})
