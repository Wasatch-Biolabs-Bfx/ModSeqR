.window_fixture <- function() {
  set.seed(814)
  data.frame(sample_name = sample(c("sample A", "sample B"), 80, TRUE),
    chrom = sample(c("chr1", "scaffold_4"), 80, TRUE),
    start = sample(c(0L, 1L, 5L, 10L, 11L, 19L, 20L, 49L, 80L), 80, TRUE),
    call_code = sample(c("-", "m", "h"), 80, TRUE))
}
.window_db <- function(path, calls = .window_fixture()) {
  c <- DBI::dbConnect(duckdb::duckdb(path))
  DBI::dbWriteTable(c, "custom calls", calls)
  DBI::dbDisconnect(c, shutdown = TRUE)
  connect_mod_db(path, memory_limit = "256MB", threads = 1)
}
.sorted_windows <- function(x) {
  x <- x[order(x$sample_name, x$chrom, x$start), , drop = FALSE]
  rownames(x) <- NULL
  x
}
.window_reference <- function(calls, width, step) {
  rows <- list()
  for (sample in unique(calls$sample_name)) for (chr in unique(calls$chrom)) {
    d <- calls[calls$sample_name == sample & calls$chrom == chr & calls$start >= 0, ]
    if (!nrow(d)) next
    for (start in seq(0, max(d$start), by = step)) {
      w <- d[d$start >= start & d$start < start + width, ]
      if (!nrow(w)) next
      row <- data.frame(sample_name = sample, chrom = chr, start = start, end = start + width,
        num_sites = length(unique(w$start)), num_calls = nrow(w),
        c_counts = sum(w$call_code == "-"), m_counts = sum(w$call_code == "m"),
        h_counts = sum(w$call_code == "h"), mh_counts = sum(w$call_code %in% c("m", "h")))
      for (code in c("c", "m", "h", "mh")) row[[paste0(code, "_frac")]] <- row[[paste0(code, "_counts")]] / nrow(w)
      rows[[length(rows) + 1L]] <- row
    }
  }
  .sorted_windows(do.call(rbind, rows))
}

test_that("window counts match half-open references for arbitrary grids and batches", {
  td <- withr::local_tempdir()
  calls <- .window_fixture()
  db <- .window_db(file.path(td, "grid.mod.db"), calls)
  on.exit(disconnect_mod_db(db))
  for (pair in list(c(10, 5), c(13, 5), c(5, 13), c(1, 1), c(1000, 10))) {
    expected <- .window_reference(calls, pair[1], pair[2])
    for (batch in c(1, 7, 1000)) {
      db <- summarize_mod_windows(db, input_table = "custom calls", output_table = "named windows",
        window_size = pair[1], step_size = pair[2], batch_size = batch, progress = FALSE)
      expect_equal(.sorted_windows(DBI::dbReadTable(.get_con(db), "named windows")), expected)
    }
  }
})

test_that("window restart survives reconnect, keeps previous output and skips completed batches", {
  td <- withr::local_tempdir()
  path <- file.path(td, "restart.mod.db")
  calls <- .window_fixture()
  db <- .window_db(path, calls)
  on.exit(disconnect_mod_db(db))
  DBI::dbWriteTable(.get_con(db), "w", data.frame(previous = 42L))
  expect_error(with_mocked_bindings(.package = "ModSeqR",
    .window_batch_completed = function(...) stop("simulated interruption"),
    summarize_mod_windows(db, input_table = "custom calls", output_table = "w",
      window_size = 13, step_size = 5, batch_size = 1, progress = FALSE)), "simulated interruption")
  status <- get_mod_window_status(db)
  expect_equal(status$status, "failed")
  expect_equal(DBI::dbReadTable(.get_con(db), "w")$previous, 42L)
  stage <- DBI::dbQuoteIdentifier(.get_con(db), status$stage_schema)
  completed <- DBI::dbGetQuery(.get_con(db), paste("SELECT COUNT(*) AS n FROM", paste0(stage, ".jobs"), "WHERE done"))$n
  expect_equal(completed, 1)
  disconnect_mod_db(db)
  db <- connect_mod_db(path, memory_limit = "256MB", threads = 1)
  first_completed <- NULL
  with_mocked_bindings(.package = "ModSeqR",
    .window_batch_completed = function(run_id, partition_id, completed) { if (is.null(first_completed)) first_completed <<- completed },
    summarize_mod_windows(db, input_table = "custom calls", output_table = "w",
      window_size = 13, step_size = 5, batch_size = 1, progress = FALSE))
  expect_equal(first_completed, 2)
  expect_equal(.sorted_windows(DBI::dbReadTable(.get_con(db), "w")), .window_reference(calls, 13, 5))
  status <- get_mod_window_status(db)
  expect_equal(status$status, "complete")
  expect_equal(DBI::dbReadTable(.get_con(db), status$previous_table)$previous, 42L)
})

test_that("an interrupted batch rolls back its data and input changes prevent resume", {
  td <- withr::local_tempdir()
  db <- .window_db(file.path(td, "rollback.mod.db"))
  on.exit(disconnect_mod_db(db))
  original <- .window_insert_batch
  expect_error(with_mocked_bindings(.package = "ModSeqR",
    .window_insert_batch = function(...) { original(...); stop("inside transaction") },
    summarize_mod_windows(db, input_table = "custom calls", batch_size = 1, progress = FALSE)), "inside transaction")
  status <- get_mod_window_status(db)
  expect_equal(nrow(DBI::dbReadTable(.get_con(db), status$result_table)), 0)
  DBI::dbExecute(.get_con(db), 'UPDATE "custom calls" SET call_code = \'a\'')
  expect_error(summarize_mod_windows(db, input_table = "custom calls", batch_size = 1, progress = FALSE), "input contents changed")
})

test_that("sparse gaps are skipped and position-count input agrees with raw calls", {
  td <- withr::local_tempdir()
  d <- data.frame(sample_name = "A", chrom = "large_contig", start = c(0, 1e9), call_code = "m")
  db <- .window_db(file.path(td, "sparse.mod.db"), d)
  on.exit(disconnect_mod_db(db))
  db <- summarize_mod_windows(db, input_table = "custom calls", window_size = 10, step_size = 5, progress = FALSE)
  expect_equal(nrow(DBI::dbReadTable(.get_con(db), "windows")), 3)
  calls <- .window_fixture()
  DBI::dbWriteTable(.get_con(db), "custom calls", calls, overwrite = TRUE)
  DBI::dbExecute(.get_con(db), 'CREATE TABLE positions AS SELECT sample_name, chrom, start,
    COUNT(*) AS num_calls, COUNT(*) FILTER (WHERE call_code = \'-\') AS c_counts,
    COUNT(*) FILTER (WHERE call_code = \'m\') AS m_counts, COUNT(*) FILTER (WHERE call_code = \'h\') AS h_counts,
    COUNT(*) FILTER (WHERE call_code IN (\'m\',\'h\')) AS mh_counts FROM "custom calls" GROUP BY sample_name, chrom, start')
  db <- summarize_mod_windows(db, input_table = "positions", window_size = 13, step_size = 5, progress = FALSE)
  expect_equal(.sorted_windows(DBI::dbReadTable(.get_con(db), "windows")), .window_reference(calls, 13, 5))
  expect_error(summarize_mod_windows(db, input_table = "positions", overwrite = FALSE, progress = FALSE), "Output table exists")
})

test_that("statistical batches retain complete loci and SQL tests do not collect results", {
  td <- withr::local_tempdir()
  db <- .window_db(file.path(td, "diff.mod.db"))
  on.exit(disconnect_mod_db(db))
  d <- expand.grid(sample_name = c("case1", "case2", "ctrl1", "ctrl2"), start = 1:7)
  d$chrom <- "chr1"; d$end <- d$start + 1L; d$num_calls <- 20L
  d$mh_counts <- ifelse(grepl("case", d$sample_name), 15L, 5L)
  DBI::dbWriteTable(.get_con(db), "custom positions", d)
  for (method in c("wilcox", "welch_t", "prop_z", "quasi_bin", "fast_fisher", "r_fisher", "log_reg", "beta_bin")) {
    for (batch in c(1, 100)) {
      calc_mod_diff(db, input_table = "custom positions", output_table = paste0("result ", batch),
        cases = c("case1", "case2"), controls = c("ctrl1", "ctrl2"), calc_type = method, loci_per_batch = batch)
    }
    a <- DBI::dbReadTable(.get_con(db), "result 1"); b <- DBI::dbReadTable(.get_con(db), "result 100")
    expect_equal(a[order(a$start), ], b[order(b$start), ], ignore_attr = TRUE)
    if (method == "log_reg") expect_true(all(is.finite(a$p_val)))
  }
  lazy <- dplyr::tbl(.get_con(db), "custom positions") |>
    dplyr::mutate(exp_group = dplyr::if_else(sample_name %in% c("case1", "case2"), "case", "control")) |>
    dplyr::rename(mod_counts = mh_counts)
  .calc_diff_stream_by_chrom(lazy, .get_con(db), "bounded", "mh", function(slice, gv) {
    input <- dplyr::collect(slice)
    expect_lte(length(unique(input$start)), 2)
    expect_true(all(table(input$start) == 4L))
    .calc_diff_fisher(slice, gv, "fast_fisher")
  }, loci_per_batch = 2)
})

test_that("logistic LRT agrees with R on valid replicated observations", {
  x <- c(16, 14, 4, 6); n <- rep(20, 4); group <- c("case", "case", "control", "control")
  reference <- stats::glm(cbind(x, n - x) ~ group, family = stats::binomial())
  expected <- stats::pchisq(reference$null.deviance - reference$deviance, 1, lower.tail = FALSE)
  expect_equal(.logreg(x/n, n, group), expected, tolerance = 1e-10)
})

test_that("connection registry permits GC and old finalizers cannot remove a new owner", {
  td <- withr::local_tempdir(); path <- file.path(td, "gc.mod.db")
  db <- .window_db(path); key <- normalizePath(path)
  disconnect_mod_db(db)
  local({ owner <- connect_mod_db(path, memory_limit = "256MB", threads = 1) })
  gc(); gc()
  expect_false(exists(key, .active_connections, inherits = FALSE))
  replacement <- connect_mod_db(path, memory_limit = "256MB", threads = 1)
  on.exit(disconnect_mod_db(replacement))
  rm(db); gc()
  expect_true(exists(key, .active_connections, inherits = FALSE))
  expect_true(DBI::dbIsValid(.get_con(replacement)))
})

test_that("resource parsing and absent CPU information have safe defaults", {
  with_mocked_bindings(.package = "parallel", detectCores = function(...) NA_integer_, {
    caps <- .auto_duckdb_resource_caps()
    expect_equal(caps$threads, 1L)
  })
  expect_equal(.mod_memory_bytes("512 MB"), 512e6)
  expect_equal(.mod_memory_bytes("1.5 GiB"), 1.5 * 1024^3)
  expect_error(.mod_memory_bytes("bad"), "Unsupported")
})

test_that("CH3 import maps full paths once and supports files without read positions", {
  td <- withr::local_tempdir(); dir.create(file.path(td, "a")); dir.create(file.path(td, "b"))
  files <- file.path(td, c("a", "b"), "same.ch3")
  con <- DBI::dbConnect(duckdb::duckdb())
  for (f in files) DBI::dbExecute(con, sprintf("COPY (SELECT 'r' read_id, 'chr1' chrom,
    0::BIGINT AS start, 2::BIGINT AS \"end\", 'CG' query_kmer, 'm' call_code,
    100 read_length, 0.99 call_prob, 30 base_qual, 0 flag) TO %s (FORMAT PARQUET)", DBI::dbQuoteString(con, f)))
  DBI::dbDisconnect(con, shutdown = TRUE)
  db <- make_mod_db(setNames(files, c("A", "B")), file.path(td, "import"), memory_limit = "256MB", threads = 1)
  db <- .modhelper_connectDB(db); on.exit(disconnect_mod_db(db))
  expect_equal(sum(db$last_result$n), 2)
  expect_equal(sort(DBI::dbReadTable(.get_con(db), "calls")$sample_name), c("A", "B"))
  expect_error(make_mod_db(c(files[1], files[1]), file.path(td, "duplicates")), "exactly once")
  db <- summarize_mod_positions(db)
  positions <- DBI::dbReadTable(.get_con(db), "positions")
  expect_equal(positions$start, c(0, 0))
  expect_equal(positions$end, c(1, 1))
})

test_that("analysis wrapper honors custom input/output names without mandatory full export", {
  td <- withr::local_tempdir(); db <- .window_db(file.path(td, "wrapper.mod.db"))
  on.exit(disconnect_mod_db(db))
  d <- expand.grid(sample_name = c("case1", "case2", "ctrl1", "ctrl2"), start = 1:3)
  d$chrom <- "chr1"; d$end <- d$start + 1L; d$num_calls <- 20L
  d$mh_counts <- ifelse(grepl("case", d$sample_name), 19L, 1L)
  DBI::dbWriteTable(.get_con(db), "custom positions", d)
  result <- run_mod_analysis(db, out_path = td, input_table = "custom positions", output_table = "custom diff",
    cases = c("case1", "case2"), controls = c("ctrl1", "ctrl2"))
  expect_true(DBI::dbExistsTable(.get_con(db), "custom diff"))
  expect_true(all(file.exists(result$last_result)))
  expect_false(file.exists(file.path(td, "Mod_Diff_Analysis_Results", "All_CpGs.csv")))
})

test_that("a failed differential replacement preserves prior output and custom temp names", {
  td <- withr::local_tempdir(); db <- .window_db(file.path(td, "retain.mod.db"))
  on.exit(disconnect_mod_db(db))
  d <- data.frame(sample_name = c("case", "ctrl"), chrom = "chr1", start = 1L, end = 2L,
    num_calls = 10L, mh_counts = c(9L, 1L))
  DBI::dbWriteTable(.get_con(db), "p", d)
  DBI::dbWriteTable(.get_con(db), "temp_user_output", data.frame(previous = 42L))
  expect_error(calc_mod_diff(db, input_table = "p", output_table = "temp_user_output",
    cases = "case", controls = "ctrl", calc_type = "invalid"), "Unknown")
  expect_equal(DBI::dbReadTable(.get_con(db), "temp_user_output")$previous, 42L)
  calc_mod_diff(db, input_table = "p", output_table = "temp_user_output", cases = "case", controls = "ctrl", resume = FALSE)
  expect_true(DBI::dbExistsTable(.get_con(db), "temp_user_output"))
  expect_equal(nrow(DBI::dbReadTable(.get_con(db), "temp_user_output")), 1L)
})

test_that('large automatic and manual window batches retain integer boundaries', {
  td <- withr::local_tempdir()
  calls <- data.frame(sample_name='A',chrom='chr1',
    start=c(0,99999999,100000000,100000001),call_code=c('m','-','h','m'))
  db <- .window_db(file.path(td,'large-batch.mod.db'),calls)
  on.exit(disconnect_mod_db(db))
  with_mocked_bindings(.package='ModSeqR',.mod_block_bp=function() 1e8,
    .mod_window_batch_size=function(...) 1e5, {
      for(batch in list(NULL,1e5)) {
        summarize_mod_windows(db,input_table='custom calls',output_table='w',
          window_size=1000,step_size=1000,batch_size=batch,use_cache=FALSE,progress=FALSE,reuse=FALSE)
        w <- DBI::dbGetQuery(.get_con(db),'SELECT * FROM w ORDER BY start')
        expect_equal(w$start,c(0,99999000,100000000))
        expect_equal(w$end,w$start+1000)
        expect_equal(w$num_calls,c(1,1,2))
        expect_equal(w$num_sites,c(1,1,2))
        expect_equal(w$mh_counts,c(1,0,2))
      }
    })
})
