test_that("default batches bound both sample-count scans and materialized imports", {
  td <- withr::local_tempdir()
  paths <- file.path(td, paste0(seq_len(35), ".ch3"))
  for (path in paths) .write_test_ch3(path)
  files <- setNames(paths, c(rep("A", 20), rep("B", 14), "empty"))
  con <- DBI::dbConnect(duckdb::duckdb())
  # The last sample has no rows after the requested chromosome filter.
  temp <- file.path(td, "filtered.ch3")
  DBI::dbExecute(con, sprintf("COPY (SELECT * REPLACE('chr2' AS chrom) FROM read_parquet(%s))
    TO %s (FORMAT parquet)", .mod_qs(con, paths[35]), .mod_qs(con, temp)))
  DBI::dbDisconnect(con, shutdown = TRUE)
  unlink(paths[35]); expect_true(file.rename(temp, paths[35]))
  paths <- normalizePath(paths, winslash = "/")
  original <- DBI::dbExecute
  sizes <- integer(); checkpoints <- 0L; cache_settings <- list()
  track <- function(conn, statement, ...) {
    if (grepl("INSERT INTO _modseqr_build_counts", statement, fixed = TRUE) ||
        grepl("INSERT INTO calls", statement, fixed = TRUE)) {
      sizes <<- c(sizes, sum(vapply(paths, function(p) grepl(p, statement, fixed = TRUE), logical(1))))
      cache_settings[[length(cache_settings) + 1L]] <<- DBI::dbGetQuery(conn,
        "SELECT value FROM duckdb_settings() WHERE name IN ('enable_external_file_cache','parquet_metadata_cache')")$value
    }
    if (identical(statement, "CHECKPOINT")) checkpoints <<- checkpoints + 1L
    original(conn, statement, ...)
  }
  external <- with_mocked_bindings(.package = "DBI", dbExecute = track,
    make_mod_db(files, file.path(td, "external"), chrom = "chr1", memory_limit = "256MB", threads = 1))
  on.exit(disconnect_mod_db(external))
  expect_equal(sizes, c(32, 3))
  expect_equal(external$last_result$sample_name, c("A", "B"))
  expect_equal(as.numeric(external$last_result$n), c(400, 280))
  expect_true(all(unlist(cache_settings) == "false"))
  sizes <- integer(); cache_settings <- list()
  materialized <- with_mocked_bindings(.package = "DBI", dbExecute = track,
    make_mod_db(files, file.path(td, "materialized"), chrom = "chr1", storage = "materialized",
                memory_limit = "256MB", threads = 1))
  on.exit(disconnect_mod_db(materialized), add = TRUE)
  expect_equal(sizes, c(32, 3))
  expect_equal(checkpoints, 2)
  expect_true(all(unlist(cache_settings) == "false"))
  external <- .modhelper_connectDB(external); materialized <- .modhelper_connectDB(materialized)
  # The transient cache policy must not affect a subsequent analysis engine.
  cache <- DBI::dbGetQuery(.get_con(external),
       "SELECT value FROM duckdb_settings() WHERE name='enable_external_file_cache'")$value
  expect_true(!length(cache) || cache == "true")
  order_rows <- function(x) x[order(x$sample_name, x$start), ]
  expect_equal(order_rows(DBI::dbReadTable(.get_con(external), "calls")),
               order_rows(DBI::dbReadTable(.get_con(materialized), "calls")), ignore_attr = TRUE)
})

test_that("batched materialization widens legacy column types across file boundaries", {
  td <- withr::local_tempdir()
  a <- file.path(td, "a.ch3"); b <- file.path(td, "b.ch3")
  .write_test_ch3(a)
  con <- DBI::dbConnect(duckdb::duckdb())
  DBI::dbExecute(con, sprintf("COPY (SELECT chrom,read_id,* EXCLUDE(chrom,read_id)
    REPLACE(16.5::DOUBLE AS base_qual) FROM read_parquet(%s)) TO %s (FORMAT parquet)",
    .mod_qs(con, a), .mod_qs(con, b)))
  DBI::dbDisconnect(con, shutdown = TRUE)
  db <- make_mod_db(c(A = a, B = b), file.path(td, "wide"), storage = "materialized",
                    batch_size = 1, memory_limit = "256MB", threads = 1)
  db <- .modhelper_connectDB(db); on.exit(disconnect_mod_db(db))
  result <- DBI::dbGetQuery(.get_con(db), "SELECT DISTINCT sample_name,base_qual FROM calls ORDER BY 1")
  expect_equal(result$base_qual, c(30, 16.5))
  expect_equal(as.numeric(db$last_result$n), c(20, 20))
})

test_that("older Parquet metadata can infer projected types one file at a time", {
  td <- withr::local_tempdir()
  a <- file.path(td, "a.ch3"); .write_test_ch3(a)
  original <- DBI::dbGetQuery
  db <- with_mocked_bindings(.package = "DBI", dbGetQuery = function(conn, statement, ...) {
    result <- original(conn, statement, ...)
    if (grepl("parquet_schema", statement, fixed = TRUE)) result$duckdb_type <- NULL
    result
  }, make_mod_db(c(A = a), file.path(td, "compat"), storage = "materialized",
                 batch_size = 1, memory_limit = "256MB", threads = 1))
  on.exit(disconnect_mod_db(db))
  expect_equal(as.numeric(db$last_result$n), 20)
})

test_that("invalid file-batch sizes are rejected rather than truncated", {
  td <- withr::local_tempdir()
  a <- file.path(td, "a.ch3"); .write_test_ch3(a)
  for (size in list(0, -1, 1.5, NA_real_, Inf, c(1, 2))) {
    expect_error(make_mod_db(c(A = a), file.path(td, "invalid"), batch_size = size), "batch_size must be an integer")
  }
})

test_that("external creation can skip checksum reads while retaining metadata checks", {
  td <- withr::local_tempdir()
  path <- file.path(td, "a.ch3"); .write_test_ch3(path)
  db <- with_mocked_bindings(.package = "tools", md5sum = function(...) stop("Unexpected checksum read"),
    make_mod_db(c(A = path), file.path(td, "no-checksum"), checksum = FALSE,
                memory_limit = "256MB", threads = 1))
  on.exit(disconnect_mod_db(db))
  expect_equal(as.numeric(db$last_result$n), 20)
  sources <- get_mod_sources(db)
  expect_true(all(is.na(sources$checksum)))
  expect_true(all(sources$available)); expect_false(any(sources$changed))
  with_mocked_bindings(.package = "tools", md5sum = function(...) stop("Unexpected checksum read"), {
    expect_error(get_mod_sources(db, verify_checksum = TRUE), "No stored checksum baseline")
    expect_error(refresh_mod_sources(db), "No stored checksum baseline")
  })
  # Explicit acceptance establishes a baseline and marks prior dependencies stale.
  db <- refresh_mod_sources(db, accept_changes = TRUE)
  expect_false(anyNA(get_mod_sources(db, verify_checksum = TRUE)$checksum))
  # Skipping checksums must not disable ordinary source-change detection.
  sources <- get_mod_sources(db)
  Sys.setFileTime(path, as.POSIXct(sources$mtime[1] + 10, origin = "1970-01-01"))
  expect_error(ModSeqR:::.mod_assert_sources(.get_con(db)), "External CH3 files changed")
})
