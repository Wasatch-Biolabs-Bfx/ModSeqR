test_that("schema checks stay bounded and identical schemas use the streaming reader", {
  td <- withr::local_tempdir()
  files <- file.path(td, paste0(seq_len(5), ".ch3"))
  for (f in files) .write_test_ch3(f)
  con <- DBI::dbConnect(duckdb::duckdb(config = list(memory_limit = "256MB", threads = "1")))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  original <- DBI::dbGetQuery
  sizes <- integer()
  result <- with_mocked_bindings(.package = "DBI", dbGetQuery = function(conn, statement, ...) {
    if (grepl("parquet_schema", statement, fixed = TRUE)) {
      sizes <<- c(sizes, sum(vapply(files, function(f) grepl(f, statement, fixed = TRUE), logical(1))))
    }
    original(conn, statement, ...)
  }, .mod_source_schema(con, files, batch_size = 2L))
  expect_identical(sizes, c(2L, 2L, 1L))
  expect_true(result$homogeneous)
  expect_false(result$has_read_position)
  db <- make_mod_db(setNames(files, paste0("S", seq_along(files))), file.path(td, "external"),
                    batch_size = 2L, memory_limit = "256MB", threads = 1)
  db <- .modhelper_connectDB(db)
  expect_false(DBI::dbReadTable(.get_con(db), "_modseqr_source_settings")$union_by_name)
  expect_equal(as.numeric(db$last_result$n), rep(20, 5))
  path <- db$db_file
  disconnect_mod_db(db)
  db <- connect_mod_db(path, memory_limit = "256MB", threads = 1)
  on.exit(disconnect_mod_db(db), add = TRUE)
  expect_equal(as.numeric(DBI::dbGetQuery(.get_con(db), "SELECT COUNT(*) n FROM calls")$n), 100)
})

test_that("mixed schemas keep name matching and the optional read-position policy", {
  td <- withr::local_tempdir()
  a <- file.path(td, "a.ch3"); b <- file.path(td, "b.ch3")
  .write_test_ch3(a)
  con <- DBI::dbConnect(duckdb::duckdb())
  # Reorder equal-typed fields and add an optional field: positional matching
  # would silently swap read_id and chrom if schema compatibility were wrong.
  DBI::dbExecute(con, sprintf("COPY (SELECT chrom,read_id,* EXCLUDE(chrom,read_id),7 read_position
    FROM read_parquet(%s)) TO %s (FORMAT parquet)", DBI::dbQuoteString(con, a), DBI::dbQuoteString(con, b)))
  DBI::dbDisconnect(con, shutdown = TRUE)
  db <- make_mod_db(c(A = a, B = b), file.path(td, "mixed"), batch_size = 1,
                    memory_limit = "256MB", threads = 1)
  db <- .modhelper_connectDB(db); on.exit(disconnect_mod_db(db))
  calls <- DBI::dbReadTable(.get_con(db), "calls")
  expect_true(DBI::dbReadTable(.get_con(db), "_modseqr_source_settings")$union_by_name)
  expect_false("read_position" %in% names(calls))
  expect_true(all(calls$chrom == "chr1" & calls$read_id == "read"))
  other <- make_mod_db(c(A = a, B = b), file.path(td, "materialized"), storage = "materialized",
                       batch_size = 1, memory_limit = "256MB", threads = 1)
  other <- .modhelper_connectDB(other); on.exit(disconnect_mod_db(other), add = TRUE)
  expected <- DBI::dbReadTable(.get_con(other), "calls")
  expect_equal(calls[order(calls$sample_name, calls$start), ],
               expected[order(expected$sample_name, expected$start), ], ignore_attr = TRUE)
})

test_that("adding and accepting changed sources revalidates positional compatibility", {
  td <- withr::local_tempdir()
  a <- file.path(td, "a.ch3"); b <- file.path(td, "b.ch3")
  .write_test_ch3(a)
  db <- make_mod_db(c(A = a), file.path(td, "cohort"), memory_limit = "256MB", threads = 1)
  db <- .modhelper_connectDB(db); on.exit(disconnect_mod_db(db))
  con <- .get_con(db)
  DBI::dbExecute(con, sprintf("COPY (SELECT chrom,read_id,* EXCLUDE(chrom,read_id)
    FROM read_parquet(%s)) TO %s (FORMAT parquet)", .mod_qs(con, a), .mod_qs(con, b)))
  add_mod_samples(db, c(B = b))
  expect_true(DBI::dbReadTable(con, "_modseqr_source_settings")$union_by_name)
  expect_equal(as.numeric(DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM calls WHERE chrom='chr1' AND read_id='read'")$n), 40)
  unlink(b)
  DBI::dbExecute(con, sprintf("COPY (SELECT * REPLACE('chr2' AS chrom) FROM read_parquet(%s))
    TO %s (FORMAT parquet)", .mod_qs(con, a), .mod_qs(con, b)))
  refresh_mod_sources(db, accept_changes = TRUE)
  expect_false(DBI::dbReadTable(con, "_modseqr_source_settings")$union_by_name)
  expect_equal(as.numeric(DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM calls")$n), 40)
  expect_equal(as.numeric(DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM calls WHERE chrom='chr2'")$n), 20)
})

test_that("standard CH3 files use a declared name-keyed schema without field IDs", {
  td <- withr::local_tempdir()
  a <- file.path(td, "a.ch3"); b <- file.path(td, "b.ch3")
  con <- DBI::dbConnect(duckdb::duckdb())
  DBI::dbExecute(con, sprintf("COPY (SELECT 'r' read_id,'chr1' chrom,1::BIGINT AS start,2::BIGINT AS \"end\",
    3::BIGINT read_position,'CG' query_kmer,'m' call_code,100::BIGINT read_length,
    .99::DOUBLE call_prob,30::BIGINT base_qual,0::BIGINT flag) TO %s (FORMAT parquet)", .mod_qs(con, a)))
  DBI::dbExecute(con, sprintf("COPY (SELECT chrom,read_id,* EXCLUDE(chrom,read_id),TRUE extra
    FROM read_parquet(%s)) TO %s (FORMAT parquet)", .mod_qs(con, a), .mod_qs(con, b)))
  DBI::dbDisconnect(con, shutdown = TRUE)
  db <- make_mod_db(c(A = a, B = b), file.path(td, "standard"), batch_size = 1,
                    memory_limit = "256MB", threads = 1)
  db <- .modhelper_connectDB(db); on.exit(disconnect_mod_db(db))
  settings <- DBI::dbReadTable(.get_con(db), "_modseqr_source_settings")
  expect_match(settings$reader_schema, "MAP")
  expect_true(settings$union_by_name) # reordered inputs would require inference otherwise
  calls <- DBI::dbReadTable(.get_con(db), "calls")
  expect_equal(nrow(calls), 2)
  expect_true(all(calls$chrom == "chr1" & calls$read_id == "r"))
  expect_equal(as.numeric(calls$read_position), c(3, 3))
  disconnect_mod_db(db)
  db <- connect_mod_db(file.path(td, "standard.mod.db"), memory_limit = "256MB", threads = 1)
  expect_equal(as.numeric(DBI::dbGetQuery(.get_con(db), "SELECT COUNT(*) n FROM calls WHERE chrom='chr1'")$n), 2)
})
