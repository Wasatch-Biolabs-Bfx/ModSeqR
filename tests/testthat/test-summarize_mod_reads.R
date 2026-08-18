# Tests for summarize_mod_reads()
#
# Regression coverage for two defects in the region-restricted path:
#   1. Regions wider than a 10-kb bucket lost every call past the boundary, because
#      each region was assigned the single bucket of its own start coordinate while
#      the join keyed on the bucket of the CALL.
#   2. Reads were keyed by read_id alone, which both merged same-read_id reads from
#      different samples (read_id is truncated to 12 chars by short_ids) and merged
#      the separate alignment blocks of a chimeric read into one row.

.mk_db_obj <- function(con, dbfile) {
  env        <- new.env(parent = emptyenv())
  env$con    <- con
  env$db_key <- normalizePath(dbfile, mustWork = FALSE)
  obj <- list(
    db_file       = dbfile,
    current_table = NULL,
    last_result   = NULL,
    config        = list(memory_limit = NULL, temp_dir = NULL, threads = NULL),
    .conn_env     = env
  )
  class(obj) <- "mod_db"
  obj
}

# One row per CpG call. `starts` are the CpG start coordinates.
.calls <- function(sample_name, read_id, chrom, starts, call_code = "m",
                   read_length = 500L, flag = 0L) {
  data.frame(
    sample_name = sample_name,
    read_id     = read_id,
    chrom       = chrom,
    start       = as.integer(starts),
    end         = as.integer(starts) + 2L,
    call_code   = rep_len(call_code, length(starts)),
    read_length = as.integer(read_length),
    flag        = as.integer(flag),
    stringsAsFactors = FALSE
  )
}

# Runs summarize_mod_reads against an in-memory fixture and returns the reads table.
.run_smr <- function(calls_df, regions_df, tmpdir, ...) {
  dbfile <- file.path(tmpdir, paste0("t", sample.int(1e6, 1), ".mod.db"))
  con    <- DBI::dbConnect(duckdb::duckdb(dbfile))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbWriteTable(con, "calls", calls_df)

  regions_file <- file.path(tmpdir, paste0("r", sample.int(1e6, 1), ".csv"))
  utils::write.csv(regions_df, regions_file, row.names = FALSE)

  testthat::with_mocked_bindings(.package = "ModSeqR",
    .modhelper_connectDB = function(x) x,
    .modhelper_cleanup   = function(x) x,
    summarize_mod_reads(.mk_db_obj(con, dbfile),
                        regions_table = regions_file, ...)
  )
  dplyr::tbl(con, "reads") |> dplyr::collect() |> as.data.frame()
}


test_that("a region spanning a 10-kb boundary keeps calls on both sides", {
  skip_if_not_installed("duckdb"); skip_if_not_installed("dplyr")
  tmpdir <- withr::local_tempdir()

  # Region 9,500-11,000 covers buckets 0 and 1. Two calls sit in bucket 0 and
  # three in bucket 1; before the fix only the two in the region's own bucket
  # survived -- a plausible-looking but short count, which is why this went
  # unnoticed.
  starts  <- c(9600L, 9800L, 10200L, 10400L, 10800L)
  calls   <- .calls("s1", "r1", "chr1", starts)
  regions <- data.frame(chrom = "chr1", start = 9500L, end = 11000L)

  res <- .run_smr(calls, regions, tmpdir, min_CGs = 1, min_length = 100)

  expect_equal(nrow(res), 1L)
  expect_equal(res$total_calls, length(starts))          # 5, not 2
  expect_equal(res$first_cpg_pos, min(starts))
  expect_equal(res$last_cpg_pos,  max(starts) + 2L)
})

test_that("a region spanning many buckets keeps every call and duplicates none", {
  skip_if_not_installed("duckdb"); skip_if_not_installed("dplyr")
  tmpdir <- withr::local_tempdir()

  # 45 kb wide: five buckets, one call in each.
  starts  <- c(1000L, 12000L, 23000L, 34000L, 44000L)
  calls   <- .calls("s1", "r1", "chr1", starts)
  regions <- data.frame(chrom = "chr1", start = 500L, end = 45000L)

  res <- .run_smr(calls, regions, tmpdir, min_CGs = 1, min_length = 100)

  expect_equal(nrow(res), 1L)
  expect_equal(res$total_calls, 5L)   # exploding the region must not double-count
})

test_that("a region inside one bucket is unaffected", {
  skip_if_not_installed("duckdb"); skip_if_not_installed("dplyr")
  tmpdir <- withr::local_tempdir()

  starts  <- c(12100L, 12300L, 12500L, 12700L, 12900L)
  calls   <- .calls("s1", "r1", "chr1", starts)
  regions <- data.frame(chrom = "chr1", start = 12000L, end = 13000L)

  res <- .run_smr(calls, regions, tmpdir, min_CGs = 1, min_length = 100)

  expect_equal(nrow(res), 1L)
  expect_equal(res$total_calls, 5L)
})

test_that("calls outside the region are still excluded", {
  skip_if_not_installed("duckdb"); skip_if_not_installed("dplyr")
  tmpdir <- withr::local_tempdir()

  # Only the middle three fall inside 9,500-11,000.
  calls   <- .calls("s1", "r1", "chr1", c(9000L, 9600L, 10400L, 10800L, 11500L))
  regions <- data.frame(chrom = "chr1", start = 9500L, end = 11000L)

  res <- .run_smr(calls, regions, tmpdir, min_CGs = 1, min_length = 100)

  expect_equal(nrow(res), 1L)
  expect_equal(res$total_calls, 3L)
})

test_that("boundary-exact and one-bp regions behave", {
  skip_if_not_installed("duckdb"); skip_if_not_installed("dplyr")
  tmpdir <- withr::local_tempdir()

  # Region ends exactly on a bucket boundary; the call AT the boundary is inside
  # (the join predicate is c.start <= k.end).
  calls   <- .calls("s1", "r1", "chr1", c(9800L, 10000L, 10200L))
  regions <- data.frame(chrom = "chr1", start = 9700L, end = 10000L)
  res <- .run_smr(calls, regions, tmpdir, min_CGs = 1, min_length = 100)
  expect_equal(res$total_calls, 2L)

  # One-bp region matching a single call.
  calls2   <- .calls("s2", "r2", "chr1", c(20000L, 20002L))
  regions2 <- data.frame(chrom = "chr1", start = 20000L, end = 20000L)
  res2 <- .run_smr(calls2, regions2, tmpdir, min_CGs = 1, min_length = 100)
  expect_equal(res2$total_calls, 1L)
})

test_that("the same read_id in two samples stays two reads", {
  skip_if_not_installed("duckdb"); skip_if_not_installed("dplyr")
  tmpdir <- withr::local_tempdir()

  # read_id is truncated to 12 chars upstream, so cross-sample collisions happen.
  calls <- rbind(
    .calls("sampleA", "dup000000001", "chr1", c(12100L, 12300L, 12500L)),
    .calls("sampleB", "dup000000001", "chr1", c(12100L, 12300L, 12500L, 12700L))
  )
  regions <- data.frame(chrom = "chr1", start = 12000L, end = 13000L)

  res <- .run_smr(calls, regions, tmpdir, min_CGs = 1, min_length = 100)
  res <- res[order(res$sample_name), ]

  expect_equal(nrow(res), 2L)
  expect_equal(res$sample_name, c("sampleA", "sampleB"))
  expect_equal(res$total_calls, c(3L, 4L))
})

test_that("a supplementary alignment is summarized as its own read", {
  skip_if_not_installed("duckdb"); skip_if_not_installed("dplyr")
  tmpdir <- withr::local_tempdir()

  # One molecule, two alignment blocks on different chromosomes. Merging them
  # would average mh_frac across unrelated loci and stretch first/last_cpg_pos
  # across the gap.
  calls <- rbind(
    .calls("s1", "chim00000001", "chr1", c(12100L, 12300L, 12500L),
           call_code = "m", flag = 0L),
    .calls("s1", "chim00000001", "chr2", c(12100L, 12300L, 12500L),
           call_code = "-", flag = 2048L)
  )
  regions <- data.frame(chrom = c("chr1", "chr2"), start = 12000L, end = 13000L)

  res <- .run_smr(calls, regions, tmpdir, min_CGs = 1, min_length = 100)
  res <- res[order(res$chrom), ]

  expect_equal(nrow(res), 2L)
  expect_equal(res$chrom, c("chr1", "chr2"))
  expect_equal(res$total_calls, c(3L, 3L))
  expect_equal(res$mh_frac, c(1, 0))   # not the merged 0.5
})

test_that("opposite-strand blocks of one read on one chromosome stay separate", {
  skip_if_not_installed("duckdb"); skip_if_not_installed("dplyr")
  tmpdir <- withr::local_tempdir()

  calls <- rbind(
    .calls("s1", "chim00000002", "chr1", c(12100L, 12300L, 12500L),
           call_code = "m", flag = 0L),
    .calls("s1", "chim00000002", "chr1", c(52100L, 52300L, 52500L),
           call_code = "-", flag = 16L)
  )
  regions <- data.frame(chrom = "chr1", start = c(12000L, 52000L),
                        end = c(13000L, 53000L))

  res <- .run_smr(calls, regions, tmpdir, min_CGs = 1, min_length = 100)
  res <- res[order(res$first_cpg_pos), ]

  expect_equal(nrow(res), 2L)
  expect_equal(res$total_calls, c(3L, 3L))
  expect_equal(res$mh_frac, c(1, 0))
})

test_that("a calls table without a flag column still works", {
  skip_if_not_installed("duckdb"); skip_if_not_installed("dplyr")
  tmpdir <- withr::local_tempdir()

  # flag is optional: summarize_mod_reads documents only read_id/sample_name/
  # chrom/start/end as required, so a hand-made subset table must not break.
  calls   <- .calls("s1", "r1", "chr1", c(12100L, 12300L, 12500L))
  calls$flag <- NULL
  regions <- data.frame(chrom = "chr1", start = 12000L, end = 13000L)

  res <- .run_smr(calls, regions, tmpdir, min_CGs = 1, min_length = 100)
  expect_equal(nrow(res), 1L)
  expect_equal(res$total_calls, 3L)
})

test_that("malformed regions with end < start are rejected", {
  skip_if_not_installed("duckdb"); skip_if_not_installed("dplyr")
  tmpdir <- withr::local_tempdir()

  calls   <- .calls("s1", "r1", "chr1", c(12100L, 12300L))
  regions <- data.frame(chrom = "chr1", start = 13000L, end = 12000L)

  expect_error(
    .run_smr(calls, regions, tmpdir, min_CGs = 1, min_length = 100),
    "end < start"
  )
})
