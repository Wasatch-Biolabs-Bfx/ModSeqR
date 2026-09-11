.write_test_ch3 <- function(file, offset = 0) {
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbExecute(con, sprintf("COPY (SELECT 'read' AS read_id,'chr1' AS chrom,i::BIGINT AS start,
    (i+1)::BIGINT AS \"end\",'CG' AS query_kmer,CASE WHEN (i+%s)%%2=0 THEN 'm' ELSE '-' END AS call_code,
    100 AS read_length,.99 AS call_prob,30 AS base_qual,0 AS flag FROM range(20) t(i)) TO %s (FORMAT parquet)", offset, DBI::dbQuoteString(con, file)))
}
.storage_fixture <- function(td, storage = "external") {
  files <- file.path(td, c("a.ch3", "b.ch3"))
  for (f in files) .write_test_ch3(f)
  make_mod_db(setNames(files, c("A", "B")), file.path(td, paste0(storage, ".mod.db")), storage = storage, memory_limit = "256MB", threads = 1)
}
.stat_fixture <- function(path) {
  con <- DBI::dbConnect(duckdb::duckdb(path))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  d <- expand.grid(sample_name = c("A", "B", "C", "D"), start = 1:15, stringsAsFactors = FALSE)
  d$chrom <- ifelse(d$start < 9, "chr1", "chr2")
  d$end <- d$start + 1L
  d$num_calls <- 20L
  d$mh_counts <- ifelse(d$sample_name %in% c("A", "B"), 12L, 8L)
  DBI::dbWriteTable(con, "p", d)
}
