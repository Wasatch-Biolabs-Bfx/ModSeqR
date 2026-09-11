# Synthetic storage/cache/QC benchmark; not whole-genome cohort qualification.
# Rscript review/scalability/benchmark-storage-qc.R [installed-library-path]
args <- commandArgs(trailingOnly = TRUE)
if (length(args)) .libPaths(c(args[1], .libPaths()))
library(ModSeqR)
library(DBI)
td <- tempfile("modseqr-storage-benchmark-")
dir.create(td)
rows <- list()
record <- function(step, seconds, observations = NA_real_, bytes = NA_real_) {
  rows[[length(rows) + 1]] <<- data.frame(step = step, seconds = seconds, observations = observations, bytes = bytes)
}
time <- function(expr) unname(system.time(force(expr))["elapsed"])
con <- dbConnect(duckdb::duckdb())
files <- setNames(file.path(td, paste0(LETTERS[1:4], ".ch3")), LETTERS[1:4])
for (f in files) dbExecute(con, sprintf("COPY (SELECT 'r'||i::VARCHAR AS read_id,
  'chr1' AS chrom,(i%%20000)::BIGINT AS start,(i%%20000+1)::BIGINT AS \"end\",
  'CG' query_kmer,CASE WHEN i%%3=0 THEN 'm' ELSE '-' END call_code,
  100 read_length,.99 call_prob,30 base_qual,0 flag FROM range(200000) t(i)) TO %s (FORMAT parquet)", dbQuoteString(con, f)))
dbDisconnect(con, shutdown = TRUE)
for (storage in c("external", "materialized")) {
  seconds <- time(m <- make_mod_db(files, file.path(td, storage), storage = storage, memory_limit = "256MB", threads = 2))
  record(paste0(storage, "_create"), seconds, 800000, file.info(m$db_file)$size)
  if (storage == "external") ext <- m else disconnect_mod_db(m)
}
ext <- summarize_mod_positions(ext, output_table = "warmup")
con <- ModSeqR:::.get_con(ext)
plan <- dbGetQuery(con, "EXPLAIN ANALYZE SELECT SUM(start) FROM calls WHERE sample_name='A'")
writeLines(plan$explain_value, "review/scalability/storage-pruning-plan.txt")
record("positions_build", time(ext <- summarize_mod_positions(ext, output_table = "cached")), 800000)
record("positions_reuse", time(ext <- summarize_mod_positions(ext, output_table = "cached")), 80000)
disconnect_mod_db(ext)
path <- file.path(td, "cohort.mod.db")
con <- dbConnect(duckdb::duckdb(path, config = list(memory_limit = "256MB", threads = "2")))
dbExecute(con, "CREATE TABLE positions AS SELECT 'S'||s::VARCHAR sample_name,'chr1' chrom,
  i::BIGINT AS start,(i+1)::BIGINT AS \"end\",20::BIGINT num_calls,
  (hash(s,i)%1000)/1000.0 mh_frac FROM range(200) a(s) CROSS JOIN range(25000) b(i)")
dbDisconnect(con, shutdown = TRUE)
m <- connect_mod_db(path, memory_limit = "256MB", threads = 2)
record(
  "qc_panel_200_samples", time(panel <- ModSeqR:::.mod_qc_matrix(m, "positions", "mh_frac", memory_mb = 32)),
  length(panel$matrix), as.numeric(object.size(panel$matrix))
)
stopifnot(identical(dim(panel$matrix), c(2300L, 200L)))
record("qc_correlation_200_samples", time(calc_mod_samplecor(m, panel = panel, plot = FALSE)), length(panel$matrix))
record("qc_pca_200_samples", time(plot_mod_pca(m, panel = panel, plot = FALSE)), length(panel$matrix))
record("qc_full_distribution_5m_rows", time(plot_mod_modfrac(m, plot = FALSE)), 5000000)
disconnect_mod_db(m)
write.csv(do.call(rbind, rows), "review/scalability/storage-benchmark.csv", row.names = FALSE)
unlink(td, recursive = TRUE)
