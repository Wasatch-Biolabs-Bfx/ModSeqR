# Run with Rscript review/scalability/validate-recovery.R [installed-library-path].
# Exercises actual PSOCK workers and restart after parent result ingestion.
args <- commandArgs(trailingOnly = TRUE)
if (length(args)) .libPaths(c(args[1], .libPaths()))
library(ModSeqR)
library(DBI)
library(testthat)
td <- tempfile("modseqr-recovery-")
dir.create(td)
path <- file.path(td, "analysis.mod.db")
c <- dbConnect(duckdb::duckdb(path))
d <- expand.grid(sample_name = c("A", "B", "C", "D"), start = 1:12, chrom = c("chr1", "chr2"))
d$end <- d$start + 1L
d$num_calls <- 20L
d$mh_counts <- ifelse(d$sample_name %in% c("A", "B"), 15L, 5L)
dbWriteTable(c, "positions", d)
dbDisconnect(c, shutdown = TRUE)
m <- connect_mod_db(path, memory_limit = "512MB", threads = 2)
for (method in c("log_reg", "beta_bin")) {
  invoke <- function(cores) {
    calc_mod_diff(m,
      input_table = "positions", output_table = paste0(method, cores),
      cases = c("A", "B"), controls = c("C", "D"), calc_type = method, n_cores = cores, loci_per_batch = 3
    )
  }
  invoke(1)
  expect_error(with_mocked_bindings(
    .package = "ModSeqR",
    .mod_batch_completed = function(id, unit) stop("parent interruption"), invoke(2)
  ), "parent interruption")
  runs <- get_mod_run_status(m)
  failed <- runs[runs$status == "failed", ]
  stopifnot(
    nrow(failed) == 1, failed$completed_jobs == 1,
    nrow(dbReadTable(ModSeqR:::.get_con(m), failed$result_table)) == 12
  )
  disconnect_mod_db(m)
  m <- connect_mod_db(path, memory_limit = "512MB", threads = 2)
  invoke(2)
  con <- ModSeqR:::.get_con(m)
  a <- dbReadTable(con, paste0(method, 1))
  b <- dbReadTable(con, paste0(method, 2))
  normalize <- function(x) {
    x <- x[order(x$chrom, x$start), ]
    rownames(x) <- NULL
    x
  }
  stopifnot(isTRUE(all.equal(normalize(a), normalize(b), tolerance = 1e-12)), nrow(b) == 24)
  cat("PARALLEL RECOVERY MATCH:", method, "\n")
}
disconnect_mod_db(m)
unlink(td, recursive = TRUE)
