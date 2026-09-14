# Engineering stress fixture: generated counts, no donor data or inference.
# Usage: Rscript review/scalability/benchmark-dense-windows.R NEW_DIRECTORY [400]
suppressPackageStartupMessages({library(ModSeqR); library(DBI)})
args <- commandArgs(TRUE)
stopifnot(length(args) >= 1)
out <- args[1]
n <- if (length(args) > 1) as.integer(args[2]) else 400L
stopifnot(is.finite(n), n > 0, !dir.exists(out))
dir.create(out, recursive = TRUE)
configure_mod_resources("4GB", r_mb = 64, block_bp = 100000, spill_limit = "4GB")
path <- file.path(out, "dense.mod.db")
con <- dbConnect(duckdb::duckdb(path)); dbDisconnect(con, shutdown = TRUE)
db <- connect_mod_db(path, memory_limit = "256MB", threads = 1,
                     temp_dir = file.path(out, "scratch"))
con <- ModSeqR:::.get_con(db)
# CpGs every two bases with deterministic missingness, variable large coverage,
# and a sparse gap. The view avoids storing duplicate synthetic position rows.
dbExecute(con, sprintf("CREATE VIEW p AS
  SELECT 's' || i::VARCHAR sample_name, 'dense' chrom, j*2 AS start, j*2+1 AS \"end\",
    (1000000 + hash(i,j) %% 100000)::BIGINT num_calls,
    300000::BIGINT m_counts, 100000::BIGINT h_counts, 400000::BIGINT mh_counts,
    (600000 + hash(i,j) %% 100000)::BIGINT c_counts
  FROM range(%d) a(i) CROSS JOIN range(50000) b(j)
  WHERE hash(i,j) %% 11 != 0 AND (j < 17000 OR j >= 19000)", n))
t <- proc.time()[['elapsed']]
summarize_mod_windows(db, input_table = 'p', output_table = 'dense_windows',
                      window_size = 20000, step_size = 10)
seconds <- proc.time()[['elapsed']] - t
dimensions <- dbGetQuery(con, 'SELECT COUNT(*) output_rows,
  COUNT(DISTINCT (sample_name,chrom,start,"end")) unique_rows,
  MAX(num_calls)::DOUBLE max_num_calls FROM dense_windows')
stopifnot(dimensions$output_rows == dimensions$unique_rows,
          dimensions$max_num_calls > .Machine$integer.max)
# An independent direct range join checks boundaries, missing positions, gaps,
# and all count columns at five windows in each of five samples.
selected <- unique(pmin(c(0L,1L, n %/% 2L, n-2L,n-1L),n-1L))
selected <- selected[selected >= 0]
dbWriteTable(con, 'selected_samples', data.frame(sample_name = paste0('s', selected)))
dbExecute(con, 'CREATE TABLE chosen AS SELECT w.* FROM dense_windows w
  JOIN selected_samples s USING(sample_name)
  WHERE w.start IN (0,10,15000,80000,99990)')
metrics <- c('num_calls','m_counts','h_counts','mh_counts','c_counts')
aggregates <- paste(sprintf('SUM(p.%s) AS %s',metrics,metrics),collapse=',')
reference <- dbGetQuery(con,paste('SELECT w.sample_name,w.start,COUNT(*) AS num_sites,',
  aggregates, 'FROM chosen w JOIN p ON p.sample_name=w.sample_name
  AND p.start>=w.start AND p.start<w."end" GROUP BY w.sample_name,w.start
  ORDER BY w.sample_name,w.start'))
observed <- dbGetQuery(con,'SELECT * FROM chosen ORDER BY sample_name,start')
stopifnot(nrow(observed) >= length(selected) * 4, nrow(observed) == nrow(reference))
for (col in c('sample_name','start','num_sites',metrics))
  stopifnot(isTRUE(all.equal(observed[[col]], reference[[col]], check.attributes=FALSE)))
for (label in c('m','h','mh','c'))
  stopifnot(max(abs(observed[[paste0(label,'_frac')]] -
                     as.numeric(reference[[paste0(label,'_counts')]]) /
                     as.numeric(reference$num_calls))) < 1e-12)
write.csv(cbind(samples=n,seconds,dimensions,checked_windows=nrow(observed)),
          file.path(out,'validation.csv'),row.names=FALSE)
saveRDS(get_mod_resources(),file.path(out,'resources.rds'))
disconnect_mod_db(db)
message('PASS: dense windows, unique keys and independent large-count range sums')
