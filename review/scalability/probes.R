# Small diagnostic probes for the scalability review, not production benchmarks.
# Usage: R_LIBS=<library containing reviewed integration commit> Rscript probes.R
# All databases and synthetic inputs are created under tempdir().
suppressPackageStartupMessages({library(ModSeqR); library(DBI); library(dplyr)})
cat("R:", R.version.string, "\nModSeqR:", as.character(packageVersion("ModSeqR")),
    "\nDuckDB R:", as.character(packageVersion("duckdb")), "\n")
work <- tempfile("modseqr-probes-")
dir.create(work)
con <- dbConnect(duckdb::duckdb(file.path(work, "probes.duckdb"),
  config=list(memory_limit="512MB", threads="2", temp_directory=file.path(work,"spill"))))
q <- function(sql) dbGetQuery(con, sql)
exec <- function(sql) invisible(dbExecute(con, sql))
show_probe <- function(label, fun) {
  cat("\nPROBE:", label, "\n")
  tryCatch(fun(), error=function(e) cat("ERROR:", conditionMessage(e), "\n"))
}
show_probe("sample validation transfers repeated names", function() {
  exec("CREATE TABLE repeated AS SELECT 's' || (i % 200)::VARCHAR sample_name FROM range(1000000) t(i)")
  x <- tbl(con, "repeated")
  all_names <- pull(x, sample_name)
  distinct_names <- pull(distinct(x, sample_name), sample_name)
  print(data.frame(method=c("pull_then_unique", "distinct_then_pull"),
                   rows_transferred=c(length(all_names),length(distinct_names)),
                   R_vector_bytes=c(as.numeric(object.size(all_names)),as.numeric(object.size(distinct_names)))))
  stopifnot(setequal(unique(all_names), distinct_names))
})
show_probe("window expansion and exact rolling-bin alternative on aligned fixture", function() {
  exec("CREATE TABLE pos AS SELECT s AS sample_id, 1001 + 10*j AS start, 10 + j%7 AS num_calls, j%5 AS m_counts FROM range(20) a(s) CROSS JOIN range(5000) b(j)")
  old <- "SELECT sample_id, start - ((start-o)%1000) AS win_start, count(*) AS num_sites, sum(num_calls) AS num_calls, sum(m_counts) AS m_counts FROM pos CROSS JOIN range(1,1000,10) r(o) GROUP BY sample_id, win_start"
  rolling <- "SELECT sample_id, start AS win_start, count(*) OVER w AS num_sites, sum(num_calls) OVER w AS num_calls, sum(m_counts) OVER w AS m_counts FROM pos WINDOW w AS (PARTITION BY sample_id ORDER BY start RANGE BETWEEN CURRENT ROW AND 990 FOLLOWING)"
  times <- data.frame()
  for (i in 1:3) {
    a <- system.time(exec(paste("CREATE OR REPLACE TABLE expanded AS", old)))[["elapsed"]]
    b <- system.time(exec(paste("CREATE OR REPLACE TABLE rolling AS", rolling)))[["elapsed"]]
    times <- rbind(times, data.frame(repetition=i, cross_join_seconds=a, rolling_seconds=b))
  }
  print(q("SELECT (SELECT count(*) FROM pos) AS input_rows, (SELECT count(*) FROM pos CROSS JOIN range(1,1000,10)) AS logical_expansion_rows, (SELECT count(*) FROM expanded) AS output_rows"))
  print(times)
  print(q("SELECT count(*) AS differing_rows FROM ((SELECT * FROM expanded WHERE win_start >= 1001 EXCEPT ALL SELECT * FROM rolling) UNION ALL (SELECT * FROM rolling EXCEPT ALL SELECT * FROM expanded WHERE win_start >= 1001))"))
  # General data require explicit zero bins, boundary handling and a defined grid;
  # this fixture is deliberately aligned and dense, not a production replacement.
})
show_probe("import filename fallback can duplicate calls", function() {
  dir.create(file.path(work,"a")); dir.create(file.path(work,"b"))
  files <- file.path(work,c("a","b"),"same.ch3")
  for (f in files) exec(sprintf("COPY (SELECT 'r' AS read_id, 'chr1' AS chrom, 10::BIGINT AS start, 12::BIGINT AS \"end\", 3::BIGINT AS read_position, 'CG' AS query_kmer, 'm' AS call_code, 100::BIGINT AS read_length, 0.99 AS call_prob, 30 AS base_qual, 0 AS flag) TO '%s' (FORMAT PARQUET)", f))
  db <- make_mod_db(setNames(files,c("A","B")), file.path(work,"import"),memory_limit="512MB",threads=2,temp_dir=file.path(work,"importspill"))
  db <- ModSeqR:::.modhelper_connectDB(db)
  print(dbGetQuery(ModSeqR:::.get_con(db), "SELECT sample_name, count(*) AS n FROM calls GROUP BY sample_name ORDER BY sample_name"))
  cat("Expected one row per sample; any count of two demonstrates duplication.\n")
  disconnect_mod_db(db)
})
show_probe("coordinate contract", function() {
  db <- ModSeqR:::.make_mod_db_skeleton(file.path(work,"probes.duckdb"),list())
  db$.conn_env$con <- con
  exec("CREATE TABLE calls AS SELECT 's1' AS sample_name, 'chr1' AS chrom, x AS start, x+2 AS \"end\", 'm' AS call_code FROM (VALUES (0),(1),(10)) v(x)")
  db <- summarize_mod_positions(db)
  print(q('SELECT start, "end", num_calls FROM positions ORDER BY start'))
  db <- summarize_mod_windows(db,window_size=10,step_size=5)
  print(q('SELECT start, "end", num_sites FROM windows ORDER BY start'))
})
show_probe("row sampling loses shared loci for PCA", function() {
  set.seed(123)
  d <- expand.grid(locus=1:100,sample=1:200)
  sampled_rows <- d[sample.int(nrow(d),1000),]
  sampled_loci <- d[d$locus %in% 1:5,]
  print(data.frame(method=c("1000 independent sample-locus rows","5 loci across 200 samples"),
    complete_loci=c(sum(table(sampled_rows$locus)==200),sum(table(sampled_loci$locus)==200))))
})
show_probe("log_reg returns NA for valid replicated counts", function() {
  print(ModSeqR:::.logreg(c(.8,.7,.2,.3),rep(20,4),c("case","case","control","control")))
  ref <- glm(cbind(c(16,14,4,6),c(4,6,16,14)) ~ c(1,1,0,0),family=binomial())
  print(pchisq(ref$null.deviance-ref$deviance,1,lower.tail=FALSE))
})
show_probe("beta-binomial fitting cost versus replicate count", function() {
  set.seed(42)
  times <- data.frame()
  for (n in c(5,50,100,200)) {
    x <- rbinom(n,30,rbeta(n,5,5)); y <- rbinom(n,30,rbeta(n,4,6))
    elapsed <- system.time(for (j in 1:50) ModSeqR:::.bb_lrt(x,rep(30,n),y,rep(30,n)))[["elapsed"]]
    times <- rbind(times,data.frame(samples_per_group=n,fits=50,seconds=elapsed,milliseconds_per_fit=1000*elapsed/50))
  }
  print(times)
  cat("Repeated fixed synthetic loci measure local fitting cost only, not genome-wide throughput.\n")
})
show_probe("temporary tables can spill with a configured directory", function() {
  cc <- dbConnect(duckdb::duckdb(config=list(memory_limit="64MB",threads="1",temp_directory=file.path(work,"temp_table_spill"),preserve_insertion_order="false")))
  on.exit(dbDisconnect(cc,shutdown=TRUE),add=TRUE)
  dbExecute(cc,"CREATE TEMP TABLE spill_test AS SELECT i, md5(i::VARCHAR) AS payload FROM range(2000000) t(i)")
  print(dbGetQuery(cc,"SELECT count(*) AS rows FROM spill_test"))
  print(dbGetQuery(cc,"SELECT count(*) AS spill_files, sum(size) AS spill_bytes FROM duckdb_temporary_files()"))
})
show_probe("run_mod_analysis connection compatibility", function() {
  db <- ModSeqR:::.make_mod_db_skeleton(file.path(work,"probes.duckdb"),list())
  db$.conn_env$con <- con
  run_mod_analysis(db,input_table="positions",cases="s1",controls="s2",out_path=work)
})
show_probe("registry retains connection after object goes out of scope", function() {
  path <- file.path(work,"gc.mod.db")
  cc <- dbConnect(duckdb::duckdb(path)); dbExecute(cc,"CREATE TABLE t(i INT)"); dbDisconnect(cc,shutdown=TRUE)
  local({ db <- connect_mod_db(path,memory_limit="256MB",threads=1,temp_dir=file.path(work,"gcspill")) })
  gc()
  registry <- ModSeqR:::.active_connections
  key <- normalizePath(path)
  cat("Registry retains environment:",exists(key,registry,inherits=FALSE),"\n")
  env <- get(key,registry)
  cat("Connection still valid:",dbIsValid(env$con),"\n")
  db <- ModSeqR:::.make_mod_db_skeleton(path,list()); db$.conn_env <- env
  disconnect_mod_db(db)
})
dbDisconnect(con,shutdown=TRUE)
unlink(work,recursive=TRUE)
