# Run with Rscript review/scalability/validate-parallel.R [installed-library-path].
# Requires permission to open local PSOCK worker sockets.
args <- commandArgs(trailingOnly = TRUE)
if (length(args)) .libPaths(c(args[1], .libPaths()))
library(ModSeqR)
library(DBI)
p <- tempfile(fileext='.mod.db')
c <- dbConnect(duckdb::duckdb(p))
d <- expand.grid(sample_name=c('case1','case2','ctrl1','ctrl2'), start=1:12, chrom=c('chr1','chr2'))
d$end <- d$start+1L; d$num_calls <- 20L; d$mh_counts <- ifelse(grepl('case', d$sample_name),15L,5L)
d <- rbind(d,transform(d[d$sample_name=='case1' & d$chrom=='chr1',],chrom='case_only'))
dbWriteTable(c,'positions',d); dbDisconnect(c,shutdown=TRUE)
m <- connect_mod_db(p,memory_limit='512MB',threads=2)
for (method in c('fast_fisher','r_fisher','log_reg','beta_bin')) {
  for (cores in 1:2) calc_mod_diff(m,input_table='positions',output_table=paste0('r',cores),
    cases=c('case1','case2'),controls=c('ctrl1','ctrl2'),calc_type=method,n_cores=cores,loci_per_batch=3)
  a <- dbReadTable(ModSeqR:::.get_con(m),'r1'); b <- dbReadTable(ModSeqR:::.get_con(m),'r2')
  a <- a[order(a$chrom,a$start),]; b <- b[order(b$chrom,b$start),]; rownames(a)<-NULL; rownames(b)<-NULL
  stopifnot(isTRUE(all.equal(a,b,tolerance=1e-12)))
  cat('PARALLEL MATCH:',method,'\n')
}
stopifnot(ModSeqR:::.mod_memory_bytes(dbGetQuery(ModSeqR:::.get_con(m),"SELECT current_setting('memory_limit') AS m")$m)>500e6)
disconnect_mod_db(m)
unlink(c(p,paste0(p,'.scratch')),recursive=TRUE)
