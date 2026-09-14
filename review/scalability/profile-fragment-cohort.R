# Inspect represented fragment lengths and calls/read in three generated files.
# Usage: Rscript profile-fragment-cohort.R COHORT_DIRECTORY
suppressPackageStartupMessages({library(DBI);library(duckdb)})
root<-commandArgs(TRUE)[1];p<-readRDS(file.path(root,'parameters.rds'))
con<-dbConnect(duckdb(config=list(memory_limit='1GB',threads='1')))
rows<-lapply(unique(c(1,p$samples/2,p$samples)),function(s){
 f<-file.path(root,'ch3',sprintf('fragment_%04d.ch3',s))
 q<-paste0("WITH reads AS (SELECT read_id,read_length,COUNT(*) n,SUM(call_code IN ('m','h')) modified FROM read_parquet(",dbQuoteString(con,f),") GROUP BY 1,2)
  SELECT COUNT(*)::DOUBLE represented_fragments,SUM(n)::DOUBLE calls,AVG(n) mean_calls_per_fragment,
  AVG(read_length) mean_length,quantile_cont(read_length,.5) median_length,quantile_cont(read_length,.9) p90_length,
  AVG((read_length<250)::INTEGER) fraction_short,AVG((n>1)::INTEGER) fraction_multiple_calls,
  AVG((modified/n<=.1 OR modified/n>=.9)::INTEGER) FILTER(WHERE n>=5) fraction_nearly_uniform FROM reads")
 cbind(sample=s,dbGetQuery(con,q))
})
write.csv(do.call(rbind,rows),file.path(root,'fragment-profile.csv'),row.names=FALSE)
dbDisconnect(con,shutdown=TRUE)
