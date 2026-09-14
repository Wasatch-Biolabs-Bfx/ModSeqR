suppressPackageStartupMessages({library(DBI);library(duckdb)})
# Usage: Rscript validate-physical-statistics.R DIRECTORY [400]
a <- commandArgs(TRUE); stopifnot(length(a) >= 1)
root <- a[1]; n <- if(length(a)>1) as.integer(a[2]) else 400L
stopifnot(n>=4,n%%2==0)
output <- file.path(root,'statistical-validation.csv')
con <- dbConnect(duckdb(), file.path(root,'physical.mod.db'), read_only=TRUE,
 config=list(memory_limit='2GB',threads='2'))
print(dbGetQuery(con,'DESCRIBE logistic'))
p <- dbGetQuery(con,'SELECT p_val,p_adjust FROM logistic')
stopifnot(nrow(p)>0,all(is.finite(p$p_val)),all(p$p_val>=0 & p$p_val<=1))
bh_error <- max(abs(p$p_adjust-p.adjust(p$p_val,'BH')))
stopifnot(bh_error<1e-12)
duplicate_keys <- dbGetQuery(con,'SELECT count(*) n FROM (SELECT chrom,start,"end",count(*) n FROM logistic GROUP BY ALL HAVING n>1) t')$n
stopifnot(duplicate_keys==0)
chosen <- dbGetQuery(con,'SELECT * FROM logistic QUALIFY row_number() OVER (PARTITION BY chrom ORDER BY start)<=3 ORDER BY chrom,start')
# A temporary relation is allowed on a read-only DuckDB connection.
dbWriteTable(con,'chosen_check',chosen,temporary=TRUE)
raw <- dbGetQuery(con,'SELECT w.chrom,w.start,w.sample_name,w.num_calls,w.m_counts+w.h_counts AS x FROM windows w JOIN chosen_check c ON w.chrom=c.chrom AND w.start=c.start AND w."end"=c."end" ORDER BY w.chrom,w.start,w.sample_name')
refs <- lapply(seq_len(nrow(chosen)),function(i){
 z<-raw[raw$chrom==chosen$chrom[i] & raw$start==chosen$start[i],]
 z$case<-z$sample_name<=sprintf("synthetic_%04d",n/2)
 fit<-glm(cbind(x,num_calls-x)~case,data=z,family=binomial(),control=glm.control(epsilon=1e-12,maxit=100))
 data.frame(chrom=chosen$chrom[i],start=chosen$start[i],
  p_glm=pchisq(fit$null.deviance-fit$deviance,1,lower.tail=FALSE),
  diff_ref=mean(z$x[z$case]/z$num_calls[z$case])-mean(z$x[!z$case]/z$num_calls[!z$case]),
  samples_case=sum(z$case),samples_control=sum(!z$case))
})
ref<-do.call(rbind,refs)
p_error<-max(abs(ref$p_glm-chosen$p_val))
diff_error<-max(abs(ref$diff_ref-chosen$meth_diff))
stopifnot(p_error<1e-9,diff_error<1e-12,
 all(ref$samples_case==chosen$num_samples_case),all(ref$samples_control==chosen$num_samples_control))
write.csv(data.frame(loci=nrow(p),duplicate_keys=duplicate_keys,glm_loci=nrow(ref),
 max_p_error=p_error,max_difference_error=diff_error,max_bh_error=bh_error),
 output,row.names=FALSE)
print(read.csv(output))
dbDisconnect(con,shutdown=TRUE)
